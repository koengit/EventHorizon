{-# LANGUAGE OverloadedStrings #-}

-- | Quantitative multiplayer rollback benchmark on 2-player Sky Ace using the
-- real headless Node Rapier3D WASM physics sidecar.
--
-- Measures:
--   * Input-only server bandwidth vs. 60 Hz full-pose streaming bandwidth
--   * Rapier3D binary snapshot size and take/restore overhead
--   * Rollback replay latency (avg / p95 / max ms) across simulated RTTs
--     (0 ms, 50 ms, 100 ms, 150 ms)
--   * Bit-exact state convergence (World + quantized FNV-1a Snapshot hash)
--     and duplicate audio suppression via 'dedupSounds'
module Main where

import Control.Exception (bracket)
import Control.Monad (foldM, forM, unless)
import Data.Aeson ((.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.ByteString.Lazy as LBS
import Data.IntMap.Strict (IntMap)
import qualified Data.IntMap.Strict as IM
import Data.List (foldl', sort)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import qualified Data.Text as T
import Data.Word (Word64)
import GHC.Clock (getMonotonicTimeNSec)
import Game.EventHorizon
import Game.EventHorizon.Diff
import Game.EventHorizon.Memo (advanceMemoGen, clearMemo)
import qualified Game.EventHorizon.Protocol as P
import Game.EventHorizon.Rollback
import qualified SkyAce
import System.Exit (exitFailure)
import System.IO (hFlush, stdout)
import Text.Printf (printf)

totalTicks :: Tick
totalTicks = 480 -- 8 seconds at 60 Hz

data SimState = SimState
  { stWorld :: !SkyAce.GameState
  , stSnap :: !(Snapshot SkyAce.FlyBody)
  , stTimers :: !(TickTimers SkyAce.FlyTimer)
  , stDiff :: !(DiffState SkyAce.FlyBody SkyAce.FlyTimer)
  , stWire :: !(P.WireState SkyAce.FlyBody SkyAce.FlyTimer)
  }

data Bookmark = Bookmark
  { bmSnapB64 :: !T.Text
  , bmDiff :: !(DiffState SkyAce.FlyBody SkyAce.FlyTimer)
  , bmWire :: !(P.WireState SkyAce.FlyBody SkyAce.FlyTimer)
  }

-- | Deterministic 2-player dogfight input schedule over 480 ticks (8 seconds):
-- both pilots steer, boost, and fire bursts at staggered ticks so remote inputs
-- regularly trigger genuine physics + gameplay rollbacks on the predicting client.
dogfightInputs :: Tick -> [(SkyAce.Pilot, InputEvent SkyAce.FlyBody)]
dogfightInputs t =
  p1 t <> p2 t
  where
    p1 10 = [(SkyAce.Pilot1, InKeyDown (KeyChar 'a'))]
    p1 45 = [(SkyAce.Pilot1, InKeyDown KeySpace)]
    p1 85 = [(SkyAce.Pilot1, InKeyUp (KeyChar 'a')), (SkyAce.Pilot1, InKeyDown (KeyChar 'd'))]
    p1 110 = [(SkyAce.Pilot1, InKeyDown KeySpace)]
    p1 140 = [(SkyAce.Pilot1, InKeyDown KeyShift)]
    p1 180 = [(SkyAce.Pilot1, InKeyUp (KeyChar 'd')), (SkyAce.Pilot1, InKeyDown (KeyChar 'w'))]
    p1 215 = [(SkyAce.Pilot1, InKeyDown KeySpace)]
    p1 250 = [(SkyAce.Pilot1, InKeyUp (KeyChar 'w')), (SkyAce.Pilot1, InKeyUp KeyShift)]
    p1 300 = [(SkyAce.Pilot1, InKeyDown (KeyChar 'a')), (SkyAce.Pilot1, InKeyDown KeySpace)]
    p1 370 = [(SkyAce.Pilot1, InKeyUp (KeyChar 'a'))]
    p1 420 = [(SkyAce.Pilot1, InKeyDown KeySpace)]
    p1 _ = []

    p2 20 = [(SkyAce.Pilot2, InKeyDown (KeyChar 'd'))]
    p2 55 = [(SkyAce.Pilot2, InKeyDown KeySpace)]
    p2 95 = [(SkyAce.Pilot2, InKeyUp (KeyChar 'd')), (SkyAce.Pilot2, InKeyDown (KeyChar 'a'))]
    p2 130 = [(SkyAce.Pilot2, InKeyDown KeySpace)]
    p2 165 = [(SkyAce.Pilot2, InKeyDown KeyShift)]
    p2 205 = [(SkyAce.Pilot2, InKeyDown KeySpace)]
    p2 240 = [(SkyAce.Pilot2, InKeyUp (KeyChar 'a')), (SkyAce.Pilot2, InKeyDown (KeyChar 'w'))]
    p2 285 = [(SkyAce.Pilot2, InKeyDown KeySpace)]
    p2 325 = [(SkyAce.Pilot2, InKeyUp (KeyChar 'w')), (SkyAce.Pilot2, InKeyUp KeyShift)]
    p2 360 = [(SkyAce.Pilot2, InKeyDown (KeyChar 'd')), (SkyAce.Pilot2, InKeyDown KeySpace)]
    p2 410 = [(SkyAce.Pilot2, InKeyUp (KeyChar 'd'))]
    p2 445 = [(SkyAce.Pilot2, InKeyDown KeySpace)]
    p2 _ = []

toRawInput :: InputEvent SkyAce.FlyBody -> RawInput
toRawInput (InKeyDown k) = RawInKeyDown k
toRawInput (InKeyUp k) = RawInKeyUp k
toRawInput (InMouseDown b _) = RawInMouseDown b Nothing
toRawInput (InMouseUp b) = RawInMouseUp b
toRawInput (InHoverChanged _) = RawInHoverChanged Nothing
toRawInput (InMouseMove _) = RawInHoverChanged Nothing

worldToPhysicsScene :: WorldScene SkyAce.FlyBody SkyAce.FlyTimer -> Scene SkyAce.FlyBody SkyAce.FlyTimer
worldToPhysicsScene ws =
  defaultScene
    { sceneEpoch = wsEpoch ws
    , sceneGravity = wsGravity ws
    , sceneTree = wsTree ws
    , sceneTimers = wsTimers ws
    }

initSim :: HeadlessPhysics -> IO SimState
initSim hp = do
  let w0 = gameInit SkyAce.skyAceMultiGame
      ws0 = gameWorld SkyAce.skyAceMultiGame w0
      (p0, d0) = diffScene Nothing (worldToPhysicsScene ws0)
      (bytes0, wire0) = P.encodePatch p0 [] P.emptyWireState
  hpSendPatch hp bytes0
  let tm0 = reconcileTickTimers (wsTimers ws0) emptyTickTimers
  pure (SimState w0 (P.wsSnapshot wire0) tm0 d0 wire0)

mergeSnapDelta
  :: Double
  -> P.IdTable SkyAce.FlyBody
  -> IntMap BodyState
  -> Snapshot SkyAce.FlyBody
  -> Snapshot SkyAce.FlyBody
mergeSnapDelta simT tbl delta prev =
  let bodies' =
        IM.foldlWithKey'
          ( \acc wid bs ->
              case P.lookupWireId wid tbl of
                Just bid -> Map.insert bid bs acc
                Nothing -> acc
          )
          (snapBodies prev)
          delta
   in Snapshot {snapTime = simT, snapBodies = bodies', snapPointer = Nothing}

extractPhysCmds :: [MultiCommand SkyAce.Pilot SkyAce.FlyBody] -> [Command SkyAce.FlyBody]
extractPhysCmds = foldr go []
  where
    go (WorldCmd c) acc = case c of
      PlaySound _ -> acc
      _ -> c : acc
    go (PlayerCmd _ _) acc = acc

stepSim
  :: HeadlessPhysics
  -> [(SkyAce.Pilot, InputEvent SkyAce.FlyBody)]
  -> SimState
  -> IO (SimState, [MultiCommand SkyAce.Pilot SkyAce.FlyBody])
stepSim hp inputs st = do
  let (firedTimers, tm1) = stepTickTimers (stTimers st)
      evs = map (uncurry PlayerInput) inputs <> map WorldTimerFired firedTimers
      runEv (!wAcc, !cAcc) ev =
        let (!wNext, cs) = gameStep SkyAce.skyAceMultiGame ev (stSnap st) wAcc
         in (wNext, cAcc <> cs)
      (!w1, cmds1) = foldl' runEv (stWorld st, []) evs
      ws1 = gameWorld SkyAce.skyAceMultiGame w1
      (patch1, diff1) = diffScene (Just (stDiff st)) (worldToPhysicsScene ws1)
      physCmds1 = extractPhysCmds cmds1
      needPatch1 = case patch1 of
        PatchReset _ -> True
        PatchDelta d -> not (isEmptyDelta d) || not (null physCmds1)
  wire1 <-
    if needPatch1
      then do
        let (bs, w') = P.encodePatch patch1 physCmds1 (stWire st)
        hpSendPatch hp bs
        advanceMemoGen
        pure w'
      else do
        advanceMemoGen
        pure (stWire st)

  sr <- hpStep hp (1.0 / fromIntegral ticksPerSecond)
  let snap1 = mergeSnapDelta (srTime sr) (P.wsBodies wire1) (srSnapshotDelta sr) (P.wsSnapshot wire1)
      wire1Snap = wire1 {P.wsSnapshot = snap1}
      resolveCol (P.RawCollisionStart wa wb) = do
        a <- P.lookupWireId wa (P.wsBodies wire1Snap)
        b <- P.lookupWireId wb (P.wsBodies wire1Snap)
        let (ca, cb) = canonicalPair a b
        pure (WorldCollisionStart ca cb)
      resolveCol (P.RawCollisionEnd wa wb) = do
        a <- P.lookupWireId wa (P.wsBodies wire1Snap)
        b <- P.lookupWireId wb (P.wsBodies wire1Snap)
        let (ca, cb) = canonicalPair a b
        pure (WorldCollisionEnd ca cb)
      resolveCol _ = Nothing
      colEvs = foldr (\re acc -> maybe acc (: acc) (resolveCol re)) [] (srCollisions sr)
      (!w2, cmds2) = foldl' runEv (w1, []) colEvs
      ws2 = gameWorld SkyAce.skyAceMultiGame w2
      (patch2, diff2) = diffScene (Just diff1) (worldToPhysicsScene ws2)
      physCmds2 = extractPhysCmds cmds2
      needPatch2 = case patch2 of
        PatchReset _ -> True
        PatchDelta d -> not (isEmptyDelta d) || not (null physCmds2)
  wire2 <-
    if needPatch2
      then do
        let (bs, w') = P.encodePatch patch2 physCmds2 wire1Snap
        hpSendPatch hp bs
        advanceMemoGen
        pure w'
      else do
        advanceMemoGen
        pure wire1Snap
  let snap2 = P.wsSnapshot wire2
      tm2 = reconcileTickTimers (wsTimers ws2) tm1
  pure (SimState w2 snap2 tm2 diff2 wire2, cmds1 <> cmds2)

encodeFullPosesBytes :: P.IdTable SkyAce.FlyBody -> Snapshot SkyAce.FlyBody -> Int
encodeFullPosesBytes tbl snap =
  let pairs =
        Map.foldlWithKey'
          ( \acc bid bs ->
              case Map.lookup bid (P.idToWire tbl) of
                Nothing -> acc
                Just wid ->
                  let Vec3 px py pz = bsPos bs
                      Quat rx ry rz rw = bsRot bs
                      val = Aeson.object ["pos" .= [px, py, pz], "rot" .= [rx, ry, rz, rw]]
                   in (Key.fromString (show wid) .= val) : acc
          )
          []
          (snapBodies snap)
      msg = Aeson.encode (Aeson.object ["type" .= ("poses" :: T.Text), "smooth" .= False, "poses" .= Aeson.object pairs])
   in fromIntegral (LBS.length msg)

data ServerRun = ServerRun
  { srFinalWorld :: !SkyAce.GameState
  , srFinalHash :: !Word64
  , srTickHashes :: !(Map Tick Word64)
  , srInputOnlyBytes :: !Int
  , srFullPoseBytes :: !Int
  }

runAuthoritativeServer :: IO ServerRun
runAuthoritativeServer = do
  clearMemo
  bracket startHeadlessPhysics stopHeadlessPhysics $ \hp -> do
    st0 <- initSim hp
    let go t st hashes inBytes poseBytes
          | t >= totalTicks =
              pure (ServerRun (stWorld st) (hashSnapshot (stSnap st)) hashes inBytes poseBytes)
          | otherwise = do
              let inps = dogfightInputs t
                  rawInps = [(fromEnum p, toRawInput i) | (p, i) <- inps]
                  inMsg = Aeson.encode (NetTickInputs t rawInps)
                  hCur = hashSnapshot (stSnap st)
                  confBytes =
                    if t > 0 && t `mod` 60 == 0
                      then fromIntegral (LBS.length (Aeson.encode (NetConfirm t hCur)))
                      else 0
                  pBytes = encodeFullPosesBytes (P.wsBodies (stWire st)) (stSnap st)
              (st', _) <- stepSim hp inps st
              go
                (t + 1)
                st'
                (Map.insert t hCur hashes)
                (inBytes + fromIntegral (LBS.length inMsg) + confBytes)
                (poseBytes + pBytes)
    go 0 st0 Map.empty 0 0

data ClientMetrics = ClientMetrics
  { cmDelayTicks :: !Int
  , cmRttMs :: !Int
  , cmRollbacks :: !Int
  , cmAvgReplayMs :: !Double
  , cmP95ReplayMs :: !Double
  , cmMaxReplayMs :: !Double
  , cmAvgSnapTakeMs :: !Double
  , cmAvgSnapKB :: !Double
  , cmSoundsSuppressed :: !Int
  , cmExactMatch :: !Bool
  }

countSounds :: [MultiCommand SkyAce.Pilot SkyAce.FlyBody] -> Int
countSounds = length . filter isSound
  where
    isSound (WorldCmd (PlaySound _)) = True
    isSound (PlayerCmd _ (PlaySound _)) = True
    isSound _ = False

percentile :: Double -> [Double] -> Double
percentile _ [] = 0.0
percentile p xs =
  let s = sort xs
      idx = min (length s - 1) (max 0 (floor (p * fromIntegral (length s - 1))))
   in s !! idx

runClientAtDelay :: ServerRun -> Int -> IO ClientMetrics
runClientAtDelay srv delayTicks = do
  clearMemo
  bracket startHeadlessPhysics stopHeadlessPhysics $ \hp -> do
    st0 <- initSim hp
    let rb0 = initRollback (stWorld st0) (stSnap st0)
    -- Run until totalTicks + delayTicks so every delayed server tick up to totalTicks-1 arrives and settles!
    let loop t st rb bms replayMsAcc snapTakeMsAcc snapBytesAcc suppressedAcc
          | t >= totalTicks = do
              -- Drain remaining delayed server confirmations for ticks not yet confirmed
              let remTicks =
                    if delayTicks == 0
                      then []
                      else [totalTicks - fromIntegral delayTicks .. totalTicks - 1]
              (stFinal, _, _, replayMsEnd, supEnd) <-
                foldM
                  (reconcileTick hp srv)
                  (st, rb, bms, replayMsAcc, suppressedAcc)
                  remTicks
              let exact =
                    stWorld stFinal == srFinalWorld srv
                      && hashSnapshot (stSnap stFinal) == srFinalHash srv
                  nReplays = length replayMsEnd
                  avgReplay = if nReplays == 0 then 0.0 else sum replayMsEnd / fromIntegral nReplays
                  p95Replay = percentile 0.95 replayMsEnd
                  maxReplay = if null replayMsEnd then 0.0 else maximum replayMsEnd
                  avgSnapTake = sum snapTakeMsAcc / fromIntegral (max 1 (length snapTakeMsAcc))
                  avgSnapKB = (fromIntegral snapBytesAcc / fromIntegral (max 1 (length snapTakeMsAcc))) / 1024.0
              pure
                ClientMetrics
                  { cmDelayTicks = delayTicks
                  , cmRttMs = delayTicks * 1000 `div` 60
                  , cmRollbacks = nReplays
                  , cmAvgReplayMs = avgReplay
                  , cmP95ReplayMs = p95Replay
                  , cmMaxReplayMs = maxReplay
                  , cmAvgSnapTakeMs = avgSnapTake
                  , cmAvgSnapKB = avgSnapKB
                  , cmSoundsSuppressed = supEnd
                  , cmExactMatch = exact
                  }
          | otherwise = do
              -- 1. Snapshot physics before predicting tick t
              ns0 <- getMonotonicTimeNSec
              b64 <- hpTakeSnapshot hp
              ns1 <- getMonotonicTimeNSec
              let takeMs = fromIntegral (ns1 - ns0) / 1.0e6
                  rawBytes = (T.length b64 * 3) `div` 4
                  bm = Bookmark b64 (stDiff st) (stWire st)
                  bms1 = Map.insert t bm bms

              -- 2. Predict tick t using ONLY Pilot1's local inputs
              let localInps = [(p, i) | (p, i) <- dogfightInputs t, p == SkyAce.Pilot1]
                  rb1 = foldl' (\r (p, i) -> recordLocalInput t p i r) rb localInps
                  rb2 = recordHistory t (stWorld st) (stSnap st) (stTimers st) localInps rb1
              (st1, cmds) <- stepSim hp localInps st
              let (_, rb3) = dedupSounds t cmds rb2

              -- 3. Reconcile the server tick that just arrived after network delay
              (st2, rb4, bms2, replayMs1, sup1) <-
                if t >= fromIntegral delayTicks
                  then
                    let srvTick = t - fromIntegral delayTicks
                     in reconcileTick hp srv (st1, rb3, bms1, replayMsAcc, suppressedAcc) srvTick
                  else pure (st1, rb3, bms1, replayMsAcc, suppressedAcc)

              loop
                (t + 1)
                st2
                rb4
                bms2
                replayMs1
                (takeMs : snapTakeMsAcc)
                (snapBytesAcc + rawBytes)
                sup1
    loop 0 st0 rb0 Map.empty [] [] 0 0

reconcileTick
  :: HeadlessPhysics
  -> ServerRun
  -> (SimState, RollbackState SkyAce.Pilot SkyAce.FlyBody SkyAce.FlyTimer SkyAce.GameState, Map Tick Bookmark, [Double], Int)
  -> Tick
  -> IO (SimState, RollbackState SkyAce.Pilot SkyAce.FlyBody SkyAce.FlyTimer SkyAce.GameState, Map Tick Bookmark, [Double], Int)
reconcileTick hp srv (st, rb, bms, replayMsAcc, supAcc) srvTick = do
  let authInps = dogfightInputs srvTick
      mHash =
        if srvTick > 0 && srvTick `mod` 60 == 0
          then Map.lookup srvTick (srTickHashes srv)
          else Nothing
  case confirmServerTick srvTick authInps mHash rb of
    ReconcileOk rb' ->
      pure (st, rb', Map.filterWithKey (\k _ -> k >= srvTick) bms, replayMsAcc, supAcc)
    ReconcileRollback rewindTick frame schedule rbRewound -> do
      nsStart <- getMonotonicTimeNSec
      let bm = fromMaybe (error ("Missing bookmark for tick " <> show rewindTick)) (Map.lookup rewindTick bms)
      _ <- hpRestoreSnapshot hp (bmSnapB64 bm)
      let stRewound = SimState (hfWorld frame) (hfSnapshot frame) (hfTimers frame) (bmDiff bm) (bmWire bm)
      (stRep, rbRep, bmsRep, supDelta) <-
        foldM
          ( \(sAcc, rAcc, bmAcc, supN) (rt, rtInps) -> do
              b64 <- hpTakeSnapshot hp
              let bmNew = Bookmark b64 (stDiff sAcc) (stWire sAcc)
                  r1 = recordHistory rt (stWorld sAcc) (stSnap sAcc) (stTimers sAcc) rtInps rAcc
              (sNext, cmds) <- stepSim hp rtInps sAcc
              let (deduped, r2) = dedupSounds rt cmds r1
                  supNow = countSounds cmds - countSounds deduped
              pure (sNext, r2, Map.insert rt bmNew bmAcc, supN + supNow)
          )
          (stRewound, rbRewound, bms, 0)
          schedule
      nsEnd <- getMonotonicTimeNSec
      let replayMs = fromIntegral (nsEnd - nsStart) / 1.0e6
      pure
        ( stRep
        , rbRep
        , Map.filterWithKey (\k _ -> k >= srvTick) bmsRep
        , replayMs : replayMsAcc
        , supAcc + supDelta
        )

main :: IO ()
main = do
  putStrLn "EventHorizon Multiplayer Rollback Benchmark (Sky Ace 2P + Headless Rapier3D WASM)"
  putStrLn ("Workload: " <> show totalTicks <> " ticks (8.0 s at 60 Hz), active 2-player dogfight + AI wave")
  putStrLn (replicate 108 '-')
  hFlush stdout

  srv <- runAuthoritativeServer
  let durSec = fromIntegral totalTicks / 60.0 :: Double
      inKBs = (fromIntegral (srInputOnlyBytes srv) / 1024.0) / durSec
      poseKBs = (fromIntegral (srFullPoseBytes srv) / 1024.0) / durSec
      bwReduction = poseKBs / max 1e-6 inKBs

  printf
    "Network Bandwidth (Server -> Client):  Input-Only: %.2f KB/s  |  60Hz Full Poses: %.2f KB/s  (%.1fx reduction)\n"
    inKBs
    poseKBs
    bwReduction
  putStrLn (replicate 108 '-')
  putStrLn "Delay (RTT) | Rollbacks | Avg Replay | P95 Replay | Max Replay | Snap Take | Snap Size | Suppr. SFX | Exact Match"
  putStrLn (replicate 108 '-')
  hFlush stdout

  results <- forM [0, 3, 6, 9] (runClientAtDelay srv)
  forM_ results $ \m -> do
    printf
      "%3d ms (%dt) | %9d | %7.2f ms | %7.2f ms | %7.2f ms | %6.2f ms | %6.1f KB | %10d | %s\n"
      (cmRttMs m)
      (cmDelayTicks m)
      (cmRollbacks m)
      (cmAvgReplayMs m)
      (cmP95ReplayMs m)
      (cmMaxReplayMs m)
      (cmAvgSnapTakeMs m)
      (cmAvgSnapKB m)
      (cmSoundsSuppressed m)
      ((if cmExactMatch m then "PASS (bit-exact)" else "FAIL") :: String)
    hFlush stdout

  putStrLn (replicate 108 '-')
  unless (all cmExactMatch results) $ do
    putStrLn "ERROR: Rollback convergence check failed!"
    exitFailure
  putStrLn "All rollback convergence checks PASSED (100% bit-exact World + Snapshot hash match)."
  where
    forM_ = flip mapM_
