-- | Flags of GHC's runtime. A program of shsc has none, so these are fixed values.
module GHC.RTS.Flags (RtsTime, CCFlags (..), ConcFlags (..), DebugFlags (..), DoCostCentres (..), DoHeapProfile (..), DoTrace (..), GCFlags (..), GiveGCStats (..), HpcFlags (..), IoSubSystem (..), MiscFlags (..), ParFlags (..), ProfFlags (..), RTSFlags (..), TickyFlags (..), TraceFlags (..), getCCFlags, getConcFlags, getDebugFlags, getGCFlags, getHpcFlags, getIoManagerFlag, getMiscFlags, getParFlags, getProfFlags, getRTSFlags, getTickyFlags, getTraceFlags) where

import Data.Word
import GHC.Generics (Generic)

-- | Nanoseconds.
type RtsTime = Word64

data CCFlags = CCFlags {doCostCentres :: DoCostCentres, profilerTicks :: Int, msecsPerTick :: Int} deriving (Show, Generic)

data ConcFlags = ConcFlags {ctxtSwitchTime :: RtsTime, ctxtSwitchTicks :: Int} deriving (Show, Generic)

data DebugFlags = DebugFlags {scheduler :: Bool, interpreter :: Bool, weak :: Bool, gccafs :: Bool, gc :: Bool, nonmoving_gc :: Bool, block_alloc :: Bool, sanity :: Bool, stable :: Bool, prof :: Bool, linker :: Bool, apply :: Bool, stm :: Bool, squeeze :: Bool, hpc :: Bool, sparks :: Bool} deriving (Show, Generic)

data DoCostCentres = CostCentresNone | CostCentresSummary | CostCentresVerbose | CostCentresAll | CostCentresJSON deriving (Show, Generic)

data DoHeapProfile = NoHeapProfiling | HeapByCCS | HeapByMod | HeapByDescr | HeapByType | HeapByRetainer | HeapByLDV | HeapByClosureType | HeapByInfoTable | HeapByEra deriving (Show, Generic)

data DoTrace = TraceNone | TraceEventLog | TraceStderr deriving (Show, Generic)

data GCFlags = GCFlags {statsFile :: Maybe FilePath, giveStats :: GiveGCStats, maxStkSize :: Word32, initialStkSize :: Word32, stkChunkSize :: Word32, stkChunkBufferSize :: Word32, maxHeapSize :: Word32, minAllocAreaSize :: Word32, largeAllocLim :: Word32, nurseryChunkSize :: Word32, minOldGenSize :: Word32, heapSizeSuggestion :: Word32, heapSizeSuggestionAuto :: Bool, oldGenFactor :: Double, returnDecayFactor :: Double, pcFreeHeap :: Double, generations :: Word32, squeezeUpdFrames :: Bool, compact :: Bool, compactThreshold :: Double, sweep :: Bool, ringBell :: Bool, idleGCDelayTime :: RtsTime, doIdleGC :: Bool, heapBase :: Word, allocLimitGrace :: Word, numa :: Bool, numaMask :: Word} deriving (Show, Generic)

data GiveGCStats = NoGCStats | CollectGCStats | OneLineGCStats | SummaryGCStats | VerboseGCStats deriving (Show, Generic)

data HpcFlags = HpcFlags {writeTixFile :: Bool} deriving (Show, Generic)

data IoSubSystem = IoPOSIX | IoNative deriving (Show, Generic)

data MiscFlags = MiscFlags {tickInterval :: RtsTime, installSignalHandlers :: Bool, installSEHHandlers :: Bool, generateCrashDumpFile :: Bool, generateStackTrace :: Bool, machineReadable :: Bool, disableDelayedOsMemoryReturn :: Bool, internalCounters :: Bool, linkerAlwaysPic :: Bool, linkerMemBase :: Word, ioManager :: IoSubSystem, numIoWorkerThreads :: Word32} deriving (Show, Generic)

data ParFlags = ParFlags {nCapabilities :: Word32, migrate :: Bool, maxLocalSparks :: Word32, parGcEnabled :: Bool, parGcGen :: Word32, parGcLoadBalancingEnabled :: Bool, parGcLoadBalancingGen :: Word32, parGcNoSyncWithIdle :: Word32, parGcThreads :: Word32, setAffinity :: Bool} deriving (Show, Generic)

data ProfFlags = ProfFlags {doHeapProfile :: DoHeapProfile, heapProfileInterval :: RtsTime, heapProfileIntervalTicks :: Word, startHeapProfileAtStartup :: Bool, startTimeProfileAtStartup :: Bool, showCCSOnException :: Bool, automaticEraIncrement :: Bool, maxRetainerSetSize :: Word, ccsLength :: Word, modSelector :: Maybe String, descrSelector :: Maybe String, typeSelector :: Maybe String, ccSelector :: Maybe String, ccsSelector :: Maybe String, retainerSelector :: Maybe String, bioSelector :: Maybe String, eraSelector :: Word} deriving (Show, Generic)

data RTSFlags = RTSFlags {gcFlags :: GCFlags, concurrentFlags :: ConcFlags, miscFlags :: MiscFlags, debugFlags :: DebugFlags, costCentreFlags :: CCFlags, profilingFlags :: ProfFlags, traceFlags :: TraceFlags, tickyFlags :: TickyFlags, parFlags :: ParFlags, hpcFlags :: HpcFlags} deriving (Show, Generic)

data TickyFlags = TickyFlags {showTickyStats :: Bool, tickyFile :: Maybe FilePath} deriving (Show, Generic)

data TraceFlags = TraceFlags {tracing :: DoTrace, timestamp :: Bool, traceScheduler :: Bool, traceGc :: Bool, traceNonmovingGc :: Bool, sparksSampled :: Bool, sparksFull :: Bool, user :: Bool} deriving (Show, Generic)

noCCFlags :: CCFlags
noCCFlags = CCFlags {doCostCentres = CostCentresNone, profilerTicks = 0, msecsPerTick = 0}

noConcFlags :: ConcFlags
noConcFlags = ConcFlags {ctxtSwitchTime = 20000000, ctxtSwitchTicks = 2}

noDebugFlags :: DebugFlags
noDebugFlags = DebugFlags {scheduler = False, interpreter = False, weak = False, gccafs = False, gc = False, nonmoving_gc = False, block_alloc = False, sanity = False, stable = False, prof = False, linker = False, apply = False, stm = False, squeeze = False, hpc = False, sparks = False}

noGCFlags :: GCFlags
noGCFlags = GCFlags {statsFile = Nothing, giveStats = NoGCStats, maxStkSize = 0, initialStkSize = 0, stkChunkSize = 0, stkChunkBufferSize = 0, maxHeapSize = 0, minAllocAreaSize = 0, largeAllocLim = 0, nurseryChunkSize = 0, minOldGenSize = 0, heapSizeSuggestion = 0, heapSizeSuggestionAuto = False, oldGenFactor = 2, returnDecayFactor = 0, pcFreeHeap = 0, generations = 2, squeezeUpdFrames = False, compact = False, compactThreshold = 0, sweep = False, ringBell = False, idleGCDelayTime = 0, doIdleGC = False, heapBase = 0, allocLimitGrace = 0, numa = False, numaMask = 0}

noHpcFlags :: HpcFlags
noHpcFlags = HpcFlags {writeTixFile = False}

noMiscFlags :: MiscFlags
noMiscFlags = MiscFlags {tickInterval = 10000000, installSignalHandlers = True, installSEHHandlers = False, generateCrashDumpFile = False, generateStackTrace = False, machineReadable = False, disableDelayedOsMemoryReturn = False, internalCounters = False, linkerAlwaysPic = False, linkerMemBase = 0, ioManager = IoPOSIX, numIoWorkerThreads = 0}

noParFlags :: ParFlags
noParFlags = ParFlags {nCapabilities = 1, migrate = False, maxLocalSparks = 0, parGcEnabled = False, parGcGen = 0, parGcLoadBalancingEnabled = False, parGcLoadBalancingGen = 0, parGcNoSyncWithIdle = 0, parGcThreads = 0, setAffinity = False}

noProfFlags :: ProfFlags
noProfFlags = ProfFlags {doHeapProfile = NoHeapProfiling, heapProfileInterval = 0, heapProfileIntervalTicks = 0, startHeapProfileAtStartup = False, startTimeProfileAtStartup = False, showCCSOnException = False, automaticEraIncrement = False, maxRetainerSetSize = 0, ccsLength = 0, modSelector = Nothing, descrSelector = Nothing, typeSelector = Nothing, ccSelector = Nothing, ccsSelector = Nothing, retainerSelector = Nothing, bioSelector = Nothing, eraSelector = 0}

noRTSFlags :: RTSFlags
noRTSFlags = RTSFlags {gcFlags = noGCFlags, concurrentFlags = noConcFlags, miscFlags = noMiscFlags, debugFlags = noDebugFlags, costCentreFlags = noCCFlags, profilingFlags = noProfFlags, traceFlags = noTraceFlags, tickyFlags = noTickyFlags, parFlags = noParFlags, hpcFlags = noHpcFlags}

noTickyFlags :: TickyFlags
noTickyFlags = TickyFlags {showTickyStats = False, tickyFile = Nothing}

noTraceFlags :: TraceFlags
noTraceFlags = TraceFlags {tracing = TraceNone, timestamp = False, traceScheduler = False, traceGc = False, traceNonmovingGc = False, sparksSampled = False, sparksFull = False, user = False}

getCCFlags :: IO CCFlags
getCCFlags = return noCCFlags

getConcFlags :: IO ConcFlags
getConcFlags = return noConcFlags

getDebugFlags :: IO DebugFlags
getDebugFlags = return noDebugFlags

getGCFlags :: IO GCFlags
getGCFlags = return noGCFlags

getHpcFlags :: IO HpcFlags
getHpcFlags = return noHpcFlags

getIoManagerFlag :: IO IoSubSystem
getIoManagerFlag = return IoPOSIX

getMiscFlags :: IO MiscFlags
getMiscFlags = return noMiscFlags

getParFlags :: IO ParFlags
getParFlags = return noParFlags

getProfFlags :: IO ProfFlags
getProfFlags = return noProfFlags

getRTSFlags :: IO RTSFlags
getRTSFlags = return noRTSFlags

getTickyFlags :: IO TickyFlags
getTickyFlags = return noTickyFlags

getTraceFlags :: IO TraceFlags
getTraceFlags = return noTraceFlags
