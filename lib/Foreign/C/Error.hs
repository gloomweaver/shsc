{-# LANGUAGE CPP #-}

-- | Errors of C functions. The numbers are those of the system.
module Foreign.C.Error (Errno (..), eOK, e2BIG, eACCES, eADDRINUSE, eADDRNOTAVAIL, eADV, eAFNOSUPPORT, eAGAIN, eALREADY, eBADF, eBADMSG, eBADRPC, eBUSY, eCHILD, eCOMM, eCONNABORTED, eCONNREFUSED, eCONNRESET, eDEADLK, eDESTADDRREQ, eDIRTY, eDOM, eDQUOT, eEXIST, eFAULT, eFBIG, eFTYPE, eHOSTDOWN, eHOSTUNREACH, eIDRM, eILSEQ, eINPROGRESS, eINTR, eINVAL, eIO, eISCONN, eISDIR, eLOOP, eMFILE, eMLINK, eMSGSIZE, eMULTIHOP, eNAMETOOLONG, eNETDOWN, eNETRESET, eNETUNREACH, eNFILE, eNOBUFS, eNODATA, eNODEV, eNOENT, eNOEXEC, eNOLCK, eNOLINK, eNOMEM, eNOMSG, eNONET, eNOPROTOOPT, eNOSPC, eNOSR, eNOSTR, eNOSYS, eNOTBLK, eNOTCONN, eNOTDIR, eNOTEMPTY, eNOTSOCK, eNOTSUP, eNOTTY, eNXIO, eOPNOTSUPP, ePERM, ePFNOSUPPORT, ePIPE, ePROCLIM, ePROCUNAVAIL, ePROGMISMATCH, ePROGUNAVAIL, ePROTO, ePROTONOSUPPORT, ePROTOTYPE, eRANGE, eREMCHG, eREMOTE, eROFS, eRPCMISMATCH, eRREMOTE, eSHUTDOWN, eSOCKTNOSUPPORT, eSPIPE, eSRCH, eSRMNT, eSTALE, eTIME, eTIMEDOUT, eTOOMANYREFS, eTXTBSY, eUSERS, eWOULDBLOCK, eXDEV, isValidErrno, getErrno, resetErrno, errnoToIOError, throwErrno, throwErrnoIf, throwErrnoIf_, throwErrnoIfRetry, throwErrnoIfRetry_, throwErrnoIfMinus1, throwErrnoIfMinus1_, throwErrnoIfMinus1Retry, throwErrnoIfMinus1Retry_, throwErrnoIfNull, throwErrnoIfNullRetry, throwErrnoIfRetryMayBlock, throwErrnoIfRetryMayBlock_, throwErrnoIfMinus1RetryMayBlock, throwErrnoIfMinus1RetryMayBlock_, throwErrnoIfNullRetryMayBlock, throwErrnoPath, throwErrnoPathIf, throwErrnoPathIf_, throwErrnoPathIfNull, throwErrnoPathIfMinus1, throwErrnoPathIfMinus1_) where

import Control.Monad (void)
import Foreign.C.Types
import Shsc.Foreign (Ptr, nullPtr)
import Shsc.ForeignError

newtype Errno = Errno CInt

instance Eq Errno where
  a@(Errno x) == b@(Errno y) = isValidErrno a && isValidErrno b && x == y

eOK, e2BIG, eACCES, eADDRINUSE, eADDRNOTAVAIL, eADV, eAFNOSUPPORT, eAGAIN, eALREADY, eBADF, eBADMSG, eBADRPC, eBUSY, eCHILD, eCOMM, eCONNABORTED, eCONNREFUSED, eCONNRESET, eDEADLK, eDESTADDRREQ, eDIRTY, eDOM, eDQUOT, eEXIST, eFAULT, eFBIG, eFTYPE, eHOSTDOWN, eHOSTUNREACH, eIDRM, eILSEQ, eINPROGRESS, eINTR, eINVAL, eIO, eISCONN, eISDIR, eLOOP, eMFILE, eMLINK, eMSGSIZE, eMULTIHOP, eNAMETOOLONG, eNETDOWN, eNETRESET, eNETUNREACH, eNFILE, eNOBUFS, eNODATA, eNODEV, eNOENT, eNOEXEC, eNOLCK, eNOLINK, eNOMEM, eNOMSG, eNONET, eNOPROTOOPT, eNOSPC, eNOSR, eNOSTR, eNOSYS, eNOTBLK, eNOTCONN, eNOTDIR, eNOTEMPTY, eNOTSOCK, eNOTSUP, eNOTTY, eNXIO, eOPNOTSUPP, ePERM, ePFNOSUPPORT, ePIPE, ePROCLIM, ePROCUNAVAIL, ePROGMISMATCH, ePROGUNAVAIL, ePROTO, ePROTONOSUPPORT, ePROTOTYPE, eRANGE, eREMCHG, eREMOTE, eROFS, eRPCMISMATCH, eRREMOTE, eSHUTDOWN, eSOCKTNOSUPPORT, eSPIPE, eSRCH, eSRMNT, eSTALE, eTIME, eTIMEDOUT, eTOOMANYREFS, eTXTBSY, eUSERS, eWOULDBLOCK, eXDEV :: Errno
eOK = Errno 0
e2BIG = Errno 7
eACCES = Errno 13
eBADF = Errno 9
eBUSY = Errno 16
eCHILD = Errno 10
eDIRTY = Errno (-1)
eDOM = Errno 33
eEXIST = Errno 17
eFAULT = Errno 14
eFBIG = Errno 27
eINTR = Errno 4
eINVAL = Errno 22
eIO = Errno 5
eISDIR = Errno 21
eMFILE = Errno 24
eMLINK = Errno 31
eNFILE = Errno 23
eNODEV = Errno 19
eNOENT = Errno 2
eNOEXEC = Errno 8
eNOMEM = Errno 12
eNOSPC = Errno 28
eNOTBLK = Errno 15
eNOTDIR = Errno 20
eNOTTY = Errno 25
eNXIO = Errno 6
ePERM = Errno 1
ePIPE = Errno 32
eRANGE = Errno 34
eROFS = Errno 30
eRREMOTE = Errno (-1)
eSPIPE = Errno 29
eSRCH = Errno 3
eTXTBSY = Errno 26
eXDEV = Errno 18

#if defined(darwin_HOST_OS)
eADDRINUSE = Errno 48
eADDRNOTAVAIL = Errno 49
eADV = Errno (-1)
eAFNOSUPPORT = Errno 47
eAGAIN = Errno 35
eALREADY = Errno 37
eBADMSG = Errno 94
eBADRPC = Errno 72
eCOMM = Errno (-1)
eCONNABORTED = Errno 53
eCONNREFUSED = Errno 61
eCONNRESET = Errno 54
eDEADLK = Errno 11
eDESTADDRREQ = Errno 39
eDQUOT = Errno 69
eFTYPE = Errno 79
eHOSTDOWN = Errno 64
eHOSTUNREACH = Errno 65
eIDRM = Errno 90
eILSEQ = Errno 92
eINPROGRESS = Errno 36
eISCONN = Errno 56
eLOOP = Errno 62
eMSGSIZE = Errno 40
eMULTIHOP = Errno 95
eNAMETOOLONG = Errno 63
eNETDOWN = Errno 50
eNETRESET = Errno 52
eNETUNREACH = Errno 51
eNOBUFS = Errno 55
eNODATA = Errno 96
eNOLCK = Errno 77
eNOLINK = Errno 97
eNOMSG = Errno 91
eNONET = Errno (-1)
eNOPROTOOPT = Errno 42
eNOSR = Errno 98
eNOSTR = Errno 99
eNOSYS = Errno 78
eNOTCONN = Errno 57
eNOTEMPTY = Errno 66
eNOTSOCK = Errno 38
eNOTSUP = Errno 45
eOPNOTSUPP = Errno 102
ePFNOSUPPORT = Errno 46
ePROCLIM = Errno 67
ePROCUNAVAIL = Errno 76
ePROGMISMATCH = Errno 75
ePROGUNAVAIL = Errno 74
ePROTO = Errno 100
ePROTONOSUPPORT = Errno 43
ePROTOTYPE = Errno 41
eREMCHG = Errno (-1)
eREMOTE = Errno 71
eRPCMISMATCH = Errno 73
eSHUTDOWN = Errno 58
eSOCKTNOSUPPORT = Errno 44
eSRMNT = Errno (-1)
eSTALE = Errno 70
eTIME = Errno 101
eTIMEDOUT = Errno 60
eTOOMANYREFS = Errno 59
eUSERS = Errno 68
eWOULDBLOCK = Errno 35
#else
eADDRINUSE = Errno 98
eADDRNOTAVAIL = Errno 99
eADV = Errno 68
eAFNOSUPPORT = Errno 97
eAGAIN = Errno 11
eALREADY = Errno 114
eBADMSG = Errno 74
eBADRPC = Errno (-1)
eCOMM = Errno 70
eCONNABORTED = Errno 103
eCONNREFUSED = Errno 111
eCONNRESET = Errno 104
eDEADLK = Errno 35
eDESTADDRREQ = Errno 89
eDQUOT = Errno 122
eFTYPE = Errno (-1)
eHOSTDOWN = Errno 112
eHOSTUNREACH = Errno 113
eIDRM = Errno 43
eILSEQ = Errno 84
eINPROGRESS = Errno 115
eISCONN = Errno 106
eLOOP = Errno 40
eMSGSIZE = Errno 90
eMULTIHOP = Errno 72
eNAMETOOLONG = Errno 36
eNETDOWN = Errno 100
eNETRESET = Errno 102
eNETUNREACH = Errno 101
eNOBUFS = Errno 105
eNODATA = Errno 61
eNOLCK = Errno 37
eNOLINK = Errno 67
eNOMSG = Errno 42
eNONET = Errno 64
eNOPROTOOPT = Errno 92
eNOSR = Errno 63
eNOSTR = Errno 60
eNOSYS = Errno 38
eNOTCONN = Errno 107
eNOTEMPTY = Errno 39
eNOTSOCK = Errno 88
eNOTSUP = Errno 95
eOPNOTSUPP = Errno 95
ePFNOSUPPORT = Errno 96
ePROCLIM = Errno (-1)
ePROCUNAVAIL = Errno (-1)
ePROGMISMATCH = Errno (-1)
ePROGUNAVAIL = Errno (-1)
ePROTO = Errno 71
ePROTONOSUPPORT = Errno 93
ePROTOTYPE = Errno 91
eREMCHG = Errno 78
eREMOTE = Errno 66
eRPCMISMATCH = Errno (-1)
eSHUTDOWN = Errno 108
eSOCKTNOSUPPORT = Errno 94
eSRMNT = Errno 69
eSTALE = Errno 116
eTIME = Errno 62
eTIMEDOUT = Errno 110
eTOOMANYREFS = Errno 109
eUSERS = Errno 87
eWOULDBLOCK = Errno 11
#endif

isValidErrno :: Errno -> Bool
isValidErrno (Errno n) = n /= -1

getErrno :: IO Errno
getErrno = fmap (Errno . fromIntegral) lastErrno

resetErrno :: IO ()
resetErrno = clearErrno

errnoToIOError :: String -> Errno -> Maybe a -> Maybe String -> IOError
errnoToIOError loc (Errno n) _ path = errnoIOError loc (fromIntegral n) path

throwErrno :: String -> IO a
throwErrno loc = getErrno >>= \e -> ioError (errnoToIOError loc e Nothing Nothing)

throwErrnoIf :: (a -> Bool) -> String -> IO a -> IO a
throwErrnoIf bad loc f = f >>= \r -> if bad r then throwErrno loc else return r

throwErrnoIf_ :: (a -> Bool) -> String -> IO a -> IO ()
throwErrnoIf_ bad loc f = void (throwErrnoIf bad loc f)

throwErrnoIfRetry :: (a -> Bool) -> String -> IO a -> IO a
throwErrnoIfRetry bad loc f =
  f >>= \r ->
    if bad r then getErrno >>= \e -> if e == eINTR then throwErrnoIfRetry bad loc f else throwErrno loc else return r

throwErrnoIfRetry_ :: (a -> Bool) -> String -> IO a -> IO ()
throwErrnoIfRetry_ bad loc f = void (throwErrnoIfRetry bad loc f)

throwErrnoIfRetryMayBlock :: (a -> Bool) -> String -> IO a -> IO b -> IO a
throwErrnoIfRetryMayBlock bad loc f wait =
  f >>= \r ->
    if not (bad r)
      then return r
      else
        getErrno >>= \e -> case () of
          _
            | e == eINTR -> throwErrnoIfRetryMayBlock bad loc f wait
            | e == eWOULDBLOCK || e == eAGAIN -> wait >> throwErrnoIfRetryMayBlock bad loc f wait
            | otherwise -> throwErrno loc

throwErrnoIfRetryMayBlock_ :: (a -> Bool) -> String -> IO a -> IO b -> IO ()
throwErrnoIfRetryMayBlock_ bad loc f wait = void (throwErrnoIfRetryMayBlock bad loc f wait)

throwErrnoIfMinus1, throwErrnoIfMinus1Retry :: (Eq a, Num a) => String -> IO a -> IO a
throwErrnoIfMinus1 = throwErrnoIf (== -1)
throwErrnoIfMinus1Retry = throwErrnoIfRetry (== -1)

throwErrnoIfMinus1_, throwErrnoIfMinus1Retry_ :: (Eq a, Num a) => String -> IO a -> IO ()
throwErrnoIfMinus1_ = throwErrnoIf_ (== -1)
throwErrnoIfMinus1Retry_ = throwErrnoIfRetry_ (== -1)

throwErrnoIfMinus1RetryMayBlock :: (Eq a, Num a) => String -> IO a -> IO b -> IO a
throwErrnoIfMinus1RetryMayBlock = throwErrnoIfRetryMayBlock (== -1)

throwErrnoIfMinus1RetryMayBlock_ :: (Eq a, Num a) => String -> IO a -> IO b -> IO ()
throwErrnoIfMinus1RetryMayBlock_ = throwErrnoIfRetryMayBlock_ (== -1)

throwErrnoIfNull, throwErrnoIfNullRetry :: String -> IO (Ptr a) -> IO (Ptr a)
throwErrnoIfNull = throwErrnoIf (== nullPtr)
throwErrnoIfNullRetry = throwErrnoIfRetry (== nullPtr)

throwErrnoIfNullRetryMayBlock :: String -> IO (Ptr a) -> IO b -> IO (Ptr a)
throwErrnoIfNullRetryMayBlock = throwErrnoIfRetryMayBlock (== nullPtr)

throwErrnoPath :: String -> FilePath -> IO a
throwErrnoPath loc path = getErrno >>= \e -> ioError (errnoToIOError loc e Nothing (Just path))

throwErrnoPathIf :: (a -> Bool) -> String -> FilePath -> IO a -> IO a
throwErrnoPathIf bad loc path f = f >>= \r -> if bad r then throwErrnoPath loc path else return r

throwErrnoPathIf_ :: (a -> Bool) -> String -> FilePath -> IO a -> IO ()
throwErrnoPathIf_ bad loc path f = void (throwErrnoPathIf bad loc path f)

throwErrnoPathIfNull :: String -> FilePath -> IO (Ptr a) -> IO (Ptr a)
throwErrnoPathIfNull = throwErrnoPathIf (== nullPtr)

throwErrnoPathIfMinus1 :: (Eq a, Num a) => String -> FilePath -> IO a -> IO a
throwErrnoPathIfMinus1 = throwErrnoPathIf (== -1)

throwErrnoPathIfMinus1_ :: (Eq a, Num a) => String -> FilePath -> IO a -> IO ()
throwErrnoPathIfMinus1_ = throwErrnoPathIf_ (== -1)
