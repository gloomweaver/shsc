{-# LANGUAGE CApiFFI #-}

-- The error numbers of the system, which differ between Linux and macOS.
import Foreign.C

foreign import capi "errno.h value E2BIG" cE2BIG :: CInt
foreign import capi "errno.h value EADDRINUSE" cEADDRINUSE :: CInt
foreign import capi "errno.h value EADDRNOTAVAIL" cEADDRNOTAVAIL :: CInt
foreign import capi "errno.h value EAFNOSUPPORT" cEAFNOSUPPORT :: CInt
foreign import capi "errno.h value EAGAIN" cEAGAIN :: CInt
foreign import capi "errno.h value EALREADY" cEALREADY :: CInt
foreign import capi "errno.h value EBADF" cEBADF :: CInt
foreign import capi "errno.h value ECONNABORTED" cECONNABORTED :: CInt
foreign import capi "errno.h value ECONNREFUSED" cECONNREFUSED :: CInt
foreign import capi "errno.h value ECONNRESET" cECONNRESET :: CInt
foreign import capi "errno.h value EDEADLK" cEDEADLK :: CInt
foreign import capi "errno.h value EDESTADDRREQ" cEDESTADDRREQ :: CInt
foreign import capi "errno.h value EDQUOT" cEDQUOT :: CInt
foreign import capi "errno.h value EHOSTDOWN" cEHOSTDOWN :: CInt
foreign import capi "errno.h value EHOSTUNREACH" cEHOSTUNREACH :: CInt
foreign import capi "errno.h value EILSEQ" cEILSEQ :: CInt
foreign import capi "errno.h value EINPROGRESS" cEINPROGRESS :: CInt
foreign import capi "errno.h value EINTR" cEINTR :: CInt
foreign import capi "errno.h value EISCONN" cEISCONN :: CInt
foreign import capi "errno.h value ELOOP" cELOOP :: CInt
foreign import capi "errno.h value EMSGSIZE" cEMSGSIZE :: CInt
foreign import capi "errno.h value ENAMETOOLONG" cENAMETOOLONG :: CInt
foreign import capi "errno.h value ENETDOWN" cENETDOWN :: CInt
foreign import capi "errno.h value ENETRESET" cENETRESET :: CInt
foreign import capi "errno.h value ENETUNREACH" cENETUNREACH :: CInt
foreign import capi "errno.h value ENOBUFS" cENOBUFS :: CInt
foreign import capi "errno.h value ENOLCK" cENOLCK :: CInt
foreign import capi "errno.h value ENOPROTOOPT" cENOPROTOOPT :: CInt
foreign import capi "errno.h value ENOSYS" cENOSYS :: CInt
foreign import capi "errno.h value ENOTCONN" cENOTCONN :: CInt
foreign import capi "errno.h value ENOTEMPTY" cENOTEMPTY :: CInt
foreign import capi "errno.h value ENOTSOCK" cENOTSOCK :: CInt
foreign import capi "errno.h value ENOTSUP" cENOTSUP :: CInt
foreign import capi "errno.h value EOPNOTSUPP" cEOPNOTSUPP :: CInt
foreign import capi "errno.h value EPERM" cEPERM :: CInt
foreign import capi "errno.h value EPIPE" cEPIPE :: CInt
foreign import capi "errno.h value EPROTO" cEPROTO :: CInt
foreign import capi "errno.h value EPROTONOSUPPORT" cEPROTONOSUPPORT :: CInt
foreign import capi "errno.h value ESHUTDOWN" cESHUTDOWN :: CInt
foreign import capi "errno.h value ESTALE" cESTALE :: CInt
foreign import capi "errno.h value ETIMEDOUT" cETIMEDOUT :: CInt
foreign import capi "errno.h value EWOULDBLOCK" cEWOULDBLOCK :: CInt
foreign import capi "errno.h value EXDEV" cEXDEV :: CInt

main :: IO ()
main = do
  print [name | (name, Errno here, c) <- all', here /= c]
  mapM_ (\e -> print (errnoToIOError "f" e Nothing (Just "p"))) [eNOTEMPTY, eCONNREFUSED, eADDRINUSE, eNAMETOOLONG]
  where
    all' =
      [ ("E2BIG", e2BIG, cE2BIG)
      , ("EADDRINUSE", eADDRINUSE, cEADDRINUSE)
      , ("EADDRNOTAVAIL", eADDRNOTAVAIL, cEADDRNOTAVAIL)
      , ("EAFNOSUPPORT", eAFNOSUPPORT, cEAFNOSUPPORT)
      , ("EAGAIN", eAGAIN, cEAGAIN)
      , ("EALREADY", eALREADY, cEALREADY)
      , ("EBADF", eBADF, cEBADF)
      , ("ECONNABORTED", eCONNABORTED, cECONNABORTED)
      , ("ECONNREFUSED", eCONNREFUSED, cECONNREFUSED)
      , ("ECONNRESET", eCONNRESET, cECONNRESET)
      , ("EDEADLK", eDEADLK, cEDEADLK)
      , ("EDESTADDRREQ", eDESTADDRREQ, cEDESTADDRREQ)
      , ("EDQUOT", eDQUOT, cEDQUOT)
      , ("EHOSTDOWN", eHOSTDOWN, cEHOSTDOWN)
      , ("EHOSTUNREACH", eHOSTUNREACH, cEHOSTUNREACH)
      , ("EILSEQ", eILSEQ, cEILSEQ)
      , ("EINPROGRESS", eINPROGRESS, cEINPROGRESS)
      , ("EINTR", eINTR, cEINTR)
      , ("EISCONN", eISCONN, cEISCONN)
      , ("ELOOP", eLOOP, cELOOP)
      , ("EMSGSIZE", eMSGSIZE, cEMSGSIZE)
      , ("ENAMETOOLONG", eNAMETOOLONG, cENAMETOOLONG)
      , ("ENETDOWN", eNETDOWN, cENETDOWN)
      , ("ENETRESET", eNETRESET, cENETRESET)
      , ("ENETUNREACH", eNETUNREACH, cENETUNREACH)
      , ("ENOBUFS", eNOBUFS, cENOBUFS)
      , ("ENOLCK", eNOLCK, cENOLCK)
      , ("ENOPROTOOPT", eNOPROTOOPT, cENOPROTOOPT)
      , ("ENOSYS", eNOSYS, cENOSYS)
      , ("ENOTCONN", eNOTCONN, cENOTCONN)
      , ("ENOTEMPTY", eNOTEMPTY, cENOTEMPTY)
      , ("ENOTSOCK", eNOTSOCK, cENOTSOCK)
      , ("ENOTSUP", eNOTSUP, cENOTSUP)
      , ("EOPNOTSUPP", eOPNOTSUPP, cEOPNOTSUPP)
      , ("EPERM", ePERM, cEPERM)
      , ("EPIPE", ePIPE, cEPIPE)
      , ("EPROTO", ePROTO, cEPROTO)
      , ("EPROTONOSUPPORT", ePROTONOSUPPORT, cEPROTONOSUPPORT)
      , ("ESHUTDOWN", eSHUTDOWN, cESHUTDOWN)
      , ("ESTALE", eSTALE, cESTALE)
      , ("ETIMEDOUT", eTIMEDOUT, cETIMEDOUT)
      , ("EWOULDBLOCK", eWOULDBLOCK, cEWOULDBLOCK)
      , ("EXDEV", eXDEV, cEXDEV)
      ]
