module Errno where

import Control.Concurrent
import Foreign.C.Error
import System.Mem

spin :: Int -> Int
spin 0 = 0
spin n = spin (n - 1)

main :: IO ()
main = do
  print $ any isValidErrno [eOK, e2BIG, eACCES, eADDRINUSE, eADDRNOTAVAIL, eADV, eAFNOSUPPORT, eAGAIN,
    eALREADY, eBADF, eBADMSG, eBADRPC, eBUSY, eCHILD, eCOMM, eCONNABORTED,
    eCONNREFUSED, eCONNRESET, eDEADLK, eDESTADDRREQ, eDIRTY, eDOM, eDQUOT,
    eEXIST, eFAULT, eFBIG, eFTYPE, eHOSTDOWN, eHOSTUNREACH, eIDRM, eILSEQ,
    eINPROGRESS, eINTR, eINVAL, eIO, eISCONN, eISDIR, eLOOP, eMFILE, eMLINK,
    eMSGSIZE, eMULTIHOP, eNAMETOOLONG, eNETDOWN, eNETRESET, eNETUNREACH,
    eNFILE, eNOBUFS, eNODATA, eNODEV, eNOENT, eNOEXEC, eNOLCK, eNOLINK,
    eNOMEM, eNOMSG, eNONET, eNOPROTOOPT, eNOSPC, eNOSR, eNOSTR, eNOSYS,
    eNOTBLK, eNOTCONN, eNOTDIR, eNOTEMPTY, eNOTSOCK, eNOTSUP, eNOTTY, eNXIO,
    eOPNOTSUPP, ePERM, ePFNOSUPPORT, ePIPE, ePROCLIM, ePROCUNAVAIL,
    ePROGMISMATCH, ePROGUNAVAIL, ePROTO, ePROTONOSUPPORT, ePROTOTYPE,
    eRANGE, eREMCHG, eREMOTE, eROFS, eRPCMISMATCH, eRREMOTE, eSHUTDOWN,
    eSOCKTNOSUPPORT, eSPIPE, eSRCH, eSRMNT, eSTALE, eTIME, eTIMEDOUT,
    eTOOMANYREFS, eTXTBSY, eUSERS, eWOULDBLOCK, eXDEV]

  -- Child starts with errno 0, and yield / MVar / GC / preemption preserve per-thread errno.
  setErrno (Errno 42)
  mvStart <- newEmptyMVar
  mvDone <- newEmptyMVar
  _ <- forkIO $ do
    e0 <- getErrno
    setErrno (Errno 99)
    putMVar mvStart ()
    yield
    e1 <- getErrno
    spin 200000 `seq` return ()
    performGC
    e2 <- getErrno
    putMVar mvDone (e0 == Errno 0, e1 == Errno 99, e2 == Errno 99)

  takeMVar mvStart
  eMain1 <- getErrno
  yield
  spin 200000 `seq` return ()
  performGC
  eMain2 <- getErrno
  threadDelay 1000
  eMain3 <- getErrno
  childRes <- takeMVar mvDone
  print (eMain1 == Errno 42, eMain2 == Errno 42, eMain3 == Errno 42)
  print childRes
