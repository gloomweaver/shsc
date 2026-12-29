-- | What the I/O system of GHC is made of below handles. Packages use it for
-- file names in C and for file descriptors.
module System.Posix.Internals (FD, CFilePath, CFLock, CGroup, CLconv, CPasswd, CSigaction, CSigset, CStat, CTermios, CTm, CTms, CUtimbuf, CUtsname, c_access, c_chmod, c_close, c_creat, c_dup, c_dup2, c_fcntl_lock, c_fcntl_read, c_fcntl_write, c_fork, c_fstat, c_ftruncate, c_getpid, c_interruptible_open, c_interruptible_open_, c_isatty, c_lflag, c_link, c_lseek, c_mkfifo, c_open, c_pipe, c_read, c_s_isblk, c_s_ischr, c_s_isdir, c_s_isfifo, c_s_isreg, c_s_issock, c_safe_open, c_safe_open_, c_safe_read, c_safe_write, c_sigaddset, c_sigemptyset, c_sigprocmask, c_stat, c_tcgetattr, c_tcsetattr, c_umask, c_unlink, c_utime, c_waitpid, c_write, checkForInteriorNuls, const_echo, const_f_getfl, const_f_setfd, const_f_setfl, const_fd_cloexec, const_icanon, const_sig_block, const_sig_setmask, const_sigttou, const_tcsanow, const_vmin, const_vtime, dEFAULT_BUFFER_SIZE, fdFileSize, fdGetMode, fdStat, fdType, fileType, getEcho, get_saved_termios, hostIsThreaded, ioe_unknownfiletype, lstat, newFilePath, o_APPEND, o_BINARY, o_CREAT, o_EXCL, o_NOCTTY, o_NONBLOCK, o_RDONLY, o_RDWR, o_TRUNC, o_WRONLY, peekFilePath, peekFilePathLen, poke_c_lflag, ptr_c_cc, puts, rtsIsThreaded_, sEEK_CUR, sEEK_END, sEEK_SET, s_isblk, s_ischr, s_isdir, s_isfifo, s_isreg, s_issock, setCloseOnExec, setCooked, setEcho, setNonBlockingFD, set_saved_termios, sizeof_sigset_t, sizeof_stat, sizeof_termios, st_dev, st_ino, st_mode, st_mtime, st_size, statGetType, statGetType_maybe, tcSetAttr, throwInternalNulError, withFilePath) where

import Control.Monad (void, when)
import Data.Word (Word8)
import Foreign.C
import Foreign.Marshal.Alloc (allocaBytes, mallocBytes)
import Foreign.Marshal.Utils (copyBytes)
import Foreign.Ptr
import qualified GHC.Foreign as F
import GHC.IO.Device (IODeviceType (..))
import GHC.IO.Encoding (getFileSystemEncoding)
import GHC.IO.Exception
import System.IO (IOMode (..))
import System.Posix.Types

type FD = CInt

type CFilePath = CString

data CFLock

data CGroup

data CLconv

data CPasswd

data CSigaction

data CSigset

data CStat

data CTermios

data CTm

data CTms

data CUtimbuf

data CUtsname

foreign import ccall unsafe "hs_posix_number" number :: Int -> CInt

foreign import ccall unsafe "hs_st" st :: Ptr CStat -> Int -> IO Int

puts :: String -> IO ()
puts s = withCAStringLen s (\(p, n) -> void (c_write 1 (castPtr p) (fromIntegral n)))

-- | Runs an action with a file name for C, in the encoding of file names.
withFilePath :: FilePath -> (CString -> IO a) -> IO a
withFilePath p f = do
  e <- getFileSystemEncoding
  F.withCStringLen0 e p (\s -> checkForInteriorNuls p s >> f (fst s))

-- | As `withFilePath`, but the memory stays until `free`.
newFilePath :: FilePath -> IO CString
newFilePath p = do
  e <- getFileSystemEncoding
  s <- F.newCStringLen0 e p
  checkForInteriorNuls p s
  return (fst s)

peekFilePath :: CString -> IO FilePath
peekFilePath p = getFileSystemEncoding >>= \e -> F.peekCString e p

peekFilePathLen :: CStringLen -> IO FilePath
peekFilePathLen p = getFileSystemEncoding >>= \e -> F.peekCStringLen e p

checkForInteriorNuls :: FilePath -> CStringLen -> IO ()
checkForInteriorNuls p _ = when ('\0' `elem` p) (throwInternalNulError p)

throwInternalNulError :: FilePath -> IO a
throwInternalNulError p = ioError (IOError Nothing InvalidArgument "checkForInteriorNuls" "FilePaths must not contain internal NUL code units." Nothing (Just p))

o_RDONLY, o_WRONLY, o_RDWR, o_APPEND, o_CREAT, o_EXCL, o_TRUNC, o_NOCTTY, o_NONBLOCK, o_BINARY :: CInt
o_RDONLY = number 0
o_WRONLY = number 1
o_RDWR = number 2
o_APPEND = number 3
o_CREAT = number 4
o_EXCL = number 5
o_TRUNC = number 6
o_NOCTTY = number 7
o_NONBLOCK = number 8
o_BINARY = 0

sEEK_CUR, sEEK_SET, sEEK_END :: CInt
sEEK_CUR = number 9
sEEK_SET = number 10
sEEK_END = number 11

const_echo, const_tcsanow, const_icanon, const_vmin, const_vtime, const_sigttou, const_sig_block, const_sig_setmask, const_f_getfl, const_f_setfl, const_f_setfd :: CInt
const_echo = number 12
const_tcsanow = number 13
const_icanon = number 14
const_vmin = number 15
const_vtime = number 16
const_sigttou = number 17
const_sig_block = number 18
const_sig_setmask = number 19
const_f_getfl = number 20
const_f_setfl = number 21
const_f_setfd = number 22

const_fd_cloexec :: CLong
const_fd_cloexec = fromIntegral (number 23)

sizeof_stat, sizeof_termios, sizeof_sigset_t :: Int
sizeof_stat = fromIntegral (number 24)
sizeof_termios = fromIntegral (number 25)
sizeof_sigset_t = fromIntegral (number 26)

dEFAULT_BUFFER_SIZE :: Int
dEFAULT_BUFFER_SIZE = 8192

c_s_isreg, c_s_isdir, c_s_ischr, c_s_isblk, c_s_isfifo, c_s_issock :: CMode -> CInt
c_s_isreg = ofType 28
c_s_isdir = ofType 29
c_s_ischr = ofType 30
c_s_isblk = ofType 31
c_s_isfifo = ofType 32
c_s_issock = ofType 33

ofType :: Int -> CMode -> CInt
ofType n m = if m `quot` low `rem` 16 == fromIntegral (number n) `quot` low then 1 else 0
  where
    -- The type is in the four bits of `S_IFMT`.
    low = fromIntegral (number 27) `quot` 15

s_isreg, s_isdir, s_ischr, s_isblk, s_isfifo, s_issock :: CMode -> Bool
s_isreg m = c_s_isreg m /= 0
s_isdir m = c_s_isdir m /= 0
s_ischr m = c_s_ischr m /= 0
s_isblk m = c_s_isblk m /= 0
s_isfifo m = c_s_isfifo m /= 0
s_issock m = c_s_issock m /= 0

st_mode :: Ptr CStat -> IO CMode
st_mode p = fromIntegral <$> st p 0

st_dev :: Ptr CStat -> IO CDev
st_dev p = fromIntegral <$> st p 1

st_ino :: Ptr CStat -> IO CIno
st_ino p = fromIntegral <$> st p 2

st_size :: Ptr CStat -> IO COff
st_size p = fromIntegral <$> st p 3

st_mtime :: Ptr CStat -> IO CTime
st_mtime p = fromIntegral <$> st p 4

statGetType_maybe :: Ptr CStat -> IO (Maybe IODeviceType)
statGetType_maybe p = do
  m <- st_mode p
  return
    ( if s_isdir m
        then Just Directory
        else
          if s_isfifo m || s_issock m || s_ischr m
            then Just Stream
            else if s_isreg m then Just RegularFile else if s_isblk m then Just RawDevice else Nothing
    )

statGetType :: Ptr CStat -> IO IODeviceType
statGetType p = statGetType_maybe p >>= maybe (ioError ioe_unknownfiletype) return

ioe_unknownfiletype :: IOException
ioe_unknownfiletype = IOError Nothing UnsupportedOperation "fdType" "unknown file type" Nothing Nothing

-- | What a descriptor refers to, and where that file is.
fdStat :: FD -> IO (IODeviceType, CDev, CIno)
fdStat fd = allocaBytes sizeof_stat $ \p -> do
  throwErrnoIfMinus1Retry_ "fdType" (c_fstat fd p)
  (,,) <$> statGetType p <*> st_dev p <*> st_ino p

fdType :: FD -> IO IODeviceType
fdType fd = (\(t, _, _) -> t) <$> fdStat fd

fileType :: FilePath -> IO IODeviceType
fileType f = allocaBytes sizeof_stat $ \p -> withFilePath f $ \n -> do
  throwErrnoIfMinus1Retry_ "fileType" (c_stat n p)
  statGetType p

fdFileSize :: FD -> IO Integer
fdFileSize fd = allocaBytes sizeof_stat $ \p -> do
  throwErrnoIfMinus1Retry_ "fileSize" (c_fstat fd p)
  m <- st_mode p
  if s_isreg m then toInteger <$> st_size p else return (-1)

-- | How a descriptor was opened.
fdGetMode :: FD -> IO IOMode
fdGetMode fd = do
  n <- throwErrnoIfMinus1Retry "fdGetMode" (c_fcntl_read fd const_f_getfl)
  let way = n `rem` 4
      append = n `quot` o_APPEND `rem` 2 == 1
  return (if way == o_RDONLY then ReadMode else if append then AppendMode else if way == o_WRONLY then WriteMode else ReadWriteMode)

setCloseOnExec :: FD -> IO ()
setCloseOnExec fd = throwErrnoIfMinus1_ "setCloseOnExec" (c_fcntl_write fd const_f_setfd const_fd_cloexec)

setNonBlockingFD :: FD -> Bool -> IO ()
setNonBlockingFD fd on = do
  n <- throwErrnoIfMinus1Retry "setNonBlockingFD" (c_fcntl_read fd const_f_getfl)
  let is = n `quot` o_NONBLOCK `rem` 2 == 1
  when (is /= on) (void (c_fcntl_write fd const_f_setfl (fromIntegral (if on then n + o_NONBLOCK else n - o_NONBLOCK))))

setEcho :: FD -> Bool -> IO ()
setEcho fd on = tcSetAttr fd (\p -> c_lflag p >>= poke_c_lflag p . setBits (fromIntegral const_echo) on)

getEcho :: FD -> IO Bool
getEcho fd = tcSetAttr fd (\p -> (\f -> f `quot` fromIntegral const_echo `rem` 2 == 1) <$> c_lflag p)

setCooked :: FD -> Bool -> IO ()
setCooked fd on = tcSetAttr fd $ \p -> do
  c_lflag p >>= poke_c_lflag p . setBits (fromIntegral const_icanon) on
  when (not on) $ do
    c <- ptr_c_cc p
    copyByte c (fromIntegral const_vmin) 1
    copyByte c (fromIntegral const_vtime) 0
  where
    copyByte :: Ptr Word8 -> Int -> CInt -> IO ()
    copyByte c i x = withByte x (\q -> copyBytes (c `plusPtr` i) q 1)
    withByte x k = allocaBytes 1 (\q -> c_memset q x 1 >> k q)

setBits :: CTcflag -> Bool -> CTcflag -> CTcflag
setBits b on f
  | on == (f `quot` b `rem` 2 == 1) = f
  | on = f + b
  | otherwise = f - b

-- | Changes how a terminal behaves. The first time its settings are kept, see
-- `get_saved_termios`.
tcSetAttr :: FD -> (Ptr CTermios -> IO a) -> IO a
tcSetAttr fd f = allocaBytes sizeof_termios $ \p -> do
  throwErrnoIfMinus1Retry_ "tcSetAttr" (c_tcgetattr fd p)
  when (fd <= 2) $ do
    old <- get_saved_termios fd
    when (old == nullPtr) $ do
      q <- mallocBytes sizeof_termios
      copyBytes q p sizeof_termios
      set_saved_termios fd q
  allocaBytes sizeof_sigset_t $ \new -> allocaBytes sizeof_sigset_t $ \old -> do
    -- Otherwise a program in the background would be stopped here.
    throwErrnoIfMinus1_ "sigemptyset" (c_sigemptyset new)
    throwErrnoIfMinus1_ "sigaddset" (c_sigaddset new const_sigttou)
    throwErrnoIfMinus1_ "sigprocmask" (c_sigprocmask const_sig_block new old)
    r <- f p
    throwErrnoIfMinus1Retry_ "tcSetAttr" (c_tcsetattr fd const_tcsanow p)
    throwErrnoIfMinus1_ "sigprocmask" (c_sigprocmask const_sig_setmask old nullPtr)
    return r

hostIsThreaded :: Bool
hostIsThreaded = False

rtsIsThreaded_ :: Int
rtsIsThreaded_ = 0

foreign import ccall unsafe "memset" c_memset :: Ptr Word8 -> CInt -> CSize -> IO (Ptr Word8)

foreign import ccall unsafe "access" c_access :: CString -> CInt -> IO CInt

foreign import ccall unsafe "chmod" c_chmod :: CString -> CMode -> IO CInt

foreign import ccall unsafe "close" c_close :: CInt -> IO CInt

foreign import ccall unsafe "creat" c_creat :: CString -> CMode -> IO CInt

foreign import ccall unsafe "dup" c_dup :: CInt -> IO CInt

foreign import ccall unsafe "dup2" c_dup2 :: CInt -> CInt -> IO CInt

foreign import ccall unsafe "hs_fstat" c_fstat :: CInt -> Ptr CStat -> IO CInt

foreign import ccall unsafe "hs_stat" c_stat :: CFilePath -> Ptr CStat -> IO CInt

foreign import ccall unsafe "hs_lstat" lstat :: CFilePath -> Ptr CStat -> IO CInt

foreign import ccall unsafe "isatty" c_isatty :: CInt -> IO CInt

foreign import ccall unsafe "lseek" c_lseek :: CInt -> COff -> CInt -> IO COff

foreign import ccall unsafe "hs_open_mode" c_open :: CFilePath -> CInt -> CMode -> IO CInt

foreign import ccall safe "hs_open_mode" c_safe_open :: CFilePath -> CInt -> CMode -> IO CInt

foreign import ccall safe "hs_open_mode" c_safe_open_ :: CFilePath -> CInt -> CMode -> IO CInt

foreign import ccall interruptible "hs_open_mode" c_interruptible_open :: CFilePath -> CInt -> CMode -> IO CInt

foreign import ccall interruptible "hs_open_mode" c_interruptible_open_ :: CFilePath -> CInt -> CMode -> IO CInt

foreign import ccall unsafe "read" c_read :: CInt -> Ptr Word8 -> CSize -> IO CSsize

foreign import ccall safe "read" c_safe_read :: CInt -> Ptr Word8 -> CSize -> IO CSsize

foreign import ccall unsafe "write" c_write :: CInt -> Ptr Word8 -> CSize -> IO CSsize

foreign import ccall safe "write" c_safe_write :: CInt -> Ptr Word8 -> CSize -> IO CSsize

foreign import ccall unsafe "ftruncate" c_ftruncate :: CInt -> COff -> IO CInt

foreign import ccall unsafe "unlink" c_unlink :: CString -> IO CInt

foreign import ccall unsafe "getpid" c_getpid :: IO CPid

foreign import ccall unsafe "umask" c_umask :: CMode -> IO CMode

foreign import ccall unsafe "hs_fcntl" c_fcntl_write :: CInt -> CInt -> CLong -> IO CInt

foreign import ccall unsafe "hs_fcntl" fcntl0 :: CInt -> CInt -> CLong -> IO CInt

foreign import ccall unsafe "hs_fcntl" c_fcntl_lock :: CInt -> CInt -> Ptr CFLock -> IO CInt

c_fcntl_read :: CInt -> CInt -> IO CInt
c_fcntl_read fd what = fcntl0 fd what 0

foreign import ccall unsafe "fork" c_fork :: IO CPid

foreign import ccall unsafe "link" c_link :: CString -> CString -> IO CInt

foreign import ccall unsafe "hs_mkfifo" c_mkfifo :: CString -> CMode -> IO CInt

foreign import ccall unsafe "pipe" c_pipe :: Ptr CInt -> IO CInt

foreign import ccall unsafe "hs_sigemptyset" c_sigemptyset :: Ptr CSigset -> IO CInt

foreign import ccall unsafe "hs_sigaddset" c_sigaddset :: Ptr CSigset -> CInt -> IO CInt

foreign import ccall unsafe "sigprocmask" c_sigprocmask :: CInt -> Ptr CSigset -> Ptr CSigset -> IO CInt

foreign import ccall unsafe "tcgetattr" c_tcgetattr :: CInt -> Ptr CTermios -> IO CInt

foreign import ccall unsafe "tcsetattr" c_tcsetattr :: CInt -> CInt -> Ptr CTermios -> IO CInt

foreign import ccall unsafe "utime" c_utime :: CString -> Ptr CUtimbuf -> IO CInt

foreign import ccall unsafe "waitpid" c_waitpid :: CPid -> Ptr CInt -> CInt -> IO CPid

foreign import ccall unsafe "hs_lflag" c_lflag :: Ptr CTermios -> IO CTcflag

foreign import ccall unsafe "hs_set_lflag" poke_c_lflag :: Ptr CTermios -> CTcflag -> IO ()

foreign import ccall unsafe "hs_cc" ptr_c_cc :: Ptr CTermios -> IO (Ptr Word8)

foreign import ccall unsafe "hs_saved_termios" get_saved_termios :: CInt -> IO (Ptr CTermios)

foreign import ccall unsafe "hs_save_termios" set_saved_termios :: CInt -> Ptr CTermios -> IO ()
