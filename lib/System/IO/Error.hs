{-# LANGUAGE NoImplicitPrelude #-}

module System.IO.Error
  ( IOError,
    IOErrorType,
    userError,
    mkIOError,
    annotateIOError,
    ioError,
    catchIOError,
    tryIOError,
    modifyIOError,
    isAlreadyExistsError,
    isDoesNotExistError,
    isAlreadyInUseError,
    isFullError,
    isEOFError,
    isIllegalOperation,
    isPermissionError,
    isUserError,
    ioeGetErrorType,
    ioeGetLocation,
    ioeGetErrorString,
    ioeGetHandle,
    ioeGetFileName,
    ioeSetErrorString,
    ioeSetLocation,
    ioeSetFileName,
    alreadyExistsErrorType,
    doesNotExistErrorType,
    eofErrorType,
    illegalOperationErrorType,
    permissionErrorType,
    userErrorType,
  )
where

import Shsc.Base

tryIOError :: IO a -> IO (Either IOError a)
tryIOError = try

modifyIOError :: (IOError -> IOError) -> IO a -> IO a
modifyIOError f io = catch io (\e -> ioError (f e))

mkIOError :: IOErrorType -> String -> Maybe Handle -> Maybe FilePath -> IOError
mkIOError t loc h f = IOError h t loc "" f

annotateIOError :: IOError -> String -> Maybe Handle -> Maybe FilePath -> IOError
annotateIOError (IOError h t _ s f) loc h' f' = IOError (h <|> h') t loc s (f <|> f')

ioeGetErrorType :: IOError -> IOErrorType
ioeGetErrorType (IOError _ t _ _ _) = t

isAlreadyExistsError, isDoesNotExistError, isAlreadyInUseError, isFullError, isEOFError, isIllegalOperation, isPermissionError, isUserError :: IOError -> Bool
isAlreadyExistsError = (== AlreadyExists) . ioeGetErrorType
isDoesNotExistError = (== NoSuchThing) . ioeGetErrorType
isAlreadyInUseError = (== ResourceBusy) . ioeGetErrorType
isFullError _ = False
isEOFError = (== EOF) . ioeGetErrorType
isIllegalOperation = (== IllegalOperation) . ioeGetErrorType
isPermissionError = (== PermissionDenied) . ioeGetErrorType
isUserError = (== UserError) . ioeGetErrorType

alreadyExistsErrorType, doesNotExistErrorType, eofErrorType, illegalOperationErrorType, permissionErrorType, userErrorType :: IOErrorType
alreadyExistsErrorType = AlreadyExists
doesNotExistErrorType = NoSuchThing
eofErrorType = EOF
illegalOperationErrorType = IllegalOperation
permissionErrorType = PermissionDenied
userErrorType = UserError

ioeGetLocation, ioeGetErrorString :: IOError -> String
ioeGetLocation (IOError _ _ l _ _) = l
ioeGetErrorString (IOError _ t _ s _) = if t == UserError then s else show t

ioeGetHandle :: IOError -> Maybe Handle
ioeGetHandle (IOError h _ _ _ _) = h

ioeGetFileName :: IOError -> Maybe FilePath
ioeGetFileName (IOError _ _ _ _ f) = f

ioeSetErrorString, ioeSetLocation, ioeSetFileName :: IOError -> String -> IOError
ioeSetErrorString (IOError h t l _ f) s = IOError h t l s f
ioeSetLocation (IOError h t _ s f) l = IOError h t l s f
ioeSetFileName (IOError h t l s _) f = IOError h t l s (Just f)
