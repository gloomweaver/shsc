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
    alreadyInUseErrorType,
    fullErrorType,
    resourceVanishedErrorType,
    isResourceVanishedError,
    isAlreadyExistsErrorType,
    isDoesNotExistErrorType,
    isAlreadyInUseErrorType,
    isFullErrorType,
    isEOFErrorType,
    isIllegalOperationErrorType,
    isPermissionErrorType,
    isUserErrorType,
    isResourceVanishedErrorType,
    ioeSetErrorType,
    ioeSetHandle,
  )
where

import Shsc.Base

tryIOError :: IO a -> IO (Either IOError a)
tryIOError = try

modifyIOError :: (IOError -> IOError) -> IO a -> IO a
modifyIOError f io = catch io (\e -> ioError (f e))

mkIOError :: IOErrorType -> String -> Maybe Handle -> Maybe FilePath -> IOError
mkIOError t loc h f = IOError h t loc "" Nothing f

annotateIOError :: IOError -> String -> Maybe Handle -> Maybe FilePath -> IOError
annotateIOError (IOError h t _ s c f) loc h' f' = IOError (h <|> h') t loc s c (f <|> f')

ioeGetErrorType :: IOError -> IOErrorType
ioeGetErrorType (IOError _ t _ _ _ _) = t

isAlreadyExistsError, isDoesNotExistError, isAlreadyInUseError, isFullError, isEOFError, isIllegalOperation, isPermissionError, isUserError, isResourceVanishedError :: IOError -> Bool
isAlreadyExistsError = (== AlreadyExists) . ioeGetErrorType
isDoesNotExistError = (== NoSuchThing) . ioeGetErrorType
isAlreadyInUseError = (== ResourceBusy) . ioeGetErrorType
isFullError = (== ResourceExhausted) . ioeGetErrorType
isResourceVanishedError = (== ResourceVanished) . ioeGetErrorType
isEOFError = (== EOF) . ioeGetErrorType
isIllegalOperation = (== IllegalOperation) . ioeGetErrorType
isPermissionError = (== PermissionDenied) . ioeGetErrorType
isUserError = (== UserError) . ioeGetErrorType

alreadyExistsErrorType, doesNotExistErrorType, eofErrorType, illegalOperationErrorType, permissionErrorType, userErrorType, alreadyInUseErrorType, fullErrorType, resourceVanishedErrorType :: IOErrorType
alreadyExistsErrorType = AlreadyExists
doesNotExistErrorType = NoSuchThing
eofErrorType = EOF
illegalOperationErrorType = IllegalOperation
permissionErrorType = PermissionDenied
userErrorType = UserError
alreadyInUseErrorType = ResourceBusy
fullErrorType = ResourceExhausted
resourceVanishedErrorType = ResourceVanished

isAlreadyExistsErrorType, isDoesNotExistErrorType, isAlreadyInUseErrorType, isFullErrorType, isEOFErrorType, isIllegalOperationErrorType, isPermissionErrorType, isUserErrorType, isResourceVanishedErrorType :: IOErrorType -> Bool
isAlreadyExistsErrorType = (== AlreadyExists)
isDoesNotExistErrorType = (== NoSuchThing)
isAlreadyInUseErrorType = (== ResourceBusy)
isFullErrorType = (== ResourceExhausted)
isEOFErrorType = (== EOF)
isIllegalOperationErrorType = (== IllegalOperation)
isPermissionErrorType = (== PermissionDenied)
isUserErrorType = (== UserError)
isResourceVanishedErrorType = (== ResourceVanished)

ioeSetErrorType :: IOError -> IOErrorType -> IOError
ioeSetErrorType e t = e {ioe_type = t}

ioeSetHandle :: IOError -> Handle -> IOError
ioeSetHandle e h = e {ioe_handle = Just h}

ioeGetLocation, ioeGetErrorString :: IOError -> String
ioeGetLocation (IOError _ _ l _ _ _) = l
ioeGetErrorString (IOError _ t _ s _ _) = if t == UserError then s else show t

ioeGetHandle :: IOError -> Maybe Handle
ioeGetHandle (IOError h _ _ _ _ _) = h

ioeGetFileName :: IOError -> Maybe FilePath
ioeGetFileName (IOError _ _ _ _ _ f) = f

ioeSetErrorString, ioeSetLocation, ioeSetFileName :: IOError -> String -> IOError
ioeSetErrorString (IOError h t l _ c f) s = IOError h t l s c f
ioeSetLocation (IOError h t _ s c f) l = IOError h t l s c f
ioeSetFileName (IOError h t l s c _) f = IOError h t l s c (Just f)
