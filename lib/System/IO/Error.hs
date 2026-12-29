{-# LANGUAGE NoImplicitPrelude #-}

-- | Errors of 'IO': telling them apart, and making them.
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

-- | Like 'try', for errors of 'IO' only.
tryIOError :: IO a -> IO (Either IOError a)
tryIOError = try

-- | Changes the errors that an action throws.
modifyIOError :: (IOError -> IOError) -> IO a -> IO a
modifyIOError f io = catch io (\e -> ioError (f e))

-- | Makes an error from its kind, a place, and perhaps a file.
mkIOError :: IOErrorType -> String -> Maybe Handle -> Maybe FilePath -> IOError
mkIOError t loc h f = IOError h t loc "" Nothing f

annotateIOError :: IOError -> String -> Maybe Handle -> Maybe FilePath -> IOError
annotateIOError (IOError h t _ s c f) loc h' f' = IOError (h <|> h') t loc s c (f <|> f')

ioeGetErrorType :: IOError -> IOErrorType
ioeGetErrorType (IOError _ t _ _ _ _) = t

isAlreadyInUseError, isFullError, isIllegalOperation, isResourceVanishedError :: IOError -> Bool
-- | Was something there already?
isAlreadyExistsError :: IOError -> Bool
isAlreadyExistsError = (== AlreadyExists) . ioeGetErrorType

-- | Was something missing, such as a file?
isDoesNotExistError :: IOError -> Bool
isDoesNotExistError = (== NoSuchThing) . ioeGetErrorType

isAlreadyInUseError = (== ResourceBusy) . ioeGetErrorType

isFullError = (== ResourceExhausted) . ioeGetErrorType

isResourceVanishedError = (== ResourceVanished) . ioeGetErrorType

-- | Was the end of the input reached?
isEOFError :: IOError -> Bool
isEOFError = (== EOF) . ioeGetErrorType

isIllegalOperation = (== IllegalOperation) . ioeGetErrorType

-- | Was something not allowed?
isPermissionError :: IOError -> Bool
isPermissionError = (== PermissionDenied) . ioeGetErrorType

-- | Was it made with 'userError'?
isUserError :: IOError -> Bool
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

ioeGetLocation :: IOError -> String
ioeGetLocation (IOError _ _ l _ _ _) = l

-- | The message of the error.
ioeGetErrorString :: IOError -> String
ioeGetErrorString (IOError _ t _ s _ _) = if t == UserError then s else show t

ioeGetHandle :: IOError -> Maybe Handle
ioeGetHandle (IOError h _ _ _ _ _) = h

-- | The file the error is about.
ioeGetFileName :: IOError -> Maybe FilePath
ioeGetFileName (IOError _ _ _ _ _ f) = f

ioeSetErrorString, ioeSetLocation, ioeSetFileName :: IOError -> String -> IOError
ioeSetErrorString (IOError h t l _ c f) s = IOError h t l s c f
ioeSetLocation (IOError h t _ s c f) l = IOError h t l s c f
ioeSetFileName (IOError h t l s c _) f = IOError h t l s c (Just f)
