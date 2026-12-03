{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Stable metadata for every published Jazz diagnostic code.
module Jazz.Compiler.Diagnostics.Catalog
  ( DiagnosticCode,
    DiagnosticSeverity (..),
    ErrorCode (..),
    WarningCategory (..),
    allWarningCategories,
    diagnosticCodeText,
    diagnosticCodeWarningCategory,
    errorCode,
    lookupWarningCategory,
    warningCode,
    warningToken,
  )
where

import Control.DeepSeq (NFData)
import Data.Text (Text)
import qualified Data.Text as Text
import GHC.Generics (Generic)

-- | Published native-error identities. Constructor names deliberately match
-- the stable user-facing spelling while 'DiagnosticCode' keeps the sum of
-- error and warning identities opaque.
data ErrorCode
  = E0001
  | E0002
  | E0003
  | E1001
  | E1002
  | E1004
  | -- E1005/E1006 retired: overlap belongs to checking; surface validation uses E1011.
    E1007
  | E1010
  | E1011
  | E2001
  | E2002
  | E2003
  | E2005
  | E2006
  | E2007
  | E2009
  | -- E2010 retired: a missing operator binding is an unbound name at resolution.
    E2011
  | E2012
  | E2013
  | E2014
  | E2015
  | E2016
  | E2017
  | E2018
  | E2019
  | E2020
  | E2021
  | E3001
  | E3009
  | E3010
  | E3020
  | E3021
  | E3022
  | E3024
  | E3025
  | E3030
  | E3031
  | E4001
  | E4002
  | E4003
  | E4004
  | E4005
  | E4006
  | E4007
  | E4008
  | E4009
  | E4011
  | E4012
  | E4013
  | E4014
  | E4015
  | E4016
  | E5001
  | E5002
  | E5003
  | E5004
  | E5005
  | E5006
  deriving stock (Bounded, Enum, Eq, Generic, Ord, Show)
  deriving anyclass (NFData)

-- | User-visible warning families. Tokens and codes are compatibility
-- contracts once published.
data WarningCategory
  = ShadowingOuterScope
  | UnusedBinding
  deriving stock (Bounded, Enum, Eq, Generic, Ord, Show)
  deriving anyclass (NFData)

-- | Effective severity used by the shared diagnostic model.
data DiagnosticSeverity
  = SeverityWarning
  | SeverityError
  deriving stock (Eq, Generic, Ord, Show)
  deriving anyclass (NFData)

-- | Opaque union of native-error and warning identities.
data DiagnosticCode
  = NativeErrorCode ErrorCode
  | ConfigurableWarningCode WarningCategory
  deriving stock (Eq, Generic, Ord, Show)
  deriving anyclass (NFData)

allWarningCategories :: [WarningCategory]
allWarningCategories = [minBound .. maxBound]

diagnosticCodeText :: DiagnosticCode -> Text
diagnosticCodeText code =
  case code of
    NativeErrorCode nativeCode -> Text.pack (show nativeCode)
    ConfigurableWarningCode category -> formatCode 'W' (warningCategoryCodeNumber category)

diagnosticCodeWarningCategory :: DiagnosticCode -> Maybe WarningCategory
diagnosticCodeWarningCategory code = case code of
  NativeErrorCode _ -> Nothing
  ConfigurableWarningCode category -> Just category

-- Warning codes are a published compatibility contract and therefore remain
-- independent of constructor order.
warningCategoryCodeNumber :: WarningCategory -> Int
warningCategoryCodeNumber category =
  case category of
    ShadowingOuterScope -> 2
    UnusedBinding -> 3

errorCode :: ErrorCode -> DiagnosticCode
errorCode = NativeErrorCode

warningCode :: WarningCategory -> DiagnosticCode
warningCode = ConfigurableWarningCode

warningToken :: WarningCategory -> Text
warningToken category =
  case category of
    ShadowingOuterScope -> "shadowing-outer-scope"
    UnusedBinding -> "unused-binding"

-- | Case-insensitive warning token lookup shared by CLI, environment, and file
-- configuration parsing.
lookupWarningCategory :: Text -> Maybe WarningCategory
lookupWarningCategory rawToken =
  lookup
    normalizedToken
    [ (warningToken category, category)
    | category <- allWarningCategories
    ]
  where
    normalizedToken = Text.toLower (Text.strip rawToken)

formatCode :: Char -> Int -> Text
formatCode prefix number =
  Text.singleton prefix
    <> Text.justifyRight 4 '0' (Text.pack (show number))
