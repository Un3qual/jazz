{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Executable identity is independent of human-readable profiling labels.
module Jazz.Compiler.Runtime.Callable
  ( RuntimeCallableIdentity (..),
    runtimeCallableDisplayName,
  )
where

import Control.DeepSeq (NFData)
import Data.Ord (comparing)
import Data.Text (Text)
import qualified Data.Text as Text
import GHC.Generics (Generic)
import Jazz.Compiler.BuiltinCatalog (BuiltinSymbol, builtinSymbolName)
import Jazz.Compiler.Identity (BinderId, CapabilityMethodKey)
import Jazz.Compiler.Name (ResolvedName, renderName)

data RuntimeCallableIdentity
  = RootCallable
  | ClosureCallable BinderId Text Int Text
  | BuiltinCallable BuiltinSymbol
  | ConstructorCallable ResolvedName
  | MethodCallable CapabilityMethodKey Text
  | HostCallable Text
  deriving stock (Show, Generic)
  deriving anyclass (NFData)

-- Repeated invocations and inherited defaults share a body identity. Labels and
-- parameter spellings cannot merge distinct bodies or split an existing body.
data CallableKey
  = RootKey
  | ClosureKey BinderId Int
  | BuiltinKey BuiltinSymbol
  | ConstructorKey ResolvedName
  | MethodKey CapabilityMethodKey
  | HostKey Text
  deriving stock (Eq, Ord)

callableKey :: RuntimeCallableIdentity -> CallableKey
callableKey identity = case identity of
  RootCallable -> RootKey
  ClosureCallable binder _ stage _ -> ClosureKey binder stage
  BuiltinCallable builtin -> BuiltinKey builtin
  ConstructorCallable constructor -> ConstructorKey constructor
  MethodCallable method _ -> MethodKey method
  HostCallable operation -> HostKey operation

instance Eq RuntimeCallableIdentity where
  left == right = callableKey left == callableKey right

instance Ord RuntimeCallableIdentity where
  compare = comparing callableKey

runtimeCallableDisplayName :: RuntimeCallableIdentity -> Text
runtimeCallableDisplayName identity = case identity of
  RootCallable -> "root Jazz runtime"
  ClosureCallable _ name stage parameter ->
    "function " <> name <> " [stage " <> Text.pack (show stage) <> ", parameter " <> parameter <> "]"
  BuiltinCallable builtin -> "builtin " <> builtinSymbolName builtin
  ConstructorCallable constructor -> "constructor " <> renderName constructor
  MethodCallable _ name -> "method " <> name
  HostCallable operation -> "host " <> operation
