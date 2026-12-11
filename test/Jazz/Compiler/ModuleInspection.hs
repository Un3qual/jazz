-- | Single-unit inspection for tests of interfaces, ranges and emitted dictionaries.
module Jazz.Compiler.ModuleInspection (CompiledModule (..), compileResolvedModule) where

import Control.Monad.Trans.State.Strict (State)
import Data.Void (Void)
import Jazz.Compiler.Checking (checkResolvedModule, checkedModuleInterface)
import Jazz.Compiler.Checking.Result (CheckResult (..))
import Jazz.Compiler.Diagnostics.Warnings (defaultWarningSettings)
import Jazz.Compiler.Lowering (LoweredScope, ProgramLoweringState, lowerScope)
import Jazz.Compiler.Modules.Compiler (lowerChecked)
import Jazz.Compiler.Modules.Interface (ModuleInterface, emptyCompileInputs)
import Jazz.Compiler.Modules.Resolved (ResolvedModule)
import Jazz.Compiler.SemanticDeclarations (DeclarationEnvironment)

data CompiledModule = CompiledModule
  { compiledModuleInterface :: !ModuleInterface,
    compiledModuleScope :: !LoweredScope
  }

compileResolvedModule ::
  DeclarationEnvironment Void -> ResolvedModule -> State ProgramLoweringState (CheckResult CompiledModule)
compileResolvedModule imported resolved =
  case checkResolvedModule (emptyCompileInputs defaultWarningSettings) False imported resolved of
    CheckRejected reports -> pure (CheckRejected reports)
    CheckComplete reports checked ->
      CheckComplete reports . CompiledModule (checkedModuleInterface checked) <$> lowerChecked lowerScope checked
