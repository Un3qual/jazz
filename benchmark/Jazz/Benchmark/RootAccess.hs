{-# LANGUAGE DataKinds #-}

module Jazz.Benchmark.RootAccess (rootAccessBenchmarks) where

import Control.DeepSeq (NFData, force)
import Control.Exception (evaluate)
import Data.Functor.Identity (Identity (..))
import Jazz.Compiler.AST
  ( Expr (..),
    FrontendPhase (Resolved),
    Literal (..),
    Pattern (..),
    Statement (..),
    exprNodeL,
    expressionNode,
    patternNode,
    patternNodeL,
    statementNode,
    statementNodeL,
  )
import Jazz.Compiler.SourceSpan (SourceSpan (spanLine), pointSpan)
import Test.Tasty.Bench (Benchmark, bench, bgroup, env, nf)

-- Force inputs before timing. Updates force the resulting AST, so required
-- output allocation remains visible instead of being fused into a scalar read.
rootAccessBenchmarks :: Benchmark
rootAccessBenchmarks =
  bgroup
    "root-access"
    [ nodeBenchmarks "expression" (spanLine . expressionNode) (runIdentity . exprNodeL increment) expressions,
      nodeBenchmarks "pattern" (spanLine . patternNode) (runIdentity . patternNodeL increment) patterns,
      nodeBenchmarks
        "statement"
        (spanLine . statementNode)
        (runIdentity . statementNodeL increment)
        statements
    ]

nodeBenchmarks :: (NFData a) => String -> (a -> Int) -> (a -> a) -> [a] -> Benchmark
nodeBenchmarks label rootValue update values =
  env (evaluate (force values)) $ \nodes ->
    bgroup
      label
      [ bench "read-2000" (nf (sum . map rootValue) nodes),
        bench "update-2000" (nf (map update) nodes)
      ]

increment :: SourceSpan -> Identity SourceSpan
increment at = Identity (pointSpan (spanLine at + 1) 1)

expressions :: [Expr 'Resolved]
expressions =
  [ if even identifier
      then ELit (pointSpan (identifier + 1) 1) (LInt 0)
      else EList (pointSpan (identifier + 1) 1) []
  | identifier <- [0 .. 1999]
  ]

patterns :: [Pattern 'Resolved]
patterns =
  [ if even identifier
      then PWildcard (pointSpan (identifier + 1) 1)
      else PLiteral (pointSpan (identifier + 1) 1) (Left True)
  | identifier <- [0 .. 1999]
  ]

statements :: [Statement]
statements = [SExpr (pointSpan (identifier + 1) 1) (ELit (pointSpan 1 1) (LInt 0)) | identifier <- [0 .. 1999]]
