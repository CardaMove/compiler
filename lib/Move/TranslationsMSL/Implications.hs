module Move.TranslationsMSL.Implications (rewriteImplications) where

import Data.Generics.Uniplate.Data (transformBi)
import Move.AST
import Move.Translations.Utils (parenthesise)

-- |
-- MSL implication lowering pass (doc/msl.md, step 6), to be run after `translatePolymorphismInSpecs` and before
-- the conversion to IR specification language (`convertSpecsToIR`). Inside every spec block of modules and scripts, each `p ==> q` (`BinaryOpExprExpr (Implies p q)`,
-- written by the user or created by `inlineSpecSchemas` for `include p ==> S`) becomes `!(p) || q`, so that the
-- following passes and the Aiken generator never see `Implies`.
--
-- The rewriting is bottom-up (`transformBi`), so nested implications are lowered from the inside out:
-- `a ==> b ==> c` (left-associative) becomes `!(!(a) || b) || c`. The premise is wrapped in parentheses
-- (`parenthesise`) unless it already is, since the Aiken generator adds none of its own; `q` needs none, since `||`
-- is the lowest operator left once `==>` is gone. Top levels other than spec blocks are left unchanged.
-- No scope and no UUID are needed, and schema blocks are accepted (no annotation is read)
rewriteImplications :: [Root] -> [Root]
rewriteImplications = map rewriteRoot
  where
    -- Rewrites the spec blocks among the top levels of a root
    rewriteRoot (RModule rModule@Module {moduleTopLevels}) = RModule rModule {moduleTopLevels = map rewriteTopLevel moduleTopLevels}
    rewriteRoot (RScript rScript@Script {scriptTopLevels}) = RScript rScript {scriptTopLevels = map rewriteTopLevel scriptTopLevels}

-- |
-- Lowers the implications of a single top level if it is a spec block (function spec or schema); every other
-- top level is left unchanged
rewriteTopLevel :: TopLevel -> TopLevel
rewriteTopLevel (TopLevelSpecBlock specBlock) = TopLevelSpecBlock $ transformBi lowerImplication specBlock
rewriteTopLevel topLevel = topLevel

-- |
-- Rewrites a single implication `p ==> q` as `!(p) || q`, the premise parenthesised unless it already is;
-- every other expression is left unchanged
lowerImplication :: Expr -> Expr
lowerImplication (BinaryOpExprExpr (Implies premise conclusion)) =
  BinaryOpExprExpr $ Or (UnaryOpExpr $ Negation $ parenthesise premise) conclusion
lowerImplication expr = expr
