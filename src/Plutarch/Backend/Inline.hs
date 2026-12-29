{-# LANGUAGE MultiWayIf #-}

-- | Inlining and beta-reduction of compiled 'RawTerm's, before code
-- generation.
--
-- The pass builds the 'AST' of the term, whose hashes tell which subterms are
-- copies of each other (copies are shared after hash-consing). It converts
-- the 'AST' into a representation with named variables, rewrites it there,
-- and rebuilds the 'RawTerm' through the 'Term' primitives, so that all
-- position trees are built by the same code as for any other 'Term'.
--
-- Copies of a subterm are rewritten the same way wherever they are, so that
-- they stay shared. Only values (variables, constants, builtins, lambdas,
-- delays and compositions) are ever substituted, so evaluation order and
-- failures are the same as without the pass. Fixpoints are never unrolled.
--
-- @since 2.0.0
module Plutarch.Backend.Inline
  ( inlineRawTerm,
  )
where

import Control.Monad.Except (runExceptT)
import Control.Monad.RWS.CPS (runRWS)
import Control.Monad.State.Strict (State, get, gets, modify', put, runState)
import Data.Kind (Type)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Vector (Vector)
import Data.Vector qualified as Vector
import Data.Vector.NonEmpty (NonEmptyVector)
import Data.Vector.NonEmpty qualified as NEVector
import Data.Word (Word64)
import Plutarch.Backend.AST
  ( AST (ASTApply, ASTCase, ASTCompose, ASTConstr, ASTDelay, ASTFix, ASTForce, ASTLam, ASTLeaf),
    Hash (Hash),
    Leaf (LBuiltin, LCompiled, LConstant, LError, LVar),
    fromRawTerm,
  )
import Plutarch.Backend.RawTerm (RawTerm)
import Plutarch.Backend.Term
  ( InliningMode (AggressiveInlining, NoInlining),
    PDelayed,
    SomeTerm (SomeTerm),
    Term (asRawTerm),
    TermEnv (TermEnv),
    TermError,
  )
import Plutarch.Backend.UPLC (UPLCTerm)
import Plutarch.Primitive.Singular ((:~>))
import Plutarch.Primitive.Term
  ( papp,
    pcompose,
    pdelay,
    perror,
    pfix,
    pforce,
    plam',
    punsafeBuiltin,
    punsafeCase,
    punsafeCoerce,
    punsafeCompiled,
    punsafeConstant,
    punsafeConstr,
  )
import PlutusCore (Some, ValueOf)
import PlutusCore qualified as PLC

-- | Inlines and beta-reduces functions in a compiled 'RawTerm', as allowed by
-- the 'InliningMode' of the environment.
--
-- @since 2.0.0
inlineRawTerm :: TermEnv -> RawTerm () -> Either TermError (RawTerm ())
inlineRawTerm env@(TermEnv _ _ mode) rt = case mode of
  NoInlining -> Right rt
  _ ->
    let named = fromAST (fromRawTerm rt)
        (inlined, _) = inline mode (countCopies named) named
     in case runRWS (runExceptT . asRawTerm . fromN $ inlined) env 0 of
          (res, _, _) -> snd <$> res

-- Term representation

-- The name of a variable: the hash of its binder in the original 'AST'.
-- Copies made while inlining get fresh names, so that every binder in the
-- term has its own name and substitution can't capture variables.
newtype Name = Name Int
  deriving stock (Eq, Ord)

-- The hash of a subterm in the original 'AST', which identifies its copies.
newtype Key = Key Int
  deriving stock (Eq, Ord)

nextName :: Name -> Name
nextName (Name n) = Name (n + 1)

-- The term the inliner rewrites. It has the same shape as 'RawTerm', but
-- variables are named instead of located by position trees, and subterms can
-- be marked with their hash in the 'AST', which they share with their copies.
data N
  = NVar Name
  | NLam (Maybe Name) N
  | NFix Name N
  | NApp N N
  | NForce N
  | NDelay N
  | NConst (Some (ValueOf PLC.DefaultUni))
  | NBuiltin PLC.DefaultFun
  | NCompiled UPLCTerm
  | NError
  | NConstr Word64 (Vector N)
  | NCase N (NonEmptyVector N)
  | NCompose (NonEmptyVector N)
  | -- Marks a subterm with its key. The key is dropped when the subterm
    -- changes in a way its other copies don't: when a variable free in it is
    -- substituted or renamed.
    NKeyed Key N

-- The 'AST' already names variables by their binder's hash, and has lambdas
-- and applications uncurried. Lambdas and applications keep their hash as the
-- key, as the inliner's decisions are made at them.
fromAST :: AST Hash -> N
fromAST = \case
  ASTLeaf leaf -> case leaf of
    LVar _ (Hash n) -> NVar (Name n)
    LConstant _ c -> NConst c
    LBuiltin _ f -> NBuiltin f
    LCompiled _ u -> NCompiled u
    LError _ -> NError
  ASTForce _ body -> NForce (fromAST body)
  ASTDelay _ body -> NDelay (fromAST body)
  ASTLam h binders body -> keyed h $ foldr (NLam . fmap unHash) (fromAST body) binders
  ASTFix _ (Hash n) body -> NFix (Name n) (fromAST body)
  ASTApply h f args -> keyed h $ foldl NApp (fromAST f) (fmap fromAST (NEVector.toList args))
  ASTConstr _ tag fields -> NConstr tag (fmap fromAST fields)
  ASTCase _ scrut handlers -> NCase (fromAST scrut) (fmap fromAST handlers)
  ASTCompose _ components -> NCompose (fmap fromAST components)
  where
    keyed :: Hash -> N -> N
    keyed (Hash h) = NKeyed (Key h)
    unHash :: Hash -> Name
    unHash (Hash n) = Name n

-- Counts the copies of each lambda and application, by their key.
countCopies :: N -> Map Key Int
countCopies = go Map.empty
  where
    go :: Map Key Int -> N -> Map Key Int
    go acc = \case
      NKeyed key body -> go (Map.insertWith (+) key 1 acc) body
      NLam _ body -> go acc body
      NFix _ body -> go acc body
      NApp f x -> go (go acc f) x
      NForce body -> go acc body
      NDelay body -> go acc body
      NConstr _ fields -> foldl go acc fields
      NCase scrut handlers -> foldl go (go acc scrut) handlers
      NCompose components -> foldl go acc components
      NVar _ -> acc
      NConst _ -> acc
      NBuiltin _ -> acc
      NCompiled _ -> acc
      NError -> acc

-- Rebuilds a 'Term' with the primitives, which build the position trees.
fromN :: N -> Term ()
fromN = go Map.empty
  where
    go :: forall (a :: Type). Map Name (Term ()) -> N -> Term a
    go env = \case
      NVar n -> punsafeCoerce (env Map.! n)
      NLam Nothing body -> punsafeCoerce (plam' (\(_ :: Term ()) -> go @() env body))
      NLam (Just n) body -> punsafeCoerce (plam' (\(v :: Term ()) -> go @() (Map.insert n v env) body))
      NFix n body
        -- The primitive rejects a fixpoint whose self variable is unused, which
        -- inlining can leave behind. Such a fixpoint is just its body.
        | countOcc n body > 0 ->
            punsafeCoerce (pfix (\(self :: Term (() :~> ())) -> go (Map.insert n (punsafeCoerce self) env) body))
        | otherwise -> go env body
      NApp f x -> punsafeCoerce (papp (go @(() :~> ()) env f) (go @() env x))
      NForce body -> punsafeCoerce (pforce (go @(PDelayed ()) env body))
      NDelay body -> punsafeCoerce (pdelay (go @() env body))
      NConst c -> punsafeConstant c
      NBuiltin f -> punsafeBuiltin f
      NCompiled u -> punsafeCompiled u
      NError -> perror
      NConstr tag fields -> punsafeConstr tag (Vector.map (SomeTerm . go @() env) fields)
      NCase scrut handlers -> punsafeCase (go @() env scrut) (NEVector.map (SomeTerm . go @() env) handlers)
      NCompose components ->
        punsafeCoerce . foldr1 pcompose . fmap (go @(() :~> ()) env) . NEVector.toList $ components
      NKeyed _ body -> go env body

-- Inlining

data InliningState = InliningState
  { -- The next unused name.
    stFreshName :: !Name,
    -- How many more substitutions may be done. This bounds the work on terms
    -- that don't normalize, such as a self-applied lambda.
    stFuel :: !Int,
    -- The inlined form of each term with copies reached so far, by its key.
    stMemo :: !(Map Key N),
    -- The binders of fixpoints whose body isn't a value, which aren't values
    -- either.
    stEffectfulSelves :: !(Set Name)
  }

inline :: InliningMode -> Map Key Int -> N -> (N, Int)
inline mode copies named =
  let (result, final) = runState (worker False named) initial
   in (result, stFuel final)
  where
    initial :: InliningState
    initial =
      InliningState
        { stFreshName = nextName (maxName named),
          stFuel = 10 * size named + 1000,
          stMemo = Map.empty,
          stEffectfulSelves = effectfulSelves named
        }

    -- Whether each lambda and application is in a loop in all of its copies. A
    -- subterm with a copy outside a loop is treated as not in a loop, to avoid
    -- breaking CSE, which computes it once before the loop and shares it.
    -- This is conservative: if that copy is on another branch, CSE can't share
    -- it, and the copy in the loop isn't inlined.
    inLoops :: Map Key Bool
    inLoops = copiesInLoops named

    hasCopies :: Key -> Bool
    hasCopies key = Map.findWithDefault 1 key copies > 1

    -- Whether any key around the term has copies. A lambda can carry the key
    -- of an application that returned it, as well as its own.
    isShared :: N -> Bool
    isShared = \case
      NKeyed key body -> hasCopies key || isShared body
      _ -> False

    aggressive :: Bool
    aggressive = mode == AggressiveInlining

    -- Inlines calls throughout the term and cancels forced delays. The flag
    -- says whether the term is in a loop, which inlining decisions depend on.
    worker :: Bool -> N -> State InliningState N
    worker inLoop = \case
      NKeyed key body
        -- Copies are processed once, in the same context, and reused, so
        -- that they stay identical.
        | hasCopies key -> do
            memo <- gets stMemo
            case Map.lookup key memo of
              Just done -> freshen done
              Nothing -> do
                -- Every key is in inLoops, as inlining doesn't create keys, so
                -- the default is never used.
                done <- NKeyed key <$> worker (Map.findWithDefault inLoop key inLoops) body
                modify' $ \st -> st {stMemo = Map.insert key done (stMemo st)}
                pure done
        | otherwise -> NKeyed key <$> worker inLoop body
      -- Simplifies the parts of a call, then decides whether to inline it.
      t@NApp {} -> do
        let (hd, args) = spine t
        hd' <- worker inLoop hd
        args' <- traverse (worker inLoop) args
        applyHead inLoop hd' args'
      lam@(NLam mn body)
        -- A closed lambda is hoisted and shared, so its body runs wherever
        -- it's called, not where it's written.
        | Set.null (freeVars lam) -> NLam mn <$> worker False body
        | otherwise -> NLam mn <$> worker inLoop body
      -- The body of a fixpoint runs repeatedly.
      NFix n body -> NFix n <$> worker True body
      -- Inlining can expose a delayed term that's forced right away.
      NForce body -> do
        body' <- worker inLoop body
        pure $ case unkey body' of
          NDelay inner -> inner
          _ -> NForce body'
      NDelay body -> NDelay <$> worker inLoop body
      NConstr tag fields -> NConstr tag <$> traverse (worker inLoop) fields
      NCase scrut handlers -> NCase <$> worker inLoop scrut <*> traverse (worker inLoop) handlers
      NCompose components -> NCompose <$> traverse (worker inLoop) components
      leaf -> pure leaf

    -- Applies an already processed head to already processed arguments.
    -- The approved lambda is passed to betaReduce without its key. A keyed
    -- lambda that betaReduce reaches as a head is then a different one, such as
    -- a shared lambda substituted for a variable, and goes back to applyHead
    -- for its own decision.
    applyHead :: Bool -> N -> [N] -> State InliningState N
    applyHead inLoop hd args = case unkey hd of
      lam@NLam {} ->
        if isShared hd
          then do
            -- Without inlining, the call refers to the shared lambda, and
            -- shared arguments are references too. The call is worth inlining
            -- for speed if it runs repeatedly, or if the lambda calls one of
            -- its lambda arguments repeatedly.
            let callSize = 1 + sum (fmap argSize args) + length args
                repeated = inLoop || callsLambdaArgRepeatedly lam args
            fromMaybe (apps hd args) <$> tryInline repeated callSize (betaReduce inLoop False lam args)
          else -- The lambda has no other copies to share with.
            betaReduce inLoop False lam args
      _ -> pure (apps hd args)
      where
        -- A shared argument is counted as a reference. This is safe: if it
        -- ends up not shared after all, the call is only measured as smaller
        -- than it is, which can reject an inlining but never accepts a larger
        -- result.
        argSize :: N -> Int
        argSize arg = if isShared arg then 1 else size arg

    -- Substitutes value arguments into a lambda, one at a time. A non-value
    -- argument stays bound, and the arguments after it are reduced inside the
    -- binding, which keeps the evaluation order. The flag says whether anything
    -- was substituted since the body was last processed.
    betaReduce :: Bool -> Bool -> N -> [N] -> State InliningState N
    betaReduce inLoop changed hd args = case (hd, args) of
      -- All arguments are in. Substitution may have created new calls, such as
      -- a callback parameter replaced by a lambda, so the result is processed
      -- again. This stops once no new calls are found. Without substitutions,
      -- the body is already processed.
      (_, []) -> if changed then worker inLoop hd else pure hd
      (NLam mn body, arg : rest) -> do
        fuel <- gets stFuel
        selves <- gets stEffectfulSelves
        let effectfulSelf = case unkey arg of
              NVar n -> Set.member n selves
              _ -> False
        if
          | fuel <= 0 -> pure (apps hd args)
          -- The argument may fail or trace, so it's evaluated where it was.
          | not (isValue arg) || effectfulSelf -> keepBinding mn body arg rest
          | otherwise -> case mn of
              -- A value has no effects, so an unused one is dropped.
              Nothing -> do
                spendFuel
                betaReduce inLoop changed body rest
              Just x
                -- Substituting copies nothing, or only an atom.
                | isAtom arg || countOcc x body <= 1 -> do
                    spendFuel
                    body' <- substitute x arg body
                    betaReduce inLoop True body' rest
                | otherwise -> do
                    -- Substituting copies the argument for every use.
                    let bindingSize = 1 + size (NLam mn body) + size arg
                        repeated = inLoop || appliedRepeatedly x body
                    substituted <- tryInline repeated bindingSize $ do
                      spendFuel
                      body' <- substitute x arg body
                      worker inLoop body'
                    case substituted of
                      -- Already processed after the substitution.
                      Just body' -> betaReduce inLoop False body' rest
                      Nothing -> keepBinding mn body arg rest
      -- A different lambda, such as a shared lambda returned by the body, so it
      -- goes back to applyHead for its own decision.
      (NKeyed {}, _ : _)
        | not changed,
          NLam {} <- unkey hd ->
            applyHead inLoop hd args
      -- Substitution turned the head into something else, such as a variable
      -- replaced by a lambda, so the rest of the call is processed again, which
      -- also sends a different lambda back to applyHead.
      _ -> worker inLoop (apps hd args)
      where
        keepBinding mn body arg rest = do
          body' <- betaReduce inLoop changed body rest
          pure (NApp (NLam mn body') arg)

    -- Runs the candidate, and keeps it if it isn't larger than the original,
    -- or, when inlining aggressively, if the inlined code would otherwise run
    -- repeatedly.
    tryInline :: Bool -> Int -> State InliningState N -> State InliningState (Maybe N)
    tryInline repeated originalSize candidate = do
      result <- candidate
      pure $
        if size result <= originalSize || (aggressive && repeated)
          then Just result
          else Nothing

    spendFuel :: State InliningState ()
    spendFuel = modify' $ \st -> st {stFuel = stFuel st - 1}

    -- Replaces the variable with copies of the value. A subterm keeps its key
    -- unless the variable occurs in it, as it then no longer matches its other
    -- copies.
    substitute :: Name -> N -> N -> State InliningState N
    substitute x value = go
      where
        go = \case
          NVar n | n == x -> freshen value
          NKeyed key body
            | countOcc x body > 0 -> go body
            | otherwise -> pure (NKeyed key body)
          NLam mn body -> NLam mn <$> go body
          NFix n body -> NFix n <$> go body
          NApp f a -> NApp <$> go f <*> go a
          NForce body -> NForce <$> go body
          NDelay body -> NDelay <$> go body
          NConstr tag fields -> NConstr tag <$> traverse go fields
          NCase scrut handlers -> NCase <$> go scrut <*> traverse go handlers
          NCompose components -> NCompose <$> traverse go components
          leaf -> pure leaf

    -- Copies a term with fresh binders, so that names stay unique and
    -- substitution can't capture variables. A subterm keeps its key unless one
    -- of its free variables was renamed, as it then no longer matches its other
    -- copies.
    freshen :: N -> State InliningState N
    freshen = go Map.empty
      where
        go :: Map Name Name -> N -> State InliningState N
        go renaming = \case
          NVar n -> pure (NVar (Map.findWithDefault n n renaming))
          NKeyed key body
            | any (`Map.member` renaming) (freeVars body) -> go renaming body
            | otherwise -> NKeyed key <$> go renaming body
          NLam Nothing body -> NLam Nothing <$> go renaming body
          NLam (Just n) body -> do
            n' <- freshName
            NLam (Just n') <$> go (Map.insert n n' renaming) body
          NFix n body -> do
            n' <- freshName
            modify' $ \st ->
              if Set.member n (stEffectfulSelves st)
                then st {stEffectfulSelves = Set.insert n' (stEffectfulSelves st)}
                else st
            NFix n' <$> go (Map.insert n n' renaming) body
          NApp f x -> NApp <$> go renaming f <*> go renaming x
          NForce body -> NForce <$> go renaming body
          NDelay body -> NDelay <$> go renaming body
          NConstr tag fields -> NConstr tag <$> traverse (go renaming) fields
          NCase scrut handlers -> NCase <$> go renaming scrut <*> traverse (go renaming) handlers
          NCompose components -> NCompose <$> traverse (go renaming) components
          leaf -> pure leaf

    freshName :: State InliningState Name
    freshName = do
      st <- get
      put st {stFreshName = nextName (stFreshName st)}
      pure (stFreshName st)

-- Whether a lambda applied to these arguments calls one of its lambda
-- arguments repeatedly.
callsLambdaArgRepeatedly :: N -> [N] -> Bool
callsLambdaArgRepeatedly hd args = case (unkey hd, args) of
  (NLam (Just x) body, arg : rest) ->
    (isLambda arg && appliedRepeatedly x body) || callsLambdaArgRepeatedly body rest
  (NLam Nothing body, _ : rest) -> callsLambdaArgRepeatedly body rest
  _ -> False
  where
    isLambda :: N -> Bool
    isLambda t = case unkey t of
      NLam {} -> True
      _ -> False

-- Whether the variable is called repeatedly: in a fixpoint, or in a lambda
-- passed as an argument, which the callee may call repeatedly. Passing the
-- variable itself as an argument counts too.
appliedRepeatedly :: Name -> N -> Bool
appliedRepeatedly x = go False
  where
    go :: Bool -> N -> Bool
    go repeated t = case t of
      NKeyed _ body -> go repeated body
      NApp {} ->
        let (hd, args) = spine t
         in (repeated && isTarget (unkey hd)) || go repeated hd || any (goArg repeated) args
      NFix _ body -> go True body
      NLam _ body -> go repeated body
      NForce body -> go repeated body
      NDelay body -> go repeated body
      NConstr _ fields -> any (go repeated) fields
      NCase scrut handlers -> go repeated scrut || any (go repeated) handlers
      NCompose components -> any (goArg repeated) components
      _ -> False
    goArg :: Bool -> N -> Bool
    goArg repeated arg = case unkey arg of
      NVar n -> n == x
      NLam _ body -> go True body
      _ -> go repeated arg
    isTarget :: N -> Bool
    isTarget = \case
      NVar n -> n == x
      _ -> False

-- Whether each key is in a loop in all of its copies.
copiesInLoops :: N -> Map Key Bool
copiesInLoops = go False Map.empty
  where
    go :: Bool -> Map Key Bool -> N -> Map Key Bool
    go inLoop acc = \case
      NKeyed key body -> go inLoop (Map.insertWith (&&) key inLoop acc) body
      lam@(NLam _ body)
        | Set.null (freeVars lam) -> go False acc body
        | otherwise -> go inLoop acc body
      NFix _ body -> go True acc body
      NApp f x -> go inLoop (go inLoop acc f) x
      NForce body -> go inLoop acc body
      NDelay body -> go inLoop acc body
      NConstr _ fields -> foldl (go inLoop) acc fields
      NCase scrut handlers -> foldl (go inLoop) (go inLoop acc scrut) handlers
      NCompose components -> foldl (go inLoop) acc components
      _ -> acc

-- Helpers

unkey :: N -> N
unkey = \case
  NKeyed _ body -> unkey body
  t -> t

-- Splits a curried application into its head and arguments, so @f a b@ gives
-- @(f, [a, b])@.
spine :: N -> (N, [N])
spine = go []
  where
    go args = \case
      NApp f x -> go (x : args) f
      hd -> (hd, args)

-- Applies a head to arguments, the inverse of 'spine'.
apps :: N -> [N] -> N
apps = foldl NApp

-- The binders of fixpoints whose body isn't a value. A fixpoint's binder
-- compiles to a self-application that evaluates the body again, so if the body
-- does work before returning a function, such as tracing, each use of the
-- binder repeats it. Such a binder must not be dropped or copied like a value.
effectfulSelves :: N -> Set Name
effectfulSelves = \case
  NFix n body
    | isValue body -> effectfulSelves body
    | otherwise -> Set.insert n (effectfulSelves body)
  NKeyed _ body -> effectfulSelves body
  NLam _ body -> effectfulSelves body
  NApp f x -> effectfulSelves f <> effectfulSelves x
  NForce body -> effectfulSelves body
  NDelay body -> effectfulSelves body
  NConstr _ fields -> foldMap effectfulSelves fields
  NCase scrut handlers -> effectfulSelves scrut <> foldMap effectfulSelves handlers
  NCompose components -> foldMap effectfulSelves components
  NVar _ -> Set.empty
  NConst _ -> Set.empty
  NBuiltin _ -> Set.empty
  NCompiled _ -> Set.empty
  NError -> Set.empty

isValue :: N -> Bool
isValue t = case unkey t of
  NLam {} -> True
  NDelay _ -> True
  NCompose _ -> True
  t' -> isAtom t'

-- Values that are about the size of a variable, and so can be copied freely.
isAtom :: N -> Bool
isAtom t = case unkey t of
  NVar _ -> True
  NConst _ -> True
  NBuiltin _ -> True
  NForce body -> case unkey body of
    NBuiltin _ -> True
    _ -> False
  _ -> False

-- The number of nodes in the tree, not counting key marks.
size :: N -> Int
size = \case
  NKeyed _ body -> size body
  NLam _ body -> 1 + size body
  NFix _ body -> 1 + size body
  NApp f x -> 1 + size f + size x
  NForce body -> 1 + size body
  NDelay body -> 1 + size body
  NConstr _ fields -> 1 + sum (fmap size fields)
  NCase scrut handlers -> 1 + size scrut + sum (fmap size handlers)
  NCompose components -> 1 + sum (fmap size components)
  NVar _ -> 1
  NConst _ -> 1
  NBuiltin _ -> 1
  NCompiled _ -> 1
  NError -> 1

-- How many times the variable occurs in the term.
countOcc :: Name -> N -> Int
countOcc n = \case
  NVar m -> if m == n then 1 else 0
  NKeyed _ body -> countOcc n body
  NLam _ body -> countOcc n body
  NFix _ body -> countOcc n body
  NApp f x -> countOcc n f + countOcc n x
  NForce body -> countOcc n body
  NDelay body -> countOcc n body
  NConstr _ fields -> sum (fmap (countOcc n) fields)
  NCase scrut handlers -> countOcc n scrut + sum (fmap (countOcc n) handlers)
  NCompose components -> sum (fmap (countOcc n) components)
  NConst _ -> 0
  NBuiltin _ -> 0
  NCompiled _ -> 0
  NError -> 0

-- The variables used in the term but bound outside of it.
freeVars :: N -> Set Name
freeVars = \case
  NVar n -> Set.singleton n
  NKeyed _ body -> freeVars body
  NLam mn body -> maybe id Set.delete mn (freeVars body)
  NFix n body -> Set.delete n (freeVars body)
  NApp f x -> freeVars f <> freeVars x
  NForce body -> freeVars body
  NDelay body -> freeVars body
  NConstr _ fields -> foldMap freeVars fields
  NCase scrut handlers -> freeVars scrut <> foldMap freeVars handlers
  NCompose components -> foldMap freeVars components
  NConst _ -> Set.empty
  NBuiltin _ -> Set.empty
  NCompiled _ -> Set.empty
  NError -> Set.empty

maxName :: N -> Name
maxName = \case
  NVar n -> n
  NKeyed _ body -> maxName body
  NLam mn body -> maybe id max mn (maxName body)
  NFix n body -> max n (maxName body)
  NApp f x -> max (maxName f) (maxName x)
  NForce body -> maxName body
  NDelay body -> maxName body
  NConstr _ fields -> foldr (max . maxName) (Name 0) fields
  NCase scrut handlers -> max (maxName scrut) (foldr (max . maxName) (Name 0) handlers)
  NCompose components -> foldr (max . maxName) (Name 0) components
  NConst _ -> Name 0
  NBuiltin _ -> Name 0
  NCompiled _ -> Name 0
  NError -> Name 0
