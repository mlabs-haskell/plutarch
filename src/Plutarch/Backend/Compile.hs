{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Generates 'UPLCTerm' from an 'ANF'.
--
-- @since 2.0.0
module Plutarch.Backend.Compile
  ( toUPLCTerm,
  )
where

import Control.Monad (foldM)
import Control.Monad.RWS.CPS
  ( MonadState (get),
    RWS,
    asks,
    evalRWS,
    modify,
    runRWS,
  )
import Control.Monad.Reader (MonadReader)
import Control.Monad.State.Strict
  ( State,
    gets,
    put,
    runState,
  )
import Data.Foldable (foldl', foldrM)
import Data.Kind (Type)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromJust)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Set.NonEmpty (NESet)
import Data.Set.NonEmpty qualified as NESet
import Data.Text (Text)
import Data.Vector qualified as Vector
import Data.Vector.NonEmpty (NonEmptyVector)
import Data.Vector.NonEmpty qualified as NEVector
import GHC.Stack (HasCallStack)
import Plutarch.Backend.ANF
  ( ANF (ANF),
    ANFBind
      ( ANFApply,
        ANFCase,
        ANFCompose,
        ANFConstr,
        ANFDelay,
        ANFFix,
        ANFForce,
        ANFLam,
        ANFLeaf
      ),
    Analysis (Analysis),
    BindingStatus (ShouldBind, Shouldn'tBind),
    BoundVar (BoundVar),
    Id (Id),
    Leaf
      ( LBuiltin,
        LCompiled,
        LConstant,
        LError
      ),
    Rank,
    Ref (AVar, AnId),
    children,
    getANFBindAnn,
    mustEvaluate,
  )
import Plutarch.Backend.AST
  ( Hash (Hash),
  )
import Plutarch.Backend.UPLC
  ( BindingType (Lazily, Strictly),
    UPLCTerm,
    collectUniques,
    countForcedVar,
    optimizeUplc,
    rewriteUniques,
    substituteForcedVar,
    substituteVarFor,
    uplcApply,
    uplcApply1,
    uplcBuiltin,
    uplcCase,
    uplcConstant,
    uplcConstr,
    uplcDelay,
    uplcError,
    uplcForce,
    uplcLam,
    uplcLam1,
    uplcLet,
    uplcLetP,
    uplcMCombinator,
    uplcPackedApply,
    uplcVar,
  )
import Plutarch.Helpers.Backend (getFresh)
import Plutarch.Helpers.Evaluate (evalUPLC, maxBudget)
import PlutusCore qualified as PLC
import UntypedPlutusCore qualified as UPLC

-- | Given an ANF, compile it into UPLC. This compilation also applies automatic
-- @let@-bindings of any unique (up to alpha-equivalence) computation that is
-- used more than once.
--
-- @since 2.0.0
toUPLCTerm :: (HasCallStack) => Bool -> ANF Analysis -> UPLCTerm
toUPLCTerm runExternalOpts (ANF _ binds) =
  let -- We use the hashes of any variable as its `Unique`. To ensure we don't
      -- accidentally ever alias them, we collect all the ones we use. As we
      -- know they can't collide, we don't perform any rehashing.
      allVarUniques = NEVector.foldl' collectVarName Set.empty binds
      -- Check if any precompiled code sections have name clashes with our
      -- variables, and if so, rehash to fix them.
      (rewrittenBinds, usedNames) = fixPrecompiled binds allVarUniques
      -- See if we have the identity function somewhere. If we have it, it's
      -- unique due to hash consing.
      mIdentity = findIdentity rewrittenBinds
      -- Find all fixpoints, record their locations.
      fixpoints = doFixpointAnalysis rewrittenBinds
      -- To compile a fixpoint, we take its functional (of the form `F = \self
      -- -> body`) and transform it into `M (\r -> F (r r))`. As `M` is small,
      -- it's cheaper to inline it than make a dedicated `let`-binding.
      --
      -- Since every fixpoint bind already contains a (unique) name for its
      -- `self` argument, we can re-use it for `r` in the above construction.
      -- Since we are inlining `M`, and fixpoints may contain more nested
      -- fixpoints, we need a unique name for each fixpoint we will be
      -- compiling.
      (fixpointNameMap, lastFresh, _) = runRWS (foldM mkFixpointName Map.empty fixpoints) usedNames 0
      -- Find all function compositions, record their locations
      compositions = doCompositionAnalysis rewrittenBinds
      -- To compile a composition of the form `[f_1, f_2, ... , f_k]`, we want
      -- to produce `\z -> f_1 (f_2 (... (f_k z) ...)`. For this, we need a
      -- unique name for `z` for each composition.
      (compositionNameMap, lastFresh', _) = runRWS (foldM mkCompositionName Map.empty compositions) usedNames lastFresh
      -- Make a unique name for any unused arguments. As lambdas in UPLC are all
      -- arity 1, and we will never use an unused argument, we can generate one
      -- name for all of them. It's cheaper to do this speculatively than scan
      -- for unused function parameters.
      (unusedParamName, lastFresh'', _) = runRWS mkUnusedName usedNames lastFresh'
      -- Name every bind, avoiding any existing variable names.
      --
      -- This is complicated by the possibility that we might need to `force`
      -- lazy binds in non-affine `case` arms. Thus, we _also_ need a unique
      -- name for each of these, in addition to the name we'd give to the bind
      -- being so `let`-bound. Thus, any given `Id` is given at least one name,
      -- but it might be given several.
      namedBinds = fst . evalRWS (NEVector.imapM (nameBind rewrittenBinds (mustEvaluate rewrittenBinds)) rewrittenBinds) usedNames $ lastFresh''
      -- For each arm, the lazy binds it forces only once, together with the
      -- names of their forced values.
      armForces = NEVector.foldl' collectArmForces Map.empty namedBinds
      -- Set up our compilation environment with everything we just put
      -- together.
      compileEnv = CompileEnv namedBinds fixpointNameMap compositionNameMap unusedParamName mIdentity armForces
      compileState = CompileState Map.empty Map.empty
      -- Compile all binds
      compiled = runCompileM compile compileEnv compileState
   in if
        | not runExternalOpts -> compiled
        -- If there are no `let`-binds, we can pre-evaluate safely
        | isAffine -> case optimizeUplc . preEval $ compiled of
            Left err -> freeVarErr err
            Right res -> res
        -- Only run UPLC optimizations
        | otherwise -> case optimizeUplc compiled of
            Left err -> freeVarErr err
            Right res -> res
  where
    collectVarName :: Set Int -> ANFBind Analysis -> Set Int
    collectVarName acc = \case
      ANFLeaf _ -> acc
      ANFForce _ r -> addVar acc r
      ANFDelay _ r -> addVar acc r
      -- We also collect binders, even ones with no remaining uses, as their
      -- names still appear in the output
      ANFLam _ bvs body -> addVar (NEVector.foldl' (foldl' addBoundVar) acc bvs) body
      ANFFix _ bv body -> addVar (addBoundVar acc bv) body
      ANFApply _ f xs -> addVar (NEVector.foldl' addVar acc xs) f
      ANFConstr _ _ fields -> Vector.foldl' addVar acc fields
      ANFCase _ scrut handlers -> addVar (NEVector.foldl' addVar acc handlers) scrut
      ANFCompose _ components -> NEVector.foldl' addVar acc components
    addVar :: Set Int -> Ref -> Set Int
    addVar ess = \case
      AVar (Hash h) -> Set.insert h ess
      _ -> ess
    addBoundVar :: Set Int -> BoundVar -> Set Int
    addBoundVar ess (BoundVar (Hash h) _) = Set.insert h ess
    mkUnusedName :: RWS (Set Int) () Int PLC.Name
    mkUnusedName = do
      fresh <- untilM getFresh (asks . Set.notMember)
      pure . mkName "unused" $ fresh
    -- Collects, for each arm, the lazy binds it should force once on entry: for
    -- a bind `x` given a forced-value name `x'` in some arm, adds `(x, x')` to
    -- that arm's list.
    collectArmForces ::
      Map Id [(PLC.Name, PLC.Name)] ->
      (PLC.Name, Map Id PLC.Name, ANFBind Analysis) ->
      Map Id [(PLC.Name, PLC.Name)]
    collectArmForces acc (x, extraNames, _) =
      Map.foldrWithKey (\arm x' -> Map.insertWith (<>) arm [(x, x')]) acc extraNames
    isAffine :: Bool
    isAffine = NEVector.all ((\(Analysis shouldBind _) -> shouldBind == Shouldn'tBind) . getANFBindAnn) binds
    preEval :: (HasCallStack) => UPLCTerm -> UPLCTerm
    preEval t = case evalUPLC maxBudget t of
      (res, _, _) -> case res of
        Left err -> error $ "Pre-evaluation errored. If you see this, report a bug: " <> show err
        Right (Left c) -> uplcConstant c
        Right (Right t') -> t'
    freeVarErr :: forall (a :: Type). (HasCallStack) => UPLC.FreeVariableError -> a
    freeVarErr err =
      error $
        "Free variable found when optimizing: "
          <> show err
          <> "\nIf you see this, report it as a bug."

-- Helpers

fixPrecompiled ::
  (HasCallStack) =>
  NonEmptyVector (ANFBind Analysis) ->
  Set Int ->
  (NonEmptyVector (ANFBind Analysis), Set Int)
fixPrecompiled binds usedNames =
  let precompiledCodeIxes = NEVector.findIndices isPrecompiled binds
      (rewritten, usedNames') = runState (Vector.mapM checkAndRewrite precompiledCodeIxes) usedNames
   in (NEVector.unsafeUpdate binds rewritten, usedNames')
  where
    isPrecompiled :: ANFBind Analysis -> Bool
    isPrecompiled = \case
      ANFLeaf (LCompiled _ _) -> True
      _ -> False
    checkAndRewrite :: (HasCallStack) => Int -> State (Set Int) (Int, ANFBind Analysis)
    checkAndRewrite ix = case binds NEVector.! ix of
      ANFLeaf (LCompiled ann code) -> do
        currentUsed <- get
        let (code', used') = rewriteUniques code currentUsed
        -- Register every unique in the code, not just the rewritten ones, so
        -- that names we generate later can't clash with any of them
        put (Set.union used' (collectUniques code'))
        pure (ix, ANFLeaf (LCompiled ann code'))
      _ ->
        error $
          "When rewriting precompiled code, we were directed to rewrite something else.\n"
            <> "If you see this, report a bug."

findIdentity :: NonEmptyVector (ANFBind Analysis) -> Maybe Id
findIdentity binds = Id <$> NEVector.findIndex go binds
  where
    go :: ANFBind Analysis -> Bool
    go = \case
      ANFLam _ bvs (AVar h') -> case NEVector.uncons bvs of
        (Just (BoundVar h _), rest) -> Vector.null rest && h == h'
        _ -> False
      _ -> False

-- Check every bind to see if it's a fixpoint, and if it is, record its
-- position.
--
-- We need this for two reasons:
--
-- 1. To know if we have any fixed points at all; and
-- 2. How many we have, so that we can apply the fixpoint transform safely.
doFixpointAnalysis ::
  forall (ann :: Type).
  NonEmptyVector (ANFBind ann) -> Set Int
doFixpointAnalysis = NEVector.ifoldl' go Set.empty
  where
    go :: Set Int -> Int -> ANFBind ann -> Set Int
    go acc pos = \case
      ANFFix {} -> Set.insert pos acc
      _ -> acc

mkFixpointName ::
  Map Int PLC.Name ->
  Int ->
  RWS (Set Int) () Int (Map Int PLC.Name)
mkFixpointName acc i = do
  fresh <- untilM getFresh (asks . Set.notMember)
  let name = mkName "mArg" fresh
  pure . Map.insert i name $ acc

-- Check every bind to see if it's a composition, and if it is, record its
-- position.
--
-- We need this for two reasons:
--
-- 1. To know if there are any compositions at all; and
-- 2. How many we have, so we can apply the composition transform safely.
doCompositionAnalysis ::
  forall (ann :: Type).
  NonEmptyVector (ANFBind ann) -> Set Int
doCompositionAnalysis = NEVector.ifoldl' go Set.empty
  where
    go :: Set Int -> Int -> ANFBind ann -> Set Int
    go acc pos = \case
      ANFCompose {} -> Set.insert pos acc
      _ -> acc

mkCompositionName ::
  Map Int PLC.Name ->
  Int ->
  RWS (Set Int) () Int (Map Int PLC.Name)
mkCompositionName acc i = do
  freshForZ <- untilM getFresh (asks . Set.notMember)
  let name = mkName "compArg" freshForZ
  pure . Map.insert i name $ acc

-- A read-only environment for compilation.
data CompileEnv = CompileEnv
  { -- All ANF binds, with demand analysis, together with their unique names
    -- and the names for forcing them once per arm (see `nameBind`)
    ceBinds :: NonEmptyVector (PLC.Name, Map Id PLC.Name, ANFBind Analysis),
    -- Unique names for each fixpoint we have to compile
    ceFPNameMap :: Map Int PLC.Name,
    -- A unique name for each composition we have to compile
    ceCompNameMap :: Map Int PLC.Name,
    -- A unique name for unused function parameters
    ceUnusedParamName :: PLC.Name,
    -- Whether the identify functions occurs, and if so, where
    ceTheIdentity :: Maybe Id,
    -- For each arm, pairs `(x, x')` of lazy binds to force once on entry, as
    -- `let x' = force x in ...`, instead of at every use
    ceArmForces :: Map Id [(PLC.Name, PLC.Name)]
  }

data CompileState = CompileState
  { -- All previously-compiled binds, by id
    csCache :: Map Id UPLCTerm,
    -- Binds that should be `let`-bound that we've compiled so far
    csToLetBind :: Map Id BindingType
  }

newtype CompileM (a :: Type) = CompileM (RWS CompileEnv () CompileState a)
  deriving
    ( Functor,
      Applicative,
      Monad,
      MonadReader CompileEnv,
      MonadState CompileState
    )
    via (RWS CompileEnv () CompileState)

runCompileM ::
  forall (a :: Type).
  CompileM a ->
  CompileEnv ->
  CompileState ->
  a
runCompileM (CompileM comp) env = fst . evalRWS comp env

untilM ::
  forall (a :: Type) (m :: Type -> Type).
  (Monad m) =>
  m a ->
  (a -> m Bool) ->
  m a
untilM act cond = do
  res <- act
  stop <- cond res
  if stop then pure res else untilM act cond

mkName :: Text -> Int -> PLC.Name
mkName t = PLC.Name t . PLC.Unique

-- Gives a bind a fresh name. If it's bound lazily, also gives a fresh name to
-- each node where its forced value may be shared: for each arm using the bind,
-- the outermost nodes within the arm that always evaluate it. For example, in
-- an arm `if c then f x + g x else 0`, that's the `then` branch.
--
-- We only pick nodes that always evaluate the bind, as forcing it on entry to a
-- node would otherwise evaluate it on paths that never need it. Whether sharing
-- actually pays off is decided later, by `shareForce`.
nameBind ::
  NonEmptyVector (ANFBind Analysis) ->
  Vector.Vector (Set Id) ->
  Int ->
  ANFBind Analysis ->
  RWS (Set Int) () Int (PLC.Name, Map Id PLC.Name, ANFBind Analysis)
nameBind allBinds mustEval bindIx bind = do
  -- Find a name for the bind itself
  fresh <- untilM getFresh (asks . Set.notMember)
  -- Check whether the bind needs to be `let`-bound at some point in the future.
  -- If it does, determine whether we need any extra names for `force`-ing lazy
  -- binds in a branch.
  let Analysis bindingStatus _ = getANFBindAnn bind
  case bindingStatus of
    -- No additional names needed, as we will be inlining this bind anyway.
    Shouldn'tBind -> pure (mkName "bind" fresh, Map.empty, bind)
    ShouldBind bindingType ->
      if Map.null bindingType
        -- The binding is strict, so no extra names
        -- needed.
        then pure (mkName "bind" fresh, Map.empty, bind)
        -- The binding is lazy, so we may need additional names: one for each
        -- node where its forced value may be shared.
        else do
          let sites = Map.fromSet (const ()) . shareSites . Map.keys $ bindingType
          extraNames <- traverse (\_ -> mkName "bind" <$> untilM getFresh (asks . Set.notMember)) sites
          pure (mkName "bind" fresh, extraNames, bind)
  where
    -- Starting from the arms, find the outermost nodes that always evaluate the
    -- bind, descending into the operands of nodes that don't. We track visited
    -- nodes, as the binds form a DAG.
    shareSites :: [Id] -> Set Id
    shareSites = snd . foldl' go (Set.empty, Set.empty)
    go :: (Set Id, Set Id) -> Id -> (Set Id, Set Id)
    go (visited, acc) node@(Id ix)
      | Set.member node visited || node == Id bindIx = (visited, acc)
      | Set.member (Id bindIx) (mustEval Vector.! ix) = (visited', Set.insert node acc)
      | otherwise = foldl' go (visited', acc) [i | AnId i <- children (allBinds NEVector.! ix)]
      where
        visited' :: Set Id
        visited' = Set.insert node visited

-- A lazy bind's map is never empty, so an empty one means a strict bind.
toBindingType :: Map Id (NESet Id) -> BindingType
toBindingType m = if Map.null m then Strictly else Lazily

compile ::
  forall (m :: Type -> Type).
  (MonadState CompileState m, MonadReader CompileEnv m, HasCallStack) =>
  m UPLCTerm
compile = do
  binds <- asks (NEVector.map (\(_, _, b) -> b) . ceBinds)
  NEVector.imapM_ compileWithCache binds
  let topBindIx = NEVector.length binds - 1
  -- This cannot 'miss' as we have compiled every bind, and the top bind is
  -- always the last bind
  fromJust <$> gets (Map.lookup (Id topBindIx) . csCache)
  where
    compileWithCache :: Int -> ANFBind Analysis -> m ()
    compileWithCache bindIx bind = do
      compiledCode <- compileBind bindIx bind
      let (Analysis shouldBind whatToBind) = getANFBindAnn bind
      let toBindAsList = Map.toAscList whatToBind
      withStrictness <- traverse addBindStrictness toBindAsList
      withLetBinds <- foldrM doLetBind compiledCode withStrictness
      let ourId = Id bindIx
      armForces <- asks (Map.findWithDefault [] ourId . ceArmForces)
      let withSharedForces = foldr shareForce withLetBinds armForces
      modify (cacheCode shouldBind ourId withSharedForces)
    shareForce :: (UPLC.Name, UPLC.Name) -> UPLCTerm -> UPLCTerm
    shareForce (x, x') code
      | countForcedVar x code >= 2 =
          uplcLet x' (uplcForce (uplcVar x)) Strictly (substituteForcedVar x x' code)
      | otherwise = code
    addBindStrictness :: (Rank, NESet Id) -> m (NESet (Id, BindingType))
    addBindStrictness (_, seqBinds) = do
      binds <- asks (NEVector.map (\(_, _, b) -> b) . ceBinds)
      pure . NESet.map (addBindingType binds) $ seqBinds
    addBindingType :: NonEmptyVector (ANFBind Analysis) -> Id -> (Id, BindingType)
    addBindingType binds i@(Id ix) =
      let (Analysis status _) = getANFBindAnn $ binds NEVector.! ix
       in case status of
            Shouldn'tBind -> error "Let-binding requested for an ANF bind that should be inlined"
            ShouldBind bindMap -> (i, toBindingType bindMap)
    cacheCode :: BindingStatus -> Id -> UPLCTerm -> CompileState -> CompileState
    cacheCode shouldBind i code (CompileState cache whatToLet) =
      let cache' = Map.insert i code cache
       in CompileState cache' $ case shouldBind of
            Shouldn'tBind -> whatToLet
            ShouldBind bindMap -> Map.insert i (toBindingType bindMap) whatToLet
    doLetBind :: NESet (Id, BindingType) -> UPLCTerm -> m UPLCTerm
    doLetBind seqBinds acc = do
      withCode <- traverse (\(i, ty) -> (,,) <$> getBindName i <*> getCode i <*> pure ty) . NESet.toList $ seqBinds
      pure $
        if NESet.size seqBinds < parallelBindThreshold
          then foldr (uncurry3 uplcLet) acc withCode
          else uplcLetP (NEVector.fromNonEmpty withCode) acc
    -- Set on the basis that `n` sequential binds require `n` lambdas and `n`
    -- applications, while `n` parallel binds require 1 case, 1 constr and `n`
    -- lambdas. This gives parity at 2, but may need adjustment later.
    parallelBindThreshold :: Int
    parallelBindThreshold = 2
    -- This is safe because we never request something we haven't yet compiled.
    getCode :: Id -> m UPLCTerm
    getCode i = gets (fromJust . Map.lookup i . csCache)
    getBindName :: Id -> m UPLC.Name
    getBindName (Id i) = asks ((\(n, _, _) -> n) . (NEVector.! i) . ceBinds)

compileBind ::
  forall (m :: Type -> Type).
  (MonadState CompileState m, MonadReader CompileEnv m) =>
  Int ->
  ANFBind Analysis ->
  m UPLCTerm
compileBind bindIx = \case
  -- Leaves can never reference anything, so no namechecking needed
  ANFLeaf ell -> pure $ case ell of
    LConstant _ c -> uplcConstant c
    LBuiltin _ f -> uplcBuiltin f
    LCompiled _ code -> code
    LError _ -> uplcError
  ANFForce _ body -> uplcForce <$> checkCache body
  ANFDelay _ body -> uplcDelay <$> checkCache body
  -- An `ANFFix` node contains two (relevant) pieces of information:
  --
  -- \* A name for the `self` argument; and
  -- \* A lambda-like body using the `self` argument.
  --
  -- Let this body be `F`, and the named variable be `self`. In order to compile
  -- the fixed point, we must do the following steps:
  --
  -- 1. Perform the substitution `F{self -> self self}`; namely, replace every
  --    use of `self` with an application of `self` to `self`. Name this `F'`.
  -- 2. Transform `F'` into `\self -> F'`.
  -- 3. Compile the `M` combinator (\x -> x x). To do this, we have a variable
  --    specifically set aside for each fixed point in the ANF.
  -- 4. Construct (and compile) `M (\self -> F')`.
  --
  -- As `M` is quite small, inlining it at every use site is much cheaper than
  -- trying to `let`-bind it. Furthermore, inlining `M` everywhere is safe, as
  -- it is a closed subcomputation, and if `F` is unique up to alpha
  -- equivalence, so is `F'`, `\self -> F'` and `M (\self -> F')` by the same
  -- reasoning.
  ANFFix _ bv body -> do
    bodyCode <- checkCache body
    -- We have to translate F to a lambda before doing the rest. This also
    -- requires us to rewrite every use of the named variable in `bodyCode` to a
    -- self-application of the named variable instead.
    let fVarName = selfToName bv
    let selfApp = uplcApply1 (uplcVar fVarName) (uplcVar fVarName)
    let subbedBody = substituteVarFor fVarName selfApp bodyCode
    -- `F' = F{self -> self self}`
    let bodyLam = uplcLam1 fVarName subbedBody
    -- This cannot 'miss' as we checked before for all fixpoint sites and made a
    -- name for each.
    mArgName <- asks (fromJust . Map.lookup bindIx . ceFPNameMap)
    -- `M = \x -> x x`, using the reserved name
    let m = uplcMCombinator mArgName
    -- Assemble everything
    pure . uplcApply1 m $ bodyLam
  ANFConstr _ tag fields -> uplcConstr tag <$> traverse checkCache fields
  ANFCase _ scrut handlers -> uplcCase <$> checkCache scrut <*> traverse checkCache handlers
  ANFApply _ f xs -> do
    -- Check if `f` is the identity
    applyingToId <- isTheIdentity f
    xsCode <- traverse checkCache xs
    -- Applying the identity to an argument just gives that argument. As
    -- applications are uncurried, there may be further arguments, which we
    -- then apply to it.
    (fCode, args) <-
      if applyingToId
        then pure (NEVector.head xsCode, NEVector.fromVector (NEVector.tail xsCode))
        else (,Just xsCode) <$> checkCache f
    pure $ case args of
      Nothing -> fCode
      Just args'
        -- More efficient to compile a chain of `app`.
        | NEVector.length args' <= 2 -> uplcApply fCode args'
        -- More efficient to 'pack' the arguments into a `constr`, then `case`
        -- on it immediately with the function as the sole handler
        | otherwise -> uplcPackedApply fCode args'
  ANFLam _ bvs body -> do
    bodyCode <- checkCache body
    asBvNames <- NEVector.mapM bvToName bvs
    pure . uplcLam asBvNames $ bodyCode
  -- For compositions, given components `[f_1, f_2, ... , f_k]`, we want to
  -- generate `\z -> f_1 (f_2 ( ... (f_k z) ... )`. We have a name set aside for
  -- `z` to ensure it's unique.
  ANFCompose _ components -> do
    componentCodes <- traverse checkCache components
    -- This cannot 'miss', as we have checked all composition sites and set
    -- aside arguments for them specifically.
    compArgName <- asks (fromJust . Map.lookup bindIx . ceCompNameMap)
    -- We have to fold 'backwards' here, as application order would apply the
    -- _last_ item in the composition first. We could reverse the vector, but
    -- this would require copying it, so we don't.
    let len = NEVector.length componentCodes
    let reverseIxes = [len - 1, len - 2 .. 0]
    let asCompArg = uplcVar compArgName
    let compBody = foldl' (\acc i -> uplcApply1 (componentCodes NEVector.! i) acc) asCompArg reverseIxes
    pure . uplcLam1 compArgName $ compBody
  where
    checkCache :: Ref -> m UPLCTerm
    checkCache = \case
      -- Variables always inline, so we don't need to check anything.
      AVar (Hash h) -> pure . uplcVar . mkName "arg" $ h
      -- If this identifier is meant to be `let`-bound later, we have to refer
      -- to it by name, possibly with `force` if the binding is lazy. Otherwise,
      -- we just inline its code.
      AnId i@(Id ix) -> do
        shouldBind <- gets (Map.lookup i . csToLetBind)
        case shouldBind of
          -- Inline the code. This cannot 'miss' due to the compilation order
          -- proceeding from dependencies to dependents.
          Nothing -> gets (fromJust . Map.lookup i . csCache)
          -- Get our assigned name, then check what kind of binding this needs.
          Just bindType -> do
            assignedName <- asks ((\(n, _, _) -> n) . (NEVector.! ix) . ceBinds)
            case bindType of
              -- Strict binds just need to have their assigned name wrapped in a
              -- variable.
              Strictly -> pure . uplcVar $ assignedName
              -- Lazy binds need `force`ing.
              Lazily -> pure . uplcForce . uplcVar $ assignedName
    selfToName :: BoundVar -> PLC.Name
    selfToName (BoundVar (Hash h) _) = mkName "arg" h
    isTheIdentity :: Ref -> m Bool
    isTheIdentity = \case
      AnId i -> asks ((== Just i) . ceTheIdentity)
      _ -> pure False
    bvToName :: Maybe BoundVar -> m PLC.Name
    bvToName = \case
      -- Unused argument, use reserved name
      Nothing -> asks ceUnusedParamName
      Just (BoundVar (Hash h) _) -> pure . mkName "arg" $ h

uncurry3 ::
  forall (a :: Type) (b :: Type) (c :: Type) (d :: Type).
  (a -> b -> c -> d) -> (a, b, c) -> d
uncurry3 f (x, y, z) = f x y z
