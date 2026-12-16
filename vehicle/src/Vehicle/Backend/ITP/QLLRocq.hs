-- Temporary warning suppression while stub definitions are unimplemented.
{-# OPTIONS_GHC -Wno-unused-imports -Wno-unused-matches -Wno-unused-top-binds #-}

module Vehicle.Backend.ITP.QLLRocq
  ( QLLRocqOptions (..),
    compileProgToQLLRocq,
    writeQLLRocqFile,
  )
where

import Control.Monad.Except (MonadError (..))
import Control.Monad.IO.Class (MonadIO (..))
import Control.Monad.Reader (MonadReader, asks, local, runReaderT)
import Data.Bifunctor (Bifunctor (..))
import Data.Foldable (fold)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (catMaybes)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Internal.Read qualified as Text.Read
import Data.Version (makeVersion)
import GHC.Real (denominator, numerator)
import Prettyprinter hiding (hcat, hsep, vcat, vsep)
import Vehicle.Backend.ITP.Core (ComparisonType (..), FiniteQuantifierArgs (..), builtinAppArgs, decideIfPointwiseOrReductionComparison, finiteQuantifierBinderAndBody, getFiniteQuantifierArgs, indexQuantifierSize, isScalarBoolTensorType, unsupportedBuiltinFeature, unsupportedQuantifierArgsFeature)
import Vehicle.Backend.Prelude
import Vehicle.Compile.Error
import Vehicle.Compile.Prelude
import Vehicle.Compile.Print
import Vehicle.Compile.Sugar.Binders
import Vehicle.Data.AST.Expr.Scoped ()
import Vehicle.Data.Builtin.Core
import Vehicle.Data.Builtin.Decidability
import Vehicle.Data.Builtin.Interface (Accessor (..))
import Vehicle.Data.Code.Interface (IsArgs (..), VectorLitArgs (..), pattern ICons, pattern INatLiteral, pattern INil)
import Vehicle.Data.Real (ExtendedRational (..))
import Vehicle.Data.Tensor
  ( Tensor (..),
    TensorShape,
    foldMapTensor,
    shapeOf,
    toList,
  )
import Vehicle.Data.Universe (UniverseLevel (..))
import Vehicle.Data.Variable.Bound.Context.Name

--------------------------------------------------------------------------------
-- QLLRocq-specific options

-- | Configuration options for compiling a Vehicle specification to the QLL Rocq DSL.
-- Mirrors 'Vehicle.Backend.ITP.Rocq.RocqOptions'.
data QLLRocqOptions = QLLRocqOptions
  { verificationCache :: Maybe FilePath,
    output :: Maybe FilePath,
    moduleName :: Maybe String,
    constructiveReals :: Bool
  }

-- | Compiler logging phase label for QLLRocq compilation.
currentPhase :: Doc ()
currentPhase = "compilation to QLLRocq"

-- | Top-level entry point for compiling a decidability-typechecked Vehicle
-- program to the QLL Rocq DSL (@vehicle.qll@).
-- Classifies raw mathcomp declarations, runs compilation under
-- 'MonadQLLRocqCompile', collects 'Dependency' annotations, and assembles
-- imports, preamble, and compiled declarations.
compileProgToQLLRocq :: (MonadBackend m) => Prog DecidabilityBuiltin -> QLLRocqOptions -> m (Doc a)
compileProgToQLLRocq prog options =
  logCompilerSection2 MinDetail currentPhase $ do
    let initialEnv = QLLCompileEnv (classifyDecls prog) mempty QLLTermType
    programDoc <- flip runReaderT initialEnv $ runFreshNameBoundContextT $ compileProg options prog
    let programStream = layoutPretty defaultLayoutOptions programDoc
    -- Collects dependencies by first discarding precedence info and then
    -- folding using Set Monoid
    let programDependencies = fold (reAnnotateS fst programStream)
    -- If using constructive reals, add the required import
    let programDependencies' =
          if constructiveReals options
            then
              Set.insert (MathcompImport Rstruct) $
                Set.insert (RequireImport ConstructiveReals) programDependencies
            else programDependencies

    let rocqProgram =
          unAnnotate
            ( (vsep2 :: [Code] -> Code)
                [ importStatements programDependencies',
                  preamble programDependencies',
                  programDoc
                ]
            )

    return rocqProgram

-- | Write the compiled QLLRocq document to a file (or stdout) with the
-- standard Vehicle auto-generated file header.
writeQLLRocqFile ::
  (MonadLogger m, MonadIO m, MonadStdIO m) =>
  Maybe FilePath ->
  Doc a ->
  m ()
writeQLLRocqFile = writeResultToFile (Just qllRocqOutputFormat)

-- | Output format metadata for generated QLLRocq @.v@ files.
qllRocqOutputFormat :: ExternalOutputFormat
qllRocqOutputFormat =
  ExternalOutputFormat
    { formatName = "Rocq",
      formatVersion = Just $ makeVersion [9, 0, 0],
      commentStyle = Block "(*" "*)",
      emptyLines = True
    }

--------------------------------------------------------------------------------
-- Debug functions

logEntry :: (MonadQLLRocqCompile m) => Expr DecidabilityBuiltin -> m ()
logEntry e = do
  incrCallDepth
  ctx <- getNameContext
  logDebug MaxDetail $ "compile-entry" <+> prettyExternal (WithContext e ctx)

logExit :: (MonadQLLRocqCompile m) => Code -> m ()
logExit e = do
  logDebug MaxDetail $ "compile-exit " <+> e
  decrCallDepth

--------------------------------------------------------------------------------
-- Modules and Dependencies

-- | Rocq module/import/scope dependencies collected from compiled 'Code' annotations.
data Dependency
  = MathcompImport Mathcomp
  | VehicleImport VehicleModule
  | RequireImport Library
  | Open Scope
  deriving stock (Eq, Ord)

instance Pretty Dependency where
  pretty = \case
    MathcompImport l -> "From mathcomp Require Import" <+> pretty l <> "."
    VehicleImport m -> "From vehicle Require Import" <+> pretty m <> "."
    RequireImport l -> "Require Import" <+> pretty l <> "."
    Open s -> "Local Open Scope" <+> pretty s <> "."

data Mathcomp
  = Boot
  | Algebra
  | IntervalInference
  | Reals
  | Rstruct
  deriving stock (Eq, Ord)

instance Pretty Mathcomp where
  pretty = \case
    Boot -> "all_boot"
    Algebra -> "all_algebra"
    IntervalInference -> "interval_inference"
    Reals -> "all_reals"
    Rstruct -> "Rstruct"

data Library
  = ConstructiveReals
  | StdlibString
  deriving stock (Eq, Ord)

instance Pretty Library where
  pretty = \case
    ConstructiveReals -> "Stdlib.Reals.Reals"
    StdlibString -> "Stdlib.Strings.String"

data VehicleModule
  = VehicleQLL
  | VehicleUtils
  | VehicleValidate
  deriving stock (Eq, Ord)

instance Pretty VehicleModule where
  pretty = \case
    VehicleQLL -> "qll"
    VehicleUtils -> "utils"
    VehicleValidate -> "validate"

data Scope
  = RingScope
  | OrderScope
  | FormScope
  | StringScope
  | QLLScope
  deriving stock (Eq, Ord)

instance Pretty Scope where
  pretty = \case
    RingScope -> "ring_scope"
    OrderScope -> "order_scope"
    FormScope -> "form_scope"
    StringScope -> "string_scope"
    QLLScope -> "qll_scope"

importStatements :: Set Dependency -> Code
importStatements deps = vsep $ map pretty (Set.toList deps)

preamble :: Set Dependency -> Code
preamble deps
  | Set.member (RequireImport ConstructiveReals) deps =
      "Notation" <+> "R" <+> ":=" <+> align "Rdefinitions.R" <> "."
  | Set.member (MathcompImport Reals) deps =
      "Parameter" <+> "R" <+> ":" <+> align "realType" <> "."
  | otherwise = ""

--------------------------------------------------------------------------------
-- Compilation Context & Monad Stack

-- | Controls whether tensor types and expressions compile to raw mathcomp
-- tensors (@'nT[R]_[ds]@, @'sT[R]@) or to QLL DSL terms (@@term _ [tuple ...]@).
data TypeMode
  = RawTensorType
  | QLLTermType
  deriving stock (Eq, Show)

-- | Classification of top-level declarations into raw mathcomp tensor functions
-- (invoked via @app@) and raw mathcomp tensor constants (lifted via @t.[::]%:C@).
data DeclClassification = DeclClassification
  { -- | @\@network@ declarations and @foreach@-based tensor functions (e.g. @normalise@).
    rawFunctionIds :: Set Identifier,
    -- | Non-scalar tensor constants (e.g. @minimumInputValues@) and scalar constants they reference (e.g. @pi@).
    rawValueIds :: Set Identifier
  }

-- | Read-only compilation environment threaded via 'MonadReader'.
data QLLCompileEnv = QLLCompileEnv
  { declClassification :: DeclClassification,
    -- | Quantified tensor variable names that should render as @"x"%:V@.
    quantifiedVars :: Set Name,
    typeMode :: TypeMode
  }

-- | Monad constraint stack for QLLRocq compilation.
type MonadQLLRocqCompile m =
  ( MonadBackend m,
    MonadNameContext m,
    MonadReader QLLCompileEnv m
  )

-- | Pre-pass over the program to identify raw mathcomp tensor functions
-- (@\@network@s and @ForeachTensor@ functions) and raw tensor constants
-- (@StackTensor@, non-scalar @RatTensorLiteral@, and their scalar dependencies).
classifyDecls :: Prog DecidabilityBuiltin -> DeclClassification
classifyDecls _prog = developerError "TODO: implement classifyDecls"

--------------------------------------------------------------------------------
-- Intermediate results of compilation (precedence & notation helpers)

type Precedence = Int

functionApplicationPrecedence :: Maybe Precedence
functionApplicationPrecedence = Just 0

data Associativity
  = LeftAssociative
  | RightAssociative
  | NotAssociative

type Code = Doc (Set Dependency, Maybe Precedence)

getPrecedence :: Code -> Maybe Precedence
getPrecedence e = maybe (developerError $ "missing annotation for" <+> e) snd (docAnn e)

annotateConstant :: [Dependency] -> Code -> Code
annotateConstant dependencies = annotate (Set.fromList dependencies, Nothing)

-- | Compile standard Rocq function application @f a1 a2 ...@ with bracketing.
compileApplication :: (MonadQLLRocqCompile m) => [Dependency] -> Code -> [Arg DecidabilityBuiltin] -> m Code
compileApplication dependencies fun args = do
  (precedence, annDoc) <-
    if null args
      then return (getPrecedence fun, fun)
      else do
        compiledArgs <- traverseArgs compileExpr args
        bracketedArgs <- bracketArgs (replicate (length compiledArgs) functionApplicationPrecedence) compiledArgs
        return (functionApplicationPrecedence, hsep (fun : bracketedArgs))

  return $ annotate (Set.fromList dependencies, precedence) annDoc

-- | Compile a Rocq notation template (e.g. @"$0 + $1"@, @"$0 ∧[ p ] $1"@) with
-- precedence- and associativity-aware argument bracketing.
compileNotationAndArgs ::
  (MonadQLLRocqCompile m) =>
  [Dependency] ->
  Associativity ->
  Maybe Precedence ->
  Text ->
  Maybe Text ->
  [Arg DecidabilityBuiltin] ->
  m Code
compileNotationAndArgs dependencies associativity precedence op mFn args
  | not (all isExplicit args) = fallback
  | otherwise = do
      compiledArgs <- traverseArgs compileExpr args
      bracketedArgs <- bracketArgs (operandLevels associativity precedence (length compiledArgs)) compiledArgs
      let doc = insertNotationArgs op bracketedArgs
      maybe fallback (return . annotate (Set.fromList dependencies, precedence)) doc
  where
    fallback = case mFn of
      Just fn -> compileApplication dependencies (pretty fn) args
      Nothing ->
        developerError $
          "Failed to process notation:"
            <+> pretty op
            <+> "with"
            <+> pretty (length args)
            <+> "arguments"

-- | Inserts arguments to Rocq-style notation
-- e.g. insertNotationArgs "'T[$2]_($1)'" [nil, R] = Just "'T[R]_(nil)'"
-- supports placeholders $0 .. $9, 10 arguments
insertNotationArgs :: Text -> [Code] -> Maybe Code
insertNotationArgs rawOp as = concatWith (<>) <$> go rawOp
  where
    go :: Text -> Maybe [Code]
    go opText = case Text.break (== '$') opText of
      (_, t) | Text.null t -> Just [pretty opText]
      (prefix, t) -> do
        (_, t') <- Text.uncons t
        (nText, maybeSuffix) <- Text.uncons t'
        let n = Text.Read.digitToInt nText
        arg <- atMaybe as n
        suffix <- go maybeSuffix
        return $ pretty prefix : arg : suffix

    atMaybe :: [a] -> Int -> Maybe a
    atMaybe [] _ = Nothing
    atMaybe (x : _) 0 = Just x
    atMaybe (_ : xs) n = atMaybe xs (n - 1)

operandLevels :: Associativity -> Maybe Precedence -> Int -> [Maybe Precedence]
operandLevels associativity precedence numArgs =
  [if onAssociativeSide index then fmap (+ 1) precedence else precedence | index <- [0 .. numArgs - 1]]
  where
    onAssociativeSide index = case associativity of
      LeftAssociative -> index == 0
      RightAssociative -> index == numArgs - 1
      NotAssociative -> False

bracketArgs :: (MonadQLLRocqCompile m) => [Maybe Precedence] -> [GenericArg Code] -> m [Code]
bracketArgs argLevels args = traverse bracketArg (zip argLevels args)
  where
    bracketArg :: (MonadQLLRocqCompile m) => (Maybe Precedence, GenericArg Code) -> m Code
    bracketArg (maybeParentPrecedence, arg) = do
      let body = argExpr arg
      return $ case visibilityOf arg of
        Instance {} -> annotate (mempty, Nothing) $ braces (braces body)
        Implicit {} -> annotate (mempty, Nothing) $ braces body
        Explicit {} -> case (getPrecedence body, maybeParentPrecedence) of
          (Just argPrecedence, Just parentPrecedence)
            | argPrecedence >= parentPrecedence -> annotate (mempty, Nothing) $ parens body
            | otherwise -> body
          _ -> body

--------------------------------------------------------------------------------
-- Program & Declaration Compilation

-- | Compile all declarations in a Vehicle program.
compileProg :: (MonadQLLRocqCompile m) => QLLRocqOptions -> Prog DecidabilityBuiltin -> m Code
compileProg opts (Main ds) = do
  decls <- catMaybes <$> traverse (compileDecl opts) ds
  return $ vsep2 decls

-- | Compile a single top-level Vehicle declaration.
compileDecl :: (MonadQLLRocqCompile m) => QLLRocqOptions -> Decl DecidabilityBuiltin -> m (Maybe Code)
compileDecl opts = \case
  DefAbstract _ n _ t ->
    Just <$> compilePostulate n t
  DefFunction p n funSort t e -> case funSort of
    TypeDecl binderCount -> Just <$> compileFunctionDecl n binderCount t e
    FunctionDecl binderCount Nothing -> Just <$> compileFunctionDecl n binderCount t e
    FunctionDecl _ (Just AnnProperty) -> Just <$> compileProperty opts n e
    FunctionDecl _ (Just AnnInstance {}) -> throwError [UnimplementedFeature p "Compiling instances to QLLRocq"]
    ProjectionDecl {} -> return Nothing
    EnumConstructorDecl -> throwError [UnimplementedFeature p "Compiling enums to QLLRocq"]
  DefRecord p n _ telescope fields _supports ->
    Just <$> compileRecordDecl p n telescope fields
  DefEnum p _ _ -> throwError [UnimplementedFeature p "Compiling enums to QLLRocq"]

withTypeMode :: (MonadQLLRocqCompile m) => TypeMode -> m a -> m a
withTypeMode mode = local (\env -> env {typeMode = mode})

withRocqBinder :: (MonadQLLRocqCompile m) => Binder DecidabilityBuiltin -> m a -> m a
withRocqBinder binder =
  addNameToContext binder
    . local
      ( \env ->
          env
            { quantifiedVars =
                Set.delete
                  (getBinderName binder)
                  ( quantifiedVars
                      env
                  )
            }
      )

-- | Compile an abstract declaration (@\@network@, @\@parameter@, @\@dataset@)
-- as a Rocq @Parameter@ in 'RawTensorType' mode so network types match @app@.
compilePostulate :: (MonadQLLRocqCompile m) => Identifier -> Type DecidabilityBuiltin -> m Code
compilePostulate ident t = do
  let name = compileIdentifier ident
  typ <- withTypeMode RawTensorType (compileExpr t)
  return $ "Parameter" <+> name <+> ":" <+> align typ <> "."

-- | Compile a function or type synonym declaration. Dispatches to
-- 'RawTensorType' mode for declarations in 'rawFunctionIds'/'rawValueIds'
-- and 'QLLTermType' mode otherwise.
compileFunctionDecl ::
  (MonadQLLRocqCompile m) =>
  Identifier ->
  LHSBinderCount ->
  Type DecidabilityBuiltin ->
  Expr DecidabilityBuiltin ->
  m Code
compileFunctionDecl ident binderCount t e = do
  DeclClassification {..} <- asks declClassification
  let mode =
        if Set.member ident rawFunctionIds || Set.member ident rawValueIds
          then RawTensorType
          else QLLTermType
  withTypeMode mode $ do
    let (binders, body) = extractDeclBinders binderCount t e
    binders' <- compileTopLevelBinders binders
    (_, cbody) <- compileBinders binders (compileExpr body)
    defType <- resolveReturnType binders' t
    return $ compileFunDef (compileIdentifier ident) defType binders' cbody

-- | Compile a non-parameterised record declaration to a Rocq @Record@.
compileRecordDecl ::
  (MonadQLLRocqCompile m) =>
  Provenance ->
  Identifier ->
  Telescope DecidabilityBuiltin ->
  RecordFields DecidabilityBuiltin ->
  m Code
compileRecordDecl p ident telescope fields = do
  t' <-
    if null telescope
      then return (compileType 0)
      else throwError [UnimplementedFeature p "Compiling parameterised records to QLLRocq"]
  fs' <- traverseRecordFields compileExpr fields
  return $
    "Record"
      <+> compileIdentifier ident
      <+> ":"
      <+> t'
      <+> ":="
      <> line
      <> indent 2 (encloseSep (lbrace <> space) (line <> rbrace) (semi <> space) $ fmap (\(field, fieldType) -> pretty field <+> ":" <+> fieldType) fs')
      <> "."

-- | Extract leading LHS binders paired with their Pi-type annotations.
extractDeclBinders ::
  LHSBinderCount ->
  Type DecidabilityBuiltin ->
  Expr DecidabilityBuiltin ->
  ([Binder DecidabilityBuiltin], Expr DecidabilityBuiltin)
extractDeclBinders binderCount typ expr
  | binderCount == 0 = ([], expr)
  | otherwise = case (typ, expr) of
      (Pi _ piBinder piBody, Lam _ lamBinder lamBody) -> do
        -- We want the name from the lambda binder and the type from the
        -- pi binder as this is usually what the user will write.
        let compositeBinder = replaceBinderType (typeOf piBinder) lamBinder
        first (compositeBinder :) (extractDeclBinders (binderCount - 1) piBody lamBody)
      (_, _) -> ([], expr)

-- | Compile a @\@property@ declaration to a @formula@ definition
-- (@Definition <name> : @formula R := <body>.@).
compileProperty :: (MonadQLLRocqCompile m) => QLLRocqOptions -> Identifier -> Expr DecidabilityBuiltin -> m Code
compileProperty opts ident expr = do
  let propertyName = compileIdentifier ident
  propertyBody <- compileExpr expr
  let deps = Set.fromList [VehicleImport VehicleQLL, MathcompImport Reals]
  case verificationCache opts of
    Nothing ->
      return $
        annotate (deps, Nothing) $
          "Definition" <+> propertyName <+> ": @formula R :=" <+> propertyBody <> "."
    Just _ ->
      throwError [UnimplementedFeature (provenanceOf expr) "Compiling cached verification proofs to QLLRocq"]

-- | Compile top-level explicit binders for a @Definition@.
compileTopLevelBinders :: (MonadQLLRocqCompile m) => [Binder DecidabilityBuiltin] -> m [Code]
compileTopLevelBinders [] = return []
compileTopLevelBinders (b : bs) = do
  b' <- compileTopLevelBinder b
  withRocqBinder b $ case b' of
    Nothing -> compileTopLevelBinders bs
    Just bc -> do
      bsc <- compileTopLevelBinders bs
      return $ bc : bsc

-- | Compile a single top-level explicit binder @(name : type)@.
compileTopLevelBinder :: (MonadQLLRocqCompile m) => Binder DecidabilityBuiltin -> m (Maybe Code)
compileTopLevelBinder binder
  | visibilityOf binder /= Explicit = pure Nothing
  | otherwise = do
      let binderName = pretty (getBinderName binder)
      binderType <- compileExpr (typeOf binder)
      pure . Just . parens $ binderName <+> ":" <+> binderType

-- | Compile a list of binders in scope of a body computation.
compileBinders :: (MonadQLLRocqCompile m) => [Binder DecidabilityBuiltin] -> m Code -> m ([Code], Code)
compileBinders [] c = ([],) <$> c
compileBinders (b : bs) c = do
  (cbs, cc) <- withRocqBinder b $ compileBinders bs c
  cb <- compileBinder b
  return (cb : cbs, cc)

-- | Compile a single binder with visibility brackets.
compileBinder :: (MonadQLLRocqCompile m) => Binder DecidabilityBuiltin -> m Code
compileBinder binder = do
  binderType <- compileExpr (typeOf binder)
  (binderDoc, noExplicitBrackets) <- case binderNamingForm binder of
    OnlyName name _ -> return (pretty name, True)
    OnlyType -> return (binderType, True)
    NameAndType name _ -> do
      let annName = annotate (Set.empty, Nothing) (pretty name <+> ":" <+> binderType)
      return (annName, False)

  return $ binderBrackets noExplicitBrackets (visibilityOf binder) binderDoc

-- | Wrap a compiled binder in visibility-appropriate brackets.
binderBrackets :: Bool -> Visibility -> Code -> Code
binderBrackets True Explicit {} = id
binderBrackets False Explicit {} = parens
binderBrackets _topLevel Implicit {} = braces
binderBrackets _topLevel Instance {} = braces . braces

-- | Resolve the return type of a definition after stripping its leading binders.
resolveReturnType :: (MonadQLLRocqCompile m) => [Code] -> Expr DecidabilityBuiltin -> m Code
resolveReturnType (_ : bs) (Pi _ binder r) = withRocqBinder binder $ resolveReturnType bs r
resolveReturnType _ e = compileExpr e

-- | Compile a record field assignment @field := value@.
compileRecordField :: (MonadQLLRocqCompile m) => GenericRecordField (Expr DecidabilityBuiltin) -> m Code
compileRecordField (field, fieldValue) = do
  fieldValue' <- compileExpr fieldValue
  return $ pretty field <+> ":=" <+> fieldValue'

-- | Format a Rocq @Definition@ header and body.
compileFunDef :: Code -> Code -> [Code] -> Code -> Code
compileFunDef name t bindings e =
  "Definition"
    <+> name
    <+> (if null bindings then mempty else hsep bindings <> " ")
    <> ":"
    <+> align t
    <+> ":="
    <+> e
    <> "."

-- | Compile a @let@ binder @name := expr@.
compileLetBinder :: (MonadQLLRocqCompile m) => LetBinder (Expr DecidabilityBuiltin) -> m Code
compileLetBinder (binder, expr) = do
  let binderName = pretty (getBinderName binder)
  cExpr <- compileExpr expr
  return $ binderName <+> ":=" <+> cExpr

-- | Render a Vehicle 'Identifier' as a Rocq identifier.
compileIdentifier :: Identifier -> Code
compileIdentifier ident = pretty (nameOf ident :: Name)

-- | Compile universe level 0 to @Type@.
compileType :: UniverseLevel -> Code
compileType (UniverseLevel l)
  | l == 0 = "Type"
  | otherwise =
      developerError
        "compilation of higher-level universes to QLLRocq unsupported"

--------------------------------------------------------------------------------
-- Expression, Term & Builtin Compilation

-- | Compile a Vehicle expression to QLLRocq code. Renders quantified tensor
-- variables as @"name"%:V@, lifts scalar raw tensor references via @t.[::]%:C@,
-- and dispatches applications and builtins.
compileExpr :: (MonadQLLRocqCompile m) => Expr DecidabilityBuiltin -> m Code
compileExpr expr = do
  logEntry expr
  DeclClassification {..} <- asks declClassification
  mode <- asks typeMode
  result <- case expr of
    Universe p l
      | l == 0 -> return $ compileType l
      | otherwise -> throwError [UnimplementedFeature p "Compiling higher-level universes to QLLRocq"]
    FreeVar _ n ->
      if mode == QLLTermType && Set.member n rawValueIds
        then
          return $
            annotateConstant
              [VehicleImport VehicleQLL, VehicleImport VehicleUtils, Open QLLScope]
              (parens (pretty (nameOf n) <> ".[::]") <> "%:C")
        else return $ annotateConstant [] (pretty (nameOf n))
    BoundVar p ix -> do
      n <- ixToProperName p ix
      qVars <- asks quantifiedVars
      if mode == QLLTermType && Set.member n qVars
        then
          return $
            annotateConstant
              [VehicleImport VehicleQLL, RequireImport StdlibString, Open StringScope, Open QLLScope]
              (dquotes (pretty n) <> "%:V")
        else return $ annotateConstant [] (pretty n)
    Pi _ binder result -> case binderNamingForm binder of
      OnlyType -> compileFunctionType [argFromBinder binder (typeOf binder), explicit result]
      _ -> do
        let (binders, body) = foldPiBinders binder result
        compileTypeLevelQuantifier Forall (binder :| binders) body
    Let _ bound binder body -> do
      cBoundExpr <- compileLetBinder (binder, bound)
      cBody <- withRocqBinder binder $ compileExpr body
      return $ annotate (mempty, Just 200) ("let" <+> cBoundExpr <+> "in" <+> cBody)
    Lam _ binder body -> compileLam binder body
    Builtin p b -> compileBuiltin p b []
    App fun args -> compileApp fun args
    Record _p _i fs -> do
      fs' <- traverse compileRecordField fs
      return $ annotateConstant [] $ encloseSep (lbrace <> "|" <> space) (space <> "|" <> rbrace) (semi <> space) fs'
    RecordProj _p _t r field ->
      compileNotationAndArgs [] NotAssociative Nothing ("$0.(" <> nameOf field <> ")") (Just $ nameOf field) [explicit r]
  logExit result
  return result

-- | Compile an application node. Applications of builtins dispatch to
-- 'compileBuiltin'; applications of 'rawFunctionIds' in 'QLLTermType' mode
-- emit @app f arg@; all other applications use 'compileApplication'.
compileApp :: (MonadQLLRocqCompile m) => Expr DecidabilityBuiltin -> NonEmpty (Arg DecidabilityBuiltin) -> m Code
compileApp fun args = case fun of
  Builtin p b -> do
    let userArgs = builtinAppArgs b args
    compileBuiltin p b userArgs
  FreeVar _ ident -> do
    DeclClassification {..} <- asks declClassification
    mode <- asks typeMode
    let userArgs = NonEmpty.filter (not . wasInsertedByCompiler) args
    if mode == QLLTermType && Set.member ident rawFunctionIds
      then compileApplication [VehicleImport VehicleQLL, Open QLLScope] (annotateConstant [] "app") (explicit fun : userArgs)
      else do
        cFun <- compileExpr fun
        compileApplication [] cFun userArgs
  _ -> do
    let userArgs = NonEmpty.filter (not . wasInsertedByCompiler) args
    cFun <- compileExpr fun
    compileApplication [] cFun userArgs

-- | Check whether an expression evaluates purely to a raw mathcomp tensor
-- (referencing 'rawValueIds') so it can be compiled in 'RawTensorType' mode
-- and lifted into a QLL @term@ via @(e.[::])%:C@.
isRawTensorExpr :: DeclClassification -> Expr DecidabilityBuiltin -> Bool
isRawTensorExpr classification@DeclClassification {..} = \case
  FreeVar _ ident -> Set.member ident rawValueIds
  App (Builtin _ (StandardBuiltinFunction AtTensor)) args ->
    case NonEmpty.filter (not . wasInsertedByCompiler) args of
      tensorArg : _ -> isRawTensorExpr classification (argExpr tensorArg)
      _ -> False
  _ -> False

-- | Check whether a proposition is a decidable @Index@ or @Nat@ comparison
-- (e.g. @i != j@) that should be compiled as a Rocq @if ... then ... else ftrue@
-- guard in @formula@.
isDecidableIndexOrNatProp :: Expr DecidabilityBuiltin -> Bool
isDecidableIndexOrNatProp = \case
  App (Builtin _ (DecidabilityBuiltinFunction (PropCompareIndex _))) _ -> True
  App (Builtin _ (DecidabilityBuiltinFunction (PropCompareNat _))) _ -> True
  App (Builtin _ (StandardBuiltinFunction (CompareIndex _))) _ -> True
  App (Builtin _ (StandardBuiltinFunction (CompareNat _))) _ -> True
  App (Builtin _ (DecidabilityBuiltinFunction BoolTensorToProp)) [arg] ->
    isDecidableIndexOrNatProp (argExpr arg)
  _ -> False

-- | Compile a 'DecidabilityBuiltin' application to QLLRocq (handling QLL
-- @term@ arithmetic, @index@, @lin_ineq@ comparisons, @formula@ connectives
-- and quantifiers, and raw mathcomp builtins in 'RawTensorType' mode).
compileBuiltin :: (MonadQLLRocqCompile m) => Provenance -> DecidabilityBuiltin -> [Arg DecidabilityBuiltin] -> m Code
compileBuiltin p b args = do
  mode <- asks typeMode
  classification <- asks declClassification
  case b of
    StandardBuiltinType t -> case t of
      BoolType -> return $ annotateConstant [] "bool"
      -- For the Rocq backend, rationals are promoted to reals
      RatType -> return $ annotateConstant [MathcompImport Reals] "R"
      UnitType -> return $ annotateConstant [] "unit"
      NatType -> return $ annotateConstant [] "nat"
      ListType -> compileApplication [MathcompImport Boot] "seq" args
      TensorType
        | isScalarBoolTensorType args -> case mode of
            QLLTermType -> return $ annotateConstant [VehicleImport VehicleQLL, MathcompImport Reals] "@formula R"
            RawTensorType -> return $ annotateConstant [] "bool"
        | otherwise -> compileTensorType args
      IndexType -> compileNotationAndArgs [MathcompImport Boot] NotAssociative Nothing "'I_$0" (Just "ordinal") args
      VectorType -> compileNotationAndArgs [MathcompImport Boot] NotAssociative (Just 2) "$0.-tuple $1" Nothing args
    StandardBuiltinConstructor c -> case c of
      Nil -> return $ annotateConstant [MathcompImport Boot] "nil"
      Cons -> compileNotationAndArgs [MathcompImport Boot] RightAssociative (Just 60) "$0 :: $1" (Just "cons") args
      UnitLiteral -> return $ annotateConstant [] "tt"
      IndexLiteral n -> return $ compileIndexLiteral n
      NatLiteral n -> return $ compileNatLiteral n
      NatTensorLiteral t -> return $ compileTensorLiteral compileNatLiteral t
      BoolTensorLiteral t -> case mode of
        QLLTermType -> case (shapeOf t, toList t) of
          ([], [True]) -> return $ annotateConstant [VehicleImport VehicleQLL] "ftrue"
          ([], [False]) -> return $ annotateConstant [VehicleImport VehicleQLL] "ffalse"
          _ -> unsupportedError
        RawTensorType -> return $ compileTensorLiteral compileBoolLiteral t
      RatTensorLiteral t -> compileRatTensorLiteral p t
      EnumLiteral {} -> unsupportedError
      VectorLiteral -> compileVecLiteral args
    StandardBuiltinFunction f -> case f of
      And
        | mode == QLLTermType -> compilePropAnd args
        | otherwise -> compileNotationAndArgs [] LeftAssociative (Just 40) "$0 && $1" (Just "andb") args
      Or
        | mode == QLLTermType -> compilePropOr args
        | otherwise -> compileNotationAndArgs [] LeftAssociative (Just 50) "$0 || $1" (Just "orb") args
      Not
        | mode == QLLTermType -> compilePropNot args
        | otherwise -> compileNotationAndArgs [MathcompImport Boot] RightAssociative (Just 35) "~~ $0" (Just "negb") args
      Implies
        | mode == QLLTermType -> compilePropImplies args
        | otherwise -> compileNotationAndArgs [MathcompImport Boot] RightAssociative (Just 55) "$0 ==> $1" (Just "implb") args
      Add AddNat -> compileNotationAndArgs [MathcompImport Algebra, Open RingScope] LeftAssociative (Just 50) "$0 + $1" (Just "+%R") args
      Mul MulNat -> compileNotationAndArgs [MathcompImport Algebra, Open RingScope] LeftAssociative (Just 40) "$0 * $1" (Just "*%R") args
      Add AddRatTensor -> compileNotationAndArgs (arithDeps mode) LeftAssociative (Just 50) "$0 + $1" (Just ("+%" <> (arithCons mode))) args
      Sub SubRatTensor -> compileNotationAndArgs (arithDeps mode) LeftAssociative (Just 50) "$0 - $1" Nothing args
      Mul MulRatTensor -> compileNotationAndArgs (arithDeps mode) LeftAssociative (Just 40) "$0 * $1" (Just ("*%" <> (arithCons mode))) args
      Div DivRatTensor -> compileNotationAndArgs (arithDeps mode) LeftAssociative (Just 40) "$0 / $1" Nothing args
      Neg NegRatTensor -> compileNotationAndArgs (arithDeps mode) RightAssociative (Just 35) "- $0" (Just ("-%" <> (arithCons mode))) args
      Min MinRatTensor -> unsupportedError
      Max MaxRatTensor -> unsupportedError
      CompareIndex op -> compileIndexOrNatComparison op args
      CompareNat op -> compileIndexOrNatComparison op args
      CompareRatTensor op -> case decideIfPointwiseOrReductionComparison args of
        Pointwise as -> compileQLLComparison op as
        Reduced as -> compileQLLComparison op as
      FoldList -> compileApplication [MathcompImport Boot] "foldr" args
      MapList -> compileApplication [MathcompImport Boot] "map" args
      ReverseList -> compileApplication [MathcompImport Boot] "rev" args
      AppendList {} -> unsupportedError
      ReduceAndTensor -> unsupportedError
      ReduceOrTensor -> unsupportedError
      ReduceAddRatTensor -> unsupportedError
      ReduceMinRatTensor -> unsupportedError
      ReduceMaxRatTensor -> unsupportedError
      ReduceMulRatTensor -> unsupportedError
      ConstTensor
        | mode == QLLTermType -> compileNotationAndArgs [VehicleImport VehicleQLL, Open QLLScope] NotAssociative (Just 2) "$0%:C" (Just "const") args
        | otherwise -> compileApplication [MathcompImport Algebra] "const_t" args
      QuantifyRatTensor q _ -> compileTensorQuantifier p q args
      AtTensor
        | mode == QLLTermType -> compileAtTensor classification args
        | otherwise -> compileNotationAndArgs [MathcompImport Algebra, Open RingScope] NotAssociative (Just 30) "$0 ^^ $1" (Just "nindex") args
      If -> compileNotationAndArgs [MathcompImport Boot] NotAssociative (Just 200) "if $0 then $1 else $2" Nothing args
      ForeachTensor
        | mode == RawTensorType -> compileApplication [MathcompImport Algebra] "nstack" args
        | otherwise -> unsupportedError
      StackTensor
        | mode == RawTensorType -> compileStack args
        | otherwise -> unsupportedError
      Transpose -> unsupportedError
      AtVector -> compileApplication [MathcompImport Boot] "tnth" args
      ForeachVector -> compileApplication [VehicleImport VehicleUtils] "foreachTuple" args
      QuantifyRecord q -> unsupportedError
      SearchRatTensor {} -> unsupportedError
      WhereTensor {} -> unsupportedError
      Case {} -> unsupportedError
      EnumToIndex {} -> unsupportedError
      EnumFromIndex {} -> unsupportedError
      Iterate -> unsupportedError
      Pow {} -> unsupportedError
      Log {} -> unsupportedError
      Exp {} -> unsupportedError
    DecidabilityBuiltinFunction f -> case f of
      PropType -> return $ annotateConstant [VehicleImport VehicleQLL, MathcompImport Reals] "@formula R"
      PropTrue -> return $ annotateConstant [VehicleImport VehicleQLL] "ftrue"
      PropFalse -> return $ annotateConstant [VehicleImport VehicleQLL] "ffalse"
      PropNot -> compilePropNot args
      PropAnd -> compilePropAnd args
      PropOr -> compilePropOr args
      PropImplies -> compilePropImplies args
      PropCompareIndex op -> compileIndexOrNatComparison op args
      PropCompareNat op -> compileIndexOrNatComparison op args
      PropCompareRatTensor op -> compileQLLComparison op args
      BoolTensorToProp -> case args of
        [arg] -> compileExpr (argExpr arg)
        _ -> developerError "BoolTensorToProp: expected a single argument"
      BoolVectorToProp -> monoError
      PropQuantifyFinite q -> do
        let finiteArgs = getFiniteQuantifierArgs args
        case indexQuantifierSize finiteArgs of
          Just {} -> compileIndexQuantifier q finiteArgs
          Nothing -> do
            let (binder, body) = finiteQuantifierBinderAndBody finiteArgs
            compileTypeLevelQuantifier q [binder] body
      PropQuantifyInList q -> unsupportedError
      PropNaryProduct -> unsupportedError
      PropNaryProductForeach -> unsupportedError
      PropNaryProductAt -> unsupportedError
    DecidabilityBuiltinTypeClass {} -> monoError
    DecidabilityBuiltinTypeClassOp {} -> monoError
    StandardBuiltinDerivedFunction f -> compileDerivedFunction p f args
  where
    unsupportedError = throwError [UnimplementedFeature p (unsupportedBuiltinFeature b "QLLRocq")]

    monoError :: a
    monoError =
      developerError $
        "Monomorphisation should have got rid of"
          <+> quotePretty (show b)

    arithDeps mode = case mode of
      QLLTermType -> [VehicleImport VehicleQLL, Open QLLScope]
      RawTensorType -> [MathcompImport Algebra]

    arithCons mode = case mode of
      QLLTermType -> "qll"
      _ -> "R"

    compilePropImplies = \case
      [lhs, rhs]
        | isDecidableIndexOrNatProp (argExpr lhs) ->
            compileNotationAndArgs
              [MathcompImport Boot, VehicleImport VehicleQLL]
              NotAssociative
              (Just 200)
              "if $0 then $1 else ftrue"
              Nothing
              [lhs, rhs]
      as ->
        compileNotationAndArgs [VehicleImport VehicleQLL, Open QLLScope] RightAssociative (Just 90) "$0 ==> $1" (Just "fimp") as

    compileAtTensor classification = \case
      [tArg, iArg]
        | isRawTensorExpr classification (argExpr tArg) -> do
            cRaw <-
              withTypeMode RawTensorType $
                compileNotationAndArgs [MathcompImport Algebra, Open RingScope] NotAssociative (Just 30) ("$0 ^^ $1") (Just "nindex") [tArg, iArg]
            return $
              annotateConstant
                [VehicleImport VehicleQLL, VehicleImport VehicleUtils, Open QLLScope]
                (parens (cRaw <> ".[::]") <> "%:C")
      as -> compileApplication [VehicleImport VehicleQLL, Open QLLScope] (annotateConstant [] "index") as

    compilePropAnd = compileNotationAndArgs [VehicleImport VehicleQLL, Open QLLScope] RightAssociative (Just 80) "$0 /\\ $1" (Just "fand")
    compilePropOr = compileNotationAndArgs [VehicleImport VehicleQLL, Open QLLScope] RightAssociative (Just 85) "$0 \\/ $1" (Just "for_")
    compilePropNot = compileNotationAndArgs [VehicleImport VehicleQLL, Open QLLScope] RightAssociative (Just 75) "~ $0" (Just "fnot")

-- | Compile a tensor comparison into a @formula@ over @lin_ineq@:
-- @Le@/@Lt@/@Eq@ -> @atom (x <=/< /== y)@, @Ge@/@Gt@ -> swapped @atom (y <=/< x)@,
-- @Ne@ -> @~ (atom (x == y))@.
compileQLLComparison :: (MonadQLLRocqCompile m) => ComparisonOp -> [Arg DecidabilityBuiltin] -> m Code
compileQLLComparison _op _args = developerError "TODO: implement compileQLLComparison"

-- | Compile a decidable @Index@ or @Nat@ comparison (e.g. @(i != j)%N@).
compileIndexOrNatComparison :: (MonadQLLRocqCompile m) => ComparisonOp -> [Arg DecidabilityBuiltin] -> m Code
compileIndexOrNatComparison _op _args = developerError "TODO: implement compileIndexOrNatComparison"

-- | Compile a 'DerivedFunction' (@QuantifyFinite@, @TypeAnn@, etc.).
compileDerivedFunction :: (MonadQLLRocqCompile m) => Provenance -> DerivedFunction -> [Arg DecidabilityBuiltin] -> m Code
compileDerivedFunction _p _fn _args = developerError "TODO: implement compileDerivedFunction"

-- | Compile a quantifier over @Tensor Real ds@ directly into @fforall@ or
-- @fexists@ in @formula@, adding the bound variable name to 'quantifiedVars'
-- so occurrences in the body compile to @"name"%:V@.
compileTensorQuantifier :: (MonadQLLRocqCompile m) => Provenance -> Quantifier -> [Arg DecidabilityBuiltin] -> m Code
compileTensorQuantifier _p _q _args = developerError "TODO: implement compileTensorQuantifier"

-- | Compile a finite quantifier over @Index n@ directly into @fforall_idx@ or
-- @fexists_idx@ in @formula@ (e.g. @fforall_idx (fun i => ...)@), supporting
-- both concrete and symbolic @n@ in any polarity.
compileIndexQuantifier :: (MonadQLLRocqCompile m) => Quantifier -> FiniteQuantifierArgs -> m Code
compileIndexQuantifier _q _finiteArgs = developerError "TODO: implement compileIndexQuantifier"

-- | Compile a Rocq type-level quantifier (@forall@ / @exists@).
compileTypeLevelQuantifier ::
  (MonadQLLRocqCompile m) =>
  Quantifier ->
  NonEmpty (Binder DecidabilityBuiltin) ->
  Expr DecidabilityBuiltin ->
  m Code
compileTypeLevelQuantifier q binders body = do
  (cBinders, cBody) <- compileBinders (NonEmpty.toList binders) (compileExpr body)
  quant <- case q of
    Forall -> return "forall"
    Exists -> return "exists"
  return $ annotate (mempty, Just 200) (quant <+> hsep cBinders <> "," <+> cBody)

-- | Compile a function type @A -> B@.
compileFunctionType :: (MonadQLLRocqCompile m) => [Arg DecidabilityBuiltin] -> m Code
compileFunctionType = compileNotationAndArgs [MathcompImport Boot] RightAssociative (Just 99) "$0 -> $1" (Just "implies")

-- | Compile a lambda abstraction @fun x => body@.
compileLam :: (MonadQLLRocqCompile m) => Binder DecidabilityBuiltin -> Expr DecidabilityBuiltin -> m Code
compileLam binder expr = do
  let (binders, body) = foldLamBinders binder expr
  (cBinders, cBody) <- compileBinders (binder : binders) (compileExpr body)
  return $ annotate (mempty, Just 200) ("fun" <+> hsep cBinders <+> "=>" <+> cBody)

-- | Compile a @Tensor@ type according to 'typeMode':
-- 'RawTensorType' -> @'sT[R]@ / @'nT[R]_[d1, .., dk]@;
-- 'QLLTermType' -> @@term _ [tuple]@ / @@term _ [tuple d1%:posnat; ..; dk%:posnat]@.
compileTensorType :: (MonadQLLRocqCompile m) => [Arg DecidabilityBuiltin] -> m Code
compileTensorType _args = developerError "TODO: implement compileTensorType"

-- | Walk a @Nat@ @Cons@/@Nil@ dimension list expression and compile each element.
compileDimList :: (MonadQLLRocqCompile m) => Expr DecidabilityBuiltin -> m [Code]
compileDimList = go []
  where
    go :: (MonadQLLRocqCompile m) => [Code] -> Expr DecidabilityBuiltin -> m [Code]
    go acc = \case
      INil _ -> return (reverse acc)
      ICons _ x xs -> do
        x' <- compileDimElem x
        go (x' : acc) xs
      _ -> developerError "compileDimList: dimension list is not a Cons/Nil chain"
    compileDimElem :: (MonadQLLRocqCompile m) => Expr DecidabilityBuiltin -> m Code
    compileDimElem (INatLiteral n) = return $ pretty n
    compileDimElem e = compileExpr e

-- | Compile a rational tensor literal: scalar literals become @(r : R)%:C@ in
-- 'QLLTermType' mode (rejecting non-scalar literals); in 'RawTensorType' mode
-- delegates to 'compileTensorLiteral'.
compileRatTensorLiteral :: (MonadQLLRocqCompile m) => Provenance -> Tensor ExtendedRational -> m Code
compileRatTensorLiteral _p _t = developerError "TODO: implement compileRatTensorLiteral"

-- | Compile a raw mathcomp tensor literal (@const_t@, @ntensor_of_tuple@, @nstack_tuple@).
compileTensorLiteral :: (a -> Code) -> Tensor a -> Code
compileTensorLiteral compileElement t = annotate ([MathcompImport Algebra, Open RingScope], functionApplicationPrecedence) $ case (shapeOf t, toList t) of
  ([], [x]) -> "const_t" <+> compileElement x
  _ -> foldMapTensor compileElement toTensor t
  where
    toTensor :: TensorShape -> [Code] -> Code
    toTensor shape values = case shape of
      [] -> "ntensor_of_tuple (x := " <> pretty (length values) <> "%:posnat) [tuple of" <+> concatWith (surround " :: ") values <> " :: [::]]"
      _ -> "nstack_tuple (x := " <> pretty (length values) <> "%:posnat) [tuple of" <+> concatWith (surround " :: ") values <> " :: [::]]"

compileBoolLiteral :: Bool -> Code
compileBoolLiteral = \case
  True -> "true"
  False -> "false"

-- | Compile a rational literal to @(num / denom : R)@.
compileRealLiteral :: ExtendedRational -> Code
compileRealLiteral = \case
  Finite r -> do
    let num = pretty $ numerator r
    let denom = pretty $ denominator r
    let rat = (if denominator r == 1 then num else num <+> "/" <+> denom) <+> ":" <+> "R"
    parens $ annotate ([MathcompImport Reals, MathcompImport Algebra, Open RingScope], Nothing) rat
  _ -> developerError "Compiling infinite values to QLLRocq not supported"

-- | Compile an index literal @i@.
compileIndexLiteral :: Int -> Code
compileIndexLiteral i =
  annotateConstant
    [ MathcompImport Algebra,
      MathcompImport Boot,
      Open RingScope
    ]
    (pretty i)

-- | Compile a natural number literal @i%N@.
compileNatLiteral :: Int -> Code
compileNatLiteral i = annotateConstant [MathcompImport Boot] $ pretty i <> "%N"

-- | Compile a raw mathcomp @StackTensor@ via @nstack_tuple@.
compileStack :: (MonadQLLRocqCompile m) => [Arg DecidabilityBuiltin] -> m Code
compileStack args = do
  vecExpr <- toVec args
  return $ annotate ([MathcompImport Algebra], functionApplicationPrecedence) $ "nstack_tuple (x := " <> pretty (length args) <> "%:posnat)" <+> vecExpr

-- | Compile a @VectorLiteral@ via 'toVec'.
compileVecLiteral :: (MonadQLLRocqCompile m) => [Arg DecidabilityBuiltin] -> m Code
compileVecLiteral xs = case getExpr accessSpine xs of
  Just (VectorLitArgs _t _d ds) -> toVec (fmap explicit ds)
  Nothing -> developerError "Malformed type-checked vector literal"

-- | Compile elements into a mathcomp @[tuple ...]@ literal.
toVec :: (MonadQLLRocqCompile m) => [Arg DecidabilityBuiltin] -> m Code
toVec xs = do
  let text = layoutAsText $ "[tuple" <+> concatWith (surround "; ") ["$" <> pretty x | x <- [0 .. length xs - 1]] <> "]"
  compileNotationAndArgs [MathcompImport Boot, Open FormScope] NotAssociative Nothing text Nothing xs
