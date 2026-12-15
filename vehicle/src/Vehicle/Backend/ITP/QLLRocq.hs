-- Temporary warning suppression while stub definitions are unimplemented.
{-# OPTIONS_GHC -Wno-unused-imports -Wno-unused-matches -Wno-unused-top-binds #-}

module Vehicle.Backend.ITP.QLLRocq
  ( QLLRocqOptions (..),
    compileProgToQLLRocq,
    writeQLLRocqFile,
  )
where

import Control.Monad.IO.Class (MonadIO (..))
import Control.Monad.Reader (MonadReader)
import Data.List.NonEmpty (NonEmpty)
import Data.Set (Set)
import Data.Text (Text)
import Data.Version (makeVersion)
import Prettyprinter hiding (hcat, hsep, vcat, vsep)
import Vehicle.Backend.ITP.Core (FiniteQuantifierArgs)
import Vehicle.Backend.Prelude
import Vehicle.Compile.Error
import Vehicle.Compile.Prelude
import Vehicle.Compile.Sugar.Binders
import Vehicle.Data.AST.Expr.Scoped ()
import Vehicle.Data.Builtin.Core
import Vehicle.Data.Builtin.Decidability
import Vehicle.Data.Real (ExtendedRational)
import Vehicle.Data.Tensor (Tensor)
import Vehicle.Data.Universe (UniverseLevel)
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
compileProgToQLLRocq _prog _options =
  developerError "TODO: implement compileProgToQLLRocq"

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

-- | Log entry into 'compileExpr' at 'MaxDetail' and increment call depth.
logEntry :: (MonadQLLRocqCompile m) => Expr DecidabilityBuiltin -> m ()
logEntry _e = developerError "TODO: implement logEntry"

-- | Log exit from 'compileExpr' at 'MaxDetail' and decrement call depth.
logExit :: (MonadQLLRocqCompile m) => Code -> m ()
logExit _e = developerError "TODO: implement logExit"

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

-- | Render deduplicated Rocq import and scope-opening statements.
importStatements :: Set Dependency -> Code
importStatements _deps = developerError "TODO: implement importStatements"

-- | Emit Rocq preamble declarations (@Parameter R : realType.@ or constructive
-- reals notation).
preamble :: Set Dependency -> Code
preamble _deps = developerError "TODO: implement preamble"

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

-- | Extract the precedence annotation from a compiled 'Code' fragment.
getPrecedence :: Code -> Maybe Precedence
getPrecedence _e = developerError "TODO: implement getPrecedence"

-- | Annotate an atomic/constant 'Code' fragment with dependencies and no precedence.
annotateConstant :: [Dependency] -> Code -> Code
annotateConstant _deps _doc = developerError "TODO: implement annotateConstant"

-- | Compile standard Rocq function application @f a1 a2 ...@ with bracketing.
compileApplication :: (MonadQLLRocqCompile m) => [Dependency] -> Code -> [Arg DecidabilityBuiltin] -> m Code
compileApplication _deps _fun _args = developerError "TODO: implement compileApplication"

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
compileNotationAndArgs _deps _assoc _prec _op _mFn _args =
  developerError "TODO: implement compileNotationAndArgs"

-- | Substitute @$0 .. $9@ placeholders in a Rocq notation template.
insertNotationArgs :: Text -> [Code] -> Maybe Code
insertNotationArgs _rawOp _as = developerError "TODO: implement insertNotationArgs"

-- | Compute parent precedence levels for each operand given associativity.
operandLevels :: Associativity -> Maybe Precedence -> Int -> [Maybe Precedence]
operandLevels _assoc _prec _numArgs = developerError "TODO: implement operandLevels"

-- | Parenthesize arguments whose precedence requires bracketing under the parent operator.
bracketArgs :: (MonadQLLRocqCompile m) => [Maybe Precedence] -> [GenericArg Code] -> m [Code]
bracketArgs _argLevels _args = developerError "TODO: implement bracketArgs"

--------------------------------------------------------------------------------
-- Program & Declaration Compilation

-- | Compile all declarations in a Vehicle program.
compileProg :: (MonadQLLRocqCompile m) => QLLRocqOptions -> Prog DecidabilityBuiltin -> m Code
compileProg _opts _prog = developerError "TODO: implement compileProg"

-- | Compile a single top-level Vehicle declaration.
compileDecl :: (MonadQLLRocqCompile m) => QLLRocqOptions -> Decl DecidabilityBuiltin -> m (Maybe Code)
compileDecl _opts _decl = developerError "TODO: implement compileDecl"

-- | Compile an abstract declaration (@\@network@, @\@parameter@, @\@dataset@)
-- as a Rocq @Parameter@ in 'RawTensorType' mode so network types match @app@.
compilePostulate :: (MonadQLLRocqCompile m) => Identifier -> Type DecidabilityBuiltin -> m Code
compilePostulate _ident _t = developerError "TODO: implement compilePostulate"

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
compileFunctionDecl _ident _binderCount _t _e =
  developerError "TODO: implement compileFunctionDecl"

-- | Compile a non-parameterised record declaration to a Rocq @Record@.
compileRecordDecl ::
  (MonadQLLRocqCompile m) =>
  Provenance ->
  Identifier ->
  Telescope DecidabilityBuiltin ->
  RecordFields DecidabilityBuiltin ->
  m Code
compileRecordDecl _p _ident _telescope _fields =
  developerError "TODO: implement compileRecordDecl"

-- | Extract leading LHS binders paired with their Pi-type annotations.
extractDeclBinders ::
  LHSBinderCount ->
  Type DecidabilityBuiltin ->
  Expr DecidabilityBuiltin ->
  ([Binder DecidabilityBuiltin], Expr DecidabilityBuiltin)
extractDeclBinders _binderCount _typ _expr =
  developerError "TODO: implement extractDeclBinders"

-- | Compile a @\@property@ declaration to a @formula@ definition
-- (@Definition <name> : @formula R := <body>.@).
compileProperty :: (MonadQLLRocqCompile m) => QLLRocqOptions -> Identifier -> Expr DecidabilityBuiltin -> m Code
compileProperty _opts _ident _expr =
  developerError "TODO: implement compileProperty"

-- | Compile top-level explicit binders for a @Definition@.
compileTopLevelBinders :: (MonadQLLRocqCompile m) => [Binder DecidabilityBuiltin] -> m [Code]
compileTopLevelBinders _binders = developerError "TODO: implement compileTopLevelBinders"

-- | Compile a single top-level explicit binder @(name : type)@.
compileTopLevelBinder :: (MonadQLLRocqCompile m) => Binder DecidabilityBuiltin -> m (Maybe Code)
compileTopLevelBinder _binder = developerError "TODO: implement compileTopLevelBinder"

-- | Compile a list of binders in scope of a body computation.
compileBinders :: (MonadQLLRocqCompile m) => [Binder DecidabilityBuiltin] -> m Code -> m ([Code], Code)
compileBinders _binders _body = developerError "TODO: implement compileBinders"

-- | Compile a single binder with visibility brackets.
compileBinder :: (MonadQLLRocqCompile m) => Binder DecidabilityBuiltin -> m Code
compileBinder _binder = developerError "TODO: implement compileBinder"

-- | Wrap a compiled binder in visibility-appropriate brackets.
binderBrackets :: Bool -> Visibility -> Code -> Code
binderBrackets _noExplicitBrackets _vis _doc = developerError "TODO: implement binderBrackets"

-- | Resolve the return type of a definition after stripping its leading binders.
resolveReturnType :: (MonadQLLRocqCompile m) => [Code] -> Expr DecidabilityBuiltin -> m Code
resolveReturnType _binders _typ = developerError "TODO: implement resolveReturnType"

-- | Compile a record field assignment @field := value@.
compileRecordField :: (MonadQLLRocqCompile m) => GenericRecordField (Expr DecidabilityBuiltin) -> m Code
compileRecordField _field = developerError "TODO: implement compileRecordField"

-- | Format a Rocq @Definition@ header and body.
compileFunDef :: Code -> Code -> [Code] -> Code -> Code
compileFunDef _name _t _bindings _e = developerError "TODO: implement compileFunDef"

-- | Compile a @let@ binder @name := expr@.
compileLetBinder :: (MonadQLLRocqCompile m) => LetBinder (Expr DecidabilityBuiltin) -> m Code
compileLetBinder _letBinder = developerError "TODO: implement compileLetBinder"

-- | Render a Vehicle 'Identifier' as a Rocq identifier.
compileIdentifier :: Identifier -> Code
compileIdentifier _ident = developerError "TODO: implement compileIdentifier"

-- | Compile universe level 0 to @Type@.
compileType :: UniverseLevel -> Code
compileType _level = developerError "TODO: implement compileType"

--------------------------------------------------------------------------------
-- Expression, Term & Builtin Compilation

-- | Compile a Vehicle expression to QLLRocq code. Renders quantified tensor
-- variables as @"name"%:V@, lifts scalar raw tensor references via @t.[::]%:C@,
-- and dispatches applications and builtins.
compileExpr :: (MonadQLLRocqCompile m) => Expr DecidabilityBuiltin -> m Code
compileExpr _expr = developerError "TODO: implement compileExpr"

-- | Compile an application node. Applications of builtins dispatch to
-- 'compileBuiltin'; applications of 'rawFunctionIds' in 'QLLTermType' mode
-- emit @app f arg@; all other applications use 'compileApplication'.
compileApp :: (MonadQLLRocqCompile m) => Expr DecidabilityBuiltin -> NonEmpty (Arg DecidabilityBuiltin) -> m Code
compileApp _fun _args = developerError "TODO: implement compileApp"

-- | Check whether an expression evaluates purely to a raw mathcomp tensor
-- (referencing 'rawValueIds') so it can be compiled in 'RawTensorType' mode
-- and lifted into a QLL @term@ via @(e.[::])%:C@.
isRawTensorExpr :: DeclClassification -> Expr DecidabilityBuiltin -> Bool
isRawTensorExpr _classification _expr = developerError "TODO: implement isRawTensorExpr"

-- | Check whether a proposition is a decidable @Index@ or @Nat@ comparison
-- (e.g. @i != j@) that should be compiled as a Rocq @if ... then ... else ftrue@
-- guard in @formula@.
isDecidableIndexOrNatProp :: Expr DecidabilityBuiltin -> Bool
isDecidableIndexOrNatProp _expr = developerError "TODO: implement isDecidableIndexOrNatProp"

-- | Compile a 'DecidabilityBuiltin' application to QLLRocq (handling QLL
-- @term@ arithmetic, @index@, @lin_ineq@ comparisons, @formula@ connectives
-- and quantifiers, and raw mathcomp builtins in 'RawTensorType' mode).
compileBuiltin :: (MonadQLLRocqCompile m) => Provenance -> DecidabilityBuiltin -> [Arg DecidabilityBuiltin] -> m Code
compileBuiltin _p _b _args = developerError "TODO: implement compileBuiltin"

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
compileIndexQuantifier :: (MonadQLLRocqCompile m) => Provenance -> Quantifier -> FiniteQuantifierArgs -> m Code
compileIndexQuantifier _p _q _finiteArgs = developerError "TODO: implement compileIndexQuantifier"

-- | Compile a function type @A -> B@.
compileFunctionType :: (MonadQLLRocqCompile m) => [Arg DecidabilityBuiltin] -> m Code
compileFunctionType _args = developerError "TODO: implement compileFunctionType"

-- | Compile a lambda abstraction @fun x => body@.
compileLam :: (MonadQLLRocqCompile m) => Binder DecidabilityBuiltin -> Expr DecidabilityBuiltin -> m Code
compileLam _binder _expr = developerError "TODO: implement compileLam"

-- | Compile a @Tensor@ type according to 'typeMode':
-- 'RawTensorType' -> @'sT[R]@ / @'nT[R]_[d1, .., dk]@;
-- 'QLLTermType' -> @@term _ [tuple]@ / @@term _ [tuple d1%:posnat; ..; dk%:posnat]@.
compileTensorType :: (MonadQLLRocqCompile m) => [Arg DecidabilityBuiltin] -> m Code
compileTensorType _args = developerError "TODO: implement compileTensorType"

-- | Walk a @Nat@ @Cons@/@Nil@ dimension list expression and compile each element.
compileDimList :: (MonadQLLRocqCompile m) => Expr DecidabilityBuiltin -> m [Code]
compileDimList _expr = developerError "TODO: implement compileDimList"

-- | Compile a rational tensor literal: scalar literals become @(r : R)%:C@ in
-- 'QLLTermType' mode (rejecting non-scalar literals); in 'RawTensorType' mode
-- delegates to 'compileTensorLiteral'.
compileRatTensorLiteral :: (MonadQLLRocqCompile m) => Provenance -> Tensor ExtendedRational -> m Code
compileRatTensorLiteral _p _t = developerError "TODO: implement compileRatTensorLiteral"

-- | Compile a raw mathcomp tensor literal (@const_t@, @ntensor_of_tuple@, @nstack_tuple@).
compileTensorLiteral :: (a -> Code) -> Tensor a -> Code
compileTensorLiteral _compileElem _t = developerError "TODO: implement compileTensorLiteral"

-- | Compile a rational literal to @(num / denom : R)@.
compileRealLiteral :: ExtendedRational -> Code
compileRealLiteral _r = developerError "TODO: implement compileRealLiteral"

-- | Compile an index literal @i@.
compileIndexLiteral :: Int -> Code
compileIndexLiteral _i = developerError "TODO: implement compileIndexLiteral"

-- | Compile a natural number literal @i%N@.
compileNatLiteral :: Int -> Code
compileNatLiteral _i = developerError "TODO: implement compileNatLiteral"

-- | Compile a raw mathcomp @StackTensor@ via @nstack_tuple@.
compileStack :: (MonadQLLRocqCompile m) => [Arg DecidabilityBuiltin] -> m Code
compileStack _args = developerError "TODO: implement compileStack"

-- | Compile a @VectorLiteral@ via 'toVec'.
compileVecLiteral :: (MonadQLLRocqCompile m) => [Arg DecidabilityBuiltin] -> m Code
compileVecLiteral _xs = developerError "TODO: implement compileVecLiteral"

-- | Compile elements into a mathcomp @[tuple ...]@ literal.
toVec :: (MonadQLLRocqCompile m) => [Arg DecidabilityBuiltin] -> m Code
toVec _xs = developerError "TODO: implement toVec"
