module Vehicle.Export where

import Control.Monad.IO.Class (MonadIO (..))
import Data.Map qualified as Map
import Vehicle.Backend.Prelude
import Vehicle.Compile
import Vehicle.Prelude (DeclarationNames)
import Vehicle.Prelude.IO (MonadStdIO, fatalError)
import Vehicle.Prelude.Logging
import Vehicle.Resource
import Vehicle.Verify.Specification (SpecificationCacheIndex (..))
import Vehicle.Verify.Specification.IO

data ExportOptions = ExportOptions
  { target :: InteractiveTheoremProverID,
    specification :: Maybe FilePath,
    declarationsToCompile :: DeclarationNames,
    networkLocations :: NetworkLocations,
    datasetLocations :: DatasetLocations,
    parameterValues :: ParameterValues,
    output :: Maybe FilePath,
    moduleName :: Maybe String,
    verificationCache :: Maybe FilePath,
    constructiveReals :: Bool,
    useCacheResults :: Bool
  }
  deriving stock (Eq, Show)

export :: (MonadStdIO IO) => LoggingSettings -> OutputAsJSON -> ExportOptions -> IO ()
export loggingSettings outputAsJSON ExportOptions {..} = do
  itpOptions <-
    case (specification, verificationCache, useCacheResults) of
      (Just spec, Just cache, True) ->
        return $
          mkITPOptions
            spec
            declarationsToCompile
            networkLocations
            datasetLocations
            parameterValues
            (Just cache)
            True
      (_, _, True) ->
        fatalError "`--use-cache-results` requires both `--cache` and `--specification`."
      (Just spec, Nothing, _) ->
        return $
          mkITPOptions
            spec
            declarationsToCompile
            networkLocations
            datasetLocations
            parameterValues
            Nothing
            False
      (Nothing, Just _, _)
        | not (null declarationsToCompile)
            || not (Map.null networkLocations)
            || not (Map.null datasetLocations)
            || not (Map.null parameterValues) ->
            fatalError
              "`--declaration`, `--network`, `--dataset`, and `--parameter` may only be used with `--specification`, not `--cache`."
      (Nothing, Just cache, _) -> do
        let cacheIndexFile = specificationCacheIndexFileName cache
        SpecificationCacheIndex {..} <- liftIO $ readSpecificationCacheIndex cacheIndexFile
        let spec = filePath $ specificationSummary resourcesIntegrityInfo
        let resources = reparseResources resourcesIntegrityInfo
        return $
          mkITPOptions
            spec
            (fmap fst properties)
            (networks resources)
            (datasets resources)
            (parameters resources)
            (Just cache)
            False
      (Nothing, Nothing, _) ->
        fatalError "`vehicle export` requires exactly one of `--cache` or `--specification`."
      (Just _, Just _, _) ->
        fatalError "`--cache` and `--specification` are mutually exclusive; provide exactly one."

  compile loggingSettings outputAsJSON $ ITPTarget itpOptions
  where
    mkITPOptions spec decls networkLocs datasetLocs parameterVals cache useCacheResultsFlag =
      ITPOptions
        { itp = target,
          specification = spec,
          declarationsToCompile = decls,
          networkLocations = networkLocs,
          datasetLocations = datasetLocs,
          parameterValues = parameterVals,
          outputFile = output,
          moduleName = moduleName,
          verificationCache = cache,
          constructiveReals = constructiveReals,
          useCacheResults = useCacheResultsFlag
        }
