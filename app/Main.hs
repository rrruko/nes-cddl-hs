{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TypeApplications #-}

module Main where

import Codec.CBOR.Cuddle.CBOR.Validator
  ( CBORTermResult (CBORTermResult)
  , CDDLResult (Valid)
  , validateTerm
  )
import Codec.CBOR.Cuddle.CDDL (CDDL, cddlRules, ruleName)
import Codec.CBOR.Cuddle.CDDL.CTree (CTreeRoot' (CTreeRoot))
import Codec.CBOR.Cuddle.CDDL.Resolve (MonoRef, fullResolveCDDL)
import Codec.CBOR.Cuddle.Parser (pCDDL)
import Codec.CBOR.Read (deserialiseFromBytes)
import Codec.CBOR.Term (Term(TList, TListI), decodeTerm)
import qualified Data.ByteString.Lazy as BSL
import Data.Functor.Identity (Identity (runIdentity))
import qualified Data.List.NonEmpty as NonEmpty
import qualified Data.Map.Strict as Map
import Text.Read (readMaybe)
import Data.Maybe (fromJust)
import Data.Foldable (for_)
import qualified Data.Text as Text
import qualified Data.Text.IO as Text
import System.Environment (getArgs)
import Text.Megaparsec (parse)

type ResolvedCDDL = CTreeRoot' Identity MonoRef

data Arguments = Arguments
  { cddlFile :: FilePath
  , cborFile :: FilePath
  , useLedgerDumpFile :: Bool
  }

-- Expects a ledger dump file of the form
--   [
--     config,
--     initialLedgerState,
--     finalLedgerState,
--     ...,
--   ]
unwrapLedgerDumpFile :: Term -> Maybe (Term, Term)
unwrapLedgerDumpFile =
  \case
    TList xs -> getLedgerStates xs
    TListI xs -> getLedgerStates xs
    _ -> Nothing
  where
    getLedgerStates xs =
      if length xs >= 3 then
        Just (xs !! 1, xs !! 2)
      else
        Nothing

parseArgs :: IO (Either String Arguments)
parseArgs = do
  args <- getArgs
  case args of
    [cddl, cbor, useLedgerDumpFileS] ->
      case readMaybe useLedgerDumpFileS of
        Just u -> pure (Right (Arguments cddl cbor u))
        Nothing -> pure (Left ("couldn't parse boolean flag: " ++ show useLedgerDumpFileS))
    _ -> pure (Left ("unexpected args: " ++ show args))

main :: IO ()
main = do
  args <- parseArgs
  case args of
    Left err -> error err
    Right (Arguments cddl cbor useLedgerDumpFile) -> do
      termFileContents <- BSL.readFile cbor
      term <-
        case tryDecodeCBOR termFileContents of
          Right t -> pure t
          Left err -> error err
      nesCborObjects <-
        if useLedgerDumpFile then
          case fmap (\(i, f) -> [i, f]) (unwrapLedgerDumpFile term) of
            Just xs -> pure xs
            Nothing -> error "Could not parse dump file"
        else
          pure [term]
      cddlFileContents <- Text.readFile cddl
      for_ nesCborObjects $ \term -> do
        let result = validate cddlFileContents term
        case result of
          Left err -> putStrLn ("error: " ++ err)
          Right ok -> putStrLn ok

validate :: Text.Text -> Term -> Either String String
validate cddlFileContents cbor = do
  cddl <- tryParseCDDL cddlFileContents
  validation <- tryValidateCBORTerm cddl cbor
  case validation of
    CBORTermResult _ (Valid _) -> Right "valid!"
    CBORTermResult _ err -> Right ("invalid: " ++ show err)

tryParseCDDL :: Text.Text -> Either String CDDL
tryParseCDDL cddlFileContents = do
  case parse pCDDL "" cddlFileContents of
    Left err -> Left ("could not parse cddl file: " ++ show err)
    Right cddl -> Right cddl

tryDecodeCBOR :: BSL.ByteString -> Either String Term
tryDecodeCBOR cborFileContents = do
  case deserialiseFromBytes decodeTerm cborFileContents of
    Left err -> Left ("could not decode cbor term: " ++ show err)
    Right (_, cborTerm) -> Right cborTerm

tryValidateCBORTerm :: CDDL -> Term -> Either String CBORTermResult
tryValidateCBORTerm cddl cborTerm = do
  cddlResolved <- tryResolve cddl
  let mainRuleName = ruleName (NonEmpty.head (cddlRules cddl))
      mainRule = case cddlResolved of
        CTreeRoot m -> runIdentity $ fromJust $ Map.lookup mainRuleName m
  Right (validateTerm @((->) ResolvedCDDL) cborTerm mainRule cddlResolved)

tryResolve :: CDDL -> Either String ResolvedCDDL
tryResolve cddl =
  case fullResolveCDDL cddl of
    Left err ->
      Left ("could not resolve cddl: " ++ show err)
    Right cddlResolved -> Right cddlResolved
