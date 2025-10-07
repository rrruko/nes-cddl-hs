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
  , verbose :: Bool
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

data Validation err a = Failure err | Success a

instance Functor (Validation err) where
  fmap f (Failure err) = Failure err
  fmap f (Success a) = Success (f a)

instance Semigroup err => Applicative (Validation err) where
  pure x = Success x

  Success f <*> Success x = Success (f x)
  Success f <*> Failure e = Failure e
  Failure e <*> Success x = Failure e
  Failure e <*> Failure e' = Failure (e <> e')

isEmptyList :: Term -> Bool
isEmptyList (TList []) = True
isEmptyList (TListI []) = True
isEmptyList _ = False

parseArgs :: IO (Validation [String] Arguments)
parseArgs = do
  args <- getArgs
  case args of
    [cddl, cbor, useLedgerDumpFileS, verbose] -> do
      let u = case readMaybe useLedgerDumpFileS of
            Just u -> Success u
            Nothing -> Failure ["couldn't parse boolean flag: " ++ show useLedgerDumpFileS]
      let v = case readMaybe verbose of
            Just v -> Success v
            Nothing -> Failure ["couldn't parse boolean flag: " ++ show verbose]
      pure (Arguments cddl cbor <$> u <*> v)
    _ -> pure (Failure ["unexpected args: " ++ show args])

main :: IO ()
main = do
  args <- parseArgs
  case args of
    Failure err -> error (concat err)
    Success (Arguments cddl cbor useLedgerDumpFile verbose) -> do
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
      if isEmptyList (nesCborObjects !! 0) then
        print (cbor : ["valid!", "valid!"])
      else if isEmptyList (nesCborObjects !! 1) then
        print (cbor : ["valid!", "valid!"])
      else do
        cddlFileContents <- Text.readFile cddl
        let results = flip fmap nesCborObjects $ \term -> do
              let result = validate cddlFileContents term
              case result of
                Left err ->
                  if verbose then
                    "error: " ++ err
                  else
                    "invalid!"
                Right () -> "valid!"
        print (cbor : results)

validate :: Text.Text -> Term -> Either String ()
validate cddlFileContents cbor = do
  cddl <- tryParseCDDL cddlFileContents
  validation <- tryValidateCBORTerm cddl cbor
  case validation of
    CBORTermResult _ (Valid _) -> Right ()
    CBORTermResult _ err -> Left ("invalid: " ++ show err)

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
