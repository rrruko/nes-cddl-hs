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
import Codec.CBOR.Term (Term, decodeTerm)
import qualified Data.ByteString.Lazy as BSL
import Data.Functor.Identity (Identity (runIdentity))
import qualified Data.List.NonEmpty as NonEmpty
import qualified Data.Map.Strict as Map
import Data.Maybe (fromJust)
import qualified Data.Text as Text
import qualified Data.Text.IO as Text
import System.Environment (getArgs)
import Text.Megaparsec (parse)

type ResolvedCDDL = CTreeRoot' Identity MonoRef

data Arguments = Arguments
  { cddlFile :: FilePath
  , cborFile :: FilePath
  }

parseArgs :: IO (Either String Arguments)
parseArgs = do
  args <- getArgs
  case args of
    [cddl, cbor] -> pure (Right (Arguments cddl cbor))
    _ -> pure (Left ("unexpected args: " ++ show args))

main :: IO ()
main = do
  args <- parseArgs
  case args of
    Right (Arguments cddl cbor) -> do
      cddlFileContents <- Text.readFile cddl
      cborFileContents <- BSL.readFile cbor
      case validate cddlFileContents cborFileContents of
        Left err -> putStrLn ("error: " ++ err)
        Right ok -> putStrLn ok
    Left err -> error err

validate :: Text.Text -> BSL.ByteString -> Either String String
validate cddlFileContents cborFileContents = do
  cddl <- tryParseCDDL cddlFileContents
  cbor <- tryDecodeCBOR cborFileContents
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
