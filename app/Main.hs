{-# LANGUAGE OverloadedStrings #-}

module Main where

import Control.Exception (try)
import Data.Aeson
import qualified Data.ByteString.Lazy as BL
import qualified Data.Char as C
import Data.List (isInfixOf)
import Data.Maybe (fromMaybe)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Network.HTTP.Simple
import System.Environment (getArgs, lookupEnv)
import System.Exit (exitFailure)
import System.IO (hClose, hPutStr, stderr)
import System.Process (callProcess)
import System.IO.Temp (withSystemTempFile)

data License = License
    { licenseId :: String
    , licenseName :: String
    , licenseUrl :: String
    } deriving (Show)

instance FromJSON License where
    parseJSON = withObject "License" $ \o ->
        License
            <$> o .: "licenseId"
            <*> o .: "name"
            <*> o .: "detailsUrl"

listUrl :: String
listUrl =
    "https://raw.githubusercontent.com/spdx/license-list-data/main/json/licenses.json"

licenseUrlFor :: String -> String
licenseUrlFor ident =
    "https://raw.githubusercontent.com/spdx/license-list-data/main/text/"
        ++ ident
        ++ ".txt"

fetch :: String -> IO String
fetch ident = do
    request <- parseRequest (licenseUrlFor ident)
    response <- httpBS request
    pure $ showResponseBody response

showResponseBody :: Response BL.ByteString -> String
showResponseBody = T.unpack . T.decodeUtf8 . BL.toStrict . getResponseBody

licenses :: IO [License]
licenses = do
    request <- parseRequest listUrl
    response <- httpLBS request
    case eitherDecode (getResponseBody response) of
        Left err -> do
            hPutStr stderr ("spdx: failed to parse license database: " ++ err ++ "\n")
            exitFailure
        Right (Object obj) ->
            case parseMaybe (.: "licenses") (Object obj) of
                Just xs -> pure xs
                Nothing -> die "spdx: malformed SPDX license database"
        Right _ ->
            die "spdx: malformed SPDX license database"

search :: String -> IO ()
search query = do
    xs <- licenses
    let q = map C.toLower query
        matches =
            filter
                (\x ->
                    q `isInfixOf` map C.toLower (licenseId x)
                    || q `isInfixOf` map C.toLower (licenseName x))
                xs

    mapM_ printLicense matches

    if null matches
        then die ("spdx: no licenses matching " ++ query)
        else pure ()

printLicense :: License -> IO ()
printLicense x =
    putStrLn (licenseId x ++ "\t" ++ licenseName x)

check :: String -> IO ()
check ident = do
    text <- fetch ident
    pager <- fromMaybe "less" <$> lookupEnv "PAGER"

    withSystemTempFile ("spdx-" ++ ident ++ ".txt") $ \path handle -> do
        hPutStr handle text
        hClose handle
        callProcess pager [path]

die :: String -> IO a
die msg = do
    hPutStr stderr (msg ++ "\n")
    exitFailure

usage :: IO a
usage = die $ unlines
    [ "usage:"
    , "  spdx fetch <license>"
    , "  spdx search <query>"
    , "  spdx check <license>"
    ]

main :: IO ()
main = do
    args <- getArgs

    case args of
        ["fetch", ident] -> do
            result <- try (fetch ident) :: IO (Either IOError String)
            case result of
                Left _ -> die ("spdx: license not found: " ++ ident)
                Right text -> putStr text

        ["search", query] ->
            search query

        ["check", ident] -> do
            result <- try (fetch ident) :: IO (Either IOError String)
            case result of
                Left _ -> die ("spdx: license not found: " ++ ident)
                Right _ -> check ident

        _ ->
            usage
