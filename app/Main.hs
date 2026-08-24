{-# LANGUAGE OverloadedStrings #-}

module Main where

import Data.Aeson
import qualified Data.ByteString as BS
import qualified Data.Char as C
import Data.List (isInfixOf)
import Data.Maybe (fromMaybe)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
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

data LicenseList = LicenseList
    { licenses :: [License]
    } deriving (Show)

instance FromJSON LicenseList where
    parseJSON = withObject "LicenseList" $ \o ->
        LicenseList <$> o .: "licenses"

listUrl :: String
listUrl =
    "https://raw.githubusercontent.com/spdx/license-list-data/main/json/licenses.json"

licenseTextUrl :: String -> String
licenseTextUrl ident =
    "https://raw.githubusercontent.com/spdx/license-list-data/main/text/"
        ++ ident
        ++ ".txt"

fetch :: String -> IO String
fetch ident = do
    request <- parseRequest (licenseTextUrl ident)
    response <- httpBS request
    pure $ T.unpack $ TE.decodeUtf8 $ getResponseBody response

getLicenses :: IO [License]
getLicenses = do
    request <- parseRequest listUrl
    response <- httpLBS request

    case eitherDecode (getResponseBody response) of
        Left err ->
            die ("spdx: failed to parse SPDX database: " ++ err)

        Right result ->
            pure (licenses result)

search :: String -> IO ()
search query = do
    xs <- getLicenses

    let q = map C.toLower query

        matches =
            filter
                (\x ->
                    q `isInfixOf` map C.toLower (licenseId x)
                    || q `isInfixOf` map C.toLower (licenseName x))
                xs

    if null matches
        then die ("spdx: no licenses matching " ++ query)
        else mapM_ printLicense matches

printLicense :: License -> IO ()
printLicense x =
    putStrLn $
        licenseId x ++ "\t" ++ licenseName x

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
        ["fetch", ident] ->
            fetch ident >>= putStr

        ["search", query] ->
            search query

        ["check", ident] ->
            check ident

        _ ->
            usage
