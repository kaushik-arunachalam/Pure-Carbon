{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE ScopedTypeVariables #-}

import Web.Scotty
import Data.Csv
import qualified Data.ByteString.Lazy as BL
import qualified Data.Vector as V
import GHC.Generics
import Data.Aeson (ToJSON)
import Database.SQLite.Simple
import Control.Monad.IO.Class (liftIO)
import Data.List (groupBy, sortBy)
import Data.Function (on)

-- 1. Data structure mapping to your CSV columns
data EmissionRow = EmissionRow
    { country    :: String
    , region     :: String
    , date       :: String
    , kilotons   :: Double
    , perCapita  :: Double
    } deriving (Show, Generic)

instance FromNamedRecord EmissionRow where
    parseNamedRecord r = EmissionRow <$> r .: "Country" 
                                    <*> r .: "Region" 
                                    <*> r .: "Date" 
                                    <*> r .: "Kilotons of Co2" 
                                    <*> r .: "Metric Tons Per Capita"

-- 2. Output structure for the UI
data RegionalIntensity = RegionalIntensity
    { sectorName :: String
    , intensity  :: Double
    } deriving (Show, Generic)

instance ToJSON RegionalIntensity

-- 3. Pure Functional Logic: Deterministic calculation of regional averages
-- This is where the 'Purely Functional Assessment' happens
calculateRegionalAverages :: [EmissionRow] -> [RegionalIntensity]
calculateRegionalAverages rows = 
    let 
        -- Filter for the year 2019 (deterministic snapshot)
        is2019 r = "2019" `id` (reverse $ take 4 $ reverse $ date r) -- Check end of date string
        data2019 = filter (\r -> "2019" == (reverse $ take 4 $ reverse $ date r)) rows
        
        -- Group by region
        sorted = sortBy (compare `on` region) data2019
        grouped = groupBy ((==) `on` region) sorted
        
        -- Calculate mean intensity per region
        calcMean g = RegionalIntensity (region $ head g) 
                                       (sum (map perCapita g) / fromIntegral (length g))
    in map calcMean grouped

main :: IO ()
main = do
    -- A. Parse CSV
    csvData <- BL.readFile "Carbon_(CO2)_Emissions_by_Country.csv"
    case decodeByName csvData of
        Left err -> putStrLn $ "CSV Error: " ++ err
        Right (_, v) -> do
            let rawList = V.toList v
            let regionalStats = calculateRegionalAverages rawList
            
            -- B. Database Persistence
            conn <- open "emissions.db"
            execute_ conn "CREATE TABLE IF NOT EXISTS intensity (sector TEXT, val REAL)"
            execute_ conn "DELETE FROM intensity" -- Clear old data
            mapM_ (execute conn "INSERT INTO intensity (sector, val) VALUES (?,?)") 
                  [(sectorName r, intensity r) | r <- regionalStats]

            -- C. Web Server
            putStrLn "Server starting at http://localhost:3000"
            scotty 3000 $ do
                get "/" $ file "index.html"
                get "/script.js" $ file "script.js"
                get "/style.css" $ file "style.css"

                -- API to serve data to Chart.js
                get "/api/footprints" $ do
                    rows <- liftIO $ query_ conn "SELECT sector, val FROM intensity" :: ActionM [(String, Double)]
                    json [RegionalIntensity s v | (s, v) <- rows]