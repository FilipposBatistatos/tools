module Tools.Regression where

import Data.List (minimumBy)
import Data.Ord (comparing)

-- Types
type AirBlast = Double
type GroundVibration = Double
type Distance = Double

--                 Distance, Ground, Air
data Measurement = Measurement
    { mDistance :: Distance
    , mGroundVibration :: GroundVibration
    , mAirBlast :: AirBlast
    } deriving (Show, Eq)

-- List of Measurements -> Distance -> Closest measurement
closestMeasurement :: [Measurement] -> Double -> Measurement
closestMeasurement points dist = 
    minimumBy (comparing (\m -> abs (mDistance m - dist))) points

-- List of Measurements -> Distance -> Approximated measurement
approxFromList :: [Measurement] -> Double -> Measurement
approxFromList measurements dist = Measurement
    { mDistance = dist
    , mGroundVibration = gv
    , mAirBlast = ab
    }
    where
        closest = closestMeasurement measurements dist
        gv = approxGV closest dist
        ab = approxAB closest dist

-- Reference Measurement -> Double -> Approximated measurement
approxByRef :: Measurement -> Double -> Measurement
approxByRef ref dist = Measurement
    { mDistance = dist
    , mGroundVibration = gv
    , mAirBlast = ab
    }
    where 
        gv = approxGV ref dist
        ab = approxAB ref dist

-- Reference measurement -> Dist -> Air Blast magnitude in dBL
approxAB :: Measurement -> Double -> AirBlast
approxAB m dist = mAirBlast m - 9 * logBase 2 (dist / mDistance m)

-- site constant -> Reference measurement -> Dist -> Ground Vibration magnitude in mm/s
approxGV :: Measurement -> Double -> GroundVibration
approxGV m dist = mGroundVibration m * ((dist / mDistance m) ** (-b))
    where
        b = 1.6
