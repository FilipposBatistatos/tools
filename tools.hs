import Data.List (minimumBy)
import Data.Ord (comparing)

--                 Distance, Ground, Air
type Measurement = (Double, Double, Double)

-- List of Measurements -> Distance -> Closest measurement
closestMeasurement :: [Measurement] -> Double -> Measurement
closestMeasurement points dist = 
    minimumBy (comparing (\(d, _, _) -> abs (d - dist))) points

-- List of Measurements -> Distance -> Approximated measurement
approxFromList :: [Measurement] -> Double -> Measurement
approxFromList measurements dist = (dist, gv, ab)
    where
        closest = closestMeasurement measurements dist
        gv = approxGV closest dist
        ab = approxAB closest dist

-- Reference Measurement -> Double -> Approximated measurement
approxByRef :: Measurement -> Double -> Measurement
approxByRef ref dist = (dist, gv, ab)
    where 
        gv = approxGV ref dist
        ab = approxAB ref dist

-- Reference measurement -> Dist -> Air Blast magnitude in dBL
approxAB :: Measurement -> Double -> Double
approxAB (xRef, _, yRef) dist = yRef - 9 * (dist / xRef)

-- Reference measurement -> Dist -> Ground Vibration magnitude in mm/s
approxGV :: Measurement -> Double -> Double 
approxGV (xRef, yRef, _) dist = yRef * ((dist / xRef) ** (-b))
    where 
        b = 1.6
