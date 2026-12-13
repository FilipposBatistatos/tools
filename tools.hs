import Data.List (minimumBy)
import Data.Ord (comparing)

--                 Distance, Magnitude
type Measurement = (Double, Double)

-- List of Measurements -> Distance -> Closest measurement
closestMeasurement :: [Measurement] -> Double -> Measurement
closestMeasurement points dist = 
    minimumBy (comparing (\(d, _) -> abs (d - dist))) points

-- List of measurements -> Dist   -> Magnitude
approximateAirBlast :: [Measurement] -> Double -> Double
approximateAirBlast points dist = 
    let 
        (xRef, yRef) = closestMeasurement points dist
        a = dist / xRef
    in
        yRef - 9 * log a

approximateGroundVibration :: [Measurement] -> Double -> Double 
approximateGroundVibration points dist = yRef * ((dist / xRef) ** (-b))
    where 
        (xRef, yRef) = closestMeasurement points dist
        b = 1.6
