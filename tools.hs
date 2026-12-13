--                 Distance, Magnitude
type Measurement = (Double, Double)

-- List of Measurements -> Distance -> Closest measurement
closestMeasurement :: [Measurement] -> Double -> Measurement
closestMeasurement points dist = minimumBy (first) dist

-- List of measurements -> Dist   -> Magnitude
approx :: [Measurement] -> Double -> Double
approx points dist = 
    let 
        (xRef, yRef) = closestPoint points dist
        a = dist / xRef
    in
        yRef - 9 * log a