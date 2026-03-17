import Data.List
import qualified Data.Map as Map

type Weather = String
type Transition = (Weather, Weather)


pairs :: [Weather] -> [Transition]
pairs (x:y:xs) = (x,y) : pairs (y:xs)
pairs _ = []


countTransitions :: [Transition] -> Map.Map Transition Int
countTransitions ts =
    Map.fromListWith (+) [(t,1) | t <- ts]


nextWeatherProb :: Weather -> Map.Map Transition Int -> [(Weather, Double)]
nextWeatherProb current transMap =
    let filtered = [(w2,c) | ((w1,w2),c) <- Map.toList transMap, w1 == current]
        total = fromIntegral (sum (map snd filtered))
    in if total == 0 then []
       else [(w, fromIntegral c / total * 100) | (w,c) <- filtered]


predictNext :: [(Weather, Double)] -> (Weather, Double)
predictNext probs =
    maximumBy (\(_,p1) (_,p2) -> compare p1 p2) probs


weatherStats :: [Weather] -> [(Weather, Int)]
weatherStats ws =
    map (\g -> (head g, length g)) (group (sort ws))


trend :: [Weather] -> String
trend ws
    | length ws < 3 = "Not enough data"
    | a == b && b == c = "Strong trend: continuing " ++ a
    | otherwise = "No strong trend"
    where [a,b,c] = drop (length ws - 3) ws


forecast :: Int -> Weather -> Map.Map Transition Int -> [Weather]
forecast 0 _ _ = []
forecast n current transMap =
    case nextWeatherProb current transMap of
        [] -> []
        probs ->
            let (next,_) = predictNext probs
            in next : forecast (n-1) next transMap


printProbabilities :: [(Weather, Double)] -> IO ()
printProbabilities [] = return ()
printProbabilities ((w,p):xs) = do
    putStrLn (w ++ " : " ++ show p ++ "%")
    printProbabilities xs


forecastWeather :: IO ()
forecastWeather = do
    putStrLn "\nEnter City Name:"
    city <- getLine

    putStrLn "\nEnter historical weather data"
    input <- getLine

    let weatherList = words input

    let trans = pairs weatherList
    let transMap = countTransitions trans
    let lastWeather = last weatherList
    let probs = nextWeatherProb lastWeather transMap

    putStrLn ("\nCity: " ++ city)

    putStrLn "\nWeather Statistics:"
    mapM_ print (weatherStats weatherList)

    putStrLn "\nTrend Analysis:"
    putStrLn (trend weatherList)

    putStrLn ("\nWeather Forecast for " ++ city ++ ":")

    putStrLn "\nNext Weather Probabilities:"
    printProbabilities probs

    let (prediction, confidence) = predictNext probs

    putStrLn ("\nPredicted Weather Tomorrow in " ++ city ++ ": " ++ prediction)
    putStrLn ("Confidence: " ++ show confidence ++ "%")

    let future = forecast 5 lastWeather transMap

    putStrLn ("\n5-Day Forecast for " ++ city ++ ":")
    print future


menu :: IO ()
menu = do
    putStrLn "\n====== WEATHER FORECAST SYSTEM ======"
    putStrLn "1. Forecast Weather"
    putStrLn "2. Exit"
    putStrLn "Enter your choice:"

    choice <- getLine

    case choice of
        "1" -> do
            forecastWeather
            menu
        "2" -> putStrLn "Exiting program..."
        _ -> do
            putStrLn "Invalid choice. Try again."
            menu

main :: IO ()
main = menu