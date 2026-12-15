module Main where

import Tools.Regression
import System.IO (hFlush, stdout)
import Text.Read (readMaybe)

data Command 
    = CmdAdd Measurement
    | CmdSetB Double
    | CmdApprox Double
    | CmdList 
    | CmdHelp
    | CmdQuit
    | CmdUnknown String
    deriving (Show, Eq)

data SessionState = SessionState 
    { measurements :: [Measurement]
    , siteExponent :: Double
    } deriving (Show, Eq)

parseCommand :: String -> Command
parseCommand input = case words input of 
    ["quit"]        -> CmdQuit
    ["exit"]        -> CmdQuit
    ["help"]        -> CmdHelp
    ["list"]        -> CmdList
    ["setB", b]     -> case parseDouble b of 
                        Just x -> CmdSetB x
                        Nothing -> CmdUnknown ("Not a number: " ++ b)
    ["approx", d]   -> case parseDouble d of 
                        Just x -> CmdApprox x
                        Nothing -> CmdUnknown ("Not a number: " ++ d)
    ("add" : rest)  -> case parseMeasurementArgs rest of 
                        Just m -> CmdAdd m
                        Nothing -> CmdUnknown "Usage: add <d> <gv> <ab>"
    []              -> CmdUnknown "Empty command"
    (name : _)      -> CmdUnknown name

parseMeasurementArgs :: [String] -> Maybe Measurement
parseMeasurementArgs [dStr, gvStr, abStr] =
        Measurement
            <$> parseDouble dStr
            <*> parseDouble gvStr
            <*> parseDouble abStr
parseMeasurementArgs _ = Nothing

parseDouble :: String -> Maybe Double
parseDouble = readMaybe  

repl :: SessionState -> IO ()
repl state = do
    putStr "tools> "
    hFlush stdout
    line <- getLine
    case parseCommand line of 
        CmdQuit         -> putStrLn "Bye."
        CmdAdd m        -> repl state { measurements = m : measurements state }
        CmdSetB newB    -> repl state { siteExponent = newB }
        CmdApprox d     -> do
            print (approxFromList (measurements state) d)
            repl state
        CmdList         -> do
            print (measurements state)
            repl state
        CmdHelp         -> do
            putStrLn "Commands: add <d> <gv> <ab> | setB <n> | approx <d> | list | help | quit"
            repl state
        CmdUnknown s    -> do
            putStrLn ("Unknown command: " ++ s)
            repl state

main :: IO ()
main = repl (SessionState { measurements = [], siteExponent = 1.6 })