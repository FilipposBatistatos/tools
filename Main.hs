module Main where

import Tools

data Command 
    = CmdAdd Measurement
    | CmdSetB Double
    | CmdApprox Double
    | CmdList 
    | CmdHelp
    | CmdQuit
    deriving (Show, Eq)

data SessionState = SessionState 
    { measurements :: [Measurement]
    , siteExponent :: Double
    } deriving (Show, Eq)

parseCommand :: String -> Either String Command
parseCommand input = case words input of 
    []              -> Left "Empty command"
    ["quit"]        -> Right CmdQuit
    ["exit"]        -> Right CmdQuit
    ["list"]        -> Right CmdList
    ["setB", b]     -> CmdSetB <$> readEither b
    ["approx", d]   -> CmdApprox <$> readEither d
    ["add" : rest]  -> CmdAdd <$> parseMeasurementArgs rest
    (name : _)      -> Left ("Unknown command: " ++ name)

repl :: SessonState -> IO ()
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
        CmdUnknown s    -> do
            putStrLn ("Unknown command: " ++ s)
            repl state
