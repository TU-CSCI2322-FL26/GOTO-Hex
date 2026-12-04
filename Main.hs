module Main where
import System.IO
import System.Console.GetOpt
import System.Exit
import System.Environment
import System.FilePath
import Data.List.Split
import Text.Read

import Hex
import HexIO
import HexSolver

data Flag = Winner | Depth String | Help | FlagMove String | Verbose | Interactive deriving (Eq, Show)

options :: [OptDescr Flag]
options = [ Option ['h'] ["help"] (NoArg Help) "Print usage information and exit."
          , Option ['i'] ["interactive", "play"] (NoArg Interactive) "Run in interactive mode."
          , Option ['v'] ["verbose"] (NoArg Verbose) "Pretty-print when possible and include additional information."
          , Option ['w'] ["winner"] (NoArg Winner) "Print the winner of the game."
          , Option ['d'] ["depth"] (ReqArg Depth "<num>") "Use a max cutoff depth of <num>."
          , Option ['m'] ["move"] (ReqArg FlagMove "<str>") "Print the game resulting from making the move <str>. Format of <str> must be \"<COL>,<ROW>\", with columns and rows indexed at 1, 2, etc."
          ]

-- takes input parameters, then calls dispatch
main :: IO ()
main =
  do args <- getArgs
     let (flags, inputs, errors) = getOpt Permute options args
     dispatch flags inputs errors

dispatch :: [Flag] -> [String] -> [String] -> IO ()
dispatch flags inputs errors
  | elem Help flags
  || not (null errors) = -- handles '-h' flag or presence of errors
    printHelp errors 
  | not (move == Nothing) = -- handles '-m' flag
    do game <- loadGame filePath
       case move of
            Nothing -> putStrLn "Invalid input. Use the -h flag for help."
            Just m -> case makeMove game m of 
                           Nothing -> do putStrLn "Invalid move. Current game is:"
                                         printGame flags game
                           Just newGame -> printGame flags newGame
  | elem Winner flags = -- handles '-w' flag
    do game <- loadGame filePath
       if elem Verbose flags -- handles '-v' flag
         then do putBestMoveVerbose game
                 putStrLn $ "The winner will be: " ++ (show $ whoWillWin game)
         else putBestMove game
  | elem Interactive flags = return () -- WIP
  | otherwise = return () -- WIP
  where depth = getDepth flags
        move = getFlagMove flags
        isVerbose = elem Verbose flags
        filePath = getFilePath inputs

-- takes a list of flags
-- returns Just <num> if there is a -d flag with proper formatting
-- otherwise returns Nothing
getDepth :: [Flag] -> Maybe Integer
getDepth [] = Nothing
getDepth ((Depth d):flags) = readMaybe d :: Maybe Integer
getDepth (_:flags) = getDepth flags

-- takes a list of flags
-- returns Just a Move if there is a -m flag with proper formatting
-- returns Nothing otherwise
getFlagMove :: [Flag] -> Maybe Move
getFlagMove [] = Nothing
getFlagMove ((FlagMove m):flags) = parseMove m
  where parseMove str = case sequence $ map (readMaybe :: String -> Maybe Integer) $ splitOn "," str of
                             Just (x:y:[]) -> Just (x-1,y-1)
                             _ -> Nothing
getFlagMove (_:flags) = getFlagMove flags

-- takes the list of inputs
-- then if it contains a properly formatted filepath, returns the first one encountered
-- otherwise returns a default filepath (empty board of size 11)
getFilePath :: [String] -> FilePath
getFilePath [] = "TestGame1.csv"
getFilePath (p:ps) = case isValid p of True -> p
                                       _ -> getFilePath ps

-- takes a list of errors
-- then prints errors and usage information
printHelp :: [String] -> IO ()
printHelp errors = putStrLn $ (unlines errors) ++ (usageInfo "Main [options] [file]" options)

-- takes a list of flags and a Game
-- then chooses between pretty-printing and normal-printing the game
-- based on the presence of the -v flag
printGame :: [Flag] -> Game -> IO ()
printGame flags game = if (elem Verbose flags)
                         then putStr $ showGamePretty game
                         else putStr $ showGame game

-- takes a Game and a FilePath
-- then writes that Game to the location at the FilePath
writeGame :: Game -> FilePath -> IO ()
writeGame game location = writeFile location $ showGame game

-- takes a FilePath
-- then returns the IO Game encoded at that filepath
loadGame :: FilePath -> IO Game
loadGame location = fmap readGame $ readFile location

-- takes a Game
-- then prints the best move for the active player
putBestMove :: Game -> IO ()
putBestMove (game@(_,active,_)) = putStrLn move
  where move = case bestMove game of Just m -> show m
                                     Nothing -> ""

-- takes a Game
-- then pretty-prints the best move for the active player
putBestMoveVerbose :: Game -> IO ()
putBestMoveVerbose (game@(_,active,_)) = putStrLn move
  where move = case bestMove game of Just m -> "The best move for " ++ (show active) ++ " is: " ++ (show m)
                                     Nothing -> "There are no moves that can be made."
