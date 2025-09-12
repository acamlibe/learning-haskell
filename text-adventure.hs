main :: IO ()
main = putStrLn "Hello World"

data Direction = North | South | East | West

data Room = Room {
    description :: String,
    exits       :: [(Direction, Room)]
} deriving Show

moveTo :: Room -> Direction -> Maybe Room
