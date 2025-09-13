
import Data.List hiding (find)
main :: IO ()
main = do
    putStrLn (convertStoryText intro)
    gameLoop (GameState (Room (RoomID 0) "Test" []))

data Command =
    Go Direction |
    Help

data GameState = GameState {
    room :: Room
}

data Direction = North | South | East | West deriving (Eq, Show)

data Room = Room {
    roomID   :: RoomID,
    roomDesc :: String,
    exits    :: [(Direction, Room)]
} deriving (Eq, Show)

data Item = Item {
    itemID   :: ItemID,
    itemDesc :: String
} deriving (Eq, Show)

newtype StoryText = StoryText [String] deriving (Eq, Show)

newtype RoomID = RoomID Int deriving (Eq, Show)
newtype ItemID = ItemID Int deriving (Eq, Show)

gameLoop :: GameState -> IO ()
gameLoop g = do
    putStrLn (convertStoryText (describe (roomID (room g))))
    putStr "> "
    input <- getLine
    case parse input of
        Just cmd -> gameLoop (process g cmd)
        Nothing  -> gameLoop g

convertStoryText :: StoryText -> String
convertStoryText (StoryText []) = []
convertStoryText (StoryText (x:xs)) = x ++ "\n" ++ convertStoryText (StoryText xs)

parse :: String -> Maybe Command
parse s
    | "go north" `isPrefixOf` s = Just (Go North)
    | "go south" `isPrefixOf` s = Just (Go South)
    | "go east" `isPrefixOf` s  = Just (Go East)
    | "go west" `isPrefixOf` s  = Just (Go West)
    | "help" `isPrefixOf` s     = Just Help
    | otherwise                 = Nothing


process :: GameState -> Command -> GameState
process g (Go d) = maybe g GameState (go (room g) d)

printRoom :: Room -> IO ()
printRoom r = putStrLn (roomDesc r)

go :: Room -> Direction -> Maybe Room
go r d = exits r `find` d

find :: (Eq a, Eq b) => [(a, b)] -> a -> Maybe b
find all@((y, z):xs) u
    | null all  = Nothing
    | y == u    = Just z
    | otherwise = find xs u

intro :: StoryText
intro = StoryText [
    "",
    "---- Interactive Story Detective Game ----",
    "",
    "Richard Ridley, a middle-aged man with long brown hair and a tall, slim figure, was sitting patiently waiting for the Chief of Police to make the announcement.",
    "",
    "",
    "\"... With great honor, I award the King's Police Medal to one of the finest detectives amongst this precinct, Richard Ridley. His bravery and cunning has led him to solve some of the most complex mysteries that have caused pain and grief to our citizens. May he continue to serve our community in these troubling times.\"",
    "Ridley walks to the podium and accepts his award. He cannot bring himself to say a word, so he mutters \"... thanks\" and walks off the stage. He knows he has more work to do.",
    "",
    "",
    "The next day, Detective Ridley decides to go into work, even though he has been advised by his psychiatrist to take some time off.",
    ""]


describe :: RoomID -> StoryText
describe (RoomID 0) = StoryText ["He arrives at his desk to be comfronted with a mysterious box and a note. What could it be? Who could have sent it? He looks around the office and then back to the box; everything seems business-as-usual."]

{-
    Richard Ridley
    You are middle-aged detective working on a case for a missing girl.
    This 
-}