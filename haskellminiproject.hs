-- ============================================================
--  TASK MANAGER in Haskell
--  NO extra packages needed - only base GHC
--
--  HOW TO RUN:
--    1. Save this file as TaskManager.hs
--    2. Open terminal in the same folder
--    3. Type:   runghc TaskManager.hs
--    4. Done!
-- ============================================================
module Main where

import System.IO (hSetBuffering, stdout, BufferMode(..))
import System.Directory (doesFileExist)
import Data.List (sortBy)
import Data.Char (toLower, isSpace)

-- ══════════════════════════════════════════════════════════════
-- Data Types
-- ══════════════════════════════════════════════════════════════

data Priority = High | Medium | Low
    deriving (Show, Read, Eq, Ord)

data Status = Pending | Done
    deriving (Show, Read, Eq)

data Task = Task
    { taskId       :: Int
    , taskTitle    :: String
    , taskPriority :: Priority
    , taskStatus   :: Status
    , taskNote     :: String
    } deriving (Show, Read)

-- ══════════════════════════════════════════════════════════════
-- File Save / Load
-- ══════════════════════════════════════════════════════════════

dataFile :: FilePath
dataFile = "tasks.txt"

saveTasks :: [Task] -> IO ()
saveTasks tasks = writeFile dataFile (unlines (map show tasks))

loadTasks :: IO [Task]
loadTasks = do
    exists <- doesFileExist dataFile
    if not exists
        then return []
        else do
            contents <- readFile dataFile
            let ls = filter (not . null) (lines contents)
            return [ t | l <- ls, Just t <- [safeRead l] ]

safeRead :: String -> Maybe Task
safeRead s =
    case reads s of
        [(t, "")] -> Just t
        _         -> Nothing

-- ══════════════════════════════════════════════════════════════
-- Main
-- ══════════════════════════════════════════════════════════════

main :: IO ()
main = do
    hSetBuffering stdout NoBuffering
    tasks <- loadTasks
    banner
    menuLoop tasks

banner :: IO ()
banner = mapM_ putStrLn
    [ ""
    , "  +======================================+"
    , "  |      HASKELL TASK MANAGER            |"
    , "  +======================================+"
    , ""
    ]

-- ══════════════════════════════════════════════════════════════
-- Menu
-- ══════════════════════════════════════════════════════════════

menuLoop :: [Task] -> IO ()
menuLoop tasks = do
    showMenu
    putStr "  > "
    choice <- getLine
    case trim (map toLower choice) of
        "1" -> addTaskFlow tasks
        "2" -> do { listFlow tasks; menuLoop tasks }
        "3" -> doneFlow tasks
        "4" -> deleteFlow tasks
        "5" -> filterFlow tasks
        "6" -> do { summaryFlow tasks; menuLoop tasks }
        "0" -> do
            saveTasks tasks
            putStrLn "\n  Tasks saved. Goodbye!\n"
        _   -> do
            putStrLn "  Invalid choice, try again."
            menuLoop tasks

showMenu :: IO ()
showMenu = mapM_ putStrLn
    [ ""
    , "  +--------------------------------------+"
    , "  |  1. Add task                         |"
    , "  |  2. List all tasks                   |"
    , "  |  3. Mark task as Done                |"
    , "  |  4. Delete task                      |"
    , "  |  5. Filter tasks                     |"
    , "  |  6. Summary                          |"
    , "  |  0. Save & Exit                      |"
    , "  +--------------------------------------+"
    ]

-- ══════════════════════════════════════════════════════════════
-- Add Task
-- ══════════════════════════════════════════════════════════════

addTaskFlow :: [Task] -> IO ()
addTaskFlow tasks = do
    putStrLn "\n  -- ADD NEW TASK --"
    putStr "  Title: "
    title <- getLine
    if null (trim title)
        then do
            putStrLn "  Title cannot be empty."
            menuLoop tasks
        else do
            putStrLn "  Priority: 1=High  2=Medium  3=Low"
            putStr "  > "
            pInput <- getLine
            let priority = case trim pInput of
                              "1" -> High
                              "3" -> Low
                              _   -> Medium
            putStr "  Note (optional, press Enter to skip): "
            note <- getLine
            let newId   = nextId tasks
                newTask = Task
                    { taskId       = newId
                    , taskTitle    = trim title
                    , taskPriority = priority
                    , taskStatus   = Pending
                    , taskNote     = trim note
                    }
                updated = tasks ++ [newTask]
            saveTasks updated
            putStrLn ("  Task #" ++ show newId ++ " added!")
            menuLoop updated

nextId :: [Task] -> Int
nextId [] = 1
nextId ts = maximum (map taskId ts) + 1

-- ══════════════════════════════════════════════════════════════
-- List Tasks
-- ══════════════════════════════════════════════════════════════

listFlow :: [Task] -> IO ()
listFlow [] = putStrLn "\n  No tasks yet. Add one with option 1.\n"
listFlow tasks = do
    putStrLn ""
    putStrLn ("  " ++ replicate 56 '-')
    putStrLn ("  " ++ padR 4 "ID" ++ padR 24 "TITLE" ++ padR 10 "PRIORITY" ++ "STATUS")
    putStrLn ("  " ++ replicate 56 '-')
    mapM_ printTask (sortBy byPriority tasks)
    putStrLn ("  " ++ replicate 56 '-')
    putStrLn ""

printTask :: Task -> IO ()
printTask t =
    let noteStr = if null (taskNote t)
                      then ""
                      else "  [" ++ shorten 20 (taskNote t) ++ "]"
    in putStrLn $
        "  "
        ++ padR 4  (show (taskId t))
        ++ padR 24 (shorten 22 (taskTitle t))
        ++ padR 10 (show (taskPriority t))
        ++ statusIcon (taskStatus t)
        ++ noteStr

statusIcon :: Status -> String
statusIcon Pending = "[ ]"
statusIcon Done    = "[X]"

byPriority :: Task -> Task -> Ordering
byPriority a b = compare (taskPriority a) (taskPriority b)

-- ══════════════════════════════════════════════════════════════
-- Mark Done
-- ══════════════════════════════════════════════════════════════

doneFlow :: [Task] -> IO ()
doneFlow tasks = do
    listFlow tasks
    putStr "  Enter Task ID to mark Done: "
    input <- getLine
    case readInt input of
        Nothing -> do
            putStrLn "  Invalid ID."
            menuLoop tasks
        Just i ->
            case findTask i tasks of
                Nothing -> do
                    putStrLn ("  Task #" ++ show i ++ " not found.")
                    menuLoop tasks
                Just t ->
                    if taskStatus t == Done
                        then do
                            putStrLn "  Already marked as Done."
                            menuLoop tasks
                        else do
                            let updated = map (\x -> if taskId x == i
                                                     then x { taskStatus = Done }
                                                     else x) tasks
                            saveTasks updated
                            putStrLn ("  Task #" ++ show i ++ " marked as Done!")
                            menuLoop updated

-- ══════════════════════════════════════════════════════════════
-- Delete Task
-- ══════════════════════════════════════════════════════════════

deleteFlow :: [Task] -> IO ()
deleteFlow tasks = do
    listFlow tasks
    putStr "  Enter Task ID to delete: "
    input <- getLine
    case readInt input of
        Nothing -> do
            putStrLn "  Invalid ID."
            menuLoop tasks
        Just i ->
            case findTask i tasks of
                Nothing -> do
                    putStrLn ("  Task #" ++ show i ++ " not found.")
                    menuLoop tasks
                Just t -> do
                    putStr ("  Delete \"" ++ taskTitle t ++ "\"? (y/n): ")
                    confirm <- getLine
                    if map toLower (trim confirm) == "y"
                        then do
                            let updated = filter (\x -> taskId x /= i) tasks
                            saveTasks updated
                            putStrLn ("  Task #" ++ show i ++ " deleted.")
                            menuLoop updated
                        else do
                            putStrLn "  Cancelled."
                            menuLoop tasks

-- ══════════════════════════════════════════════════════════════
-- Filter Tasks
-- ══════════════════════════════════════════════════════════════

filterFlow :: [Task] -> IO ()
filterFlow tasks = do
    putStrLn "\n  Filter by:"
    putStrLn "  1. High priority"
    putStrLn "  2. Medium priority"
    putStrLn "  3. Low priority"
    putStrLn "  4. Pending only"
    putStrLn "  5. Done only"
    putStr "  > "
    choice <- getLine
    let filtered = case trim choice of
                      "1" -> filter (\t -> taskPriority t == High)    tasks
                      "2" -> filter (\t -> taskPriority t == Medium)  tasks
                      "3" -> filter (\t -> taskPriority t == Low)     tasks
                      "4" -> filter (\t -> taskStatus   t == Pending) tasks
                      "5" -> filter (\t -> taskStatus   t == Done)    tasks
                      _   -> tasks
    listFlow filtered
    menuLoop tasks

-- ══════════════════════════════════════════════════════════════
-- Summary
-- ══════════════════════════════════════════════════════════════

summaryFlow :: [Task] -> IO ()
summaryFlow tasks = do
    let total   = length tasks
        done    = length (filter (\t -> taskStatus   t == Done)   tasks)
        pending = total - done
        high    = length (filter (\t -> taskPriority t == High)   tasks)
        medium  = length (filter (\t -> taskPriority t == Medium) tasks)
        low     = length (filter (\t -> taskPriority t == Low)    tasks)
    putStrLn ""
    putStrLn "  -- SUMMARY ---------------------------"
    putStrLn ("  Total tasks   : " ++ show total)
    putStrLn ("  Pending       : " ++ show pending)
    putStrLn ("  Done          : " ++ show done)
    putStrLn "  -- By Priority ------------------------"
    putStrLn ("  High          : " ++ show high)
    putStrLn ("  Medium        : " ++ show medium)
    putStrLn ("  Low           : " ++ show low)
    putStrLn "  ---------------------------------------"
    putStrLn ("  Progress      : " ++ progressBar done total)
    putStrLn ""

progressBar :: Int -> Int -> String
progressBar _ 0 = "[----------] 0%"
progressBar done total =
    let pct    = done * 100 `div` total
        filled = done * 10  `div` total
        bar    = replicate filled '#' ++ replicate (10 - filled) '.'
    in "[" ++ bar ++ "] " ++ show pct ++ "%"

-- ══════════════════════════════════════════════════════════════
-- Utilities
-- ══════════════════════════════════════════════════════════════

trim :: String -> String
trim = f . f
    where f = reverse . dropWhile isSpace

padR :: Int -> String -> String
padR n s = take n (s ++ repeat ' ')

shorten :: Int -> String -> String
shorten n s
    | length s <= n = s
    | otherwise     = take (n - 2) s ++ ".."

readInt :: String -> Maybe Int
readInt s =
    case reads (trim s) of
        [(v, "")] -> Just v
        _         -> Nothing

findTask :: Int -> [Task] -> Maybe Task
findTask i = foldr (\t acc -> if taskId t == i then Just t else acc) Nothing