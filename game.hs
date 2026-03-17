import System.IO (hFlush, stdout)
import Data.List
import Control.Exception
import System.IO.Error (IOError)

type Question = (String, [String], Char)

questions :: [Question]
questions =
  [ ("What is the capital of India?", ["Mumbai", "Delhi", "Chennai"], 'b')
  , ("Which language is purely functional?", ["Haskell", "Java", "C"], 'a')
  , ("How many continents are there?", ["5", "6", "7"], 'c')
  , ("Who is known as the father of computers?", ["Charles Babbage", "Alan Turing", "Bill Gates"], 'a')
  , ("What does CPU stand for?", ["Central Process Unit", "Central Processing Unit", "Computer Personal Unit"], 'b')
  ]

main :: IO ()
main = do
    putStrLn "===== Functional Quiz Game ====="
    putStr "Enter your name: "
    hFlush stdout   -- ✅ FIX for skipping input
    name <- getLine

    score <- askQuestions questions 1 0

    putStrLn ("\nYour Score: " ++ show score ++ "/" ++ show (length questions))

    saveScore name score
    showLeaderboard

-- Ask Questions
askQuestions :: [Question] -> Int -> Int -> IO Int
askQuestions [] _ score = return score
askQuestions ((q, opts, ans):qs) n score = do
    putStrLn ("\n" ++ show n ++ ". " ++ q)

    mapM_ putStrLn (zipWith (\i opt -> [i] ++ ") " ++ opt) ['a'..] opts)

    putStr "Answer: "
    hFlush stdout
    userAns <- getLine

    let correct = not (null userAns) && head userAns == ans

    if correct
        then putStrLn "Correct!"
        else putStrLn ("Wrong! Correct answer is: " ++ [ans])

    askQuestions qs (n + 1) (if correct then score + 1 else score)

-- Save score to file
saveScore :: String -> Int -> IO ()
saveScore name score = do
    appendFile "scores.txt" (name ++ " " ++ show score ++ "\n")

-- Show leaderboard
showLeaderboard :: IO ()
showLeaderboard = do
    putStrLn "\n===== Leaderboard ====="

    content <- catch (readFile "scores.txt")
                     (\(_ :: IOError) -> return "")

    let entries = map words (lines content)
        pairs = [(name, read score :: Int) | [name, score] <- entries]
        sorted = take 5 $ reverse $ sortOn snd pairs

    mapM_ (\(n,s) -> putStrLn (n ++ " : " ++ show s)) sorted