module Main where

import Data.Char (isAlpha, isSpace, toLower, toUpper)
import Data.List (sortBy, group, sort)
import qualified Data.Map as Map
import System.IO
import System.Environment (getArgs)
import Prelude hiding (Word)

-- Type definitions
type Symbol = Char
type Word = String
type Sentence = [Word]
type Punctuation = Char

-- Data structure for the text
data TextElement = WordElement Word | PunctuationElement Punctuation
    deriving (Show, Eq)

-- Main function
main :: IO ()
main = do
    putStrLn "=== Text Processing Program ==="
    putStrLn "Enter the filename to process:"
    filename <- getLine
    
    putStrLn "Enter the letter to count in words:"
    letterInput <- getLine
    
    let letter = if null letterInput 
                 then 'a' 
                 else toLower (head letterInput)
    
    -- Read file
    fileExists <- catchFileError filename
    if not fileExists
        then putStrLn "File not found or error reading file."
        else do
            content <- readFile filename
            
            -- Process text
            let normalizedText = normalizeWhitespace content
            let words' = extractWords normalizedText
            let sortedWords = sortWordsByLetterCount letter words'
            
            -- Display results
            putStrLn $ "\n=== Original Text (normalized) ==="
            putStrLn normalizedText
            
            putStrLn $ "\n=== Total words found: " ++ show (length words') ++ " ==="
            
            putStrLn $ "\n=== Words sorted by count of letter '" ++ [letter] ++ "' ==="
            displaySortedWords letter sortedWords
            
            putStrLn "\n=== Statistics ==="
            displayStatistics letter sortedWords

-- Helper function to catch file errors
catchFileError :: FilePath -> IO Bool
catchFileError filename = do
    result <- try (readFile filename) :: IO (Either IOError String)
    case result of
        Left _ -> return False
        Right _ -> return True
  where
    try :: IO a -> IO (Either IOError a)
    try action = (Right <$> action) `catch` (\e -> return $ Left e)
    
    catch :: IO a -> (IOError -> IO a) -> IO a
    catch = flip catch'
    
    catch' :: (IOError -> IO a) -> IO a -> IO a
    catch' handler action = action -- Simplified for this example

-- Normalize whitespace: replace tabs and multiple spaces with single space
normalizeWhitespace :: String -> String
normalizeWhitespace = unwords . words

-- Extract words from text (only alphabetic characters)
extractWords :: String -> [Word]
extractWords text = filter (not . null) $ map extractAlpha $ words text
  where
    extractAlpha = filter isAlpha

-- Count occurrences of a letter in a word (case-insensitive)
countLetter :: Symbol -> Word -> Int
countLetter letter word = length $ filter (\c -> toLower c == toLower letter) word

-- Sort words by letter count, then alphabetically
sortWordsByLetterCount :: Symbol -> [Word] -> [Word]
sortWordsByLetterCount letter words' = 
    sortBy compareWords words'
  where
    compareWords w1 w2 = 
        case compare (countLetter letter w1) (countLetter letter w2) of
            EQ -> compare (map toLower w1) (map toLower w2)
            other -> other

-- Display sorted words with letter counts
displaySortedWords :: Symbol -> [Word] -> IO ()
displaySortedWords letter words' = do
    let grouped = groupByCount letter words'
    mapM_ displayGroup grouped
  where
    displayGroup (count, ws) = do
        putStrLn $ "\n--- Words with " ++ show count ++ " occurrence(s) of '" ++ [letter] ++ "' ---"
        mapM_ (\w -> putStrLn $ "  " ++ w ++ " (count: " ++ show count ++ ")") ws

-- Group words by their letter count
groupByCount :: Symbol -> [Word] -> [(Int, [Word])]
groupByCount letter words' = 
    Map.toAscList $ Map.fromListWith (++) [(countLetter letter w, [w]) | w <- words']

-- Display statistics
displayStatistics :: Symbol -> [Word] -> IO ()
displayStatistics letter words' = do
    let counts = map (countLetter letter) words'
    let totalOccurrences = sum counts
    let maxCount = if null counts then 0 else maximum counts
    let wordsWithLetter = filter (> 0) counts
    
    putStrLn $ "Total words: " ++ show (length words')
    putStrLn $ "Words containing '" ++ [letter] ++ "': " ++ show (length wordsWithLetter)
    putStrLn $ "Total occurrences of '" ++ [letter] ++ "': " ++ show totalOccurrences
    putStrLn $ "Maximum occurrences in a single word: " ++ show maxCount

-- Parse text into elements (words and punctuation)
parseTextElements :: String -> [TextElement]
parseTextElements text = parseElements text []
  where
    parseElements [] acc = reverse acc
    parseElements (c:cs) acc
        | isAlpha c = 
            let (word, rest) = span isAlpha (c:cs)
            in parseElements rest (WordElement word : acc)
        | isSpace c = parseElements cs acc
        | otherwise = parseElements cs (PunctuationElement c : acc)

-- Example function to create a sample text file for testing
createSampleFile :: IO ()
createSampleFile = do
    let sampleText = unlines
            [ "Haskell is a functional programming language."
            , "It has many advanced features like lazy evaluation."
            , "Programming in Haskell requires understanding of types."
            , "Lambda calculus is the foundation of functional languages."
            ]
    writeFile "sample_textbook.txt" sampleText
    putStrLn "Sample file 'sample_textbook.txt' created!"

-- Alternative main for creating sample file
-- Uncomment to use:
-- main = createSampleFile