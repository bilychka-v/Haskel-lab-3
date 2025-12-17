{-# LANGUAGE OverloadedStrings #-}

import Data.Char (toLower, isAlpha, isPunctuation)

normalizeSpaces :: String -> String
normalizeSpaces = unwords . words

startsWithConsonant :: String -> Bool
startsWithConsonant [] = False
startsWithConsonant (x:_) =
    let c = toLower x
        consonants :: String
        consonants = "bcdfghjklmnpqrstvwxyz"
    in isAlpha c && c `elem` consonants

cleanWord :: String -> String
cleanWord = dropWhile isPunctuation . reverse . dropWhile isPunctuation . reverse

removeWords :: Int -> String -> String
removeWords n text =
    unwords
      [ w
      | w <- words text
      , let cw = cleanWord w
      , not (length cw == n && startsWithConsonant cw)
      ]

main :: IO ()
main = do
    putStrLn "Введіть довжину слів для видалення:"
    nStr <- getLine
    let n = read nStr :: Int

    input <- readFile "input.txt"

    let normalized = normalizeSpaces input
    let result = removeWords n normalized

    writeFile "output.txt" result

    putStrLn "Файл 'output.txt' успішно створено."
