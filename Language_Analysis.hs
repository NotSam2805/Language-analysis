{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}
{-# HLINT ignore "Avoid lambda using `infix`" #-}
import Data.Char (toLower)
import GHC.Real (reduce)
import Distribution.Compat.CharParsing (CharParsing(string, char))
import Data.Text (replace)
import Distribution.InstalledPackageInfo (InstalledPackageInfo(stability))
{-# HLINT ignore "Use camelCase" #-}
{-# HLINT ignore "Redundant bracket" #-}
{-# HLINT ignore "Use null" #-}
{-# HLINT ignore "Eta reduce" #-}
split_on :: Char -> String -> [String]
split_on c string
    | (string == []) = []
    | (c `notElem` string) = [string]
    | otherwise = (takeWhile (/= c) string) : split_on c (drop 1 (dropWhile (/= c) string))

standardise_text text = split_on ' ' (map toLower (remove_punctuation (replace_new_line text)))

get_unique_words_help [] words = words
get_unique_words_help (a:at) unique_words = if(a `notElem` unique_words) then get_unique_words_help at (a : unique_words) else get_unique_words_help at unique_words
get_unique_words text = get_unique_words_help (standardise_text text) []

replace_new_line text = map (\x -> if (x == '\n') then ' ' else x) text

get_lines_from_file path = do
    s <- readFile path
    let a = split_on '\n' s
    return a

punctuation = ['[', ']', '\\', '\n', '.', ',', ';', '\'', ':', '?', '`', '(', ')', '!']
remove_punctuation string = filter (\x -> x `notElem` punctuation) string

reduce_bible_line line = remove_punctuation ((split_on '\t' line) !! 1)

reduce_bible lines = map reduce_bible_line lines

save_reduced_bible path new_path = do
    a <- get_lines_from_file path
    let b = reduce_bible (drop 2 a)
    writeFile new_path (unlines b)

bible_path = "King James Bible - reduced.txt"
unique_words_in_bible = get_lines_from_file "King James Bible - unique words.txt"

count_uses_help [] _ c = c
count_uses_help (x:xs) w c = if (x == w) then count_uses_help xs w (c + 1) else count_uses_help xs w c
count_uses text word = count_uses_help (standardise_text text) word 0

find_probability text word = (fromIntegral (count_uses text word)) / (fromIntegral (length (split_on ' ' text)))

find_adjacent_words_help text word acc c
    | (c >= (length text) - 2) = acc
    | (t == word) = find_adjacent_words_help text word (b : a : acc) (c + 1)
    | otherwise = find_adjacent_words_help text word acc (c + 1)
    where t = text !! c
          b = text !! (c - 1)
          a = text !! (c + 1)
find_adjacent_words text word = find_adjacent_words_help (standardise_text text) word [] 0
find_unique_adjacent_words_help [] acc = acc
find_unique_adjacent_words_help (x:xs) acc = if (x `notElem` acc) then find_unique_adjacent_words_help xs (x : acc) else find_unique_adjacent_words_help xs acc
find_unique_adjacent_words text word = find_unique_adjacent_words_help (find_adjacent_words text word) []

probability_word_string text word = word ++ ":" ++ (show (find_probability text word))
write_uses_of_all_words path text words = do
    let strings = map (\x -> x ++ ":" ++ (show (count_uses text x))) words
    writeFile path (unlines strings)

data Word = Word String [String] [Float]