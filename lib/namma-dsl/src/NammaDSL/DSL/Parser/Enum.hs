{-# LANGUAGE LambdaCase #-}

module NammaDSL.DSL.Parser.Enum (readEnum) where

import Control.Applicative ((<|>))
import Data.Aeson (Value (..))
import Data.Aeson.Key (toText)
import qualified Data.Aeson.KeyMap as KM
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector as V
import Prelude

-- | A comma-separated enum string, whether the spec wrote one or a list.
-- A list item is a constructor name, or a one-field object whose value is the
-- payload. 'Id', 'Maybe' and 'NonEmpty' at the top of a payload must be
-- parenthesized: a space in the generated constructor is another field.
readEnum :: Value -> Text
readEnum (String text) = rejectBare (legacyArms text) text
readEnum (Array arr) =
  let items = map flattenItem (V.toList arr)
   in rejectBare items (T.intercalate ", " items)
readEnum value = error $ "enum must be a string or a list, got " <> show value

-- | The old one-line enum: '|' when the string has one, otherwise a comma.
legacyArms :: Text -> [Text]
legacyArms text
  | "|" `T.isInfixOf` text = map T.strip (T.splitOn "|" text)
  | otherwise = map T.strip (T.splitOn "," text)

rejectBare :: [Text] -> Text -> Text
rejectBare arms text = case foldr (\arm rest -> checkArm arm <|> rest) Nothing arms of
  Nothing -> text
  Just message -> error (T.unpack message)

flattenItem :: Value -> Text
flattenItem (String text) =
  let name = T.strip text
   in if T.null name then error "An enum arm is an empty string" else name
flattenItem (Object obj) = case KM.toList obj of
  [(key, String payload)] ->
    let name = T.strip (toText key)
        body = T.strip payload
     in if T.null name
          then error "An enum constructor name is empty"
          else if T.null body then name else name <> " " <> body
  other -> error $ "An enum arm is a constructor name or one constructor and its payload, got " <> show other
flattenItem value = error $ "An enum arm is a string or a one-field mapping, got " <> show value

checkArm :: Text -> Maybe Text
checkArm arm =
  let stripped = T.strip arm
      (constructor, rest) = T.breakOn " " stripped
      payload = T.strip rest
   in case bareApplication payload of
        Nothing -> Nothing
        Just (name, application) ->
          Just $
            stripped
              <> ": "
              <> name
              <> " takes a type argument, so this is two fields. Write "
              <> constructor
              <> " ("
              <> application
              <> ")."

-- | Top-level (parenthesis depth 0) wrapper and the application that follows it.
bareApplication :: Text -> Maybe (Text, Text)
bareApplication = go
  where
    go text =
      let text' = T.stripStart text
       in case T.uncons text' of
            Nothing -> Nothing
            Just ('(', rest) -> go (snd (takeBalanced '(' ')' rest))
            Just (')', _) -> error "enum has a closing parenthesis without an opening one"
            Just ('[', rest) -> go (snd (takeBalanced '[' ']' rest))
            Just (']', _) -> error "enum has a closing bracket without an opening one"
            Just _ ->
              let (word, afterWord) = T.break (`elem` delimiters) text'
                  local = T.takeWhileEnd (/= '.') word
                  after = T.stripStart afterWord
               in if local `elem` wrappers
                    then Just (local, word <> takeArg after)
                    else go (skipGroup after)

    skipGroup text
      | "(" `T.isPrefixOf` text = snd (takeBalanced '(' ')' (T.drop 1 text))
      | "[" `T.isPrefixOf` text = snd (takeBalanced '[' ']' (T.drop 1 text))
      | otherwise = text

    takeArg text
      | T.null text = ""
      | "(" `T.isPrefixOf` text =
        let (group, _) = takeBalanced '(' ')' (T.drop 1 text)
         in " (" <> group <> ")"
      | "[" `T.isPrefixOf` text =
        let (group, _) = takeBalanced '[' ']' (T.drop 1 text)
         in " [" <> group <> "]"
      | otherwise =
        let (word, _) = T.break (`elem` delimiters) text
         in if T.null word then "" else " " <> word

-- | Text inside an opening bracket, not including either bracket. The Int is
-- the depth still owed, starting at 1 because the caller consumed the opener.
takeBalanced :: Char -> Char -> Text -> (Text, Text)
takeBalanced open close = go (1 :: Int) ""
  where
    go 0 acc rest = (acc, rest)
    go depth acc text = case T.uncons text of
      Nothing -> error $ "enum has an opening " <> [open] <> " without a closing " <> [close]
      Just (char, rest)
        | char == open -> go (depth + 1) (T.snoc acc char) rest
        | char == close, depth == 1 -> (acc, rest)
        | char == close -> go (depth - 1) (T.snoc acc char) rest
        | otherwise -> go depth (T.snoc acc char) rest

delimiters :: String
delimiters = " ()[]"

wrappers :: [Text]
wrappers = ["Maybe", "Id", "NonEmpty"]
