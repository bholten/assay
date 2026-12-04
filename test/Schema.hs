{-# LANGUAGE OverloadedStrings #-}

{-
A checker for the JSON Schemas under `schemas/`, for the test suite.

It knows the keywords those schemas use and no others, and a schema
that uses any other keyword fails every check made with it. So
nothing can be written into a schema that the tests do not hold the
documents to. It is not a general validator and is not meant to
become one: the schemas are for other people's tools, which bring
their own.
-}
module Schema
  ( violations
  ) where

import qualified Data.Aeson as J
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Char (isDigit)
import Data.Foldable (toList)
import Data.Scientific (isInteger)
import Data.Text (Text)
import qualified Data.Text as Text

-- Every way a document fails a schema. None means it conforms.
violations :: J.Value -> J.Value -> [String]
violations schema = check schema "$" schema

-- `root` is the whole schema, where a `$ref` is looked up. `at` is
-- where in the document we are, for the message.
check :: J.Value -> String -> J.Value -> J.Value -> [String]
check root at (J.Object schema) value = concatMap keyword (KeyMap.toList schema)
  where
    sub = check root

    failsUnder :: J.Value -> Bool
    failsUnder alternative = not (null (sub at alternative value))

    wrong :: String -> [String]
    wrong problem = [at ++ ": " ++ problem]

    declared :: Key.Key -> Bool
    declared name =
      case KeyMap.lookup "properties" schema of
        Just (J.Object properties) -> KeyMap.member name properties
        _                          -> False

    keyword :: (Key.Key, J.Value) -> [String]
    keyword (name, given) =
      case (Key.toText name, given, value) of
        -- Said for a reader, or read with another keyword.
        (word, _, _) | word `elem` ["$schema", "title", "description", "$defs", "then", "else"] -> []

        ("$ref", J.String target, _) ->
          case resolve target of
            Just found -> sub at found value
            Nothing    -> wrong ("the schema refers to " ++ Text.unpack target ++ ", which it does not define")

        ("type", J.String kind, _) -> [ at ++ ": not a " ++ Text.unpack kind | not (hasType value kind) ]
        ("type", J.Array kinds, _) ->
          [ at ++ ": not one of the types allowed" | not (any (hasType value) [ kind | J.String kind <- toList kinds ]) ]

        ("const", only, _)          -> [ at ++ ": not " ++ show (J.encode only) | value /= only ]
        ("enum", J.Array words', _) -> [ at ++ ": " ++ show (J.encode value) ++ " is not one of the words allowed" | value `notElem` toList words' ]

        ("properties", J.Object properties, J.Object fields) ->
          concat [ sub (at ++ "." ++ Key.toString field) wanted found
                 | (field, wanted) <- KeyMap.toList properties, Just found <- [KeyMap.lookup field fields] ]
        ("properties", J.Object _, _) -> []

        ("required", J.Array fields, J.Object present) ->
          [ at ++ ": no " ++ Text.unpack field | J.String field <- toList fields, not (KeyMap.member (Key.fromText field) present) ]
        ("required", J.Array _, _) -> []

        ("additionalProperties", others, J.Object fields) ->
          concat [ case others of
                     J.Bool False -> [at ++ ": unknown field " ++ Key.toString field]
                     J.Bool True  -> []
                     _            -> sub (at ++ "." ++ Key.toString field) others found
                 | (field, found) <- KeyMap.toList fields, not (declared field) ]
        ("additionalProperties", _, _) -> []

        ("dependentRequired", J.Object needs, J.Object present) ->
          [ at ++ ": " ++ Key.toString field ++ " without " ++ Text.unpack other
          | (field, J.Array others) <- KeyMap.toList needs, KeyMap.member field present
          , J.String other <- toList others, not (KeyMap.member (Key.fromText other) present) ]
        ("dependentRequired", J.Object _, _) -> []

        ("items", each, J.Array elements) ->
          concat [ sub (at ++ "[" ++ show index ++ "]") each element
                 | (index, element) <- zip [0 :: Int ..] (toList elements) ]
        ("items", _, _) -> []

        ("minItems", J.Number least, J.Array elements) ->
          [ at ++ ": fewer than " ++ show least ++ " entries" | fromIntegral (length elements) < least ]
        ("minItems", J.Number _, _) -> []

        ("minLength", J.Number least, J.String text) ->
          [ at ++ ": shorter than " ++ show least | fromIntegral (Text.length text) < least ]
        ("minLength", J.Number _, _) -> []

        ("pattern", J.String written, J.String text) ->
          case matcher written of
            Nothing      -> wrong ("the schema's pattern " ++ show written ++ " is of a form this check does not know")
            Just matches -> [ at ++ ": " ++ show text ++ " does not match " ++ Text.unpack written | not (matches text) ]
        ("pattern", J.String _, _) -> []

        ("allOf", J.Array every, _) -> concat [ sub at one value | one <- toList every ]
        ("anyOf", J.Array some, _)  -> [ at ++ ": none of the alternatives" | all failsUnder (toList some) ]
        ("oneOf", J.Array alternatives, _) ->
          case length (filter (not . failsUnder) (toList alternatives)) of
            1 -> []
            0 -> (at ++ ": none of the alternatives. The first complaint of each:")
                   : [ "    " ++ complaint | alternative <- toList alternatives, complaint <- take 1 (sub at alternative value) ]
            n -> wrong (show n ++ " of the alternatives, where exactly one is wanted")
        ("not", refused, _) -> [ at ++ ": is what the schema rules out" | not (failsUnder refused) ]

        ("if", condition, _)
          | failsUnder condition -> maybe [] (\otherwise' -> sub at otherwise' value) (KeyMap.lookup "else" schema)
          | otherwise            -> maybe [] (\consequence -> sub at consequence value) (KeyMap.lookup "then" schema)

        (word, _, _) -> wrong ("the schema says `" ++ Text.unpack word ++ "` in a way this check does not know")

    -- Only "#/$defs/<name>": the schemas refer to nothing else.
    resolve :: Text -> Maybe J.Value
    resolve target = do
      name <- Text.stripPrefix "#/$defs/" target
      case root of
        J.Object whole ->
          case KeyMap.lookup "$defs" whole of
            Just (J.Object definitions) -> KeyMap.lookup (Key.fromText name) definitions
            _                           -> Nothing
        _ -> Nothing

check _ at _ _ = [at ++ ": a schema is an object"]

hasType :: J.Value -> Text -> Bool
hasType (J.Object _) "object"  = True
hasType (J.Array _)  "array"   = True
hasType (J.String _) "string"  = True
hasType (J.Number _) "number"  = True
hasType (J.Number n) "integer" = isInteger n
hasType (J.Bool _)   "boolean" = True
hasType J.Null       "null"    = True
hasType _            _         = False

-- The two forms of pattern the schemas use: one or more characters of
-- a class, `^[...]+$`, and exactly so many, `^[...]{64}$`.
matcher :: Text -> Maybe (Text -> Bool)
matcher written = do
  rest <- Text.stripPrefix "^[" written
  let (inside, after) = Text.breakOn "]" rest
      allowed         = classOf (Text.unpack inside)
  case Text.unpack after of
    "]+$" -> Just (\text -> not (Text.null text) && Text.all allowed text)
    ']' : '{' : more
      | (digits, "}$") <- span isDigit more, not (null digits) ->
          Just (\text -> Text.length text == read digits && Text.all allowed text)
    _ -> Nothing

-- A character class: ranges (`a-z`) and single characters.
classOf :: String -> Char -> Bool
classOf (low : '-' : high : rest) c = (c >= low && c <= high) || classOf rest c
classOf (one : rest) c              = c == one || classOf rest c
classOf [] _                        = False
