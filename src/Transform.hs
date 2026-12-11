module Transform where

import Data.List     ( groupBy )
import Data.Function ( on )
import Data.Char     ( toLower )

import Classify      ( LineKind (Code, Prose), classify )
import Page          (renderGroup)

-- keep prose and transpile into comments or remove prose entirely
-- adding "without prose" to the end of your command will remove prose, otherwise it will become comments.
-- Reverse will turn normal KrabbaScript into Literate KrabbaScript
data TransformMode = KeepProse | StripProse

data Mode = Transform TransformMode | MakePage | Reverse

unliterate :: String -> String
unliterate = unlines . map convertLine . lines
  where
    convertLine ('#':' ':rest) = rest -- comment becomes prose
    convertLine ('#':rest)     = rest -- handle # without space
    convertLine ""             = ""   -- keep blank lines
    convertLine line           = "    " ++ line  -- indent code

isCode :: LineKind -> Bool
isCode (Code _) = True
isCode _        = False

makePage :: String -> String
makePage = concatMap renderGroup
         . groupBy ((==) `on` isCode)
         . map classify
         . lines

-- Turn a magic expression into a line of KrabbaScript code.
-- Literate KrabbaScript has magic expressions like:
--  let <variable> = <value> in
-- Which will be transpiled into:
--  var <variable> = <value>;
-- Any magic expression can also end with 'in' or 'in the following...' — see: "let <variable> = <value> in the following"
transpile :: String -> String
transpile line = case (words . map toLower) line of
  ("let":var:"=":rest) -> "var " ++ var ++ " = " ++ stripTrailer rest ++ ";"
  _                    -> "# " ++ line
  where 
    stripTrailer tokens =
      case break (== "in") (reverse tokens) of
        (_trailer, "in":rest) -> unwords (reverse rest)
        _                     -> unwords tokens

-- transform a classified line into output
transform :: TransformMode -> LineKind -> String
transform KeepProse  (Prose "")   = ""
transform KeepProse  (Prose text) = transpile text
transform StripProse (Prose "")   = ""
transform StripProse (Prose _)    = ""
transform _          (Code code)  = code

process :: Mode -> String -> String
process (Transform mode) = unlines . map (transform mode . classify) . lines
process MakePage         = makePage
process Reverse          = unliterate


