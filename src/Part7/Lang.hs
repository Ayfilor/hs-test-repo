module Part7.Lang where

import Control.Applicative (many, (<|>))
import Data.List (dropWhileEnd)
import Data.Map (Map)
import qualified Data.Map as Map
import Part7.Parser


data ConfigINI = ConfigINI (Map String Section) deriving (Show, Eq)
data Section   = Section   (Map String String)  deriving (Show, Eq)


parse :: String -> Either String ConfigINI
parse input = snd <$> runParser (configP <* eofP) input

configP :: Parser ConfigINI
configP = skipP *> (ConfigINI . Map.fromList <$> many sectionP)

sectionP :: Parser (String, Section)
sectionP = do
    name <- charP '[' *> nameP <* charP ']' <* spacesP <* endP
    skipP
    entries <- many (entryP <* skipP)
    pure (name, Section (Map.fromList entries))

entryP :: Parser (String, String)
entryP = do
    key   <- nameP <* charP '=' <* spacesP
    value <- takeWhileP (/= '\n') <* endP
    pure (key, dropWhileEnd isSpaceINI value)

nameP :: Parser String
nameP = do
    spacesP
    name <- takeWhileP (\c -> c `notElem` "[]=\r\n;#")
    if null name then fail "Expected a name" else pure (dropWhileEnd isSpaceINI name)

isSpaceINI :: Char -> Bool
isSpaceINI c = c `elem` " \t\r"

spacesP :: Parser ()
spacesP = () <$ takeWhileP isSpaceINI

endP :: Parser ()
endP = charP '\n' <|> eofP

skipP :: Parser ()
skipP = spacesP *> (() <$ many ((charP '\n' <|> commentP) <* spacesP))
    where commentP = (charP ';' <|> charP '#') *> takeWhileP (/= '\n') *> endP
