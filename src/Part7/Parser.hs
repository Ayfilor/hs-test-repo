module Part7.Parser where
import Control.Applicative (Alternative(..))
import Data.Foldable (traverse_)


{-
Парсер представляет из себя функцию из входной строки в один из двух вариантов
1. Остаток строки после разбора и сам результат разбора
2. Строковую ошибку
-}
newtype Parser a = Parser {runParser :: String -> Either String (String, a)}

instance Functor Parser where
    fmap f (Parser p) = Parser $ \input -> case p input of
        Left err        -> Left err
        Right (rest, x) -> Right (rest, f x)

instance Applicative Parser where
    pure x = Parser $ \input -> Right (input, x)
    Parser pf <*> Parser px = Parser $ \input -> do
        (rest, f) <- pf input
        (end, x)  <- px rest
        pure (end, f x)

instance Alternative Parser where
    empty = fail ""
    Parser p <|> Parser q = Parser $ \input -> case p input of
        Left err -> case q input of
            Left "" -> Left err
            result  -> result
        result   -> result

instance Monad Parser where
    Parser p >>= f = Parser $ \input -> do
        (rest, x) <- p input
        runParser (f x) rest

instance MonadFail Parser where
    fail err = Parser $ \_ -> Left err

-- | Проверяет что входная строка закончилась, иначе - ошибка
eofP :: Parser ()
eofP = Parser $ \input -> case input of
    [] -> Right ([], ())
    _  -> Left ("Unexpected input: " ++ show (take 40 input))

-- | Пытается прочитать заданный символ, если не получилось - ошибка
charP :: Char -> Parser ()
charP c = Parser $ \input -> case input of
    x:xs | x == c -> Right (xs, ())
    _             -> Left ("Expected " ++ show c)

-- | Пытается прочитать любой символ, если не получилось - ошибка
anyCharP :: Parser Char
anyCharP = Parser $ \input -> case input of
    x:xs -> Right (xs, x)
    []   -> Left "Expected a character"

-- | Пытается прочитать заданную строку, если не получилось - ошибка
stringP :: String -> Parser ()
stringP = traverse_ charP

-- | Парсит 0 и больше раз `p` разделенный `sepP`.
sepBy :: Parser a -> Parser b -> Parser [a]
sepBy p sepP = optional [] (sepBy1 p sepP)

-- | Парсит 1 и больше раз `p` разделенный `sepP`.
sepBy1 :: Parser a -> Parser b -> Parser [a]
sepBy1 p sepP = (:) <$> p <*> many (sepP *> p)

-- | Парсит p, если не получилось возвращает дефолтное значение
optional :: a -> Parser a -> Parser a
optional def p = p <|> pure def

takeWhileP :: (Char -> Bool) -> Parser String
takeWhileP predicate = Parser $ \input ->
    let (prefix, rest) = span predicate input
    in Right (rest, prefix)
