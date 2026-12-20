module Part7.Tests where

import Control.Applicative (empty, (<|>))
import Data.Either (isLeft)
import qualified Data.Map as Map
import Part7.Lang
import Part7.Parser
import Test.Tasty.HUnit

unit_functor = do
    runParser (show <$> anyCharP) "abc" @?= Right ("bc", "'a'")
    runParser (show <$> anyCharP) "" @?= Left "Expected a character"

unit_applicative = do
    runParser (pure 42) "abc" @?= Right ("abc", 42)
    runParser ((,) <$> anyCharP <*> anyCharP) "abc" @?= Right ("c", ('a','b'))

unit_header = do
    let header = charP '[' *> stringP "server" <* charP ']'
    runParser header "[server]\nport=80" @?= Right ("\nport=80", ())
    runParser header "[server" @?= Left "Expected ']'"
    runParser header "[other]" @?= Left "Expected 's'"

unit_alternative = do
    runParser (stringP "ab" <|> stringP "ac") "acd" @?= Right ("d", ())
    runParser (optional 'x' anyCharP) "" @?= Right ("", 'x')

unit_monad = do
    runParser (anyCharP >>= charP) "aab" @?= Right ("b", ())
    runParser (anyCharP >>= charP) "ab" @?= Left "Expected 'a'"
    runParser (fail "bad" >> anyCharP) "x" @?= Left "bad"

unit_combinators = do
    let item = 'a' <$ charP 'a'
    runParser (sepBy item (charP ',')) "a,a,b" @?= Right (",b", "aa")
    runParser (sepBy item (charP ',')) "" @?= Right ("", "")
    assertBool "sepBy1 needs an item" (isLeft (runParser (sepBy1 item (charP ',')) ""))
    runParser eofP "" @?= Right ("", ())
    assertBool "expected EOF" (isLeft (runParser eofP "x"))

unit_functorLaws = do
    let run p = runParser p "abc"
    run (fmap id anyCharP) @?= run anyCharP
    run (fmap (show . fromEnum) anyCharP) @?= run (fmap show (fmap fromEnum anyCharP))

unit_applicativeLaws = do
    let run p = runParser p "abc"
        u = show <$ charP 'a'
        v = fromEnum <$ charP 'b'
    run (pure id <*> anyCharP) @?= run anyCharP
    run (pure show <*> pure 'a') @?= run (pure (show 'a'))
    run (u <*> pure 42) @?= run (pure ($ 42) <*> u)
    run (pure (.) <*> u <*> v <*> anyCharP) @?= run (u <*> (v <*> anyCharP))

unit_alternativeLaws = do
    let run p = runParser p "c"
        a = charP 'a'
        b = charP 'b'
        c = charP 'c'
    run (empty <|> a) @?= run a
    run (a <|> empty) @?= run a
    run ((a <|> b) <|> c) @?= run (a <|> (b <|> c))

unit_monadLaws = do
    let run p = runParser p "aabbc"
        f c = charP c *> anyCharP
    run (pure 'a' >>= f) @?= run (f 'a')
    run (anyCharP >>= pure) @?= run anyCharP
    run ((anyCharP >>= f) >>= f) @?= run (anyCharP >>= (\x -> f x >>= f))
    run (fail "bad" >>= f) @?= Left "bad"

unit_ini = do
    -- Comments: `;` and `#`
    let input = " ; comment\r\n[ server ]\r\n# note\r\n port = 80 \r\n"
    parse input @?= Right (ConfigINI (Map.singleton "server" (Section (Map.singleton "port" "80"))))
    parse "# empty" @?= Right (ConfigINI Map.empty)

    -- Shadowing: keys
    parse "[server]\nport=80\nport=8080\n\n[db]\nkey=a=b\nempty=" @?= Right (ConfigINI (Map.fromList
        [ ("server", Section (Map.singleton "port" "8080"))
        , ("db", Section (Map.fromList [("key", "a=b"), ("empty", "")])) ]))

    -- Shadowing: sections
    parse "[a]\nx=1\n[a]" @?= Right (ConfigINI (Map.singleton "a" (Section Map.empty)))

unit_invalidINI = mapM_ check ["[]", "[bad", "x=1", "[a]\n=1", "[a]\nx=1\njunk"]
    where check input = assertBool input (isLeft (parse input))
