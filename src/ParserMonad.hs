module ParserMonad where

import Control.Monad.Trans.Except ( ExceptT, runExceptT )
import Control.Monad.Trans.Writer.CPS ( Writer, runWriter )
import Control.Monad.Trans.State.Strict ( StateT, runStateT )
import Lexer
import Control.Monad.State.Class
import Control.Monad.Writer.Class
import Control.Monad.Error.Class
import Data.Functor
import Control.Arrow
import Common

newtype P a = P (StateT AlexState (ExceptT () (Writer [ParseError])) a)
  deriving
    ( Functor, Applicative, Monad
    , MonadState AlexState
    , MonadWriter [ParseError]
    , MonadError ()
    )

liftAlex :: Alex a -> P a
liftAlex (Alex f) = do
  s <- get
  case f s of
    Left msg      -> error ("lexer panic: " ++ msg)
    Right (s', a) -> put s' $> a

report :: ParseError -> P ()
report = tell . (: [])

abort :: P a
abort = throwError ()

runP :: Params -> String -> P a -> (Maybe a, [ParseError])
runP p src (P m) =
  first (either (const Nothing) (Just . fst)) . runWriter . runExceptT $
    runStateT m (runAlexParams' p src)
