module Control.Monad.ModifyGen.WithGen

import Data.Ref

import Control.Monad.Error.Interface
import public Control.Monad.Identity
import public Control.Monad.Random.Interface
import public Control.Monad.ModifyGen.Interface
import Control.Monad.Reader.Interface
import Control.Monad.State
import Control.Monad.Writer.Interface

import System.Random.Pure
import System.Random.Pure.StdGen

%default total

--- Transformer ---

public export
data WithGenT : Type -> (Type -> Type) -> Type -> Type where
  MkWithGenT : (toStateT : StateT g m a) -> WithGenT g m a


toStateT : WithGenT g m a -> StateT g m a
toStateT (MkWithGenT s) = s


public export %inline
runWithGenT : RandomGen g => g -> WithGenT g m a -> m (g, a)
runWithGenT g = runStateT g . toStateT

public export %inline
execWithGenT : RandomGen g => Functor m => g -> WithGenT g m a -> m g
execWithGenT g = execStateT g . toStateT

public export %inline
evalWithGenT : RandomGen g => Functor m => g -> WithGenT g m a -> m a
evalWithGenT g = evalStateT g . toStateT

--- Special runners ---

-- Runs on freshly initialised random seed each time
public export %inline
evalWithGenIO : HasIO io => WithGenT StdGen io a -> io a
evalWithGenIO r = evalWithGenT !initStdGen r

public export %inline
evalWithGenRef : RandomGen g => Monad m => Ref m r => r g -> WithGenT g m a -> m a
evalWithGenRef ref rand = do
  (g', x) <- runWithGenT !(readRef ref) rand
  writeRef ref g' $> x

--- Standard implementations ---

public export %inline
Functor m => Functor (WithGenT g m) where
  map f = MkWithGenT . map f . toStateT

public export %inline
Monad m => Applicative (WithGenT g m) where
  pure = MkWithGenT . pure
  f <*> x = MkWithGenT $ toStateT f <*> toStateT x

public export %inline
Alternative m => Monad m => Alternative (WithGenT g m) where
  empty = MkWithGenT empty
  x <|> y = MkWithGenT $ toStateT x <|> toStateT y

public export %inline
Monad m => Monad (WithGenT g m) where
  x >>= f = MkWithGenT $ toStateT x >>= toStateT . f

public export %inline
MonadTrans (WithGenT g) where
  lift x = MkWithGenT $ lift x

public export %inline
HasIO m => HasIO (WithGenT g m) where
  liftIO x = MkWithGenT $ liftIO x

public export %inline
MonadReader r m => MonadReader r (WithGenT g m) where
  ask = lift ask
  local f (MkWithGenT x) = MkWithGenT $ local f x

public export %inline
MonadWriter w m => MonadWriter w (WithGenT g m) where
  tell = lift . tell
  pass (MkWithGenT x) = MkWithGenT $ pass x
  listen (MkWithGenT x) = MkWithGenT $ listen x

public export %inline
MonadState s m => MonadState s (WithGenT g m) where
  put = lift . put
  get = lift get

public export %inline
MonadError e m => MonadError e (WithGenT g m) where
  throwError = lift . throwError
  catchError (MkWithGenT x) h = MkWithGenT $ catchError x $ toStateT . h


export
RandomGen g => Monad m => MonadRandom (WithGenT g m) where
  getRandom = MkWithGenT random'
  getRandomR bounds = MkWithGenT $ randomR' bounds
  independent subR = MkWithGenT $ do
    (g', g'') <- split <$> get
    put g'' *> toStateT subR <* put g'


export
RandomGen g => Monad m => ModifyGen g (WithGenT g m) where
  getGen = MkWithGenT get
  putGen = MkWithGenT . put
  withGen = MkWithGenT . state

--- Simple monad ---

public export
WithGen : Type -> Type -> Type
WithGen g = WithGenT g Identity

public export %inline
runWithGen : RandomGen g => g -> WithGen g a -> (g, a)
runWithGen g = runState g . toStateT

public export %inline
execWithGen : RandomGen g => g -> WithGen g a -> g
execWithGen g = execState g . toStateT

public export %inline
evalWithGen : RandomGen g => g -> WithGen g a -> a
evalWithGen g = evalState g . toStateT
