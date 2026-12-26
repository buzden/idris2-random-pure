module Control.Monad.ModifyGen.Interface

import Control.Monad.Error.Either
import Control.Monad.Maybe
import Control.Monad.Reader.Reader
import Control.Monad.RWS.CPS
import Control.Monad.State.State
import Control.Monad.Trans
import Control.Monad.Writer.CPS

import public System.Random.Pure
import public Control.Monad.Random.Interface

%default total


||| A monad transformer which allows to access underlying random generator.
public export
interface MonadRandom m => ModifyGen g m | m where
  getGen : m g
  putGen : g -> m ()
  withGen : (g -> (g, a)) -> m a


public export %inline
modifyGen : ModifyGen g m => (g -> g) -> m ()
modifyGen f = getGen >>= (putGen . f)


export
ModifyGen g m => ModifyGen g (EitherT e m) where
  getGen = lift getGen
  putGen = lift . putGen
  withGen = lift . withGen

export
ModifyGen g m => ModifyGen g (MaybeT m) where
  getGen = lift getGen
  putGen = lift . putGen
  withGen = lift . withGen

export
ModifyGen g m => ModifyGen g (ReaderT r m) where
  getGen = lift getGen
  putGen = lift . putGen
  withGen = lift . withGen

export
ModifyGen g m => ModifyGen g (RWST r w s m) where
  getGen = lift getGen
  putGen = lift . putGen
  withGen = lift . withGen

export
ModifyGen g m => ModifyGen g (StateT s m) where
  getGen = lift getGen
  putGen = lift . putGen
  withGen = lift . withGen

export
ModifyGen g m => ModifyGen g (WriterT s m) where
  getGen = lift getGen
  putGen = lift . putGen
  withGen = lift . withGen
