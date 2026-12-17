{-# LANGUAGE BlockArguments #-}
module Main (main) where

import App.Thread
import Control.Exception
import Control.Monad.Cont
import FRP.BearRiver
import Data.Functor.Identity
import Control.Monad.Reader
import Control.Concurrent.STM
import App.UI.LoadingScreen
import App.UI.GameScreen
import Control.Concurrent.Async
import Control.Monad
import Control.Concurrent
import GHC.Stack
import SpaceInvaders
import System.Random

data UIException = forall e. Exception e => UIException e

deriving instance Show UIException

instance Exception UIException where
  displayException (UIException e) = "Exception in UI thread: " ++ displayException e

data SimException = forall e. Exception e => SimException e

deriving instance Show SimException

instance Exception SimException where
  displayException (SimException e) = "Exception in simulation thread: " ++ displayException e

main :: HasCallStack => IO ()
main = withAppThread runGame

generaliseSF :: Monad m => SF Identity a b -> SF m a b
generaliseSF = morphSF (pure . runIdentity)

-- | Move between monads in an SF, while keeping time information.
morphSF :: (Monad m2, Monad m1) => (forall c. m1 c -> m2 c) -> SF m1 a b -> SF m2 a b
-- I think this would be as safe as morphS, but who knows
morphSF nat = morphS (mapReaderT nat)

runGame :: HasCallStack => AppThread -> IO ()
runGame th = evalContT do
  g <- newStdGen
  sfth <- ContT $ withSFThread id . generaliseSF $ arr (event mempty id) >>> multiRoundGame g >>> arr (, NoEvent)
  -- Wait for the first state from the SFThread
  s0 <- lift $ withLoadingScreen th (atomically $ takeSFThread sfth)
  bth <- ContT $ withGameUI th s0
  _ <- ContT . withAsync $ forever do
    atomically do
      b <- isBrickQueueEmpty bth
      check b
      takeSFThread sfth >>= sendBrickEvent bth
    -- Limit fps to about 30
    threadDelay 33_000 -- 33ms
  _ <- ContT . withAsync . forever $ atomically (takeBrickThread bth >>= sendSFThread sfth)

  firstExit <- lift $ race (atomically $ waitBrickThread bth) (atomically $ waitSFThread sfth)
  lift $ case firstExit of
    Left (Right ()) -> pure ()
    Left (Left e) -> throwIO (UIException e)
    Right (Just e) -> throwIO (SimException e)
    Right Nothing -> throwIO . SimException $ userError "Simulation SF terminated early"
