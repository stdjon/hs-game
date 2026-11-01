{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE TypeOperators #-}

module Runtime (startRuntime) where

import Effectful
import Effectful.Reader.Static

data Runtime = Runtime {
    rtString1 :: String,
    rtString2 :: String
}

createRuntime :: Eff es Runtime
createRuntime =
    return $ Runtime "1" "2"

actRuntime :: (IOE :> es, Reader Runtime :> es) => Eff es () -- (Reader Runtime Identity ())
actRuntime = do
    rt <- ask
    liftIO $ putStrLn $ show (rtString1 rt) <> show (rtString2 rt)

--

startRuntime :: IO ()
startRuntime = runEff $ do
    rt <- createRuntime
    runReader rt actRuntime
