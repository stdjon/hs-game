module Runtime (startRuntime) where

import Runtime.Effect

import Effectful
import Effectful.Reader.Static (runReader)

--

startRuntime :: IO ()
startRuntime = runEff $ runCreateRuntimeE $ do
    rt <- createRuntime
    runReader rt $ runRuntimeE $ do
        actRuntime
        destroyRuntime
