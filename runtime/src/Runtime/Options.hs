module Runtime.Options where

import Options.Applicative

data Options = Options {
    cfgpath :: FilePath,
    tcpclient :: Bool,
    windowed :: Bool
}

options :: Parser Options
options =
    Options
        <$> option
            str
            ( long "cfgpath"
                <> short 'c'
                <> help "Path to configuration file"
                <> value "config.yaml"
            )
        <*> switch
            ( long "tcpclient"
                <> short 't'
                <> help "Start as a TCP client"
            )
        <*> switch
            ( long "windowed"
                <> short 'w'
                <> help "Launch windowed (not fullscreen)"
            )
