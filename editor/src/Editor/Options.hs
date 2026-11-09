module Editor.Options where

import Options.Applicative

data Options = Options {
    cfgpath :: FilePath,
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
            ( long "windowed"
                <> short 'w'
                <> help "Launch windowed (not maximized)"
            )
