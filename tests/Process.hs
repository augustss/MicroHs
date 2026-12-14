module Process(main) where

import Control.Exception
import qualified System.Cmd as Cmd
import System.Directory
import System.Exit
import System.Process

main :: IO ()
main = do
  putStrLn "=== system & exit codes ==="
  print =<< system "exit 0"
  print =<< system "exit 1"
  print =<< system "exit 42"
  print =<< Cmd.system "exit 7"

  putStrLn "=== rawSystem ==="
  print =<< rawSystem "true" []
  print =<< rawSystem "false" []
  print =<< Cmd.rawSystem "sh" ["-c", "exit 13"]
  print =<< rawSystem "sh"
    [ "-c"
    , "test \"$1\" = \"a'b c\" && test \"$2\" = '$HOME * ; |' && test \"$3\" = \"\""
    , "_"
    , "a'b c"
    , "$HOME * ; |"
    , ""
    ]

  putStrLn "=== callProcess ==="
  callProcess "sh"
    [ "-c"
    , "test \"$1\" = 'hello world' && test \"$2\" = \"it's \\$100\""
    , "_"
    , "hello world"
    , "it's $100"
    ]
  putStrLn "callProcess ok"
  r <- try (callProcess "false" []) :: IO (Either SomeException ())
  putStrLn $ "callProcess fail=" ++ either (const "True") (const "False") r

  putStrLn "=== readProcess ==="
  print =<< readProcess "cat" [] "hello\nworld\n"
  print =<< readProcess "printf" ["<%s><%s><%s><%s>", "a b", "it's", "$HOME *", ""] ""
  print =<< readProcess "sh" ["-c", "printf '%s' \"$1\"", "_", "line1\nline2"] ""

  putStrLn "=== readProcessWithExitCode ==="
  print =<< readProcessWithExitCode "sh" ["-c", "cat; echo err-msg >&2", "_"] "in-data\n"
  print =<< readProcessWithExitCode "sh" ["-c", "echo out1; echo err1 >&2; exit 3"] ""
  print =<< readProcessWithExitCode "sh"
    [ "-c"
    , "printf 'out:%s' \"$1\"; printf 'err:%s' \"$2\" >&2; exit 5"
    , "_"
    , "a'b \"c\" $X"
    , "* ; & | > <"
    ] ""

  putStrLn "=== quoted command path ==="
  let script = "./proc test's.tmp"
  finally (do
    writeFile script $ unlines
      [ "#!/bin/sh"
      , "if [ \"$1\" = noisy ]; then"
      , "  printf 'cmd:%s:%s' \"$2\" \"$3\""
      , "  printf 'e:%s' \"$2\" >&2"
      , "  exit 2"
      , "fi"
      , "test \"$1\" = \"x y\" && test \"$2\" = \"a'b\""
      ]
    p <- getPermissions script
    setPermissions script (setOwnerExecutable True p)
    print =<< rawSystem script ["x y", "a'b"]
    callProcess script ["x y", "a'b"]
    print =<< readProcess script ["x y", "a'b"] ""
    print =<< readProcessWithExitCode script ["noisy", "x y", "a'b"] ""
    ) (removePathForcibly script)
