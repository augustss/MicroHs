module Directory(main) where

import Control.Exception
import System.Directory
import System.Environment(setEnv)

-- Print whether the action raised an IOException.
check :: String -> IO () -> IO ()
check msg act = do
  r <- try act
  putStrLn $ msg ++ ": " ++ either (\ (e :: IOException) -> "error") (const "ok") r

-- Everything goes under dirtest.tmp (ignored by git), which is removed
-- at the start, so a rerun starts from a clean slate.
main :: IO ()
main = do
  removePathForcibly "dirtest.tmp"
  createDirectoryIfMissing True "dirtest.tmp/sub"
  writeFile "dirtest.tmp/f1" "hello"
  writeFile "dirtest.tmp/f2" "one"
  check "renameFile" $ renameFile "dirtest.tmp/f1" "dirtest.tmp/f2"
  putStrLn =<< readFile "dirtest.tmp/f2"
  check "renamePath" $ renamePath "dirtest.tmp/f2" "dirtest.tmp/f3"
  check "renameDirectory" $ renameDirectory "dirtest.tmp/sub" "dirtest.tmp/sub2"
  doesDirectoryExist "dirtest.tmp/sub" >>= print
  doesDirectoryExist "dirtest.tmp/sub2" >>= print
  doesPathExist "dirtest.tmp/f3" >>= print
  doesPathExist "dirtest.tmp/sub2" >>= print
  doesPathExist "dirtest.tmp/nope" >>= print
  same <- (==) <$> canonicalizePath "dirtest.tmp/f3" <*> makeAbsolute "dirtest.tmp/f3"
  print same
  makeRelativeToCurrentDirectory "dirtest.tmp/f3" >>= putStrLn
  ap <- makeAbsolute "dirtest.tmp/f3"
  makeRelativeToCurrentDirectory ap >>= putStrLn
  findFile ["dirtest.tmp", "nosuchdir"] "f3" >>= print
  findFile ["nosuchdir"] "f3" >>= print
  findFiles ["dirtest.tmp"] "f3" >>= print
  writeFile "dirtest.tmp/g" ""
  findFileWith (\ p -> return (last p == 'g')) ["dirtest.tmp"] "g" >>= print
  writeFile "dirtest.tmp/exe.exe" ""
  getPermissions "dirtest.tmp/exe.exe" >>= setPermissions "dirtest.tmp/exe.exe" . setOwnerExecutable True
  setEnv "PATH" "dirtest.tmp"
  findExecutable "exe.exe" >>= print
  findExecutable "nope" >>= print
  getSearchPath >>= print
  e <- exeExtension
  putStrLn $ "exeExtension: " ++ (if e == "exe" || e == "" then "ok" else "bad")
  check "removeDirectory nonempty" $ removeDirectory "dirtest.tmp"
  check "removeDirectoryRecursive" $ removeDirectoryRecursive "dirtest.tmp"
  doesPathExist "dirtest.tmp" >>= print
  check "removePathForcibly missing" $ removePathForcibly "dirtest.tmp"
  createDirectoryIfMissing True "dirtest.tmp/a/b"
  writeFile "dirtest.tmp/a/b/f" "x"
  check "removePathForcibly" $ removePathForcibly "dirtest.tmp"
  doesPathExist "dirtest.tmp" >>= print
