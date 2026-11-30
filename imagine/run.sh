set -e
alex scanner.x
mv scanner.hs Scanner.hs
ghc Scanner.hs
ghc parser.hs