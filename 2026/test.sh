#!/bin/sh
ghc -e test day$1.hs
ghc -e testReal day$1.hs
