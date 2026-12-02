#!/bin/sh
exec ghc -e 'testPart1 >> testPart2' "./day$1.hs"
