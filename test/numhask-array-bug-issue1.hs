{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE TypeApplications #-}

module Main where

import NumHask.Array.Fixed qualified as F
import NumHask.Array.Shape qualified as S

main :: IO ()
main = print $ F.indexes (S.SNats @'[1]) (S.fins @'[3] [1]) (F.range @[2, 3])
