{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}

module Numeric.Units.SI.Internal.Ternary where

import Language.Haskell.TH.Quote
import Language.Haskell.TH.Syntax
import Data.Proxy

data Ternary where
  TBot :: Ternary
  TZ :: Ternary -> Ternary
  T1 :: Ternary -> Ternary
  TJ :: Ternary -> Ternary deriving Show

data STernary (t :: Ternary) where
  STBot :: STernary TBot
  STZ   :: STernary t -> STernary (TZ t)
  ST1   :: STernary t -> STernary (T1 t)
  STJ   :: STernary t -> STernary (TJ t)

class KnownTernary (t :: Ternary) where
  ternarySing :: STernary t

instance KnownTernary TBot where
  {-# INLINE ternarySing #-}
  ternarySing = STBot

instance KnownTernary t => KnownTernary (TZ t) where
  {-# INLINE ternarySing #-}
  ternarySing = STZ ternarySing

instance KnownTernary t => KnownTernary (T1 t) where
  {-# INLINE ternarySing #-}
  ternarySing = ST1 ternarySing

instance KnownTernary t => KnownTernary (TJ t) where
  {-# INLINE ternarySing #-}
  ternarySing = STJ ternarySing

fromTernary :: forall (t :: Ternary). KnownTernary t => Proxy t -> Int
fromTernary _ = toInt $ ternarySing @t

{-# INLINE toInt #-}
toInt :: forall (t :: Ternary). STernary t -> Int
toInt = go 0 1
  where
    go :: forall (t :: Ternary). Int -> Int -> STernary t -> Int
    go !res !base s = case s of
      STBot -> res
      STZ rest -> go res (base*3) rest
      ST1 rest -> go (res + base) (base*3) rest
      STJ rest -> go (res - base) (base*3) rest

ternary :: QuasiQuoter
ternary = QuasiQuoter {
    quoteDec  = error errorMessage
  , quoteExp  = error errorMessage
  , quotePat  = error errorMessage
  , quoteType = convertToTernary }
  where
    errorMessage :: String
    errorMessage = "ternary QuasiQuoter can be used only in type context"


convertToTernary :: String -> Q Type
convertToTernary str = do
    let converted = buildTernaryTH (PromotedT 'TBot) . toTernary TBot . read $ str
    return converted

toTernary :: Ternary -> Int -> Ternary
toTernary res 0 = res
toTernary res num
    | num `mod` 3 ==  2 = toTernary (TJ res) $! (num + 1) `div` 3
    | num `mod` 3 ==  1 = toTernary (T1 res) $! (num + 1) `div` 3
    | otherwise = toTernary (TZ res) $! (num + 1) `div` 3

buildTernaryTH :: Type -> Ternary -> Type
buildTernaryTH res TBot = res
buildTernaryTH res (TJ rest) = buildTernaryTH (AppT (PromotedT 'TJ) res) rest
buildTernaryTH res (T1 rest) = buildTernaryTH (AppT (PromotedT 'T1) res) rest
buildTernaryTH res (TZ rest) = buildTernaryTH (AppT (PromotedT 'TZ) res) rest