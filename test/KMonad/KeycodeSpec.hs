module KMonad.KeycodeSpec (spec) where

import KMonad.Args.Parser (parseTokens)
import KMonad.Args.Types (DefButton(..), DefSrc(..), KExpr(..))
import KMonad.Keyboard.Keycode
import KMonad.Util.MultiMap as Q
import KMonad.Prelude
import KMonad.Util
import RIO.List (sort)

import qualified KMonad.Keyboard.IO.Mac.Types as Mac (kcMapRaw)
import qualified KMonad.Keyboard.IO.Windows.Types as Win (winCodeKeyCodeMapping)

import Test.Hspec

spec :: Spec
spec = do

  it "No duplicate keycode names" $
    duplicatesWith snd (keyNames ^.. Q.itemed) `shouldBe` []

  it "parses every keycode alias before a closing delimiter" $
    forM_ (keyNames ^.. Q.itemed) $ \(code, name) ->
      parseTokens ("(defsrc (press-only " <> name <> "))")
        `shouldBe` Right [KDefSrc (DefSrc Nothing [KPressOnly code])]

  describe "MacOS keycodes" $ checkOsMapping Mac.kcMapRaw
  describe "Windows keycodes" $ checkOsMapping Win.winCodeKeyCodeMapping

checkOsMapping :: (Show a, Ord a) => [(a, Keycode)] -> Spec
checkOsMapping m = do
  -- To check for typos, ...
  let difference = filter (uncurry (/=)) $ zip <*> sort $ m
  let m' = fst <$> difference
  let sortedM' = snd <$> difference
  it "Raw list is sorted" $
    m' `shouldBe` sortedM' -- Only shows unsorted indexes when failing
