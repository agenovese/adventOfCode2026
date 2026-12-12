module Day04Spec (spec) where

import Day04 (part1, solve)
import Test.Hspec

-- Each barcode from the puzzle text with the fewest instructions needed to reprint it.
barcodeExamples :: [(String, Int)]
barcodeExamples =
  [ ("rgbrgbrgbr", 3)
  , ("?rv",        2)
  , ("o??v???y",   5)
  , ("??bg?v??",   4)
  , ("??b?????",   1)
  , ("???",        1)
  ]

exampleList :: String
exampleList = unlines (map fst barcodeExamples)

spec :: Spec
spec = describe "Day 4" $ do
  describe "part 1: fewest instructions to reprint a barcode" $ do
    mapM_ checkBarcode barcodeExamples

    it "totals the instructions for every barcode in the list (16)" $
      part1 exampleList `shouldBe` Just 16

    it "rejects a barcode with an unknown character" $
      part1 "rgx" `shouldBe` Nothing

  it "solve: prints part 1 on the first line" $
    solve exampleList `shouldBe` ["Just 16"]
  where
    checkBarcode (barcode, expected) =
      it barcode $ part1 barcode `shouldBe` Just expected
