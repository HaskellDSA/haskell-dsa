import Test.Hspec ( hspec, describe, it, shouldBe )
import ArrayDSA ( 
  findClosestNumber, 
  mergeAlternately, 
  maxProfit,
  summaryRanges 
  )

main :: IO ()
main = hspec $ do
  describe "findClosestNumber" $ do
    it "returns the closest number to zero" $ do
      findClosestNumber [-4, -2, 1, 4, 8] `shouldBe` 1
    it "prefers the larger value when distances tie" $ do
      findClosestNumber [-2, 2] `shouldBe` 2
    it "handles single-element lists" $ do
      findClosestNumber [5] `shouldBe` 5
    it "handles all negative numbers" $ do
      findClosestNumber [-10, -3, -5] `shouldBe` -3
    it "handles zero correctly" $ do
      findClosestNumber [0, -1, 1] `shouldBe` 0

  describe "mergeAlternately" $ do
    it "should return apbqcrs" $ do
      mergeAlternately "abc" "pqrs" `shouldBe` "apbqcrs"
    it "should return apbqrs" $ do
      mergeAlternately "ab" "pqrs" `shouldBe` "apbqrs"
    it "should return apbqcd" $ do
      mergeAlternately "abcd" "pq" `shouldBe` "apbqcd"

  describe "maxProfit" $ do
    it "returns 0 when array is empty" $ do
      maxProfit [] `shouldBe` 0
    it "returns 5" $ do
      maxProfit [7, 1, 5, 3, 6, 4] `shouldBe` 5
    it "returns 0 after multiple transactions" $ do
      maxProfit [7, 6, 4, 3, 1] `shouldBe` 0
    it "returns 0 after a single transaction" $ do
      maxProfit [1] `shouldBe` 0

  describe "summaryRanges" $ do
    it "returns an empty array" $ do
      summaryRanges [] `shouldBe` []
    it "returns 3 values" $ do
      summaryRanges [0, 1, 2, 4, 5, 7] `shouldBe` ["0->2", "4->5", "7"]
    it "returns 5 values" $ do
      summaryRanges [0, 2, 3, 4, 6, 8, 9] `shouldBe` ["0", "2->4", "6", "8->9"]
