import Test.Hspec
import Test.QuickCheck
import RomanNumbers (r2i, i2r)

-- A QuickCheck generator for natural number between 1 and 10000.
naturals :: Gen Int
naturals = choose (1, 10000)

main :: IO ()
main = hspec $ do
  describe "RomanNumbers" $ do
    describe "r2i" $ do

      it "should convert \"I\" to 1" $ do
        r2i "I" `shouldBe` (1::Int)

      -- Here go your own tests for r2i.

      -- These tests cover many regular cases and the edge case with ""
      it "should convert \"XIV\" to 16" $ do
        r2i "XIV" `shouldBe` (16::Int)

      it "should convert \"VVVVVIIIIIIII\" to 33" $ do
        r2i "VVVVVIIIIIIII" `shouldBe` (33::Int)
      
      it "should convert \"MIMXLD\" to 2561" $ do
        r2i "MIMXLD" `shouldBe` (2561::Int)

      it "should convert \"\" to 0" $ do
        r2i "" `shouldBe` (0::Int)
      
      it "should convert \"V\" to 5" $ do
        r2i "V" `shouldBe` (5 :: Int)

      it "should convert \"X\" to 10" $ do
        r2i "X" `shouldBe` (10 :: Int)
  
    describe "i2r" $ do

      -- These tests cover many regular cases and the edge case with 0
      it "should convert 1 to \"I\"" $ do
        i2r (1::Int) `shouldBe` "I"
      
      it "should convert 67 to \"LXVII\"" $ do
        i2r (67::Int) `shouldBe` "LXVII"

      it "should convert 666 to \"DCLXVI\"" $ do
        i2r (666::Int) `shouldBe` "DCLXVI"

      it "should convert 69 to \"LXVIIII\"" $ do
        i2r (69::Int) `shouldBe` "LXVIIII"
      
      it "should convert 42 to \"XXXXII\"" $ do
        i2r (42::Int) `shouldBe` "XXXXII"
      
      it "should convert 0 to \"\"" $ do
        i2r (0::Int) `shouldBe` ""

      -- Here go your own tests for i2r.
--
    describe "r2i . i2r" $ do

      it "(forall n : n in N : (r2i . i2r) n >= 1)" $ property $
        forAll naturals (\n -> (r2i . i2r) n >= (1::Int))

      -- Here go your own tests for r2i . i2r.

      -- This test is stronger
      it "(forall n : n in N : (r2i . i2r) n == n)" $ property $
        forAll naturals (\n -> (r2i . i2r) n == n)

