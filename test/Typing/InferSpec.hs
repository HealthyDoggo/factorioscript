module Typing.InferSpec where

import Test.Hspec
import Typing.Infer
import Typing.Types
import AST
import Helpers

getInferType :: TypeEnv -> Expr -> Either TypeError Type
getInferType env expr = runInfer (snd <$> infer env expr)
-- <$> here makes it a functor, which means the Either is kept and only Right is operated on




spec :: Spec
spec = do
    describe "infer" $ do -- inferGroup and Def covered in cases
        context "with a variable" $ do
            it "throws UnboundVariable properly" $
                -- a (no prior definition) => UnboundVariable
                getInferType emptyEnv (Var "a") `shouldBe` Left (UnboundVariable "a") 
            it "passes through a type properly" $
                -- a defined to Bool; a => bool
                getInferType (extend emptyEnv ("a", Forall [] TBool)) (Var "a") `shouldBe` Right TBool
        context "with a literal" $ do
            it "'infers' literals correctly" $
                -- 5 => Int
                getInferType emptyEnv (int 5) `shouldBe` Right TInt
        context "with a unary op" $ do
            it "doesn't accept invalid inputs" $
                -- not 5 => Mismatch
                getInferType emptyEnv (UnOp Not (int 5)) `shouldSatisfy` isMismatch
            it "passes through valid inputs" $
                -- neg 5 => int
                getInferType emptyEnv (UnOp Neg (int 5)) `shouldBe` Right TInt
        context "with a binary op" $ do
            context "with an Arith" $ do
                it "doesn't accept bools" $ do
                    -- 5 + False
                    getInferType emptyEnv (BinOp Add (int 5) (bool False)) `shouldSatisfy` isMismatch
                    -- False + False
                    getInferType emptyEnv (BinOp Add (bool False) (bool False)) `shouldSatisfy` isMismatch
                it "accepts integers" $ do
                    -- 2 + 2
                    getInferType emptyEnv (BinOp Add (int 2) (int 2)) `shouldBe` Right TInt
            context "with a Compare" $ do
                it "doesn't accept bools" $ do
                    -- 5 == False
                    getInferType emptyEnv (BinOp Equal (int 5) (bool False)) `shouldSatisfy` isMismatch
                    -- False > False
                    getInferType emptyEnv (BinOp Greater (bool False) (bool False)) `shouldSatisfy` isMismatch
                it "accepts integers" $ do
                    -- 2 + 2
                    getInferType emptyEnv (BinOp Equal (int 2) (int 2)) `shouldBe` Right TBool
            context "with a BLogic" $ do
                it "doesn't accept ints" $
                    -- 3 or 2
                    getInferType emptyEnv (BinOp Or (int 3) (int 2)) `shouldSatisfy` isMismatch
                it "accepts booleans" $
                    -- True and False
                    getInferType emptyEnv (BinOp And (bool True) (bool False)) `shouldBe` Right TBool
            context "with a repeated variable" $ do
                it "doesn't allow a variable used as bool and int" $
                    -- a + (if a then 1 else 2)
                    getInferType (extend emptyEnv ("a", Forall [] (tv "a"))) (BinOp Add (Var "a") (If (Var "a") (int 1) (int 2))) `shouldSatisfy` isMismatch
                it "correctly infers a variable used as an int twice" $
                    -- a + a
                    getInferType (extend emptyEnv ("a", Forall [] (tv "a"))) (BinOp Add (Var "a") (Var "a")) `shouldBe` Right TInt
        context "with an application" $ do
            it "gives the result type of a function on valid app" $
                -- f: Int -> Bool; f 5 => Bool
                getInferType (extend emptyEnv ("f", Forall [] (TInt `TArr` TBool))) (App (Var "f") (int 5)) `shouldBe` Right TBool
            it "rejects an invalid argument type" $
                -- f: Int -> Bool; f True => Mismatch
                getInferType (extend emptyEnv ("f", Forall [] (TInt `TArr` TBool))) (App (Var "f") (bool True)) `shouldSatisfy` isMismatch
            it "rejects applying a non-function" $
                -- f: Int; f True => Mismatch
                getInferType (extend emptyEnv ("f", Forall [] TInt)) (App (Var "f") (bool True)) `shouldSatisfy` isMismatch
            it "rejects an unbound function" $
                -- f 5 => UnboundVariable
                getInferType emptyEnv (App (Var "f") (int 5)) `shouldBe` Left (UnboundVariable "f")
            it "handles several arguments" $ do
                -- f: Int -> Bool -> Bool; f 5 False => Bool
                let f = ("f", Forall [] (TInt `TArr` (TBool `TArr` TBool)))
                getInferType (extend emptyEnv f) (app (Var "f") [(int 5), (bool False)]) `shouldBe` Right TBool
            it "handles partial application" $ do
                -- f: Int -> Bool -> Bool; f 5 => Bool -> Bool
                let f = ("f", Forall [] (TInt `TArr` (TBool `TArr` TBool)))
                getInferType (extend emptyEnv f) (app (Var "f") [(int 5)]) `shouldBe` Right (TBool `TArr` TBool)
            it "properly instantiates polymorphic functions each use" $ do
                -- f: forall a. a -> a; if (f True) (f 5) (f 4) compiles as TInt
                let f = ("f", Forall [TV "a"] (tv "a" `TArr` tv "a"))
                getInferType  (extend emptyEnv f) (If (app (Var "f") [(bool True)]) (app (Var "f") [(int 5)]) (app (Var "f") [(int 4)])) `shouldBe` Right TInt
        context "with an if stmt" $ do
            it "accepts valid types" $
                pending
            it "rejects non-bool condition" $
                pending
            it "rejects mismatched branches" $
                pending
            it "handles invalid use of shared vars" $
                pending
        context "with a let binding" $ do
            it "produces correct parameter order" $
                pending
            it "can be used in body of binding" $
                pending
            it "rejects infinite types" $
                pending
            it "correctly infers recursive types" $
                pending
            it "allows for generalised use with different types" $
                pending
            it "does not over-generalise" $
                pending
            it "sees learnings from outer variables" $
                pending
    describe "instantiate" $ do
        it "" $
            pending
    describe "unify" $ do
        it "" $
            pending
    describe "generalise" $ do
        it "" $
            pending