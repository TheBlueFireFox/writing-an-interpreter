module ParserSpec (spec) where

import Test.Hspec

import Ast qualified
import Data.Bifunctor (Bifunctor (bimap, first))
import Parser (parse)

spec :: Spec
spec = do
    testLetStatements
    testReturnStatements
    testIdentifierExpression
    testIntegerLitteralsExpression
    testBooleanExpression
    testStringExpressions
    testPrefixExpression
    testInfixExpression
    testOperandPrecedence
    testIfExpression
    testArrayLitteralExpression
    testFunctionLitteralExpression
    testCallExpression
    testHashLiteralExpression
    testIllegalToken

testIllegalToken :: SpecWith ()
testIllegalToken =
    describe "Illegal Token" $ do
        it "at the beginning" $ do
            let
                input = "@"
                expected = Left ["Illegal character -- @"]
            parse input `shouldBe` expected
        it "the middle of function" $ do
            let
                input = "fn() { @ }"
                expected = Left ["Illegal character -- @"]
            parse input `shouldBe` expected

testLetStatements :: SpecWith ()
testLetStatements =
    describe "TestLetStatements" $ it "only constantes and identifiers" $ do
        let
            input =
                "\
                \ let x = 5; \
                \ let y = true; \
                \ let foobar = y; \
                \"
            expected =
                Right . Ast.Program $
                    [ Ast.LetStatement (Ast.Identifier "x") $ Ast.IntegerExpr 5
                    , Ast.LetStatement (Ast.Identifier "y") $ Ast.BooleanExpr True
                    , Ast.LetStatement (Ast.Identifier "foobar") $ Ast.IdentExpr $ Ast.Identifier "y"
                    ]
        parse input `shouldBe` expected

testReturnStatements :: SpecWith ()
testReturnStatements =
    describe "TestReturnStatements" $ it "only constantes and identifiers" $ do
        let
            input =
                "\
                \return 5;\
                \return true;\
                \return y;\
                \"
            expected =
                (Right . Ast.Program)
                    [ Ast.ReturnStatement $ Ast.IntegerExpr 5
                    , Ast.ReturnStatement $ Ast.BooleanExpr True
                    , Ast.ReturnStatement $ Ast.IdentExpr $ Ast.Identifier "y"
                    ]
        parse input `shouldBe` expected

testIdentifierExpression :: SpecWith ()
testIdentifierExpression =
    describe "TestIdentifierExpression" $ do
        it "simple foobnar example" $ do
            let
                input = "foobar;"
                expected =
                    Right . Ast.Program $
                        [ Ast.ExpressionStatement . Ast.IdentExpr . Ast.Identifier $ "foobar"
                        ]
            parse input `shouldBe` expected
        it "simple foobnar example" $ do
            let
                input = "foobar;"
                expected =
                    Right . Ast.Program $
                        [ Ast.ExpressionStatement . Ast.IdentExpr . Ast.Identifier $ "foobar"
                        ]
            parse input `shouldBe` expected

testIntegerLitteralsExpression :: SpecWith ()
testIntegerLitteralsExpression =
    describe "TestIntegerLitteral" $ do
        it "simple number example" $ do
            let
                input = "5;"
                expected =
                    Right . Ast.Program $
                        [ Ast.ExpressionStatement $ Ast.IntegerExpr 5
                        ]
            parse input `shouldBe` expected
        it "more complex number example" $ do
            let
                input = "666;"
                expected =
                    Right . Ast.Program $
                        [ Ast.ExpressionStatement $ Ast.IntegerExpr 666
                        ]
            parse input `shouldBe` expected

testBooleanExpression :: SpecWith ()
testBooleanExpression =
    describe "TestBooleanExpression" $ do
        it "simple true" $ do
            let
                input = "true;"
                expected =
                    Right . Ast.Program $
                        [ Ast.ExpressionStatement $ Ast.BooleanExpr True
                        ]
            parse input `shouldBe` expected
        it "simple false" $ do
            let
                input = "false;"
                expected =
                    Right . Ast.Program $
                        [ Ast.ExpressionStatement $ Ast.BooleanExpr False
                        ]
            parse input `shouldBe` expected

testStringExpressions :: SpecWith ()
testStringExpressions =
    describe "TestStringExpressions" $ it "simple" $ do
        let
            input = "\"hello world\";"
            expected =
                Right . Ast.Program $
                    [ Ast.ExpressionStatement $ Ast.StrExpr "hello world"
                    ]
        parse input `shouldBe` expected

testPrefixExpression :: SpecWith ()
testPrefixExpression =
    describe "TextPrefixExpression" $ do
        it "prefix before integer with semicolon" $ do
            let
                expected =
                    [ Right . Ast.Program $ [Ast.ExpressionStatement x]
                    | x <-
                        [ Ast.PrefixExpr Ast.Not . Ast.IntegerExpr $ 5
                        , Ast.PrefixExpr Ast.Neg . Ast.IntegerExpr $ 5
                        ]
                    ]
                gotten =
                    [ parse "!5;"
                    , parse "-5;"
                    ]
            expected `shouldBe` gotten
        it "prefix before integer without semicolon" $ do
            let
                expected =
                    [ Right . Ast.Program $ [Ast.ExpressionStatement x]
                    | x <-
                        [ Ast.PrefixExpr Ast.Not . Ast.IntegerExpr $ 5
                        , Ast.PrefixExpr Ast.Neg . Ast.IntegerExpr $ 5
                        ]
                    ]
                gotten =
                    [ parse "!5"
                    , parse "-5"
                    ]
            expected `shouldBe` gotten
        it "prefix before ident" $ do
            let
                expected =
                    [ Right . Ast.Program $ [Ast.ExpressionStatement x]
                    | x <-
                        [ Ast.PrefixExpr Ast.Neg . Ast.IdentExpr . Ast.Identifier $ "foobar"
                        , Ast.PrefixExpr Ast.Not . Ast.IdentExpr . Ast.Identifier $ "foobar"
                        ]
                    ]
                gotten =
                    [ parse "-foobar;"
                    , parse "!foobar;"
                    ]
            expected `shouldBe` gotten

testInfixExpression :: SpecWith ()
testInfixExpression =
    describe "TextInfixExpression" $ do
        it "all operands with int" $ do
            let
                five = Ast.IntegerExpr 5
                expected =
                    [ Right . Ast.Program $ [Ast.ExpressionStatement (x five five)]
                    | x <-
                        [ Ast.InfixExpr Ast.Add
                        , Ast.InfixExpr Ast.Subtract
                        , Ast.InfixExpr Ast.Multiply
                        , Ast.InfixExpr Ast.Divide
                        , Ast.InfixExpr Ast.Greater
                        , Ast.InfixExpr Ast.Less
                        , Ast.InfixExpr Ast.Equals
                        , Ast.InfixExpr Ast.NotEquals
                        ]
                    ]
                gotten =
                    [ parse x
                    | x <-
                        [ "5 + 5;"
                        , "5 - 5;"
                        , "5 * 5;"
                        , "5 / 5;"
                        , "5 > 5;"
                        , "5 < 5;"
                        , "5 == 5;"
                        , "5 != 5;"
                        ]
                    ]
            expected `shouldBe` gotten
        it "boolean comparisions" $ do
            let
                expected =
                    [ Right . Ast.Program $ [Ast.ExpressionStatement x]
                    | x <-
                        [ Ast.InfixExpr Ast.Equals (Ast.BooleanExpr True) (Ast.BooleanExpr True)
                        , Ast.InfixExpr Ast.NotEquals (Ast.BooleanExpr True) (Ast.BooleanExpr False)
                        , Ast.InfixExpr Ast.NotEquals (Ast.BooleanExpr False) (Ast.BooleanExpr True)
                        , Ast.InfixExpr Ast.Equals (Ast.BooleanExpr False) (Ast.BooleanExpr False)
                        ]
                    ]
                gotten =
                    [ parse x
                    | x <-
                        [ "true == true"
                        , "true != false"
                        , "false != true"
                        , "false == false"
                        ]
                    ]
            expected `shouldBe` gotten

testOperandPrecedence :: SpecWith ()
testOperandPrecedence =
    describe "TestOperandPrecedence" $ it "test operand precedence" $ do
        let
            tests =
                [ ("-a * b", "((-a) * b)")
                , ("!-a", "(!(-a))")
                , ("a + b + c", "((a + b) + c)")
                , ("a + b - c", "((a + b) - c)")
                , ("a * b * c", "((a * b) * c)")
                , ("a * b / c", "((a * b) / c)")
                , ("a + b / c", "(a + (b / c))")
                , ("a + b * c + d / e - f", "(((a + (b * c)) + (d / e)) - f)")
                , ("3 + 4; -5 * 5", "(3 + 4)((-5) * 5)")
                , ("5 > 4 == 3 < 4", "((5 > 4) == (3 < 4))")
                , ("5 < 4 != 3 > 4", "((5 < 4) != (3 > 4))")
                , ("3 + 4 * 5 == 3 * 1 + 4 * 5", "((3 + (4 * 5)) == ((3 * 1) + (4 * 5)))")
                , ("true", "true")
                , ("false", "false")
                , ("3 > 5 == false", "((3 > 5) == false)")
                , ("3 < 5 == true", "((3 < 5) == true)")
                , ("1 + (2 + 3) + 4", "((1 + (2 + 3)) + 4)")
                , ("(5 + 5) * 2", "((5 + 5) * 2)")
                , ("2 / (5 + 5)", "(2 / (5 + 5))")
                , ("-(5 + 5)", "(-(5 + 5))")
                , ("!(true == true)", "(!(true == true))")
                , ("a + add(b * c) + d", "((a + add((b * c))) + d)")
                , ("add(a, b, 1, 2 * 3, 4 + 5, add(6, 7 * 8))", "add(a, b, 1, (2 * 3), (4 + 5), add(6, (7 * 8)))")
                , ("add(a + b + c * d / f + g)", "add((((a + b) + ((c * d) / f)) + g))")
                , ("a * [1, 2, 3, 4][b * c] * d", "((a * ([1, 2, 3, 4][(b * c)])) * d)")
                , ("add(a * b[2], b[1], 2 * [1, 2][1])", "add((a * (b[2])), (b[1]), (2 * ([1, 2][1])))")
                ]

        [Ast.dprint <$> (parse . fst) i | i <- tests] `shouldBe` [Right $ snd i | i <- tests]

testIfExpression :: SpecWith ()
testIfExpression =
    let
        ident = Ast.IdentExpr . Ast.Identifier
        blk x = Ast.Block [Ast.ExpressionStatement $ ident x]
        es = Ast.ExpressionStatement
     in
        describe "TestIfExpession" $ do
            it "test no else block" $ do
                let
                    input = "if (x < y) { x }"

                    expected =
                        Right . Ast.Program $
                            [ es $ Ast.IfExpr (Ast.InfixExpr Ast.Less (ident "x") (ident "y")) (blk "x") Nothing
                            ]

                parse input `shouldBe` expected

            it "test with else block" $ do
                let
                    input = "if (x < y) { x } else { y }"
                    expected =
                        Right . Ast.Program $
                            [ es $ Ast.IfExpr (Ast.InfixExpr Ast.Less (ident "x") (ident "y")) (blk "x") (Just (blk "y"))
                            ]

                parse input `shouldBe` expected

testArrayLitteralExpression :: SpecWith ()
testArrayLitteralExpression =
    describe "TestArrayLitterals" $ do
        it "arrayExpr" $ do
            let
                input = "[1, 2 * 2, 3 + 3]"
                es = Ast.ExpressionStatement
                int = Ast.IntegerExpr
                mul = Ast.InfixExpr Ast.Multiply
                add = Ast.InfixExpr Ast.Add
                expected =
                    Right . Ast.Program $
                        [es $ Ast.ArrExpr [int 1, mul (int 2) (int 2), add (int 3) (int 3)]]

            parse input `shouldBe` expected

        it "indexExpr" $ do
            let
                input = "myArray[1 + 1]"
                es = Ast.ExpressionStatement
                iden = Ast.IdentExpr . Ast.Identifier
                int = Ast.IntegerExpr
                add = Ast.InfixExpr Ast.Add
                expected =
                    Right . Ast.Program $
                        [es $ Ast.IndExpr (iden "myArray") (add (int 1) (int 1))]
            parse input `shouldBe` expected
        it "indexExpr2" $ do
            let
                input = "let myArray = [1, 2, 3]; myArray[0] + myArray[1] + myArray[2];"
                ls = Ast.LetStatement . Ast.Identifier
                es = Ast.ExpressionStatement
                iden = Ast.IdentExpr . Ast.Identifier
                int = Ast.IntegerExpr
                add = Ast.InfixExpr Ast.Add
                indx = Ast.IndExpr
                arr = Ast.ArrExpr
                expected =
                    Right . Ast.Program $
                        [ ls "myArray" (arr [int 1, int 2, int 3])
                        , es $ add (add (indx (iden "myArray") (int 0)) (indx (iden "myArray") (int 1))) (indx (iden "myArray") (int 2))
                        ]
            parse input `shouldBe` expected

testFunctionLitteralExpression :: SpecWith ()
testFunctionLitteralExpression =
    let
        blk inner = Ast.Block [Ast.ExpressionStatement inner]
        ident = Ast.Identifier
        identExpr = Ast.IdentExpr . Ast.Identifier
        es = Ast.ExpressionStatement
     in
        describe "TestFuntionLitterals" $ do
            it "simple function no params" $ do
                let
                    input = "fn() { 2; }"
                    expected =
                        Right . Ast.Program $
                            [ es $
                                Ast.FnExpr
                                    []
                                    (blk (Ast.IntegerExpr 2))
                            ]

                parse input `shouldBe` expected
            it "simple function no params no body" $ do
                let
                    input = "fn() { }"
                    expected =
                        Right . Ast.Program $
                            [ es $
                                Ast.FnExpr
                                    []
                                    (Ast.Block [])
                            ]
                parse input `shouldBe` expected
            it "simple function no params but whitespace" $ do
                let
                    input = "fn(  ) { 2; }"
                    expected =
                        Right . Ast.Program $
                            [ es $
                                Ast.FnExpr
                                    []
                                    (blk (Ast.IntegerExpr 2))
                            ]

                parse input `shouldBe` expected
            it "simple function with params no body" $ do
                let
                    input = "fn(x, y) { }"
                    expected =
                        Right . Ast.Program $
                            [ es $
                                Ast.FnExpr
                                    [ ident "x"
                                    , ident "y"
                                    ]
                                    (Ast.Block [])
                            ]
                parse input `shouldBe` expected
            it "simple function with params" $ do
                let
                    input = "fn(x, y) { x + y; }"
                    expected =
                        Right . Ast.Program $
                            [ es $
                                Ast.FnExpr
                                    [ ident "x"
                                    , ident "y"
                                    ]
                                    (blk (Ast.InfixExpr Ast.Add (identExpr "x") (identExpr "y")))
                            ]
                parse input `shouldBe` expected

testCallExpression :: SpecWith ()
testCallExpression =
    let
        ident = Ast.IdentExpr . Ast.Identifier
        int = Ast.IntegerExpr
        es = Ast.ExpressionStatement
     in
        describe "TestCallExpression" $ it "call expression" $ do
            let
                input = "add(1, 2 * 3, 4 + 5);"
                expected =
                    Right . Ast.Program $
                        [ es $
                            Ast.CallExpr
                                (ident "add")
                                [ int 1
                                , Ast.InfixExpr Ast.Multiply (int 2) (int 3)
                                , Ast.InfixExpr Ast.Add (int 4) (int 5)
                                ]
                        ]

            parse input `shouldBe` expected

testHashLiteralExpression :: SpecWith ()
testHashLiteralExpression =
    describe "TestHashLiteralExpression" $ do
        let
            str = Ast.StrExpr
            int = Ast.IntegerExpr
            ex = Ast.ExpressionStatement
        it "empty hash literal" $ do
            let
                input = "{}"
                expected =
                    Right . Ast.Program $
                        [ ex $ Ast.HashExpr mempty
                        ]
            parse input `shouldBe` expected
        it "parsing hash literals" $ do
            let
                input = "{\"one\": 1, \"two\": 2, \"three\": 3}"
                expected =
                    Right . Ast.Program $
                        [ ex
                            $ Ast.HashExpr
                            $ map (bimap str int) [("one", 1), ("two", 2), ("three", 3)]
                        ]
            parse input `shouldBe` expected
        it "parsing hash literals" $ do
            let
                input = "{\"one\": 0 + 1, \"two\": 10 - 8, \"three\": 15 / 5}"
                expected =
                    Right . Ast.Program $
                        [ ex
                            $ Ast.HashExpr
                            $ map
                                (first str)
                                [ ("one", Ast.InfixExpr Ast.Add (int 0) (int 1))
                                , ("two", Ast.InfixExpr Ast.Subtract (int 10) (int 8))
                                , ("three", Ast.InfixExpr Ast.Divide (int 15) (int 5))
                                ]
                        ]
            parse input `shouldBe` expected
