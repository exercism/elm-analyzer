module Exercise.PaolasPrestigiousPizzaTest exposing (tests)

import Comment exposing (Comment, CommentType(..))
import Dict
import Exercise.PaolasPrestigiousPizza as PaolasPrestigiousPizza
import Expect exposing (Expectation)
import Review.Rule exposing (Rule)
import Review.Test
import RuleConfig
import Test exposing (Test, describe, test)
import TestHelper


tests : Test
tests =
    describe "PaolasPrestigiousPizzaTest"
        [ exemplar
        , otherValidSolution
        , priceParserDoesNotUseInt
        , vegetarianParserDoesNotUseSymbolOrKeyword
        , vegetarianParserDoesNotUseOneOf
        , wordParserDoesNotUseChompWhileGetChompedStringMap
        , priceTagParserDoesNotUseOtherParsers
        , ingredientsParserDoesNotUseSequence
        , pizzaParserDoesNotUseOtherParsers
        , priceParserDoesNotUseSymbol
        ]


rules : List Rule
rules =
    PaolasPrestigiousPizza.ruleConfig |> .rules |> List.map RuleConfig.analyzerRuleToRule



-- SOLUTION BUILDING


type alias Solution =
    { imports : String
    , priceParser : String
    , vegetarianParser : String
    , wordParser : String
    , priceTagParser : String
    , ingredientsParser : String
    , pizzaParser : String
    , helpers : String
    }


toModule : Solution -> String
toModule solution =
    String.join "\n\n\n"
        [ """
module PaolasPrestigiousPizza exposing
    ( Pizza
    , PriceTag
    , ingredientsParser
    , pizzaParser
    , priceParser
    , priceTagParser
    , vegetarianParser
    , wordParser
    )
"""
            ++ solution.imports
        , """
type alias PriceTag =
    { name : String
    , price : Int
    }
"""
        , """
type alias Pizza =
    { name : String
    , vegetarian : Bool
    , ingredients : List String
    , price : Int
    }
"""
        , solution.priceParser
        , solution.vegetarianParser
        , solution.wordParser
        , solution.priceTagParser
        , solution.ingredientsParser
        , solution.pizzaParser
        , solution.helpers
        ]


exemplarSolution : Solution
exemplarSolution =
    { imports = """
import Parser exposing ((|.), (|=), Parser)
"""
    , priceParser = """
priceParser : Parser Int
priceParser =
    Parser.int
        |. Parser.symbol "€"
"""
    , vegetarianParser = """
vegetarianParser : Parser Bool
vegetarianParser =
    Parser.oneOf
        [ Parser.succeed True |. Parser.symbol "(v)"
        , Parser.succeed False
        ]
"""
    , wordParser = """
wordParser : Parser String
wordParser =
    Parser.chompWhile Char.isAlpha
        |> Parser.getChompedString
        |> Parser.map String.toLower
"""
    , priceTagParser = """
priceTagParser : Parser PriceTag
priceTagParser =
    Parser.succeed PriceTag
        |= wordParser
        |. Parser.spaces
        |. Parser.symbol "-"
        |. Parser.spaces
        |= priceParser
"""
    , ingredientsParser = """
ingredientsParser : Parser (List String)
ingredientsParser =
    Parser.sequence
        { start = ""
        , separator = ","
        , end = ""
        , spaces = Parser.spaces
        , item = wordParser
        , trailing = Parser.Forbidden
        }
"""
    , pizzaParser = """
pizzaParser : Parser Pizza
pizzaParser =
    Parser.succeed Pizza
        |= wordParser
        |. Parser.spaces
        |= vegetarianParser
        |. Parser.spaces
        |. Parser.symbol ":"
        |. Parser.spaces
        |= ingredientsParser
        |. Parser.spaces
        |. Parser.symbol "-"
        |. Parser.spaces
        |= priceParser
"""
    , helpers = ""
    }


expectErrorUnder : (Comment -> Rule) -> Comment -> String -> Solution -> Expectation
expectErrorUnder rule comment functionName solution =
    let
        source =
            toModule solution
    in
    source
        |> Review.Test.run (rule comment)
        |> Review.Test.expectErrors [ expectedErrorAtDefinition comment functionName source ]


{-| The function name appears in several places (exposing list, type annotation, calls), so target its definition.
-}
expectedErrorAtDefinition : Comment -> String -> String -> Review.Test.ExpectedError
expectedErrorAtDefinition comment functionName source =
    let
        row =
            source
                |> String.lines
                |> List.indexedMap Tuple.pair
                |> List.filter (\( _, line ) -> String.startsWith (functionName ++ " ") line && not (String.contains ":" line))
                |> List.head
                |> Maybe.map (Tuple.first >> (+) 1)
                |> Maybe.withDefault 0
    in
    TestHelper.createExpectedErrorUnder comment functionName
        |> Review.Test.atExactly
            { start = { row = row, column = 1 }
            , end = { row = row, column = 1 + String.length functionName }
            }



-- TESTS


exemplar : Test
exemplar =
    test "should not report anything for the exemplar" <|
        \() ->
            TestHelper.expectNoErrorsForRules rules (toModule exemplarSolution)


otherValidSolution : Test
otherValidSolution =
    test "should not report anything for a valid solution with exposed imports, keyword and a sequence helper" <|
        \() ->
            TestHelper.expectNoErrorsForRules rules
                """
module PaolasPrestigiousPizza exposing (..)

import Parser exposing ((|.), (|=), Parser, Trailing(..), chompWhile, getChompedString, int, keyword, map, oneOf, sequence, spaces, succeed, symbol)


type alias PriceTag =
    { name : String
    , price : Int
    }


type alias Pizza =
    { name : String
    , vegetarian : Bool
    , ingredients : List String
    , price : Int
    }


priceParser : Parser Int
priceParser =
    int |. symbol "€"


vegetarianParser : Parser Bool
vegetarianParser =
    oneOf [ map (always True) (keyword "(v)"), succeed False ]


wordParser : Parser String
wordParser =
    map String.toLower (getChompedString (chompWhile Char.isAlpha))


priceTagParser : Parser PriceTag
priceTagParser =
    succeed PriceTag
        |= wordParser
        |. spaces
        |. symbol "-"
        |. spaces
        |= priceParser


ingredientsParser : Parser (List String)
ingredientsParser =
    commaSeparated wordParser


commaSeparated : Parser a -> Parser (List a)
commaSeparated item =
    sequence
        { start = ""
        , separator = ","
        , end = ""
        , spaces = spaces
        , item = item
        , trailing = Optional
        }


pizzaParser : Parser Pizza
pizzaParser =
    succeed Pizza
        |= wordParser
        |. spaces
        |= vegetarianParser
        |. spaces
        |. symbol ":"
        |. spaces
        |= ingredientsParser
        |. spaces
        |. symbol "-"
        |. spaces
        |= priceParser
"""


priceParserDoesNotUseInt : Test
priceParserDoesNotUseInt =
    let
        comment =
            Comment "elm.paolas-prestigious-pizza.price_parser_use_int" Essential Dict.empty
    in
    describe "priceParser doesn't use int"
        [ test "using chompWhile and String.toInt" <|
            \() ->
                { exemplarSolution
                    | priceParser = """
priceParser : Parser Int
priceParser =
    Parser.chompWhile Char.isDigit
        |> Parser.getChompedString
        |> Parser.andThen
            (\\digits ->
                case String.toInt digits of
                    Just price ->
                        Parser.succeed price

                    Nothing ->
                        Parser.problem "not a price"
            )
        |. Parser.symbol "€"
"""
                }
                    |> expectErrorUnder PaolasPrestigiousPizza.priceParserUsesInt comment "priceParser"
        , test "using number" <|
            \() ->
                { exemplarSolution
                    | priceParser = """
priceParser : Parser Int
priceParser =
    Parser.number
        { int = Just identity
        , hex = Nothing
        , octal = Nothing
        , binary = Nothing
        , float = Nothing
        }
        |. Parser.symbol "€"
"""
                }
                    |> expectErrorUnder PaolasPrestigiousPizza.priceParserUsesInt comment "priceParser"
        ]


vegetarianParserDoesNotUseSymbolOrKeyword : Test
vegetarianParserDoesNotUseSymbolOrKeyword =
    let
        comment =
            Comment "elm.paolas-prestigious-pizza.vegetarian_parser_use_symbol_or_keyword" Essential Dict.empty
    in
    describe "vegetarianParser doesn't use symbol or keyword"
        [ test "using token" <|
            \() ->
                { exemplarSolution
                    | vegetarianParser = """
vegetarianParser : Parser Bool
vegetarianParser =
    Parser.oneOf
        [ Parser.succeed True |. Parser.token "(v)"
        , Parser.succeed False
        ]
"""
                }
                    |> expectErrorUnder PaolasPrestigiousPizza.vegetarianParserUsesSymbolOrKeyword comment "vegetarianParser"
        , test "using chompWhile" <|
            \() ->
                { exemplarSolution
                    | vegetarianParser = """
vegetarianParser : Parser Bool
vegetarianParser =
    Parser.oneOf
        [ Parser.chompWhile (\\c -> c == '(' || c == 'v' || c == ')')
            |> Parser.getChompedString
            |> Parser.map (\\str -> str == "(v)")
        , Parser.succeed False
        ]
"""
                }
                    |> expectErrorUnder PaolasPrestigiousPizza.vegetarianParserUsesSymbolOrKeyword comment "vegetarianParser"
        ]


vegetarianParserDoesNotUseOneOf : Test
vegetarianParserDoesNotUseOneOf =
    let
        comment =
            Comment "elm.paolas-prestigious-pizza.vegetarian_parser_use_one_of" Essential Dict.empty
    in
    test "vegetarianParser doesn't use oneOf" <|
        \() ->
            { exemplarSolution
                | vegetarianParser = """
vegetarianParser : Parser Bool
vegetarianParser =
    Parser.chompWhile (\\c -> c == '(' || c == 'v' || c == ')')
        |> Parser.getChompedString
        |> Parser.andThen
            (\\str ->
                if str == "(v)" then
                    Parser.succeed True

                else if str == "" then
                    Parser.succeed False

                else
                    Parser.problem "not a vegetarian indicator"
            )
"""
            }
                |> expectErrorUnder PaolasPrestigiousPizza.vegetarianParserUsesOneOf comment "vegetarianParser"


wordParserDoesNotUseChompWhileGetChompedStringMap : Test
wordParserDoesNotUseChompWhileGetChompedStringMap =
    let
        comment =
            Comment "elm.paolas-prestigious-pizza.word_parser_use_chomp_while_get_chomped_string_map" Essential Dict.empty
    in
    describe "wordParser doesn't use chompWhile, getChompedString and map"
        [ test "using andThen instead of map" <|
            \() ->
                { exemplarSolution
                    | wordParser = """
wordParser : Parser String
wordParser =
    Parser.chompWhile Char.isAlpha
        |> Parser.getChompedString
        |> Parser.andThen (\\str -> Parser.succeed (String.toLower str))
"""
                }
                    |> expectErrorUnder PaolasPrestigiousPizza.wordParserUsesChompWhileGetChompedStringMap comment "wordParser"
        , test "using variable" <|
            \() ->
                { exemplarSolution
                    | wordParser = """
wordParser : Parser String
wordParser =
    Parser.oneOf
        [ Parser.variable
            { start = Char.isAlpha
            , inner = Char.isAlpha
            , reserved = Set.empty
            }
            |> Parser.map String.toLower
        , Parser.succeed ""
        ]
"""
                }
                    |> expectErrorUnder PaolasPrestigiousPizza.wordParserUsesChompWhileGetChompedStringMap comment "wordParser"
        ]


priceTagParserDoesNotUseOtherParsers : Test
priceTagParserDoesNotUseOtherParsers =
    let
        comment =
            Comment "elm.paolas-prestigious-pizza.price_tag_parser_use_other_parsers" Essential Dict.empty
    in
    describe "priceTagParser doesn't use wordParser and priceParser"
        [ test "inlining priceParser" <|
            \() ->
                { exemplarSolution
                    | priceTagParser = """
priceTagParser : Parser PriceTag
priceTagParser =
    Parser.succeed PriceTag
        |= wordParser
        |. Parser.spaces
        |. Parser.symbol "-"
        |. Parser.spaces
        |= Parser.int
        |. Parser.symbol "€"
"""
                }
                    |> expectErrorUnder PaolasPrestigiousPizza.priceTagParserUsesOtherParsers comment "priceTagParser"
        , test "inlining wordParser" <|
            \() ->
                { exemplarSolution
                    | priceTagParser = """
priceTagParser : Parser PriceTag
priceTagParser =
    Parser.succeed PriceTag
        |= Parser.map String.toLower (Parser.getChompedString (Parser.chompWhile Char.isAlpha))
        |. Parser.spaces
        |. Parser.symbol "-"
        |. Parser.spaces
        |= priceParser
"""
                }
                    |> expectErrorUnder PaolasPrestigiousPizza.priceTagParserUsesOtherParsers comment "priceTagParser"
        ]


ingredientsParserDoesNotUseSequence : Test
ingredientsParserDoesNotUseSequence =
    let
        comment =
            Comment "elm.paolas-prestigious-pizza.ingredients_parser_use_sequence" Essential Dict.empty
    in
    describe "ingredientsParser doesn't use sequence"
        [ test "using loop instead of sequence" <|
            \() ->
                { exemplarSolution
                    | ingredientsParser = """
ingredientsParser : Parser (List String)
ingredientsParser =
    Parser.loop [] ingredientsHelp
"""
                    , helpers = """
ingredientsHelp : List String -> Parser (Parser.Step (List String) (List String))
ingredientsHelp ingredients =
    Parser.oneOf
        [ Parser.succeed (\\ingredient -> Parser.Loop (ingredient :: ingredients))
            |= wordParser
            |. Parser.spaces
            |. Parser.symbol ","
            |. Parser.spaces
        , Parser.succeed (\\ingredient -> Parser.Done (List.reverse (ingredient :: ingredients)))
            |= wordParser
        ]
"""
                }
                    |> expectErrorUnder PaolasPrestigiousPizza.ingredientsParserUsesSequence comment "ingredientsParser"
        ]


pizzaParserDoesNotUseOtherParsers : Test
pizzaParserDoesNotUseOtherParsers =
    let
        comment =
            Comment "elm.paolas-prestigious-pizza.pizza_parser_use_other_parsers" Essential Dict.empty
    in
    describe "pizzaParser doesn't use wordParser, vegetarianParser, ingredientsParser and priceParser"
        [ test "inlining priceParser" <|
            \() ->
                { exemplarSolution
                    | pizzaParser = """
pizzaParser : Parser Pizza
pizzaParser =
    Parser.succeed Pizza
        |= wordParser
        |. Parser.spaces
        |= vegetarianParser
        |. Parser.spaces
        |. Parser.symbol ":"
        |. Parser.spaces
        |= ingredientsParser
        |. Parser.spaces
        |. Parser.symbol "-"
        |. Parser.spaces
        |= Parser.int
        |. Parser.symbol "€"
"""
                }
                    |> expectErrorUnder PaolasPrestigiousPizza.pizzaParserUsesOtherParsers comment "pizzaParser"
        , test "inlining vegetarianParser" <|
            \() ->
                { exemplarSolution
                    | pizzaParser = """
pizzaParser : Parser Pizza
pizzaParser =
    Parser.succeed Pizza
        |= wordParser
        |. Parser.spaces
        |= Parser.oneOf [ Parser.succeed True |. Parser.symbol "(v)", Parser.succeed False ]
        |. Parser.spaces
        |. Parser.symbol ":"
        |. Parser.spaces
        |= ingredientsParser
        |. Parser.spaces
        |. Parser.symbol "-"
        |. Parser.spaces
        |= priceParser
"""
                }
                    |> expectErrorUnder PaolasPrestigiousPizza.pizzaParserUsesOtherParsers comment "pizzaParser"
        ]


priceParserDoesNotUseSymbol : Test
priceParserDoesNotUseSymbol =
    let
        comment =
            Comment "elm.paolas-prestigious-pizza.price_parser_use_symbol" Actionable Dict.empty
    in
    test "priceParser uses keyword instead of symbol" <|
        \() ->
            { exemplarSolution
                | priceParser = """
priceParser : Parser Int
priceParser =
    Parser.int
        |. Parser.keyword "€"
"""
            }
                |> expectErrorUnder PaolasPrestigiousPizza.priceParserUsesSymbol comment "priceParser"
