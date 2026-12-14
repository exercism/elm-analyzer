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
        , ingredientsParserDoesNotUseOneIngredientParser
        , pizzaParserDoesNotUseOtherParsers
        , menuParserDoesNotUsePizzaParser
        , oneIngredientParserDoesNotUseChompWhileGetChompedStringAndThen
        , priceParserDoesNotUseSymbol
        , doesNotUseSequence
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
    , ingredientsParser : String
    , oneIngredientParser : String
    , pizzaParser : String
    , menuParser : String
    , helpers : String
    }


toModule : Solution -> String
toModule solution =
    String.join "\n\n\n"
        [ """
module PaolasPrestigiousPizza exposing
    ( Pizza
    , ingredientsParser
    , menuParser
    , oneIngredientParser
    , pizzaParser
    , priceParser
    , vegetarianParser
    , wordParser
    )
"""
            ++ solution.imports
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
        , solution.ingredientsParser
        , solution.oneIngredientParser
        , solution.pizzaParser
        , solution.menuParser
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
    , ingredientsParser = """
ingredientsParser : Parser (List String)
ingredientsParser =
    sequenceParser "," oneIngredientParser
"""
    , oneIngredientParser = """
oneIngredientParser : Parser String
oneIngredientParser =
    Parser.chompWhile (\\c -> Char.isAlpha c || c == ' ')
        |> Parser.getChompedString
        |> Parser.andThen
            (\\str ->
                if String.isEmpty str then
                    Parser.problem "empty string"

                else
                    str |> String.trim |> String.toLower |> Parser.succeed
            )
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
    , menuParser = """
menuParser : Parser (List Pizza)
menuParser =
    sequenceParser "" pizzaParser |. Parser.end
"""
    , helpers = """
sequenceParser : String -> Parser a -> Parser (List a)
sequenceParser separator itemParser =
    Parser.sequence
        { start = ""
        , separator = separator
        , end = ""
        , spaces = Parser.spaces
        , item = itemParser
        , trailing = Parser.Optional
        }
"""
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
    test "should not report anything for a valid solution with exposed imports, keyword and inline sequences" <|
        \() ->
            TestHelper.expectNoErrorsForRules rules
                """
module PaolasPrestigiousPizza exposing (..)

import Parser exposing ((|.), (|=), Parser, Trailing(..), andThen, chompWhile, end, getChompedString, int, keyword, map, oneOf, problem, sequence, spaces, succeed, symbol)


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


ingredientsParser : Parser (List String)
ingredientsParser =
    sequence
        { start = ""
        , separator = ","
        , end = ""
        , spaces = spaces
        , item = oneIngredientParser
        , trailing = Forbidden
        }


oneIngredientParser : Parser String
oneIngredientParser =
    getChompedString (chompWhile (\\c -> Char.isAlpha c || c == ' '))
        |> andThen
            (\\str ->
                case String.trim str of
                    "" ->
                        problem "empty string"

                    trimmed ->
                        succeed (String.toLower trimmed)
            )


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


menuParser : Parser (List Pizza)
menuParser =
    sequence
        { start = ""
        , separator = ""
        , end = ""
        , spaces = spaces
        , item = pizzaParser
        , trailing = Optional
        }
        |. end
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


ingredientsParserDoesNotUseOneIngredientParser : Test
ingredientsParserDoesNotUseOneIngredientParser =
    let
        comment =
            Comment "elm.paolas-prestigious-pizza.ingredients_parser_use_one_ingredient_parser" Essential Dict.empty
    in
    test "ingredientsParser doesn't use oneIngredientParser" <|
        \() ->
            { exemplarSolution
                | ingredientsParser = """
ingredientsParser : Parser (List String)
ingredientsParser =
    sequenceParser "," wordParser
"""
            }
                |> expectErrorUnder PaolasPrestigiousPizza.ingredientsParserUsesOneIngredientParser comment "ingredientsParser"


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
        , test "inlining wordParser" <|
            \() ->
                { exemplarSolution
                    | pizzaParser = """
pizzaParser : Parser Pizza
pizzaParser =
    Parser.succeed Pizza
        |= Parser.map String.toLower (Parser.getChompedString (Parser.chompWhile Char.isAlpha))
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
                }
                    |> expectErrorUnder PaolasPrestigiousPizza.pizzaParserUsesOtherParsers comment "pizzaParser"
        ]


menuParserDoesNotUsePizzaParser : Test
menuParserDoesNotUsePizzaParser =
    let
        comment =
            Comment "elm.paolas-prestigious-pizza.menu_parser_use_pizza_parser" Essential Dict.empty
    in
    test "menuParser doesn't use pizzaParser" <|
        \() ->
            { exemplarSolution
                | menuParser = """
menuParser : Parser (List Pizza)
menuParser =
    sequenceParser ""
        (Parser.succeed Pizza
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
        )
        |. Parser.end
"""
            }
                |> expectErrorUnder PaolasPrestigiousPizza.menuParserUsesPizzaParser comment "menuParser"


oneIngredientParserDoesNotUseChompWhileGetChompedStringAndThen : Test
oneIngredientParserDoesNotUseChompWhileGetChompedStringAndThen =
    let
        comment =
            Comment "elm.paolas-prestigious-pizza.one_ingredient_parser_use_chomp_while_get_chomped_string_and_then" Essential Dict.empty
    in
    test "oneIngredientParser doesn't use andThen" <|
        \() ->
            { exemplarSolution
                | oneIngredientParser = """
oneIngredientParser : Parser String
oneIngredientParser =
    Parser.chompWhile (\\c -> Char.isAlpha c || c == ' ')
        |> Parser.getChompedString
        |> Parser.map (String.trim >> String.toLower)
"""
            }
                |> expectErrorUnder PaolasPrestigiousPizza.oneIngredientParserUsesChompWhileGetChompedStringAndThen comment "oneIngredientParser"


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


doesNotUseSequence : Test
doesNotUseSequence =
    let
        comment =
            Comment "elm.paolas-prestigious-pizza.use_sequence" Informative Dict.empty
    in
    test "doesn't use sequence anywhere" <|
        \() ->
            { exemplarSolution
                | helpers = """
sequenceParser : String -> Parser a -> Parser (List a)
sequenceParser separator itemParser =
    Parser.loop [] (sequenceHelp separator itemParser)


sequenceHelp : String -> Parser a -> List a -> Parser (Parser.Step (List a) (List a))
sequenceHelp separator itemParser items =
    Parser.oneOf
        [ Parser.succeed (\\item -> Parser.Loop (item :: items))
            |= itemParser
            |. Parser.spaces
            |. Parser.symbol separator
            |. Parser.spaces
        , Parser.succeed (Parser.Done (List.reverse items))
        ]
"""
            }
                |> toModule
                |> Review.Test.run (PaolasPrestigiousPizza.usesSequence comment)
                |> Review.Test.expectGlobalErrors [ TestHelper.createExpectedGlobalError comment ]
