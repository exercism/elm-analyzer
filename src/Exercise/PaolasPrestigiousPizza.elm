module Exercise.PaolasPrestigiousPizza exposing
    ( ingredientsParserUsesOneIngredientParser
    , menuParserUsesPizzaParser
    , oneIngredientParserUsesChompWhileGetChompedStringAndThen
    , pizzaParserUsesOtherParsers
    , priceParserUsesInt
    , priceParserUsesSymbol
    , ruleConfig
    , usesSequence
    , vegetarianParserUsesOneOf
    , vegetarianParserUsesSymbolOrKeyword
    , wordParserUsesChompWhileGetChompedStringMap
    )

import Analyzer exposing (CalledExpression(..), CalledFrom(..), Find(..))
import Comment exposing (Comment, CommentType(..))
import Dict
import Review.Rule exposing (Rule)
import RuleConfig exposing (AnalyzerRule(..), RuleConfig)


ruleConfig : RuleConfig
ruleConfig =
    { restrictToFiles = Just [ "src/PaolasPrestigiousPizza.elm" ]
    , rules =
        [ CustomRule priceParserUsesInt
            (Comment "elm.paolas-prestigious-pizza.price_parser_use_int" Essential Dict.empty)
        , CustomRule vegetarianParserUsesSymbolOrKeyword
            (Comment "elm.paolas-prestigious-pizza.vegetarian_parser_use_symbol_or_keyword" Essential Dict.empty)
        , CustomRule vegetarianParserUsesOneOf
            (Comment "elm.paolas-prestigious-pizza.vegetarian_parser_use_one_of" Essential Dict.empty)
        , CustomRule wordParserUsesChompWhileGetChompedStringMap
            (Comment "elm.paolas-prestigious-pizza.word_parser_use_chomp_while_get_chomped_string_map" Essential Dict.empty)
        , CustomRule ingredientsParserUsesOneIngredientParser
            (Comment "elm.paolas-prestigious-pizza.ingredients_parser_use_one_ingredient_parser" Essential Dict.empty)
        , CustomRule pizzaParserUsesOtherParsers
            (Comment "elm.paolas-prestigious-pizza.pizza_parser_use_other_parsers" Essential Dict.empty)
        , CustomRule menuParserUsesPizzaParser
            (Comment "elm.paolas-prestigious-pizza.menu_parser_use_pizza_parser" Essential Dict.empty)
        , CustomRule oneIngredientParserUsesChompWhileGetChompedStringAndThen
            (Comment "elm.paolas-prestigious-pizza.one_ingredient_parser_use_chomp_while_get_chomped_string_and_then" Essential Dict.empty)
        , CustomRule priceParserUsesSymbol
            (Comment "elm.paolas-prestigious-pizza.price_parser_use_symbol" Actionable Dict.empty)
        , CustomRule usesSequence
            (Comment "elm.paolas-prestigious-pizza.use_sequence" Informative Dict.empty)
        ]
    }


priceParserUsesInt : Comment -> Rule
priceParserUsesInt =
    Analyzer.functionCalls
        { calledFrom = TopFunction "priceParser"
        , findExpressions = [ FromExternalModule [ "Parser" ] "int" ]
        , find = Some
        }


vegetarianParserUsesSymbolOrKeyword : Comment -> Rule
vegetarianParserUsesSymbolOrKeyword =
    Analyzer.functionCalls
        { calledFrom = TopFunction "vegetarianParser"
        , findExpressions =
            [ FromExternalModule [ "Parser" ] "symbol"
            , FromExternalModule [ "Parser" ] "keyword"
            ]
        , find = Some
        }


vegetarianParserUsesOneOf : Comment -> Rule
vegetarianParserUsesOneOf =
    Analyzer.functionCalls
        { calledFrom = TopFunction "vegetarianParser"
        , findExpressions = [ FromExternalModule [ "Parser" ] "oneOf" ]
        , find = Some
        }


wordParserUsesChompWhileGetChompedStringMap : Comment -> Rule
wordParserUsesChompWhileGetChompedStringMap =
    Analyzer.functionCalls
        { calledFrom = TopFunction "wordParser"
        , findExpressions =
            [ FromExternalModule [ "Parser" ] "chompWhile"
            , FromExternalModule [ "Parser" ] "getChompedString"
            , FromExternalModule [ "Parser" ] "map"
            ]
        , find = All
        }


ingredientsParserUsesOneIngredientParser : Comment -> Rule
ingredientsParserUsesOneIngredientParser =
    Analyzer.functionCalls
        { calledFrom = TopFunction "ingredientsParser"
        , findExpressions = [ FromSameModule "oneIngredientParser" ]
        , find = Some
        }


pizzaParserUsesOtherParsers : Comment -> Rule
pizzaParserUsesOtherParsers =
    Analyzer.functionCalls
        { calledFrom = TopFunction "pizzaParser"
        , findExpressions =
            [ FromSameModule "wordParser"
            , FromSameModule "vegetarianParser"
            , FromSameModule "ingredientsParser"
            , FromSameModule "priceParser"
            ]
        , find = All
        }


menuParserUsesPizzaParser : Comment -> Rule
menuParserUsesPizzaParser =
    Analyzer.functionCalls
        { calledFrom = TopFunction "menuParser"
        , findExpressions = [ FromSameModule "pizzaParser" ]
        , find = Some
        }


oneIngredientParserUsesChompWhileGetChompedStringAndThen : Comment -> Rule
oneIngredientParserUsesChompWhileGetChompedStringAndThen =
    Analyzer.functionCalls
        { calledFrom = TopFunction "oneIngredientParser"
        , findExpressions =
            [ FromExternalModule [ "Parser" ] "chompWhile"
            , FromExternalModule [ "Parser" ] "getChompedString"
            , FromExternalModule [ "Parser" ] "andThen"
            ]
        , find = All
        }


priceParserUsesSymbol : Comment -> Rule
priceParserUsesSymbol =
    Analyzer.functionCalls
        { calledFrom = TopFunction "priceParser"
        , findExpressions = [ FromExternalModule [ "Parser" ] "symbol" ]
        , find = Some
        }


usesSequence : Comment -> Rule
usesSequence =
    Analyzer.functionCalls
        { calledFrom = Anywhere
        , findExpressions = [ FromExternalModule [ "Parser" ] "sequence" ]
        , find = Some
        }
