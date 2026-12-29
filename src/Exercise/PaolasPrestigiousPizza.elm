module Exercise.PaolasPrestigiousPizza exposing
    ( ingredientsParserUsesSequence
    , pizzaParserUsesOtherParsers
    , priceParserUsesInt
    , priceParserUsesSymbol
    , priceTagParserUsesOtherParsers
    , ruleConfig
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
        , CustomRule priceTagParserUsesOtherParsers
            (Comment "elm.paolas-prestigious-pizza.price_tag_parser_use_other_parsers" Essential Dict.empty)
        , CustomRule ingredientsParserUsesSequence
            (Comment "elm.paolas-prestigious-pizza.ingredients_parser_use_sequence" Essential Dict.empty)
        , CustomRule pizzaParserUsesOtherParsers
            (Comment "elm.paolas-prestigious-pizza.pizza_parser_use_other_parsers" Essential Dict.empty)
        , CustomRule priceParserUsesSymbol
            (Comment "elm.paolas-prestigious-pizza.price_parser_use_symbol" Actionable Dict.empty)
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


priceTagParserUsesOtherParsers : Comment -> Rule
priceTagParserUsesOtherParsers =
    Analyzer.functionCalls
        { calledFrom = TopFunction "priceTagParser"
        , findExpressions =
            [ FromSameModule "wordParser"
            , FromSameModule "priceParser"
            ]
        , find = All
        }


ingredientsParserUsesSequence : Comment -> Rule
ingredientsParserUsesSequence =
    Analyzer.functionCalls
        { calledFrom = TopFunction "ingredientsParser"
        , findExpressions = [ FromExternalModule [ "Parser" ] "sequence" ]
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


priceParserUsesSymbol : Comment -> Rule
priceParserUsesSymbol =
    Analyzer.functionCalls
        { calledFrom = TopFunction "priceParser"
        , findExpressions = [ FromExternalModule [ "Parser" ] "symbol" ]
        , find = Some
        }
