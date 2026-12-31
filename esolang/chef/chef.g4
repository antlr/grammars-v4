/*
 BSD License, from grammars-v4 project, used as a template for this file's conventions.
 Copyright (c) 2025, grammars-v4 contributors.
 All rights reserved.
*/

// Grammar for the Chef esoteric programming language, designed by David
// Morgan-Mar (https://www.dangermouse.net/esoteric/chef.html). Chef programs
// are written to look like cooking recipes.

grammar chef;

program
    : recipe+ EOF
    ;

recipe
    : title comments ingredientsSection? cookingTimeLine? ovenTempLine? methodSection servesLine?
    ;

title
    : (WORD | NUMBER)+ DOT
    ;

// Free-form paragraph. Anything is allowed here except the tokens that would
// start the next recipe section; this intentionally models the spec's
// "free-form paragraph" comment section without needing to know every word
// a comment might contain.
comments
    : (~(INGREDIENTS_HEADER | METHOD_HEADER))*
    ;

ingredientsSection
    : INGREDIENTS_HEADER ingredientLine+
    ;

ingredientLine
    : NUMBER? measureType? measure? ingredientName
    ;

measureType
    : HEAPED
    | LEVEL
    ;

measure
    : dryMeasure
    | liquidMeasure
    | eitherMeasure
    ;

dryMeasure
    : KG
    | G
    | PINCHES
    | PINCH
    ;

liquidMeasure
    : ML
    | L
    | DASHES
    | DASH
    ;

eitherMeasure
    : CUPS
    | CUP
    | TEASPOONS
    | TEASPOON
    | TABLESPOONS
    | TABLESPOON
    ;

cookingTimeLine
    : COOKING_TIME NUMBER (HOURS | MINUTES) DOT?
    ;

ovenTempLine
    : PREHEAT_OVEN_TO NUMBER DEGREES_CELSIUS (LPAREN GAS_MARK NUMBER RPAREN)? DOT?
    ;

methodSection
    : METHOD_HEADER methodStatement+
    ;

methodStatement
    : takeStmt
    | putStmt
    | foldStmt
    | addDryStmt
    | addStmt
    | removeStmt
    | combineStmt
    | divideStmt
    | liquefyBowlStmt
    | liquefyStmt
    | stirMinutesStmt
    | stirIngredientStmt
    | mixStmt
    | cleanStmt
    | pourStmt
    | setAsideStmt
    | serveWithStmt
    | refrigerateStmt
    | loopStart
    | loopEnd
    ;

takeStmt
    : TAKE ingredientName FROM_REFRIGERATOR
    ;

putStmt
    : PUT ingredientName INTO bowlRef DOT
    ;

foldStmt
    : FOLD ingredientName INTO bowlRef DOT
    ;

addDryStmt
    : ADD THE? DRY_INGREDIENTS (TO bowlRef)? DOT
    ;

addStmt
    : ADD ingredientName (TO bowlRef)? DOT
    ;

removeStmt
    : REMOVE ingredientName (FROM bowlRef)? DOT
    ;

combineStmt
    : COMBINE ingredientName (INTO bowlRef)? DOT
    ;

divideStmt
    : DIVIDE ingredientName (INTO bowlRef)? DOT
    ;

liquefyStmt
    : LIQUEFY ingredientName DOT
    ;

liquefyBowlStmt
    : LIQUEFY CONTENTS_OF_THE bowlRefBare DOT
    ;

stirMinutesStmt
    : STIR bowlRef? FOR NUMBER MINUTES DOT
    ;

stirIngredientStmt
    : STIR ingredientName INTO bowlRef DOT
    ;

mixStmt
    : MIX bowlRef? WELL
    ;

cleanStmt
    : CLEAN bowlRef DOT
    ;

pourStmt
    : POUR CONTENTS_OF_THE bowlRefBare INTO dishRef DOT
    ;

setAsideStmt
    : SET_ASIDE
    ;

serveWithStmt
    : SERVE_WITH recipeName DOT
    ;

refrigerateStmt
    : REFRIGERATE (FOR NUMBER HOURS)? DOT
    ;

// "Verb the ingredient." -- marks the start of a loop. The leading "the" is
// optional in practice (real recipes omit it, e.g. "Melt white sugar.").
loopStart
    : WORD ingredientName DOT
    ;

// "Verb [the ingredient] until verbed." -- marks the end of a loop. The verb
// used here is not required to match the loop-start verb textually at the
// grammar level; see the Notes section of README.md.
loopEnd
    : WORD ingredientName? UNTIL WORD DOT
    ;

bowlRef
    : THE? ORDINAL? MIXING_BOWL
    ;

bowlRefBare
    : ORDINAL? MIXING_BOWL
    ;

dishRef
    : THE? ORDINAL? BAKING_DISH
    ;

ingredientName
    : THE? WORD+
    ;

recipeName
    : WORD+
    ;

servesLine
    : SERVES NUMBER DOT?
    ;

// -------------------- Lexer --------------------

INGREDIENTS_HEADER
    : 'Ingredients.'
    ;

METHOD_HEADER
    : 'Method.'
    ;

COOKING_TIME
    : 'Cooking time:'
    ;

PREHEAT_OVEN_TO
    : 'Pre-heat oven to'
    ;

DEGREES_CELSIUS
    : 'degrees Celsius'
    ;

GAS_MARK
    : 'gas mark'
    ;

SERVES
    : 'Serves'
    ;

TAKE
    : 'Take'
    ;

FROM_REFRIGERATOR
    : 'from refrigerator.'
    ;

PUT
    : 'Put'
    ;

FOLD
    : 'Fold'
    ;

ADD
    : 'Add'
    ;

REMOVE
    : 'Remove'
    ;

COMBINE
    : 'Combine'
    ;

DIVIDE
    : 'Divide'
    ;

DRY_INGREDIENTS
    : 'dry ingredients'
    ;

LIQUEFY
    : 'Liquefy'
    | 'Liquify'
    ;

CONTENTS_OF_THE
    : 'contents of the'
    ;

STIR
    : 'Stir'
    ;

MIX
    : 'Mix'
    ;

WELL
    : 'well.'
    ;

CLEAN
    : 'Clean'
    ;

POUR
    : 'Pour'
    ;

SET_ASIDE
    : 'Set aside.'
    ;

SERVE_WITH
    : 'Serve with'
    ;

REFRIGERATE
    : 'Refrigerate'
    ;

MIXING_BOWL
    : 'mixing bowl'
    ;

BAKING_DISH
    : 'baking dish'
    ;

INTO
    : 'into'
    ;

TO
    : 'to'
    ;

FROM
    : 'from'
    ;

FOR
    : 'for'
    ;

UNTIL
    : 'until'
    ;

THE
    : 'the'
    ;

MINUTES
    : 'minutes'
    | 'minute'
    ;

HOURS
    : 'hours'
    | 'hour'
    ;

HEAPED
    : 'heaped'
    ;

LEVEL
    : 'level'
    ;

KG
    : 'kg'
    ;

G
    : 'g'
    ;

PINCHES
    : 'pinches'
    ;

PINCH
    : 'pinch'
    ;

ML
    : 'ml'
    ;

L
    : 'l'
    ;

DASHES
    : 'dashes'
    ;

DASH
    : 'dash'
    ;

CUPS
    : 'cups'
    ;

CUP
    : 'cup'
    ;

TEASPOONS
    : 'teaspoons'
    ;

TEASPOON
    : 'teaspoon'
    ;

TABLESPOONS
    : 'tablespoons'
    ;

TABLESPOON
    : 'tablespoon'
    ;

ORDINAL
    : [0-9]+ ('st' | 'nd' | 'rd' | 'th')
    ;

NUMBER
    : [0-9]+
    ;

WORD
    : [A-Za-z]+ ('-' [A-Za-z]+)*
    ;

DOT
    : '.'
    ;

LPAREN
    : '('
    ;

RPAREN
    : ')'
    ;

EOL
    : [\r\n]+ -> skip
    ;

WS
    : [ \t]+ -> skip
    ;

// Catch-all for any other punctuation that may appear in the free-form
// comments paragraph (quotes, exclamation points, commas, etc).
OTHER
    : .
    ;
