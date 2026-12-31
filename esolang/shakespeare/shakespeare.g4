/*
 [The "BSD licence"]
 Copyright (c) 2026 Tom Everett
 All rights reserved.

 Redistribution and use in source and binary forms, with or without
 modification, are permitted provided that the following conditions
 are met:
 1. Redistributions of source code must retain the above copyright
    notice, this list of conditions and the following disclaimer.
 2. Redistributions in binary form must reproduce the above copyright
    notice, this list of conditions and the following disclaimer in the
    documentation and/or other materials provided with the distribution.
 3. The name of the author may not be used to endorse or promote products
    derived from this software without specific prior written permission.

 THIS SOFTWARE IS PROVIDED BY THE AUTHOR ``AS IS'' AND ANY EXPRESS OR
 IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE IMPLIED WARRANTIES
 OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE ARE DISCLAIMED.
 IN NO EVENT SHALL THE AUTHOR BE LIABLE FOR ANY DIRECT, INDIRECT,
 INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING, BUT
 NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES; LOSS OF USE,
 DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND ON ANY
 THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT
 (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE OF
 THIS SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.
*/

// $antlr-format alignTrailingComments true, columnLimit 150, minEmptyLines 1, maxEmptyLinesToKeep 1, reflowComments false, useTab false
// $antlr-format allowShortRulesOnASingleLine false, allowShortBlocksOnASingleLine true, alignSemicolons hanging, alignColons hanging

// A grammar for the Shakespeare Programming Language (SPL), an esoteric
// language whose programs read as Shakespearean stage plays. See the
// README.md in this directory for scope notes: this grammar models the
// language's sentence STRUCTURE faithfully, with a representative (not
// exhaustive) subset of the large fixed noun/adjective/character vocabulary.

grammar shakespeare;

play
    : title PERIOD_OR_BANG dramatisPersonae act+ EOF
    ;

title
    : freeText
    ;

dramatisPersonae
    : dramatisPersona+
    ;

dramatisPersona
    : characterName COMMA freeText PERIOD_OR_BANG
    ;

act
    : ACT romanNumeral COLON freeText PERIOD_OR_BANG scene+
    ;

scene
    : SCENE romanNumeral COLON freeText PERIOD_OR_BANG event+
    ;

event
    : line
    | entrance
    | exit_
    | exeunt
    ;

line
    : characterName COLON sentence+
    ;

entrance
    : LBRACKET ENTER characterList RBRACKET
    ;

exit_
    : LBRACKET EXIT characterName RBRACKET
    ;

exeunt
    : LBRACKET EXEUNT characterList? RBRACKET
    ;

characterList
    : characterName ((COMMA characterName)* AND characterName)?
    ;

sentence
    : condition? (question | assignment | gotoStatement | output | input | push | pop)
    ;

condition
    : IF SO COMMA
    | IF NOT_ COMMA
    ;

question
    : be value comparative value QUESTION
    ;

assignment
    : secondPerson be? (AS (POSITIVE_ADJ | NEUTRAL_ADJ | NEGATIVE_ADJ) AS)? value PERIOD_OR_BANG
    ;

gotoStatement
    : letUs properTo SCENE romanNumeral PERIOD_OR_BANG
    ;

letUs
    : LET US
    | WE SHALL
    | WE MUST
    ;

properTo
    : PROCEED TO
    | RETURN TO
    ;

output
    : OPEN secondPersonPossessive HEART PERIOD_OR_BANG  # outputNumber
    | SPEAK secondPersonPossessive MIND PERIOD_OR_BANG  # outputChar
    ;

input
    : LISTEN TO secondPersonPossessive HEART PERIOD_OR_BANG  # inputNumber
    | OPEN secondPersonPossessive MIND PERIOD_OR_BANG        # inputChar
    ;

push
    : REMEMBER value PERIOD_OR_BANG
    ;

pop
    : RECALL freeText PERIOD_OR_BANG
    ;

value
    : expression
    | firstPersonValue
    | secondPersonValue
    | nounPhrase
    | characterName
    | nothingValue
    ;

firstPersonValue
    : FIRST_PERSON
    | FIRST_PERSON_REFLEXIVE
    ;

secondPersonValue
    : secondPerson
    | SECOND_PERSON_REFLEXIVE
    ;

secondPerson
    : SECOND_PERSON
    ;

secondPersonPossessive
    : SECOND_PERSON_POSSESSIVE
    ;

nothingValue
    : NOTHING
    ;

nounPhrase
    : positiveNounPhrase
    | negativeNounPhrase
    ;

positiveNounPhrase
    : article? (POSITIVE_ADJ | NEUTRAL_ADJ)* (POSITIVE_NOUN | NEUTRAL_NOUN)
    ;

negativeNounPhrase
    : article? (NEGATIVE_ADJ | NEUTRAL_ADJ)* NEGATIVE_NOUN
    ;

article
    : ARTICLE
    | SECOND_PERSON_POSSESSIVE
    | FIRST_PERSON_POSSESSIVE
    | THIRD_PERSON_POSSESSIVE
    ;

comparative
    : positiveComparative
    | negativeComparative
    | neutralComparative
    ;

positiveComparative
    : POS_COMPARATIVE THAN
    | MORE_WORD POSITIVE_ADJ THAN
    ;

negativeComparative
    : NEG_COMPARATIVE THAN
    | MORE_WORD NEGATIVE_ADJ THAN
    ;

neutralComparative
    : AS (POSITIVE_ADJ | NEUTRAL_ADJ | NEGATIVE_ADJ) AS
    ;

expression
    : binaryOperation value AND value  # binaryExpr
    | unaryOperation value             # unaryExpr
    ;

binaryOperation
    : THE SUM OF
    | THE DIFFERENCE BETWEEN
    | THE PRODUCT OF
    | THE QUOTIENT BETWEEN
    | THE REMAINDER OF THE QUOTIENT BETWEEN
    ;

unaryOperation
    : THE CUBE OF
    | THE SQUARE OF
    | THE SQUARE ROOT OF
    | THE FACTORIAL OF
    | TWICE
    ;

be
    : BE
    ;

romanNumeral
    : ROMAN
    ;

characterName
    : CHARACTER
    ;

freeText
    : freeWord+
    ;

freeWord
    : IDENTIFIER
    | COMMA
    | AND
    | IF
    | SO
    | NOT_
    | LET
    | US
    | WE
    | SHALL
    | MUST
    | PROCEED
    | RETURN
    | TO
    | HEART
    | MIND
    | AS
    | THAN
    | THE
    | OF
    | BETWEEN
    | MORE_WORD
    | SUM
    | DIFFERENCE
    | PRODUCT
    | QUOTIENT
    | REMAINDER
    | CUBE
    | SQUARE
    | ROOT
    | FACTORIAL
    | TWICE
    | BE
    | ARTICLE
    | FIRST_PERSON
    | FIRST_PERSON_REFLEXIVE
    | FIRST_PERSON_POSSESSIVE
    | SECOND_PERSON
    | SECOND_PERSON_REFLEXIVE
    | SECOND_PERSON_POSSESSIVE
    | THIRD_PERSON_POSSESSIVE
    | NOTHING
    | POS_COMPARATIVE
    | NEG_COMPARATIVE
    | POSITIVE_ADJ
    | NEGATIVE_ADJ
    | NEUTRAL_ADJ
    | POSITIVE_NOUN
    | NEGATIVE_NOUN
    | NEUTRAL_NOUN
    | CHARACTER
    ;

// ==================== lexer ====================

ACT
    : 'Act'
    ;

SCENE
    : 'Scene'
    | 'scene'
    ;

ENTER
    : 'Enter'
    ;

EXIT
    : 'Exit'
    ;

EXEUNT
    : 'Exeunt'
    ;

AND
    : 'and'
    ;

IF
    : 'If'
    ;

SO
    : 'so'
    ;

NOT_
    : 'not'
    ;

LET
    : 'Let'
    | 'let'
    ;

US
    : 'us'
    ;

WE
    : 'We'
    | 'we'
    ;

SHALL
    : 'shall'
    ;

MUST
    : 'must'
    ;

PROCEED
    : 'proceed'
    ;

RETURN
    : 'return'
    ;

TO
    : 'to'
    ;

REMEMBER
    : 'Remember'
    | 'remember'
    ;

RECALL
    : 'Recall'
    | 'recall'
    ;

OPEN
    : 'Open'
    | 'open'
    ;

HEART
    : 'heart'
    ;

MIND
    : 'mind'
    ;

SPEAK
    : 'Speak'
    | 'speak'
    ;

LISTEN
    : 'Listen'
    | 'listen'
    ;

AS
    : 'as'
    ;

THAN
    : 'than'
    ;

THE
    : 'the'
    ;

OF
    : 'of'
    ;

BETWEEN
    : 'between'
    ;

MORE_WORD
    : 'more'
    ;

SUM
    : 'sum'
    ;

DIFFERENCE
    : 'difference'
    ;

PRODUCT
    : 'product'
    ;

QUOTIENT
    : 'quotient'
    ;

REMAINDER
    : 'remainder'
    ;

CUBE
    : 'cube'
    ;

SQUARE
    : 'square'
    ;

ROOT
    : 'root'
    ;

FACTORIAL
    : 'factorial'
    ;

TWICE
    : 'twice'
    ;

BE
    : 'am'
    | 'are'
    | 'art'
    | 'is'
    | 'be'
    | 'Am'
    | 'Are'
    | 'Art'
    | 'Is'
    | 'Be'
    ;

ARTICLE
    : 'a'
    | 'an'
    ;

FIRST_PERSON
    : 'me'
    ;

FIRST_PERSON_REFLEXIVE
    : 'myself'
    ;

FIRST_PERSON_POSSESSIVE
    : 'mine'
    | 'my'
    ;

SECOND_PERSON
    : 'thee'
    | 'thou'
    | 'you'
    | 'Thee'
    | 'Thou'
    | 'You'
    ;

SECOND_PERSON_REFLEXIVE
    : 'thyself'
    | 'yourself'
    ;

SECOND_PERSON_POSSESSIVE
    : 'thine'
    | 'thy'
    | 'your'
    ;

THIRD_PERSON_POSSESSIVE
    : 'his'
    | 'her'
    | 'their'
    ;

NOTHING
    : 'nothing'
    | 'zero'
    ;

POS_COMPARATIVE
    : 'better'
    | 'bigger'
    | 'fresher'
    | 'friendlier'
    | 'nicer'
    | 'jollier'
    ;

NEG_COMPARATIVE
    : 'punier'
    | 'smaller'
    | 'worse'
    ;

POSITIVE_ADJ
    : 'amazing'
    | 'beautiful'
    | 'bold'
    | 'brave'
    | 'charming'
    | 'cute'
    | 'fair'
    | 'fine'
    | 'gentle'
    | 'golden'
    | 'good'
    | 'handsome'
    | 'happy'
    | 'healthy'
    | 'honest'
    | 'lovely'
    | 'noble'
    | 'pretty'
    | 'sweet'
    | 'trustworthy'
    ;

NEGATIVE_ADJ
    : 'bad'
    | 'cowardly'
    | 'cursed'
    | 'damned'
    | 'dirty'
    | 'disgusting'
    | 'evil'
    | 'fat'
    | 'foul'
    | 'hairy'
    | 'horrible'
    | 'lying'
    | 'miserable'
    | 'rotten'
    | 'smelly'
    | 'stinking'
    | 'stupid'
    | 'vile'
    | 'villainous'
    | 'worried'
    ;

NEUTRAL_ADJ
    : 'big'
    | 'black'
    | 'blue'
    | 'green'
    | 'hard'
    | 'huge'
    | 'large'
    | 'little'
    | 'old'
    | 'purple'
    | 'red'
    | 'small'
    | 'tiny'
    | 'white'
    | 'yellow'
    ;

POSITIVE_NOUN
    : 'Heaven'
    | 'King'
    | 'Lord'
    | 'angel'
    | 'flower'
    | 'happiness'
    | 'hero'
    | 'joy'
    | 'kingdom'
    | 'lady'
    | 'plum'
    | 'pony'
    | 'rose'
    ;

NEGATIVE_NOUN
    : 'Hell'
    | 'bastard'
    | 'beggar'
    | 'coward'
    | 'curse'
    | 'death'
    | 'devil'
    | 'famine'
    | 'goat'
    | 'hate'
    | 'hog'
    | 'hound'
    | 'lie'
    | 'pig'
    | 'plague'
    | 'toad'
    | 'war'
    | 'wolf'
    ;

NEUTRAL_NOUN
    : 'animal'
    | 'brother'
    | 'cat'
    | 'chihuahua'
    | 'cow'
    | 'daughter'
    | 'door'
    | 'face'
    | 'father'
    | 'hamster'
    | 'horse'
    | 'lamp'
    | 'mirror'
    | 'moon'
    | 'mother'
    | 'nose'
    | 'sister'
    | 'sky'
    | 'son'
    | 'stone'
    | 'thing'
    | 'town'
    | 'tree'
    | 'wind'
    ;

CHARACTER
    : 'Achilles'
    | 'Adonis'
    | 'Ajax'
    | 'Angelo'
    | 'Antonio'
    | 'Capulet'
    | 'Claudius'
    | 'Cleopatra'
    | 'Cordelia'
    | 'Hamlet'
    | 'Horatio'
    | 'Juliet'
    | 'Macbeth'
    | 'Ophelia'
    | 'Othello'
    | 'Portia'
    | 'Prospero'
    | 'Proteus'
    | 'Puck'
    | 'Romeo'
    | 'Titania'
    | 'Valentine'
    | 'Viola'
    ;

LBRACKET
    : '['
    ;

RBRACKET
    : ']'
    ;

COLON
    : ':'
    ;

COMMA
    : ','
    ;

QUESTION
    : '?'
    ;

PERIOD_OR_BANG
    : '.'
    | '!'
    ;

// Roman numerals used as Act/Scene numbers. The modeled vocabulary omits the
// bare first-person pronoun "I" (see README.md Notes) specifically so that a
// single-letter "I" always lexes as this token rather than colliding with a
// pronoun, which keeps this a single combined (lexer+parser) grammar file
// instead of requiring lexer modes.
ROMAN
    : [IVXLCDMivxlcdm]+
    ;

IDENTIFIER
    : [a-zA-Z']+
    ;

EOL
    : [\r\n]+ -> skip
    ;

WS
    : [ \t]+ -> skip
    ;
