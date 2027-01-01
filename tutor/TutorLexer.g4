/*
TUTOR lexer, modeled on "The TUTOR Language" (Bruce Arne Sherwood, 1978
edition), the PLATO system's authoring-language manual. See tutor/README.md
for the real column-sensitivity rule this lexer approximates and why.

Design summary
---------------
A TUTOR statement is, in the original system, two things placed in two
screen columns: a "command" word starting at the left margin, and a "tag"
that the author lines up (with the TAB key) a fixed number of columns to
the right of it; the tag's text runs to the end of the line, or continues
on to further lines that are themselves indented/aligned with it. Without
tracking absolute screen-column position (ANTLR has no portable, per-target
way to do that across all nine targets in desc.xml), this lexer instead
switches mode at the START OF EACH LINE:

  * If the line begins with one of TUTOR's reserved command words
    (-unit-, -at-, -write-, -judge-, -calc-, -do-, -if-, -endif-, etc.,
    see the keyword rules below), that word becomes a COMMAND token and
    the rest of the line becomes a single TAG_TEXT token (TAG_MODE):
    the tag is not parsed further into TUTOR's own expression/judging
    syntax, which this grammar does not attempt to model.
  * Otherwise, the whole line becomes one TEXT_LINE token: either a
    continuation of a multi-line tag (a -write- paragraph, a long
    -answer- list, etc.) or any other line the lexer doesn't recognize
    as a command.
  * A line that starts with one or more periods (TUTOR's own convention
    for marking -if-/-else-/-endif- nesting, see the manual's discussion
    of "indented statements") is tokenized as a leading INDENT run before
    the command/text that follows.
  * A line starting with '*' or with '$$' is a full-line author comment
    and is discarded (skipped), matching the manual's comment
    conventions. A "$$" that trails real tag content on the same line is
    NOT stripped -- it stays inside the TAG_TEXT token verbatim, since
    separating it would need the same column tracking this grammar
    deliberately avoids. See README.md Notes.
*/
lexer grammar TutorLexer;

// ---- default mode: start of each physical line -------------------------

WS           : [ \t]+ -> skip ;
NEWLINE      : [\r\n]+ ;

STAR_COMMENT   : '*' ~[\r\n]* -> skip ;
DOLLAR_COMMENT : '$' '$' ~[\r\n]* -> skip ;

INDENT : '.'+ ;

// Generated keyword token rules: each TUTOR command keyword gets a pair of
// lexer rules. The first requires a trailing space/tab and switches into
// TAG_MODE to capture the rest of the line as the command's tag text. The
// second ("_BARE" suffix, mapped back to the same token type) matches the
// keyword immediately followed by end-of-line, for commands that may carry
// no tag at all (e.g. -else-, -endif-). ANTLR resolves the ambiguity by
// longest match, so a real tag always takes the first form, and a keyword
// that is itself only a prefix of a longer keyword (e.g. 'do' / 'doc') is
// also resolved correctly by longest match.
UNIT : 'unit' [ \t] -> pushMode(TAG_MODE) ;
UNIT_BARE : 'unit' -> type(UNIT) ;
AT : 'at' [ \t] -> pushMode(TAG_MODE) ;
AT_BARE : 'at' -> type(AT) ;
WRITE : 'write' [ \t] -> pushMode(TAG_MODE) ;
WRITE_BARE : 'write' -> type(WRITE) ;
WRITEC : 'writec' [ \t] -> pushMode(TAG_MODE) ;
WRITEC_BARE : 'writec' -> type(WRITEC) ;
DRAW : 'draw' [ \t] -> pushMode(TAG_MODE) ;
DRAW_BARE : 'draw' -> type(DRAW) ;
ARROW : 'arrow' [ \t] -> pushMode(TAG_MODE) ;
ARROW_BARE : 'arrow' -> type(ARROW) ;
ANSWER : 'answer' [ \t] -> pushMode(TAG_MODE) ;
ANSWER_BARE : 'answer' -> type(ANSWER) ;
WRONG : 'wrong' [ \t] -> pushMode(TAG_MODE) ;
WRONG_BARE : 'wrong' -> type(WRONG) ;
ANSV : 'ansv' [ \t] -> pushMode(TAG_MODE) ;
ANSV_BARE : 'ansv' -> type(ANSV) ;
WRONGV : 'wrongv' [ \t] -> pushMode(TAG_MODE) ;
WRONGV_BARE : 'wrongv' -> type(WRONGV) ;
ANSU : 'ansu' [ \t] -> pushMode(TAG_MODE) ;
ANSU_BARE : 'ansu' -> type(ANSU) ;
WRONGU : 'wrongu' [ \t] -> pushMode(TAG_MODE) ;
WRONGU_BARE : 'wrongu' -> type(WRONGU) ;
EXACT : 'exact' [ \t] -> pushMode(TAG_MODE) ;
EXACT_BARE : 'exact' -> type(EXACT) ;
EXACTC : 'exactc' [ \t] -> pushMode(TAG_MODE) ;
EXACTC_BARE : 'exactc' -> type(EXACTC) ;
ANSWERC : 'answerc' [ \t] -> pushMode(TAG_MODE) ;
ANSWERC_BARE : 'answerc' -> type(ANSWERC) ;
JUDGE : 'judge' [ \t] -> pushMode(TAG_MODE) ;
JUDGE_BARE : 'judge' -> type(JUDGE) ;
MATCH : 'match' [ \t] -> pushMode(TAG_MODE) ;
MATCH_BARE : 'match' -> type(MATCH) ;
STOREN : 'storen' [ \t] -> pushMode(TAG_MODE) ;
STOREN_BARE : 'storen' -> type(STOREN) ;
STOREU : 'storeu' [ \t] -> pushMode(TAG_MODE) ;
STOREU_BARE : 'storeu' -> type(STOREU) ;
SPECS : 'specs' [ \t] -> pushMode(TAG_MODE) ;
SPECS_BARE : 'specs' -> type(SPECS) ;
LIST : 'list' [ \t] -> pushMode(TAG_MODE) ;
LIST_BARE : 'list' -> type(LIST) ;
LONG : 'long' [ \t] -> pushMode(TAG_MODE) ;
LONG_BARE : 'long' -> type(LONG) ;
CALC : 'calc' [ \t] -> pushMode(TAG_MODE) ;
CALC_BARE : 'calc' -> type(CALC) ;
CALCC : 'calcc' [ \t] -> pushMode(TAG_MODE) ;
CALCC_BARE : 'calcc' -> type(CALCC) ;
CALCS : 'calcs' [ \t] -> pushMode(TAG_MODE) ;
CALCS_BARE : 'calcs' -> type(CALCS) ;
DO : 'do' [ \t] -> pushMode(TAG_MODE) ;
DO_BARE : 'do' -> type(DO) ;
DOC : 'doc' [ \t] -> pushMode(TAG_MODE) ;
DOC_BARE : 'doc' -> type(DOC) ;
DEFINE : 'define' [ \t] -> pushMode(TAG_MODE) ;
DEFINE_BARE : 'define' -> type(DEFINE) ;
IF : 'if' [ \t] -> pushMode(TAG_MODE) ;
IF_BARE : 'if' -> type(IF) ;
ELSEIF : 'elseif' [ \t] -> pushMode(TAG_MODE) ;
ELSEIF_BARE : 'elseif' -> type(ELSEIF) ;
ELSE : 'else' [ \t] -> pushMode(TAG_MODE) ;
ELSE_BARE : 'else' -> type(ELSE) ;
ENDIF : 'endif' [ \t] -> pushMode(TAG_MODE) ;
ENDIF_BARE : 'endif' -> type(ENDIF) ;
GOTO : 'goto' [ \t] -> pushMode(TAG_MODE) ;
GOTO_BARE : 'goto' -> type(GOTO) ;
MODE : 'mode' [ \t] -> pushMode(TAG_MODE) ;
MODE_BARE : 'mode' -> type(MODE) ;
MODEC : 'modec' [ \t] -> pushMode(TAG_MODE) ;
MODEC_BARE : 'modec' -> type(MODEC) ;
BACK : 'back' [ \t] -> pushMode(TAG_MODE) ;
BACK_BARE : 'back' -> type(BACK) ;
HELP : 'help' [ \t] -> pushMode(TAG_MODE) ;
HELP_BARE : 'help' -> type(HELP) ;
HELPOP : 'helpop' [ \t] -> pushMode(TAG_MODE) ;
HELPOP_BARE : 'helpop' -> type(HELPOP) ;
NEXT : 'next' [ \t] -> pushMode(TAG_MODE) ;
NEXT_BARE : 'next' -> type(NEXT) ;
NEXTNOW : 'nextnow' [ \t] -> pushMode(TAG_MODE) ;
NEXTNOW_BARE : 'nextnow' -> type(NEXTNOW) ;
IMAIN : 'imain' [ \t] -> pushMode(TAG_MODE) ;
IMAIN_BARE : 'imain' -> type(IMAIN) ;
PAUSE : 'pause' [ \t] -> pushMode(TAG_MODE) ;
PAUSE_BARE : 'pause' -> type(PAUSE) ;
TIME : 'time' [ \t] -> pushMode(TAG_MODE) ;
TIME_BARE : 'time' -> type(TIME) ;
CATCHUP : 'catchup' [ \t] -> pushMode(TAG_MODE) ;
CATCHUP_BARE : 'catchup' -> type(CATCHUP) ;
SIZE : 'size' [ \t] -> pushMode(TAG_MODE) ;
SIZE_BARE : 'size' -> type(SIZE) ;
ROTATE : 'rotate' [ \t] -> pushMode(TAG_MODE) ;
ROTATE_BARE : 'rotate' -> type(ROTATE) ;
ERASE : 'erase' [ \t] -> pushMode(TAG_MODE) ;
ERASE_BARE : 'erase' -> type(ERASE) ;
POX : 'pox' [ \t] -> pushMode(TAG_MODE) ;
POX_BARE : 'pox' -> type(POX) ;
VECTOR : 'vector' [ \t] -> pushMode(TAG_MODE) ;
VECTOR_BARE : 'vector' -> type(VECTOR) ;
CIRCLE : 'circle' [ \t] -> pushMode(TAG_MODE) ;
CIRCLE_BARE : 'circle' -> type(CIRCLE) ;
SHOW : 'show' [ \t] -> pushMode(TAG_MODE) ;
SHOW_BARE : 'show' -> type(SHOW) ;
BUMP : 'bump' [ \t] -> pushMode(TAG_MODE) ;
BUMP_BARE : 'bump' -> type(BUMP) ;
PUT : 'put' [ \t] -> pushMode(TAG_MODE) ;
PUT_BARE : 'put' -> type(PUT) ;
JKEY : 'jkey' [ \t] -> pushMode(TAG_MODE) ;
JKEY_BARE : 'jkey' -> type(JKEY) ;
JOIN : 'join' [ \t] -> pushMode(TAG_MODE) ;
JOIN_BARE : 'join' -> type(JOIN) ;
KEYTYPE : 'keytype' [ \t] -> pushMode(TAG_MODE) ;
KEYTYPE_BARE : 'keytype' -> type(KEYTYPE) ;
GROUP : 'group' [ \t] -> pushMode(TAG_MODE) ;
GROUP_BARE : 'group' -> type(GROUP) ;
CONCEPT : 'concept' [ \t] -> pushMode(TAG_MODE) ;
CONCEPT_BARE : 'concept' -> type(CONCEPT) ;
VOCABS : 'vocabs' [ \t] -> pushMode(TAG_MODE) ;
VOCABS_BARE : 'vocabs' -> type(VOCABS) ;

// Fallback: a line that did not start with a recognized command keyword.
// Only the line's first word is matched here (it excludes whitespace, so
// it stops at the first space/tab) -- this keeps it shorter than any
// keyword-plus-boundary match above when the word really is a command
// keyword, so ANTLR's longest-match rule always prefers the keyword rule
// in that case; it also excludes '.', '*' and '$' from the first
// character so INDENT and the comment rules above get the first crack at
// those line shapes. The remainder of the line (if any) is picked up by
// CONT_MODE below.
TEXT_LINE : ~[ \t\r\n.*$]+ -> pushMode(CONT_MODE) ;

// ---- tag mode: the rest of a command line --------------------------------

mode TAG_MODE;

TAG_TEXT : ~[\r\n]+ ;
TAG_NEWLINE : [\r\n]+ -> popMode, type(NEWLINE) ;

// ---- continuation mode: the rest of a non-command (TEXT_LINE) line -------

mode CONT_MODE;

CONT_TEXT : ~[\r\n]+ ;
CONT_NEWLINE : [\r\n]+ -> popMode, type(NEWLINE) ;
