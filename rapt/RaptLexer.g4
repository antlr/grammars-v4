/*
BSD License

RAPT (Robot APT) grammar for ANTLR4.

RAPT is a robot-assembly description language created ca. 1977/1978 at the
University of Edinburgh's Department of Artificial Intelligence
(R.J. Popplestone, A.P. Ambler, I.M. Bellos), designed as a deliberate
syntactic extension of APT, the numerical-control machining language.
Rather than specifying raw joint motions, a RAPT program states spatial
relationships between named surface features (faces, shafts, holes) of
rigid bodies, from which a constraint solver derives an assembly sequence;
it was used to program the Freddy II robot at Edinburgh. See
RaptParser.g4 and README.md for background, scope, and sourcing caveats.
*/

lexer grammar RaptLexer;

// ---------------------------------------------------------------------------
// Relation / action keywords
// ---------------------------------------------------------------------------

AGAINST : 'AGAINST';
FITS    : 'FITS';
FIX     : 'FIX';
LIN     : 'LIN';
MOVE    : 'MOVE';
PARLEL  : 'PARLEL';
OF      : 'OF';

// ---------------------------------------------------------------------------
// Punctuation
// ---------------------------------------------------------------------------

SLASH : '/';
COMMA : ',';

// ---------------------------------------------------------------------------
// Literals / identifiers
// ---------------------------------------------------------------------------

NUMBER : [0-9]+ ('.' [0-9]+)?;

ID : [A-Za-z][A-Za-z0-9_]*;

// ---------------------------------------------------------------------------
// Whitespace / line endings
// ---------------------------------------------------------------------------

EOL : [\r\n]+ -> skip;
WS  : [ \t]+ -> skip;
