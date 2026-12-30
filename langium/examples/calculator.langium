grammar Calculator

entry Expression:
    Addition;

Addition infers Expression:
    Multiplication ({infer BinaryExpression.left=current} operator=('+' | '-') right=Multiplication)*;

Multiplication infers Expression:
    PrimaryExpression ({infer BinaryExpression.left=current} operator=('*' | '/') right=PrimaryExpression)*;

PrimaryExpression infers Expression:
    {infer NumberLiteral} value=NUMBER
    | '(' Addition ')';

terminal NUMBER returns number: /[0-9]+(\.[0-9]+)?/;
hidden terminal WS: /\s+/;
