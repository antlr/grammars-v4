grammar Json

entry JsonValue:
    JsonObject | JsonArray | JsonString | JsonNumber | JsonBoolean | JsonNull;

JsonObject:
    '{' (members+=JsonMember (',' members+=JsonMember)*)? '}';

JsonMember:
    key=STRING ':' value=JsonValue;

JsonArray:
    '[' (elements+=JsonValue (',' elements+=JsonValue)*)? ']';

JsonString:
    value=STRING;

JsonNumber:
    value=NUMBER;

JsonBoolean:
    value?='true' | 'false';

JsonNull:
    {infer JsonNull} 'null';

terminal STRING: /"(\\.|[^"\\])*"/;
terminal NUMBER returns number: /-?[0-9]+(\.[0-9]+)?([eE][+-]?[0-9]+)?/;
hidden terminal WS: /\s+/;
