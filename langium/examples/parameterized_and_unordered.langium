grammar ParameterizedAndUnordered hidden(WS, SL_COMMENT)

entry Model:
    items+=Item*;

Item:
    Field<true>;

Field<Verbose>:
    <Verbose> 'verbose' name=ID
    | name=ID;

Record:
    'record' name=ID '{'
        (nameField=NameField & typeField=TypeField)?
    '}';

fragment NameField:
    'name' ':' ID ';';

fragment TypeField:
    'type' ':' ID ';';

Guarded:
    => 'maybe' value=ID
    | -> ID;

terminal ID: /[_a-zA-Z][\w_]*/;
hidden terminal WS: /\s+/;
terminal SL_COMMENT: /\/\/[^\n\r]*/;
