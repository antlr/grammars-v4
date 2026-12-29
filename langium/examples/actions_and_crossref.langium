grammar ActionsAndCrossRef

interface Element {
    name: string;
}

entry Model:
    elements+=Element*;

Element:
    {infer Element} 'element' name=ID
    ('ref' target=[Element|ID])?
    ('.' name='renamed' | '{' nested+=Element* '}');

terminal ID: /[_a-zA-Z][\w_]*/;
hidden terminal WS: /\s+/;
