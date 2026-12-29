grammar Hello

entry Model:
    greetings+=Greeting*;

Greeting:
    'Hello' name=ID '!';

terminal ID: /[_a-zA-Z][\w_]*/;
hidden terminal WS: /\s+/;
