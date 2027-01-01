grammar InterfacesAndRefs

interface Named {
    name: string;
}

interface Node extends Named {
    children: Node[];
    value?: number;
}

type AnyNode = Node | Named;

entry Graph:
    nodes+=NodeDecl*;

NodeDecl:
    'node' name=ID ('ref' target=[NodeDecl:ID])? ';';

terminal ID: /[_a-zA-Z][\w_]*/;
hidden terminal WS: /\s+/;
