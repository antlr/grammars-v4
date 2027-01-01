sig Node { edges: set Node }

assert noSelfLoop { all n: Node | n not in n.edges }

check noSelfLoop for 5 but 3 Node

check noSelfLoop for 10
