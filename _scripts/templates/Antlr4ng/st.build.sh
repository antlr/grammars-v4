# Generated from trgen <version>
set -e
if [ -f transformGrammar.py ]; then python3 transformGrammar.py ; fi

# antlr-ng 2.x and its target generators must be installed in the same
# project. Generation-only runs need these local packages too.
npm install

<tool_grammar_tuples:{x |
TRASH_ANTLR_NG_GRAMMAR='<x.GrammarFileNameTarget>' npx --no-install antlr-ng -c antlr-ng.config.mjs
} >

if [ "${ANTLR_GENERATION_ONLY:-0}" = "1" ]; then exit 0; fi

npx --no-install tsc -p tsconfig.json --pretty
exit 0
