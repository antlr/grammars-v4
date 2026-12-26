# Generated from trgen <version>
set -e
if [ "${ANTLR_GENERATION_ONLY:-0}" = "1" ]; then set -x; fi

if [ -f transformGrammar.py ]; then python3 transformGrammar.py ; fi

# antlr_is_dev is true when trgen uses --antlr-version dev; it is false for --antlr-version 4.13.2 (or any other value).
# antlr_dev_dir is the parent directory set by 'trgen --antlr-dev-dir PATH' (default: ~/.antlr4-dev).
<if(antlr_is_dev)>
ANTLR4_DEV_DIR=<antlr_dev_dir>/antlr4
if [ ! -d "$ANTLR4_DEV_DIR/.git" ]; then
  git clone --quiet https://github.com/antlr/antlr4.git "$ANTLR4_DEV_DIR"
fi
(cd "$ANTLR4_DEV_DIR" && git checkout dev && git pull && mvn -DskipTests install)
JAR=$(ls "$ANTLR4_DEV_DIR"/tool/target/antlr4-*-complete.jar | tail -1)
<else>
# Because there is no integrated build script for Dart targets, we need
# to manually look at the version in pubspec.yaml and extract the
# version number. We can then use this with antlr4 to generate the
# parser and lexer.
version=`awk '/^[[:space:]]*antlr4:[[:space:]]/ { print $2; exit }' pubspec.yaml | tr -d '\r'`
<endif>

<if(antlrng_tool)>
if [ "${ANTLR_GENERATION_ONLY:-0}" != "1" ]; then
npm init -y
npm i antlr-ng
fi
<endif>

<tool_grammar_tuples:{x |
<if(antlrng_tool)>
tsx $HOME/antlr-ng/cli/runner.ts --encoding <antlr_encoding> -Dlanguage=Dart <x.AntlrArgs> <antlr_tool_args:{y | <y> } > <x.GrammarFileNameTarget>
<elseif(antlr_is_dev)>
java -jar "$JAR" -encoding <antlr_encoding> -Dlanguage=Dart <x.AntlrArgs> <antlr_tool_args:{y | <y> } > <x.GrammarFileNameTarget>
<else>
antlr4 -v $version -encoding <antlr_encoding> -Dlanguage=Dart <x.AntlrArgs> <antlr_tool_args:{y | <y> } > <x.GrammarFileNameTarget>
<endif>
} >

if [ "${ANTLR_GENERATION_ONLY:-0}" = "1" ]; then exit 0; fi

dart pub get

dart compile exe Test.dart
