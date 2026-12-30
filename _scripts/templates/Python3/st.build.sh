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
version=`grep antlr4-python3-runtime requirements.txt | awk -F= '{print $3}' | tr -d '\r' | tr -d '\n'`
export ANTLR4_TOOLS_ANTLR_VERSION="$version"
<endif>

if [ "${ANTLR_GENERATION_ONLY:-0}" != "1" ]; then
python3 -m venv --copies .venv
source .venv/bin/activate

<if(antlrng_tool)>
npm init -y
npm i antlr-ng
<endif>

.venv/bin/pip install -r requirements.txt
fi

<tool_grammar_tuples:{x |
<if(antlrng_tool)>
tsx $HOME/antlr-ng/cli/runner.ts --encoding <antlr_encoding> -Dlanguage=Python3 <x.AntlrArgs> <antlr_tool_args:{y | <y> } > <x.GrammarFileNameTarget>
<elseif(antlr_is_dev)>
java -jar "$JAR" -encoding <antlr_encoding> -Dlanguage=Python3 <x.AntlrArgs> <antlr_tool_args:{y | <y> } > <x.GrammarFileNameTarget>
<else>
if ! command -v antlr4 >/dev/null 2>&1; then
  echo "antlr4 not found on PATH; install the repository's _scripts/antlr4-tools package." >&2
  exit 1
fi
antlr4 -encoding <antlr_encoding> -Dlanguage=Python3 <x.AntlrArgs> <antlr_tool_args:{y | <y> } > <x.GrammarFileNameTarget>
<endif>
}>

if [ "${ANTLR_GENERATION_ONLY:-0}" = "1" ]; then exit 0; fi

exit 0
