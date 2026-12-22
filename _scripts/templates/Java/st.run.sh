#
# antlr_is_dev is true when trgen uses --antlr-version dev; it is false for --antlr-version 4.13.2 (or any other value).
# antlr_dev_dir is the parent directory set by 'trgen --antlr-dev-dir PATH' (default: ~/.antlr4-dev).
<if(antlr_is_dev)>
ANTLR4_DEV_DIR=<antlr_dev_dir>/antlr4
JAR=$(ls "$ANTLR4_DEV_DIR"/tool/target/antlr4-*-complete.jar | tail -1)
<else>
version=<antlr_version>
JAR=`python -c "import os; from pathlib import Path; print(os.path.join(Path.home() , '.m2',  'repository', 'org', 'antlr', 'antlr4', '$version', 'antlr4-$version-complete.jar'))"`
<endif>
CLASSPATH="$JAR<if(path_sep_semi)>\;<else>:<endif>."
java -cp "$CLASSPATH" Test "$@"
