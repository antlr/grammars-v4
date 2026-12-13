"""Adapts the C# grammar and the generated test program to the Rust (antlr4rust) target.

antlr4rust ignores the superClass option, so:
- each predicate `this.Name()` of the parser grammar becomes a call of the function of the same name
  (in snake case) in csharp_parser_base.rs, given the parser's token stream and, where the C# version
  reads it, the parser's context;
- the two lexer actions are removed: CSharpTokenSource (csharp_lexer_base.rs), which wraps the
  generated lexer, does their work and the rest of what CSharpLexerBase.NextToken does.

build.sh calls this script before and after the ANTLR tool. Every step checks whether it was done
already, so a second run changes nothing:
- phase 1 (the .g4 files still contain `this.`): rewrite the grammars;
- phase 2 (src/gen holds the generated parser): copy the base files into src/ and patch src/main.rs
  to read the input as code points and to parse from the wrapper.
"""

import re
import shutil
from glob import glob
from pathlib import Path

# Predicates that read the context of the parser (as `Context` in C#).
CONTEXT_ONLY = {"IsAwaitIdentifier", "IsLocalVariableDeclaration"}
TOKENS_AND_CONTEXT = {"IsNotArrayCreationRank"}

LEXER_ACTIONS = ["OnRawStringStart", "OnInterpolatedStringStart"]

BASE_FILES = ["csharp_lexer_base.rs", "csharp_parser_base.rs"]


def snake(name):
    return re.sub(r"(?<!^)(?=[A-Z])", "_", name).lower()


def rust_call(match):
    name = match.group(1)
    f = "crate::csharp_parser_base::" + snake(name)
    if name in CONTEXT_ONLY:
        return f + "(recog.ctx.clone())"
    if name in TOKENS_AND_CONTEXT:
        # The context first: in a rule body, recog.input borrows the whole parser through DerefMut.
        return "{let ctx = recog.ctx.clone(); " + f + "(&mut recog.input, ctx)}"
    return f + "(&mut recog.input)"


def transform_grammars():
    for path in glob("./*.g4"):
        text = Path(path).read_text(encoding="utf-8")
        if "this." not in text and "superClass" not in text:
            continue
        print("Transforming " + path)
        new = re.sub(r"\n\s*superClass\s*=\s*\w+\s*;", "", text)
        for action in LEXER_ACTIONS:
            new = re.sub(r"\{\s*this\." + action + r"\(\);\s*\}", "", new)
        new = re.sub(r"this\.(\w+)\(\)", rust_call, new)
        Path(path).write_text(new, encoding="utf-8")


def patch_main():
    main_rs = Path("src/main.rs")
    if not main_rs.exists():
        return
    content = main_rs.read_text(encoding="utf-8")
    original = content

    if "mod csharp_parser_base;" not in content:
        content = content.replace("mod r#gen;", "mod csharp_lexer_base;\nmod csharp_parser_base;\nmod r#gen;", 1)

    # Read the input as Unicode code points, as the other targets do: InputStream over bytes would see each
    # byte of a non-ASCII character (a BOM, a letter in a name) as a character of its own.
    old_input = "let istream = InputStream::new(input.as_bytes());"
    if old_input in content:
        content = content.replace(
            old_input,
            "let code_points: Vec<u32> = input.chars().map(|c| c as u32).collect();\n"
            "    let istream = InputStream::new(&code_points[..]);",
        )

    # Parse from the wrapper. Its errors go to the same count and output as the lexer's.
    anchor = "    lexer.add_error_listener(lel);\n"
    if "CSharpTokenSource::new" not in content and anchor in content:
        content = content.replace(
            anchor,
            anchor
            + "    let wrapper_errors = Rc::clone(&lec);\n"
            + "    let wrapper_output = Rc::clone(&writer);\n"
            + "    let (wrapper_quiet, wrapper_tee) = (flags.quiet, flags.tee);\n"
            + "    let mut lexer = crate::csharp_lexer_base::CSharpTokenSource::new(lexer, Box::new(move |line: isize, column: isize, msg: &str| {\n"
            + "        *wrapper_errors.borrow_mut() += 1;\n"
            + "        if wrapper_tee {\n"
            + '            writeln!(wrapper_output.borrow_mut().as_mut(), "line {}:{} {}", line, column, msg).ok();\n'
            + "        }\n"
            + "        if !wrapper_quiet {\n"
            + '            eprintln!("line {}:{} {}", line, column, msg);\n'
            + "        }\n"
            + "    }));\n",
            1,
        )

    if content != original:
        main_rs.write_text(content, encoding="utf-8")
        print("Patched src/main.rs")


def copy_base_files():
    here = Path(__file__).resolve().parent
    for name in BASE_FILES:
        src = here / name
        dst = Path("src") / name
        if src.is_file() and not dst.exists():
            shutil.copy(src, dst)
            print(f"Copied {name} to src/")


def fix_generated_parser():
    # antlr4rust names the context trait CSharpParserParserContext in a few impls (a codegen bug, also
    # worked around in c/Rust and java/java/Rust).
    fn = Path("src/gen/csharpparser.rs")
    if not fn.exists():
        return
    content = fn.read_text(encoding="utf-8")
    fixed = content.replace("CSharpParserParserContext", "CSharpParserContext")
    if fixed != content:
        fn.write_text(fixed, encoding="utf-8")
        print(f"Fixed CSharpParserParserContext in {fn}")


def main():
    transform_grammars()
    if Path("src").is_dir():
        fix_generated_parser()
        copy_base_files()
        patch_main()


if __name__ == "__main__":
    main()
