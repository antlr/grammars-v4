// Generated from trgen <version>
use std::env;
use std::fs::File;
use std::io::{self, BufRead, Write};
use std::process;
use std::time::Instant;
use antlr4rust::common_token_stream::CommonTokenStream;
use antlr4rust::error_listener::ErrorListener;
use antlr4rust::input_stream::InputStream;
use antlr4rust::recognizer::Recognizer;
use antlr4rust::token::Token;
use antlr4rust::TokenSource;
use std::fs;
mod r#gen;
mod bundle_input;
use r#gen::<lexer_name>;
use r#gen::<parser_name>;
use std::rc::Rc;
use std::cell::RefCell;
use antlr4rust::token_factory::TokenFactory;
use antlr4rust::errors::ANTLRError;
use std::error::Error;
use std::fmt::Display;
use antlr4rust::{Parser as AntlrParser};
use antlr4rust::tree::*;

fn parse_input(
    input_name: &str,
    body: Option\<&str>,
    idx: i32,
    flags: &Flags,
) -> (usize, usize, f64) {
    let out_name: String = if let Some(ref odir) = flags.output_dir {
        let abs = std::fs::canonicalize(input_name)
            .unwrap_or_else(|_| std::env::current_dir().unwrap_or_default().join(input_name));
        let root = std::fs::canonicalize("<source_example_dir_unix>")
            .unwrap_or_else(|_| std::env::current_dir().unwrap_or_default().join("<source_example_dir_unix>"));
        let rootless = abs.strip_prefix(&root)
            .map(std::path::PathBuf::from)
            .unwrap_or_else(|_| abs.file_name().map(std::path::PathBuf::from).unwrap_or_default());
        let p = std::path::Path::new(odir).join(rootless);
        if let Some(parent) = p.parent() {
            std::fs::create_dir_all(parent).ok();
        }
        p.to_string_lossy().into_owned()
    } else {
        input_name.to_string()
    };
        let writer: Rc\<RefCell\<Box\<dyn Write>>> = Rc::new(RefCell::new(
                if flags.tee {
                        Box::new(File::create(format!("{}.errors", out_name)).unwrap()) as Box\<dyn Write>
                } else {
                        Box::new(io::sink()) as Box\<dyn Write>
                }
        ));

    let input = body.map(str::to_owned).unwrap_or_else(|| fs::read_to_string(input_name).unwrap());
    let istream = InputStream::new(input.as_bytes());
    let mut lexer = <lexer_name>::new(istream);
    lexer.remove_error_listeners();
    let lec = Rc::new(RefCell::new(0));
    let lel = Box::new(ParserErrorListener {
        quiet: flags.quiet,
                tee: flags.tee,
        error_count: Rc::clone(&lec),
                output: Rc::clone(&writer),
        });
    lexer.add_error_listener(lel);

    if flags.show_tokens {
        let mut i: isize = 0;
        loop {
                let token = lexer.next_token();
                let token_type = token.get_token_type();
                token.set_token_index(i);
                i = i + 1;
                eprintln!("{}", token.to_string());
                if token_type == -1 {
                        break;
                }
        }
        // no lexer.reset();
    }

    let token_stream = CommonTokenStream::new(lexer);
    let mut parser = <parser_name>::new(token_stream);
    parser.remove_error_listeners();
    let pec = Rc::new(RefCell::new(0));
    let pel = Box::new(ParserErrorListener {
        quiet: flags.quiet,
        tee: flags.tee,
        error_count: Rc::clone(&pec),
        output: Rc::clone(&writer),
        });
    parser.add_error_listener(pel);

    let start = Instant::now();
    let tree = parser.<start_symbol>().expect("parsing failed setup");
    let elapsed = start.elapsed();
    let parse_seconds = elapsed.as_secs_f64();
    let token_count = parser.get_input_stream_mut().size() as usize;

    let error_cnt = *lec.borrow() + *pec.borrow();

    if flags.show_tree {
        let tree_str = tree.to_string_tree(&*parser);
        if flags.tee {
            let mut f = File::create(format!("{}.tree", out_name)).unwrap();
            write!(f, "{}", tree_str).ok();
        } else {
            eprintln!("{}", tree_str);
        }
    }

    if !flags.quiet && flags.per_file {
        eprint!("{}Rust {} {} {} {:.3} s {} tokens {:.0} pr\n",
            flags.prefix, idx, input_name,
            if error_cnt > 0 { "fail" } else { "success" },
            parse_seconds,
            token_count,
            token_count as f64 / parse_seconds
        );
    }

    if error_cnt > 0 { (1, token_count, parse_seconds) } else { (0, token_count, parse_seconds) }
}

struct Flags {
    inputs: Vec\<String>,
    is_fns: Vec\<bool>,
    prefix: String,
    show_tokens: bool,
    show_tree: bool,
    show_trace: bool,
    tee: bool,
    quiet: bool,
    perf: bool,
    per_file: bool,
    output_dir: Option\<String>,
    bundle_glob: Option\<String>,
    bundle_stop_after: Option\<String>,
}

fn main() {
    let mut flags = Flags {
        inputs: Vec::new(),
        is_fns: Vec::new(),
        prefix: String::new(),
        show_tokens: false,
        show_tree: false,
        show_trace: false,
        tee: false,
        quiet: false,
        perf: false,
        per_file: false,
        output_dir: None,
        bundle_glob: None,
        bundle_stop_after: None,
    };

    let args: Vec\<String> = env::args().collect();
    if args.iter().any(|x| x == "-x") && args.iter().any(|x| x == "--bundle-glob") {
        eprintln!("--bundle-glob cannot be combined with -x");
        process::exit(2);
    }
    let mut i = 1;
    while i \< args.len() {
        match args[i].as_str() {
            "-tokens" => flags.show_tokens = true,
            "-tree" => flags.show_tree = true,
            "-prefix" => {
                i += 1;
                flags.prefix = format!("{} ", args[i]);
            }
            "-input" => {
                i += 1;
                flags.inputs.push(args[i].clone());
                flags.is_fns.push(false);
            }
            "-tee" => flags.tee = true,
            "-o" => {
                i += 1;
                flags.output_dir = Some(args[i].clone());
                flags.tee = true;
            }
            "-q" => flags.quiet = true,
            "--perf" => flags.perf = true,
            "--per-file" => flags.per_file = true,
            "--bundle-glob" => {
                i += 1;
                flags.bundle_glob = Some(args.get(i).expect("--bundle-glob requires a pattern").clone());
            }
            "--bundle-stop-after" => {
                i += 1;
                flags.bundle_stop_after = Some(args.get(i).expect("--bundle-stop-after requires a member name").clone());
            }
            "-trace" => flags.show_trace = true,
            "-x" => {
                let stdin = io::stdin();
                for line in stdin.lock().lines() {
                    let ln = line.unwrap();
                    flags.inputs.push(ln);
                    flags.is_fns.push(true);
                }
            }
            other => {
                if other.to_string().as_bytes()[0] != b'-' {
                    flags.inputs.push(other.to_string());
                    flags.is_fns.push(true);
                }
            }
        }
        i += 1;
    }

    if flags.bundle_stop_after.is_some() && flags.bundle_glob.is_none() {
        eprintln!("--bundle-stop-after requires --bundle-glob");
        process::exit(2);
    }
    if flags.bundle_glob.is_some() && !flags.inputs.is_empty() {
        eprintln!("--bundle-glob cannot be combined with file names or -input");
        process::exit(2);
    }
    if flags.inputs.is_empty() && flags.bundle_glob.is_none() {
            process::exit(1);
    } else {
        let mut exit_code = 0;
        let mut total_tokens: usize = 0;
        let mut total_parse_seconds: f64 = 0.0;
        let mut first_file_tokens: usize = 0;
        let mut first_file_parse_seconds: f64 = 0.0;
        let start_all = Instant::now();
        let mut file_count = 0usize;
        let mut parse_one = |input: &str, body: Option\<&str>| {
            let idx = file_count;
            let (rc, tc, ps) = parse_input(input, body, idx as i32, &flags);
            total_tokens += tc;
            total_parse_seconds += ps;
            if idx == 0 {
                first_file_tokens = tc;
                first_file_parse_seconds = ps;
            }
            if rc > 0 {
                exit_code = 1;
            }
            file_count += 1;
        };
        if let Some(ref glob) = flags.bundle_glob {
            if let Err(e) = bundle_input::read_bundle(glob, flags.bundle_stop_after.as_deref(), |name, body| parse_one(name, Some(body))) {
                eprintln!("bundle input: {}", e);
                process::exit(2);
            }
        } else {
            for input in &flags.inputs { parse_one(input, None); }
        }
        drop(parse_one);
        let elapsed = start_all.elapsed();
        if !flags.quiet {
            let overall_seconds = elapsed.as_secs_f64();
            if !flags.perf {
                eprintln!("{}TT: {:.3}", flags.prefix, overall_seconds);
            } else {
            let warm_tokens = total_tokens - first_file_tokens;
            let warm_seconds = total_parse_seconds - first_file_parse_seconds;
            let warm_tps = if file_count > 1 && warm_seconds > 0.0 {
                format!("{:.0}", warm_tokens as f64 / warm_seconds)
            } else {
                "n.a.".to_string()
            };
            let first_tps = if first_file_parse_seconds > 0.0 { first_file_tokens as f64 / first_file_parse_seconds } else { 0.0 };
            let speedup = if file_count > 1 && warm_seconds > 0.0 && first_tps > 0.0 {
                format!("{:.2}", (warm_tokens as f64 / warm_seconds) / first_tps)
            } else {
                "n.a.".to_string()
            };
            eprintln!("{}PT: {:.3}", flags.prefix, total_parse_seconds);
            eprintln!("{}OT: {:.3}", flags.prefix, overall_seconds - total_parse_seconds);
            eprintln!("{}TT: {:.3}", flags.prefix, overall_seconds);
            eprintln!("{}PR: {:.0}", flags.prefix, total_tokens as f64 / total_parse_seconds);
            eprintln!("{}Post-warmup PR: {}", flags.prefix, warm_tps);
            eprintln!("{}Post-warmup speed up: {}", flags.prefix, speedup);
            }
        }
        process::exit(exit_code as i32);
    }
}

struct ParserErrorListener {
    quiet: bool,
    tee: bool,
    error_count: Rc\<RefCell\<i32>>,
    output: Rc\<RefCell\<Box\<dyn Write>>>,
}

impl\<'a, T: Recognizer\<'a>> ErrorListener\<'a, T> for ParserErrorListener {
    fn syntax_error(
        &self,
        _recognizer: &T,
        _offending_symbol: Option\<&\<T::TF as TokenFactory\<'a>>::Inner>,
        line: isize,
        column: isize,
        msg: &str,
        _error: Option\<&ANTLRError>,
    ) {
        *self.error_count.borrow_mut() += 1;
        if self.tee {
            writeln!(self.output.borrow_mut().as_mut(), "line {}:{} {}", line, column, msg).ok();
        }
        if !self.quiet {
            eprintln!("line {}:{} {}", line, column, msg);
        }
    }
}

#[allow(dead_code)]
#[derive(Debug)]
pub struct ParseError {
    pub source: Option\<Box\<dyn Error + Send + Sync + 'static>>,
    pub pos: (isize, isize),
    pub msg: String,
}

impl Display for ParseError {
    fn fmt(&self, f: &mut std::fmt::Formatter\<'_>) -> std::fmt::Result {
        write!(
            f,
            "ERROR: \<input>:{}:{}: {}",
            self.pos.0, self.pos.1, self.msg
        )?;
        Ok(())
    }
}

impl Error for ParseError {}
