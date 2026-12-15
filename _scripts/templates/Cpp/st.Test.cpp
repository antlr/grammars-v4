// Generated from trgen <version>

#include \<iostream>
#include \<cstdio>
#include \<iomanip>
#include \<string>
#include \<chrono>
#include \<atomic>
#include \<filesystem>
#include \<vector>
#include "ANTLRInputStream.h"
#include "ErrorListener.h"
<tool_grammar_tuples:{x | #include "<x.GeneratedIncludeFileName>"
} >
#include "EncodingInputStream.h"
#include "BundleInput.h"
#ifdef _WIN32
#include \<fcntl.h>
#include \<io.h>
#endif

std::string formatDuration(uint64_t duration) {
    std::stringstream oss;
    // duration is in microseconds units.
    long tseconds = duration / 1000000;
    long minutes = tseconds / 60;
    long seconds = tseconds % 60;
    long microseconds = duration % 1000000;
    oss \<\< std::setfill('0')
        \<\< minutes
        \<\< ":"
        \<\< std::setw(2)
        \<\< seconds
        \<\< "."
        \<\< std::setw(6)
        \<\< microseconds;
    return oss.str();
}

std::string formatDurationSeconds(uint64_t duration) {
    std::stringstream oss;
    // duration is in microseconds units.
    long tseconds = duration / 1000000;
    long minutes = tseconds / 60;
    long seconds = tseconds % 60;
    long microseconds = duration % 1000000;
    double s = minutes * 60.0 + seconds + (microseconds / 1000000.0);
    oss \<\< s;
    return oss.str();
}

bool tee = false;
std::string output_dir = "";
bool show_tree = false;
bool show_tokens = false;
bool show_trace = false;
std::vector\<std::string> inputs;
std::vector\<bool> is_fns;
int error_code = 0;
int string_instance = 0;
std::string prefix;
bool quiet = false;
bool perf = false;
bool per_file = false;
std::string bundle_glob;
std::string bundle_stop_after;
bool sll = false;
std::string file_encoding = "<file_encoding>";
long total_tokens = 0;
double total_parse_seconds = 0;
long first_file_tokens = 0;
double first_file_parse_seconds = 0;

void DoParse(antlr4::CharStream* str, std::string input_name, int row_number)
{
    std::string out_name = input_name;
    if (!output_dir.empty()) {
        auto abs = std::filesystem::absolute(input_name);
        auto root = std::filesystem::absolute("<source_example_dir_unix>");
        auto rootless = std::filesystem::relative(abs, root);
        if (rootless.empty() || *rootless.begin() == "..")
            rootless = abs.filename();
        out_name = (std::filesystem::path(output_dir) / rootless).string();
        std::filesystem::create_directories(std::filesystem::path(out_name).parent_path());
    }
    antlr4::Lexer* lexer = new <lexer_name>(str);
    if (show_tokens)
    {
        for (int i = 0; ; ++i)
        {
            auto token = lexer->nextToken();
            auto ctoken = (antlr4::CommonToken*)(token.get());
            ctoken->setTokenIndex(i);
            std::cerr \<\< token->toString() \<\< std::endl;
            if (token->getType() == antlr4::IntStream::EOF)
                break;
        }
        lexer->reset();
    }
    auto tokens = new antlr4::CommonTokenStream(lexer);
    auto* parser = new <parser_name>(tokens);
    if (sll)
        parser->getInterpreter\<antlr4::atn::ParserATNSimulator>()->setPredictionMode(antlr4::atn::PredictionMode::SLL);
    std::ostream* output = tee
        ? new std::ofstream(out_name + ".errors")
        : &std::cerr;
    auto listener_lexer = new ErrorListener(quiet, tee, output);
    auto listener_parser = new ErrorListener(quiet, tee, output);
    lexer->removeErrorListeners();
    parser->removeErrorListeners();
    lexer->addErrorListener(listener_lexer);
    parser->addErrorListener(listener_parser);
    if (show_trace)
    {
        parser->setTrace(true);
        // Missing ATN trace.
    }
    auto before = std::chrono::steady_clock::now();
    auto* tree = parser-><start_symbol>();
    auto after = std::chrono::steady_clock::now();
    long token_count = (long)tokens->size();
    total_tokens += token_count;
    auto duration = std::chrono::duration_cast\<std::chrono::microseconds>(after - before);
    double parse_seconds = duration.count() / 1000000.0;
    total_parse_seconds += parse_seconds;
    if (row_number == 0) {
        first_file_tokens = token_count;
        first_file_parse_seconds = parse_seconds;
    }
    std::string result;
    if (listener_parser->had_error || listener_lexer->had_error)
    {
        result = "fail";
        error_code = 1;
    }
    else
    {
        result = "success";
    }
    if (show_tree)
    {
        if (tee)
        {
            try {
                auto fn = out_name + ".tree";
                auto out = new std::ofstream(fn);
                (*out) \<\< tree->toStringTree(parser);
                delete out;
            }
            catch (...) {
            }
        }
        else
        {
            std::cerr \<\< tree->toStringTree(parser) \<\< std::endl;
        }
    }
    if (!quiet && per_file)
    {
        std::cerr \<\< prefix \<\< "Cpp " \<\< row_number \<\< " " \<\< input_name \<\< " " \<\< result \<\< " " \<\< parse_seconds \<\< " s " \<\< token_count \<\< " tokens " \<\< (long)(token_count / parse_seconds) \<\< " pr" \<\< std::endl;
    }
    if (tee)
    {
        delete output;
    }
}


void ParseStdin()
{
    antlr4::CharStream* str = nullptr;
    str = new antlr4::ANTLRInputStream(std::cin);
    DoParse(str, "stdin", 0);
}

void ParseString(std::string input, int row_number)
{
    antlr4::CharStream* str = nullptr;
    str = new antlr4::ANTLRInputStream(input);
    DoParse(str, "string" + string_instance++, row_number);
}

void ParseFilename(std::string input, int row_number)
{
    antlr4::CharStream* str = nullptr;
    std::ifstream ifs(input, std::ios::binary);
    str = new EncodingInputStream(ifs, file_encoding);
    static_cast\<EncodingInputStream*>(str)->name = input;
    DoParse(str, input, row_number);
}

int TryParse(std::vector\<std::string>& args)
{
    if (std::find(args.begin(), args.end(), "-x") != args.end() &&
        std::find(args.begin(), args.end(), "--bundle-glob") != args.end())
        throw std::invalid_argument("--bundle-glob cannot be combined with -x");
    for (int i = 0; i \< args.size(); ++i)
    {
        if (args[i] == "-tokens")
        {
            show_tokens = true;
        }
        else if (args[i] == "-tree")
        {
            show_tree = true;
        }
        else if (args[i] == "-prefix")
        {
            prefix = args[++i] + " ";
        }
        else if (args[i] == "-input")
        {
            ++i;
            inputs.push_back(args[i]);
            is_fns.push_back(false);
        }
        else if (args[i] == "-tee")
        {
            tee = true;
        }
        else if (args[i] == "-o")
        {
            output_dir = args[++i];
            tee = true;
        }
        else if (args[i] == "-x")
        {
            for (; ; )
            {
                std::string line;
                if (! std::getline(std::cin, line)) break;
                std::string_view v = line;
                v.remove_prefix(std::min(v.find_first_not_of(" "), v.size()));
                if (line == "")
                {
                    break;
                }
                inputs.push_back(line);
                is_fns.push_back(true);
            }
        }
        else if (args[i] == "-q")
        {
            quiet = true;
        }
        else if (args[i] == "--perf")
        {
            perf = true;
        }
        else if (args[i] == "--per-file")
        {
            per_file = true;
        }
        else if (args[i] == "--bundle-glob")
        {
            if (++i >= args.size()) throw std::invalid_argument("--bundle-glob requires a pattern");
            bundle_glob = args[i];
        }
        else if (args[i] == "--bundle-stop-after")
        {
            if (++i >= args.size()) throw std::invalid_argument("--bundle-stop-after requires a member name");
            bundle_stop_after = args[i];
        }
        else if (args[i] == "--sll")
        {
            sll = true;
        }
        else if (args[i] == "-trace")
        {
            show_trace = true;
        }
        else if (args[i][0] == '-')
        {
            // Ignore unknown option.
        }
        else
        {
            inputs.push_back(args[i]);
            is_fns.push_back(true);
        }
    }
    if (!bundle_stop_after.empty() && bundle_glob.empty())
        throw std::invalid_argument("--bundle-stop-after requires --bundle-glob");
    if (!bundle_glob.empty() && !inputs.empty())
        throw std::invalid_argument("--bundle-glob cannot be combined with file names or -input");
    if (inputs.size() == 0 && bundle_glob.empty())
    {
        ParseStdin();
    }
    else
    {
        auto before = std::chrono::steady_clock::now();
        if (!bundle_glob.empty()) {
#ifdef _WIN32
            _setmode(_fileno(stdin), _O_BINARY);
#endif
            ReadBundle(std::cin, bundle_glob, bundle_stop_after, [](const std::string& name, const std::string& body) {
                int row = static_cast\<int>(inputs.size());
                inputs.push_back(name);
                try {
                    antlr4::ANTLRInputStream source(body);
                    DoParse(&source, name, row);
                } catch (const std::exception& e) {
                    std::cerr \<\< e.what() \<\< std::endl;
                    error_code = 1;
                }
            });
        } else {
            for (int f = 0; f \< inputs.size(); ++f)
            {
                try
                {
                    if (is_fns[f]) ParseFilename(inputs[f], f);
                    else ParseString(inputs[f], f);
                }
                catch (const std::runtime_error& e)
                {
                    std::cerr \<\< e.what() \<\< std::endl;
                    error_code = 1;
                }
                catch (...)
                {
                    std::cerr \<\< "unknown exception" \<\< std::endl;
                    error_code = 1;
                }
            }
        }
        auto after = std::chrono::steady_clock::now();
        auto duration = std::chrono::duration_cast\<std::chrono::microseconds>(after - before);
        if (!quiet) {
            double overall_seconds = duration.count() / 1000000.0;
            if (!perf) {
                std::cerr \<\< prefix \<\< "TT: " \<\< overall_seconds \<\< std::endl;
            }
            else {
            long warm_tokens = total_tokens - first_file_tokens;
            double warm_seconds = total_parse_seconds - first_file_parse_seconds;
            std::string warm_tps = (inputs.size() > 1 && warm_seconds > 0)
                ? std::to_string((long)(warm_tokens / warm_seconds))
                : "n.a.";
            double first_tps = first_file_parse_seconds > 0 ? (first_file_tokens / first_file_parse_seconds) : 0;
            std::ostringstream speedup_ss;
            if (inputs.size() > 1 && warm_seconds > 0 && first_tps > 0)
                speedup_ss \<\< std::fixed \<\< std::setprecision(2) \<\< ((warm_tokens / warm_seconds) / first_tps);
            else
                speedup_ss \<\< "n.a.";
            std::cerr \<\< prefix \<\< "PT: " \<\< total_parse_seconds \<\< std::endl;
            std::cerr \<\< prefix \<\< "OT: " \<\< (overall_seconds - total_parse_seconds) \<\< std::endl;
            std::cerr \<\< prefix \<\< "TT: " \<\< overall_seconds \<\< std::endl;
            std::cerr \<\< prefix \<\< "PR: " \<\< (long)(total_tokens / total_parse_seconds) \<\< std::endl;
            std::cerr \<\< prefix \<\< "Post-warmup PR: " \<\< warm_tps \<\< std::endl;
            std::cerr \<\< prefix \<\< "Post-warmup speed up: " \<\< speedup_ss.str() \<\< std::endl;
            }
        }
    }
    return error_code;
}

int main(int argc, const char * argv[])
{
    std::vector \<std::string> args;
    for (int i = 1; i \< argc; ++i)
    {
        args.push_back(argv[i]);
    }   
    return TryParse(args);
}
