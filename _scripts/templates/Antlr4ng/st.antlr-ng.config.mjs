// Generated from trgen <version>.
// One grammar is selected per invocation so lexer token files exist before
// a dependent parser grammar is generated.
import { defineConfig } from "@antlr-ng/antlr-ng";
import { TypeScriptTargetGenerator } from "@antlr-ng/antlr-ng-default-generators";

const grammars = [
<tool_grammar_tuples:{x |    { file: "<x.GrammarFileNameTarget>", args: "<x.AntlrArgs>" \},
}>
];
const grammar = grammars.find((item) => item.file === process.env.TRASH_ANTLR_NG_GRAMMAR);
if (!grammar) {
    throw new Error(`Unknown antlr-ng grammar: ${process.env.TRASH_ANTLR_NG_GRAMMAR}`);
}

const generationOptions = {
    outputDirectory: ".",
    generateListener: true,
    generateBaseListener: true,
    generateBaseVisitor: true,
    generateInterpreterData: true,
};
const config = {
    grammarFiles: [grammar.file],
    generators: [new TypeScriptTargetGenerator()],
    generationOptions,
    grammarOptions: { language: "TypeScript" },
};

const args = [
    ...grammar.args.trim().split(/\s+/).filter(Boolean),
<antlr_tool_args:{y |    "<y>",
}>
];
for (let i = 0; i \< args.length; i++) {
    const arg = args[i];
    switch (arg) {
        case "-o":
            generationOptions.outputDirectory = args[++i];
            break;
        case "-lib":
            config.lib = args[++i];
            break;
        case "-package":
            generationOptions.package = args[++i];
            break;
        case "-visitor":
            generationOptions.generateVisitor = true;
            break;
        case "-no-visitor":
            generationOptions.generateVisitor = false;
            break;
        case "-listener":
            generationOptions.generateListener = true;
            break;
        case "-no-listener":
            generationOptions.generateListener = false;
            break;
        case "-atn":
            generationOptions.atn = true;
            break;
        case "-depend":
            generationOptions.generateDependencies = true;
            break;
        case "-Werror":
            (config.messageFormatOptions ??= {}).warningsAreErrors = true;
            break;
        case "-long-messages":
            (config.messageFormatOptions ??= {}).longMessages = true;
            break;
        case "-Xforce-atn":
            config.forceAtn = true;
            break;
        case "-Xlog":
            config.log = true;
            break;
        default:
            if (arg.startsWith("-D") && arg.includes("=")) {
                const [key, value] = arg.slice(2).split(/=(.*)/s);
                config.grammarOptions[key] = value;
            } else {
                throw new Error(`Unsupported antlr-ng option in desc.xml: ${arg}`);
            }
    }
}

export default defineConfig(config);
