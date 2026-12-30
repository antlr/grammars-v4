// Preprocessor.cs
// Tests: #define, #undef, #if, #elif, #else, #endif and #region. The lexer evaluates the
// conditions; the text of a false branch becomes one hidden SKIPPED_SECTION token.

#define TRACE_ON
#define DEBUG_ON
#undef DEBUG_ON

using System;

public class Preprocessor
{
#if TRACE_ON && !DEBUG_ON
    public static int Mode() { return 1; }
#elif DEBUG_ON
    public static int Mode() { return 2 }   // not parsed: the branch is false
#else
    public static int Mode() { return 3; }
#endif

#if false
    this text is never parsed
#endif

#region Helpers
    public static void Write(string s)
    {
#if (TRACE_ON || UNDEFINED) && true
        Console.WriteLine(s);
#endif
    }
#endregion
}
