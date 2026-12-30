% This whole file exercises both S-Lang comment styles.

/*
 * Block comment, S-Lang / C style, spanning
 * multiple lines before the first statement.
 */

variable x = 1; % trailing line comment

/* inline block comment */ variable y = 2;

define noop() /* does nothing */
{
   % just a comment inside a block, no statements
}
