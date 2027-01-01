/*
BSD License

Copyright (c) 2026, Tom Everett
All rights reserved.

Redistribution and use in source and binary forms, with or without
modification, are permitted provided that the following conditions
are met:

1. Redistributions of source code must retain the above copyright
   notice, this list of conditions and the following disclaimer.
2. Redistributions in binary form must reproduce the above copyright
   notice, this list of conditions and the following disclaimer in the
   documentation and/or other materials provided with the distribution.
3. Neither the name of Tom Everett nor the names of its contributors
   may be used to endorse or promote products derived from this software
   without specific prior written permission.

THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS
"AS IS" AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT
LIMITED TO, THE IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR
A PARTICULAR PURPOSE ARE DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT
HOLDER OR CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL,
SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING, BUT NOT
LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES; LOSS OF USE,
DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND ON ANY
THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT
(INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE
OF THIS SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.
*/
/*
*  Use encoding 'ISO_8859_1' not 'UTF-8'
*
*  This grammar parses the DWARF .debug_abbrev section: the table of
*  abbreviation declarations that every compilation unit's .debug_info DIEs
*  reference by code. It does not parse .debug_info itself -- see the
*  "Notes" section of README.md for why a single abbreviation-free grammar
*  cannot decode a DIE tree, and why .debug_abbrev is nonetheless a
*  complete, self-contained, and independently meaningful DWARF section to
*  parse on its own.
*
*  All integers are encoded as ULEB128/SLEB128 (little-endian base-128
*  variable-length), not as fixed-width little-endian fields the way COFF
*  or a classfile is. A ULEB128/SLEB128 value is a sequence of bytes where
*  every byte but the last has its high bit (0x80) set; the low 7 bits of
*  each byte are value bits, least-significant group first.
*
*  Every loop below is written with a mandatory first element followed by
*  a semantic-predicate-gated `(...)* ` for the rest, rather than gating
*  the very first iteration too. A rule built as just `(...)* ` with no
*  leading mandatory token is, structurally, able to derive the empty
*  string (zero loop iterations is always legal for `*`) even though the
*  predicate guarantees at least one iteration at runtime -- ANTLR's
*  static nullability check ignores predicate truth and only sees the
*  structure, so that nullability would otherwise propagate into every
*  rule that uses it as a loop body, and ANTLR refuses to build closures
*  whose body can match the empty string (real infinite-loop risk in the
*  general case). Requiring a mandatory first element also matches DWARF's
*  actual semantics here: a ULEB128 is always at least one byte, an
*  abbreviation table always has at least its zero-code terminator entry,
*  and an attribute list always has at least its (0, 0) terminator pair.
*/

parser grammar dwarfParser;

options
   { tokenVocab = dwarfLexer; }

debug_abbrev
   : abbrev_table+ EOF
   ;

abbrev_table locals [boolean more]
   : first = abbrev_entry { $more = !$first.isEnd; }
     ( { $more }? e = abbrev_entry { $more = !$e.isEnd; } )*
   ;

// The terminator and a real declaration share an identical leading
// "uleb128" prefix (the code), so the decision of which shape follows is
// made from the decoded code value via a parameter-gated predicate, not by
// having the parser look ahead into variable-length content to disambiguate.
abbrev_entry returns [boolean isEnd]
   : code = uleb128
     { $isEnd = ($code.value == 0); }
     abbrev_body[$isEnd]
   ;

abbrev_body[boolean isEnd]
   : { !$isEnd }? tag = uleb128 has_children = u1 attr_list
   | { $isEnd }?
   ;

attr_list locals [boolean more]
   : first = attr_spec_entry { $more = !$first.isEnd; }
     ( { $more }? e = attr_spec_entry { $more = !$e.isEnd; } )*
   ;

attr_spec_entry returns [boolean isEnd]
   : attribute = uleb128
     form = uleb128
     { $isEnd = ($attribute.value == 0 && $form.value == 0); }
     implicit_const_value[$form.value]
   ;

// A predicate embedded as the sole content of a `?`-suffixed optional
// block is not consulted by ANTLR when deciding whether to enter the
// block -- that decision is made purely from token lookahead, and since
// an SLEB128 can start with any byte, ANTLR always chooses to enter,
// then fails the predicate at runtime for every form other than
// DW_FORM_implicit_const. Two complementary predicate-gated alternatives
// (the same pattern abbrev_body uses) are a real multi-alt decision,
// which ANTLR's alt-selection logic does consult predicates for.
implicit_const_value[long form]
   : { $form == 0x21 }? sleb128
   | { $form != 0x21 }?
   ;

u1 returns [int value]
   : b = . { $value = $b.text.charAt(0) & 0xFF; }
   ;

uleb128 returns [long value] locals [int shift, boolean more]
   : first = u1
     {
       $value = (long) ($first.value & 0x7F);
       $shift = 7;
       $more = ($first.value & 0x80) != 0;
     }
     ( { $more }? b = u1
       {
         $value |= ((long) ($b.value & 0x7F)) << $shift;
         $shift += 7;
         $more = ($b.value & 0x80) != 0;
       }
     )*
     { !$more }?
   ;

sleb128 returns [long value] locals [int shift, boolean more]
   : first = u1
     {
       $value = (long) ($first.value & 0x7F);
       $shift = 7;
       $more = ($first.value & 0x80) != 0;
       if (!$more && $shift < 64 && ($first.value & 0x40) != 0) {
         $value |= -(1L << $shift);
       }
     }
     ( { $more }? b = u1
       {
         $value |= ((long) ($b.value & 0x7F)) << $shift;
         $shift += 7;
         $more = ($b.value & 0x80) != 0;
         if (!$more && $shift < 64 && ($b.value & 0x40) != 0) {
           $value |= -(1L << $shift);
         }
       }
     )*
     { !$more }?
   ;
