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
*  All multi-byte integers in COFF are little-endian, unlike the big-endian
*  Java classfile grammar this one is modeled on.
*
*  Section raw data, relocations, and line numbers are read as one opaque
*  block immediately following the section headers, sized by summing every
*  section's SizeOfRawData (when PointerToRawData is nonzero, i.e. not a
*  .bss-style section with no file content), NumberOfRelocations * 10, and
*  NumberOfLinenumbers * 6 -- rather than by seeking to each section's
*  PointerToRawData/PointerToRelocations/PointerToLinenumbers offset. This
*  matches the total size and ordering that every object file produced by a
*  compiler or assembler in this grammar's examples/ actually uses, but the
*  COFF format does not require it: a hand-edited or linker-rearranged file
*  could place these blocks in a different order, with gaps or padding, and
*  this grammar would then desynchronize. See README.md Notes.
*/

parser grammar coffParser;

options
   { tokenVocab = coffLexer; }

coff_file
   : header = file_header
     opt = optional_header[$header.sizeOfOptionalHeader]
     sh = section_headers[$header.numberOfSections]
     section_data_blocks[$sh.infos]
     symbol_table[$header.numberOfSymbols]
     string_table?
     EOF
   ;

file_header returns [int numberOfSections, int numberOfSymbols, int sizeOfOptionalHeader]
   : machine = u2
     nsec = u2
     timestamp = u4
     symtab_ptr = u4
     nsym = u4
     opthdr_size = u2
     characteristics = u2
     {
       $numberOfSections = $nsec.value;
       $numberOfSymbols = (int) $nsym.value;
       $sizeOfOptionalHeader = $opthdr_size.value;
     }
   ;

optional_header[int size]
   : rawbytes[size]
   ;

section_headers[int count] returns [java.util.List<int[]> infos] locals [int remaining]
   : { $infos = new java.util.ArrayList<int[]>(); $remaining = count; }
     ( { $remaining > 0 }? h = section_header
       {
         $infos.add(new int[] { (int) $h.sizeOfRawData, $h.pointerToRawData, $h.numberOfRelocations, $h.numberOfLinenumbers });
         $remaining--;
       }
     )*
     { $remaining == 0 }?
   ;

section_header returns [long sizeOfRawData, int pointerToRawData, int numberOfRelocations, int numberOfLinenumbers]
   : name = rawbytes[8]
     virtual_size = u4
     virtual_address = u4
     raw_size = u4
     raw_ptr = u4
     reloc_ptr = u4
     linenum_ptr = u4
     nreloc = u2
     nlinenum = u2
     section_characteristics = u4
     {
       $sizeOfRawData = $raw_size.value;
       $pointerToRawData = (int) $raw_ptr.value;
       $numberOfRelocations = $nreloc.value;
       $numberOfLinenumbers = $nlinenum.value;
     }
   ;

section_data_blocks[java.util.List<int[]> infos] returns [int totalBytes]
   : {
       int total = 0;
       for (int[] info : infos) {
         int sizeOfRawData = info[0];
         int pointerToRawData = info[1];
         int numberOfRelocations = info[2];
         int numberOfLinenumbers = info[3];
         if (pointerToRawData != 0) { total += sizeOfRawData; }
         total += numberOfRelocations * 10;
         total += numberOfLinenumbers * 6;
       }
       $totalBytes = total;
     }
     rawbytes[$totalBytes]
   ;

symbol_table[int totalCount] locals [int remaining]
   : { $remaining = totalCount; }
     ( { $remaining > 0 }? sym = symbol { $remaining -= $sym.slots; } )*
     { $remaining == 0 }?
   ;

symbol returns [int slots = 1]
   : name = rawbytes[8]
     value = u4
     section_number = u2
     symbol_type = u2
     storage_class = u1
     num_aux = u1
     aux_symbols[$num_aux.value]
     { $slots = 1 + $num_aux.value; }
   ;

aux_symbols[int count]
   : rawbytes[count * 18]
   ;

string_table returns [long size]
   : sz = u4
     { $size = $sz.value; }
     rawbytes[(int) ($size > 4 ? $size - 4 : 0)]
   ;

rawbytes[int count] locals [int remaining]
   : { $remaining = count; }
     ( { $remaining > 0 }? u1 { $remaining--; } )*
     { $remaining == 0 }?
   ;

u1 returns [int value]
   : b = . { $value = $b.text.charAt(0) & 0xFF; }
   ;

u2 returns [int value]
   : lo = u1 hi = u1 { $value = ($hi.value << 8) | $lo.value; }
   ;

u4 returns [long value]
   : lo = u2 hi = u2 { $value = (((long) $hi.value) << 16) | $lo.value; }
   ;
