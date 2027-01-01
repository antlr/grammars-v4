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
*  All multi-byte integers in PE are little-endian. One token per byte
*  (X00-XFF, defined in peLexer.g4); parser rules use the wildcard `.` to
*  grab the raw byte value regardless of token identity, the same technique
*  the COFF grammar this one is modeled on uses.
*
*  The optional header's standard/Windows-specific fields and data
*  directories are decoded explicitly (PE32 vs PE32+, selected on the
*  Magic field), since that header is what distinguishes a PE image from
*  plain COFF. The rule always consumes exactly SizeOfOptionalHeader bytes
*  -- any bytes left over after the known fields and data directories are
*  absorbed as trailing padding -- so a field layout mismatch cannot
*  desynchronize the rest of the file.
*
*  Everything after the section header table (section raw data,
*  relocations, line numbers, any COFF symbol/string table, debug data,
*  certificate table, overlay) is consumed as one opaque trailing block to
*  EOF rather than reconstructed from each section's file-offset pointers,
*  since that reconstruction needs the full COFF symbol/string-table and
*  data-directory semantics this grammar does not decode. See README.md
*  Notes.
*/

parser grammar peParser;

options
   { tokenVocab = peLexer; }

pe_file
   : dos = dos_header
     dos_stub[$dos.lfanew]
     pe_signature
     hdr = file_header
     optional_header[$hdr.sizeOfOptionalHeader]
     sh = section_headers[$hdr.numberOfSections]
     rest_of_file
     EOF
   ;

dos_header returns [long lfanew]
   : u2 u2 u2 u2 u2 u2 u2 u2 u2 u2 u2 u2 u2 u2
     u2 u2 u2 u2
     u2 u2
     u2 u2 u2 u2 u2 u2 u2 u2 u2 u2
     lfanew_field = u4
     { $lfanew = $lfanew_field.value; }
   ;

dos_stub[long lfanew]
   : rawbytes[(int) ($lfanew - 64)]
   ;

pe_signature
   : u4
   ;

file_header returns [int numberOfSections, int sizeOfOptionalHeader]
   : machine = u2
     nsec = u2
     timestamp = u4
     symtab_ptr = u4
     nsym = u4
     opthdr_size = u2
     characteristics = u2
     {
       $numberOfSections = $nsec.value;
       $sizeOfOptionalHeader = $opthdr_size.value;
     }
   ;

optional_header[int size] locals [int remaining]
   : magic = u2
     major_linker_version = u1
     minor_linker_version = u1
     size_of_code = u4
     size_of_initialized_data = u4
     size_of_uninitialized_data = u4
     address_of_entry_point = u4
     base_of_code = u4
     ( { $magic.value != 0x20B }? base_of_data = u4 )?
     ( { $magic.value == 0x20B }? image_base64 = u8
     | { $magic.value != 0x20B }? image_base32 = u4
     )
     section_alignment = u4
     file_alignment = u4
     major_os_version = u2
     minor_os_version = u2
     major_image_version = u2
     minor_image_version = u2
     major_subsystem_version = u2
     minor_subsystem_version = u2
     win32_version_value = u4
     size_of_image = u4
     size_of_headers = u4
     check_sum = u4
     subsystem = u2
     dll_characteristics = u2
     ( { $magic.value == 0x20B }? stack_reserve64 = u8 stack_commit64 = u8 heap_reserve64 = u8 heap_commit64 = u8
     | { $magic.value != 0x20B }? stack_reserve32 = u4 stack_commit32 = u4 heap_reserve32 = u4 heap_commit32 = u4
     )
     loader_flags = u4
     number_of_rva_and_sizes = u4
     data_directories[(int) $number_of_rva_and_sizes.value]
     { $remaining = size - $text.length(); }
     rawbytes[$remaining]
   ;

data_directories[int count] locals [int remaining]
   : { $remaining = count; }
     ( { $remaining > 0 }? data_directory { $remaining--; } )*
     { $remaining == 0 }?
   ;

data_directory
   : virtual_address = u4
     size = u4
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

rest_of_file
   : .*?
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

u8 returns [long value]
   : lo = u4 hi = u4 { $value = ($hi.value << 32) | ($lo.value & 0xFFFFFFFFL); }
   ;
