; ----------------------------------------------------------------------------
; winapi.asm
;
; Exercises masm-style directives: .model, OPTION, INCLUDE, INCLUDELIB,
; INVOKE.
; ----------------------------------------------------------------------------

                .386
                .model  flat, stdcall
                OPTION  casemap: none

                INCLUDE windows.inc
                INCLUDE kernel32.inc
                INCLUDELIB kernel32.lib

                .data
CAPTION         DB      'Notice', 0
MESSAGE         DB      'Operation complete', 0

                .code
MAIN:
                INVOKE  MessageBox, NULL, OFFSET MESSAGE, OFFSET CAPTION, MB_OK
                INVOKE  ExitProcess, NULL

                END     MAIN
