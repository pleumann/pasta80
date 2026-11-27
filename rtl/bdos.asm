;
; Console I/O. On CP/M 2.2 (SYS_CPM2), the BDOS keeps a key that function 11
; or console output (when checking for Ctrl-S) has seen in a buffer of its
; own, which function 6 bypasses, so mixing them loses keys. There, the console
; goes through the BIOS only, like in Turbo Pascal 3. Nothing ever fills that
; buffer then. Everywhere else (CP/M 3, MSX), everything goes through the BDOS.
; MSX-DOS is CP/M 2.2 compatible, but its BDOS is a different implementation
; that works on the MSX BIOS keyboard buffer and doesn't have this problem.
;

    ifdef SYS_CPM2

;
; Calls a BIOS function. Some BIOSes use IX, which holds our frame pointer,
; so it is preserved.
;
; Entry:  E (offset from the warm boot entry: 3 = CONST, 6 = CONIN,
;         9 = CONOUT), C (character for CONOUT)
; Exit:   A (result)
; Uses:   AF,BC,DE,HL
;
__bios:         push    ix
                ld      hl,($0001)
                ld      d,0
                add     hl,de
                call    __bios1
                pop     ix
                ret
__bios1:        jp      (hl)

    endif

;
; Print character to screen
;
; Entry:  A (ASCII code)
; Exit:   -
; Uses:   AF,BC,DE,HL
;
__putc:
        ifdef   OPT_PRINTER
                ld      e,a
                ld      c,5             ; LST: instead of the console
                jp      5
        else
          ifndef SYS_CPM2
                ld      e,a
                ld      c,2
                jp      5
          else
                ld      c,a
                ld      e,9             ; BIOS CONOUT
                jr      __bios
          endif
        endif

;
; Print string to screen
;
; Entry:  HL (string address)
; Exit:   -
; Uses:   AF,BC
;
__puts:         ld      b,(hl)
                inc     b
                jr      __putschk
__putsloop:     ld      a,(hl)
                push    hl
                push    bc
                call    __putc
                pop     bc
                pop     hl
__putschk:      inc     hl
                djnz    __putsloop
                ret
;
; New line
;
; Entry:  -
; Exit:   -
; Uses:   -
;
__newline:
                ld      a,13
                call    __putc
                ld      a,10
                jp      __putc

    ifndef SYS_CPM2

;
; Reads a line from the console into __linebuf via BDOS function 10, which
; also does the line editing. The buffer layout (__linemax, __linelen,
; __linebuf) is the one BDOS expects. The line is 0-terminated afterwards,
; __lineptr points to its start, and __linemax (BufLen) is reset to the
; default.
;
; Entry:  -
; Exit:   -
; Uses:   AF,BC,DE,HL
;
__getline:
                push    ix
                ld      de,__linemax
                ld      c,10
                call    5
                pop     ix
                ld      a,(__linelen)
                ld      e,a
                ld      d,0
                ld      hl,__linebuf
                ld      (__lineptr),hl
                add     hl,de
                ld      (hl),0
                ld      a,__buflen_default
                ld      (__linemax),a
                jp      __newline

;
; Ends the program if Ctrl-C has been pressed. Other keys are lost, like in
; Turbo Pascal 3.
;
; Entry:  -
; Exit:   -
; Uses:   AF,BC,DE,HL
;
__checkbreak:
                push    ix
                ld      c,11
                call    5
                pop     ix
                and     a
                ret     z
                push    ix
                ld      c,6
                ld      e,255
                call    5
                pop     ix
                cp      3
                ret     nz
                jp      __done

    else

;
; Checks whether a key has been pressed.
;
; Entry:  -
; Exit:   HL (1 if so, 0 otherwise)
; Uses:   AF,BC,DE,HL
;
__keypressed:
                ld      e,3             ; BIOS CONST
                call    __bios
                and     1
                ld      l,a
                ld      h,0
                ret

;
; Waits for a key and returns it, without echo.
;
; Entry:  -
; Exit:   A, HL (ASCII code)
; Uses:   AF,BC,DE,HL
;
__readkey:
                ld      e,6             ; BIOS CONIN
                call    __bios
                ld      l,a
                ld      h,0
                ret

;
; Reads a line from the console into __linebuf. BDOS function 10 would use
; the BDOS's buffer, see above, and return as soon as the buffer is full,
; without waiting for Return, so this is our own. Backspace and Delete
; remove the last character, Ctrl-C ends the program (anywhere in the line,
; like in Turbo Pascal 3), other control characters are ignored, and
; everything beyond __linemax rings the bell. The line is 0-terminated afterwards,
; __lineptr points to its start, and __linemax (BufLen) is reset to the
; default.
;
; Entry:  -
; Exit:   -
; Uses:   AF,BC,DE,HL
;
__getline:
                ld      hl,__linebuf
                ld      (__lineptr),hl
                xor     a
                ld      (__linelen),a
__getline1:     call    __readkey
                cp      13
                jr      z,__getline4
                cp      3
                jr      z,__getline5
                cp      8
                jr      z,__getline3
                cp      127
                jr      z,__getline3
                jr      nc,__getline1   ; ignore 128 and above
                cp      ' '
                jr      c,__getline1    ; ignore other control characters
                ld      b,a
                ld      a,(__linelen)
                ld      hl,__linemax
                cp      (hl)
                jr      nc,__getline6   ; buffer full, ring the bell
                inc     a
                ld      (__linelen),a
                ld      a,b
                ld      hl,(__lineptr)
                ld      (hl),a
                inc     hl
                ld      (__lineptr),hl
                call    __putc
                jr      __getline1
__getline3:     ld      a,(__linelen)   ; Backspace or Delete
                or      a
                jr      z,__getline1    ; nothing to delete
                dec     a
                ld      (__linelen),a
                ld      hl,(__lineptr)
                dec     hl
                ld      (__lineptr),hl
                ld      hl,__getline_bs
                call    __puts
                jr      __getline1
__getline4:     ld      hl,(__lineptr)  ; Return
                ld      (hl),0
                ld      hl,__linebuf
                ld      (__lineptr),hl
                ld      a,__buflen_default
                ld      (__linemax),a
                jp      __newline
__getline5:     ld      hl,__getline_ctrlc
                call    __puts
                jp      __done
__getline6:     ld      a,7
                call    __putc
                jr      __getline1
__getline_bs:   db      3,8,' ',8
__getline_ctrlc:
                db      2,'^C'

;
; Ends the program if Ctrl-C has been pressed. Other keys are lost, like in
; Turbo Pascal 3.
;
; Entry:  -
; Exit:   -
; Uses:   AF,BC,DE,HL
;
__checkbreak:
                ld      e,3             ; BIOS CONST
                call    __bios
                and     a
                ret     z
                ld      e,6             ; BIOS CONIN
                call    __bios
                cp      3
                ret     nz
                jp      __done

;
; Waits for the given number of milliseconds in a busy loop, assuming a Z80
; at 4 MHz (4000 T-states per millisecond), like Turbo Pascal 3 does. The
; inner loop takes 26 T-states per round, the outer one adds 36 per
; millisecond (rounded to the nearest number of inner rounds).
;
; Entry:  HL (milliseconds, negative values don't wait)
; Exit:   -
; Uses:   AF,DE,HL
;
__delay_khz     equ     4000

__delay:
                bit     7,h
                ret     nz
__delay1:       ld      a,h
                or      l
                ret     z
                ld      de,(__delay_khz - 36 + 13) / 26
__delay2:       dec     de              ; 6
                ld      a,d             ; 4
                or      e               ; 4
                jr      nz,__delay2     ; 12
                dec     hl
                jr      __delay1

    endif

;
; Startup (with some help from Melissa O'Neill for NXT case)
;
; Entry: -
; Exit: -
; Uses: *
;
__init:         ld      hl, ($0006)
                ld      de, LIMIT
                and     a
                sbc     hl,de
                jr      c,__memerr

                ld      sp,STACK_TOP    ; Below the overlay window, if any

                call    main

;
; Shutdown. A VT100 keeps its attributes after the program, so the
; colors, inverse video and a hidden cursor are reset first (unless the
; output goes to the printer).
;
; Entry: -
; Exit: -
; Uses: *
;
__done:
    ifdef OPT_VT100
      ifndef OPT_PRINTER
                ld      hl,__done_vt100
                call    __puts
      endif
    endif
                rst     0

__memerr:       ld      hl,__memerr_message
                call    __puts
                jp      __done
__memerr_message:
                dp      "Not enough memory"

    ifdef OPT_VT100
      ifndef OPT_PRINTER
__done_vt100:   db      10,27,'[0m',27,'[?25h'
      endif
    endif
