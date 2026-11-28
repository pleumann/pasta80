;
; Print character to screen
;
; Entry:  A (ASCII code)
; Exit:   -
; Uses:   C,E,IY
;
__putc:
                ld      e,a
        ifdef   OPT_PRINTER
                ld      c,5             ; LST: instead of the console
        else
                ld      c,2
        endif
                call    5
                ret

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
                call    __putc
                ret

__readkey:
    ifdef SYS_MSX
                ld      c,7             ; Waits in the BIOS, which shows
                jp      5               ; the cursor meanwhile (MSX-DOS)
    else
                ld      c,11
                call    5
                and     a
                jr      z,__readkey
                ld      c,6
                ld      e,255
                call    5
                ret
    endif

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
    ifndef SYS_MSX
                ld      a,(__linemax)   ; CP/M 2.x returns as soon as the
                cp      e               ; buffer is full, so swallow
                jr      nz,__getline2   ; everything up to the Return,
                push    ix              ; like CP/M 3 and MSX-DOS do.
                ld      c,12
                call    5
                pop     ix
                ld      a,l
                cp      $30
                jr      nc,__getline2
__getline1:     call    __readkey
                cp      13
                jr      nz,__getline1
__getline2:
    endif
                ld      a,__buflen_default
                ld      (__linemax),a
                jp      __newline

__checkbreak:
                push    ix
                ld      c,11
                call    5
                pop     ix
                and     a
                ret     z
                push    ix
                ld      c,1
                call    5
                pop     ix
                cp      3
                ret     nz
                rst     0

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
; Shutdown
;
; Entry: -
; Exit: -
; Uses: *
;
__done:         rst     0

__memerr:       ld      hl,__memerr_message
                call    __puts
                jp      __done
__memerr_message:
                dp      "Not enough memory"
