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
; Read number from keyboard
;
; Entry:  -
; Exit:   HL
; Uses:   AF,BC,DE
;
; TODO Separate input from string-to-integer functionality
;

__getline_old:
                ld      hl,127
                ld      (__linemax),hl
                ld      de,__linemax
                ld      c,10
                call    5
                ld      a,13
                call    __putc
                ld      a,10
                call    __putc
                ld      a,(__linelen)
                ld      d,0
                ld      e,a
                ld      hl,__linebuf
                add     hl,de
                ld      (hl),0
                and     a
                sbc     hl,de
                ld      (__lineptr),hl
                ret

__getline:
                ld      hl,__linebuf
                ld      (__lineptr),hl
                xor     a
                ld      (__linelen),a
__readline1:
                call    __readkey
                cp      ' '
                jr      c, __readline2
                cp      127
                jr      nc,__readline2
                ld      b,a
                ld      a,(__linelen)
                ld      hl,__linemax
                cp      (hl)
                ld      a,b
                jr      nc,__readline1  ; buffer full, ignore key
                ld      hl,(__lineptr)
                ld      (hl),a
                inc     hl
                ld      (__lineptr),hl
                ld      hl,__linelen
                inc     (hl)
                call    __putc
                jp      __readline1
__readline2:
                cp      127
                jr      nz, __readline3
                ld      a,(__linelen)
                or      a
                jr      z,__readline1   ; nothing to delete
                ld      hl,(__lineptr)
                dec     hl
                ld      (__lineptr),hl
                ld      hl,__linelen
                dec     (hl)
                ld      a,8
                call    __putc
                ld      a,' '
                call    __putc
                ld      a,8
                call    __putc
                jp      __readline1
__readline3:
                cp      13
                jr      nz,__readline1
                ld      hl,(__lineptr)
                ld      (hl),0
                ld      hl,__linebuf
                ld      (__lineptr),hl
                ld      a,__buflen_default
                ld      (__linemax),a
                call    __newline
                ret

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
