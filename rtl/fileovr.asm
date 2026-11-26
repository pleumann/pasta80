; -------------------------------------------------------------------------
; --- Overlay support for targets that load overlays from files -----------
; -------------------------------------------------------------------------

; Each overlay lives in a file of its own next to the program, with the same
; name and the extensions ".o00" to ".o99" (like in TP3). The compiler puts an
; FCB for these files into the assembly file (ovl_fcb), with the overlay
; number left as "00". All overlays run in a single 8K window at OVR_WINDOW,
; just below the end address, so switching overlays means loading the new one
; into the window from disk. Only BDOS calls are used, so this works on any
; CP/M-like system.

; Used by "farcall" to ensure the right overlay is in the window: Opens the
; file of the overlay passed in A and reads it into the window, one 128 byte
; record at a time, until the end of the file. Must preserve HL (the callee or
; return address). The other registers are preserved, too, to be on the safe
; side.
;
banksel:
            push    hl
            push    de
            push    bc

            ld      b,'0'-1                 ; Put overlay number into extension
banksel1:   inc     b
            sub     10
            jr      nc,banksel1
            add     a,'0'+10
            ld      (ovl_fcb+11),a
            ld      a,b
            ld      (ovl_fcb+10),a

            ld      hl,ovl_fcb+12           ; Clear everything behind the name
            ld      b,24
            xor     a
banksel2:   ld      (hl),a
            inc     hl
            djnz    banksel2

            ld      de,ovl_fcb
            ld      c,15                    ; Open file
            call    5
            inc     a                       ; 255 means not found
            jr      z,banksel_missing

            ld      de,OVR_WINDOW
banksel3:
            push    de
            ld      c,26                    ; Set DMA address
            call    5
            ld      de,ovl_fcb
            ld      c,20                    ; Read sequential
            call    5
            pop     de
            or      a                       ; Anything but 0 means end of file
            jr      nz,banksel4

            ld      hl,128                  ; Next DMA address
            add     hl,de
            ex      de,hl
            jr      banksel3

banksel4:
            pop     bc
            pop     de
            pop     hl
            ret

banksel_missing:
            ld      hl,banksel_msg
            call    __puts
            jp      __done

banksel_msg:
            db      16,"Overlay missing."
