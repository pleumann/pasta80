; -------------------------------------------------------------------------
; --- Overlay support for targets that load overlays from files -----------
; -------------------------------------------------------------------------

; Each overlay lives in a file of its own next to the program, with the same
; name and the extensions ".o00" to ".o99" (like in TP3). The compiler puts an
; FCB for these files into the assembly file (ovl_fcb), with the overlay
; number left as "00". On CP/M (and MSX1), all overlays run in a single 8K
; window at OVR_WINDOW, just below the end address, so switching overlays
; means loading the new one into the window from disk. On the MSX2, all
; overlays are loaded into RAM segments once, at startup (see mapovr.asm),
; which brings its own banksel. Only BDOS calls are used, so this works on
; any CP/M-like system.

    ifndef MAPPER_OVERLAYS

; Used by "farcall" to ensure the right overlay is in the window. Must
; preserve HL (the callee or return address). The other registers are
; preserved, too, to be on the safe side.
;
banksel:
            push    de
            ld      de,OVR_WINDOW
            call    ovlload
            pop     de
            ret

    endif

; Opens the file of the overlay passed in A and reads it to the address
; passed in DE, one 128 byte record at a time, until the end of the file.
; Preserves all registers except AF.
;
ovlload:
            push    hl
            push    de
            push    bc

            ld      b,'0'-1                 ; Put overlay number into extension
ovlload1:   inc     b
            sub     10
            jr      nc,ovlload1
            add     a,'0'+10
            ld      (ovl_fcb+11),a
            ld      a,b
            ld      (ovl_fcb+10),a

            ld      hl,ovl_fcb+12           ; Clear everything behind the name
            ld      b,24
            xor     a
ovlload2:   ld      (hl),a
            inc     hl
            djnz    ovlload2

            push    de
            ld      de,ovl_fcb
            ld      c,15                    ; Open file
            call    5
            pop     de
            inc     a                       ; 255 means not found
            jr      z,ovlload_missing

ovlload3:
            push    de
            ld      c,26                    ; Set DMA address
            call    5
            ld      de,ovl_fcb
            ld      c,20                    ; Read sequential
            call    5
            pop     de
            or      a                       ; Anything but 0 means end of file
            jr      nz,ovlload4

            ld      hl,128                  ; Next DMA address
            add     hl,de
            ex      de,hl
            jr      ovlload3

ovlload4:
            pop     bc
            pop     de
            pop     hl
            ret

ovlload_missing:
            ld      hl,ovlload_msg
            call    __puts
            jp      __done

ovlload_msg:
            db      16,"Overlay missing."
