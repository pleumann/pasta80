; -------------------------------------------------------------------------
; --- Overlay support for MSX-DOS 2 (memory mapper) -----------------------
; -------------------------------------------------------------------------

; The overlays are built like on CP/M, one file per overlay (see fileovr.asm),
; but loaded only once, at startup, into 16K RAM segments allocated through
; the mapper support routines of MSX-DOS 2. Each segment holds two overlays,
; even ones at $8000, odd ones at $A000. Switching overlays means mapping the
; right segment into page 2, which is done through the mapper support routines
; as well, so MSX-DOS 2 always knows what is mapped where. The segments are
; user segments, which MSX-DOS 2 frees automatically when the program ends.
; The original segment of page 2 is restored by an abort routine, which
; MSX-DOS 2 calls whenever the program ends, for whatever reason.

ovl_hokvld:     equ     $fb20           ; Bit 0 set if EXTBIO is in use
ovl_extbio:     equ     $ffca           ; Extended BIOS entry

ovl_segs:       ds      (OVR_COUNT + 1) / 2     ; Segment of each overlay pair
ovl_tpaseg:     db      0                       ; Original segment of page 2

ovl_allseg:     jp      0               ; Mapper support routines, patched
ovl_putp2:      jp      0               ; in at startup
ovl_getp2:      jp      0

; Used by "farcall" to map the segment of the overlay passed in A into page
; 2. Must preserve HL (the callee or return address). The other registers are
; preserved, too, to be on the safe side.
;
banksel:
            push    hl
            push    de
            ld      hl,ovl_segs
            srl     a
            ld      e,a
            ld      d,0
            add     hl,de
            ld      a,(hl)
            call    ovl_putp2
            pop     de
            pop     hl
            ret

; Called by MSX-DOS 2 when the program ends. Restores the original segment
; of page 2 and returns, so MSX-DOS 2 continues to terminate the program.
;
ovl_abort:
            push    af
            ld      a,(ovl_tpaseg)
            call    ovl_putp2
            pop     af
            ret

; Called once at startup. Checks for MSX-DOS 2 and the mapper support
; routines, then allocates the segments and loads the overlays into them.
;
ovlinit:
            ld      c,$6f                   ; _DOSVER
            call    5
            ld      a,b
            cp      2
            jr      c,ovlinit_nodos2

            ld      a,(ovl_hokvld)          ; Mapper support routines?
            rra
            jr      nc,ovlinit_nodos2

            push    ix
            push    iy
            xor     a
            ld      de,$0402                ; Get mapper support routines
            call    ovl_extbio
            pop     iy
            pop     ix
            ei
            or      a                       ; A = total segments, 0 = none
            jr      z,ovlinit_nodos2

            ld      (ovl_allseg+1),hl       ; ALL_SEG is at +$00
            ld      de,$24
            add     hl,de
            ld      (ovl_putp2+1),hl        ; PUT_P2 is at +$24
            inc     hl
            inc     hl
            inc     hl
            ld      (ovl_getp2+1),hl        ; GET_P2 is at +$27

            call    ovl_getp2
            ld      (ovl_tpaseg),a

            ld      de,ovl_abort
            ld      c,$63                   ; _DEFAB
            call    5

            ld      hl,ovl_segs
            xor     a                       ; Overlay number
ovlinit1:
            push    af
            ld      de,$a000                ; Odd overlays go to $A000,
            bit     0,a
            jr      nz,ovlinit2

            push    hl                      ; even ones to $8000, into a
            xor     a                       ; new segment
            ld      b,a                     ; A = 0: user, B = 0: primary
            call    ovl_allseg
            pop     hl
            jr      c,ovlinit_nomem
            ld      (hl),a
            inc     hl
            call    ovl_putp2
            ld      de,$8000

ovlinit2:
            pop     af
            push    af
            call    ovlload
            pop     af
            inc     a
            cp      OVR_COUNT
            jr      c,ovlinit1

            ld      a,(ovl_tpaseg)
            call    ovl_putp2

            ld      a,$ff                   ; Nothing mapped yet, so no
            ld      (curpage),a             ; overlay number may match
            ret

ovlinit_nomem:
            pop     af
            jp      __memerr

ovlinit_nodos2:
            ld      hl,ovlinit_msg
            call    __puts
            jp      __done

ovlinit_msg:
            db      19,"MSX-DOS 2 required."
