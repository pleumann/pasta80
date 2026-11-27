;
; MSX terminal control sequences and colors
;

msx_exptbl:     equ     $fcc1           ; Slot of main ROM
msx_calslt:     equ     $001c           ; Inter-slot call
msx_chgclr:     equ     $0062           ; Apply FORCLR/BAKCLR/BDRCLR
msx_initxt:     equ     $006c           ; Init text mode (SCREEN 0)
msx_linl40:     equ     $f3ae           ; Width for SCREEN 0
msx_version:    equ     $002d           ; MSX version, 0 = MSX1
msx_forclr:     equ     $f3e9           ; Foreground color
msx_bakclr:     equ     $f3ea           ; Background color

__textfg:       ld      a,l
                and     15
                ld      (msx_forclr),a
                jr      __chgclr

__textbg:       ld      a,l
                and     15
                ld      (msx_bakclr),a

__chgclr:       ld      de,msx_chgclr

__calbios:      push    ix              ; DE = BIOS routine
                push    iy
                push    de
                pop     ix
                ld      iy,(msx_exptbl-1)
                call    msx_calslt
                ei
                pop     iy
                pop     ix
                ret

__setwidth80:   push    hl              ; HL = width, clamped to 1..80
                ld      a,(msx_exptbl)  ; on an MSX2 or newer, 1..40 on
                ld      hl,msx_version  ; an MSX1 (version byte 0)
                call    msx_rdslt
                ei
                pop     hl
                ld      b,40
                or      a
                jr      z,__setwidth2
                ld      b,80
                jr      __setwidth2

__setwidth:     ld      b,40            ; HL = width, clamped to 1..40
__setwidth2:    ld      a,1
                bit     7,h
                jr      nz,__setwidth1  ; Negative -> 1
                ld      a,b
                inc     h
                dec     h
                jr      nz,__setwidth1  ; > 255 -> max
                ld      a,l
                cp      b
                jr      c,__setwidth0
                ld      a,b             ; > max -> max
__setwidth0:    or      a
                jr      nz,__setwidth1
                inc     a               ; 0 -> 1
__setwidth1:    ld      (msx_linl40),a
                ld      de,msx_initxt
                jr      __calbios

__gotoxy:       ld      a,l
                add     a,31
                ld      (__gotoxy_str+4),a
                ld      a,e
                add     a,31
                ld      (__gotoxy_str+3),a
                ld      hl,__gotoxy_str
                jp      __puts
__gotoxy_str:   db      4,27,'Y',32,32

__clrscr:       ld      hl,__clrscr_str
                jp      __puts
__clrscr_str:   db      2,27,'E'

__cursor_on:    ld      hl,__cur_on_str
                jp      __puts
__cur_on_str:   db      3,27,'y','5'

__cursor_off:   ld      hl,__cur_off_str
                jp      __puts
__cur_off_str:  db      3,27,'x','5'
