;
; MSX specifics
;

msx_rdslt:      equ     $000c           ; Inter-slot read
msx_idbyte:     equ     $002b           ; ROM ID byte, bit 7 set for 50 Hz

;
; Checks whether the machine runs at 50 Hz (or 60 Hz)
;
; Entry:  -
; Exit:   HL (1 for 50 Hz, 0 for 60 Hz)
; Uses:   AF,BC,DE
;
__msx_50hz:     ld      a,($fcc1)       ; EXPTBL, slot of main ROM
                ld      hl,msx_idbyte
                call    msx_rdslt
                ei
                ld      hl,0
                rlca
                rl      l
                ret
