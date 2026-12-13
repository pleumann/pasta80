;
; PL0 built-in assembler functions
;

__cur_file      dw      0
__text_buf      dw      0
__exitcode      dw      0
;
; Some stuff shared between the routines
;

__buflen_default equ    126

__buffer        ds      32
__lasterror:    db      0               ; Pascal side: LastError in system.pas
__linemax:      db      __buflen_default
__linelen:      ds      1
__linebuf:      ds      128
;
; Boolean literals
;
__boolean1:     db      4,"True"
__boolean0:     db      5,"False"
__boolean_enum: db      2
                dw      __boolean0, __boolean1

;
; Signed 16 bit '=' check (with help from Ped7g)
;
; In:   HL (left), DE (right)
; Out:  A=0 if false, A=1 if true
;
__int16_eq0:    ld  de,0
__int16_eq:     xor a
                sbc hl,de
                ; add hl,de
                ret nz
                inc a
                ret

;
; Signed 16 bit '<>' check (with help from Ped7g)
;
; In:   HL (left), DE (right)
; Out:  A=0 if false, A=1 if true
;
__int16_neq0:   ld de,0
__int16_neq:    xor a
                sbc hl,de
                ; add hl,de
                ret z
                inc a
                ret

;
; Signed 16 bit 'lt' check (with help from Ped7g)
;
; In:   HL (left), DE (right)
; Out:  A=0 if false, A=1 if true
;
__int16_lt:     xor a
                sbc hl,de
                ; add hl,de
                jp pe,__int16_lt_of
                ret p
                inc a
                ret
__int16_lt_of:  ret m
                inc a
                ret

;
; Signed 16 bit '>=' check (with help from Ped7g)
;
; In:   HL (left), DE (right)
; Out:  A=0 if false, A=1 if true
;
__int16_geq:    xor a
                sbc hl,de
                ; add hl,de
                jp pe,__int16_geq_of
                ret m
                inc a
                ret
__int16_geq_of: ret p
                inc a
                ret

; Signed bc <= de <= hl check

__int16_case:   push    de
                call    __int16_geq
                pop     hl
                and     a
                ret     z
                push    hl
                ld      de,bc
                call    __int16_geq
                pop     de
                and     a
                ret     z
                inc     a
                ret

; Signed 16 bit left-shift
;
; Entry: HL (Number), E (number of Bits)
; Exit:  HL (Number)
__int_shl:      ld a,e
                and a
                ret z
                ld b,a
__int_shl1:
                sla l
                rl h
                djnz __int_shl1
                ret

; Signed 16 bit right-shift
;
; Entry: HL (Number), E (number of Bits)
; Exit:  HL (Number)
__int_shr:      ld a,e
                and a
                ret z
                ld b,a
__int_shr1:
                srl h
                rr l
                djnz __int_shr1
                ret

        ifdef   CPU_Z80N
                define MUL_DE mul       d,e
        endif
        ifdef   CPU_EZ80
                define MUL_DE db        $ed, $5c
        endif

        ifdef   MUL_DE
;
; 16 bit multiplication for Z80N/eZ80 (based on Ped's version)
;
; Entry:  HL (multiplicand), DE (multiplier)
; Exit:   HL (product)
; Uses:   AF, BC
;
__mul16:
                ld      c,e
                ld      e,l
                MUL_DE
                ld      a,e
                ld      e,c
                ld      d,h
                MUL_DE
                add     a,e
                ld      e,c
                ld      d,l
                MUL_DE
                add     a,d
                ld      h,a
                ld      l,e
                ret
        else
;
; Signed 16 bit multiplication (taken from Leventhal/Saville)
;
; Entry:  HL (multiplicand), DE (multiplier)
; Exit:   HL (product)
; Uses:   AF, BC
;
__mul16:        ld      c,l
                ld      b,h
                ld      hl,0
                ld      a,15
__mul16a:       sla     e
                rl      d
                jr      nc,__mul16b
                add     hl,bc
__mul16b:       add     hl,hl
                dec     a
                jr      nz,__mul16a
                or      d
                ret     p
                add     hl,bc
                ret
        endif

;
; Signed 16 bit division (taken from Leventhal/Saville)
;
; Entry:  HL (dividend), DE (divisor)
; Exit:   HL (quotient), DE (remainder), CF (div-by-zero)
; Uses:   AF, BC
;
__sdiv16:       ld      a,h
                ld      (__srem),a
                xor     d
                ld      (__squot),a
                ld      a,d
                or      a
                jp      p,__chkde
                sub     a
                sub     e
                ld      e,a
                sbc     a,a
                sub     d
                ld      d,a
__chkde:        ld      a,h
                or      a
                jp      p,__dodiv
                sub     a
                sub     l
                ld      l,a
                sbc     a,a
                sub     h
                ld      h,a
__dodiv:        call    __udiv16
                ret     c
                ld      a,(__squot)
                or      a
                jp      p,__dorem
                sub     a
                sub     l
                ld      l,a
                sbc     a,a
                sub     h
                ld      h,a
__dorem:        ld      a,(__srem)
                or      a
                ret     p
                sub     a
                sub     e
                ld      e,a
                sbc     a,a
                sub     d
                ld      d,a
                ret
__udiv16:       ld      a,e
                or      d
                jr      nz,__divide
                ld      hl,0
                ld      d,h
                ld      e,l
                scf
                ret
__divide:       ld      c,l
                ld      a,h
                ld      hl,0
                ld      b,16
                or      a
__dvloop:       rl      c
                rla
                rl      l
                rl      h
                push    hl
                sbc     hl,de
                ccf
                jr      c,__drop
                ex      (sp),hl
__drop:         inc     sp
                inc     sp
                djnz    __dvloop
                ex      de,hl
                rl      c
                ld      l,c
                rla
                ld      h,a
                or      a
                ret

__squot:        ds      1
__srem:         ds      1
__count:        ds      1

; Checked entry point for __sdiv16, used for the "div"/"mod" operators.
; __sdiv16 itself stays untouched (kept as in the original library, for
; historical reasons) -- it already signals division by zero via Carry on
; return, this just acts on it instead of leaving that to the caller.
__sdiv16c:      call    __sdiv16
                ret     nc

__div_by_zero:
                ld      hl,__div_by_zero_msg
                call    __puts
                jp      __done

__div_by_zero_msg:
                db 16,"Division by zero"

;
; Multiplication by 10
;
; Entry:  HL (multiplicand)
; Exit:   HL (product)
; Uses:   DE
;
__mul10:
                ex      hl,de
                add     hl,hl
                ld      de,hl
                add     hl,hl
                add     hl,hl
                add     hl,de
                ex      hl,de
                ret

;
; Division by 10 (taken from Z80 Heaven)
;
; Entry:  HL (dividend)
; Exit:   HL (quotient), A (remainder)
; Uses:   AF, BC
;
__div10:
                ld      bc,$0D0A
                xor     a
                add     hl,hl
                rla
                add     hl,hl
                rla
                add     hl,hl
                rla
__div10a:       add     hl,hl
                rla
                cp      c
                jr c,   __div10b
                sub c
                inc l
__div10b:       djnz __div10a
                ret

; Fallthrough intended
__abs16:
                bit     7,h
                ret     z

; Negation from Z80 Heaven
__neg16:
                xor     a
                sub     l
                ld      l,a
                sbc     a,a
                sub     h
                ld      h,a
                ret

;
;
;
;

__random:
    ex hl,de
    call __rand16
    res 7,h
    call __sdiv16
    ex hl,de
    ret

__random48:
    ex hl,de
    call __rand16
    push hl
    call __rand16
    push hl
    call __rand16
    pop de
    pop bc
    res 7,b
    ld   l,$81
    call FRAC
    ret

;#define smc    ;uncomment if you are using SMC
__rand16:
;;collaboration by Zeda with Runer112
;;160cc or 148cc if using SMC
;;26 bytes
;;cycle: 4,294,901,760 (almost 4.3 billion)
;#if defined(smc)
;seed1=$+1
;    ld hl,9999
;#else
    ld hl,(seed1)
;#endif
    ld b,h
    ld c,l
    add hl,hl
    add hl,hl
    inc l
    add hl,bc
    ld (seed1),hl
;#if defined(smc)
;seed2=$+1
;    ld hl,9999
;#else
    ld hl,(seed2)
;#endif
    add hl,hl
    sbc a,a
    and %00101101
    xor l
    ld l,a
    ld (seed2),hl
    add hl,bc
    ret
seed1:              dw 1234
seed2:              dw 5678

; String Compare Leventhal Saville P.290
;
; HL string 1
; DE string 2
; Result: Z=1, C=0 1<2
; Z =0, C=0 1>2
; Z=0, C=1 1<2


__strcmp:
        ld      a,(hl)
        ld      (__lens1),a
        ld      a,(de)
        ld      (__lens2),a
        cp      (hl)
        jr      c,__begcmp
        ld      a,(hl)
__begcmp:
        or      a
        jr      z,__cmplen
        ld      b,a
        ex      de,hl
__cmplp:
        inc     hl
        inc     de
        ld      a,(de)
        cp      (hl)
        ret     nz
        djnz    __cmplp
__cmplen:
        ld      a,(__lens1)
        ld      hl,__lens2
        cp      (hl)
        ret
__lens1:
        ds      1
__lens2:
        ds      1

; String concatenate
; HL = String 1, DE = String 2, B = max len, CF=1 if shortened
__strcat:
        ld      (__s1adr),hl
        push    bc
        ld      a,(hl)
        ld      (__s1len),a
        ld      c,a
        ld      b,0
        add     hl,bc
        inc     hl
        ld      a,(de)
        ld      (__s2len),A
        inc     de
        pop     bc
        ld      c,a
        ld      a,(__s1len)
        add     a,c
        jr      c,__toolng
        cp      b
        jr      z,__lenok
        jr      c,__lenok
__toolng:
        ld      a,255
        ld      (__strgov),a
        ld      a,(__s1len)
        ld      c,a
        ld      a,b
        sub     c
        ret     c
        ld      (__s2len),a
        ld      a,b
        ld      (__s1len),a
        jr      __docat
__lenok:
        ld      (__s1len),a
        sub     a
        ld      (__strgov),a
__docat:
        ld      a,(__s2len)
        or      a
        jr      z,__exit
        ld      c,a
        ld      b,0
        ex      de,hl
        ldir
__exit:
        ld      a,(__s1len)
        ld      hl,(__s1adr)
        ld      (hl),a
        ld      a,(__strgov)
        rra
        ret
__s1adr:
        ds      2
__s1len:
        ds      1
__s2len:
        ds      1
__strgov:
        ds      1

; String pos
__strpos:
        ld      (__string),hl
        ex      de,hl
        ld      a,(hl)
        or      a
        jr      z,__notfnd
        inc     hl
        ld      (__substg),hl
        ld      (__sublen),a
        ld      c,a
        ld      a,(de)
        or      a
        jr      z,__notfnd
        sub     c
        jr      c,__notfnd
        inc     a
        ld      b,a
        sub     a
        ld      (__index),a
__slp1:
        ld      hl,__index
        inc     (hl)
        ld      hl,__sublen
        ld      c,(hl)
        ld      hl,(__string)
        inc     hl
        ld      (__string),hl
        ld      de,(__substg)
__cmplp2:
        ld      a,(de)
        cp      (hl)
        jr      nz,__slp2
        dec     c
        jr      z,__found
        inc     hl
        inc     de
        jr      __cmplp2
__slp2:
        djnz    __slp1
        jr      __notfnd
__found:
        ld      a,(__index)
        ret
__notfnd:
        sub     a
        ret
__string:
        ds      2
__substg:
        ds      2
__slen:
        ds      1
__sublen:
        ds      1
__index:
        ds      1


; strcpy
__strcpy:
        ld      (__maxlen),a
        sub     a
        ld      (de),a
        ld      (__cpyerr),a
        or      b
        ret     z
        ld      a,(__maxlen)
        or      a
        jr      z,__erexit
        ld      a,c
        or      a
        jr      z,__erexit
        ld      a,(hl)
        cp      c
        ret     c
        ld      a,c
        add     a,b
        jr      c,__recalc
        dec     a
        cp      (hl)
        jr      c,__cnt1ok
        jr      z,__cnt1ok
__recalc:
        ld      a,255
        ld      (__cpyerr),a
        ld      a,(hl)
        sub     c
        inc     a
        ld      b,a
__cnt1ok:
        ld      a,(__maxlen)
        cp      b
        jr      nc,__cnt2ok
        ld      b,a
        ld      a,255
        ld      (__cpyerr),a
__cnt2ok:
        ld      a,b
        or      a
        jr      z,__erexit
        ld      b,0
        add     hl,bc
        ld      (de),a
        ld      c,a
        inc     de
        ldir
        ld      a,(__cpyerr)
__okexit:
        or      a
        ret     z
__erexit:
        scf
        ret
__maxlen:
        ds      1
__cpyerr:
        ds      1

;Insert
__strins:
        sub     a
        ld      (__inserr),a
        ld      a,(de)
        or      a
        ret     z
__idx0:
        ld      a,c
        or      a
        scf
        ret     z
__chklen:
        ld      a,(de)
        add     a,(hl)
        jr      c,__trunc
        cp      b
        ld      a,(de)
        jr      c,__idxlen
        jr      z,__idxlen
__trunc:
        ld      a,255
        ld      (__inserr),a
        ld      a,b
        sub     (hl)
        ret     c
        scf
        ret     z
__idxlen:
        ld      b,a
        ld      a,(hl)
        cp      c
        jr      nc,__lenok2
        ld      c,a
        add     a,b
        ld      (hl),a
        ex      de,hl
        ld      a,c
        inc     a
        add     a,e
        ld      e,a
        jr      nc,__idxl1
        inc     d
__idxl1:
        ld      a,255
        ld      (__inserr),a
        jr      __mvesub
__lenok2:
        push    bc
        push    de
        ld      e,a
        ld      d,0
        add     a,b
        ld      (hl),a
        ld      a,e
        sub     c
        inc     a
        add     hl,de
        ld      e,l
        ld      d,h
        ld      c,b
        ld      b,0
        add     hl,bc
        ex      de,hl
        ld      c,a
        lddr
        ex      de,hl
        inc     de
        pop     hl
        pop     bc
__mvesub:
        inc     hl
        ld      c,b
        ld      b,0
        ldir
        ld      a,(__inserr)
        rra
        ret
__inserr:
        ds      1

; Delete
__strdel:
        sub     a
        ld      (__delerr),a
        or      b
        ret     z
        ld      a,c
        or      a
        scf
        ret     z
        ld      a,(hl)
        cp      c
        ret     c
        ld      a,c
        add     a,b
        jr      c,__trunc2
        ld      e,a
        dec     a
        cp      (hl)
        jr      c,__cntok
        jr      z,__trunc2
        ld      a,255
        ld      (__delerr),a
__trunc2:
        ld      a,c
        dec     a
        ld      (hl),a
        ld      a,(__delerr)
        rra
        ret
__cntok:
        ld      a,(hl)
        ld      d,a
        sub     b
        ld      (hl),a
        ld      a,d
        sub     e
        inc     a
        push    hl
        ld      b,0
        add     hl,bc
        ex      (sp),hl
        ld      d,0
        add     hl,de
        pop     de
        ld      c,a
        ldir
__okexit2:
        or      a
        ret
__delerr:
        ds      1
;
; String "equal" check. Arguments and result on stack.
;
; Entry:    -
; Exit:     -
; Uses:     HL,DE,BC,AF
;
__streq:
        ld      hl,258
        add     hl,sp
        ld      de,hl
        dec     h
__streqnosp:
        ld      a,(de)
        cp      (hl)
        jr      nz,__streq0     ; Fast track if lengths differ
        call    __strcmp
        jr      z,__streq1
__streq0:
        ld      de,0

;        ld      (hl),de
        ret
__streq1:
        ld      de,1
;        ld      (hl),de
;        ld      a,1
        ret

;
; String "less than" check. Arguments and result on stack.
;
; Entry:    -
; Exit:     -
; Uses:     HL,DE,BC,AF
;
__strlt:
        ld      hl,258
        add     hl,sp
        ld      de,hl
        dec     d
        call    __strcmp
        jr      c,__strlt1
__strlt0:
;        ld      a,0
        ld      de,0
;        ld      (hl),de
        ret
__strlt1:
        ld      de,1
;        ld      (hl),de
;        ld      a,1
        ret

;
; String "less than or equal" check. Arguments and result on stack.
;
; Entry:    -
; Exit:     -
; Uses:     HL,DE,BC,AF
;
__strleq:
        ld      hl,258
        add     hl,sp
        ld      de,hl
        dec     d
        call    __strcmp
        jr      z,__strleq1
        jr      c,__strleq1
__strleq0:
        ld      de,0
;        ld      (hl),de
;        ld      a,0
        ret
__strleq1:
        ld      de,1
;        ld      (hl),de
;        ld      a,1
        ret

; Concat
__stradd:
        ld      hl,258
        add     hl,sp
        ld      de,hl
        dec     d
        ld      b,255
        call    __strcat
        ret

__pos:
        ld      hl,514
        add     hl,sp
        push    hl
        dec     h
        ld      de,hl
        dec     d
        ex      de,hl
        call    __strpos
        pop     hl
        ld      (hl),a
        inc     hl
        ld      (hl),0
        ret

; String routine wrappers
;
; Checked for a bad Start: TP 3.0 aborts on Copy/Insert/Delete with a zero
; index (Error 11), TP 5.0 instead silently clamps or misbehaves depending
; on the routine. __strcpy/__strins/__strdel each already signal Start=0
; via carry internally, but that same flag doubles as "result was clamped"
; further down in those routines, which is not an error -- so it cannot be
; checked generically after the call. Testing Start in the wrappers instead
; targets exactly the bad values and leaves the historical routines alone.

; Copy is an ordinary function that receives all its arguments via the stack.
;
; Start is an Integer, so it arrives as two bytes while the routines below
; only ever look at the low one. Passing the high byte through __idxchk as
; well is what keeps Copy(S, 300, 3) from quietly meaning Copy(S, 44, 3),
; and Insert(T, S, -1) from meaning Insert(T, S, 255).
__copy:
        ld      hl,2
        add     hl,sp
        ld      b,(hl)
        inc     hl
        inc     hl
        ld      c,(hl)
        inc     hl
        ld      a,(hl)
        call    __idxchk
        inc     hl
        ld      de,hl
        inc     d
        ld      a,255
        call    __strcpy
        ret

; Insert is a magic procedure (see ParseBuiltInProcedure). The destination's
; declared capacity is a compile-time constant and arrives in B rather than
; on the stack.
;
; In:    B = capacity of the destination
; Stack: return address, start, dest address, source string.
__insert:
        ld      hl,2
        add     hl,sp
        ld      c,(hl)
        inc     hl
        ld      a,(hl)
        call    __idxchk
        inc     hl
        ld      a,(hl)
        inc     hl
        ld      de,hl
        ld      h,(hl)
        ld      l,a
        inc     de
        jp      __strins

; Delete is a magic procedure (see ParseBuiltInProcedure) and cleans up its
; own arguments, so the call site emits none. Popping them is both shorter
; and simpler than reaching past the return address with an index: "ex
; (sp),hl" swaps the return address in for the last one, leaving the stack
; ready for the tail call into __strdel.
;
; Stack on entry: return address, count, start, string address.
__delete:
        pop     hl
        pop     bc                      ; Count in C
        pop     de                      ; Start in DE
        ex      (sp),hl                 ; HL = string, return address back
        ld      b,c
        ld      c,e
        ld      a,d
        call    __idxchk
        jp      __strdel

; String index checking subroutine.
;
; In:  A = high byte of Start, C = its low byte. Returns with both intact
; if Start is a valid string index, aborts the program if it is not. Only
; 1..255 can address a character, so anything with a high byte set is out,
; and so is zero -- which covers negative values too, they show up here as
; $FFxx and would otherwise pass for 255 and below.
__idxchk:
        or      a
        jp      nz,__idxerr
        or      c
        ret     nz
__idxerr:
        ld      hl,__idxerr_message
        call    __puts
        jp      __done
__idxerr_message:
        db      20,"Invalid string index"

;
; Pascal "Val" magic procedure. All arguments on the stack.
;
; Shared variables, set by __val_init:
;   __val_astr: address of the string's length byte on the stack
;   __val_aval: address of the result variable
;   __val_aerr: address of the error variable
;
__val_astr:     dw      0
__val_aval:     dw      0
__val_aerr:     dw      0
__val_atab:     dw      0

;
; __val_init: pop and save arguments, return to caller.
; Pops: ret-addr, err-addr, val-addr (both from Pascal call).
;
; Terminating the string and rejecting an empty one both used to happen here
; as well. They now live in __conv_prep, which every caller goes through
; anyway -- one place instead of three, and the contract sits where the
; converters actually rely on it rather than being implicit in each caller.
;
__val_init:
        pop     bc
        pop     de
        pop     hl
        ld      (__val_aerr),hl
        xor     a
        ld      (hl),a          ; Clear error variable (lo)
        inc     hl
        ld      (hl),a          ; Clear error variable (hi)
        pop     hl
        ld      (__val_aval),hl
        ld      hl,0
        add     hl,sp
        ld      (__val_astr),hl
        push    de
        push    bc
        ret

;
; __val_set_err: store A as the error position in __val_aerr, then fall through
;               to __val_exit. Clobbers HL.
;
__val_set_err:
        ld      hl,(__val_aerr)
        ld      (hl),a
        inc     hl
        ld      (hl),0

;
; __val_exit: discard the 256-byte string from the stack and return.
;
__val_exit:
        pop     de
        ld      hl,256
        add     hl,sp
        ld      sp,hl
        push    de
        neg
        ret


;
; Val's own entry points: __val_init sorts out the stack arguments, then the
; work is the same shared conversion the readers use. A non-zero result is an
; error position, which __val_set_err writes into the caller's error variable
; (and __val_exit turns into Carry for the two-argument form).
;
__val_int:      call    __val_init
                ld      hl,(__val_astr)
                ld      de,(__val_aval)
                call    __conv_int
                jr      c,__val_set_err
                jr      __val_exit

__val_float:    call    __val_init
                ld      hl,(__val_astr)
                ld      de,(__val_aval)
                call    __conv_real
                jr      c,__val_set_err
                jr      __val_exit

; string on stack, de=table (first byte = count), a contains code if found, 255 if not
__val_enum:     ld      (__val_atab),de ; Save table address before __val_init clobbers DE
                call    __val_init      ; Pop err/val/str, null-terminate string
                ld      hl,(__val_astr) ; HL = Pascal string (length byte on stack)
                ld      de,(__val_atab) ; DE = enum table
                call    __atoe          ; Search: D=0,E=code (found) or DE=257 (not found)
                ld      a,d
                and     a
                jp      nz,__val_enum1  ; Not found -> set error

                ld      hl,(__val_aval)
                ld      (hl),e          ; Store enum code (lo)
                jp      __val_exit

__val_enum1:    ld      a,1             ; Error always at position 1 (no partial match possible)
                jp      __val_set_err   ; Store error and exit (jp, not call - stack must be clean)

__val_dummy:    dw      0

__val_error:    ld      hl,__val_err_msg
                call    __puts
                jp      __done
__val_err_msg:  db      12,"Format error"
;
; String length. Arguments and result on stack.
;
; Entry:    -
; Exit:     -
; Uses:     HL,DE
;
__length:
        ld      hl,2
        add     hl,sp
        ld      d,0
        ld      e,(hl)
        inc     h
        ld      (hl),de
        ret

;
; Clamp the length byte of the string on top of the stack to max length A.
; Used when assigning or passing a wider string type to a narrower one.
; A = MaxLen (= declared string length, i.e. string[N] -> A = N).
; The string sits at SP+2 (SP+0 and SP+1 are the return address).
;
__strclamp:
        ld      hl,2
        add     hl,sp
        cp      (hl)
        ret     nc
        ld      (hl),a
        ret

;
; Load string from HL to stack, return properly.
;
__loadstr:
        pop     bc
        ex      de,hl
        ld      hl,-256
        add     hl,sp
        ld      sp,hl
        ex      de,hl
        push    bc
        ld      a,255
        call    __movestr
        ret

;
; Store string of max length A from stack to address, cleanup stack, return properly.
;
__storestr:
        ld      hl,258
        add     hl,sp
        ld      de,(hl)
        dec     h
        call    __movestr
        pop     bc
        ld      hl,258
        add     hl,sp
        ld      sp,hl
        push    bc
        ret

;
; Move string of max length A from HL to DE, bypassing the stack.
;
__movestr:
        ld      b,(hl)
        cp      b
        jp      c,__movestr_1
        ld      a,b
__movestr_1:
        ld      (de),a
        and     a
        ret     z
        inc     hl
        inc     de
        ld      b,0
        ld      c,a
        ldir
        ret

__mkstr:        pop     de
                ld      hl,-256
                add     hl,sp
                ld      sp,hl
                ex      de,hl
                jp      (hl)

__rmstr:        pop     de
                ld      hl,256
                add     hl,sp
                ld      sp,hl
                ex      de,hl
                jp      (hl)

__char2str:     ld      b,e
                pop     de
                ld      hl,-254
                add     hl,sp
                ld      sp,hl
                ld      c,1
                push    bc
                ex      de,hl
                jp      (hl)

__load16:       pop     de
                ex      de,hl
                ld      (__load16ret),hl
                and     a
                sbc     hl,hl
                sbc     hl,bc
                add     hl,sp
                ld      sp,hl
                ex      de,hl
                ldir
                ld      hl,(__load16ret)
                jp      (hl)
__load16ret:    ds      2

__store16:      pop     hl
                ld      (__store16ret),hl
                ld      hl,bc
                add     hl,sp
                ld      de,(hl)
                ld      hl,0
                add     hl,sp
                ldir
                ld      sp,hl
                pop     hl
                ld      hl,(__store16ret)
                jp      (hl)
__store16ret:   ds      2

__inc16:        inc     (hl)
                ret     nz
                inc     hl
                inc     (hl)
                ret

__inc16by:      ld      e,(hl)
                inc     hl
                ld      d,(hl)
                ex      de,hl
                add     hl,bc
                ex      de,hl
                ld      (hl),d
                dec     hl
                ld      (hl),e
                ret

__dec16:        ld      a,(hl)
                sub     1
                ld      (hl),a
                ret     nc
                inc     hl
                dec     (hl)
                ret

__dec16by:      ld      e,(hl)
                inc     hl
                ld      d,(hl)
                ex      de,hl
                and     a
                sbc     hl,bc
                ex      de,hl
                ld      (hl),d
                dec     hl
                ld      (hl),e
                ret

                include "math48.asm"

; Checked wrappers around the four math48 binary operations. Same calling
; convention as the underlying routine, but each of these aborts with an
; error instead of signaling the error condition in the carry flag.
; Wrapping instead of checking carry at every call site keeps the cost to
; one call c,__matherr" per routine total, rather than 3 extra bytes at
; every single floating point operation in the generated program.
__fpadd:        call    FPADD
                ret     nc
                jr      __matherr

__fpsub:        call    FPSUB
                ret     nc
                jr      __matherr

__fpmul:        call    FPMUL
                ret     nc
                jr      __matherr

__fpdiv:        call    FPDIV
                ret     nc
                jp      z,__div_by_zero
                jr      __matherr

; EXP sets carry when the result leaves the Real range, in either direction:
; a large negative argument overflows the intermediate 2^Y before the
; reciprocal is taken. TP3 stops with a run-time error in both cases.
__exp:          call    EXP
                ret     nc
                jr      __matherr

; TAN computes SIN(X)/COS(X) internally via a plain FPDIV, and nothing in
; between there and TAN's own return touches the flags -- so this has the
; exact same Carry/Carry+Zero split as __fpdiv above: Cos(X) = 0 exactly
; (X at a singularity) signals Division by zero, X merely close to one
; signals a Real overflow instead.
__tan:          call    TAN
                ret     nc
                jp      z,__div_by_zero

__matherr:      ld      hl,__matherr_message
                call    __puts
                jp      __done
__matherr_message:
                db      13,"Real overflow"

; Same idea, but for math48 functions that flag an out-of-domain argument
; (Sqrt of a negative number, Ln/Log of a non-positive number) rather than
; an overflow -- SQR and LN already set carry for exactly these cases, LOG
; already passes LN's carry through via "ret c".
__sqrt:         call    SQR
                ret     nc
                jr      __fpinvalid

__ln:           call    LN
                ret     nc
                jr      __fpinvalid

__log:          call    LOG
                ret     nc
                jr      __fpinvalid

; Trunc: FIX (math48.asm) already carries a clean Carry flag on every
; return path -- the EX AF,AF' right before its final "positive" return
; restores the flags saved before the shift loop, so Carry is only ever
; set on genuine EXP>15 overflow. TP5 reports this as "Invalid floating
; point operation" too (same as Sqrt/Ln/Log's domain errors), so this
; reuses __fpinvalid rather than getting its own message.
__intfix:       call    FIX
                ret     nc

__fpinvalid:    ld      hl,__fpinvalid_message
                call    __puts
                jp      __done
__fpinvalid_message:
                db      32,"Invalid floating point operation"

                macro constfp xx,yy,zz
                        ld      hl,xx
                        ld      de,yy
                        ld      bc,zz
                endm

                macro pushfp
                        push    bc
                        push    de
                        push    hl
                endm

                macro popfp
                        pop     hl
                        pop     de
                        pop     bc
                endm

; Load FP at address HL into BCDEHL
__loadfp:
        push    ix
        push    hl
        pop     ix
        ld      l,(ix+0)
        ld      h,(ix+1)
        ld      e,(ix+2)
        ld      d,(ix+3)
        ld      c,(ix+4)
        ld      b,(ix+5)
        pop     ix
        ret

; Store FP into BCDEHL into address HL
__storefp:
        push    ix
        push    hl
        pop     ix
        exx
        ld      (ix+0),l
        ld      (ix+1),h
        ld      (ix+2),e
        ld      (ix+3),d
        ld      (ix+4),c
        ld      (ix+5),b
        pop     ix
        ret

__flteq:
        call    CMP
        jr      z,__flteq1
__flteq0:
        ld      de,0
        ret
__flteq1:
        ld      de,1
        ret

__fltlt:
        call    CMP
        jr      c,__fltlt1
__fltlt0:
        ld      de,0
        ret
__fltlt1:
        ld      de,1
        ret

__fltleq:
        call    CMP
        jr      c,__fltleq1
        jr      z,__fltleq1
__fltleq0:
        ld      de,0
        ret
__fltleq1:
        ld      de,1
        ret

__fltpwr2:
        call    EQUAL
        call    FPMUL
        ret

__fltrnd:
        exx
        ld      hl,$0080
        ld      de,$0000
        ld      bc,$0000
        exx
        bit     7,b
        jr      nz,__fltrnd_neg
        call    __fpadd
        jp      __intfix
__fltrnd_neg:
        call    __fpsub
        jp      __intfix

__atof:
        push    ix
        push    af
        push    hl
        push    hl
        pop     ix
;        inc     ix
        call    CNVN
        exx
        ld      c,0             ; keep CNVN's carry (number out of range)
        rl      c
        push    ix
        pop     hl
        pop     de
        and     a
        sbc     hl,de
        pop     af
        sub     l
        ld      b,a
        pop     ix
        rr      c
        ret

    ifdef SYS_CPM

;
; Disables interrupts and remembers whether they were enabled before, so
; __inton only turns them back on if they were. On CP/M, interrupts may be
; on (RC2014 serial input, for example) or off on purpose, with no handler at
; $0038 (CP/M on the Spectrum +3, for example), so the RTL must not change
; that state. On the other targets they are always on, and a plain di/ei is
; fine. "ld a,i" copies IFF2 into P/V, but on NMOS Z80s it reads "off" if an
; interrupt is accepted while it executes, so "off" is read twice. The state
; is kept in a global byte, not on the stack, so calls must not nest. In
; farcall they don't: each __inton comes before the jump to the callee or
; back to the caller, and the stacks are swapped in between, so the stack
; isn't an option there anyway.
;
; Entry:  -
; Exit:   -
; Uses:   - (all registers and flags preserved)
;
__intoff:
        push    af
        ld      a,i
        jp      pe,__intoff1
        ld      a,i
__intoff1:
        di
        ld      a,0
        jp      po,__intoff2
        inc     a
__intoff2:
        ld      (__intstate),a
        pop     af
        ret

;
; Enables interrupts again if they were enabled before __intoff.
;
; Entry:  -
; Exit:   -
; Uses:   - (all registers and flags preserved)
;
__inton:
        push    af
        ld      a,(__intstate)
        or      a
        jr      z,__inton1
        ei
__inton1:
        pop     af
        ret

__intstate:
        db      0

    endif

; FSTRR only fails in fixed-point format, when the integer part needs more
; than the 15 characters (sign included) math48 has room for. TP3 has no such
; limit; rather than print an error, fall back to the default exponential
; format, which cannot fail. FSTRR restores all registers, IX included. It
; uses IY, which must always point to the system variables on the Spectrum,
; so interrupts are off meanwhile (except on CP/M, where IY is free).
__ftoa:
        push    ix
        ld      ix,__ftoatmp + 1
__ftoa_again:
    ifndef SYS_CPM
        di
    endif
        call    FSTRR
    ifndef SYS_CPM
        ei
    endif
        jr      nc,__ftoaok
        exx
        ld      hl,$090d
        exx
        jr      __ftoa_again
__ftoaok:
        ld      ix,__ftoatmp
        ld      b,255
__ftoalp:
        inc     ix
        inc     b
        ld      a,(ix)
        cp      0
        jr      nz, __ftoalp
        ld      a,b
        ld      (__ftoatmp),a
        ld      hl,__ftoatmp
        pop     ix
        ret
__ftoatmp:
        db 31,  "                                "

; Builds the math48 format for fixed-point output with A decimals, in HL of
; the current register set. math48 does at most 15 decimals, so more than
; that are capped. More than 24 or a negative count select the exponential
; format, as in TP3.
__fix_format:
        ld      hl,$090d
        cp      25
        ret     nc
        cp      16
        jr      c,__fix_format_1
        ld      a,15
__fix_format_1:
        or      $f0
        ld      h,a
        ld      l,$0a
        ret

__putf:
        exx
        ld      hl,$090d
        exx
        call __ftoa
        call __puts
        ret

__putf_exp:
        exx
        push    bc
        ld      a,c
        cp      $09
        jr      nc,__putf_exp_0
        ld      a,1
        jr      __putf_exp_1
__putf_exp_0:
        sub     $07
        cp      $0a
        jp      c,__putf_exp_1

        ld      a,$09
__putf_exp_1:
        ld      h,a
        ld      l,$0d
        exx
        call    __ftoa
        pop     bc
        call    __puts_fmt
        ret

__putf_fix:
        exx
        push    de
        ld      a,c
        call    __fix_format
        exx
        call    __ftoa
        pop     bc
        call    __puts_fmt
        ret

; ========================================================================
; Set support
; ========================================================================

; Set index to offset
; Entry A index
; Exit DE offset of byte (D always 0), A correct bit set
; Uses:  HL (Z80N version only, but always restored)
__setoff:
        ifdef   CPU_Z80N
        ; Fast version using Ped's PIXELAD/SETAE/MIRROR trick. HL is the
        ; caller's set base address and must survive, hence the push/pop.
        push    hl
        ld      e,a
        ld      d,0
        db      $ed,$94     ; pixelad, HL = $4000 + (A >> 3)
        db      $ed,$95     ; setae, A = MSB-first bit mask for A
        db      $ed,$24     ; mirror, A = LSB-first bit mask for A
        ld      e,l         ; E = A >> 3 (H stays $40, no carry into it)
        pop     hl
        ret
        else
        ; Ordinary version for any Z80 CPU.
        ld      e,a
        srl     e
        srl     e
        srl     e
;        inc     e
;        inc     e
        ld      d,a
        ld      a,1
        bit     0,d
        jr      z,__setoff1
        sla     a
__setoff1:
        bit     1,d
        jr      z,__setoff2
        sla     a
        sla     a
__setoff2:
        bit     2,d
        jr      z,__setoff3
        sla     a
        sla     a
        sla     a
        sla     a
__setoff3:
        ld      d,0
        ret
        endif

;
; Set membership test
;
; Entry: (SP+2) 32 bytes set, (SP+34) 1 byte element
; Exit:  DE=1 if element in set, 0 otherwise
; Uses:  AF, HL, DE, BC
;
__setmember:
        ld      hl,34
        add     hl,sp
        ld      a,(hl)
        call    __setoff
        ld      hl,2
        add     hl,de
        ld      de,0
        add     hl,sp
        and     (hl)
        ret     z
        ld      de,1
        ret

__setinclude:
        ld      a,e
        call    __setoff
        add     hl,de
        or      (hl)
        ld      (hl),a
        ret

__setexclude:
        ld      a,e
        call    __setoff
        add     hl,de
        xor     255
        and     (hl)
        ld      (hl),a
        ret

__set_empty:
        pop     de
        ld      hl,0
        ld      b,16
__set_empty_loop:
        push    hl
        djnz    __set_empty_loop
        ex      de,hl
        jp      (hl)

__setinclude_range:
        ld      a,c
        sub     e
        ret     c

        ld      b,a
        ld      c,e
        inc     b

        ld      (__setinclude_range_base),hl

__setinclude_range_loop:
        ld      a,c
        inc     c
        ld      hl,(__setinclude_range_base)
        call    __setoff
        add     hl,de
        or      (hl)
        ld      (hl),a
        djnz    __setinclude_range_loop
        ret
__setinclude_range_base:
        dw      0

;
; Superset of two sets
;
; Entry: (SP+2) 32 bytes set 2, (SP+34) 32 byte set 1
; Exit:  Result in set 2, SP is unchanged
; Uses:  AF, HL, DE, BC
;
__setadd:
        ld      hl,2
        add     hl,sp
        ld      de,hl
        ld      bc,32
        add     hl,bc
        ld      b,c
__setadd1:
        ld      a,(de)
        or      (hl)
        ld      (hl),a
        inc     hl
        inc     de
        djnz    __setadd1
        ret

;
; Difference of two sets
;
; Entry: (SP+2) 32 bytes set 2, (SP+34) 32 byte set 1
; Exit:  Result in set 1, SP is unchanged
; Uses:  AF, HL, DE, BC
;
__setsub:
        ld      hl,2
        add     hl,sp
        ld      de,hl
        ld      bc,32
        add     hl,bc
        ld      b,c
__setsub1:
        ld      a,(de)
        xor     255
        and     (hl)
        ld      (hl),a
        inc     hl
        inc     de
        djnz    __setsub1
        ret

;
; Intersection of two sets
;
; Entry: (SP+2) 32 bytes set 2, (SP+34) 32 byte set 1
; Exit:  Result in set 1, SP is unchanged
; Uses:  AF, HL, DE, BC
;
__setmul:
        ld      hl,2
        add     hl,sp
        ld      de,hl
        ld      bc,32
        add     hl,bc
        ld      b,c
__setmul1:
        ld      a,(de)
        and     (hl)
        ld      (hl),a
        inc     hl
        inc     de
        djnz    __setmul1
        ret

;
; Set equality test (i.e. set 1 = set 2)
;
; Entry: (SP+2) 32 bytes set 2, (SP+34) 32 byte set 1
; Exit:  DE=1 if equal, 0 otherwise, SP is unchanged
; Uses:  AF, HL, DE, BC
;
__seteq:
        ld      hl,2
        add     hl,sp
        ld      de,hl
        ld      bc,32
        add     hl,bc
        ld      b,c
__seteq1:
        ld      a,(de)
        cp      (hl)
        jr      nz,__seteq2
        inc     hl
        inc     de
        djnz    __seteq1
        ld      de,1
        ret
__seteq2:
        ld      de,0
        ret

;
; Subset-or-equal test (i.e. set 1 <= set 2)
;
; Entry: (SP+2) 32 bytes set 2, (SP+34) 32 byte set 1
; Exit:  DE=1 if set 1 <= set 2, 0 otherwise, SP is unchanged
; Uses:  AF, HL, DE, BC
;
__setleq:
        ld      hl,2
        add     hl,sp
        ld      de,hl
        ld      bc,32
        add     hl,bc
        ld      b,c
__setleq1:
        ld      a,(de)
        ld      c,a
        or      (hl)
        cp      c
        jr      nz,__setleq2
        inc     hl
        inc     de
        djnz    __setleq1
        ld      de,1
        ret
__setleq2:
        ld      de,0
        ret

;
; Superset-or-equal test (i.e. set 1 >= set 2)
;
; Entry: (SP+2) 32 bytes set 2, (SP+34) 32 byte set 1
; Exit:  DE=1 if set 1 >= set 2, 0 otherwise, SP is unchanged
; Uses:  AF, HL, DE, BC
;
__setgeq:
        ld      hl,2
        add     hl,sp
        ld      de,hl
        ld      bc,32
        add     hl,bc
        ex      de,hl           ; Swap arguments
        ld      b,c
        jr      __setleq1       ; Let __setleq do the actual work

; +  ... a := a or b
; -  ... a := a and not b
; *  ... a := a and b

; =  ... a = b
; >= ... a or b = a
; <= ... a or b = b

; Include shared with in
; Exclude shared with in


__conout:       equ     __putc

__lineptr:      ds      2

__blanks:       ld      hl,(__lineptr)
__blanks1:      ld      a,(hl)
                cp      '!'
                ret     nc
                cp      0
                ret     z
                inc     hl
                ld      (__lineptr),hl
                jr      __blanks1

WORD:
__word:         ld      hl,(__lineptr)
                ld      de,__buffer + 1
                ld      b,30
                ld      c,0
__word1:        ld      a,(hl)
                ld      (de),a
                inc     de
                cp      '!'
                jr      c, __word2
                inc     hl
                inc     c
                djnz    __word1
__word2:        ld      (__lineptr),hl
                ld      a,c
                ld      (__buffer),a
                ret

; __word has already put the real word length into (__buffer); pass that to
; __atoi instead of a fixed digit cap, so B (remaining characters) means the
; same here as it does in __val_int: anything left over is invalid input.
; Both failure exits go through __buf_fail, which records the problem in
; LastError -- see there for why Read reports and Val throws.
; Reading a value happens in three pieces: fetch a length-prefixed string,
; convert it, store the result. The console readers fetch into __buffer via
; __word, the text-file readers in rtl/files.pas fill the same buffer, and
; Val brings its own string -- but from __conv_* downwards it is all one path.
;
; __conv_int / __conv_real / __conv_enum
;   In:  HL = length-prefixed string, DE = destination, BC = enum table
;   Out: A = 0, CF = 0 on success, destination written;
;        A = error position, CF = 1 otherwise, destination left alone.
;
; __buf_* are the entry points for the two readers, which have the string in
; __buffer and pass the destination in HL (and the table in DE), so they only
; have to shuffle registers before dropping into the shared core.
;
__getn:         push    hl              ; __word clobbers HL, so the
                call    __blanks        ; destination has to be parked
                call    __word
                pop     hl
__buf_int:      ex      de,hl           ; DE = destination
                ld      hl,__buffer
                call    __conv_int
                ret     nc
                jr      __buf_fail

__getr:         push    hl
                call    __blanks
                call    __word
                pop     hl
__buf_real:     ex      de,hl
                ld      hl,__buffer
                call    __conv_real
                ret     nc
                jr      __buf_fail

__gete:         push    hl
                push    de
                call    __blanks
                call    __word
                pop     de
                pop     hl
__buf_enum:     ld      b,d             ; BC = table
                ld      c,e
                ex      de,hl           ; DE = destination
                ld      hl,__buffer
                call    __conv_enum
                ret     nc
                jr      __buf_fail

; A bad number from Read is an I/O error, not an unconditional abort: it goes
; into LastError so that {$i-} can catch it via IOResult, exactly like a disk
; error. Under {$i+} the compiler follows every Read with a BDosThrow, which
; is where the program actually stops. 255 is outside the ranges BDOS, esxDOS
; and MOS use for their own codes.
;
__buf_fail:     ld      a,255
                ld      (__lasterror),a
                ret

;
; Shared prologue: reject an empty string and anything longer than 31
; characters, then terminate the string for CNVN's benefit -- it scans for a
; non-digit rather than counting, so it needs the byte behind the text. The
; 31 limit is what makes writing that byte safe without asking who owns the
; memory: __word never produces more than 30, and Val's argument is a 256
; byte stack copy. No Integer, Real or identifier needs more room anyway.
;
; Out: ZF=1 and A=0 to carry on, otherwise A = error position.
;
__conv_prep:    ld      a,(hl)
                and     a
                jr      z,__conv_empty
                cp      32
                jr      nc,__conv_long
                push    hl
                push    bc
                ld      c,a
                ld      b,0
                inc     hl
                add     hl,bc
                ld      (hl),0
                pop     bc
                pop     hl
                xor     a
                ret
__conv_empty:   ld      a,1             ; Nothing to convert
                and     a               ; ld a,n leaves the flags alone, and
                ret                     ; the caller branches on ZF
__conv_long:    ld      a,32            ; First position beyond what we take
                and     a
                ret

; Turns "characters left over" into an error position, or 0 if none are.
; In: B = unconsumed count, HL = string.  Out: A, ZF, CF as for __conv_*.
__conv_left:    ld      a,b
                and     a
                ret     z
                ld      a,(hl)          ; length
                sub     b
                inc     a               ; position of the first bad character
                ret

; The last character has to be a digit or a dot. Neither converter catches
; this on its own: __atoi happily consumes a lone '-' and reports everything
; used up, and CNVN would accept a trailing 'E'. "100." stays legal.
; In: HL = string.  Out: ZF=1 to carry on, else A = position just past it.
;
__conv_last:    push    hl
                push    de              ; DE is the destination, keep it
                ld      a,(hl)
                ld      e,a
                ld      d,0
                add     hl,de
                ld      a,(hl)
                pop     de
                pop     hl
                cp      '.'
                jr      z,__conv_last1
                sub     '0'
                cp      10
                jr      c,__conv_last1
                ld      a,(hl)
                inc     a
                and     a               ; ZF=0, A = length + 1
                ret
__conv_last1:   xor     a
                ret

__conv_int:     call    __conv_prep
                jr      nz,__conv_fail
                push    de              ; destination
                ld      a,(hl)
                push    hl
                inc     hl
                call    __atoi
                pop     hl              ; HL = string
                call    __conv_left     ; leftover characters win: they give
                jr      nz,__conv_int1  ; the exact position of the first bad
                call    __conv_last     ; one, so only ask about the last
__conv_int1:    pop     hl              ; character when nothing is left
                jr      nz,__conv_fail
                ld      (hl),de
                ret                     ; A = 0, CF = 0

__conv_real:    call    __conv_prep
                jr      nz,__conv_fail
                push    de
                ld      a,(hl)
                push    hl
                inc     hl
                call    __atof          ; leaves the alternate register set
                pop     hl
                jr      nc,__conv_real0
                ld      a,b             ; CNVN rejected it: leftover characters
                and     a               ; still give the position, but if all
                jr      nz,__conv_real0 ; were used up the number is out of
                ld      a,(hl)          ; range, which TP3 reports as the
                inc     a               ; position just past the string
                jr      __conv_real1
__conv_real0:   call    __conv_left
                jr      nz,__conv_real1
                call    __conv_last
__conv_real1:   pop     hl
                jr      nz,__conv_realbad
                call    __storefp       ; switches the set back
                xor     a
                ret
__conv_realbad: exx                     ; __storefp would have done this, but
                jr      __conv_fail     ; we are bailing out before it

__conv_enum:    call    __conv_prep
                jr      nz,__conv_fail
                push    de
                push    bc
                pop     de              ; DE = table, HL = string
                call    __atoe
                pop     hl              ; HL = destination
                ld      a,d
                and     a
                jr      nz,__conv_notfound
                ld      (hl),e
                xor     a
                ret
__conv_notfound:
                ld      a,1
__conv_fail:    scf
                ret

__getc:         push    hl
                ld      hl,(__lineptr)
                ld      a,(hl)
                pop     de
                ld      (de),a
                cp      ' '
                ret     c
                inc     hl
                ld      (__lineptr),hl
                ret

__gets:         push    hl
                ld      hl,(__lineptr)
                ld      de,__linebuf
                and     a
                sbc     hl,de
                ex      de,hl
                ld      hl,(__linelen)
                ld      h,0
                and     a
                sbc     hl,de
                ex      de,hl
                ld      hl,(__lineptr)
                dec     hl
                ld      (hl),e
                pop     de
                call    __movestr
                ld      hl,(__lineptr)
                ld      e,a
                ld      d,0
                add     hl,de
                ld      (__lineptr),hl
                ret

;
; Print number to screen
;
; Entry:  HL (number)
; Exit:   -
; Uses:   AF,BC,DE
;
__strn:         ex      de,hl
                push    hl
                push    af
                ld      hl,__buffer+1
                call    __itoa
                ld      hl,__buffer
                ld      (hl),a
                pop     af
                pop     de
                call    __movestr
                ret

__strn_fmt:
                push    de
                ld      b,a
                push    bc
                call    __strn
                pop     de
                pop     hl
                call    __ralign
                ret

__strc:
                and     a
                ret     z
                ex      de,hl
                ld      (hl),1
                inc     hl
                ld      (hl),e
                ret

__strc_fmt:
                push    de
                ld      b,a
                push    bc
                call    __strc
                pop     de
                pop     hl
                call    __ralign
                ret

__strs:
                ld      hl,2
                add     hl,sp
                call    __movestr
                pop     de
                ld      hl,256
                add     hl,sp
                ld      sp,hl
                push    de
                ret

; Unlike __strn/__strc, __strs takes its source off the stack, so it cannot
; be wrapped the way __strn_fmt wraps __strn -- anything pushed around the
; call would shift the SP+2 the source is found at. Instead pad the source
; in place first and then hand the (now padded) string to __strs unchanged:
; the source is always a full 256 byte stack copy, so the room is there.
;
; In: DE (destination), C (width), A (capacity)
;
__strs_fmt:
                ld      hl,2
                add     hl,sp           ; Source, absolute from here on
                push    af              ; __ralign clobbers both A (capacity,
                push    de              ; which __movestr still needs) and DE
                ld      d,a             ; (the destination)
                ld      e,c             ; D = capacity, E = width
                call    __ralign
                pop     de
                pop     af              ; Stack balanced again, so __strs
                jp      __strs          ; still finds the source at SP+2

;
; Convert floating point to string, format 0 (default)
;
; Entry: A (maximum length), DE' (target address), BCDEHL (number)
; Exit:  -
__strf:
                push    af
                exx
                push    de
                ld      hl,$090d
                exx
                call    __ftoa
                pop     de
                pop     af
                call    __movestr
                ret

__strf_exp:
        exx
        push    bc
        push    af
        push    de
        ld      a,c
        cp      $09
        jr      nc,__strf_exp_0
        ld      a,1
        jr      __strf_exp_1
__strf_exp_0:
        sub     $07
        cp      $0a
        jp      c,__strf_exp_1
        ld      a,$09
__strf_exp_1:
        ld      h,a
        ld      l,$0d
        exx
        call    __ftoa
        pop     de
        pop     af
        push    af
        push    de
        call    __movestr
        pop     hl
        pop     af
        pop     de
        ld      d,a
        call    __ralign
        ret

__strf_fix:
        exx
        push    bc
        push    af
        push    hl
        ld      a,e
        call    __fix_format
        exx
        call    __ftoa
        pop     de
        pop     af
        push    af
        push    de
        call    __movestr
        pop     hl
        pop     af
        pop     de
        ld      d,a
        call    __ralign
        ret

__stre:
                add     hl,bc
                add     hl,bc
                inc     hl              ; skip count byte
                ld      b,(hl)
                inc     hl
                ld      h,(hl)
                ld      l,b
                call    __movestr
                ret

;
; Convert enum to string with right-alignment (width specifier).
;
; Entry: HL = enum literal table, BC = enum value (in C, B = width),
;        DE = destination, A = max length
; Exit:  string written to DE, right-aligned to desired width
; Uses:  AF, BC, DE, HL
;
__stre_fmt:
                push    de              ; save destination for __ralign
                push    af              ; save max length
                push    bc              ; save B = width
                ld      b,0             ; BC = enum value (C already set)
                call    __stre          ; HL=table, BC=value, DE=dest, A=max
                pop     bc              ; B = width
                pop     af              ; A = max length
                pop     hl              ; HL = destination
                ld      d,a             ; D = max length
                ld      e,b             ; E = desired width
                call    __ralign
                ret

;
; Right-align Pascal string, inserting spaces at the start.
;
; Pre:
;       HL: string address
;       D : maximum string length
;       E : desired string length
; Post:
;       AF / BC / DE / HL changed
;
__ralign:
        ld      a,d
        cp      e               ; Is desired length > maximum length?
        jp      nc,__ralign1
        ld      e,d

__ralign1:
        ld      a,(hl)
        cp      e               ; Do we already have desired length?
        ret     nc

        ld      b,0
        ld      c,a
        ld      a,e
        sub     (hl)
        ld      (hl),e          ; Set new length

        inc     hl
        add     hl,bc           ; Old end of string
        ld      e,a
        ld      d,0
        push    hl
        add     hl,de           ; New end of string
        ex      de,hl
        pop     hl
        inc     bc
        lddr                    ; Move string

        inc     hl
        ld      b,a
        ld      a,32

__ralign2:
        ld      (hl),a          ; Fill with spaces
        inc     hl
        djnz    __ralign2

        ret





;
; Print number to screen
;
; Entry:  HL (number)
; Exit:   -
; Uses:   AF,BC,DE
;
__putn:         ex      hl,de
                ld      hl,__buffer+1
                call    __itoa
                ld      hl,__buffer
                ld      (hl),a
                call    __puts
                ret

;
; Print enum to screen
;
; Entry:  HL (value), DE (literal table)
; Exit:   -
; Uses:   AF,BC,DE
;
__pute:
                add     hl,hl
                inc     de              ; skip count byte
                add     hl,de
                ld      de,(hl)
                ex      de,hl
                jp      __puts

;
; Formatted output. Similar to normal output, but BC contains field width.
;
__putc_fmt:
                ld      a,l
                ld      hl,__buffer+1
                ld      (hl),a
                dec     hl
                ld      (hl),1
                jp      __puts_fmt

__puts_fmt:
                push    hl
                ld      a,c
                sub     (hl)
                jr      z,__puts_fmt_1
                jr      c,__puts_fmt_1
                ld      b,a
__puts_fmt_loop:
                push    bc
                ld      a, ' '
                call    __putc
                pop     bc
                djnz    __puts_fmt_loop
__puts_fmt_1:
                pop     hl
                jp      __puts

__putn_fmt:     push    bc
                ex      hl,de
                ld      hl,__buffer+1
                call    __itoa
                ld      hl,__buffer
                ld      (hl),a
                pop     bc
                jp      __puts_fmt

__pute_fmt:
                add     hl,hl
                inc     de              ; skip count byte
                add     hl,de
                ld      de,(hl)
                ex      de,hl
                jp      __puts_fmt

;
; Print assertion failed message
;
; Entry:  HL Source file
;         DE Source line
;         BC Value
; Exit:   -
; Uses:   ?
;
__assert:
                ld      a,c
                and     a
                jr      z,__assert1
                ld      hl,(__assertpassed);
                inc     hl
                ld      (__assertpassed), hl
                ret
__assert1:      push    de
                push    hl
                ld      hl, __assert_msg_1
                call    __puts
                pop     hl
                call    __puts
                ld      hl, __assert_msg_2
                call    __puts
                pop     hl
                call    __putn
                call    __newline
                ld      hl,(__assertfailed)
                inc     hl
                ld      (__assertfailed), hl
                ret
__assert_msg_1: db 24,"*** Assertion failed in "
__assert_msg_2: db 7,", line "

__assertpassed: dw 0
__assertfailed: dw 0

;
; Signed 16 bits integer to string
;
; Entry:  HL (buffer), DE (value)
; Exit:   A (length)
; Uses:   *
;
__itoa:         ld      bc,0
                bit     7,d
                ex      de,hl
                jr      z,__itoa_loop1
                ex      de,hl
                ld      (hl),'-'
                inc     hl
                inc     c
                push    hl
                ld      hl,0
                and     a
                sbc     hl,de
                pop     de
__itoa_loop1:   push    bc              ; mod 10 and push
                call    __div10
                pop     bc
                add     a,'0'
                push    af
                inc     b
                ld      a,h
                or      l
                jr      nz,__itoa_loop1
                ex      de,hl
__itoa_loop2:   pop     af              ; pop and store
                ld      (hl),a
                inc     hl
                inc     c
                djnz    __itoa_loop2
                ld      a,c
                ret

;
; String to signed 16 bits integer
;
; Entry:    HL (buffer), A (length)
; Exit:     DE (value), HL (offset of char after number)
; Uses:     *
;
; TODO Report errors via carry or a register?
;
__atoi:         ld      de,0
                and     a
                ret     z
                ld      b,a
                ld      a,(hl)
                ld      c,a
                cp      '-'
                jr      z,__atoi_skip   ; Skip minus sign
                cp      '+'
                jr      z,__atoi_skip   ; Skip plus sign
__atoi_loop:    sub     '0'
                jr      c,__atoi_done   ; Not a digit
                cp      10
                jr      nc,__atoi_done  ; Not a digit
                push    hl
                call    __mul10
                ld      l,a
                ld      h,0
                add     hl,de
                ex      hl,de
                pop     hl
__atoi_skip:    inc     hl
                ld      a,(hl)
                djnz    __atoi_loop
__atoi_done:    ld      a,c             ; Fix sign, if necessary
                cp      '-'
                ret     nz
                push    hl
                ld      hl,0
                sbc     hl,de
                ex      de,hl
                pop     hl
                ret

; hl string, de table (first byte = count), out d=0 if found, e contains code, otherwise d=1
__atoe:         ld      c,0
                ex      de,hl
                ld      b,(hl)          ; read count from first byte of table
                inc     hl              ; skip count byte, HL now points to first dw
__atoe1:        push    hl
                push    de
                push    bc
                ld      a,(hl)
                inc     hl
                ld      h,(hl)
                ld      l,a
                call    __streqnosp
                ld      a,e
                pop     bc
                pop     de
                pop     hl
                and     a
                jr      nz,__atoe2
                inc     hl
                inc     hl
                inc     c
                djnz    __atoe1
                scf
                ret
__atoe2:        ld      d,0
                ld      e,c
                ret

__checkstack:
                ld      hl,STACK
                and     a
                sbc     hl,sp
                ret     c
                ld      hl,__stackoverflow
                call    __puts
                jp      __done
__stackoverflow:
                db 14,"Stack overflow"
;
; Fill Char
;
; In: HL address, DE count, C value.
;
__fillchar:
                ld      a,d             ; Check for zero length
                or      e
                ret     z               ; Return if this is the case

                ld      (hl),c          ; Set first byte

                dec     de              ; Decrement counter

                ld      a,d             ; Check for zero length
                or      e
                ret     z               ; Return if this is the case

                ld      bc,de           ; Let LDIR do the remaining work
                ld      de,hl
                inc     de
                ldir

                ret

;
; Move
;
; In: HL source, DE destination, BC value.
;
__move:
                ld      a,b             ; Check for zero length
                or      c
                ret     z               ; Return if this is the case

                push    hl              ; Check if destination > source
                and     a
                sbc     hl,de
                pop     hl
                jr      c,__movedn      ; Move "downwards" if this is the case
__moveup:
                ldir
                ret
__movedn:
                add     hl,bc           ; Set HL to end of buffer
                dec     hl
                ex      de,hl           ; Set DE to end of buffer
                add     hl,bc
                dec     hl
                ex      de,hl
                lddr
                ret



__heapptr:
        dw      HEAP

; Adjust DE to ensure all heap blocks will be at least 4 bytes in size in
; order to be able to link them into the free list later. Exception are 0
; bytes blocks which are simply ignored (like TP 3/5 did). ZF signals this.
__chksize:
        ld      a,d
        or      a
        ret     nz

        or      e
        ret     z

        cp      4
        jr      nc,__chksize_ok
        ld      e,4
__chksize_ok:
        or      e
        ret

; In: HL pointer address, DE size
; Out: -
__getmem:
        call    __chksize
        ret     z
        push    ix
        push    hl
        call    __malloc
        pop     hl
        ld      a,ixl
        ld      (hl),a
        inc     hl
        ld      a,ixh
        ld      (hl),a
        pop     ix
        ret

; In: DE size
; Out: IX new block
__malloc:
;        db      $dd,01,00,00
        ld      bc,__heapptr
        ld      ix,(__heapptr)
__malloc_loop:
; Null pointer means heap exhausted
        ld      a,ixh
        or      ixl
        jr      z,__malloc_out_of_memory
; Check size of free block
        ld      l,(ix+2)
        ld      h,(ix+3)
        and     a
        sbc     hl,de
        jr      c,__malloc_next
        jr      nz,__malloc_check_larger
; Case 1: Block of exact size found, just remove if from list
        ld      a,(ix+0)
        ld      (bc),a
        inc     bc
        ld      a,(ix+1)
        ld      (bc),a
        ret
; Larger blocks can be split, if at least 4 bytes remain
__malloc_check_larger:
        ld      a,252
        and     l
        or      h
        jr      z,__malloc_next
; Case 2: Suitable larger block found, split it and adjust pointers
        exx
        ld      c,(ix+0)
        ld      b,(ix+1)
        exx

        push    ix
        add     ix,de
        exx
        ld      (ix+0),c
        ld      (ix+1),b
        exx
        ld      (ix+2),l
        ld      (ix+3),h

        ld      a,ixl
        ld      (bc),a
        inc     bc
        ld      a,ixh
        ld      (bc),a

        pop     ix

        ret
; Try next block
__malloc_next:
        ld      bc,ix
        exx
        ld      e,(ix+0)
        ld      d,(ix+1)
        ld      ix,de
        exx
        jp      __malloc_loop
; Display error message and halt
__malloc_out_of_memory:
        ld      hl,__malloc_error_message
        call    __puts
        jp      __done
__malloc_error_message:
        db      13,'Out of memory'

; In: HL pointer, DE size
__freemem:
;        db      $dd,01,00,00
        call    __chksize
        ret     z
        ld      bc,(__heapptr)
        ld      (hl),c
        inc     hl
        ld      (hl),b
        inc     hl
        ld      (hl),e
        inc     hl
        ld      (hl),d
        dec     hl
        dec     hl
        dec     hl
        ld      (__heapptr),hl
        ret

