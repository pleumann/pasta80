;
; VT100 (ANSI) terminal control sequences
;

__textfg:     ld a,l
              and 7
              add a,'0'
              ld  (__textfg_str+4),a
              ld hl,__textfg_str
              jp  __puts
__textfg_str: db 5,27,'[3',32,'m'

__textbg:     ld a,l
              and 7
              add a,'0'
              ld  (__textbg_str+4),a
              ld hl,__textbg_str
              jp  __puts
__textbg_str: db 5,27,'[4',32,'m'

; ESC [ row ; column H, both 1-based like GotoXY. Always three digits, which
; is fine, since leading zeros don't change a number.
__gotoxy:     push hl
              ld a,e
              ld hl,__gotoxy_str+3
              call __gotoxy_num
              pop de
              ld a,e
              inc hl
              call __gotoxy_num
              ld hl,__gotoxy_str
              jp  __puts

; Writes A (0..255) as three decimal digits to (HL) and following.
__gotoxy_num: ld c,100
              call __gotoxy_dig
              ld c,10
              call __gotoxy_dig
              ld c,1
__gotoxy_dig: ld b,'0'-1
__gotoxy_dg1: inc b
              sub c
              jr nc,__gotoxy_dg1
              add a,c
              ld (hl),b
              inc hl
              ret
__gotoxy_str: db 10,27,'[000;000H'

__clrscr:     ld hl,__clrscr_str
              jp  __puts
__clrscr_str: db 7,27,'[H',27,'[2J'

__cursor_on:  ld hl,__cur_on_str
              jp  __puts
__cur_on_str: db 6,27,'[?25h'

__cursor_off: ld hl,__cur_off_str
              jp  __puts
__cur_off_str: db 6,27,'[?25l'

__clreol:     ld hl,__clreol_str
              jp  __puts
__clreol_str: db 3,27,'[K'

__clreos:     ld hl,__clreos_str
              jp  __puts
__clreos_str: db 3,27,'[J'

__insline:    ld hl,__insline_str
              jp  __puts
__insline_str: db 3,27,'[L'

__delline:    ld hl,__delline_str
              jp  __puts
__delline_str: db 3,27,'[M'

__inverse_on: ld hl,__inv_on_str
              jp  __puts
__inv_on_str: db 4,27,'[7m'

__inverse_off: ld hl,__inv_off_str
              jp  __puts
__inv_off_str: db 5,27,'[27m'
