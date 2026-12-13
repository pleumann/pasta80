; ==============================================================================
; === Overlay support (aka "far calls") ========================================
; ==============================================================================

; The compiler is able to generate overlays for platforms that support RAM bank
; switching. Overlays are kept very simple. They are 8K in size, and normally
; only a single one is active at each time. There is no overlay manager and no
; relocation. The compiler generates far calls whenever a routine in an overlay
; is called from outside that overlay. A far call goes through a special
; "trampoline" that checks if the required overlay is the current one. If not,
; it switches the overlay bank, does the call, and restores the old memory
; configuration afterwards. In order to not have a changed stack layout for far
; calls (which is important for parameters and return values) there is a small
; local stack that holds the return addresses of the callers and the previously
; active overlays. Up to 16 levels of nested overlay switches are possible.
;
; A platform that supports overlays needs to provide a "banksel" function that
; switches to the overlay passed in A. On CP/M, banksel loads the overlay from
; a file (see fileovr.asm). Such overlays should i) contain rather complex
; (= long-running) routines to outweigh the overhead of disk loading and ii) be
; compiled in non-absolute mode, so local variables are stored on the stack and
; don't get lost when the routine calls into another overlay.

; Interrupts must be off while the stacks are swapped. On CP/M, the state
; they were in before is restored afterwards (see __intoff in system.asm), on
; the other targets they are always on.

                macro   INTOFF
            ifdef SYS_CPM
                call    __intoff
            else
                di
            endif
                endm

                macro   INTON
            ifdef SYS_CPM
                call    __inton
            else
                ei
            endif
                endm

globalsp:       ds      2                       ; Saved global stack pointer
localsp:        dw      mystack + 64            ; Pointer inside local stack
curpage:        db      0                       ; Currently active overlay
mystack:        ds      64                      ; Local stack with 16 entries

; localsp already encodes the nesting depth, so there is no separate counter.
; Its 16 possible values only span 64 bytes, which means the low byte alone
; identifies them unambiguously -- and "ld a,(localsp)" reads exactly that.

stack_bot:      equ     low mystack             ; Local stack full
stack_top:      equ     low (mystack + 64)      ; Not nested at all

; Performs a "far" call into an overlay. Switches overlays as needed and
; restores old memory configuration afterwards. There's a fast track: If no
; switching is needed we simply jump into the actual callee, making it a near
; call. There is no forced correlation between overlay numbers and RAM page
; numbers.
;
; In:   A (overlay), HL (callee address)
; Out:  -
;
farcall:        ld      c,a
                ld      a,(curpage)             ; See if we need to switch bank
                cp      c
                jr      nz,farcall1
                ld      a,(localsp)             ; Same overlay. Called from the outermost
                cp      stack_top               ; level (= non-overlay code)? Then we must
                ld      a,c                     ; track the call nevertheless, otherwise
                jr      z,farcall1              ; overlay code would run at the outermost
                                                ; level and its own far calls would not
                                                ; switch back to it (see farcall2). The
                                                ; bank switch itself is skipped, though.
                jp      (hl)                    ; Fast lane, use callee's ret
farcall1:
                INTOFF

                ld      b,a                     ; A holds curpage, needed below -- save
                ld      a,(localsp)             ; it in B (free here, faster than
                cp      stack_bot               ; push/pop) around the two checks
                jr      z,__ovlerr              ; No nesting levels left
                cp      stack_top               ; Was this the outermost call? Remember
                ld      a,b                     ; via Z (LD doesn't touch flags, so it
                                                ; rides along to the push af below)

                pop     de                      ; Fetch our return address
                ld      (globalsp),sp           ; Save the global SP
                ld      sp,(localsp)            ; Activate our local stack
                push    de                      ; Push return address to local stack
                push    af                      ; Push old RAM bank to local stack
                ;inc     sp                     ; Save a byte?
                ld      (localsp),sp            ; Save local SP
                ld      sp,(globalsp)           ; Activate global stack
                ld      a,c
                cp      b                       ; Already the right one (outermost call
                ld      (curpage),a             ; from above)? Then nothing to switch.
                call    nz,banksel              ; Change bank

                INTON

                ld      de,farcall2             ; Perform the call, looks a bit ugly
                push    de
                jp      (hl)
farcall2:
                INTOFF

                ld      (globalsp),sp           ; Save the global SP
                ld      sp,(localsp)            ; Activate our local stack
                ;dec     sp                     ; Save a byte?
                pop     af                      ; Fetch the old bank -- Z tells us
                                                ; whether this was the outermost call,
                                                ; set back in farcall1 and carried here
                                                ; unharmed (LD/POP don't touch flags)
                pop     hl                      ; Fetch our return address
                ld      (localsp),sp            ; Save local SP
                ld      sp,(globalsp)           ; Activate global stack

                jr      z,farcall3              ; Back to the outermost level: whatever
                                                ; is currently banked in is only ever
                                                ; read by other overlay code, never by
                                                ; the non-overlay caller we're returning
                                                ; to here, so leave curpage/hardware
                                                ; alone instead of switching back just
                                                ; to (maybe) switch away again next call

                ld      (curpage),a
                call    banksel                 ; Change bank
farcall3:
                INTON

                jp      (hl)                    ; Return to caller

__ovlerr:
        ld      hl,__ovlerr_message
        call    __puts
        jp      __done
__ovlerr_message:
        db      29,"Too many nested overlay calls"
