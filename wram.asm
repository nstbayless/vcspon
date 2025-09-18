    SEG.U wram
    ORG $80

; increments every frame
TIMER ds 1

ITERATOR ds 1
WORD_A ds 2
WORD_B ds 2
P1_STROBE_POSITION ds 1
VAR1 ds 1
VAR2 ds 2
VAR3 ds 1
VAR4 ds 1
RNGSEED ds 2

; this is an absolute value for cursor y
; also, bit 6 is set if the game is over.
CURY0 ds 1
CURY1 ds 1

; during main rendering, this decrements once per row
TCURY0 ds 1

; board column position
CURX0 ds 1
CURX1 ds 1

; current cursor pos
CURXC ds 1
CURYC ds 1
CURPC ds 1 ; current player's cursor
NEXTPC ds 1 ; next frame's player's cursor

; input
DAS ds 2
PREVINPUT ds 2
GRAVROW ds 1 ; ranges 1-(ROWS-1)
DECTIMERROW ds 1
CHECK_QUEUE_C ds 1
ROW_TIMER ds 1
SHIFT_UP ds 1 ; used when DROP_TOP == 0
SHIFTY ds 1
PLAYER_COLOUR ds 1
PLAYER2_COLOUR ds 1
FLICKER_FRAME ds 1; used when FLICKER == 1
LEVEL ds 1
LVL_CLEARS ds 1

    if TOPDELAY
TOPOUT_DELAYED ds 1
    endif
    
    if BASIC_SOUND
SOUNDVOL ds 1
    endif

; true if right player is in the game
P2_JOINED ds 1

; input for this frame
RAWINPUT ds 1
    
RESERVED_ZERO ; always 0