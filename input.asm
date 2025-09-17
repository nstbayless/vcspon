; this file is an inline routine which checks player input during the kernel.

DoInput
    ldx #$0
    ldy SWCHA
    sty RAWINPUT
    
    lda P2_JOINED
    beq CheckPlayerJoin
    
    and TIMER
    beq InputP1
    
InputP2:
    tya
    asl
    asl
    asl
    asl
    sta RAWINPUT
    inx ; indicates p2
    bpl combined_input
    
CheckPlayerJoin:
    bit INPT5
    bmi InputP1
PlayerJoin:
    inc P2_JOINED
    lda CURX0
    sta CURX0P2
    lda CURY0
    sta CURY0P2

InputP1:
combined_input:
    stx CURRENT_PLAYER
    ; read input: bit 7 is button pressed, bits 3, 4, 5, 6 are direction
    lda INPT4,x ; read button
    asl
    lda RAWINPUT ; read directional inputs
    ror
    tay ; (used only in DontSwap route)
    eor #$FF
    sta RAWINPUT
        
ProcessButtonPress
    and PREVINPUT,x
    ;sta WSYNC  ; ---------------------------------
    bpl DontSwap

SwapBlocks:
    ; set player colour
    lda #$C
    sta PLAYER_COLOUR
    if BASIC_SOUND
        ldy SOUNDVOL
        bne .noswapsound
        sta AUDF0+$40
        sta AUDC0
        lsr
        sta SOUNDVOL
.noswapsound
    endif
    ; SWAP HERE
    
    ; this actually just sets the relevant bits of previnput to 0
    txa
    sta PREVINPUT,x
    
    lda CURX0,x
    sta VAR3
    lda CURY0,x
    sta VAR4
    ldx VAR3
                        jsr JSR_GetBlockValue_XA
                        sta VAR2
                        cmp #$8
                        bge DontSwapPLA4
                        
                        ldx VAR3
                        inx
                    lda VAR4
                    jsr JSR_GetBlockValue_XA
                    
                    cmp #$8
                    bge DontSwapPLA3
                    
                    tay
                lda VAR4
                ldx VAR3
                jsr JSR_SetBlockValue_XA_Y
                
                ldx VAR3
                ldy VAR2
                inx
            lda VAR4
            jsr JSR_SetBlockValue_XA_Y
        lda VAR4
        ldx VAR3
        jsr JSR_AddBlockToQueue
    lda VAR4
    ldx VAR3
    inx
    jsr JSR_AddBlockToQueue
    jmp InputEnd
    
DontSwapPLA4
DontSwapPLA3
    lda #$10
    ; warning yellow if player tries to swap invalid
    adc PLAYER_COLOUR
    sta PLAYER_COLOUR
    bne InputEnd ; guaranteed
    
ExecuteDas
    sta VAR1
    ldy #(DAS_INITIAL - DAS_INTERVAL)
    bne DoneDasSty ; guaranteed
    
DontSwap
DoDAS
    lda RAWINPUT
    and #$78
    sta VAR2
    and PREVINPUT,x
    sta VAR1 ; pressed this frame
    sty PREVINPUT,x
    
AdjustDASTimer
    ldy DAS,x
    lda VAR2
    bne dontResetDAS
    ldy #0
dontResetDAS
    cpy #DAS_INITIAL
    bge ExecuteDas
    pha
        iny
        tya
        adc P2_JOINED ; have to DAS twice as fast in 2p mode to compensate
        tay
    pla
DoneDasSty
    sty DAS,x
DoneDas

HorizontalMovement
    ldx CURX0

RightMovement
    asl VAR1
    bpl ._skip_moveright
    cpx #WIDTH-2
    bcs ._skip_moveright
    inx
    asl VAR1
    ldy #$D0 ; -3 clocks
    bne .endmoveleft ; guaranteed
._skip_moveright
    
LeftMovement
    
    asl VAR1
    bpl ._skip_moveleft
    txa
    beq ._skip_moveleft
    dex
    ldy #$30 ; +3 clocks direction 
.endmoveleft
    sty HMP0
    
._skip_moveleft
    stx CURX0

VerticalMovement
    ldx CURY0
    
DownMovement
    asl VAR1
    sta WSYNC  ; ---------------------------------
    sta HMOVE  ; 1/3
    
    bpl _skip_movedown
    if CURSOR_ALLOWED_IN_INCOMING_ROW
        cpx #ROWS-1
        beq _skip_movedown
        inx
    else
        cpx #ROWS-2
        blt _yes_movedown
        cpx #ROWS-1
        bge _skip_movedown
        
        lda SHIFTY
        bne _skip_movedown
        
_yes_movedown
        inx
    endif
    
_skip_movedown

UpMovement
    asl VAR1
    
    sta WSYNC  ; ---------------------------------
    sta HMOVE ; 2/3
    
    bpl ._skip_moveup
    dex
    bpl ._skip_moveup
    inx
._skip_moveup

    stx CURY0

    stx WSYNC
    stx HMOVE ; 3/3

InputEnd: