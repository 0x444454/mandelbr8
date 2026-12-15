; Mandelbr8 (6502 version).
; DDT's fixed-point Mandelbrot 8-bit generator.
;
; https://github.com/0x444454/mandelbr8
;
; Use 64TASS Assembler.
;
; Revision history [authors in square brackets]:
;   2024-11-07: First simple test loop. [DDT]
;   2024-11-08: Unoptimized C64 version. [DDT]
;   2024-11-09: Added support for C128 and 80x50 VDC mode. [DDT]
;   2024-11-10: Added Q5.9 squares table for speedup. [DDT]
;   2024-11-12: VIC-II Kawari: Support HW multiplier. [DDT]
;   2024-11-13: Support Commodore Plus/4. [DDT]
;   2024-11-15: Support C64 multicolor bitmap (second-pass). [DDT]
;   2024-11-16: Multicolor histogram optimized rendering. [DDT]
;   2024-11-17: Added C64 tile-skip heuristics. [DDT]
;   2024-11-18: Support TED multicolor bitmap (second-pass). [DDT]
;   2024-11-20: Support Kawari custom palette. [DDT]
;   2024-11-23: Support Atari XL/XE. [DDT]
;   2024-11-27: Studied BBC Micro system arch. [DDT]
;   2024-11-28: Support BBC Micro. [DDT]
;   2024-12-02: Minor bugs fixed. [DDT]
;   2024-12-06: Support VIC-20. [DDT]
;   2024-12-17: Studied Commodore PET system arch. [DDT]
;   2024-12-18: Support Commodore PET (mono and color). [DDT]
;   2025-02-13: Changed format to Q5.11 for increased zoom range. Fixed comments. [DDT]
;   2025-02-15: Added support for C128 VDC 160x100 (64KB VDC VRAM required). [DDT]
;   2025-02-24: Studying CBM2 machines and 6509 CPU to support B128. [DDT]
;   2025-02-25: Support for B128. [DDT]
;   2025-03-29: Added initial support for Apple-II (not yet implemented) [DDT]
;   2025-12-01: Studying Mega65 machines and 45GS02 CPU. [DDT]
;   2025-12-02: Added initial support for MEGA65 [DDT]
;   2025-12-03: Completed support for MEGA65 [DDT]
;   2025-12-07: Studying Commander X16 machine. [DDT]
;   2025-12-08: Added initial support for Commander X16. [DDT]
;   2025-12-09: Completed support for Commander X16 [DDT]
;   2026-08-30: C64 build: Added support for Kawari hi-res 320x200 with 16 independent colors. [DDT]
;   2026-12-06: X16 build: Added support for controller (ID=1). Fixed regression casusing incorrect init (garbled screeen). [DDT]
;   2026-12-14: C64 build: Kawari (fw >= 1.20+) coproc acceleration (VRAM-resident core).


; Enable *only* the build you need (set to 1).
BUILD_C64    = 1 ; Commodore 64 (or C128 in C64 mode).
BUILD_C128   = 0 ; Commodore 128.
BUILD_MEGA65 = 0 ; Mega65 (384 KB required).
BUILD_X16    = 0 ; Commander X16 (512 KB required).
BUILD_TED    = 0 ; Commodore TED machines: Plus/4 and C16 with 64 KB.
BUILD_VIC20  = 0 ; Commodore VIC-20 (16 KB required).
BUILD_PET    = 0 ; Commodore PET (8 KB required).
BUILD_B128   = 0 ; Commodore B128 (CBM 610).
BUILD_ATARI  = 0 ; Atari XL/XE (GTIA required).
BUILD_BEEB   = 0 ; BBC Micro B (32 KB required).
BUILD_APPLE2 = 0 ; *** NOT IMPLEMENTED *** Apple II+ (16 KB required).


CHECK_BUILD = BUILD_C64 + BUILD_C128 + BUILD_MEGA65 + BUILD_X16 + BUILD_TED + BUILD_VIC20 + BUILD_PET + BUILD_B128 + BUILD_ATARI + BUILD_BEEB + BUILD_APPLE2
.if CHECK_BUILD < 1 || CHECK_BUILD > 1
    .error "ENABLE ONE AND ONLY ONE BUILD."
.endif

; BEGIN: Commodore machines -----------------
.if BUILD_C64
  * = $0801   ; C64
.elif BUILD_C128
  * = $1C01   ; C128
.elif BUILD_MEGA65
  * = $2001   ; Mega65
.elif BUILD_X16
  * = $0801   ; X16
.elif BUILD_TED
  * = $1001   ; TED machines (C16 and Plus/4)
.elif BUILD_VIC20
  * = $1201   ; VIC-20 (8+ KB)
.elif BUILD_PET
  * = $401    ; PET.
.elif BUILD_B128
  * = $03     ; B128
; END: Commodore machines -----------------
.elif BUILD_ATARI
  * = $1800   ; Atari XL/XE
.elif BUILD_BEEB
  LOAD_ADDRESS = $1800   ; BBC Micro
.elif BUILD_APPLE2
  LOAD_ADDRESS = $1004   ; Apple II+. We align code start to track $01, sector $00, byte $04 (due to 4 bytes binary exe header).
.endif

  
.if BUILD_C64 | BUILD_C128 | BUILD_MEGA65 | BUILD_X16 | BUILD_TED | BUILD_VIC20 | BUILD_PET | BUILD_B128
  .word end_BASIC
  .word 10

.if BUILD_B128
; POKE this in to change code exe bank:
;       LDA #$01
;       STA $00
    .text                             $97,$34,$31,$2C,$31,$36,$39,$3A,$97 ; POKE41,169:POKE
    .text $34,$32,$2C,$31,$3A,$97,$34,$33,$2C,$31,$33,$33,$3A,$97,$34,$34 ; 42,1:POKE43,133:POKE44
    .text $2c,$30,$3A                                                     ; ,0:
.endif

.if BUILD_MEGA65
    ; Add a BANK0 command.
    .text $FE,$02     ; BANK
    .text "0:"        ; "0:"
.endif

  .byte $9e ; SYS

  .if BUILD_C64  
    .text "2061", $00 ; C64
  .elif BUILD_C128
    .text "7181", $00 ; C128
  .elif BUILD_MEGA65
    .text "8209", $00 ; Mega65
  .elif BUILD_X16
    .text "2061", $00 ; X16    
  .elif BUILD_TED
    .text "4109", $00 ; TED
  .elif BUILD_VIC20
    .text "4621", $00 ; VIC-20
  .elif BUILD_PET
    .text "1037", $00 ; PET
  .elif BUILD_B128
    .text "41",   $00 ; B128
  .endif
end_BASIC:
  .word 0
.endif
; END: Commodore machines -----------------


; BEGIN: BBC Micro -----------------
.if BUILD_BEEB
        ; We generate a SSD file, i.e. a floppy disk containing this program.
        ;
        ; Create SSD disk header.
        ;
        * = LOAD_ADDRESS - $200 ;--------- SECTOR 0
        ;
        .text "mandelbr"   ; First 8 chars of disk title.
        ;    First file name and "Dir" attributes.
        .text "!boot  ", $24

        * = LOAD_ADDRESS - $100 ;--------- SECTOR 1
        .text "8   "    ; Last 4 chars of tisk title.
        .byte $07       ; Disk cycle, HDFS: Key number.
        .byte 1*8       ; (Number of catalog entries) * 8
        .byte %00100011 ; [7..6]: Must be zero.
                        ; [5..4]: !Boot option (*OPT 4 value). We use %10 to run machine code.
                        ; [3]: 0=DFS/WDFS, 1=HDFS
                        ; [2]: Total number of sectors [10]. If HDFS: (number of sides)-1
                        ; [1..0]: Total number of sectors [9..8].
        .byte ((END_ADDRESS - LOAD_ADDRESS)+255)/256 + 2 ; Total number of sectors [7..0].
        ;   First file properties.
        .byte <LOAD_ADDRESS, >LOAD_ADDRESS ; Load address [15..0].
        .byte <LOAD_ADDRESS, >LOAD_ADDRESS ; Exec address [15..0].
        .word END_ADDRESS - LOAD_ADDRESS   ; File length  [15..0].
        .byte %00000000 ; [7..6] Exec address [17..16].
                        ; [5..4] File length  [17..16].
                        ; [3..2] Load address [17..16].
                        ; [1..0] Start sector [9..8]
        .byte $02       ;        Start sector [7..0].

        * = LOAD_ADDRESS
.endif
; END: BBC Micro -----------------



       
; BEGIN: APPLE II+ -----------------
.if BUILD_APPLE2
        ; We generate a DSK file, i.e. a DOS 3.3 floppy disk image containing this program.
        ; A floppy disk contains 35 tracks (tt) of 16 sectors (s) of 256 bytes (bb).
        ; We assemble directly into $ttsbb "on disk".
        
        ; Track 0 cannot be used for files (only bootloader and OS stuff here).
        * = $00000 ; Track 0, sector 0, byte 0.
        ; This is the boot sector (0).

.logical $800        
; This will run from $0800
;.byte $01 ; The first byte is the number of sectors to load (technically ignored by ROM but used by DOS).

        ; TODO: Maybe use qboot: https://github.com/peterferrie/qboot

        ; Quick test.
;        LDX #0
;-       LDA boot_msg,X
;        BEQ +
;        STA $0400,X
;        INX
;        BNE -
;+       
         

;-------------------------------
boot_msg:        
.enc "screen"
.text "loading mandelbr8...",0
.enc "none"

.endlogical
        ; Second sector (1). DEBUG ONLY.
        * = $0200
.byte 1,2,3,4,5        
        
;.fill $1000,0      ; This should actually contain DOS 3.3 boot code.

        
        ; Our code starts on disk at track $01, sector $0, byte $00.
        * = $01000 ; Track 1, sector 0, byte 0.
       
        ; Generate the Apple II executable file header (DOS 3.3).
.word LOAD_ADDRESS                  ; Load address (LO/HI).
.word END_ADDRESS - LOAD_ADDRESS    ; Code length in bytes (LO/HI).

        ;* = LOAD_ADDRESS
        ;LDA #$aa
        ;STA $0400
        ;RTS
.endif
; END: APPLE II+ -----------------


main:

.if BUILD_B128
        ; 4 NOPs to align main code after poked-in bank switch.
        NOP
        NOP
        NOP
        NOP
        ; Disable interrupts.
        SEI
        ; Switch data to bank 1.
        LDA #1
        STA $01
        ; Get out of page 0 and page 1.
        JMP $0200
        * = $0200
.elif BUILD_X16
		; We need our custom IRQ handler.
        SEI
        LDA $314
        STA x16_sysirq
        LDA #<x16_irq
        STA $314
        LDA $315
        STA x16_sysirq+1
        LDA #>x16_irq
        STA $315
        CLI ; We need interrupts for ROM functions to work (needed to read joystick).
.else
        ; Disable interrupts.
        SEI
.endif        

.if BUILD_BEEB
        LDA #MODE_BEEB
        STA mode
        
        ; Mute that nasty startup beep.
        LDA #$00
        JSR set_volumes

        ; Configure System VIA Port A to read keyboard.
        LDA #$0F
        STA $FE42
        LDA #$03
        STA $FE40
        
        ; Set ULA palette for mode 2.
        ; Write the logical color to the top four bits, and the physical color EOR 7 in the bottom four bits.
        LDX #0
-       TXA
        EOR #$07
        STA ula_tmp
        TXA
        ROL
        ROL
        ROL
        ROL
        ORA ula_tmp
        STA $FE21     ; Palette Control (%ccccfbgr).
        INX
        CPX #16
        BNE -

        ; Border color / 24-bit palette control:
        ;   %0000xbgr - border colour
        ;   %01xxxxxx - palette control
        ;   %1xxxxxxx - palette control
        LDA #%00000000  ; Black.
        STA $FE22  ; Border color.
        
        
        ; Set Mode 2 (BITMAP_START = $3000).
        LDA #12    ; Set C0=1
        STA $FE40  ; VIA Reg B
        LDA #13    ; Set C1=1
        STA $FE40  ; VIA Reg B
        
        ; Setup the 6845 (CRTC).
        LDX #0
-       STX $FE00
        LDA crtc_mode_2,X
        STA $FE01
        INX
        CPX #18
        BNE -

        ; Setup Video Control register. For whatever reason, this must be done after setting up the CRTC.
        LDA #$F4   ; Mode 2 with no cursor. NOTE: setting bits 5,6 and 7 to 0 will cause the cursor to vanish.
        STA $FE20  ; Video Control.

        
        ; Draw test bitmap pattern.
        LDX #$00
-       TXA
        ;LDA #$FF
        STA BITMAP_START,X
        INX
        BNE -

        JMP done_BEEB
        

ula_tmp:    .byte   0  

; 6845 (CRTC) settings.
crtc_mode_2:
    .byte   127 ; R0        Horizontal total. The total number of 'character time units' across the screen - 1 (including non-displayed characters).
    .byte    80 ; R1        Characters per line. 
    .byte    98 ; R2        Horizontal sync position. Changing this moves the screen left/right.
    .byte   $28 ; R3        Vertical sync width [7..4], Horizontal sync width [3..0]. NOTE: Not advisable to change since most TVs/monitors require the standard values.
    .byte    38 ; R4        Vertical total (char rows).
    .byte     0 ; R5        Vertical total adjust (scan lines).
    .byte    32 ; R6        Vertical displayed (char rows).
    .byte    34 ; R7        Vertical sync position (char rows).
    .byte   $00 ; R8        Cursor delay (chars) [7..6], Display delay (chars) [5..4], Interlace mode [1..0]: %00 or %10 = non interlaced; %01 = interlaced; %11 = interlace and video for MODE 7 support.
    .byte     7 ; R9        Scan lines per character - 1.
    .byte   $67 ; R10       Cursor blink [6], Blink rate [5], Cursor start (scan line) [4..0].
    .byte     8 ; R11       Cursor end (scan line).
    .byte >(BITMAP_START/8); R12       Screen start address / 8, HI.
    .byte <(BITMAP_START/8); R13       Screen start address / 8, LO.
    .byte   $00 ; R14       Cursor position, HI.
    .byte   $00 ; R15       Cursor position, LO.
    .byte     0 ; R16       Light pen position, HI.
    .byte     0 ; R17       Light pen position, HLO.

; Table to convert a color index [0..15] into a byte representing 2 pixels of the same color (Mode 2).
mode2_solid_colors:
    .byte %00000000, %00000011, %00001100, %00001111
    .byte %00110000, %00110011, %00111100, %00111111
    .byte %11000000, %11000011, %11001100, %11001111
    .byte %11110000, %11110011, %11111100, %11111111

; This is the current BBC Micro joystick poll axis.
beeb_joy_dir_axis:  .byte $00
beeb_joy_last_x:    .byte 128     ; [0..255]. Default to centered.
beeb_joy_last_y:    .byte 128     ; [0..255]. Default to centered.
  
; Set volume in A to sound chip.
set_volumes:
        EOR #$0F    ; SN76489 takes a negative volume level
        PHA
        ORA #$D0    ; command: set volume of Channel 2
        JSR snd_sound_cmd
        PLA
        PHA
        ORA #$90    ; command: set volume of Channel 0
        JSR snd_sound_cmd
        PLA
        ORA #$B0    ; command: set volume of Channel 1
        JSR snd_sound_cmd
        RTS  
  
; Send command in A to sound chip.  
snd_sound_cmd:  
        LDX #$FF
        STX $FE43  ; System VIA Port A: Set all lines as output.
        STA $FE4F  ; System VIA Port A: Output A (no handshake).
        INX        ; X=0 (Enable sound chip).
        STX $FE40  ; System VIA Port B, assert sound chip write strobe.
        NOP        ; Wait for sound chip to process command...
        NOP
        NOP
        NOP
        LDX #8     ; X=8 (Disable sound chip).
        STX $FE40  ; System VIA Port B, negate sound chip write strobe.
        RTS
    
done_BEEB:    
.endif ; BUILD_BEEB


        
.if BUILD_C128
        ; Configure C128 MMU. Kick ROM out of the way.
        LDA #$3E            ; All Bank0 RAM but keep I/O regs ($D000-$DFFF).
        STA $D500

.elif BUILD_MEGA65
        .cpu "45gs02"   ; Enable 45GS02 CPU opcodes.
 
        ; Clear C65 memory map
        LDA #$00
        TAX
        TAY
        TAZ
        MAP
        ; Bank I/O in via C64 mechanism
        LDA #$35
        STA $01
        ; Do MEGA65 / VIC-IV I/O knock
        LDA #$47
        STA $D02F
        LDA #$53
        STA $D02F
        ; End MAP sequence , thus allowing interrupts to occur again
        EOM
        
        ; Disable hot registers
        LDA #%10000000      ; Bit to clear.
        TRB $D05D           ; $D05D &= !A

        ;; Enable CRAM2K
        ;LDA #%00000001      ; Bit to set.
        ;TSB $D030           ; $D030 |= A
        ;LDA #%00000001      ; Bit to set.
        ;TSB $D030           ; $D030 |= A
        
        ; Load 256 colors palette.
        LDA #<palette_256_RGB
        STA q_ptr
        LDA #>palette_256_RGB
        STA q_ptr+1
        LDX #0
-       LDY #0
        ; Red
        LDA (q_ptr),Y
        JSR swap_nibbles
        ;AND #$EF            ; Clear transparency bit
        STA $D100,X
        ; Green
        INY
        LDA (q_ptr),Y
        JSR swap_nibbles
        STA $D200,X
        ; Blue
        INY
        LDA (q_ptr),Y
        JSR swap_nibbles      
        STA $D300,X
        LDA q_ptr
        CLC
        ADC #3
        STA q_ptr
        BCC +
        INC q_ptr+1
+       INX
        BNE -
        
        ; Do Hypervisor call to un -write - protect the ROM area ($20000-$3FFFF).
        LDA #$70
        STA $D640
        NOP                ; This NOP is mandatory.

.elif BUILD_X16
        .cpu "65c02"   ; Enable 65C02 CPU opcodes.

        ; VERA defines.
        
        VERA_ADDRx_L      = $9F20
        VERA_ADDRx_M      = $9F21
        VERA_ADDRx_H      = $9F22
        VERA_DATA0        = $9F23
        VERA_DATA1        = $9F24
        VERA_CTRL         = $9F25
        VERA_IEN          = $9F26
        VERA_ISR          = $9F27
        VERA_IRQLINE_L    = $9F28 ; Write
        VERA_SCANLINE_L   = $9F28 ; Read
        
        ; If DCSEL == 0
        VERA_DC_VIDEO     = $9F29
        VERA_DC_HSCALE    = $9F2A
        VERA_DC_VSCALE    = $9F2B
        VERA_DC_BORDER    = $9F2C
        
        ; If DCSEL == 1
        VERA_DC_HSTART    = $9F29
        VERA_DC_HSTOP     = $9F2A
        VERA_DC_VSTART    = $9F2B
        VERA_DC_VSTOP     = $9F2C
        
        ; If DCSEL == 2
        VERA_FX_CTRL      = $9F29
        VERA_FX_TILEBASE  = $9F2A
        VERA_FX_MAPBASE   = $9F2B
        VERA_FX_MULT      = $9F2C
        
        VERA_L0_CONFIG    = $9F2D
        VERA_L0_MAPBASE   = $9F2E
        VERA_L0_TILEBASE  = $9F2F
        VERA_L0_HSCROLL_L = $9F30
        VERA_L0_HSCROLL_H = $9F31
        VERA_L0_VSCROLL_L = $9F32    
        VERA_L0_VSCROLL_H = $9F33
        VERA_L1_CONFIG    = $9F34
        VERA_L1_MAPBASE   = $9F35
        VERA_L1_TILEBASE  = $9F36
        VERA_L1_HSCROLL_L = $9F37
        VERA_L1_HSCROLL_H = $9F38
        VERA_L1_VSCROLL_L = $9F39
        VERA_L1_VSCROLL_H = $9F3A
        
        ; Initialize VERA.
        LDA #(1<<1)
        STA VERA_CTRL           ; DCSEL=1
        LDA #200                ; DC_VSTOP uses 640x400 values even in 320x200 mode, but >> 1.
        STA VERA_DC_VSTOP

        LDA #(2<<1)
        STA VERA_CTRL           ; DCSEL=2
        LDA #%00010000
        STA $9F2C               ; Enable multiplier.

        LDA #$00
        STA VERA_CTRL           ; DCSEL=0, ADDRSEL[16]=0
        ;LDA #$41
        ;STA VERA_IEN           ; Scan line=ON, VSYNC=ON
        ; Enable layer 0, disable layer 1.
        LDA VERA_DC_VIDEO
        AND #%11001111
        ORA #%00010000
        STA VERA_DC_VIDEO       ; Scan line=ON, VSYNC=ON
        LDA #64
        STA VERA_DC_HSCALE
        STA VERA_DC_VSCALE
        ; Config layer 0 (Low-res, text).
        LDA #%00011000          ; Map Height = 32, Map Width = 64; T265C=ON; Bitmap Mode=OFF, Color Depth=1bpp.
        STA VERA_L0_CONFIG
        LDA #$D8                ; For $1B000 in VERA address space.
        STA VERA_L0_MAPBASE     ; Tile map base [16..9]. This is the font.
        LDA #$F8                ; For $1F000 in VERA address space, Tile is 8x8.
        STA VERA_L0_TILEBASE    ; Tile map base [16..11].
        ; Config layer 1 (Hi-res 320x200, tiled).
        LDA #%00010011          ; Map Height = 32, Map Width = 64; T256C=OFF; Bitmap Mode=OFF, Color Depth=8bpp.
        STA VERA_L1_CONFIG
        LDA #$D8                ; For $1B000 in VERA address space.poke
        STA VERA_L1_MAPBASE     ; Tile map base [16..9]. This is the font.
        LDA #$00                ; For $00000 in VERA address space, Tile is 8x8.
        STA VERA_L1_TILEBASE    ; Tile map base [16..11].
        
        ; Load 256 colors palette.
        ; Palette starts in VERA mem at $1FA00, each entry is two bytes:
        ;   GGGGBBBB
        ;   xxxxRRRR
        STZ VERA_ADDRx_L
        LDA #$FA
        STA VERA_ADDRx_M
        LDA #$11                ; Autoinc = 1
        STA VERA_ADDRx_H
        LDA #<palette_256_RGB
        STA q_ptr
        LDA #>palette_256_RGB
        STA q_ptr+1
        LDX #0
-       LDY #2
        ; Blue
        LDA (q_ptr),Y
        LSR
        LSR
        LSR
        LSR
        STA tmp_pal
        ; Green
        DEY
        LDA (q_ptr),Y
        AND #$F0
        ORA tmp_pal
        STA VERA_DATA0
        ; Red
        DEY
        LDA (q_ptr),Y
        LSR
        LSR
        LSR
        LSR
        STA VERA_DATA0
        LDA q_ptr
        CLC
        ADC #3
        STA q_ptr
        BCC +
        INC q_ptr+1
+       INX
        BNE -
        BEQ x16_pal_done

tmp_pal:    .byte 0

x16_pal_done:

.elif BUILD_ATARI
        ; Disable IRQs.
        ;LDA #$00
        ;STA $D20E           ; IRQEN
        ; Disable NMIs
        LDA #$00
        STA $D40E           ; NMIEN

        ; Copy charset ($E000–$E3FF) from ROM to RAM.
        LDX #0
-       LDA $E000,X
        STA $1000,X
        LDA $E100,X
        STA $1100,X
        LDA $E200,X
        STA $1200,X
        LDA $E300,X
        STA $1300,X
        INX
        BNE -
        
        ; Point to copied charset.
        LDA #$10
        STA $D409           ; CHBASE
        
        ; Now disable ROMs.
        LDA $D301           ; PORTB
        AND #%11111110      ; Clear bit 0 to disable OS ROM.
        ORA #%10000010      ; Set bits 1 to disable BASIC ROM. Set bit 7 ti disable Self-Test ROM.
        STA $D301
        ; All system ROMs disabled. We still have hw regs at $D000-D7FF.
        
        ; Replace NMI vector.
        LDA #<atari_NMI
        STA $FFFA
        LDA #>atari_NMI
        STA $FFFB
        ; Replace IRQ vector.
        LDA #<atari_IRQ
        STA $FFFE
        LDA #>atari_IRQ
        STA $FFFF

        ;LDA #$00            ; Clear Pokey SKCTL
        ;STA $D20F           ; SKCTL
        ;LDA #$03            ; Then Set to $03
        ;STA $D20F           ; SKCTL

        ; Disable ANTIC DMA
        LDA #$00            ; Disable display list DMA.
        STA $D400           ; DMACTL
        
        ; Copy new display list for text (lo-res).
        LDX #0
-       LDA atari_DL_text,X
        STA $1400,X
        INX
        CMP #$41            ; This is the jump.
        BNE -
        LDA #$00            ; Set jump address.
        STA $1400,X
        LDA #$14
        STA $1401,X
        
        ; Copy new display list for bitmap (hi-res).
        LDX #0
-       LDA atari_DL_bitmap,X
        STA $1500,X
        CMP #$0F            ; Do we need to expand the template ?
        BEQ +
        INX
        CMP #$41            ; Stop at the ANTIC jump (end), in case we don't find the expansion point.
        BNE -
        BEQ done_expansion  ; If we are here, we did not find the expansion point.
+       ; Expand template and complete display list.
        LDA #$0F
        LDY #99             ; Define 99 lines before we need a LMS to hop the 4 KB boundary.
exp_0:  STA $1500,X
        INX
        DEY
        BNE exp_0
        LDA #$4F             ; Line 100: Time for a LMS.
        STA $1500,X
        INX
        LDA #$00             ; Line 100 ptr LO
        STA $1500,X
        INX
        LDA #(>BITMAP_START)+$10 ; Line 100 ptr HI
        STA $1500,X
        INX
        LDA #$0F
        LDY #99             ; Other 99 lines for a total of 200.
exp_1:  STA $1500,X
        INX
        DEY
        BNE exp_1
done_expansion:
        LDA #$41            ; ANTIC Jump
        STA $1500,X
        LDA #$00            ; Set jump address.
        STA $1501,X
        LDA #$15
        STA $1502,X

        ; Set new display list for text (lo-res).
        LDA #$00            ; Low byte of display list address
        STA $D402           ; Store in DLISTL
        LDA #$14            ; High byte of display list address
        STA $D403           ; Store in DLISTH
        ; Enable ANTIC DMA
        LDA #$22            ; Enable display list DMA (and set normal playfield mode).
        STA $D400           ; DMACTL

        ; Enable NMIs
        LDA #$C0
        STA $D40E           ; NMIEN
        
        ; Enable IRQs
        ;LDA #$F7
        ;STA $D20E           ; IRQEN
        
        ; Set border color.
        LDA #$00
        STA COL_BORDER

.endif ; BUILD_ATARI


        ; Initialize unsigned mul tables. This is required also by "`", so do it now.
        JSR mulu_init 


.if BUILD_PET
        ; Detect PET 40 vs 80 columns now, before we print anything.
        LDX #40
        LDA $D5
        CMP #$4F
        BNE +
        LDX #80
+       STX cbm_columns
.endif


.if BUILD_B128
        LDA #80
        STA cbm_columns
.endif


.if !BUILD_BEEB
        ; Print intro message (first message printed must start with $93=CLS).
        LDA #<str_intro
        STA str_ptr
        LDA #>str_intro
        STA str_ptr+1
        JSR print_str
.endif

        ; Check machine.

.if BUILD_C64 ; Kawari is only available on C64, at the moment.
        ; Check for Kawari, trying to enable extended features.
        LDA #0
        STA kawari_coproc
        LDA #86 ; 'V'
        STA $D03F
        LDA #73 ; 'I'
        STA $D03F
        LDA #67 ; 'C'
        STA $D03F
        LDA #50 ; '2'
        STA $D03F
        LDA $D03F
        AND #$80
        BEQ +
        JMP no_kawari
+       LDA #MODE_KAWARI
        STA mode
        JSR kawari_coproc_probe
        STA kawari_coproc
        ; Print "Kawari found" message.
        LDA #<str_kawari
        STA str_ptr
        LDA #>str_kawari
        STA str_ptr+1
        JSR print_str
        LDA kawari_coproc
        BEQ +
        LDA #<str_coproc
        LDX #>str_coproc
        BNE kawari_print_suffix
+       LDA #<str_kawari_cr
        LDX #>str_kawari_cr
kawari_print_suffix:
        STA str_ptr
        STX str_ptr+1
        JSR print_str
        ; Disable bad-lines.
        LDA #%00000000          ; VIDEO_MODE1 = $50:
                                ;   -----000 : CHAR_PIXEL_BASE = 0.
                                ;   ----0--- : HIRES ALLOW BADLINES ON LOWRES MODE.
                                ;   ---0---- : HIRES ENABLE = 0 (first pass is lo-res).
                                ;   000----- : HIRES MODE (%010 = 320x200x16).
        STA $D037               ; Set VIDEO_MODE1.
        ; Zero out IDX regs
        LDA #$00
        STA $D035            ; VIDEO_MEM_1_IDX
        STA $D036            ; VIDEO_MEM_2_IDX
        LDA #$21             ; Enable extra regs overlay, and auto-increment mem port 1 on write.
        STA $D03F            ; VIDEO_MEM_FLAGS
        LDA #$00
        STA $D03A            ; VIDEO_MEM_1_HI
        ; Kawari allows us to define nice palette gradients.
        ;
        ; Setup DVI/VGA 
        ; DVI/VGA palette is a 16*4 array of RGBx (6 bits each, 4th byte unused).
        LDY #$40             ; Point to first PAL_RGB register.
        LDX #0
-       STY $D039            ; VIDEO_MEM_1_LO
        INY
        LDA kawari_palette_RGB,X ; This is 8 bit, so we convert it to 6 bits.
        LSR
        LSR
        STA $D03B            ; Write value to video mem 1 val (and auto-increment).
        INX
        CPX #16*4
        BNE -
        ;
        ; Setup LPA color palette, 16 bytes LUMA, 16 bytes PHASE, 16 bytes AMPL.
        LDY #$A0             ; Point to first LPA register.
        LDX #0
-       STY $D039            ; VIDEO_MEM_1_LO (update ptr as auto-increment does not seem to be working).
        INY
        LDA kawari_palette_LPA,X  ; No conversion needed.
        STA $D03B            ; Write value to video mem 1 val (and auto-increment).
        INX
        CPX #16*3
        BNE -        
        ; Set color of first 256 bytes of CRAM to make intro text visible after redefining palette.
        LDX #$00
        LDA #$09
-       STA COL_RAM,X
        INX
        BNE -

no_kawari:

        ; Just map RAM and I/O. We don't need no Kernal.
        LDA $01
        AND #$F8
        ORA #$05
        STA $01
.endif ;BUILD_C64
        

.if BUILD_C128
        ; Detect C128.
        LDA $D030
        AND #$02           ; Check VIC-IIe test bit (should be 0 on a C128).
        BNE no_C128        ; This is not a C128.
        
        ; Check for 80-col mode.
        LDA $D7
        AND #$80
        BEQ no_VDC
    
        ; We are using the VDC (8563 or 8568).
        LDA $D030          ; Enable 2 MHz mode.
        ORA #$01
        STA $D030
        LDA #MODE_VDC
        STA mode
        
        ; Enable 64K mode for VRAM amount probe.
        LDX #$1C            ; VDC[CB]: [7..5] = Character base address (A15-A13); [4] = RAM-Type.
        LDA #$20            ; Set Character base address to $2000.
        ORA #$10            ; Set RAM-Type to 4464 (64 KBytes).
        JSR vdc_reg_write
        
        ; Check VDC VRAM available (16KB or 64KB).
        LDA #37             ; Use prime number for one-shot check.
        LDX #$FF            ; X: addr [LO]
        LDY #$07            ; Y: addr [HI]
        JSR vdc_mem_write
        LDX #$FF            ; X: addr [LO]
        LDY #$47            ; Y: addr [HI]
        JSR vdc_mem_read
        CMP #37
        BEQ no_vdc_64K

        ; VDC has 64K
        LDA #$01
        STA vdc_has_64K

no_vdc_64K:

        ; Clear VDC screen.
        LDA #$00
        LDY #$00
        JSR vdc_cls

;        ; Print "PLEASE WAIT..."
;        LDX #$00            ; X: addr [LO]
;        LDY #$00            ; Y: addr [HI]
;-       LDA str_vdc_wait,X
;        BEQ +
;        ; X: addr [LO]
;        JSR vdc_mem_write
;        INX
;        BNE -
;        BEQ +
;.enc "screen"
;str_vdc_wait: .text "vdc "
;str_vdc_mem:  .text "16kb. please wait...", 0
;.enc "none"
;+       
no_VDC:
.endif ;BUILD_C128

no_C128:
       
        ; Common C64, C128, MEGA65 initialization.
.if BUILD_C64 | BUILD_C128 | BUILD_MEGA65
        ; Setup CIA1
        LDA #$FF
        STA $DC02 ; DDRA all R/W
        STA $DC03 ; DDRB all R/W
        
        ; Setup VIC-II
        LDA #$00
        STA COL_BORDER
        LDA #$00
        STA COL_BGND
.elif BUILD_TED
        LDA #$FF
        STA $FD30         ; 6529B Keyboard scan mask.
        ; Init TED Time #1 for user input timing.
        LDA #$00
        STA $FF00
        LDA #$04
        STA $FF01
        LDA #$08          ; Set video matrix at $800
        STA $FF14
        ; Unmap ROM out of the way.
        LDA #$00   ; Dummy value.
        STA $FF3F  ; Any write to this register unmaps ROM.

        ; Setup TED
        LDA #$00
        STA COL_BORDER
        LDA #$00
        STA COL_BGND
.endif
        

.if BUILD_VIC20
        ; VIC20 initialization.
        LDA #$7F
        STA $911E     ; Disable VIA1 NMI.
        STA $912E     ; Acknowledge VIA2 interrupts.
        STA $912D     ; Disable VIA2 interrupts.
        ; Set background to black and border colors (i.e. multicolor %01) to white.
        COL_VIC_BORDER = 1 ; Must be <= 7.
        LDA #$00 | COL_VIC_BORDER  ; [7..4]=Background, 3=Reverse, [2..1]=Border.
        STA $900F
        ; Set auxiliary color (i.e. multicolor %11) to cyan.
        COL_VIC_AUX = 3 ; Must be <= 7.
        LDA #COL_VIC_AUX<<4
        STA $900E

        ; Set Screen RAM location at $0200 and Color RAM at $9600.
        ;  SCR_RAM[13-10] = $9005 [7..4]
        ;  SCR_RAM[9]     = $9002 [7]
        LDA #$80
        STA $9005
        LDA #$80|22
        STA $9002
;r JMP r
        
        ; Init VIAs for joystick reading (joystick input uses both VIAs).
        LDA #$00
        STA $9113 ; VIA1 DDRA
        STA $9122 ; VIA2 DDRB

        ; Too tight in here, as we need to define a "bitmap" charset (256 chars, 16 lines each): $1000-$1FFF.
        JMP $2400
        * = $2400
.endif


.if BUILD_PET
        ; Check if we have more than 2 KB video RAM.
        ; This is required to avoid setting "Color RAM" over mirrored Screen RAM.
        LDY $8000
        LDA #$20
        STA $8000
        LDA #$00
        STA $8800
        CMP $8000
        BEQ +
        ; Init extra video RAM in case it's Color RAM.
        LDA #$0F
        LDX #$00
-       STA $8800,X
        STA $8900,X
        STA $8A00,X
        STA $8B00,X
        INX
        BNE -
        LDA #1
+       STA pet_more_than_2KB_vram
        STY $8000

        ; Print "Press space" msg.
        LDA #<str_press_space
        STA str_ptr
        LDA #>str_press_space
        STA str_ptr+1
        JSR print_str
        
        LDX #'m'-64
        STX $8000
wait_pet_key:
        LDA #6              ; Select row 8 (either keyboard)
        STA $E810           ; PIA1:PA
        LDA $E812           ; PIA1:PB
        AND #$02            ; Check for 'C'.
        BNE no_C
        ; 'C' pressed. Invert color flag.
        LDX #'m'-64
        LDA pet_color
        EOR #$01
        STA pet_color
        BEQ is_mono
        LDX #'c'-64
is_mono:
        STX $8000
wait_release_C:
        LDA $E812           ; PIA1:PB
        AND #$02            ; Check for 'C'.
        BEQ wait_release_C

no_C:   LDA #8              ; Select row 8 (business keyboard)
        STA $E810           ; PIA1:PA
        LDA $E812           ; PIA1:PB
        AND #$04            ; Check for 'Space'.
        BNE +
        LDA #1              ; business keyboard detected
        STA pet_business_keyb
        JMP space_pressed
+       LDA #9              ; Select row 9 (normal keyboard)
        STA $E810           ; PIA1:PA
        LDA $E812           ; PIA1:PB
        AND #$04            ; Check for 'Space'.
        BNE wait_pet_key
space_pressed:    

.endif        

.if !BUILD_PET
        ; Print wait msg.
        LDA #<str_wait
        STA str_ptr
        LDA #>str_wait
        STA str_ptr+1
        JSR print_str
.endif
    
        ; Only build squares table if we have at least 64 KB RAM.
.if BUILD_C64 | BUILD_C128 | BUILD_MEGA65 | BUILD_TED | BUILD_ATARI | BUILD_B128
        ; Initialize Q4.10 squares table.
        JSR init_squares_q4_10
.endif
.if BUILD_C64
        LDA kawari_coproc
        BEQ +
        JSR kawari_coproc_upload
+
.endif


.if BUILD_ATARI
        ; Enable special GTIA mode (16 luma).
        LDA $D01B
        AND #$3F
        ORA #%01000000       ; Set the GTIA mode bits (7-6) for 1 color / 16 luma.
        STA $D01B            ; PRIOR
        
        ; Customize the first 16 characters to display solid luma patterns (2x8 pixels).
        LDA #%00000000
        LDX #$00
nxt_char_pattern:
        LDY #8               ; Fill all 8 char lines.
-       STA $1000,X
        INX
        DEY
        BNE -
        CLC
        ADC #%00010001       ; Go to next pattern (2 pixels per char line).
        BCC nxt_char_pattern
.endif

        ; Enter main Mandelbrot code.        
        JSR Mandelbrot
exit:
        ; We'll never get back to here.
        ; We can't return to BASIC, as we have messed up the system quite good.
        ; Besides, there is no QUIT button ;-)
        RTS 


;==============================================================
; Strings
str_intro:
        .byte $93 ;Clear screen.      
        ;.text $0D, "..!? 012349 ABC abcdefghijklmnop" ; Used for testing.
        .text $0D
        .text "ddt's fixed-point mandelbrot", $0D
        .text "version 2026-12-14", $0D
        ;.text "https://github.com/0x444454/mandelbr8", $0D
        .byte $00

.if BUILD_C64
str_kawari:
        .text "found kawari.", $00
str_coproc:
        .text " coproc found."
str_kawari_cr:
        .byte $0D, $00
.endif        

str_wait:
        .text "please wait...", $0D
        .byte $00

str_press_space:
        .text $0D, "press 'c' to switch mono/color mode.", $0D
        .text "press 'space' to start...", $0D
        .byte $00
;==============================================================
; PET and CBM-II (B128) stuff

.if BUILD_PET | BUILD_B128
pet_more_than_2KB_vram:     .byte 0   ; Flag (0:<=2KB, 1: >2KB).
pet_color:                  .byte 0   ; Flag (0:normal, 1:color).
pet_business_keyb:          .byte 0   ; Flag (0:normal, 1:business).

pet_scratch:                .byte 0

iter_to_PETSCII: .byte $20, $3A, $2D, $2B, $57, $30, $2A, $51
                 .byte $54, $5A, $58, $58, $23, $18, $0F, $2E

cbm_columns:                .byte 40  ; Number of char columns.
.endif

;==============================================================
; Atari stuff
           
.if BUILD_ATARI
; Atari display list for text mode (lo-res).
atari_DL_text:
    .fill   3, $70              ; Blank 8 lines.
    .byte      $42              ; ANTIC mode 2 (40x25), 1 line + set ptr.
    .byte      <SCR_RAM         ; SCR_RAM LO
    .byte      >SCR_RAM         ; SCR_RAM HI
    .fill  24, $02              ; ANTIC mode 2 (40x25), 24 more lines.
    .byte      $41              ; Jump and wait for vertical blank.
    .byte      <atari_DL_text   ; Jump address LO
    .byte      >atari_DL_text   ; Jump address HI

; Atari display list for text mode (hi-res).
atari_DL_bitmap:
    .fill   3, $70              ; Blank 8 lines.
    .byte      $4F              ; ANTIC mode F.1 (80x200), 1 line + set ptr.
    .byte      <BITMAP_START    ; bitmap LO
    .byte      >BITMAP_START    ; bitmap HI
    .fill   1, $0F              ; ANTIC mode F.1 (80x200), 199 more lines.
                                ; NOTE: Just one line in this template. We'll expand it during copy.
    .byte      $41              ; Jump and wait for vertical blank.
    .byte      <atari_DL_bitmap ; Jump address LO
    .byte      >atari_DL_bitmap ; Jump address HI

; Atari NMI routine.
atari_NMI:
        INC frame_couter
        RTI

frame_couter: .byte 0

; Atari IRQ routine.
atari_IRQ:
        INC $401
        RTI
.endif
           
;------------- system & configs -------------

.if BUILD_C64
  SCR_RAM      = $0400
  COL_RAM      = $D800
  COL_BORDER   = $D020
  COL_BGND     = $D021
  LORES_W      = 40
  LORES_H      = 25
  HIRES_W      = 160
  HIRES_H      = 200
  HIRES_TILE_W = 4
  HIRES_TILE_H = 8  
  BITMAP_START = $2000
.elif BUILD_C128
  SCR_RAM      = $0400
  COL_RAM      = $D800
  COL_BORDER   = $D020
  COL_BGND     = $D021
  LORES_W      = 40
  LORES_H      = 25
  HIRES_W      = 160        ; NOTE: This is for VIC-II hires (not VDC).
  HIRES_H      = 200        ; NOTE: This is for VIC-II hires (not VDC).
  HIRES_TILE_W = 4          ; NOTE: This is for VIC-II hires (not VDC).
  HIRES_TILE_H = 8          ; NOTE: This is for VIC-II hires (not VDC).
  BITMAP_START = $2000
.elif BUILD_MEGA65
  SCR_RAM      = $0800
  COL_RAM      = $D800
  COL_BORDER   = $D020
  COL_BGND     = $D021
  LORES_W      = 40
  LORES_H      = 25
  HIRES_W      = 320        ; NOTE: This is for VIC-IV hires
  HIRES_H      = 200        ; NOTE: This is for VIC-IV hires
  HIRES_TILE_W = 8          ; NOTE: This is for VIC-IV hires
  HIRES_TILE_H = 8          ; NOTE: This is for VIC-IV hires
  BITMAP_START = $20000
.elif BUILD_X16
  SCR_RAM      = $1B000     ; In VERA address space.
  COL_RAM      = 0          ; No Color RAM (because it's interleaved in Screen RAM).
  COL_BORDER   = $9F2C
  COL_BGND     = $9F2C
  LORES_W      = 40
  LORES_H      = 25         ; There are actually 30 lines, but only 1024 tiles, so we must stop at 25 :-(
  HIRES_W      = 320
  HIRES_H      = 200
  HIRES_TILE_W = 8
  HIRES_TILE_H = 8
  BITMAP_START = $00000     ; In VERA address space.
.elif BUILD_TED
  SCR_RAM      = $0C00      ; Video matrix
  COL_RAM      = $0800      ; Attributes matrix
  COL_BORDER   = $FF19
  COL_BGND     = $FF15      ; Background register #0
  LORES_W      = 40
  LORES_H      = 25
  HIRES_W      = 160
  HIRES_H      = 200
  HIRES_TILE_W = 4
  HIRES_TILE_H = 8  
  BITMAP_START = $2000
.elif BUILD_VIC20
  SCR_RAM      = $0200      ; Video matrix.
  COL_RAM      = $9600
  COL_BORDER   = $900F      ; Border and background are in the same register. Border is [2..0].
  COL_BGND     = $900F      ; Border and background are in the same register. Background is [7..4].
  LORES_W      = 22
  LORES_H      = 22
  HIRES_W      = LORES_W*4
  HIRES_H      = LORES_H/2*16   ; I.e. 11 rows of chars, 16 lines per char.
  HIRES_TILE_W = 4
  HIRES_TILE_H = 8
  BITMAP_START = $1000      ; Charset defined at $1000.
.elif BUILD_PET
  SCR_RAM      = $8000      ; Video matrix.
  COL_RAM      = $8800      ; Only works on PET supporting color.
  COL_BORDER   = $FFFF      ; Dummy.
  COL_BGND     = $FFFF      ; Dummy.
  LORES_W      = 40
  LORES_H      = 25
  HIRES_W      = 0
  HIRES_H      = 0
  HIRES_TILE_W = 0
  HIRES_TILE_H = 0
  BITMAP_START = $0000
.elif BUILD_B128
  SCR_RAM      = $D000      ; Video matrix (bank 15).
  COL_RAM      = $0000      ; No Color RAM.
  COL_BORDER   = $FFFF      ; Dummy.
  COL_BGND     = $FFFF      ; Dummy.
  LORES_W      = 40         ; This is for the 40-col model (though we currently support only 80-col model).
  LORES_H      = 25
  HIRES_W      = 0
  HIRES_H      = 0
  HIRES_TILE_W = 0
  HIRES_TILE_H = 0
  BITMAP_START = $0000      ; No bitmap.
.elif BUILD_ATARI
  SCR_RAM      = $0400      ; Video matrix.
  COL_RAM      = $0400      ; ?
  COL_BORDER   = $D01A      ; COLBK (border is same as background).
  COL_BGND     = $D01A      ; ?
  LORES_W      = 40
  LORES_H      = 25
  HIRES_W      = 80
  HIRES_H      = 200
  HIRES_TILE_W = 2
  HIRES_TILE_H = 8
  BITMAP_START = $2060      ; Bitmap starts at $2060 to allow hitting $3000 exactly in the middle of the screen (ANTIC 4KB limitation). 
.elif BUILD_BEEB
  SCR_RAM      = $3000      ; Video matrix (this is actually a MODE 2: bitmap).
  COL_RAM      = $3000      ; No color RAM. Unfortunately, TASS64 has no .ifdef.
  COL_BORDER   = $FFFF      ; Dummy.
  COL_BGND     = $FFFF      ; Dummy.
  LORES_W      = 40
  LORES_H      = 32
  HIRES_W      = 160
  HIRES_H      = 255
  HIRES_TILE_W = 4
  HIRES_TILE_H = 8
  BITMAP_START = $3000
.elif BUILD_APPLE2
  SCR_RAM      = $0400      ; Video matrix.
  COL_RAM      = $0000      ; Not present.
  COL_BORDER   = $FFFF      ; Dummy.
  COL_BGND     = $FFFF      ; Dummy.
  LORES_W      = 40
  LORES_H      = 24
  HIRES_W      = 140
  HIRES_H      = 192
  HIRES_TILE_W = 7
  HIRES_TILE_H = 8
  BITMAP_START = $2000  
.endif


; The following is a bitmask, for faster checks.
MODE_VIC      =   $01       ; VIC-like video. E.g. VIC, VIC-II, VIC-III, VIC-IV, TED, PET, et cetera.
MODE_KAWARI   =   $02
MODE_VDC      =   $04
MODE_BEEB     =   $08

mode:           .byte MODE_VIC  ; Default to VIC mode.
res:            .byte 0         ; 0 if text/lo-res, 1 if hi-res. Default to text/lo-res.

.if BUILD_C128
vdc_has_64K:            .byte 0     ; Boolean: 0=false; non-0=true.
vdc_hires_even_color:   .byte 0     ; Color of current hires even pixel.
.endif

.if BUILD_C64
kawari_coproc: .byte 0      ; If non-zero, the Kawari coprocessor is present (firmware v1.20+).

; If we have a Kawari, check if we need to dispatch coproc.
kawari_first_tile:
        LDA kawari_coproc
        BEQ +
        JMP kawari_coproc_pass
+       JMP first_tile

kawari_palette_RGB:
    .byte   0,   0,   0,  0
    .byte  10,   7,  40,  0
    .byte   9,   1,  60,  0
    .byte   4,   4,  73,  0
    .byte   0,   7, 100,  0
    .byte  12,  44, 138,  0
    .byte  24,  82, 177,  0
    .byte  57, 125, 209,  0
    .byte 134, 181, 229,  0
    .byte 211, 236, 248,  0
    .byte 241, 233, 191,  0
    .byte 248, 201,  95,  0
    .byte 255, 170,   0,  0
    .byte 204, 128,   0,  0
    .byte 153,  87,   0,  0
    .byte 106,  52,   3,  0
kawari_palette_LPA:
    .byte $19, $02, $00, $20, $27, $2e, $30, $33, $36, $38, $37, $35, $33, $30, $2c, $28 ; Luma  (6 bits).
    .byte $00, $00, $00, $0a, $05, $f0, $e0, $d0, $ca, $70, $66, $66, $63, $61, $69, $6a ; Phase (8 bits).
    .byte  $0,  $8,  $c,  $f,  $f,  $f,  $f,  $f,  $6,  $4,  $b,  $f,  $e,  $f,  $f,  $f ; Amp   (4 bits).
.endif

.if BUILD_MEGA65 | BUILD_X16
palette_256_RGB:
    .byte     0,   0,   0    ,   0,  17,  89    ,   0,  41, 141    ,  14,  57, 145    ,  38,  72, 143    ,  67,  89, 135    , 100, 108, 123    , 139, 130, 109
    .byte   195, 162,  90    , 234, 186,  82    , 247, 209,  96    , 247, 217, 148    , 240, 217, 172    , 230, 217, 194    , 221, 217, 211    , 216, 214, 217
    .byte   214, 206, 217    , 212, 195, 217    , 210, 182, 217    , 209, 168, 217    , 207, 152, 217    , 205, 135, 217    , 204, 118, 217    , 202, 101, 217
    .byte   199,  81, 215    , 196,  64, 213    , 193,  48, 210    , 190,  34, 209    , 186,  23, 207    , 181,  15, 207    , 175,  10, 207    , 170,   9, 207
    .byte   164,  11, 209    , 156,  15, 210    , 148,  21, 212    , 139,  29, 214    , 129,  38, 216    , 119,  49, 219    , 109,  61, 222    ,  98,  73, 224
    .byte    87,  87, 227    ,  77, 100, 230    ,  69, 112, 232    ,  60, 125, 235    ,  53, 137, 237    ,  46, 149, 240    ,  39, 160, 242    ,  34, 171, 244
    .byte    30, 181, 246    ,  27, 190, 248    ,  26, 197, 249    ,  26, 204, 251    ,  28, 211, 252    ,  34, 218, 253    ,  45, 224, 254    ,  58, 229, 255
    .byte    74, 234, 255    ,  92, 238, 255    , 110, 241, 255    , 128, 243, 255    , 144, 245, 255    , 159, 247, 255    , 173, 248, 255    , 186, 249, 255
    .byte   197, 250, 255    , 207, 251, 255    , 215, 251, 255    , 220, 252, 255    , 222, 252, 255    , 221, 252, 255    , 217, 252, 255    , 209, 252, 255
    .byte   199, 252, 255    , 187, 251, 255    , 174, 250, 255    , 159, 248, 255    , 144, 247, 255    , 129, 245, 255    , 115, 243, 255    , 101, 241, 255
    .byte    88, 239, 255    ,  76, 237, 255    ,  66, 234, 255    ,  58, 232, 251    ,  52, 230, 247    ,  48, 227, 241    ,  47, 225, 235    ,  48, 223, 228
    .byte    51, 220, 220    ,  55, 217, 212    ,  59, 214, 202    ,  65, 211, 192    ,  72, 208, 181    ,  79, 204, 169    ,  87, 200, 157    ,  95, 197, 145
    .byte   104, 193, 132    , 114, 189, 120    , 122, 186, 109    , 130, 184,  99    , 138, 181,  89    , 146, 178,  79    , 153, 176,  69    , 161, 174,  60
    .byte   169, 171,  50    , 176, 169,  41    , 183, 168,  33    , 189, 166,  26    , 195, 165,  19    , 200, 164,  12    , 205, 164,   7    , 210, 164,   2
    .byte   213, 164,   0    , 217, 165,   0    , 221, 167,   0    , 224, 169,   0    , 227, 172,   0    , 229, 176,   0    , 232, 180,   0    , 234, 184,   0
    .byte   236, 189,   0    , 238, 194,   0    , 240, 199,   0    , 242, 204,   0    , 243, 209,   0    , 244, 213,   0    , 245, 217,   0    , 246, 221,   0
    .byte   247, 224,   0    , 248, 228,   0    , 249, 231,   0    , 249, 233,   0    , 250, 234,   0    , 251, 234,   0    , 251, 234,   0    , 252, 234,   0
    .byte   253, 234,   0    , 253, 234,   0    , 254, 234,   0    , 255, 234,   0    , 255, 230,   0    , 255, 223,   0    , 255, 215,   0    , 255, 205,   0
    .byte   255, 194,   0    , 255, 181,   0    , 255, 168,   0    , 255, 154,   0    , 255, 139,   0    , 255, 125,   0    , 255, 113,   0    , 255, 102,   0
    .byte   255,  91,   0    , 255,  81,   0    , 255,  71,   0    , 255,  62,   0    , 255,  52,   0    , 255,  44,   0    , 255,  35,   0    , 255,  28,   0
    .byte   255,  20,   0    , 255,  14,   0    , 255,   8,   0    , 255,   4,   0    , 255,   0,   0    , 251,   0,   1    , 246,   0,   3    , 241,   0,   4
    .byte   236,   0,   6    , 230,   0,   7    , 224,   0,   9    , 217,   0,  11    , 210,   0,  13    , 203,   0,  15    , 195,   0,  18    , 188,   0,  20
    .byte   180,   0,  22    , 171,   0,  25    , 163,   0,  27    , 155,   0,  30    , 146,   0,  32    , 137,   0,  35    , 129,   0,  37    , 126,   0,  38
    .byte   123,   0,  39    , 121,   0,  39    , 119,   0,  40    , 117,   0,  41    , 115,   0,  41    , 112,   1,  42    , 110,   1,  43    , 108,   1,  43
    .byte   106,   2,  44    , 104,   2,  44    , 102,   3,  45    , 100,   3,  46    ,  97,   4,  46    ,  95,   4,  47    ,  93,   5,  48    ,  91,   5,  48
    .byte    89,   6,  49    ,  87,   6,  50    ,  85,   6,  50    ,  83,   7,  51    ,  80,   7,  51    ,  78,   8,  52    ,  76,   8,  53    ,  74,   9,  53
    .byte    72,   9,  54    ,  70,  10,  54    ,  68,  10,  55    ,  66,  11,  55    ,  64,  11,  56    ,  62,  11,  57    ,  60,  12,  57    ,  59,  12,  58
    .byte    57,  13,  58    ,  55,  13,  59    ,  53,  14,  59    ,  51,  14,  60    ,  49,  15,  61    ,  47,  15,  61    ,  45,  15,  62    ,  44,  16,  62
    .byte    42,  16,  63    ,  40,  17,  63    ,  39,  17,  64    ,  37,  17,  64    ,  35,  18,  65    ,  33,  18,  65    ,  32,  18,  66    ,  30,  19,  66
    .byte    29,  19,  67    ,  27,  20,  67    ,  26,  20,  68    ,  24,  20,  68    ,  23,  20,  68    ,  21,  21,  69    ,  20,  21,  69    ,  18,  21,  70
    .byte    17,  22,  70    ,  16,  22,  70    ,  14,  22,  71    ,  13,  22,  71    ,  12,  23,  72    ,  10,  23,  72    ,   9,  23,  72    ,   8,  23,  73
    .byte     7,  23,  73    ,   6,  24,  73    ,   5,  24,  74    ,   4,  24,  74    ,   3,  24,  74    ,   2,  24,  74    ,   1,  24,  75    ,   0,  24,  75
.endif

.if BUILD_MEGA65
; This is needed by the Mega65 to swap the two nibbles of a palette component.
swap_nibbles:
        TAZ
        AND #$0F        ; low nibble
        ASL             ; << 4
        ASL
        ASL
        ASL
        STA SN_TMP      ; save high nibble
        TZA
        AND #$F0        ; high nibble
        LSR             ; >> 4
        LSR
        LSR
        LSR
        ORA SN_TMP
        RTS

sn_tmp: .byte 0
.endif        


;------------- print routine (no Kernal was harmed in the making of this routine) -------------
; Print zero-terminated string pointed to by (str_ptr), max 255 chars.
; This routine trashes registers and changes (str_ptr).
print_str:

.if BUILD_VIC20
        ; Unimplemented on VIC-20.
        RTS
.elif BUILD_X16
        JSR calc_scr_addr   ; Set VERA addr based on cursor pos.
.endif

pr_ch:
        LDY #0             ; Clear index.
        LDA (str_ptr),Y    ; Load the next char from the message.
        BNE pr_no_EOS
        ; If character is 0 (end of string), return.
        RTS

pr_no_EOS:
        CMP #$0D           ; <CR>
        BNE pr_no_CR
        LDA #0
        STA cursor_x
        INC cursor_y
        JSR calc_scr_addr
        JMP done_char
pr_no_CR:
        CMP #$93           ; <CLS>
        BNE pr_no_CLS

        JSR clear_screen

        ; End clear screen. Reset cursor.
        LDA #$00
        STA cursor_x
        STA cursor_y
        JSR calc_scr_addr
        JMP done_char

pr_no_CLS:       
        ; ASCII char. Convert to screen code.
        CLC
        CMP #32
.if BUILD_C64 | BUILD_C128 | BUILD_MEGA65 | BUILD_X16 | BUILD_TED | BUILD_PET | BUILD_B128
        BPL +
        ADC #128 ; Commodore
.else
        BCC +
        ; ASCII lower than 32.
        SBC #32 ; Atari
.endif        
        JMP done_conv
+       CMP #64
        BMI done_conv
        CMP #97
        BPL +
        SEC
.if BUILD_C64 | BUILD_C128 | BUILD_MEGA65 | BUILD_X16 | BUILD_TED | BUILD_PET | BUILD_B128  
        SBC #64
.else
        SBC #32 ; ATARI
.endif        
        JMP done_conv
+       CMP #128
        BPL done_conv
.if BUILD_C64 | BUILD_C128 | BUILD_MEGA65 | BUILD_X16 | BUILD_TED | BUILD_PET | BUILD_B128
        SEC
        SBC #32
.endif        
        JMP done_conv
        LDA #46        ; Unkown. Use ".".
done_conv:
        ; Normal screen code.
        LDY #$00
.if BUILD_C128
        LDX mode
        CPX #MODE_VDC
        BEQ set_char_VDC
        ; C128 VIC-IIe
        STA (scr_ptr),Y
        JMP +
set_char_VDC:
        ; C128 VDC
        PHA
        LDA scr_ptr+1
        SEC
        SBC #$04
        TAY             ; Y: VRAM addr [HI]
        LDX scr_ptr     ; X: VRAM addr [LO]
        PLA             ; A: Byte value to write.
    ;LDA #$00
    ;TAX
    ;TAY
        JSR vdc_mem_write
+
.elif BUILD_B128
        ; B128: Switch "LDA/STA (zp),Y" to bank 15 (ROM and I/O).
        PHA
        LDA #15
        STA $01
        PLA
        STA (scr_ptr),Y
        ; Switch back to bank 1.
        LDA #1
        STA $01
.elif BUILD_X16
        ; On X16, calc_scr_addr has setup VERA addr to SCR_RAM and increment to 1.
        STA VERA_DATA0      ; Screen code.
        LDA #$01
        STA VERA_DATA0      ; Color.
.else
        ; Other machines.
        STA (scr_ptr),Y
.endif        
        
done_char_move_pos:
        INC cursor_x
        INC scr_ptr
        BNE +
        INC scr_ptr+1
+
done_char:    
        INC str_ptr         ; Increase char*.
        BNE +
        INC str_ptr+1
+       JMP pr_ch
pr_end:
        RTS


calc_scr_addr:
        ; Default to 40 columns. Mul by 40.
.if BUILD_PET | BUILD_B128
        LDA cbm_columns
.elif BUILD_X16
        LDA #128             ; VERA row modulo must use powers of 2: 64 map cells * 2 bytes each = 128.
.else
        LDA #40
.endif        
        STA x0
.if BUILD_C128        
        LDA mode
        AND #MODE_VDC
        BEQ +
        ASL x0             ; Actually, it is 80 columns.
+       
.endif
        LDA cursor_y
        STA y0
        LDA #$00           ; 256x256 chars will be enough for everyone...
        STA x1
        STA y1
        JSR multiply_16bit_unsigned
        ; Y-offset is in [z0..z1].
        LDA z0
        CLC
        ADC cursor_x
        STA scr_ptr
        LDA #$00
        ADC z1
        ADC #>SCR_RAM
        STA scr_ptr+1
.if BUILD_X16
        STZ VERA_CTRL       ; Select VERA ADDR0.
        STA VERA_ADDRx_M
        LDA #SCR_RAM/65536
        ADC #$00            ; In case of future VERA with > 128 KB.
        ORA #$10            ; Auto-inc by 1.
        STA VERA_ADDRx_H
        LDA scr_ptr
        STA VERA_ADDRx_L
.endif        
        RTS

cursor_x:   .byte 0
cursor_y:   .byte 0


;------------- clear screen -------------
clear_screen:
.if BUILD_B128
        ; B128 clear screen.
        LDA #15
        STA $1
        LDA #<SCR_RAM
        STA $04
        LDA #>SCR_RAM
        STA $05
        LDY #0
cls_B128_page:        
        LDA #' '
cls_B128_b:
        STA ($04),Y
        INY
        BNE cls_B128_b
        INC $05
        LDA $05
        CMP #$D8            ; End of SCR_RAM.
        BNE cls_B128_page
        LDA #1
        STA $1
        RTS
.endif

.if BUILD_BEEB
        ; Just clear the entire bitmap: $3000..$7FFF
        LDA #$00
        STA bmp_ptr
        LDA #$30
        STA bmp_ptr+1
        LDY #0
nxt_page:
        LDA #$00
-       STA (bmp_ptr),Y
        INY
        BNE -
        INC bmp_ptr+1
        LDA bmp_ptr+1
        CMP #$80
        BNE nxt_page
        RTS
.endif

.if BUILD_VIC20
        LDA res
        BNE clear_hi
        ; Clear lo-res
        ;
        ; Screen RAM
        LDX #$00
        LDA #' '
-       STA SCR_RAM,X
        STA SCR_RAM+$100,X
        INX
        BNE -
        ; Color RAM
        LDA #$00
-       STA COL_RAM,X
        STA COL_RAM+$100,X
        INX
        BNE -
        RTS

clear_hi:
        ; Clear hi-res
        LDA #<BITMAP_START
        STA bmp_ptr
        LDA #>BITMAP_START
        STA bmp_ptr+1
        LDY #0
nxt_page:
        LDA #$00
-       STA (bmp_ptr),Y
        INY
        BNE -
        INC bmp_ptr+1
        LDA bmp_ptr+1
        CMP #>BITMAP_START + $10 ; We clear $1000 bytes.
        BNE nxt_page
        RTS
.endif

        LDA mode
.if BUILD_C64
        AND #MODE_VIC | MODE_KAWARI
.else
        AND #MODE_VIC
.endif
        BEQ no_vic2ish
        LDX #$00
.if BUILD_C64 | BUILD_C128 | BUILD_MEGA65 | BUILD_TED | BUILD_PET
        LDA #$A0 ; Use reverse spaces.
.elif BUILD_X16
        STZ cursor_x
        STZ cursor_y
        JSR calc_scr_addr   ; Set VERA ADDR to start of map and inc to 1.
        LDA #$A0 ; Use reverse spaces.
        LDY #0   ; Color.
.else
        LDA #$20 ; Use spaces.
.endif

-       
.if BUILD_X16
        ; VERA autoinc = 1.
        STA VERA_DATA0      ; Char.
        STY VERA_DATA0      ; Color.
        STA VERA_DATA0      ; Char.
        STY VERA_DATA0      ; Color.
        STA VERA_DATA0      ; Char.
        STY VERA_DATA0      ; Color.
        STA VERA_DATA0      ; Char.
        STY VERA_DATA0      ; Color.
        STA VERA_DATA0      ; Char.
        STY VERA_DATA0      ; Color.
        STA VERA_DATA0      ; Char.
        STY VERA_DATA0      ; Color.
        STA VERA_DATA0      ; Char.
        STY VERA_DATA0      ; Color.
        STA VERA_DATA0      ; Char.
        STY VERA_DATA0      ; Color.
.else
        STA SCR_RAM,X
        STA SCR_RAM+$100,X
        STA SCR_RAM+$200,X
        STA SCR_RAM+$300,X
.endif        

.if BUILD_PET
        LDY cbm_columns
        CPY #80
        BNE +
        STA SCR_RAM+$400,X
        STA SCR_RAM+$500,X
        STA SCR_RAM+$600,X
        STA SCR_RAM+$700,X        
+        
.endif

        INX
        BNE - ; Print till zero term or max 256 chars.
      
        ; Clear attribs (and some more) to white.
        LDX #$00
.if BUILD_C64 | BUILD_C128 | BUILD_TED       
        LDA #$71 ; Commodore: White (upper nibble is only used by TED for luma).
.elif BUILD_MEGA65 | BUILD_X16 
        LDA #$00 ; Palette entry 0 should be black.
.else
        LDA #$00 ; Atari and others: Black.
.endif

.if COL_RAM
-       STA COL_RAM,X
        STA COL_RAM+$100,X
        STA COL_RAM+$200,X
        STA COL_RAM+$300,X
        INX
        BNE - ; Print till zero term or max 256 chars.
.endif        
        RTS
no_vic2ish:  

.if BUILD_C128
        LDA mode
        AND #MODE_VDC
        BEQ +
        ; VDC clear (A=attr, Y=char).
        LDA #$0F        ; Attr white.
        LDY #$00        ; Char 0 "@".
        JSR vdc_cls
        RTS
+   
.endif
   
        RTS

    
;------------- Switch lo/hi res -------------
; Note: Not all platforms support switching.
; Output: Z = 0 if mode switch succeeded (use BNE to branch on success).
; Clobbered: A, X
switch_res:
        LDA res
        TAX             ; Save to revert on error.
        EOR #$01        ; Toggle resolution.
        STA res
        JSR apply_mode
        BNE +           ; Success.
        STX res         ; ERROR: Revert res.
+       RTS


;------------- Apply mode -------------
; Configure machine based on current mode and resolution setting.
; Output: Z = 0 if mode switch succeeded (use BNE to branch on success).
; Clobbered: A, X
apply_mode:
        LDA mode

.if BUILD_C64 | BUILD_C128
    .if BUILD_C128
        CMP #MODE_VDC
        BNE chk_VIC2_res
        ; VDC
        LDA res
        BNE +
        ; Set VDC lores mode.
        JSR vdc_set_lores
        LDA #$FF            ; Z = 0 (supported).
        RTS
+       ; Set VDC hires mode.
        LDA vdc_has_64K
        BEQ vdc_hires_unsupported
        JSR vdc_set_hires
        LDA #$FF            ; Z = 0 (supported).
        RTS
vdc_hires_unsupported:        
        LDA #$00            ; Z = 1 (unsupported).
        RTS
    .endif

chk_VIC2_res:
        CMP #MODE_VIC
.if BUILD_C64
        BNE chk_KAWARI_res
.else
        BNE unsupported_c128_mode
.endif
        ; VIC2
        LDA res
        BNE +
        ; VIC2 lo-res (text)
        LDA $D011       ; Setup CR1
        AND #$9F        ; Clear ECM and BMM
        STA $D011
        LDA $D016       ; Setup CR2
        AND #$EF        ; Clear MCM
        STA $D016
        LDA #$14        ; Screen RAM at $400
        STA $D018
        LDA #1          ; Return OK
        JMP end_applymode
+       ; VIC2 hi-res, multicolor bitmap: 3 diff colors per 4x8 cell + background color.
        LDA $D011       ; Setup CR1
        AND #$9F        ; Clear ECM and BMM
        ORA #$20        ; Set BMM.
        STA $D011
        LDA $D016       ; Setup CR2
        ORA #$10        ; Set MCM
        STA $D016
        LDA #$18        ; Screen RAM at $0400 (high-low color), bitmap at [$2000..$4000].
        STA $D018
        JSR clear_bitmap
        LDA #1          ; Return OK
        JMP end_applymode
.if BUILD_C64
chk_KAWARI_res:
        ; KAWARI_GFX
        LDA res
        CMP #$01        ; Hi-res not yet supported on Kawari.
        BNE +
        ; Initialize Kawari 320x200 in 16 colors.
        ; Expand each 40x25 low-res color into its corresponding 8x8 tile.
        JSR kawari_copy_lores_colors
        ; Switch to Kawari hires.
        LDA #%01010000          ; VIDEO_MODE1 = $50:
                                ;   -----000 : CHAR_PIXEL_BASE = 0.
                                ;   ----0--- : HIRES ALLOW BADLINES ON LOWRES MODE.
                                ;   ---1---- : HIRES ENABLE.
                                ;   010----- : HIRES MODE (%010 = 320x200x16).
        STA $D037               ; Set VIDEO_MODE1.
        JMP end_applymode
+       ; Disable Kawari 320x200 16 colors bitmap.
        LDA #$00                ; VIDEO_MODE1 = $00.
        STA $D037
.else
unsupported_c128_mode:
        LDA #$00                ; Return ERROR.
        JMP end_applymode
.endif
.elif BUILD_TED
        LDA res
        BNE +
        ; TED lo-res (text)
        LDA $FF12
        ORA #$04        ; Point to ROM (set bit 2).
        STA $FF12
        ; Clear multicolor mode.
        LDA $FF07
        AND #$EF
        STA $FF07
        ; Disable bitmap mode.
        LDA $FF06
        AND #$5F        ; Set also TED test bit (7) to 0.
        STA $FF06
        LDA #1          ; Return OK
        JMP end_applymode
+       ; TED hi-res (bitmap multicolor: 2 diff colors per 4x8 cell + 2 background colors (#0, #1).
        JSR clear_bitmap
        ; Copy colors for multicolor %10 to video matrix and set luma to 6 for all others.
        LDX #$00
-       LDA COL_RAM,X
        STA SCR_RAM,X
        LDA #$66
        STA COL_RAM,X
        
        LDA COL_RAM+$100,X
        STA SCR_RAM+$100,X
        LDA #$66
        STA COL_RAM+$100,X
        
        LDA COL_RAM+$200,X
        STA SCR_RAM+$200,X
        LDA #$66
        STA COL_RAM+$200,X
        
        LDA COL_RAM+$300,X
        STA SCR_RAM+$300,X
        LDA #$66
        STA COL_RAM+$300,X
        
        INX
        BNE -
        ; Set Background #1 to light gray (less visible artifact for pastel colors).
        LDA #$61
        STA $FF16
        ; Set bmp base to $2000.
        LDA $FF12
        AND #$C3        ; Also, point to RAM (clear bit 2).
        ORA #$08
        STA $FF12
        ; Set multicolor mode.
        LDA $FF07
        ORA #$10
        STA $FF07
        ; Enable bitmap mode.
        LDA $FF06
        ORA #$20
        STA $FF06
        LDA #1          ; Return OK
        JMP end_applymode
.elif BUILD_VIC20
        LDA res
        BNE vic_hr
        ; VIC-20 lo-res.
        ; Set char mem to $8000 (ROM).
        LDA #$80
        STA $9005
        ; Set 22x22 resolution, 8 lines per char.
        LDA #$80|22
        STA $9002       ; Cols
        LDA #22<<1
        STA $9003       ; Rows
        ; Return OK
        LDA #1
        JMP end_applymode
vic_hr: 
        ; Fill Screen RAM with sequential chars to fake bitmap mode, and init Color RAM.
        LDX #$00
-       TXA
        STA SCR_RAM,X
        LDA #$08|4          ; Set CRAM to fixed char color + multicolor attribute.
        STA COL_RAM,X
        INX
        CPX #22*11
        BNE -
        ; Set char mem to $1000 (this is our bitmap RAM).
        LDA #$8C ; $1000
        STA $9005
        ; Set 22x11 resolution, 16 lines per char.
        LDA #$80|22
        STA $9002       ; Cols
        LDA #11<<1|1
        STA $9003       ; Rows.
        ; Now render hi-res preview using the lo-res iterations buffer.
        LDA #<BITMAP_START
        STA bmp_ptr
        LDA #>BITMAP_START
        STA bmp_ptr+1
        ; Let's do two lo-res rows at a time to handle 16-lines chars.
        LDA #<buf_iters_lr
        STA buf_it_ptr
        LDA #>buf_iters_lr
        STA buf_it_ptr+1
        LDA #LORES_H
        LSR                 ; We convert 2 lo-res rows at a time.  
        STA ctdwn_rows
nxt_tile_rows_to_convert:         
        LDA #LORES_W
        STA ctdwn_cols
nxt_tile_to_convert:        
        ; Upper half.
        LDY #0
        LDA (buf_it_ptr),Y
        AND #$03            ; Mod4.
        TAX
        LDA vic_multicolor_table,X
-       STA (bmp_ptr),Y
        INY
        CPY #8
        BNE -
        ; Lower half.
        LDY #LORES_W
        LDA (buf_it_ptr),Y
        AND #$03            ; Mod4.
        TAX
        LDA vic_multicolor_table,X        
        LDY #8
-       STA (bmp_ptr),Y
        INY
        CPY #16
        BNE -
        ; Done 16-lines char.
        INC buf_it_ptr
        BNE +
        INC buf_it_ptr+1
+       LDA bmp_ptr
        CLC
        ADC #16
        STA bmp_ptr
        BCC +
        INC bmp_ptr+1
+       DEC ctdwn_cols
        BNE nxt_tile_to_convert
        ; Done two tile rows.
        ; Point to next lo-res addr.
        LDA buf_it_ptr
        CLC
        ADC #<LORES_W
        STA buf_it_ptr
        LDA buf_it_ptr+1
        ADC #>LORES_W
        STA buf_it_ptr+1
        ; Point to next hi-res addr.        
        DEC ctdwn_rows
        BNE nxt_tile_rows_to_convert
        ; Return OK
        LDA #1
        JMP end_applymode

vic_multicolor_table:
             .byte $00, $55, $AA, $FF

ctdwn_cols:  .byte 0
ctdwn_rows:  .byte 0

.elif BUILD_MEGA65

        ; Set 320x200
        LDA #$60
        STA $D031
        ; Set bytes per row.
        LDA #40             ; Lo-res: Set 40 bytes per row (i.e. 40 single-byte chars).
        STA $D05E           ; Display 40 chars per row (that's for both lo-res and hi-res).
        LDA #40             ; Lo-res: Set 40 bytes per row.
        STA $D058           ; Virtual Row Width (L)
        LDA #0
        STA $D059           ; Virtual Row Width (H)
        ; Set $D054 for lo-res:
        ;   6:VFAST (48 MHz mode).
        LDA #$40
        STA $D054
        LDX res
        BEQ m65_done
        
        ; Hi-res.

        ; Set $D054 for hi-res:
        ;   0:CHR16 (16 bit chars)
        ;   1:FCLRLO (Full Color Mode for chars <= $FF)
        ;   2:FCLRHI (Full Color Mode for chars  > $FF)
        ;   6:VFAST (48 MHz mode).
        LDA #$47
        STA $D054        
        
        ;; Set charset ptr in memory at $20000.
        ;LDA #$00
        ;STA $D068           ; CHARPTRLSB
        ;STA $D069           ; CHARPTRMSB
        ;LDA #$02
        ;STA $D06A           ; CHARPTRBNK
        
        LDA #80             ; Hi-res: Set 80 bytes per row (i.e. 40 double-byte chars).
        STA $D058           ; Virtual Row Width (L)
        
        ; Prepare CRAM for double chars.
       
COL_RAM_32 = $0FF80000
;COL_RAM_32 = $0001F800
;COL_RAM_32 = $0000D800

        LDA #<(COL_RAM_32+999)
        STA cram_ptr
        LDA #>(COL_RAM_32+999)
        STA cram_ptr+1
        LDA #$F8
        STA cram_ptr+2
        LDA #$0F
        STA cram_ptr+3
        
        LDA #<(COL_RAM_32+(999*2))
        STA q_ptr
        LDA #>(COL_RAM_32+(999*2))
        STA q_ptr+1
        LDA #$F8
        STA q_ptr+2
        LDA #$0F
        STA q_ptr+3
        
        LDZ #0
-       LDA #$00
        STA [q_ptr],Z       ; Color RAM byte 0
        LDA [cram_ptr],Z
        ;AND #$0F
        INZ
        STA [q_ptr],Z       ; Color RAM byte 1
        DEZ
        LDA cram_ptr
        BNE +
        DEC cram_ptr+1
+       DEC cram_ptr
        LDA q_ptr
        BNE +
        DEC q_ptr+1
 +      DEC q_ptr
        DEC q_ptr
        LDA cram_ptr+1
        CMP #>(COL_RAM_32-$100)
        BNE -

        ; Set char values.
        ; The address of the data is 64 * the character number, regardless of the character set base address.
        LDA #$00
        TAY
        LDA #<((BITMAP_START)/64)
        STA bmp_ptr 
        LDA #>((BITMAP_START)/64)
        STA bmp_ptr+1
        LDA #<SCR_RAM
        STA scr_ptr
        LDA #>SCR_RAM
        STA scr_ptr+1

-       LDA bmp_ptr             ; Get char ptr (/64) LO.
      ;LDA #$00
        STA (scr_ptr),Y         ; Store in Screen RAM byte 0.
        INY
        LDA bmp_ptr+1           ; Get char ptr (/64) HI.
      ;LDA #$00
        AND #$1F                ; Only bit [4..0] are used for the ptr.
        STA (scr_ptr),Y         ; Store in Screen RAM byte 1.
        DEY
        INC bmp_ptr             ; Inc by 1: Point to next 64-bytes tile.
        BNE +
        INC bmp_ptr+1
+       INC scr_ptr
        INC scr_ptr
        BNE -
        INC scr_ptr+1           ; Inc by 2: Point to next Screen RAM double-byte.
        LDA scr_ptr+1
        CMP #>(SCR_RAM+$0800)
        BNE -
        
        ; Set the 64000 bitmap bytes (pixels) at $20000 to all $FF.
        LDZ #$00
        LDX #$02
        STZ q_ptr
        STZ q_ptr+1
        STX q_ptr+2
        STZ q_ptr+3
        LDA #$FF        ; The special pixel value $ff will select the color code defined by the Color RAM.
    ;LDA #$03
        LDY #$FA        ; 250 * 256 = 64000
        LDZ #$00
-       STA [q_ptr],Z
        INZ
        BNE -
        INC q_ptr+1
        DEY
        BNE -
        
 m65_done:
        LDA #$FF            ; Z = 0 (supported).
        RTS
 

.elif BUILD_X16
        
        LDX res
        BNE x16_hires

        ; X16 lo-res.
        ; Enable layer 0, disable layer 1.
        LDA VERA_DC_VIDEO
        AND #%11001111
        ORA #%00010000
        STA VERA_DC_VIDEO       ; Scan line=ON, VSYNC=ON
        JMP x16_done

x16_hires:   
        ; X16 hi-res.
        
        ; Enable layer 1 (top), disable layer 0 (bottom).
        LDA VERA_DC_VIDEO
        AND #%11001111
        ORA #%00100000
        STA VERA_DC_VIDEO       ; Scan line=ON, VSYNC=ON
        
        ; Copy layer 0 (1bpp) to layer 1 (8bpp).
    
        ; Setup ADDR1
        LDA #$01
        STA VERA_CTRL           ; Select ADDR1 and point to hi-res tiles data (VERA internal addr $00000)
        STZ VERA_ADDRx_L
        STZ VERA_ADDRx_M
        LDA #$10                
        STA VERA_ADDRx_H        ; ADDR1 Inc = 1
        ; Setup ADDR0
        STZ cursor_x
        STZ cursor_y
        JSR calc_scr_addr       ; Select ADDR0, and point to text map. Autoinc = 1.
        
        ; Copy L0 to L1
        STZ hr_tilenum
        STZ hr_tilenum+1
        LDA #LORES_H
        STA cnt_h
nxtlry: LDX #LORES_W
nxtlrx: LDA hr_tilenum
        STA VERA_DATA0          ; Set tile num (L).
        LDA VERA_ADDRx_L        ; Save ADDR0_H before autoinc.
        LDY VERA_DATA0          ; Get lo-res color.
        STA VERA_ADDRx_L        ; Restore ADDR0_H before autoinc.
        LDA hr_tilenum+1
        STA VERA_DATA0          ; Set tile num (H), no flip, palette offset 0.
        INC hr_tilenum
        BNE +
        INC hr_tilenum+1
+       TYA                     ; Get lo-res color.
        LDY #64
-       STA VERA_DATA1          ; Set lo-res color (8x8=64 times).
        DEY
        BNE -
        DEX
        BNE nxtlrx
        ; Handle stride.
        LDX #64-40
-       STZ VERA_DATA0
        STZ VERA_DATA0
        DEX
        BNE -
        
        DEC cnt_h
        BNE nxtlry
        
x16_done:
        LDA #$FF            ; Z = 0 (supported).
        RTS

hr_tilenum: .word 0
cnt_h:      .byte 0         

.elif BUILD_ATARI
        LDA #$14            ; High byte of display list address (default to lo-res).
        LDX res
        BNE +
        JMP switch_display_list
+       ; ATARI hi-res
        ; Copy lo-res image to hi-res.
        LDA #40
        STA num_tiles_w
        LDA #25
        STA num_tiles_h
        LDA #<SCR_RAM
        STA scr_ptr
        LDA #>SCR_RAM
        STA scr_ptr+1
        LDA #<BITMAP_START
        STA bmp_ptr
        LDA #>BITMAP_START
        STA bmp_ptr+1
        LDY #0
        LDA #0
        STA tiley
cpy_nxt_lr_tile_row:
        LDA #0
        STA tilex
cpy_nxt_lr_tile:        
        LDA (scr_ptr),Y
        ROL
        ROL
        ROL
        ROL
        AND #$F0
        STA (bmp_ptr),Y
        LDA (scr_ptr),Y
        AND #$0F
        ORA (bmp_ptr),Y
        STA (bmp_ptr),Y
        STA tmp_bmp_line   ; Save value to store in this tile.
        LDA bmp_ptr
        PHA
        LDA bmp_ptr+1
        PHA
        LDX #7              ; Write value to the remaining 7 tile lines.
cpy_t_line:
        LDA bmp_ptr
        CLC
        ADC num_tiles_w     ; This is a linear buffer, skip down one line.
        STA bmp_ptr
        LDA bmp_ptr+1
        ADC #0
        STA bmp_ptr+1
        LDA tmp_bmp_line
        STA (bmp_ptr),Y
        DEX
        BNE cpy_t_line
        PLA
        STA bmp_ptr+1
        PLA
        STA bmp_ptr
        INC scr_ptr
        BNE +
        INC scr_ptr+1
+       TXA
        PHA
        INC tilex
        JSR bmp_to_next_tile
        PLA
        TAX
        LDA tilex
        CMP num_tiles_w
        BNE cpy_nxt_lr_tile
        ; Copied a tile row.
        INC bmp_ptr
        BNE +
        INC bmp_ptr+1
+       INC tiley
        LDA tiley
        CMP num_tiles_h
        BNE cpy_nxt_lr_tile_row
        ; Done copying. Reset tilex and tiley.
        LDA #$00
        STA tilex
        STA tiley
        ; Set hi-res display list.
        LDA #$15
switch_display_list:
        ; Disable ANTIC DMA
        LDX #$00            ; Disable display list DMA.
        STX $D400           ; DMACTL
        ; Switch display list.
        STA $D403           ; Store in DLISTH
        ; Enable ANTIC DMA
        LDA #$22            ; Disable display list DMA.
        STA $D400           ; DMACTL
        LDA #1              ; Return OK
        JMP end_applymode
.elif BUILD_BEEB
        ; BBC Micro.
        ; Not much to do here, as we run the Beeb always in bitmap mode.
        ; Reset bitmap pointers.
        LDA #$00
        STA bmp_ptr
        LDA #$30
        STA bmp_ptr+1
        ; Return OK
        LDA #1
        JMP end_applymode
.elif BUILD_APPLE2
        LDA $C050           ; Just read from $C050.
.else
        ; Unhandled mode.
        LDA #0          ; Return ERROR
.endif
end_applymode:
;ee: LDA res
;    BNE ee
        RTS

tmp_bmp_line: .byte 0

;------------- Clear bitmap -------------
; Clear the bitmap ($2000 to $3FFF). This works for Atari too (bitmap starts at $2060).
; Clobbered: A, X
clear_bitmap:
        LDA #$20
        STA str_ptr+1
        LDA #$00
        STA str_ptr
        LDX #$00
-       
.if BUILD_C64 | BUILD_C128
        LDA #$FF        ; Default to multicolor 3 (taken from Color RAM which should be already set).
.elif BUILD_TED
        LDA #$AA        ; Default color to video matrix [3−0], luma to attribute matrix [6−4].
.elif BUILD_VIC20
        LDA #$FF        ; Default to multicolor 3.
.endif        
        STA (str_ptr,X)
        INC str_ptr
        BNE -
        INC str_ptr+1
        LDA str_ptr+1
        CMP #$40
        BNE -
        RTS

;------------- Clear iters histogram -------------
clear_histogram:
        LDA #$00
        LDX #16       ; Colors histogram is 16 bytes.
-       STA b_hist,X
        DEX
        BNE -
        RTS

;------------- Build histogram -------------
; Build the color histogram from the content of iterations buffer.
; Only the first 4 bits of iter are used (mod16), so the histogram takes 16 bytes.
build_histogram:
        JSR clear_histogram
        LDA #<buf_iters_hr
        STA buf_it_ptr
        LDA #>buf_iters_hr
        STA buf_it_ptr+1
        LDY #0
-       LDA (buf_it_ptr),Y
        AND #$0F          ; Mod16.
        TAX
        INC b_hist,X
        INY
        CPY buf_tile_size
        BNE -
        RTS

;------------- Scan histogram -------------
; Find the 4 most used colors (mod16), and store them sorted in h_top_idx (higher to lower).
; NOTE: Black (color 0) is not counted, as it is the fixed background color (and always available).
; NOTE: This is probably overkill, as we only need 3 colors + black (fixed background).
scan_histogram:
        ; Clear results.
        LDA #$00
        ; Clear top counts.
        STA h_top_cnt
        STA h_top_cnt+1
        STA h_top_cnt+2
        STA h_top_cnt+3
        ; Y is the result index (0 to 4).
        LDY #0
find_next:
        ; Scan all 16 entries.
        LDA #0
        STA h_top_cnt,Y         ; Highest count found.
        STA h_top_idx,Y         ; Index of highest found.
        LDX #15                 ; Start with color 15 (down to 1).
-       LDA b_hist,X            ; Fetch color count.
        CMP h_top_cnt,Y         ; Is this color more used than current most used ?
        BCC +                   ; BLT.
        ; Higher or equal found.
        STA h_top_cnt,Y         ; Update highest count.
        STX h_top_idx,Y         ; Update index of highest count.
+       DEX
        BNE -                   ; Stop at color 1, avoiding 0 (black) as the background color is always available.
        ; Found the index. Zero its histogram count, so we won't parse it again.
        LDA h_top_idx,Y
        TAX
        LDA #$00
        STA b_hist,X 
        ; Find next.
        INY
        CPY #4
        BNE find_next
        RTS



;------------- Render tile (multicolor version) -------------
; Render a hi-res tile in multicolor mode.
; We have several different variants, as Commodore video chips are all different in this regard, i.e. for each 4x8 cell:
; - VIC:    1 custom color,  3 global. We use 4 fixed global colors.
; - TED:    2 custom colors, 2 global. We pick the 2 most used in the cell.
; - VIC-II: 3 custom colors, 1 global. We pick the 3 most used in the cell.
;
render_tile_multicolor:
.if BUILD_C64 | BUILD_C128
        ; Render a multicolor 4x8 tile based on the computed histogram.
        ; We need to choose between black or any of the other three most used colors in the tile.
        ; In multicolor bitmap, each pixel is encoded as two bits:
        ;   00 : Background color 0 ($D021)
        ;   01 : Color from bits 4-7  of c-data (Screen RAM hi-nibble).
        ;   10 : Color from bits 0-3  of c-data (Screen RAM lo-nibble).
        ;   11 : Color from bits 8-11 of c-data (Color RAM lo-nibble). 
        ;
        ; Set most used three colors in c-data (fourth color is always black).
        ;
        ; Color RAM (%11).
        LDA tile_num
        STA cram_ptr
        LDA tile_num+1
        CLC
        ADC #$D8
        STA cram_ptr+1
        LDA h_top_idx+2
        LDY #0
        STA (cram_ptr),Y
        ; Screen RAM (%10 and %01).
        LDA tile_num+1
        CLC
        ADC #$04
        STA cram_ptr+1
        LDA h_top_idx+1
        AND #$0F
        STA tmp_A
        LDA h_top_idx+0
        ASL
        ASL
        ASL
        ASL
        ORA tmp_A
        STA (cram_ptr),Y
.elif BUILD_TED
        ; Point to video matrix.
        LDA tile_num
        STA cram_ptr
        LDA tile_num+1
        CLC
        ADC #>SCR_RAM       ; Video matrix.
        STA cram_ptr+1
        LDA h_top_idx      ; Multicolor pattern %01 uses color from video matrix bits [7..4].
        ASL
        ASL
        ASL
        ASL
        LDY #0
        STA (cram_ptr),Y
        LDA h_top_idx+1    ; Multicolor pattern %10 uses color from video matrix bits [3..0].
        AND #$0F
        ORA (cram_ptr),Y
        STA (cram_ptr),Y
.elif BUILD_VIC20
        ; We use 4 fixed colors in multicolor mode, so no need to set cram here (already done in hi-res mode init).
.endif

.if BUILD_C64 | BUILD_C128 | BUILD_TED | BUILD_VIC20      
        ; bmp_ptr contains the current tile bitmap line (4 pixels, 2 bits each).
        ; buf_it_ptr is the per-pixel iterations buffer.
        LDA #<buf_iters_hr
        STA buf_it_ptr
        LDA #>buf_iters_hr
        STA buf_it_ptr+1
        LDY #0           ; Current tile pixel [0..32].
nxt_tile_line_MC:
        LDA #$00         ; Preset line all black.
        TAX
        STA (bmp_ptr,X)
        LDX #3           ; Tile line pixel countdown [3..0]. We use this also as a shift counter.
nxt_tile_pix_MC:
        ; Fetch pixel iters and convert to color.
        LDA (buf_it_ptr),Y
    .if BUILD_VIC20
        ; VIC-20: Direct map iters to color.
        AND #$03         ; Mod4.
    .else
        ; All other machines: Find best match.
        AND #$0F         ; Mod16.
        ; If black, pass-through as background color.
        BEQ found_conversion
        ; Search for exact match in histogram.
        CMP h_top_idx    ; Compare with 1st most used.
        BNE +
        LDA #%01
        JMP found_conversion
+       CMP h_top_idx+1  ; Compare with 2st most used.
        BNE +
        LDA #%10
        JMP found_conversion
+       CMP h_top_idx+2  ; Compare with 3rd most used.
        BNE +
        LDA #%11
        JMP found_conversion
        ; No exact match. Just use lower 2 bits (but avoid black).
+       AND #%11
        BNE found_conversion
        LDA #%01         ; If %00 (black), then make it %01.
    .endif
found_conversion:
        STX tmp_X        ; Save X.
        CPX #0
        BEQ done_adjust
-       ASL
        ASL
        DEX
        BNE -            ; Keep adjusting mask.
done_adjust:
        LDX #0
        ORA (bmp_ptr,X)
        STA (bmp_ptr,X)  ; Update tile bitmap line.
        INY              ; Point to next pixel.
        LDX tmp_X        ; Restore X (line pixel countdown).
        DEX
        BPL nxt_tile_pix_MC
        ; End of tile bitmap line.
        INC bmp_ptr      ; Inc bitmap ptr.
        BNE +
        INC bmp_ptr+1
+        
        CPY buf_tile_size
        BNE nxt_tile_line_MC
    .if BUILD_VIC20
        ; On VIC-20 our bitmap is represented by 16-line chars, so skip next 8 lines.
        LDA bmp_ptr
        CLC
        ADC #8
        STA bmp_ptr
        BCC +
        INC bmp_ptr+1
+        
    .endif
.endif
        RTS

tmp_A: .byte 0
tmp_X: .byte 0


.if BUILD_C64
render_tile_kawari:
        ; VIDEO_MEM_FLAGS: set port 1 to auto-increment
        LDA #$01
        STA $D03F
        ; Set VIDEO_MEM_1 to the current tile address.
        LDA bmp_ptr
        STA $D039       ; VIDEO_MEM_1_LO
        LDA bmp_ptr+1
        STA $D03A       ; VIDEO_MEM_1_HI
kawari_render_init:
        LDX #$00
copy_tile_row:
        LDY #$00
copy_tile_pair:
        ; Even pixel in upper nibble.
kawari_render_even:
        LDA buf_iters_hr,X
        AND #$0F
        ASL
        ASL
        ASL
        ASL
        STA pixel_pair
        INX
        ; Odd pixel in lower nibble.
kawari_render_odd:
        LDA buf_iters_hr,X
        AND #$0F
        ORA pixel_pair
kawari_render_store:
        STA $D03B       ; VIDEO_MEM_1_VAL: Write packed pixels and autoinc VMEM ptr.
        INX
        INY
        CPY #$04
        BNE copy_tile_pair
        CPX #64         ; All 64 pixels done ?
        BEQ copy_tile_done
        ; VIDEO_MEM_1_LO: Jump to next tile row.
kawari_render_next_row:
        LDA $D039
        CLC
        ADC #156
        STA $D039
        BCC copy_tile_row
        INC $D03A
        JMP copy_tile_row
copy_tile_done:
        ; Point bmp_ptr to the next tile in this row.
        CLC
        LDA bmp_ptr
        ADC #$04
        STA bmp_ptr
        BCC +
        INC bmp_ptr+1
+
        RTS

pixel_pair:
.byte   $00
.endif


.if BUILD_C64
; Expand the 40x25 Color RAM image into the linear 320x200 Kawari framebuffer.
; Each color nibble becomes four identical packed bytes on eight scanlines.
kawari_copy_lores_colors:
        LDA #$01                ; Disable VMEM overlay and enable port-1 write autoinc.
        STA $D03F               ; VIDEO_MEM_FLAGS.
        LDA #$00
        STA $D039               ; VIDEO_MEM_1_LO: framebuffer start.
        LDA kawari_coproc
        STA $D038               ; MATRIX_BASE: 0 = $0000, 1 = $8000.
        LSR
        ROR                     ; A = $00 or $80, respectively.
        STA $D03A               ; VIDEO_MEM_1_HI.
        LDA #<COL_RAM
        STA cram_ptr
        LDA #>COL_RAM
        STA cram_ptr+1
        LDA #LORES_H
        STA tmp_X
kawari_copy_color_row:
        LDX #$08                ; Repeat each Color RAM row for eight scanlines.
kawari_copy_scanline:
        LDY #$00
kawari_copy_color:
        LDA (cram_ptr),Y
        AND #$0F
        STA tmp_A
        ASL
        ASL
        ASL
        ASL
        ORA tmp_A               ; Dup color into both packed pixels.
        STA $D03B
        STA $D03B
        STA $D03B
        STA $D03B               ; 8 pixels == 4 packed bytes.
        INY
        CPY #LORES_W
        BNE kawari_copy_color
        DEX
        BNE kawari_copy_scanline
        CLC
        LDA cram_ptr
        ADC #LORES_W
        STA cram_ptr
        BCC +
        INC cram_ptr+1
+       DEC tmp_X
        BNE kawari_copy_color_row
        RTS
.endif

.if BUILD_MEGA65
;------------- Render tile (Mega65 version) -------------
render_tile_MEGA65:
        LDA #<buf_iters_hr
        STA buf_it_ptr
        LDA #>buf_iters_hr
        STA buf_it_ptr+1

        LDZ #0           ; Current tile pixel [0..63].
-       LDA (buf_it_ptr),Z
        STA [q_ptr],Z
        INZ
        CPZ #64
        BNE -

        JSR bmp_to_next_tile
        
        RTS
.endif


.if BUILD_X16
;------------- Render tile (X16 version) -------------
render_tile_X16:
        LDA #<buf_iters_hr
        STA buf_it_ptr
        LDA #>buf_iters_hr
        STA buf_it_ptr+1

        ; Tile ptr in VERA mem is in ADDR1.
        LDY #0           ; Current tile pixel [0..63].
-       LDA (buf_it_ptr),Y
        STA VERA_DATA1
        INY
        CPY #64
        BNE -

        ; We already are at the next tile because of autoinc.
        ;JSR bmp_to_next_tile
        
        RTS
.endif


.if BUILD_ATARI
;------------- Render tile (ATARI version) -------------
; Render a hi-res tile in ATARI mode F.1 (2x8 pixels per tile).
; Note that this is a linear format (40 bytes per line).
; 
render_tile_ATARI:
        ; Save bmp_ptr
        LDA bmp_ptr
        PHA
        LDA bmp_ptr+1
        PHA
        ; Simply use the 2x8 iters buffer as colors (Mod16).
        ; bmp_ptr contains the current tile bitmap line (2 pixels, 4 bits each).
        ; buf_it_ptr is the per-pixel iterations buffer.
        LDA #<buf_iters_hr
        STA buf_it_ptr
        LDA #>buf_iters_hr
        STA buf_it_ptr+1
        LDY #0           ; Current tile pixel [0..15].
        LDX #0
nxt_tile_line_A:
        ; Each tile line contains two pixels.
        ; Fetch pixel iters and convert to color.
        LDA (buf_it_ptr),Y
        ROL
        ROL
        ROL
        ROL
        AND #$F0
        STA (bmp_ptr,X)
        INY
        LDA (buf_it_ptr),Y
        AND #$0F         ; Mask.
        ORA (bmp_ptr,X)
        STA (bmp_ptr,X)
        INY
        ; End of tile bitmap line (2 pixels).
        CLC
        LDA bmp_ptr
        ADC num_tiles_w   ; This is a linear buffer, skip down one line.
        STA bmp_ptr
        LDA bmp_ptr+1
        ADC #0
        STA bmp_ptr+1
        CPY #HIRES_TILE_W*HIRES_TILE_H
        BNE nxt_tile_line_A
        ; Retreive bmp_ptr.
        PLA
        STA bmp_ptr+1
        PLA
        STA bmp_ptr
        JSR bmp_to_next_tile
        RTS
.endif

.if BUILD_BEEB
;------------- Render tile (BBC Micro version) -------------
; Render a hi-res tile in Mode 2.
; We use a 4x8 tile format.
; The BBC Micro uses 8 colors per pixel, plus a useless flash attribute.
; Each byte encodes 2 horizontal pixels (fbgr and FBGR) in bit-interleaved format: fFbBgGrR.
; For each 4x8 cell, bytes are rendered on screen like this ("byte_offset=format"):
;   00=fFbBgGrR  08=fFbBgGrR
;   01=fFbBgGrR  09=fFbBgGrR
;   02=fFbBgGrR  0a=fFbBgGrR
;   03=fFbBgGrR  0b=fFbBgGrR
;   04=fFbBgGrR  0c=fFbBgGrR
;   05=fFbBgGrR  0d=fFbBgGrR
;   06=fFbBgGrR  0e=fFbBgGrR
;   07=fFbBgGrR  0f=fFbBgGrR
;
; Our algorithm renders two half-tiles (first 2x8 left, and then 2x8 right).
;
render_tile_BEEB:
        ; Simply use the 4x8 iters buffer as colors (Mod8).
        ; bmp_ptr contains the current half-tile bitmap byte (2 pixels, 4 bits each).
        ; buf_it_ptr is the per-pixel iterations buffer.
        
        LDA #<buf_iters_hr
        STA buf_it_ptr
        LDA #>buf_iters_hr
        STA buf_it_ptr+1
        LDA #2
        STA halves_countdown     ; Tile halves countdown (2 halves).
        LDY #0                   ; Current tile pixel in iters buffer [0..32].
nxt_halftile_BEEB:      
        LDA #8
        STA line_countdown       ; Tile line countdown.
nxt_tile_byte_BEEB:
        ; Each bitmap byte contains 2 pixels (left and right).
        ; Alas, color bits are interleaved, so we use a table to interleave them.
        LDA (buf_it_ptr),Y          ; Get left pixel.
        AND #$07                    ; Only 8 colors available.
        INY
        TAX
        LDA mode2_solid_colors,X    ; Convert left-pixel to interleaved using table.
        AND #$AA
        STA tmp_conv
        LDA (buf_it_ptr),Y          ; Get right pixel.
        AND #$07                    ; Only 8 colors available.
        INY
        TAX
        LDA mode2_solid_colors,X    ; Convert right-pixel to interleaved using table.
        AND #$55
        ORA tmp_conv                ; Interleave left and right pixels.
        LDX #0
        STA (bmp_ptr,X)             ; Set bitmap byte.
        INC bmp_ptr
        BNE +
        INC bmp_ptr+1
+       INY                         ; Skip two pixels (we are rendering half-tile in this inner loop).
        INY
        DEC line_countdown
        BNE nxt_tile_byte_BEEB
        ; Half-tile done.
        DEC halves_countdown
        BEQ done_tile_BEEB
        ; Get back to right-tile pixels.
        TYA
        SEC
        SBC #30
        TAY
        BNE nxt_halftile_BEEB       ; NOTE: This is actually an unconditional relative branch.
done_tile_BEEB:

        RTS
.endif

halves_countdown:   .byte 0
line_countdown:     .byte 0
tmp_conv:           .byte 0    


;==============================================================

; On VIC-II and TED machines, we need to check if we overlapped bitmap memory (and code will be trashed).
.if BUILD_C64 || BUILD_C128 || BUILD_TED
    .if * >= $2000
        .error "BITMAP MEM OVERLAP"
    .endif
.endif


.if BUILD_C128    
;==============================================================
; C128 VDC ROUTINES - This can overlap bitmap mem.
; WARNING: PLACE AT THE END OF ALL SUBS TO ALLOW OTHER SUBS TO STAY BELOW $2000 !!!!!!
;          These routines are to be used with the VDC, so we don't care if the code goes over the VIC-II bitmap area $2000-$3FFF.
;
;------------- VDC reg read -------------
; Inputs
;   X: Register number
; Outputs:
;   A: Value

vdc_reg_read:
        STX $D600        ; VDC register index.
-       BIT $D600
        BPL -
        LDA $D601        ; VDC register data.
        RTS

;------------- VDC reg write -------------
; Inputs
;   X: Register number
;   A: Value

vdc_reg_write:
        STX $D600        ; VDC register index.
-       BIT $D600
        BPL -
        STA $D601        ; VDC register data.
        RTS


;------------- VDC mem read -------------
; Read a byte from VDC VRAM.
; Inputs
;   X: VRAM addr [LO]
;   Y: VRAM addr [HI]
; Outputs: A: read value.
; Clobbered: [none]
;
vdc_mem_read:
        LDA #$12         ; VDC mem addr HI
        STA $D600
-       BIT $D600
        BPL -
        STY $D601        ; Set addr HI.

        LDA #$13         ; VDC mem addr LO
        STA $D600
-       BIT $D600
        BPL -
        STX $D601        ; Set addr LO.

        LDA #$1F         ; VDC data register.
        STA $D600
-       BIT $D600
        BPL -
        LDA $D601        ; Set mem value.

        RTS

;------------- VDC mem write -------------
; Write a byte to VDC VRAM.
; Inputs:
;   A: Byte to write.
;   X: VRAM addr [LO]
;   Y: VRAM addr [HI]
; Outputs: [none]
; Clobbered: [none]
;
vdc_mem_write:
        PHA
        
        LDA #$12         ; VDC mem addr HI
        STA $D600
-       BIT $D600
        BPL -
        STY $D601        ; Set addr HI.

        LDA #$13         ; VDC mem addr LO
        STA $D600
-       BIT $D600
        BPL -
        STX $D601        ; Set addr LO.

        LDA #$1F         ; VDC data register.
        STA $D600
-       BIT $D600
        BPL -
        PLA
        STA $D601        ; Set mem value.

        RTS


;------------- VDC mem fill -------------
; Fill VDC VRAM (hardware blit).
; Up to 256 bytes can be filled with one call.
; Inputs:
;   A: Byte to write.
;   blt_dst[LO][HI]: Fill start address in VDC memory.
;   blt_size: Fill size - 1 (bytes).
;
; Outputs: [none]
; Clobbered: [none]
;
vdc_mem_fill:
        PHA
        PHA

        ; Set block start address.
        
        LDA #$12         ; VDC mem addr HI
        STA $D600
-       BIT $D600
        BPL -
        LDA blt_dst+1
        STA $D601        ; Set addr HI.

        LDA #$13         ; VDC mem addr LO
        STA $D600
-       BIT $D600
        BPL -
        LDA blt_dst
        STA $D601        ; Set addr LO.

        ; Set fill value.

        LDA #$1F         ; VDC data register.
        STA $D600
-       BIT $D600
        BPL -
        PLA
        STA $D601        ; Set mem value.

        ; Write a 0 to R$18 "VSS" bit 7, to select the Block-Write mode.
        LDA #$18         ; VDC "VSS" register.
        STA $D600
-       BIT $D600
        BPL -
        LDA $D601
        AND #$7F         ; Clear bit 7 to select Fill op.
        STA $D601

        ; Write the fill size - 1 to to R$1E "WC", to start the fill.
        LDA #$1E         ; VDC "WC" register.
        STA $D600
-       BIT $D600
        BPL -
        LDA blt_size
        STA $D601        ; Set blit size.

        ; After the fill is completed, R$12/R$13 will contain the last written addr + 1.
        PLA              ; Restore A.
        RTS

;------------- VDC mem copy -------------
; Copy VDC VRAM (hardware blit).
; Up to 256 bytes can be copied with one call.
; Inputs:
;   blt_src[LO][HI]: Copy source start address in VDC memory.
;   blt_dst[LO][HI]: Copy destination start address in VDC memory.
;   blt_size: Copy size - 1 (bytes).
;
; Outputs: [none]
; Clobbered: [none]
;
vdc_mem_copy:
        PHA

        ; Set block src start address.
        
        LDA #$12         ; VDC mem addr HI
        STA $D600
-       BIT $D600
        BPL -
        LDA blt_dst+1
        STA $D601        ; Set addr HI.

        LDA #$13         ; VDC mem addr LO
        STA $D600
-       BIT $D600
        BPL -
        LDA blt_dst
        STA $D601        ; Set addr LO.

        ; Write a 1 to R$18 "VSS" bit 7, to select the Block-Copy mode.

        LDA #$18         ; VDC "VSS" register.
        STA $D600
-       BIT $D600
        BPL -
        LDA $D601
        ORA #$80         ; Set bit 7 to select Copy op.
        STA $D601

        ; Set block dst start address.
        
        LDA #$20         ; VDC block source addr HI
        STA $D600
-       BIT $D600
        BPL -
        LDA blt_src+1
        STA $D601        ; Set addr HI.

        LDA #$21         ; VDC block source addr HI
        STA $D600
-       BIT $D600
        BPL -
        LDA blt_src
        STA $D601        ; Set addr LO.


        ; Write the copy size - 1 to to R$1E "WC", to start the copy.

        LDA #$1E         ; VDC "WC" register.
        STA $D600
-       BIT $D600
        BPL -
        LDA blt_size
        STA $D601        ; Set blit size. 

        ; After the fill is completed, R$12/R$13 will contain the last written addr + 1.
        PLA              ; Restore A.
        RTS


blt_src:    .word 0
blt_dst:    .word 0
blt_size:   .byte 0


;------------- VDC clear screen -------------
; Character mode (lo-res) or bitmap mode (hi-res) CLS routine.
; This uses VDC hardware acceleration.
;
; Inputs:
;   A: Byte to write to attributes (or set to $FF to skip writing attributes).
;   Y: Byte to write to char/bitmap.
;
; Clobbered: A, Y
;
vdc_cls:
        PHA                 ; Save attrib value.
        TYA
        PHA                 ; Save char/bitmap value.


        ; Clear screen matrix.
        
        LDA #$FF
        STA blt_size
        LDA #$00
        STA blt_dst+1
        STA blt_dst
        ; Preset lores.
        LDY #$10            ; lores [$0000-$0FFF]
        LDA res
        BEQ +
        ; Instead, it's hires.
        LDY #$40            ; hires [$0000-$3FFF]
+       PLA                 ; Get char/bitmap fill value.
-       JSR vdc_mem_fill
        INC blt_dst+1
        DEY
        BNE -
        
        ; Clear attribs ?
        PLA
        CMP #$FF
        BEQ dont_clear_attribs
        ; Do clear attribs. Push attrib value back in stack.
        PHA

        ; Clear attribs.
        LDA #$00
        STA blt_dst
        LDA res             ; Check lores/hires.
        BNE cla_hr
        ; lores [$1000-$1FFF]
        LDA #$10
        STA blt_dst+1
        TAY                 ; Clear $10 pages.
        BNE v_do_cla        ; Branch always
cla_hr: ; hires [$4000-$5FFF]
        LDA #$40
        STA blt_dst+1
        LDY #$20
v_do_cla:
        PLA                 ; Get attrib fill value.
-       JSR vdc_mem_fill
        INC blt_dst+1
        DEY
        BNE -

dont_clear_attribs:
        RTS               ; Return


;------------- VDC wait until VBlank -------------
; Wait till end of frame.
;
vdc_wait_vb:
-       LDA $D600
        AND #$20
        BEQ -
        RTS

;------------- VDC set low resolution (80x50) -------------
; This mode works with 16KB VRAM.
; Screen:     $0000-$0FFF
; Attributes: $1000-$1FFF
; Chars def:  $2000-$3FFF (this is the default and not set here).
;
vdc_set_lores:
        ; Wait for VBlank to minimize glitch.
        JSR vdc_wait_vb
        ; Setup 80x50 chars mode (each char is 8x4).
        ; NOTE: This has not been tested on a CRT (only in VICE).
        LDX #$09            ; VDC[CTV]: Rasterlines per char row. (Default 7).
        LDA #$03
        JSR vdc_reg_write

        LDX #$17            ; VDC[CDV]: Char height rasterlines - 1. (Default 8). Set equal to R$09 for no vertical inter-char spacing.
        JSR vdc_reg_write

        LDX #$0C            ; VDC[DSh]: Display start HI. (Default $00).
;JSR vdc_reg_read
;JSR print_A_hex 
        LDA #$00
        JSR vdc_reg_write
        LDX #$0D            ; VDC[DSl]: Display start LO. (Default $00).
        LDA #$00
        JSR vdc_reg_write

        LDX #$04            ; VDC[VT]: Vertical Total (char rows - 1). (Default PAL=38, NTSC=32).
        LDA #76             ; PAL
        JSR vdc_reg_write
        
        LDX #$05            ; VDC[VA]: Vertical Adjust (rasterlines) (Default 0).
        LDA #0
        JSR vdc_reg_write
        
        LDX #$06            ; VDC[VD]: Vertical Displayed (visible char rows). (Default 25).
        LDA #50
        JSR vdc_reg_write
        
        LDX #$07            ; VDC[VP]: Vertical Sync Position (Default PAL=32, NTSC=29).
        LDA #64             ; PAL
        JSR vdc_reg_write
        
        ; Set attributes at $1000.
        LDX #$14            ; VDC[AAh]: Attribute Address HI (Default=$08).
        LDA #$10
        JSR vdc_reg_write
        LDX #$15            ; VDC[AAl]: Attribute Address LO (Default=$00).
        LDA #$00
        JSR vdc_reg_write

        ; Deactivate bitmap mode.
        LDX #$19            ; VDC[HSS]: Bitmap [7]; Attributes [6]; Gap fill [5]; Pixel clock (40 Col) [4]; hor smooth scroll.
        JSR vdc_reg_read
        AND #$7F            ; Disable bitmap.
        ORA #$40            ; Enable attributes.
        JSR vdc_reg_write        
        
        ; Set all pixels to 1 for the '@' char (code $00).
        ; Note that we use 8x4 chars in VDC lores.
        ; Font starts at $2000.
        LDY #$20            ; Y: addr [HI]
        LDX #$00            ; X: addr [LO]
        LDA #$FF
-       JSR vdc_mem_write
        INX
        CPX #$04            ; Only 4 lines to set.
        BNE -
        
        LDA #$0F            ; Attribute (white).
        LDY #$00            ; Char ("@").
        JSR vdc_cls

        RTS

;------------- VDC set high resolution (160x100) -------------
; This mode requires 64KB VRAM.
;
; Bitmap:     $0000-$3E80
; Attributes: $4000-$5F40
;
; Clobbered: A, X, Y
;
vdc_set_hires:
        ; Wait for VBlank to minimize glitch.
        JSR vdc_wait_vb

        ; Setup 640x200 bitmap mode (each attribute is 8x2 pixels, used only for fg/bg attributes).
        ; NOTE: This has not been tested on a CRT (only in VICE).
        
        LDX #$09            ; VDC[CTV]: Rasterlines - 1 per char row. (Default 7).
        LDA #$01
        JSR vdc_reg_write

        LDX #$17            ; VDC[CDV]: Char rasterlines - 1. (Default 8). Must be <= R9. Set equal to R$09 for no vertical inter-char spacing.
        JSR vdc_reg_write
        
        ; Set bitmap starting at $0000.
        LDX #$0C            ; VDC[DSh]: Display start HI. (Default $00).
        LDA #$00            ; $00 [HI]
        JSR vdc_reg_write
        LDX #$0D            ; VDC[DSl]: Display start LO. (Default $00).
        LDA #$00            ; $00 [LO]
        JSR vdc_reg_write

        LDX #$04            ; VDC[VT]: Vertical Total (char rows - 1). (Default PAL=38, NTSC=32).
        LDA #152
        JSR vdc_reg_write
        
        ; R$05: The number of scan lines added to the end of the frame for fine adjustment of the vertical sync rate.
        LDX #$05            ; VDC[VA]: Vertical Adjust (rasterlines) (Default 0).
        LDA #3              ; This seems to match the lores position (at least on the VICE emu).
        JSR vdc_reg_write
        
        LDX #$06            ; VDC[VD]: Vertical Displayed (visible char rows). (Default 25).
        LDA #100    
        JSR vdc_reg_write
        
        LDX #$07            ; VDC[VP]: Vertical Sync Position (Default PAL=32, NTSC=29). Must be > R6.
        LDA #128
        JSR vdc_reg_write
        
        ; Set attributes at $4000.
        LDX #$14            ; VDC[AAh]: Attribute Address HI (Default=$08).
        LDA #$40
        JSR vdc_reg_write
        LDX #$15            ; VDC[AAl]: Attribute Address LO (Default=$00).
        LDA #$00
        JSR vdc_reg_write
        
        ; Activate bitmap mode.
        LDX #$19            ; VDC[HSS]: Bitmap [7]; Attributes [6]; Gap fill [5]; Pixel clock (40 Col) [4]; hor smooth scroll.
        JSR vdc_reg_read
        ORA #$C0            ; Enable both bitmap and attributes.
        JSR vdc_reg_write
        
        ; Copy lores attribs [$1000-$1FFF] to hires attribs [$4000-$5FFF].
        
        LDA #$00
        STA blt_src
        STA blt_dst
        LDA #$10
        STA blt_src+1
        LDA #$40
        STA blt_dst+1
        ; 50 attribute lines of 80 chars each must be expanded 2x vertically.
        LDA #80
        STA blt_size
        LDY #50
a_lr2hr:
        LDX #2              ; Expand 2x
exp4x:  JSR vdc_mem_copy
        LDA blt_dst
        CLC
        ADC #80
        STA blt_dst
        BCC +
        INC blt_dst+1
+       DEX
        BNE exp4x
        ; Go to next lores attr row.
        LDA blt_src
        CLC
        ADC #80
        STA blt_src
        BCC +
        INC blt_src+1
+       DEY
        BNE a_lr2hr

        ; Finally set bitmap to $FF, so the image will look the same as the lo-res screen.
        
        LDA #$FF            ; Set A=$FF so vdc_cls does not touch attributes.
        TAY                 ; Set bitmap to $FF.
        JSR vdc_cls
     
        RTS


;------------- Setup Mandelbrot pass using VDC rendering -------------
;
vdc_setup_pass:
        ; VDC common.
        LDA #0
        STA screenw+1
        STA screenh+1    
        ; Enable iters buffer.
        LDA #$01
        STA enable_buf_it
        
        ; Check if VDC hi-res.
        LDA res
        BNE vdc_hi_res

vdc_lo_res:
        LDA #1
        STA num_tiles_w
        STA num_tiles_h
        LDA #80
        STA screenw
        STA tilew
        LDA #50
        STA screenh
        STA tileh
        ; Pad incx_lr to multiples of 8.
        LDA incx_lr
        AND #$F8
        CMP #0
        BNE +
        LDA #$08
+       STA incx_lr
        ; Pad incy_lr to multiples of 8.
        LDA incy_lr
        AND #$F8
        CMP #0
        BNE +
        LDA #$08
+       STA incy_lr
        ; Point to start of VDC attributes.
        LDX #$12          ; VDC mem addr HI
        LDA #$10
        JSR vdc_reg_write
        INX               ; VDC mem addr LO
        LDA #$00
        JSR vdc_reg_write
        RTS

vdc_hi_res:
        ; VDC hi-res (80x50 tiles).
        LDA #80
        STA num_tiles_w
        LDA #50
        STA num_tiles_h
        LDA #<640
        STA screenw
        LDA #>640
        STA screenw+1
        LDA #200
        STA screenh
        LDA #8
        STA tilew
        LDA #4
        STA tileh
        LDA #8*4 ; Pixels per tile.
        STA buf_tile_size
        ; Div incx by 8.
        LSR incx+1
        ROR incx
        LSR incx+1
        ROR incx
        LSR incx+1
        ROR incx
        ; Div incx by 4.
        LSR incy+1
        ROR incy
        LSR incy+1
        ROR incy
        ; Point bitmap to start of VDC mem ($0000).
        LDA #$00
        STA bmp_ptr
        LDA #$00
        STA bmp_ptr+1
        ; Point VDC attr to start of VDC attribs ($4000).
        LDA #$00
        STA vdc_attr_ptr
        LDA #$40
        STA vdc_attr_ptr+1
        RTS
        

;------------- Render a VDC hires tile (8x4) -------------
; We can choose background and foreground for the 8x2 upper half and the 8x2 lower half of the tile.
; We therefore compute an histogram for each half, and then select the best colors to use.
; IMPORTANT: After this, bmp_ptr needs to point to the next tile.
;        
render_tile_VDC:
        ; Set temp pointer for attr.
        LDA vdc_attr_ptr+0
        STA vdc_tmp_ptr_a+0
        LDA vdc_attr_ptr+1
        STA vdc_tmp_ptr_a+1
        ; Set temp pointer for bitmap.
        LDA bmp_ptr+0
        STA vdc_tmp_ptr_b+0
        LDA bmp_ptr+1
        STA vdc_tmp_ptr_b+1

        ; Point to iterations buffer for this tile (8x4).
        ; This will be rendered as two half-tiles (8x2) and (8x2).
        LDA #<buf_iters_hr
        STA buf_it_ptr
        LDA #>buf_iters_hr
        STA buf_it_ptr+1

        ; UPPER HALF of tile

        ; Compute histogram for upper half (8x2 pixels): tile rows 0 and 1.
        JSR vdc_compute_histogram
        ; Scan histogram. This will store the top 2 colors sorted in h_top_idx (higher to lower).
        JSR vdc_scan_histogram
        ; Set attributes for this half-tile.
        JSR vdc_set_most_used_colors
        ; Best match colors of tile pixel row 0 (8 pixels), set bitmap and advance tmp ptrs.
        JSR vdc_best_match_bitmap_and_adv
        ; Best match colors of tile pixel row 1 (8 pixels), set bitmap and advance tmp ptrs.
        JSR vdc_best_match_bitmap_and_adv

        ; Advance attr to next tile half.
        LDA vdc_tmp_ptr_a+0
        CLC
        ADC #80
        STA vdc_tmp_ptr_a+0
        BCC +
        INC vdc_tmp_ptr_a+1
+ 
        ; LOWER HALF of tile
        ; Compute histogram for lower half (8x2 pixels): tile rows 2 and 3.
        JSR vdc_compute_histogram
        ; Scan histogram. This will store the top 2 colors sorted in h_top_idx (higher to lower).
        JSR vdc_scan_histogram
        ; Set attributes for this half-tile.
        JSR vdc_set_most_used_colors
        ; Best match colors of tile pixel row 2 (8 pixels), set bitmap and advance tmp ptrs.
        JSR vdc_best_match_bitmap_and_adv
        ; Best match colors of tile pixel row 3 (8 pixels), set bitmap and advance tmp ptrs.
        JSR vdc_best_match_bitmap_and_adv

        ; Two halves done. Point to the next tile.
        INC bmp_ptr
        BNE +
        INC bmp_ptr+1
+       ; Point to the next tile.
        INC vdc_attr_ptr
        BNE +
        INC vdc_attr_ptr+1
+        
        RTS
 
vdc_attr_ptr:  .word 0      ; VDC global: Current tile attributes ptr.

vdc_tmp:       .byte 0      ; render_tile_VDC: Temp data.
vdc_tmp_ptr_a: .word 0      ; render_tile_VDC: Temp attributes ptr.
vdc_tmp_ptr_b: .word 0      ; render_tile_VDC: Temp bitmap ptr.


;------------- VDC compute histogram -------------
; Compute histogram of 16 colors in the iteration buffer (buf_it_ptr).
vdc_compute_histogram:        
        JSR clear_histogram
        LDY #0
-       LDA (buf_it_ptr),Y
        AND #$0F            ; color = iter % 16
        TAX
        INC b_hist,X
        INY
        CPY #16             ; 16 pixels per tile half.
        BNE -
        RTS

;------------- VDC: Scan histogram -------------
; Find the 2 most used colors (mod16), and store them sorted in h_top_idx (higher to lower).
; NOTE: Black (color 0) is counted.
vdc_scan_histogram:
            ; Clear results.
            LDA #0
            ; Clear top counts.
            STA h_top_cnt
            STA h_top_cnt+1
            ; Y is the result index (0 to 4).
            LDY #0
find_next_VDC:
            ; Scan all 16 entries.
            LDA #0
            STA h_top_cnt,Y        ; Highest count found.
            STA h_top_idx,Y        ; Index of highest found.
            LDX #15                ; Start comparing with color 15 (down to 0).
-           LDA b_hist,X           ; Fetch color count to compare.
            CMP h_top_cnt,Y        ; Is this color more used than current most used ?
            BCC +                  ; BLT.
            ; Higher or equal found.
            STA h_top_cnt,Y        ; Update highest count.
            STX h_top_idx,Y        ; Update index of highest count.
+           DEX
            BPL -                  ; Stop after all 16 colors.
            ; Found the index. Zero its histogram count, so we won't pick it again.
            LDA h_top_idx,Y
            TAX
            LDA #$00
            STA b_hist,X 
            ; Find next.
            INY
            CPY #2
            BNE find_next_VDC
            ; Check if we have "enough" black pixels to force black in.
            LDA b_hist              ; Black counter.
            BEQ +                   ; No black pixels.
            ; Black pixels found. If black is not in the top 2, make it displace the second top.
            LDA h_top_idx           ; Black is first.
            CMP #6
            BCC +                   ; Not enough black pixels.
            LDA h_top_idx+1         ; Black is second.
            CMP #6
            BCC +                   ; Not enough black pixels.
            ; Displace second from top color.
            LDA #0
            STA h_top_idx+1
+           RTS        

;------------- VDC: Set rendered tile row -------------        
; Render the adapted 8 pixels into bitmap and advance vdc_tmp_ptr_b and buf_it_ptr.
; Clobbered: [all]
vdc_best_match_bitmap_and_adv:        
            LDY #0
            STY vdc_tmp         ; All 8 pixels clear.
-           LDA (buf_it_ptr),Y
    ;JSR print_A_hex
            AND #$0F            ; color = iter % 16
            CMP h_top_idx+0
            BEQ +               ; Equal to h_top[0]. Nothing to do (Carry already set because >=).
            CMP h_top_idx+1
            BNE no_exact        ; No exact match found.
            CLC                 ; Equal to h_top[1]. Clear Carry.
            BCC +               ; BRA
no_exact:   ; Not equal to any h_top. Use h_top[lower_bit_of_iters].
            ROR                 ; Set carry with bit 1 of iters.
            ROR
+           ROL vdc_tmp         ; Inject pixel into byte.
            INY
            CPY #8              ; 8 pixels per byte.
            BNE -
            ; Set bitmap.     
            LDX vdc_tmp_ptr_b+0
            LDY vdc_tmp_ptr_b+1
            LDA vdc_tmp
    ;JSR print_A_hex
            JSR vdc_mem_write
            ; Advance tmp bitmap ptr to next row.
            LDA vdc_tmp_ptr_b+0
            CLC
            ADC #80
            STA vdc_tmp_ptr_b+0
            BCC +
            INC vdc_tmp_ptr_b+1
            ; Advance buf_it_ptr to point to next 8 pixels.
+           LDA buf_it_ptr+0
            CLC
            ADC #8
            STA buf_it_ptr+0
            BCC +
            INC buf_it_ptr+1
+           RTS

    
;------------- VDC: Set most used colors -------------
; Set VDC attrs to the most used colors in the half-tile.
vdc_set_most_used_colors:
            ; Set attributes (background=h_top_idx[0], foreground=h_top_idx[1]).
            LDX vdc_tmp_ptr_a+0
            LDY vdc_tmp_ptr_a+1
            LDA h_top_idx+1
            ASL
            ASL
            ASL
            ASL
            STA vdc_tmp
            LDA h_top_idx+0
            AND #$0F
            ORA vdc_tmp         ; Attribute value to write (two colors, one per nibble).
    ;LDA #$3F
            JSR vdc_mem_write
            RTS

.endif ; BUILD_C128    

;^^^^^^^^^^^^^^^^^^^^^^^^ END OF C128-ONLY SECTION ^^^^^^^^^^^^^^^^^^^^^^^^


;==============================================================
; Kawari 1.20 coprocessor support (C64 build only).
;
; The coproc lives in VRAM, and (unlike the host 6510 CPU) it cannot access any system resources (host RAM, host I/O).
; The coproc cannot access Kawari registers, so no hardware MUL for us :_(.
; Nevertheless it runs at a much higher speed, and we take advantage of it with soft mul.
;
; Setup:
; - Copy the existing assembled calculation/rendering code at identical addresses, to avoid redundant code (at the cost of some ugly patching, see below).
; - Do some ugly patches in VRAM, as even with identical addresses, the code must be slightly different.
;
; Kawari VRAM map:
;  $0000-$01FF : Coproc zero page and stack.
;  $0800-$1FFF : Copy of host (main 6510) low-memory code.
;  $2000-$23E7 : Lo-res iteration buffer, 40*25 bytes.
;  $2400-$243F : Hi-res iteration buffer, 8*8 bytes.
;  $2500       : Completion mailbox (0=running, $A5=done).
;  $2800-$3FFF : Coproc/host helpers (same addresses as in host RAM).
;  $4000-$4FFF : Original Mandelbrot calc routine and soft-mul code/tabs.
;  $5000-$7FFF : First 12 KB of the full 32 KB squares table (abs input < 6.0), still granting ~99% squares LUT hit rate (full set image).
;  $8000-$FCFF : Packed 320x200 (4 bpp) framebuffer (32000 bytes).
;  $FD00-$FFFF : [unused]
;
; Host Kawari helpers code is stored in the VIC-II bitmap DRAM area, which we don't need to use with Kawari (because we use VRAM).
; If Kawari is not present, then these helpers are useless, and can be safely overwritten by VIC-II bitmap.
;
.if BUILD_C64

COPROC_LR_BUF     = $2000
COPROC_HR_BUF     = $2400
COPROC_MAILBOX    = $2500
COPROC_RENDER_PTR = $0A     ; This is a ZP addr in VRAM.
COPROC_FB         = $8000
COPROC_SQR_END    = $8000
COPROC_DONE       = $A5     ; Done mailbox signal.

.if COPROC_FB + 160*200 > $FFFA
        .error "Kawari framebuf overlaps coproc interrupt vecs."
.endif
.if COPROC_LR_BUF + LORES_W*LORES_H > COPROC_HR_BUF || COPROC_HR_BUF+64 > COPROC_MAILBOX
        .error "Kawari coproc iters bufs overlap."
.endif

        * = $2800

; Exec probe.
; A running coproc must handle the mailbox, so make sur we there's someone there.
; [This is similar to a safe TI-99 F18A detection].
;
kawari_probe_entry:
        SEI
        CLD
        LDA #COPROC_DONE
        STA COPROC_MAILBOX
kawari_probe_halt:
        JMP kawari_probe_halt


; Coproc calc entry (start).
;
kawari_coproc_entry:
        SEI
        CLD             ; Just in case.
        ; Reset stack.
        LDX #$FF
        TXS
        ; Init mul tabs.
        JSR mulu_init
        JMP first_tile


; Coproc calc end.
; Note: Both ends of pass are patched to jump here.
;
kawari_coproc_done:
        LDA #COPROC_DONE
        STA COPROC_MAILBOX
kawari_coproc_halt:
        JMP kawari_coproc_halt ; The host will assert RESET.


; This is the Kawari coproc square LUT impl.
; We use a reduced 12 KB table, which works in most cases (small magnitudes).
; For larger magnitudes, we fall back to sw mul.
;
kawari_coproc_square:
        LDA squares+1
        CMP #>(COPROC_SQR_END - SQR_TAB)
        BCS kawari_coproc_square_slow
        ; Magnitude is low enough. Use 12KB LUT.
        JMP square_table_offset

kawari_coproc_square_slow:
        LDA squares
        STA x0
        STA y0
        LDA squares+1
        STA x1
        STA y1
        JSR multiply_Q5_11_signed
        ; Restore original zy for the next multiplication.
        LDA zy
        STA y0
        LDA zy+1
        STA y1
        RTS


; Coproc lives in VRAM and can directly render to VRAM.
;
kawari_coproc_render:
        LDA bmp_ptr
        STA COPROC_RENDER_PTR
        LDA bmp_ptr+1
        STA COPROC_RENDER_PTR+1
        JMP kawari_render_init
        
kawari_coproc_render_row:
        CLC
        LDA COPROC_RENDER_PTR
        ADC #160
        STA COPROC_RENDER_PTR
        BCC +
        INC COPROC_RENDER_PTR+1
+       JMP copy_tile_row



; -----------------------------------------------------------------------------
; Host-side Kawari routines follow (run by the host 6510).
; -----------------------------------------------------------------------------



; Enable the extra 256 regs overlay at $0000.
;
kawari_cpu_overlay:
        LDA #$20            ; Enable overlay and disable port 1 and 2 funcs.
        STA $D03F           ;   VIDEO_MEM_FLAGS
        LDA #0              ; Select overlay addr page.
        STA $D03A           ;   VIDEO_MEM_1_HI
        RTS


; Reset the Kawari coproc.
;
kawari_cpu_reset:
        JSR kawari_cpu_overlay  ; Enable extended regs overlay.
        LDA #$22                ; Reg: CPU_CTRL.
        STA $D039
        LDA #1                  ; Assert coproc RESET.
        STA $D03B
        RTS


; Start coproc at given address.
;
; Inputs:
;   X/Y = start vector LO/HI.
kawari_cpu_start:
        JSR kawari_cpu_overlay
        LDA #$20                ; Reg: CPU_START_LO.
        STA $D039
        STX $D03B               ; Start addr LO.
        
        LDA #$21                ; Reg: CPU_START_HI.
        STA $D039
        STY $D03B               ; Start addr HI.
        
        LDA #$2B                ; Reg: CPU_SPEED.
        STA $D039
        LDA #0                  ; Fastest speed.
        STA $D03B
        
        LDA #$22                ; Reg: CPU_CTRL.
        STA $D039 
        LDA #0                  ; Clear RESET: co-processor starts at CPU_START addr.
        STA $D03B
        
        RTS



; Select a fixed raw VRAM mailbox address (no overlay or auto-increment).
kawari_mailbox_select:
        LDA #0                  ; Zero these (just in case):
        STA $D03F               ;   Reg: VIDEO_MEM_FLAGS
        STA $D035               ;   Reg: VIDEO_MEM_1_IDX
        ; Set COPROC_MAILBOX.
        LDA #<COPROC_MAILBOX
        STA $D039
        LDA #>COPROC_MAILBOX
        STA $D03A
        RTS


; Copy DRAM pages to their identical VRAM address.
; Inputs:
;   A = Start page.
;   X = End page (not copied).
;
kawari_upload_pages:
        STA str_ptr+1
        STA $D03A
        LDA #0
        STA str_ptr
        STA $D035
        STA $D039
        LDA #1
        STA $D03F           ; Raw VRAM, port A auto-increment.
        LDY #0
-       LDA (str_ptr),Y
        STA $D03B
        INY
        BNE -
        INC str_ptr+1
        CPX str_ptr+1
        BNE -
        RTS
        

; Check if we have a coproc.
; We first check the firmware version (i.e. Kawari fw version >= v1.20).
;
; Outputs:
;   A = 1 if coproc found, else 0.
;
kawari_coproc_probe:
        
        ; First check Kawari fw version.
        JSR kawari_cpu_overlay
        LDA #$83
        STA $D039
        LDA $D03B           ; VERSION_MAJOR.
        CMP #$FF
        BEQ kawari_probe_absent
        CMP #1
        BCC kawari_probe_absent
        BNE kawari_probe_version_ok
        LDA #$84
        STA $D039
        LDA $D03B           ; VERSION_MINOR.
        CMP #20
        BCC kawari_probe_absent

kawari_probe_version_ok:
        ; Then make sure coproc is working...
        JSR kawari_cpu_reset
        LDA #>kawari_probe_entry
        LDX #>(kawari_probe_entry + $100)
        JSR kawari_upload_pages
        JSR kawari_mailbox_select
        LDA #0
        STA $D03B
        LDX #<kawari_probe_entry
        LDY #>kawari_probe_entry
        JSR kawari_cpu_start
        JSR kawari_mailbox_select
        ; Is the coproc there ? Hello ?
        ; We wait a bit for an answer (should be long enough), then give up and assume coproc is not present.
        LDX #0 
-       LDA $D03B
        CMP #COPROC_DONE        ; Did we get an answer ?
        BEQ kawari_probe_present
        DEX
        BNE -
        JSR kawari_cpu_reset

kawari_probe_absent:
        LDA #0              ; Coproc NOT FOUND.
        STA $D03F           ; Restore raw VRAM access.
        RTS

kawari_probe_present:
        JSR kawari_cpu_reset
        ; Disable regs overlay.
        LDA #0
        STA $D03F           ; Reg: VIDEO_MEM_FLAGS
        LDA #1              ; Coproc FOUND.
        RTS


; Upload the 6510 calc routine and the helper block.
; We also need to upload the software mul code because coproc cannot access hw mul.
; We also upload the first 12KB of the squares LUT (good enough for speedup).
kawari_coproc_upload:
        JSR kawari_cpu_reset
        LDA #$08
        LDX #$20
        JSR kawari_upload_pages
        LDA #$28
        LDX #>COPROC_SQR_END
        JSR kawari_upload_pages

        ; Apply code patches to VRAM.
        ; Each patch record contains:
        ;   - dst addr (word), len (byte), [len] data bytes.
        ; Port 1 auto-inc is still enabled here (back from from kawari_upload_pages).
        LDA #<kawari_patch_table
        STA str_ptr
        LDA #>kawari_patch_table
        STA str_ptr+1
        LDY #0
kawari_patch_next:
        JSR kawari_patch_read
        STA $D039
        JSR kawari_patch_read
        STA $D03A
        JSR kawari_patch_read
        TAX                     ; Num of replacement bytes.
        BEQ kawari_patch_advance
kawari_patch_byte:
        JSR kawari_patch_read
        STA $D03B
        DEX
        BNE kawari_patch_byte
kawari_patch_advance:
        LDA str_ptr
        CMP #<kawari_patch_end
        BNE kawari_patch_next
        LDA str_ptr+1
        CMP #>kawari_patch_end
        BNE kawari_patch_next
        RTS


; Read the next patch table byte and advance the 16-bit pointer.
; Y = 0. X and Y are preserved.
kawari_patch_read:
        LDA (str_ptr),Y
        INC str_ptr
        BNE +
        INC str_ptr+1
+       RTS


; JMP absolute = $4C. The target instructions are at least 3 bytes long.
; All labels resolve at assembly time, so no hardcoded code addresses occur.
kawari_patch_table:
                                                                ; PATCHED RESULT IN VRAM:
        .word nxt_iter
        .byte 3,$4C,<no_recalc,>no_recalc                       ;   JMP no_recalc
        .word kawari_mult_select
        .byte 3,$4C,<zxzy_sw,>zxzy_sw                           ;   JMP zxzy_sw
        .word skip_buf_it
        .byte 3,$4C,<nxt_point,>nxt_point                       ;   JMP nxt_point
        .word switch_to_hires
        .byte 3,$4C,<kawari_coproc_done,>kawari_coproc_done     ;   JMP kawari_coproc_done
        .word no_more_passes
        .byte 3,$4C,<kawari_coproc_done,>kawari_coproc_done     ;   JMP kawari_coproc_done
        .word fetch_square
        .byte 3,$4C,<kawari_coproc_square,>kawari_coproc_square ;   JMP kawari_coproc_square
        .word render_tile_kawari
        .byte 3,$4C,<kawari_coproc_render,>kawari_coproc_render ;   JMP kawari_coproc_render
        .word kawari_render_next_row
        .byte 3,$4C,<kawari_coproc_render_row,>kawari_coproc_render_row ;   JMP kawari_coproc_render_row
        .word kawari_render_store
        .byte 3,$91,COPROC_RENDER_PTR,$EA                       ;   STA (COPROC_RENDER_PTR),Y
                                                                ;   NOP
        .word kawari_render_even+2
        .byte 1,>COPROC_HR_BUF                                  ;   LDA COPROC_HR_BUF,X
        .word kawari_render_odd+2
        .byte 1,>COPROC_HR_BUF                                  ;   LDA COPROC_HR_BUF,X
        .word kawari_calc_lr_hi+1
        .byte 1,>COPROC_LR_BUF                                  ;   LDA #>COPROC_LR_BUF
        .word kawari_calc_hr_hi+1
        .byte 1,>COPROC_HR_BUF                                  ;   LDA #>COPROC_HR_BUF
        .word kawari_skip_lr_hi+1
        .byte 1,>COPROC_LR_BUF                                  ;   LDA #>COPROC_LR_BUF

kawari_patch_end:
.if kawari_patch_end == kawari_patch_table
        .error "Kawari coproc patch tab is empty."
.endif



; Start a lo-res or hi-res pass.
; The host 6510 still handles UI.
; The coproc works independently until done or user input aborts.
;
kawari_coproc_pass:
        JSR kawari_cpu_reset
        LDA res
        BEQ +
        LDA #<COPROC_FB
        STA bmp_ptr
        LDA #>COPROC_FB
        STA bmp_ptr+1
+       LDA #0
        STA $D035
        STA $D039
        STA $D03A
        LDA #1
        STA $D03F           ; Raw VRAM, auto-increment.
        ; Sync ZP, including all coordinates, increments and max_iter.
        LDX #0
-       LDA $00,X
        STA $D03B
        INX
        BNE -
        ; Mode and resolution are ordinary memory, not ZP.
        LDA #<mode
        STA $D039
        LDA #>mode
        STA $D03A
        LDA mode
        STA $D03B
        LDA res
        STA $D03B
        JSR kawari_mailbox_select
        LDA #0
        STA $D03B
        LDX #<kawari_coproc_entry
        LDY #>kawari_coproc_entry
        JSR kawari_cpu_start
        JSR kawari_mailbox_select
kawari_coproc_wait:
        JSR check_userinput
        BEQ kawari_coproc_abort
        LDA $D03B
        CMP #COPROC_DONE
        BNE kawari_coproc_wait
        JSR kawari_cpu_reset
        LDA #1
        STA $D03F           ; Raw VRAM, auto-increment.
        LDA res
        BEQ kawari_coproc_copy_lr
        JMP no_more_passes
kawari_coproc_abort:
        JSR kawari_cpu_reset
        LDA #1
        STA $D03F
        JMP first_pass


; C64 Color RAM is not accessible to the coproc.
; Copy the finished lo-res preview to Color RAM (and retain its full iteration counts in VRAM for the existing hi-res skip heuristic).
; The existing switch-to-hires code expands Color RAM into the upper VRAM framebuffer.
; This is required to initialize even the hi-res tiles that will be skipped.
kawari_coproc_copy_lr:
        LDA #<COPROC_LR_BUF
        STA $D039
        LDA #>COPROC_LR_BUF
        STA $D03A
        LDX #0
-       LDA $D03B
        AND #$0F
        STA COL_RAM,X
        INX
        BNE -
-       LDA $D03B
        AND #$0F
        STA COL_RAM+$100,X
        INX
        BNE -
-       LDA $D03B
        AND #$0F
        STA COL_RAM+$200,X
        INX
        BNE -
-       LDA $D03B
        AND #$0F
        STA COL_RAM+$300,X
        INX
        CPX #LORES_W*LORES_H-$300
        BNE -
        JMP switch_to_hires

.if * > $4000
        .error "Kawari coprocessor helpers overlap Mandelbrot core."
.endif
.if res != mode+1
        .error "Kawari coprocessor sync assumes adjacent mode/res."
.endif
.endif ; BUILD_C64


;------------- Mandelbrot calculation -------------
.if BUILD_BEEB
        * = $1C00
.elif BUILD_VIC20
        * = $3000
.elif BUILD_PET
        * = $1200
.elif BUILD_B128
        * = $2000
.else
        * = $4000
.endif

Mandelbrot:
        FPREC = 11          ; Fixed-point precision.

        ; Max iters
        LDA #16
        STA max_iter


.if BUILD_VIC20
        ; Default coordinates.
        start_ax = -2.0*(1<<FPREC)
        ; Center vertically for 200 lines displays.
        start_ay =  1.15*(1<<FPREC)
.elif BUILD_BEEB
        ; Center vertically for 256 lines displays.
        start_ax = -2.2*(1<<FPREC)
        ; Center vertically for 200 lines displays.
        start_ay =  1.25*(1<<FPREC)
.else   ; All other machines.
        ; Default coordinates.
        start_ax = -2.2*(1<<FPREC)
        ; Center vertically for 200 lines displays.
        start_ay =  1.25*(1<<FPREC)
.endif


        LDA #<start_ax
        ;AND #$F8
        STA ax
        LDA #>start_ax
        STA ax+1
    
        LDA #<start_ay
        ;AND #$F8
        STA ay
        LDA #>start_ay
        STA ay+1
    
        ; Set default lo-res increments, depending on mode.
        LDA #0
        STA incx_lr+1
        STA incy_lr+1    
        LDA mode
.if BUILD_C64
        AND #MODE_VIC | MODE_KAWARI | MODE_BEEB
.else
        AND #MODE_VIC | MODE_BEEB
.endif
        BEQ +
        LDA #192            ; Must be a multiple of 8 to keep lo-res and hi-res aligned.
        STA incx_lr
        STA incy_lr
.if BUILD_VIC20
        ;ASL incx_lr        ; Double that for VIC-20 char aspect-ratio.
        LDA #248            ; Must be a multiple of 8 to keep lo-res and hi-res aligned.
        STA incx_lr
        LDA #224
        STA incy_lr
.endif        
        JMP done_incs
+       LDA mode
        CMP #MODE_VDC
        BNE +
        LDA #96            ; Must be a multiple of 8 to keep lo-res and hi-res aligned.
        STA incx_lr
        STA incy_lr
        JMP done_incs
+       ; Unknown/unhandled mode.
done_incs:


first_pass:
        ; First pass is lo-res.
        ; Configure incs for first pass depending on video mode.
        LDA #0
        STA res           ; lo-res
        STA buf_tile_size ; 0 means screen size or none (depending on video mode).

calc_image:
        LDA #0
        STA res
        STA tilex
        STA tiley
        ; Configure graphics subystem.
        JSR apply_mode
        JSR clear_screen

nxt_pass:
        ; Preset incs for lo-res.
        LDA incx_lr
        STA incx
        LDA incx_lr+1
        STA incx+1
        LDA incy_lr
        STA incy
        LDA incy_lr+1
        STA incy+1
        ; Reset tile num.
        LDA #0
        STA tile_num
        STA tile_num+1
        STA screenw+1
        STA screenh+1        
        ; Handle mode-dependent params.
        LDA mode
.if BUILD_C64
        AND #MODE_VIC | MODE_KAWARI | MODE_BEEB ; Check for VIC2 and similar chips.
.else
        AND #MODE_VIC | MODE_BEEB ; Check for VIC2-like modes.
.endif
        BNE +
        JMP no_VIC2ish_setup
      
        ;------ VIC2
+       LDA res
        BNE hi_res
        ; Lo-res. One single (LORES_W x LORES_H) tile.
        LDA #1
        STA num_tiles_w
        STA num_tiles_h
        LDA #LORES_W
.if BUILD_PET | BUILD_B128
        LDX cbm_columns
        CPX #80
        BNE +
        ASL
        CLC
        ROR incx
+        
.elif BUILD_X16
        ; Lo-res: Point VERA addr to beginning of text mode map, inc=1.
        STZ cursor_x
        STZ cursor_y
        PHA
        JSR calc_scr_addr
        PLA
.endif        
        STA screenw
        STA tilew
        LDA #LORES_H
        STA screenh
        STA tileh
        ; In low-res we might want to also set Screen RAM (e.g. PET machines).
        LDA #<SCR_RAM
        STA sram_ptr
        LDA #>SCR_RAM
        STA sram_ptr+1
        ; In lo-res we write directly to Color RAM after calculating a pixel.
        LDA #<COL_RAM
        STA cram_ptr
        LDA #>COL_RAM
        STA cram_ptr+1
.if BUILD_C64
        JMP kawari_first_tile
.else
        JMP first_tile
.endif

hi_res:
        ; Hi-res mode second-pass.
        ; Set tile width and height.
        LDA #<BITMAP_START
        STA bmp_ptr
        LDA #>BITMAP_START
        STA bmp_ptr+1
        LDA #<HIRES_W
        STA screenw
        LDA #>HIRES_W
        STA screenw+1
        LDA #<HIRES_H
        STA screenh
        LDA #>HIRES_H
        STA screenh+1
        LDA #LORES_W
        STA num_tiles_w
        LDA #LORES_H
        STA num_tiles_h
        LDA #HIRES_TILE_W
        STA tilew
        LDA #HIRES_TILE_H
        STA tileh
        LDA #HIRES_TILE_W*HIRES_TILE_H ; Pixels per tile.
        STA buf_tile_size

.if BUILD_C64
        LDA mode
        CMP #MODE_KAWARI
        BNE +
        ; Kawari hires:
        ;   bmp_ptr shadows the current Kawari VRAM tile address.
        LDA #$00
        STA bmp_ptr
        STA bmp_ptr+1
        ;   screenw = 320
        ASL screenw
        ROL screenw+1
        ;   tilew = 8
        ASL tilew
        ;   buf_tile_size = 64
        ASL buf_tile_size
        ;   inx is halved.
        LSR incx
+
        ; No Kawari
.endif        

.if BUILD_MEGA65
        ; Init quad ptr to start of bitmap tiles ($20000).
        LDZ #$00
        LDX #$02
        STZ q_ptr
        STZ q_ptr+1
        STX q_ptr+2
        STZ q_ptr+3
.endif

.if BUILD_X16
        ; Hi-res: Use VERA ADDR1 ($00000) with autoinc=1.
        LDA #$01
        STA VERA_CTRL
        STZ VERA_ADDRx_L
        STZ VERA_ADDRx_M
        LDA #$10        ; Autoinc=1.
        STA VERA_ADDRx_H
.endif 
   
        ; Update incs for second-pass.
.if BUILD_ATARI        
        LDX #1        ; Rotate once to divide lo-res incx by 2.
.elif BUILD_MEGA65 | BUILD_X16
        LDX #3        ; Rotate thrice to divide lo-res incx by 8.
.else
        LDX #2        ; Rotate twice to divide lo-res incx by 4.
.endif
-       CLC
        ROR incx+1
        ROR incx
        DEX
        BNE -
        
        LDX #3        ; Rotate thrice to divide lo-res incy by 8.
-       CLC
        ROR incy+1
        ROR incy
        DEX
        BNE -
        
        LDA incy
        BNE +
        ; Zoomed-in too much, set minimum incs.
        LDA #1
        STA incy
        ASL
        STA incx
+    
        ; Sub|add half lo-res pixel to ax|ay, to use previously calculated lo-res iter as centroid iter.
        LDA incx_lr
        TAX             ; Save cur incx_lr
        CLC
        ROR incx_lr
        LDA ax
        SEC
        SBC incx_lr
        STA ax
        LDA ax+1
        SBC #0
        STA ax+1
        STX incx_lr     ; Restore cur incx_lr
        
        LDA incy_lr
        CLC
        ROR
        CLC
        ADC ay
        STA ay
        LDA ay+1
        ADC #0
        STA ay+1
.if BUILD_C64
        JMP kawari_first_tile
.else
        JMP first_tile
.endif

no_VIC2ish_setup:

.if BUILD_C128
        LDA mode
        CMP #MODE_VDC
        BNE +
        ;------ VDC
        JSR vdc_setup_pass
+
.endif ; BUILD_C128

first_tile:
        LDA ax
        STA t_ax
        LDA ax+1
        STA t_ax+1
        LDA ay
        STA t_ay
        LDA ay+1
        STA t_ay+1

nxt_tile:       ; A tile is the entire screen if not using a tiled hi-res video mode.
        ; Check if we can skip this tile.
        LDA res
        BEQ no_skip         ; Can't skip in lo-res.
        JSR check_skippable ; Sets Z if skippable.
        BNE no_skip
        ; Skip tile.
        JSR bmp_to_next_tile   ; Update bmp_ptr to point to next tile.
        JMP go_to_next_tile    ; Skip this tile.

no_skip:
        LDA #0              ; Reset cur pixel pos in tile.
        STA pixelx
        STA pixely
    
        ; (cx, cy) is our current point to calculate.
        ; Start with upper left point of tile (t_ax, t_ay).
        LDA t_ax
        STA cx
        LDA t_ax+1
        STA cx+1
        
        LDA t_ay
        STA cy
        LDA t_ay+1
        STA cy+1
    
        ; Setup the iterations buffer for this tile.
        LDA res
        BNE +
        ; Use lo-res iterations buffer.
        LDA #<buf_iters_lr
        STA buf_it_ptr
kawari_calc_lr_hi:
        LDA #>buf_iters_lr
        STA buf_it_ptr+1
        JMP done_it_buf
+       ; Use hi-res iterations buffer.
        LDA #<buf_iters_hr
        STA buf_it_ptr
kawari_calc_hr_hi:
        LDA #>buf_iters_hr
        STA buf_it_ptr+1
        JMP done_it_buf
done_it_buf:
    
; Calculate current point (cx, cy).
calc_point:
    ;INC $D020
        LDA #0   ; Reset iteration counter.
        STA iter
        STA zx   ; Reset (zx, zy)
        STA zx+1
        STA zy
        STA zy+1

nxt_iter:
        JSR check_userinput
        BNE no_recalc    ; No recalculation needed.
        ; User input requires image recalc. 
        JMP first_pass
no_recalc:
        ;   zx = zx + cx
        CLC     
        LDA zx  
        ADC cx  
        STA zx  
        LDA zx+1
        ADC cx+1
        STA zx+1
    
        ;   zy = zy + cy
        CLC     
        LDA zy  
        ADC cy  
        STA zy  
        LDA zy+1
        ADC cy+1
        STA zy+1
    
zx2_sw:    
        LDA zx
        STA x0
        STA y0
        LDA zx+1
        STA x1
        STA y1
.if BUILD_X16 | BUILD_VIC20 | BUILD_PET | BUILD_BEEB
        ; These have not enough mem for squares table.
        JSR multiply_Q5_11_signed ; [z1..z2] = zx*zx
.else
        ; Use squares table.
        JSR square_Q5_11
.endif        
        LDA z1
        STA zx2
        LDA z2
        STA zx2+1
zx2_done:
    
        ; zy2 = zy * zy
        LDA zy
        STA x0
        STA y0
        LDA zy+1
        STA x1
        STA y1
.if BUILD_X16 | BUILD_VIC20 | BUILD_PET | BUILD_BEEB
        ; These have not enough mem for squares table.
        JSR multiply_Q5_11_signed ; [z1..z2] = zy*zy
.else        
        JSR square_Q5_11
.endif        
        LDA z1
        STA zy2
        LDA z2
        STA zy2+1

        ; Check for divergence (zx2 + zy2 > 4.000).
        ; Note: In Q5.11 the number 4.000 = $2000. Check only zy2.
        CLC
        LDA zx2   ; Maybe not needed.
        ADC zy2   ; Maybe not needed.
        LDA zx2+1
        ADC zy2+1
        CMP #$20  ; Just check high byte.
        BCC +     ; BLT
        JMP found_color ; Early exit (not black if >= 4.000).
+    
        ; Before overwriting zx, set it for the next muls operation.
        LDA zx
        STA x0
        LDA zx+1
        STA x1
        
        ; zx = zx2 - zy2
        SEC
        LDA zx2
        SBC zy2
        STA zx
        LDA zx2+1
        SBC zy2+1
        STA zx+1
    

        ; zy = 2 * zx * zy
        
.if BUILD_C64
kawari_mult_select:
        LDA mode
        AND #MODE_KAWARI
        BEQ zxzy_sw
        ; Use Kawari hardware muls.
        LDA x0
        STA $D030       ; OP_1_LO
        LDA x1
        STA $D02F       ; OP_1_HI
        LDA y0
        STA $D032       ; OP_2_LO
        LDA y1
        STA $D031       ; OP_2_HI
        LDA #2          ; Kawari S_MULT operator.
        STA $D033       ; This triggers the operation.
        ; Result is immediately available.
        LDA $D031       ; RESULT_LH
        STA z1
        LDA $D030       ; RESULT_HL
        STA z2
        LDA $D02F       ; RESULT_HH
        STA z3
        JMP zxzy_done
.elif BUILD_MEGA65
        ; Use Mega65 hardware muls.
        
        ; MULTINA
        LDQ x0
        STA $D770       ; MULTINA_LO
        LDA x1
        STA $D771       ; MULTINA_HI
        CMP #$80        ; Set carry if negative.
        LDA #$00
        BCC +
        LDA #$FF
+       ; Sign extend.
        STA $D772
        STA $D773
        
        ; MULTINB
        LDA y0
        STA $D774       ; MULTINB_LO
        LDA y1
        STA $D775       ; MULTINB_HI
        CMP #$80        ; Set carry if negative.
        LDA #$00
        BCC +
        LDA #$FF
+       ; Sign extend.
        STA $D776
        STA $D777

        ; Result is immediately available.
        LDA $D779       ; MULTOUT_LH
        STA z1
        LDA $D77A       ; MULTOUT_HL
        STA z2
        LDA $D77B       ; MULTOUT_HH
        STA z3
        BRA zxzy_done        
.endif     
    
zxzy_sw: 
        ; No need to setup zx [x0,x1] and zy [y0,y1]. They are already there.
        JSR multiply_16bit_signed ; [z0..z3] = zx*zy <<22

zxzy_done:
        LDA z3       ; We need Q5.11, so discard z0 (8 bits) and shift-r twice (2 bits) to get 2*result <<11.
        CMP #$80     ; Set carry if result is negative.
        ROR z3
        ROR z2
        ROR z1        
        CMP #$80     ; Set carry if result is negative.
        ROR z3
        ROR z2
        ROR z1       ; [z1..z2] = 2*zx*zy
        LDA z1
        STA zy
        LDA z2
        STA zy+1

        ; Inc iter and check max_iter.
        INC iter
        LDA iter
        CMP max_iter
        BEQ found_color_black ; Max iters reached.
        JMP nxt_iter

found_color_black:
        LDA #0              ; Max iters is always black
        STA iter
found_color:
        LDA iter
        LDY enable_buf_it
        BEQ skip_buf_it
        LDY #0
        STA (buf_it_ptr),Y  ; Save iters to pixel iterations buffer.
        INC buf_it_ptr
        BNE +
        INC buf_it_ptr+1
+       
skip_buf_it:

        ; If we are in hi-res mode, we do not set Color RAM here.
        LDA res
        BNE skip_ColorRAM

        ; Lo-res.
        LDA mode
        AND #MODE_VIC | MODE_KAWARI
        BEQ no_VIC2
        ; MODE_VIC
        LDA iter
        AND #$0F
.if BUILD_X16
        ; X16: VERA ADDR is ready to set char and color.
        LDX #$A0        ; Char = reverse SPACE.
        STX VERA_DATA0   ; Char.
        STA VERA_DATA0   ; Color.
        JMP nxt_point
.elif BUILD_TED
        ORA #$60         ; Set luma to 6 (pastel colors) to conceal TED multicolor limitations.
.elif BUILD_PET | BUILD_B128
        AND #$0F
        TAX
        LDA pet_color
        BNE no_PETSCII
        ; Use table to convert iters to PETSCII.
        LDA iter_to_PETSCII,X   ; Fetch PETSCII from table.
    .if BUILD_B128
        ; B128
        ; Switch to Bank 15
        LDY #15
        STY $01
        LDY #0
        STA (sram_ptr),Y  ; Set Screen RAM
        ; Switch to Bank 1
        LDY #1
        STY $01
    .else
        ; PET
        LDY #0
        STA (sram_ptr),Y  ; Set Screen RAM
    .endif
no_PETSCII:        
        INC sram_ptr
        BNE +
        INC sram_ptr+1
+       
        LDA pet_more_than_2KB_vram
        BEQ no_CRAM
        TXA               ; Retreive color.
.endif
        LDY #0
        STA (cram_ptr),Y  ; Set color
        INC cram_ptr
        BNE +
        INC cram_ptr+1
+       JMP nxt_point
no_CRAM:
no_VIC2:
.if BUILD_C128
        LDA mode
        CMP #MODE_VDC
        BNE +
        ; MODE_VDC (lores).
; VDC_to_VIC-II debug
;    LDA cram_ptr+1
;    CMP #$D8
;    BCS v1
;    LDA #0
;    STA cram_ptr
;    LDA #$D8
;    STA cram_ptr+1
;v1: LDA pixely
;    AND #1
;    BNE skip_cramme
;    LDA pixelx
;    AND #1
;    BNE skip_cramme    
;    LDY #0
;    LDA iter
;    AND #$0F
;    STA (cram_ptr),Y  ; Set color
;    INC cram_ptr
;    BNE skip_cramme
;    INC cram_ptr+1
;skip_cramme:
        LDA iter
        AND #$0F          ; Max 16 colors on VDC (and remove all special attributes).
        LDX #$1F          ; VDC data register (we already point to the next attribute byte).
        JSR vdc_reg_write
        JMP nxt_point
+
.endif
.if BUILD_BEEB
        ; MODE_BEEB
        ; We don't have Color RAM, so we just fake it using bitmap.
        LDA iter
        AND #$07          ; Mode-2 is 8 colors.
        TAX
        LDA mode2_solid_colors,X    ; Use table to convert to solid color pattern (2 pixels of 4 bits each).
        LDY #0
        LDX #16           ; 2 pixels per byte. We need to set 4x8 = 32 pixels, hence 16 bytes.
-       STA (cram_ptr),Y  ; Set 2 pixels.
        INC cram_ptr
        BNE +
        INC cram_ptr+1
+       DEX
        BNE -
        JMP nxt_point
.endif

skip_ColorRAM:


; Go to nxt point in tile.
nxt_point:
        ; cx = cx + incx
        CLC
        LDA cx
        ADC incx
        STA cx
        LDA cx+1
        ADC incx+1
        STA cx+1

        ; Point to next pixel and check end of rows.
        INC pixelx
        LDA pixelx
        CMP tilew       ; WARNING: This currently requires tile width < 256.
        BEQ nxt_row     ; End of tile row.
        JMP calc_point

        ; Jump to next pixel row in tile.
nxt_row:
.if BUILD_X16
        LDA mode
        BEQ +
        LDA #$00
        STA VERA_CTRL
        LDA VERA_ADDRx_L
        ADC #128-81
        STA VERA_ADDRx_L
        BCC +
        INC VERA_ADDRx_M
+        
.endif
        ; cy = cy + incy
        SEC
        LDA cy
        SBC incy
        STA cy
        LDA cy+1
        SBC incy+1
        STA cy+1
        
        ; cx = t_ax
        LDA t_ax
        STA cx
        LDA t_ax+1
        STA cx+1
    
        LDA #0
        STA pixelx
        INC pixely
        LDA pixely
        CMP tileh      ; NOTE: This works only with tile height < 256.
        BEQ end_tile
        JMP calc_point

end_tile:
        ; End of tile.
        ; Check if we need to switch to hi-res mode (lo-res uses a single tile).
        LDA res
        BNE +
        JMP switch_to_hires
+
    
        ; We have completed a hi-res tile, render it.
.if BUILD_C64
        LDA mode
        CMP #MODE_KAWARI
        BNE +
        JSR render_tile_kawari
        JMP go_to_next_tile
+       ; No Kawari.
        JSR build_histogram
        JSR scan_histogram
        JSR render_tile_multicolor
.elif BUILD_TED
        JSR build_histogram
        JSR scan_histogram
        JSR render_tile_multicolor
.elif BUILD_C128
        LDA mode
        CMP #MODE_VDC
        BEQ +               ; Special tile rendering in VDC mode.
        JSR build_histogram
        JSR scan_histogram
        JSR render_tile_multicolor
        JMP go_to_next_tile
+       ; Render VDC tile (8x4).
        JSR render_tile_VDC
.elif BUILD_MEGA65
        JSR render_tile_MEGA65
.elif BUILD_X16
        JSR render_tile_X16        
.elif BUILD_VIC20
        ; No need for histogram (4 fixed colors).
        JSR render_tile_multicolor
.elif BUILD_ATARI
        JSR render_tile_ATARI
.elif BUILD_BEEB
        JSR render_tile_BEEB
.endif        

go_to_next_tile:
        ; Calc next tile.
        INC tile_num
        BNE +
        INC tile_num+1
+       INC tilex
        LDA tilex
        CMP num_tiles_w
        BNE nxt_tile_in_row

        ; End of tile row, advance to next row.
.if BUILD_C64
        LDA mode
        CMP #MODE_KAWARI
        BNE +
        JSR bmp_to_next_tile    ; Advance Kawari pointer to the next tile row.
+        
.elif BUILD_C128
        LDA mode
        CMP #MODE_VDC
        BNE +
        JSR bmp_to_next_tile    ; Needed on C128 VDC to update linear bitmap pointer.
+
.elif BUILD_ATARI
        JSR bmp_to_next_tile    ; Needed on Atari to update linear bitmap pointer.
.elif BUILD_VIC20
        LDA tiley
        AND #$01
        BNE +
        ; If tiley is even, go back to second half of 16-lines custom characters.
        LDA bmp_ptr
        SEC
        SBC #<344
        STA bmp_ptr
        LDA bmp_ptr+1
        SBC #>344
        STA bmp_ptr+1
        JMP done_vnt
+       ; If tiley is odd, just go back 8 lines.
        LDA bmp_ptr
        SEC
        SBC #8
        STA bmp_ptr
        BCS done_vnt
        DEC bmp_ptr+1
done_vnt:
.endif
        
        INC tiley
        LDA tiley
        CMP num_tiles_h
        BEQ no_more_passes      ; Hi-res pass done. Image completed.

        LDA #0
        STA tilex
        LDA ax
        STA t_ax
        LDA ax+1
        STA t_ax+1
.if BUILD_C128
        LDA mode
        CMP #MODE_VDC
        BNE no_eotH_VDC
        LDX #4                  ; VDC's HIRES_TILE_H
        BNE find_next_t_ay
.endif
no_eotH_VDC:
        LDX #HIRES_TILE_H       ; Sub HIRES_TILE_H*incy to t_ay.
find_next_t_ay:
        SEC
        LDA t_ay
        SBC incy 
        STA t_ay
        LDA t_ay+1
        SBC incy+1
        STA t_ay+1
        DEX
        BNE find_next_t_ay
        JMP done_tile_advance

nxt_tile_in_row:
        ; Advance to next tile in row.
.if BUILD_C128
        LDA mode
        CMP #MODE_VDC
        BNE no_eotW_VDC
        LDX #8                  ; VDC's HIRES_TILE_W
        BNE find_next_t_ax
.endif
no_eotW_VDC:        
        LDX tilew               ; Add HIRES_TILE_W*incx to t_ax.
find_next_t_ax:        
        CLC
        LDA t_ax
        ADC incx 
        STA t_ax
        LDA t_ax+1
        ADC incx+1
        STA t_ax+1
        DEX
        BNE find_next_t_ax
done_tile_advance:
    
        JMP nxt_tile

;----------------- Switch to hires -----------------
; After lo-res pass, switch to hi-res for second pass.
switch_to_hires:
        JSR switch_res
        BEQ no_more_passes  ; Switch mode failed.
        JMP nxt_pass
no_more_passes:
        JSR check_userinput ; Check userinput.
        BNE wait_ui
        JMP first_pass      ; Recalculate new image.
wait_ui:
        JMP no_more_passes  ; Loop checking user input.
    
        RTS ; EXIT

; Variables in page 0 for faster access.
.if BUILD_X16
var_bytes   = $22           ; X16: $0022-$007F range is available to the user.
.else
var_bytes   = $a0
.endif
iter        = var_bytes +  0
max_iter    = var_bytes +  1
num_tiles_w = var_bytes +  2  ; Number of tile on screen (horizontal).
num_tiles_h = var_bytes +  3  ; Number of tile on screen (vertical).
tilex       = var_bytes +  4  ; Current tile x position on screen.
tiley       = var_bytes +  5  ; Current pixel y position on screen.
pixelx      = var_bytes +  6  ; Current pixel x position in tile.
pixely      = var_bytes +  7  ; Current pixel y position in tile.
b_hist      = var_bytes +  8  ; Color histogram table start (indices are iters mod16).
b_hist_last = b_hist    + 16  ; Color histogram table end.
h_top_cnt   = b_hist_last     ; Color histogram top counts, max 4 entries (pixels).
h_top_idx   = h_top_cnt + 4   ; Color histogram top indices, max 4 entries (iters mod16).
b_END       = h_top_idx + 4   ; --------------


; Words
var_words   = b_END            ; Start of words.
;
buf_it_ptr  = var_words +  0   ; Pixel iterations buffer.
ax          = var_words +  2   ; Screen plane upper-left corner x (Q5.11).
ay          = var_words +  4   ; Screen plane upper-left corner y (Q5.11).
cx          = var_words +  6   ; Current plane point x (Q5.11).
cy          = var_words +  8   ; Current plane point x (Q5.11). 
incx_lr     = var_words + 10   ; Lo-res pixel increment x (Q5.11).
incy_lr     = var_words + 12   ; Lo-res pixel increment y (Q5.11).
incx        = var_words + 14   ; Current pixel increment x (Q5.11).
incy        = var_words + 16   ; Current pixel increment y (Q5.11).
zx          = var_words + 18   ; zx (Q5.11).
zy          = var_words + 20   ; zy (Q5.11).
zx2         = var_words + 22   ; Squared zx (Q5.11).
zy2         = var_words + 24   ; Squared zy (Q5.11).
screenw     = var_words + 26   ; Screen width (pixels).
screenh     = var_words + 28   ; Screen height (pixels).
tilew       = var_words + 30   ; Tile width (pixels).
tileh       = var_words + 32   ; Tile height (pixels).
tile_num    = var_words + 34   ; Tile number (sequential).
squares     = var_words + 36   ; Squares table pointers (Q4.10*Q4.10 = Q5.11).
str_ptr     = var_words + 38   ; Current char of string to print.
scr_ptr     = var_words + 40   ; Curren screen pointer of string print routine.
bmp_ptr     = var_words + 42   ; Curren bitmap pointer (hi-res).
sram_ptr    = var_words + 44   ; Screen RAM ptr.
cram_ptr    = var_words + 46   ; Color RAM ptr (4 bytes to support Mega65).
t_ax        = var_words + 50   ; Current tile ax (upper-left corner x).
t_ay        = var_words + 52   ; Current tile ay (upper-left corner y).
q_ptr       = var_words + 54   ; Generic quad ptr (Mega65).
;next_var    = var_words + 58
  
  
 
;------------- Check if the current hi-res tile is skippable -------------
; buf_it_ptr must point to the lo-res pixel to check in buf_iters_lr.
; Output: Set Z flag if tile is skippable (e.g. "BEQ skip").
check_skippable:
        ; Can't skip first tile in a row.
+       LDX tilex
        BNE +
        LDA #1      ; Reset Z flag.
        RTS
+       ; Can't skip last tile in a row.
        INX
        CPX num_tiles_w
        BNE +
        LDA #1      ; Reset Z flag.
        RTS
+       ; Can't skip first tile in a col.
        LDX tiley
        BNE +
        LDA #1      ; Reset Z flag.
        RTS
+       ; Can't skip last tile in a col.
        INX
        CPX num_tiles_h
        BNE +
        LDA #1      ; Reset Z flag.
        RTS
+       ; Run skip heuristics.
        CLC
        LDA #<buf_iters_lr
        ADC tile_num
        STA buf_it_ptr
kawari_skip_lr_hi:
        LDA #>buf_iters_lr
        ADC tile_num+1
        STA buf_it_ptr+1
        LDY #0
        ; Get reference lo-res iters in this point.
    ;SEC
    ;SBC #>buf_iters_lr
    ;CLC
    ;ADC #$04
    ;JSR print_A_hex
    ;LSR
    ;LSR
    ;STA $03
    ;LDA buf_it_ptr
    ;ROR
    ;STA $02
        LDA (buf_it_ptr),Y
    ;STA ($02),Y
        TAX                ; Save iters.
        ; Dec buf_it_ptr, as indirect-indexed does not allow negative offsets.
        LDA buf_it_ptr
        BNE +
        DEC buf_it_ptr+1
+       DEC buf_it_ptr
        TXA                ; Restore iters.
        ; Now compare to iters in other lo-res pixels at cardinal directions.
        ; Check WEST
        CMP (buf_it_ptr),Y
        BEQ +
        RTS
+       ; Check EAST
        INY
        INY
        CMP (buf_it_ptr),Y
        BEQ +
        RTS
+       ; Check northern neighbors.
        LDA buf_it_ptr
        SEC
        SBC num_tiles_w
        STA buf_it_ptr
        BCS +
        DEC buf_it_ptr+1
+       TXA                 ; Restore iters.
        ; Check NORTH-EAST
        CMP (buf_it_ptr),Y
        BEQ +
        RTS
+       ; Check NORTH
        DEY
        CMP (buf_it_ptr),Y
        BEQ +
        RTS
+       ; Check NORTH-WEST
        DEY
        CMP (buf_it_ptr),Y
        BEQ +
        RTS        
+       ; Check southern neighbors.
        LDA num_tiles_w
        ASL                 ; num_tiles_w *= 2
        CLC
        ADC buf_it_ptr
        STA buf_it_ptr
        BCC +
        INC buf_it_ptr+1
+       TXA                 ; Restore iters.
        ; Check SOUTH-WEST
        CMP (buf_it_ptr),Y
        BEQ +
        RTS
+       ; Check SOUTH
        INY
        CMP (buf_it_ptr),Y
        BEQ +
        RTS
+       ; Check SOUTH-EAST
        INY
        CMP (buf_it_ptr),Y
        ; Final check done. Z flag is set with final result.
        RTS


;------------- Set hires bitmap pointer to next tile -------------
; Clobbered: A, X
;
bmp_to_next_tile:
.if BUILD_C64
        LDA mode
        CMP #MODE_KAWARI
        BNE btnt_c64_vic
        ; Kawari hires.
        LDX tilex
        CPX num_tiles_w
        BEQ kawari_end_of_row
        ; A skipped tile advances four packed-pixel bytes.
        CLC
        LDA bmp_ptr
        ADC #$04
        STA bmp_ptr
        BCC +
        INC bmp_ptr+1
+       RTS
kawari_end_of_row:
        ; Skip the remaining seven 160-byte scanlines.
        CLC
        LDA bmp_ptr
        ADC #<$0460
        STA bmp_ptr
        LDA bmp_ptr+1
        ADC #>$0460
        STA bmp_ptr+1
        RTS
btnt_c64_vic:
        ; C64 VIC-II hires.
        CLC
        LDA bmp_ptr
        ADC #8
        STA bmp_ptr
        BCC +
        INC bmp_ptr+1
+       RTS

.elif BUILD_TED
        ; TED hires.
        CLC
        LDA bmp_ptr
        ADC #8
        STA bmp_ptr
        BCC +
        INC bmp_ptr+1
+       RTS

.elif BUILD_C128
        LDA mode
        CMP #MODE_VDC
        BEQ btnt_vdc
        
        ; C128 VIC-IIe
        CLC
        LDA bmp_ptr
        ADC #8
        STA bmp_ptr
        BCC +
        INC bmp_ptr+1
+       RTS
     
btnt_vdc:        
        ; C128 VDC
        LDX tilex
        CPX num_tiles_w
        BEQ b_end_of_row
        INC bmp_ptr
        BNE +
        INC bmp_ptr+1
+       INC vdc_attr_ptr
        BNE +
        INC vdc_attr_ptr+1
+       RTS
b_end_of_row:
        ; Add 80*3=240 to bmp.
        LDA bmp_ptr
        CLC
        ADC #240
        STA bmp_ptr
        BCC +
        INC bmp_ptr+1
+       ; Add 80 to attr.
        LDA vdc_attr_ptr
        CLC
        ADC #80
        STA vdc_attr_ptr
        BCC +
        INC vdc_attr_ptr+1
+       RTS

.elif BUILD_MEGA65
        ; We just need to handle the lower 2 bytes.
        LDA q_ptr
        CLC
        ADC #64
        STA q_ptr
        BCC +
        INC q_ptr+1
+

.elif BUILD_X16
        ; Point to next tile in VERA address space (using ADDR1).
        ; We just need to handle the lower 2 bytes.
        LDA #$01
        STA VERA_CTRL       ; Select ADDR1
        LDA VERA_ADDRx_L
        CLC
        ADC #64
        STA VERA_ADDRx_L
        BCC +
        INC VERA_ADDRx_M
+

.elif BUILD_VIC20
        LDX tilex
        CPX num_tiles_w
        BNE skip_16b
        ; End of row.
        LDA tiley
        AND #$01
        BEQ skip_8b
        ; If tiley is even, go back to second half of 16-lines custom characters.
        LDA bmp_ptr
        SEC
        SBC #<344
        STA bmp_ptr
        LDA bmp_ptr+1
        SBC #>344
        STA bmp_ptr+1
        RTS

skip_8b:
        CLC
        LDA bmp_ptr
        ADC #8
        STA bmp_ptr
        BCC +
        INC bmp_ptr+1
+        
        RTS

skip_16b:
        CLC
        LDA bmp_ptr
        ADC #16
        STA bmp_ptr
        BCC +
        INC bmp_ptr+1
+        
        RTS

.elif BUILD_ATARI
        LDX tilex
        CPX num_tiles_w
        BEQ b_end_of_row
        INC bmp_ptr
        BNE +
        INC bmp_ptr+1
+
        RTS
b_end_of_row:
        LDX #HIRES_TILE_H-1
-       LDA bmp_ptr
        CLC
        ADC num_tiles_w
        STA bmp_ptr
        LDA bmp_ptr+1
        ADC #0
        STA bmp_ptr+1
        DEX
        BNE -
        RTS

.elif BUILD_BEEB
        CLC
        LDA bmp_ptr
        ADC #16
        STA bmp_ptr
        BCC +
        INC bmp_ptr+1
+       RTS
.else   
        ; Unknown machine.
        RTS     
.endif        


;=========================================================================
; Check for user input.
; We read the machine's main joystick signals and put them in A using this format:
;   A=[xxxFRLDU] : All bits are active low: Fire, Right, Left, Down, Up.
;
; Output: Set Z flag if image must be recalculated (e.g. BEQ recalc).
; Clobbered: A, X, Y
check_userinput:
        ; Read joy inputs and translate to common format.
.if BUILD_C64 | BUILD_C128 | BUILD_MEGA65
        ; C64/C128 joystick.
        LDA $DC00           ; Get CIA1:PRA. This is [xxxFRLDU].
        AND #$1F            ; Get only joy-2 actions.
    ;JSR print_A_hex        ; DEBUG only
    ;JMP check_userinput    ; DEBUG only

.elif BUILD_X16
        ; X16 weird I/O system is complex, so we handle input in the VBlank routine using KERNAL.
        LDA x16_joy

.elif BUILD_TED
        ; TED joystick input.
        LDA #$FF
        STA $FD30           ; 6529B Keyboard scan mask.
        LDA #$02            ; Select joy-1.
        STA $FF08           ; Strobe latch.
        LDA $FF08           ; Read value.
        AND #$0F            ; Mask directions.
        ; Directions are already in common format, but fire is bit 6.
        BIT $FF08           ; Check for joy-1 fire (pressed if bit 6 is 0).
        BVC +
        ORA #$10
+       
.elif BUILD_VIC20
      
        ; VIC20 joystick input.
        LDA $911F           ; Get VIA1:PA. This is [xxFLDUxx].
        LSR
        LSR                 ; [00xxFLDU]
        AND #$0F            ; [0000FLDU]
        STA input_scratch
        ASL                 ; [000FLDU0]
        AND #$10            ; [000F0000]
        ORA input_scratch   ; [000FFLDU]
        STA input_scratch
        LDA $9120           ; Get VIA2:PB. This is [Rxxxxxxx].
        ROL                 ; Carry = R
        LDA input_scratch
        AND #$17            ; [000F0LDU]
        BCC +
        ORA #$08            ; [000FRLDU]
+
.elif BUILD_PET
        ; PET user port joystick input (bitmap same as C64).
        ;LDA $E84F
        ;AND #$1F
        
        ; Keyboard SHIFT=fire, WASD=dirs. Read bits are active low (already ok for our standard format: [xxxFRLDU]).
        LDA pet_business_keyb
        BNE scan_pet_business_keyb
        
        ; This is for the PET normal keyboard.
        LDA #3              ; Select row 3
        STA $E810           ; PIA1:PA
        LDA $E812           ; PIA1:PB
        AND #$01            ; Bit 0 is 'W' (UP).
        STA input_scratch   ; [0000000U]
        LDA #4              ; Select row 4
        STA $E810           ; PIA1:PA
        LDA $E812           ; PIA1:PB
        AND #$03            ; Bit 0 is 'A' (LEFT), bit 1 is 'D' (RIGHT).
        ASL
        ASL
        ORA input_scratch   ; [0000RL0U]
        STA input_scratch
        LDA #5              ; Select row 5
        STA $E810           ; PIA1:PA
        LDA $E812           ; PIA1:PB
        AND #$01            ; Bit 0 is 'S' (DOWN).
        ASL
        ORA input_scratch   ; [0000RLDU]
        STA input_scratch
        LDA #8              ; Select row 8
        STA $E810           ; PIA1:PA
        LDA $E812           ; PIA1:PB
        AND #$21            ; Bit 0 is L-Shift, bit 5 is R-Shift (use both for FIRE).
        CMP #$21
        JMP set_fire

        ; This is for the PET business keyboard.
scan_pet_business_keyb:
        LDA #4              ; Select row 4
        STA $E810           ; PIA1:PA
        LDA $E812           ; PIA1:PB
        ROR                 ; Shift bit 1 ('W') to bit 0.
        AND #$01            ; Check for 'W' (UP).
        STA input_scratch   ; [0000000U]
        LDA #3              ; Select row 3
        STA $E810           ; PIA1:PA
        LDA $E812           ; PIA1:PB
        AND #$03            ; Bit 0 is 'A' (LEFT), bit 1 is 'D' (RIGHT).
        ASL
        ASL
        ORA input_scratch   ; [0000RL0U]
        STA input_scratch
        LDA #2              ; Select row 2
        STA $E810           ; PIA1:PA
        LDA $E812           ; PIA1:PB
        AND #$02            ; Bit 1 is 'S' (DOWN).
        ORA input_scratch   ; [0000RLDU]
        STA input_scratch
        LDA #6              ; Select row 6
        STA $E810           ; PIA1:PA
        LDA $E812           ; PIA1:PB
        AND #$41            ; Bit 0 is L-Shift, bit 6 is R-Shift (use both for FIRE).
        CMP #$41

        ; This is for both normal and business keyboards.
set_fire:        
        BNE shift_pressed   ; Keep bit 4 of result set to 0 (FIRE pressed).
        LDA #$10            ; Unselect FIRE.
        ORA input_scratch
        STA input_scratch
shift_pressed:
        LDA input_scratch   ; [000FRLDU]

        
done_pet_keyboard:
        
.elif BUILD_B128
        ; B128 keyboard (6525 TPI).
        ; Use "WASD" for dirs and "SHIFT" for fire.
        ;
        LDA #$1F
        STA input_scratch   ; Reset input scratch mask to nothing pressed.
        ;
        ; Switch to Bank 15
        LDA #15
        STA $01
        ; Select column using PA ($DF00) and PB ($DF01).
        LDA #0
        STA $04
        LDA #$DF
        STA $05
        LDA #$FF
        LDY #0              ; Point to PA (col select).
        STA ($04),Y         ; PA=$FF
        ; Check "A" (LEFT).
        INY                 ; Point to PB (col select).
        LDA #$FD
        STA ($04),Y         ; PB=$FD (select kb connector pin 13).
        INY                 ; Point to PC (row input).
        LDA ($04),Y         ; Get PC.
        LSR
        ORA #$FB
        AND input_scratch
        STA input_scratch
        ; Check "W" (UP) and "S" (DOWN).
        DEY                 ; Point to PB (col select).
        LDA #$FB
        STA ($04),Y         ; PB=$FB (select kb connector pin 12).
        INY                 ; Point to PC (row input).
        LDA ($04),Y         ; Get PC.
        LSR
        LSR
        ORA #$FC
        AND input_scratch
        STA input_scratch
        ; Check "D" (RIGHT).
        DEY                 ; Point to PB (col select).
        LDA #$F7
        STA ($04),Y         ; PB=$F7 (select kb connector pin 11).
        INY                 ; Point to PC (row input).
        LDA ($04),Y         ; Get PC.
        ORA #$F7
        AND input_scratch
        STA input_scratch
        ; Check "SHIFT" (FIRE).
        DEY                 ; Point to PB (col select).
        LDA #$FE
        STA ($04),Y         ; PB=$FE (select kb connector pin 14).
        INY                 ; Point to PC (row input).
        LDA ($04),Y         ; Get PC.
        ORA #$EF
        AND input_scratch
        STA input_scratch   ; [000FRLDU] 

        ; Switch back to Bank 1
        LDX #1
        STX $01

.elif BUILD_ATARI
        ; Atari joystick input.
        LDA $D300           ; PIA:PORTA[3..0] is joy-1 directions [R,L,D,U]. Active low.
        AND #$0F
        LDX $D010           ; GTIA:TRIG0[0] is joy-1 trigger. Active low.
        BEQ +               ; We can do this because TRIG0[7..1] is always 0.
        ORA #$10
+

.elif BUILD_BEEB
        ; BBC Micro analog joystick input (uPD7002 chip).
        ; First, read fire button.
        LDX #$1F            ; Use X to store joy value.
        LDA $FE40
        AND #$10            ; Bit 4 is low if joy-1 fired.
        BNE +
        LDX #$0F            ; Fire pressed.
 +      ; Now check directions.
 
        LDA beeb_joy_dir_axis   ; Get current axis (bit 0) and waiting flag (bit 7).
        BMI adc_check       ; If bit 7 is set, check if result is ready.
        ; Else, init next axis read.
adc_init:
        AND #$01            ; Select channel: 0 = Joy-1 x-axis; 1 = Joy-1 y-axis.
        STA $FEC0           ; Write to data latch / AD start reg.
        ORA #$80            ; Remember to wait for the ADC (about 4ms for 8-bit).
        STA beeb_joy_dir_axis
        JMP done_joy_BEEB

adc_check:
        LDA $FEC0           ; Read ADC status register. Bit 7 is 0 when conversion completed.
        BMI done_joy_BEEB   ; Branch if conversion not yet completed.
        ; Conversion completed.
        LDA beeb_joy_dir_axis
        TAY                 ; Save axis to Y (bit 7 is also set).
        LDA $FEC1           ; Fetch ADC value [0..255].
        CPY #$80            ; Which axis ?
        BNE +
        STA beeb_joy_last_x
        BEQ chk_thresholds  ; Unconditional.
 +      STA beeb_joy_last_y
chk_thresholds:
        CMP #32             ; Dead-zone threshold low.
        BCS chk_hi          ; BGE
        ; Low detected.
        CPY #$80            ; Which axis ?
        BNE +
        ; RIGHT
        TXA
        AND #$F7
        TAX
        JMP switch_axis
+       ; DOWN
        TXA
        AND #$FD
        TAX
        JMP switch_axis        
        
chk_hi: CMP #256-32         ; Dead-zone threshold high.
        BCC switch_axis     ; BLT
        ; High detected.
        CPY #$80            ; Which axis ?
        BNE +
        ; LEFT
        TXA
        AND #$FB
        TAX
        JMP switch_axis
+       ; UP
        TXA
        AND #$FE
        TAX
        JMP switch_axis

switch_axis:
        ; Switch axis for next read.
        LDA beeb_joy_dir_axis
        EOR #$01
        STA beeb_joy_dir_axis
        JMP adc_init        ; Init next axis read.

done_joy_BEEB:
        ; Read keyboard.
        ; 'SHIFT'
        LDA #0
        STA $FE4F
        LDA $FE4F  ; N flag = pressed.
        BPL +
        TXA
        AND #$EF   ; Simulate fire with 'SHIFT'.
        TAX
+       ; 'RIGHT'
        LDA #121
        STA $FE4F
        LDA $FE4F  ; N flag = pressed.
        BPL +
        TXA
        AND #$F7
        TAX
+       ; 'LEFT'
        LDA #25
        STA $FE4F
        LDA $FE4F  ; N flag = pressed.
        BPL +
        TXA
        AND #$FB
        TAX
+       ; 'DOWN'
        LDA #41
        STA $FE4F
        LDA $FE4F  ; N flag = pressed.
        BPL +
        TXA
        AND #$FD
        TAX
+       ; 'UP'
        LDA #57
        STA $FE4F
        LDA $FE4F  ; N flag = pressed.
        BPL +
        TXA
        AND #$FE
        TAX
+
        ; ...

done_keyb_BEEB:
        TXA                 ; Move result to A.
        
.else
        ; Unsupported platform. No input.
        LDA #$1F
.endif
        AND #$1F
        CMP #$1F
        BNE yes_input
        ; No input.
        LDA #$01          ; Clear zero flag to signal no recalculation needed, and return.
        RTS
    
yes_input:
        TAX               ; Save joy input to X.
        ; Only process input at "human" time intervals.
.if BUILD_C64
TIME_MASK = $F0
        LDA $DC05         ; Get Timer A high byte.
.elif BUILD_C128
TIME_MASK = $F0
        LDA $DC07         ; Get Timer B high byte.
.elif BUILD_MEGA65
TIME_MASK = $80
        LDA $DC07         ; Get Timer B high byte.
.elif BUILD_X16
TIME_MASK = $FC
        LDA x16_frames    ; Use our own counter incremented in IRQ routine
.elif BUILD_TED
TIME_MASK = $F0
        LDA $FF03         ; Get TED Timer #1
.elif BUILD_VIC20
TIME_MASK = $F0
        LDA $9115         ; Get Timer #1
.elif BUILD_PET
TIME_MASK = $F0
        LDA $E845         ; Get Timer #1
.elif BUILD_B128
TIME_MASK = $F0
        LDA #$08          ; Get CIA2 TOD 10th of second ($DC08).
        STA $04
        LDA #$DC
        STA $05
        LDY #15
        STY $01
        LDY #0
        LDA ($04),Y
        ASL               ; Move 10th of second to upper nibble.
        ASL
        ASL
        ASL
        LDY #1
        STY $01
.elif BUILD_ATARI
TIME_MASK = $F0
        LDA frame_couter  ; Get 
.elif BUILD_BEEB
TIME_MASK = $F0
        LDA $FE45         ; Time 1 high byte.
.endif

        AND #TIME_MASK    ; Time mask.
        CMP prev_timer    ; Compare to last-input masked time.
        BNE process_input
        LDA #$01          ; Z clear: no recalculation
        RTS               ; Too soon.

process_input:
        ; We have some input.
        TAY				  ; Save masked time.
        ;INC COL_BORDER    ; Debug only.
        
        ; If any directions are pressed, then we have some action.
        TXA
        AND #$0F
        CMP #$0F
        BNE directions_pressed
        LDA #$01          ; Clear zero flag to signal no recalculation needed, and return.
        RTS


directions_pressed:
        STY prev_timer    ; Remember last-input masked time.
        TXA               ; Retrieve joy input from X.
        AND #$10
        BEQ fire          ; If bit 4 is 0, then fire is pressed.
        JMP no_fire

fire:
        ; Fire button pressed.
        ; Handle zoom and iters-change.
        ; Note: We have almost no checks for precision underflow.
        ;       Let's call underflow a "user error" :-)
chk_zoom_IN:
.if BUILD_VIC20
    INCX_ZOOM_STEP = 8
    INCY_ZOOM_STEP = 4
.elif BUILD_C64
    INCX_ZOOM_STEP = 8
    INCY_ZOOM_STEP = 8
.elif BUILD_MEGA65 | BUILD_X16
    INCX_ZOOM_STEP = 8
    INCY_ZOOM_STEP = 8
.else
    INCX_ZOOM_STEP = 4
    INCY_ZOOM_STEP = 4
.endif        
        TXA                 ; Retreive joy input from X.
        AND #$01            ; Up
        BNE chk_zoom_OUT
        
        ; ZOOM IN.
        ; X
        LDA incx_lr+1
        STA incx_lr_prev+1
        LDA incx_lr
        STA incx_lr_prev
        SEC
        SBC #INCX_ZOOM_STEP
        STA incx_lr
        BCS +
        ; Borrow.
        LDA incx_lr+1
        BEQ set_min_step    ; Negative step.
        DEC incx_lr+1
+       BNE +
        ; incx_lr+1 == 0. Enforce min zoom-in step.
        LDA incx_lr
        CMP #INCX_ZOOM_STEP
        BCC set_min_step    ; BLT
+
        ; Y
        LDA incy_lr+1
        STA incy_lr_prev+1
        LDA incy_lr
        STA incy_lr_prev
        SEC
        SBC #INCY_ZOOM_STEP
        STA incy_lr
        BCS +
        ; Borrow.
        LDA incy_lr+1
        BEQ set_min_step    ; Negative step.
        DEC incy_lr+1
+       BNE +
        ; incy_lr+1 == 0. Enforce min zoom-in step.
        LDA incy_lr
        CMP #INCY_ZOOM_STEP
        BCC set_min_step    ; BLT
+
        JMP zoomin_recenter

set_min_step:
        LDA #0
        STA incx_lr+1
        STA incy_lr+1
        LDA #INCX_ZOOM_STEP
        STA incx_lr
        LDA #INCY_ZOOM_STEP
        STA incy_lr

zoomin_recenter:       
        JSR recenter        ; This clobbers X.  
        LDA incx_lr
        JSR print_A_hex
        JMP end_input

chk_zoom_OUT:    
        TXA                 ; Retrieve input.
        AND #$02            ; Down
        BNE chk_iters_more
        
        ; ZOOM OUT
        LDA incx_lr+1
        STA incx_lr_prev+1
        LDA incx_lr
        STA incx_lr_prev
        CMP #241            ; Max zoom-out reached ?
        BCC +               ; No, increase step.
        JMP end_input       ; Yes. Do nothing.
        
+       CLC
        ADC #INCX_ZOOM_STEP
        STA incx_lr
        BCC +
        INC incx_lr+1
        CLC
+       LDA incy_lr+1
        STA incy_lr_prev+1
        LDA incy_lr
        STA incy_lr_prev
        ADC #INCY_ZOOM_STEP
        STA incy_lr
        BCC +
        INC incy_lr+1
+       JSR print_A_hex
        JSR recenter        ; This clobbers X.  
        JMP end_input
    
chk_iters_more:
        TXA                 ; Retrieve input.
        AND #$08            ; Right
        BNE chk_iters_less
        LDA max_iter
        CMP #255            ; Max 255 iters.
        BEQ end_zoomiters
        INC max_iter
        LDA max_iter
        JSR print_A_hex

chk_iters_less:
        TXA                 ; Retrieve input.
        AND #$04            ; Left
        BNE end_zoomiters
        DEC max_iter
        BNE +
        LDA #2              ; Min iters is 2.
        STA max_iter
+       LDA max_iter
        JSR print_A_hex

end_zoomiters:
        JMP end_input

no_fire: ;----- no fire button pressed
        ; Handle pan.
chk_pan_U:
        TXA                 ; Retrieve input from X.
        AND #$01            ; Up
        BNE chk_pan_D
        CLC
        LDA ay
        ADC incy
        STA ay
        LDA ay+1
        ADC incy+1
        STA ay+1      
chk_pan_D:
        TXA                 ; Retrieve input.
        AND #$02            ; Down
        BNE chk_pan_L
        SEC
        LDA ay
        SBC incy
        STA ay
        LDA ay+1
        SBC incy+1
        STA ay+1
chk_pan_L:
        TXA                 ; Retrieve input.
        AND #$04            ; Left
        BNE chk_pan_R
        SEC
        LDA ax
        SBC incx
        STA ax
        LDA ax+1
        SBC incx+1
        STA ax+1
chk_pan_R:
        TXA                 ; Retrieve input.
        AND #$08            ; Right
        BNE end_input
        CLC
        LDA ax
        ADC incx
        STA ax
        LDA ax+1
        ADC incx+1
        STA ax+1
  
    
end_input:
        ;JSR print_A_hex
        LDY #$10
ei_delay:
        LDX #$FF
-       DEX
        BNE -
        DEY
        BNE ei_delay
        ; Set zero flag to signal image must be recalculated.
        LDA #$00
        RTS

prev_timer:     .byte 0
input_scratch:  .byte 0

;===================================================================
; Recenter mandelbrot based on newly changed incx and incy.
; This will readjust ax and ay.
;
; Inputs:
;   prev_incx : Previous incx
;   prev_incy : Previous incy
;
; Outputs:
;   ax : New upper-left x coord bnased on current incx
;   ay : New upper-left y coord bnased on current incy

recenter:
        ; Calculate current complex plane width.
        LDA screenw
        STA x0
        LDA screenw+1
        STA x1
        LDA incx_lr
        STA y0
        LDA incx_lr+1
        STA y1
        JSR multiply_16bit_unsigned
        LDA z0
        STA pw_cur
        LDA z1
        STA pw_cur+1
        ; Calculate previous complex plane width.
        LDA incx_lr_prev
        STA y0
        LDA incx_lr_prev+1
        STA y1
        JSR multiply_16bit_unsigned
        LDA z0
        STA pw_prev
        LDA z1
        STA pw_prev+1
        
        ; Calculate current complex plane height.
        LDA screenh
        STA x0
        LDA screenh+1
        STA x1
        LDA incy_lr
        STA y0
        LDA incy_lr+1
        STA y1
        JSR multiply_16bit_unsigned
        LDA z0
        STA ph_cur
        LDA z1
        STA ph_cur+1
        ; Calculate previous complex plane height.
        LDA incy_lr_prev
        STA y0
        LDA incy_lr_prev+1
        STA y1
        JSR multiply_16bit_unsigned
        LDA z0
        STA ph_prev
        LDA z1
        STA ph_prev+1    
        
        ; Compute diff.
        SEC
        LDA pw_prev
        SBC pw_cur
        STA pw_diff
        LDA pw_prev+1
        SBC pw_cur+1
        STA pw_diff+1
        SEC
        LDA ph_prev
        SBC ph_cur
        STA ph_diff
        LDA ph_prev+1
        SBC ph_cur+1
        STA ph_diff+1
        ; Divide diff by two.
        CMP #$80        ; Set carry if negative.
        ROR pw_diff+1
        ROR pw_diff
        CMP #$80        ; Set carry if negative.
        ROR ph_diff+1
        ROR ph_diff
        ; Add halved diff to ax.
        CLC
        LDA ax
        ADC pw_diff
        AND #$F8
        STA ax
        LDA ax+1
        ADC pw_diff+1
        STA ax+1
        ; Sub halved diff from ay (pixel vs plane coords are opposite on y-axis).
        SEC
        LDA ay
        SBC ph_diff
        AND #$F8
        STA ay
        LDA ay+1
        SBC ph_diff+1
        STA ay+1
    
        RTS

incx_lr_prev: .word 0
incy_lr_prev: .word 0
pw_cur:       .word 0
ph_cur:       .word 0
pw_prev:      .word 0
ph_prev:      .word 0
pw_diff:      .word 0
ph_diff:      .word 0


;===========================================================
; Print A as a hex number on the upper-left corner of the screen.
; NOTE: Registers are preserved.

print_A_hex:
        PHA        ; Save A.
        PHA        ; Save A.
        
        LSR
        LSR
        LSR
        LSR
        CMP #$0A
        BCS pA_alpha_0
        ; Not alpha, i.e. [0..9]
        ADC #$30 + 9
pA_alpha_0:    
        SEC
        SBC #9
        STA nibble_char_h

nxt_nibble:
        PLA        ; Restore A.
        AND #$0F
        CMP #$0A
        BCS pA_alpha_1
        ; Not alpha, i.e. [0..9]
        ADC #$30 + 9
pA_alpha_1:    
        SEC
        SBC #9
        STA nibble_char_l

.if BUILD_B128
        TYA
        PHA         ; Save Y.
        LDA $01
        PHA         ; Remember bank.
        LDA $04
        PHA         ; Remember $04
        LDA $05
        PHA         ; Remember $05
        ; Switch to bank 15
        LDA #15
        STA $01
        LDA #$00
        STA $04
        LDA #$D0
        STA $05
        LDA nibble_char_h
        LDY #0
        STA ($04),Y
        LDA nibble_char_l
        INY
        STA ($04),Y
        PLA         ; Retrieve $05.
        STA $05
        PLA         ; Retrieve $04.
        STA $04
        PLA         ; Retrieve previous bank.
        STA $01
        PLA         ; Restore Y.
        TAY

.elif BUILD_X16

        LDA #<SCR_RAM
        STA VERA_ADDRx_L
        LDA #>SCR_RAM
        STA VERA_ADDRx_M
        LDA #SCR_RAM/65536
        ORA #$10            ; Auto-inc by 1.
        STA VERA_ADDRx_H
        LDY #1              ; Color 1.
        LDA nibble_char_h
        STA VERA_DATA0
        STY VERA_DATA0
        LDA nibble_char_l
        STA VERA_DATA0
        STY VERA_DATA0

.else        

        ; Output.
        LDA nibble_char_h
        STA SCR_RAM
        LDA nibble_char_l
        STA SCR_RAM+1
    .if COL_RAM
        ; Set color.
        .if BUILD_TED        
        LDA #$61   ; Light gray (use also high nibble for TED machines).
        .elif BUILD_MEGA65
        LDA #$08   ; Palette entry 8 (should be visible).
        .elif BUILD_C64
        ; For Kawari pick "most white" color from palette (color 10).
        LDA mode
        AND #MODE_KAWARI
        BEQ +
        LDA #9      ; Will be increased to 10.
+       CLC
        ADC #1      ; Color 1 for normal VIC-II.
        .else
        LDA #$01    ; White.
        .endif
        STA COL_RAM
        STA COL_RAM+1
    .endif
.endif
;+ 
        ;CMP #MODE_VDC
        ;BNE +
        ;; Output.
        ;TXA
        ;PHA
        ;LDX #$12          ; VDC mem addr HI
        ;LDA #$00
        ;JSR vdc_reg_write
        ;INX               ; VDC mem addr LO
        ;JSR vdc_reg_write
        ;LDX #$1F          ; VDC data
        ;LDA nibble_char_h
        ;JSR vdc_reg_write
        ;LDA nibble_char_l
        ;JSR vdc_reg_write
        ;; Set color.
        ;LDX #$12          ; VDC mem addr HI
        ;LDA #$10
        ;JSR vdc_reg_write
        ;INX               ; VDC mem addr LO
        ;LDA #$00
        ;JSR vdc_reg_write
        ;LDX #$1F          ; VDC data
        ;LDA #$1F          ; White.
        ;JSR vdc_reg_write
        ;PLA
        ;TAX
        ;JMP end_pAh
;+
end_pAh:    
        PLA        ; Restore A.
        RTS

nibble_char_h: .byte 0
nibble_char_l: .byte 0


.if BUILD_X16
;=============================================================
; Commander X16 IRQ routine.
x16_irq:
        INC x16_frames
    ;JMP (x16_sysirq)
        ; X16 uses SNES joysticks.
        PHA
        PHX
        PHY
    ;LDA #$0F
    ;STA x16_joy
    ;JMP end_x16_irq
        ; We use X16 KERNAL to to read the joystick, and translate to C64 format.
        LDA #$FF            ; Default to no action (SNES format).
        STA x16_joy

        JSR $FF53           ; Call ROM joystick_scan.
        LDA #0              ; Start with ID=0, i.e. virtual joystick (keyboard).
        JSR $FF56           ; Call ROM joystick_get.
        ; Now we have (active low):
        ;   A = Lower SNES bits[7..0] = A,B,Sel,Start,U,D,L,R (or NES = B,Y,Sel,Start,U,D,L,R).
        ;   X = Upper SNES bits[7..0] = A,X,SL,SR,1,1,1,1
        ;   Y = Joy is present: $00=YES, $FF=NO
        ;
        ; Merge virtual and physical joystick states.
        CPY #$00
        BNE +               ; Joystick not present.
        STA x16_joy
+       LDA #1              ; First physical joystick.
        JSR $FF56           ; Call ROM joystick_get.
        CPY #$00
        BEQ +               ; Joystick present.
        LDA #$FF            ; Ignore disconnected joystick.
+       AND x16_joy         ; Merge both joystick states.

        ; A = B,Y,Sel,Start,U,D,L,R (active low).
        CMP #$FF
        BNE +               ; Any button/direction pressed?
        LDA #$1F            ; C64 idle state.
        BRA x16_store_joy   ; Skip conversion.

        ; Convert to C64 format.
+       STZ x16_joy
        LSR                 ; A = 0bbbbUDL, C = R
        ROL x16_joy         ; x16_joy = 0000000R
        LSR                 ; A = 00bbbbUD, C = L
        ROL x16_joy         ; x16_joy = 000000RL
        LSR                 ; A = 000bbbbU, C = D
        ROL x16_joy         ; x16_joy = 00000RLD
        LSR                 ; A = 0000bbbb, C = U
        ROL x16_joy         ; x16_joy = 0000RLDU
        EOR #$0F            ; Convert fire buttons to active high.
        BNE x16_fire        ; Any fire button pressed?
        LDA x16_joy
        ORA #$10            ; Fire NOT pressed.
x16_store_joy:
        STA x16_joy
x16_fire:
        ; Now x16_joy = 000FRLDU (C64 format).

end_x16_irq:
        PLY
        PLX
        PLA
        JMP (x16_sysirq)

x16_sysirq:  .word $0000
x16_joy:     .byte $1F       ; Joystick input in C64 format.
x16_frames:  .byte $00
.endif



;=============================================================
; Description: Signed Q4.10 fixed-point squares table.
; This is a 32KB table containing 16384 Q4.10 numbers (two bytes each).
; Only positive Q4.10 with even lowest bit are present.
; Table starts at SQR_TAB (page boundary) and takes 32KB.

SQR_TAB = $5000 ; Ends at $cfff

init_squares_q4_10:
        LDA #<SQR_TAB
        STA squares     ; Use a page 0 address.
        LDA #>SQR_TAB
        STA squares+1
        LDY #$00        ; Used for indirect indexed.
        STY x0          ; Start from 0.
        STY x1
        STY y0
        STY y1

-       JSR multiply_Q5_11_signed
        ; Result is in [z1..z2].
        LDA z1
        LDY #$00
        STA (squares),Y
        INC squares
        LDA z2
        STA (squares),Y
        INC squares
        BNE +
        INC squares+1
+       INC x0      ; Skip odd numbers.
        INC x0
        INC y0
        INC y0
        BNE -
        INC x1
        INC y1
        LDA x1
        CMP #$80    ; Last entry is for number $7FFF.
        BNE -

squares_tab_complete:
        RTS

;===========================================================
; Description: Get the square of the given signed Q5.11 number using the signed Q4.10 squares table.
; NOTE: The square will be an approximation if the last bit is odd.
;
; Input: Q5.11 signed value in x0,x1
;
; Output: Approximated Q5.11 signed squared value in z1,z2

square_Q5_11:
        ; Check if negative.
        LDA x1
        BPL not_neg
        
        ; Convert to positive (exact).
        SEC
        LDA #$00
        SBC x0
        AND #$FE            ; Make even.
        STA squares
        LDA #$00
        SBC x1
        STA squares+1
        BPL fetch_square   ; Always positive (i.e. branch always).

not_neg:
        LDA x0
        AND #$FE            ; Make even.
        STA squares
        LDA x1
        STA squares+1

fetch_square:        
        ; Fetch from table.
        CLC
        LDA squares+1

square_table_offset:
        ADC #>SQR_TAB       ; Table offset
        STA squares+1
        LDY #$00
        LDA (squares),Y
        STA z1
        INY
        LDA (squares),Y
        STA z2
        RTS

;==============================================================
; Description: Signed Q5.11 fixed-point multiplication with signed Q5.11 result.
; This uses the multiply_16bit_unsigned routine.
;
; Revision history [authors in square brackets]:
; 2024-11-07: First simple test loop. [DDT]
; 2025-02-13: Changed to Q5.11 [DDT]
;
; Input: Q5.11 signed value in x0,x1
;        Q5.11 signed value in y0,y1
;
; Output: Q5.11 signed value z1,z2
;
; Clobbered: X, A, C
multiply_Q5_11_signed:
            
        ; Step 1: signed multiply
        JSR multiply_16bit_signed
        ; Result is in z1,z2.
        
        ; Perform fixed point adjustment.
        ; We need to shift it right 11 bits, so just ignore z0 and shift right thrice the 24 bit value in z1,z2,z3.
        LDA z3
        CMP #$80        ; Set carry if result is negative.
        ROR z3
        ROR z2
        ROR z1
        
        CMP #$80        ; Set carry if result is negative.
        ROR z3
        ROR z2
        ROR z1

        CMP #$80        ; Set carry if result is negative.
        ROR z3
        ROR z2
        ROR z1
        
        RTS

buf_tile_size:  .byte 0      ; 0 means screen size or none (depending on mode).

enable_buf_it:  .byte 1

; Tile iterations buffers (lo-res and hi-res).
.if BUILD_C64
buf_iters_lr = $E000
buf_iters_hr = $E800
.if (buf_iters_lr & $FF) != (COPROC_LR_BUF & $FF) || (buf_iters_hr & $FF) != (COPROC_HR_BUF & $FF)
        .error "Kawari coprocessor buffer patches assume identical low bytes."
.endif
.elif BUILD_C128
buf_iters_lr = $E000
buf_iters_hr = $F000
.elif BUILD_MEGA65
buf_iters_lr = $F000
buf_iters_hr = $F800
.elif BUILD_X16
buf_iters_lr = $A000
buf_iters_hr = $A800
.elif BUILD_TED
buf_iters_lr = $E000
buf_iters_hr = $E800
.elif BUILD_VIC20
buf_iters_lr = $2000
buf_iters_hr = $2800
.elif BUILD_PET
buf_iters_lr = $1C00            ; Is that ok ?
buf_iters_hr = $1C00            ; Is that ok ?
.elif BUILD_B128
buf_iters_lr = $E000
buf_iters_hr = $F000
.elif BUILD_ATARI
buf_iters_lr = $E000
buf_iters_hr = $E800
.elif BUILD_BEEB
buf_iters_lr = $1000
buf_iters_hr = $1800
.elif BUILD_APPLE2
buf_iters_lr = $5000
buf_iters_hr = $5800
.endif


; ---------------- Signed 16x16=32 bits ----------------
; Revision history [authors in square brackets]:
;   2024-11-07: Original smult12 code taken from:
;    https://github.com/TobyLobster/multiply_test
;   2024-11-07: Adapted to TASS and Commodore 64. [DDT];
;
; smult12.a
; from smult3, but tweaked to use mult86 as a base
;
; 16 bit x 16 bit signed multiplication, 32 bit result
; Average cycles: 234.57
; 2210 bytes (including init routine)

; pointers to tables of squares
.if BUILD_X16
; On X16, we need the KERNAL to do stuff, so use a safe ZP range (reusing the BASIC range $D4-$FF is ok).
p_sqr_lo1    = $d4   ; 2 bytes
p_sqr_hi1    = $d6   ; 2 bytes
p_neg_sqr_lo = $d8   ; 2 bytes
p_neg_sqr_hi = $da   ; 2 bytes
p_sqr_lo2    = $de   ; 2 bytes
p_sqr_hi2    = $e0   ; 2 bytes
.else
p_sqr_lo1    = $8b   ; 2 bytes
p_sqr_hi1    = $8d   ; 2 bytes
p_neg_sqr_lo = $8f   ; 2 bytes
p_neg_sqr_hi = $91   ; 2 bytes
p_sqr_lo2    = $93   ; 2 bytes
p_sqr_hi2    = $95   ; 2 bytes
.endif

; the inputs and outputs
x0  = p_sqr_lo1      ; multiplier, 2 bytes
x1  = p_sqr_lo2      ; [WARNING: note non-consecutive bytes!]
y0  = $04            ; multiplicand, 2 bytes
y1  = $05
z0  = $06            ; product, 4 bytes
z1  = $07            ;
z2  = $08            ;
z3  = $09            ;



;========================== MULTIPLICATION TABLES ==========================
; Must be aligned to page boundary.
;
.if BUILD_C64
    MULT_TAB_ADDR = $4700
.elif BUILD_C128
    MULT_TAB_ADDR = $4700
.elif BUILD_MEGA65
    MULT_TAB_ADDR = $4700
.elif BUILD_X16
    MULT_TAB_ADDR = $1000   
.elif BUILD_TED
    MULT_TAB_ADDR = $4700
.elif BUILD_VIC20
    MULT_TAB_ADDR = $3700
.elif BUILD_PET
    MULT_TAB_ADDR = $800
.elif BUILD_B128
    MULT_TAB_ADDR = $2800
.elif BUILD_ATARI
    MULT_TAB_ADDR = $4700
.elif BUILD_BEEB
    MULT_TAB_ADDR = $2700
.elif BUILD_APPLE2
    MULT_TAB_ADDR = $4700    
.endif

; First, check that code assembled didn't go past MULT_TAB_ADDR.
.if (Mandelbrot < MULT_TAB_ADDR) && (* > MULT_TAB_ADDR)
    .error "Assembled code overrun over mult tab."
.endif

; Note - the last byte of each table is never referenced, as a+b<=510
        * = mult_tab_addr
sqrlo:
    .for i := 0, i < 511, i += 1
        .byte <((i*i)/4)
    .endfor

        * = mult_tab_addr + $200
sqrhi:
    .for i := 0, i < 511, i += 1
        .byte >((i*i)/4)
    .endfor

        * = mult_tab_addr + $400
negsqrlo:
    .for i := 0, i < 511, i += 1
        .byte <(((255-i)*(255-i))/4)
    .endfor

        * = mult_tab_addr + $600
negsqrhi:
    .for i := 0, i < 511, i += 1
        .byte >(((255-i)*(255-i))/4)
    .endfor

    
; Description: Signed 16-bit multiplication with signed 32-bit result.
;
; Input: 16-bit signed value in x0,x1
;        16-bit signed value in y0,y1
;
; Output: 32-bit signed value in z0,z1,z2,z3
;
; Clobbered: X, A, C
multiply_16bit_signed:
        ; TODO: Move all hw mult implementations here.
.if BUILD_X16
        ; Use VERA hardware mult.

        ; Save VERA ADDR context.
        LDA VERA_ADDRx_L
        PHA
        LDA VERA_ADDRx_M
        PHA
        LDA VERA_ADDRx_H
        PHA
        
        LDA #(6<<1)
        STA VERA_CTRL                   ; DCSEL=6
        
        LDA x0
        STA $9F29       ; OP_1_LO
        LDA x1
        STA $9F2A       ; OP_1_HI
        LDA y0
        STA $9F2B       ; OP_2_LO
        LDA y1
        STA $9F2C       ; OP_2_HI
        
        LDA #(2<<1)
        STA VERA_CTRL                   ; DCSEL=2
        LDA #%01000000                  ; Cache Write Enable
        STA VERA_FX_CTRL        
        
        STZ VERA_ADDRx_L                ; VRAM result address = $10000 (scratch)
        STZ VERA_ADDRx_M
        LDA #$11                        ; Autoinc = 1 for the write trigger (discarding MULTOUT_LL).
        STA VERA_ADDRx_H
        
        STZ VERA_DATA0                  ; Trigger multiply (writes 4-byte result to VRAM), and skip MULTOUT_LL.
        
        STZ VERA_FX_CTRL                ; Cache Write Disable
        
        ; Result is immediately available.
        ;LDA VERA_DATA0       ; MULTOUT_LL (discard)
        LDA VERA_DATA0       ; MULTOUT_LH
        STA z1
        LDA VERA_DATA0       ; MULTOUT_HL
        STA z2
        LDA VERA_DATA0       ; MULTOUT_HH
        STA z3

        STZ VERA_CTRL           ; DCSEL=0

        ; Restore VERA ADDR context.
        PLA
        STA VERA_ADDRx_H
        PLA
        STA VERA_ADDRx_M
        PLA
        STA VERA_ADDRx_L

        RTS
.endif
   
        ; Step 1: unsigned multiply
        jsr multiply_16bit_unsigned
    
        ; Step 2: Apply sign (See C=Hacking16 for details).
        bit x1
        bpl x1_pos
        sec
        ;    lda z2
        sbc y0
        sta z2
        lda z3
        sbc y1
        sta z3
x1_pos:
        bit y1
        bpl y1_pos
        sec
        lda z2
        sbc x0
        sta z2
        lda z3
        sbc x1
        sta z3
y1_pos:
        rts


; mult86.a
; from 6502.org, by Repose: http://forum.6502.org/viewtopic.php?p=106519#p106519
;
; 16 bit x 16 bit unsigned multiply, 32 bit result
; Average cycles: 193.07 (including z1 and z2 results being saved to memory locations)

; How to use:
; call jsr init, before first use
; put numbers in (x0,x1) and (y0,y1) and result is (z3, z2 (also A), z1 (also Y), z0)

; Diagram of the additions
;                 y1    y0
;              x  x1    x0
;                 --------
;              x0y0h x0y0l
; +      x0y1h x0y1l
; +      x1y0h x1y0l
; +x1y1h x1y1l
; ------------------------
;     z3    z2    z1    z0

multiply_16bit_unsigned:
    ; set multiplier as x1
    lda x1
    sta p_sqr_hi1
    eor #$ff
    sta p_neg_sqr_lo
    sta p_neg_sqr_hi

    ; set multiplicand as y0
    ldy y0

    ; x1y0l =  low(x1*y0)
    ; x1y0h = high(x1*y0)
    sec
    lda (p_sqr_lo2),y
    sbc (p_neg_sqr_lo),y
    sta x1y0l+1
    lda (p_sqr_hi1), y
    sbc (p_neg_sqr_hi),y
    sta x1y0h+1

    ; set multiplicand as y1
    ldy y1

    ; x1y1l =  low(x1*y1)
    ; z3    = high(x1*y1)
    lda (p_sqr_lo2),y
    sbc (p_neg_sqr_lo),y
    sta x1y1l+1
    lda (p_sqr_hi1),y
    sbc (p_neg_sqr_hi),y
    sta z3

    ; set multiplier as x0
    lda x0
    sta p_sqr_hi2
    eor #$ff
    sta p_neg_sqr_lo
    sta p_neg_sqr_hi

    ; x0y1l =  low(x0*y1)
    ; X     = high(x0*y1)
    lda (p_sqr_lo1),y
    sbc (p_neg_sqr_lo),y
    sta x0y1l+1
    lda (p_sqr_hi2),y
    sbc (p_neg_sqr_hi),y
    tax

    ; set multiplicand as y0
    ldy y0

    ; z0    =  low(x0*y0)
    ; A     = high(x0*y0)
    lda (p_sqr_lo1),y
    sbc (p_neg_sqr_lo),y
    sta z0
    lda (p_sqr_hi2),y
    sbc (p_neg_sqr_hi),y

    clc
do_adds:
    ; add the first two numbers of column 1
x0y1l:
    adc #0      ; x0y0h + x0y1l
    tay

    ; continue to first two numbers of column 2
    txa
x1y0h:
    adc #0      ; x0y1h + x1y0h
    tax         ; X=z2 so far
    bcc +
    inc z3      ; column 3
    clc

    ; add last number of column 1
+
    tya
x1y0l:
    adc #0      ; + x1y0l
    tay         ; Y=z1

    ; add last number of column 2
    txa
x1y1l:
    adc #0      ; + x1y1l
    bcc fin     ; A=z2
    inc z3      ; column 3
fin:
    sta z2      ; Added: save middle byte results from registers A,Y
    sty z1      ;
    rts

; Once only initialization
; (TODO: this could set up the pointer values in a loop to save memory
; it could also generate the square tables in code rather than load them)
mulu_init:
    lda #>sqrlo
    sta p_sqr_lo2+1
    sta p_sqr_lo1+1

    lda #>sqrhi
    sta p_sqr_hi1+1
    sta p_sqr_hi2+1

    lda #>negsqrlo
    sta p_neg_sqr_lo+1

    lda #>negsqrhi
    sta p_neg_sqr_hi+1
    rts


.if * > SQR_TAB
    .error "Assembled post-table code overrun over square tab."
.endif
    
END_ADDRESS:        ; THIS IS THE FINAL ADDRESS OF THE EXECUTABLE PROGRAM.

; BEGIN: APPLE II+ -----------------
.if BUILD_APPLE2
                EXE_SIZE_BYTES  = (END_ADDRESS - LOAD_ADDRESS + 4) ; Executable file size in bytes.
                EXE_SIZE_BLOCKS = (EXE_SIZE_BYTES+255)/256         ; Executable file size in blocks.

        ; A standard Apple DOS 3.3 has a structure called a Volume Table of Contents (VTOC) stored at track $11, sector $0.
        
.fill $11000-END_ADDRESS    ;* = $11000 ; Track 11, sector 0.


                ; Offset    | Description
                ;-----------|----------------
.fill $01,0     ;$00        | Not used
.byte $11       ;$01        | Track number of first catalog sector
.byte $01       ;$02        | Sector number of first catalog sector
.byte $03       ;$03        | Release number of DOS used to INIT this disk
.fill $02,0     ;$04-$05    | Not used
.byte $FE       ;$06        | Diskette volume number (1-254)
.fill $20,0     ;$07-$26    | Not used
.byte $7A       ;$27        | Maximum number of track/sector pairs which will fit in one file track/sector list sector (122=$7A for 256 byte sectors)
.fill $08,0     ;$28-$2F    | Not used
.byte $12       ;$30        | Last track where sectors were allocated
.byte $01       ;$31        | Direction of track allocation (+1 or -1)
.fill $02,0     ;$32-$33    | Not used
.byte $23       ;$34        | Number of tracks per diskette (normally 35)
.byte $10       ;$35        | Number of sectors per track (13 or 16)  
.byte $00,$01   ;$36-$37    | Number of bytes per sector (LO/HI format)
.fill $C8,0     ;$38-$3B    | Bit map of free sectors in track 0
                ;...        | 
                ;$CO-$C3    | Bit map of free sectors in track 34
                ;$C4-$FF    | Bit maps for additional tracks if there are more than 35 tracks per diskette
        
        ; Catalog (we put the catalog in the sector after VTOC).
        ; The catalog consists of a 35 byte "File Descriptive Entry" for each file on the disk.
        ; The catalog is a chain of sectors, the location of the first Catalog sector is found by looking in the VTOC.
        ;* = $11100 ; Track 11, sector 1.

                ; Offset    | Description
                ;-----------|----------------
.fill $01,0     ;$00        | Not Used.
.byte $00       ;$01        | Track number of next catalog sector.
.byte $00       ;$02        | Sector number of next catalog sector.
.fill $08,0     ;$03-0A     | Not used.

                ;$0B-2D     | First file descriptive entry (the "HELLO" BASIC program).
                    ; File Descriptive Entry:
                    ; Offset    | Description
                    ;-----------|----------------
.byte $11           ;$00    Track of first track/sector list sector.
                    ;       If this is a deleted file this contains $FF and the original track number is copied to the last byte of the file name (BYTE 20)
                    ;       If this byte contains a 00, the entry is assumed to never have been used and is available for use.
                    ;       This means track 0 can never be used for data even if the DOS image is 'wiped' from the disk.
.byte $02           ;$01    Sector of first track/sector list sector 
.byte $02           ;$02    File type and flags:
                    ;       $80+file type: FLAG - file is locked
                    ;       $00 - TEXT file
                    ;       $01 - INTEGER BASIC file
                    ;       $02 - APPLESOFT BASIC file
                    ;       $04 - BINARY file
                    ;       $08 - S type file
                    ;       $10 - RELOCATABLE object module file
                    ;       $20 - a type file
                    ;       $40 - b type file
                    ;$03-20 File Name (30 characters).
.byte $C8,$C5,$CC,$CC,$CF,$A0,$A0,$A0,$A0,$A0,$A0,$A0,$A0,$A0,$A0,$A0,$A0,$A0,$A0,$A0,$A0,$A0,$A0,$A0,$A0,$A0,$A0,$A0,$A0,$A0 ; "HELLO"
.word $0002         ;$21-22 Length of file in sectors (LO/HI format)

                ;$2E-50     | Second file descriptive entry (the "MANDELBR8" executable program).
                    ; File Descriptive Entry:
                    ; Offset    | Description
                    ;-----------|----------------
.byte $11           ;$00    Track of first track/sector list sector.
                    ;       If this is a deleted file this contains $FF and the original track number is copied to the last byte of the file name (BYTE 20)
                    ;       If this byte contains a 00, the entry is assumed to never have been used and is available for use.
                    ;       This means track 0 can never be used for data even if the DOS image is 'wiped' from the disk.
.byte $04           ;$01    Sector of first track/sector list sector 
.byte $04           ;$02    File type and flags:
                    ;       $80+file type: FLAG - file is locked
                    ;       $00 - TEXT file
                    ;       $01 - INTEGER BASIC file
                    ;       $02 - APPLESOFT BASIC file
                    ;       $04 - BINARY file
                    ;       $08 - S type file
                    ;       $10 - RELOCATABLE object module file
                    ;       $20 - a type file
                    ;       $40 - b type file
                    ;$03-20 File Name (30 characters).                
.byte $CD,$C1,$CE,$C4,$C5,$CC,$C2,$D2,$B8,$A0,$A0,$A0,$A0,$A0,$A0,$A0,$A0,$A0,$A0,$A0,$A0,$A0,$A0,$A0,$A0,$A0,$A0,$A0,$A0,$A0 ; "MANDELBR8"
.word EXE_SIZE_BLOCKS ;$21-22 Length of file in sectors (LO/HI format)

.fill $23,0     ;$51-73     | Third file descriptive entry

.fill $23,0     ;$74-96     | Fourth file descriptive entry

.fill $23,0     ;$97-B9     | Fifth file descriptive entry

.fill $23,0     ;$BA-DC     | Sixth file descriptive entry

.fill $23,0     ;$DD-FF     | Seventh file descriptive entry        

                ;* = $11200 ; Track 11, sector 2.
                ; Track Sector List Format (for the "HELLO" BASIC program).
                ; Offset    | Description
                ;-----------|----------------                
.fill $01,0     ;$00        | Not used
.byte $00       ;$01        | Track number of next T/S list if one is needed or zero if no more t/s list
.byte $00       ;$02        | Sector number of next T/S list (if one is present)
.fill $02,0     ;$03-04     | Not used
.byte $00,$00   ;$05-06     | Sector offset in file of the first sector described by this list
.fill $05,0     ;$07-0B     | Not used
.byte $11,$03   ;$0C-0D     | Track and sector of first data sector or zeros
.fill 121*2,0   ;$0E-FF     | Up to 121 more track and sector pairs
                
                ; The "HELLO" BASIC loader.
                ;    10 PRINT CHR$(4);"BRUN MANDELBR8"
                ;* = $11300 ; Track 11, sector 3.
.byte $1F,$00,$1D,$08,$0A,$00,$BA,$E7,$28,$34,$29,$3B,$22,$42,$52,$55,$4E,$20,$20,$4D,$41,$4E,$44,$45,$4C,$42,$52,$38,$22,$00,$00,$00,$0A,$FF
.fill 256-34, 0        

                ;* = $11400 ; Track 11, sector 4.
                ; Track Sector List Format (for the "MANDELBR8" executable program).
                ; Offset    | Description
                ;-----------|----------------                
.fill $01,0     ;$00        | Not used
.byte $00       ;$01        | Track number of next T/S list if one is needed or zero if no more t/s list
.byte $00       ;$02        | Sector number of next T/S list (if one is present)
.fill $02,0     ;$03-04     | Not used
.byte $00,$00   ;$05-06     | Sector offset in file of the first sector described by this list
.fill $05,0     ;$07-0B     | Not used
                ;$0C-FF     | Up to 122 track and sector pairs, each pair takes two bytes.
; File starts at track 1, sector 0. Each track has 16 sectors. 
.for b := 0, b < EXE_SIZE_BLOCKS, b += 1
.byte 1 + (b>>4)  ; Track.
.byte b & $0F     ; Sector.
.endfor
.if b >= 122
    .error "TS list block saturated."
.endif
; Pad to 256.
.for , b < 122, b += 1
.byte 0         ; Track.
.byte 0         ; Sector.
.endfor


                ;* = $11500
                ; Fill the rest of the DSK image with zeros for a total size of $23000 bytes.
.fill $23000-$11500,0

.endif
; END: APPLE II+ -----------------
