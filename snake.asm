; Snake for original CHIP-8. W/A/S/D steer; any fresh key restarts.
; A 16x8 grid uses 4x4 screen pixels per cell.
; Pack a position as YYYYXXXX: cell 0x36 means X=6, Y=3.
;
; Register map:
; V0/V1 = memory/input scratch
; V2 = head cell; V3 = last movement direction; V4 = queued direction
; Directions: 0 right, 1 down, 2 left, 3 up.
; V5 = length; V6 = tail index; V7 = food cell; V8 = old tail cell
; V9 = new head's array index; VA = growing flag
; VB = scratch; VC/VD = screen pixel X/Y; VE = 0 playing, 1 dead, 2 won
; VF is the CPU's flag register: never keep game state there.
;
; body[] is a 128-byte circular queue, starting at tail index V6.
; occupied[cell] is 0 or 1, allowing constant-time collision/food checks.
;
; Labels name addresses, not scopes: execution falls through unless an
; instruction jumps, calls, returns, or skips. Blank lines only group steps.

; Initialization: reset the board and game state, then enter game_loop.
start:
    CLS

    ; Clear occupancy. Original CHIP-8 increments I after LD [I], V0.
    LD I, occupied
    LD V0, 0
    LD V1, 128

    ; Inner loop: write zero, then count down until all 128 cells are clear.
clear_occupied:
    LD [I], V0
    ADD V1, 255
    SE V1, 0
    JP clear_occupied

    ; Initial body is (4,3), (5,3), (6,3), with the head at (6,3).
    LD V0, 0x34
    LD V1, 0x35
    LD V2, 0x36
    LD I, body
    LD [I], V2

    ; Start moving right, with three segments and the tail at array index zero.
    LD V3, 0
    LD V4, 0
    LD V5, 3
    LD V6, 0
    LD VE, 0

    ; Mark the three adjacent starting cells occupied; each store advances I.
    LD I, occupied
    LD VB, 0x34
    ADD I, VB
    LD V0, 1
    LD [I], V0
    LD [I], V0
    LD [I], V0

    ; Draw the initial body and food.
    LD I, block
    LD V0, 0x34
    CALL draw_cell
    LD V0, 0x35
    CALL draw_cell
    LD V0, 0x36
    CALL draw_cell
    CALL place_food

    LD V0, 8
    LD DT, V0

; Main loop: keep polling input while waiting for the next movement tick.
game_loop:
    CALL read_keys

    LD V0, DT
    SE V0, 0
    JP game_loop

    ; Eight 60 Hz ticks per move. Start the timer before doing the work.
    LD V0, 8
    LD DT, V0

    ; Commit the queued direction and perform one move.
    LD V3, V4
    CALL move_snake

    SE VE, 0
    JP game_finished
    JP game_loop

; Input subroutines: update V4, preserving the last movement direction V3.
read_keys:
    ; Compare against the LAST movement direction, not the queued direction.
    ; This prevents two quick turns from becoming a reversal in one move.
    LD V1, 5                 ; W: up
    SKNP V1
    CALL turn_up

    LD V1, 7                 ; A: left
    SKNP V1
    CALL turn_left

    LD V1, 8                 ; S: down
    SKNP V1
    CALL turn_down

    LD V1, 9                 ; D: right
    SKNP V1
    CALL turn_right
    RET

turn_up:
    SE V3, 1
    LD V4, 3
    RET

turn_left:
    SE V3, 0
    LD V4, 2
    RET

turn_down:
    SE V3, 3
    LD V4, 1
    RET

turn_right:
    SE V3, 2
    LD V4, 0
    RET

; Movement subroutine. The check_/commit_/remove_/add_ labels below are
; branches within this routine; they share its eventual RET.
move_snake:
    ; Read the old tail position. Only V0 is loaded from memory.
    LD I, body
    ADD I, V6
    LD V0, [I]
    LD V8, V0

    SE V3, 0
    JP check_down

    ; Moving right: X must not already be 15.
    LD VB, V2
    LD V0, 15
    AND VB, V0
    SNE VB, 15
    JP died
    ADD V2, 1
    JP check_cell

check_down:
    SE V3, 1
    JP check_left

    ; Moving down: Y must not already be 7 (high nibble 0x70).
    LD VB, V2
    LD V0, 0x70
    AND VB, V0
    SNE VB, 0x70
    JP died
    ADD V2, 16
    JP check_cell

check_left:
    SE V3, 2
    JP moving_up

    ; Moving left: X must not already be zero.
    LD VB, V2
    LD V0, 15
    AND VB, V0
    SNE VB, 0
    JP died
    ADD V2, 255
    JP check_cell

moving_up:
    ; Moving up: Y must not already be zero.
    LD VB, V2
    LD V0, 0x70
    AND VB, V0
    SNE VB, 0
    JP died
    ADD V2, 240

check_cell:
    ; Record whether the proposed head reaches food.
    LD VA, 0
    SNE V2, V7
    LD VA, 1

    ; Check the proposed cell before changing body memory or pixels.
    LD I, occupied
    ADD I, V2
    LD V0, [I]
    SE V0, 0
    JP occupied_target
    JP commit_move

occupied_target:
    ; Entering the departing tail cell is legal unless we are growing.
    SE VA, 0
    JP died
    SE V2, V8
    JP died

commit_move:
    ; The next head slot is (tail + length) modulo 128.
    LD V9, V6
    ADD V9, V5
    LD V0, 127
    AND V9, V0

    SE VA, 1
    JP remove_tail

    ; Eating: erase food, keep the tail, and grow by one cell.
    LD I, food_sprite
    LD V0, V7
    CALL draw_cell
    ADD V5, 1
    JP add_head

remove_tail:
    ; Non-growing move: erase the old tail, free its cell, advance the queue.
    LD I, block
    LD V0, V8
    CALL draw_cell

    LD I, occupied
    ADD I, V8
    LD V0, 0
    LD [I], V0

    ADD V6, 1
    LD V0, 127
    AND V6, V0

add_head:
    ; Append the head position to the circular queue.
    LD I, body
    ADD I, V9
    LD V0, V2
    LD [I], V0

    ; Mark and draw the new head.
    LD I, occupied
    ADD I, V2
    LD V0, 1
    LD [I], V0

    LD I, block
    LD V0, V2
    CALL draw_cell

    ; Ordinary moves are finished. Growing moves need food or a win screen.
    SE VA, 1
    RET

    SE V5, 128
    JP more_food
    LD VE, 2
    RET

more_food:
    CALL place_food
    RET

died:
    ; Return to game_loop using move_snake's saved return address.
    LD VE, 1
    RET

; Food subroutine: choose an unoccupied cell and draw its sprite.
place_food:
    ; Seven random bits select one of the 128 cells. Retry occupied cells.
    RND V7, 127
    LD I, occupied
    ADD I, V7
    LD V0, [I]
    SE V0, 0
    JP place_food

    LD I, food_sprite
    LD V0, V7
    CALL draw_cell
    RET

; Drawing subroutine: convert a grid cell into screen pixel coordinates.
draw_cell:
    ; Input: packed cell V0 and sprite address I.
    ; Scratch: VB, VC, VD, VF. Preserve the other game registers.
    ; X pixels: extract the low nibble, then multiply by four.
    LD VC, V0
    LD VB, 15
    AND VC, VB
    ADD VC, VC
    ADD VC, VC

    ; Y pixels: (cell & 0x70) >> 2 equals Y multiplied by four.
    LD VD, V0
    LD VB, 0x70
    AND VD, VB
    ; Explicit Y operand: original CHIP-8 shifts VY into VX.
    SHR VD, VD
    SHR VD, VD
    DRW VC, VD, 4
    RET

; End screen: show WIN or DEAD, the score, and a restart-key icon.
game_finished:
    CLS

    SE VE, 2
    JP show_dead

    LD VD, 6
    LD VC, 21
    LD I, letter_w
    DRW VC, VD, 5
    LD VC, 29
    LD I, letter_i
    DRW VC, VD, 5
    LD VC, 37
    LD I, letter_n
    DRW VC, VD, 5
    JP show_score

show_dead:
    ; The built-in hexadecimal font can spell D, E, A, D.
    LD VC, 21
    LD VD, 6
    LD V0, 0xD
    CALL draw_digit
    ADD VC, 6
    LD V0, 0xE
    CALL draw_digit
    ADD VC, 6
    LD V0, 0xA
    CALL draw_digit
    ADD VC, 6
    LD V0, 0xD
    CALL draw_digit

show_score:
    ; Score is length minus the initial three segments, shown as three digits.
    LD V0, V5
    ADD V0, 253
    LD I, score_digits
    LD B, V0
    LD V2, [I]

    ; V0, V1, V2 now contain the decimal hundreds, tens, and units.
    LD VC, 25
    LD VD, 16
    CALL draw_digit
    ADD VC, 6
    LD V0, V1
    CALL draw_digit
    ADD VC, 6
    LD V0, V2
    CALL draw_digit

    LD VC, 28
    LD VD, 26
    LD I, key_sprite
    DRW VC, VD, 5

    ; Wait for a fresh press AND release before reinitializing the game.
    LD V0, K
    JP start

; Subroutine: draw the hexadecimal digit in V0 at screen coordinates VC/VD.
draw_digit:
    LD F, V0
    DRW VC, VD, 5
    RET

; ROM data: reached through I. Execution stays in the loops above this area.
block:
    .byte 0xF0, 0xF0, 0xF0, 0xF0

food_sprite:
    .byte 0x60, 0x90, 0x90, 0x60

letter_w:
    .byte 0x88, 0x88, 0xA8, 0xA8, 0x50

letter_i:
    .byte 0xE0, 0x40, 0x40, 0x40, 0xE0

letter_n:
    .byte 0x90, 0xD0, 0xB0, 0x90, 0x90

key_sprite:
    .byte 0x7E, 0x42, 0x5A, 0x42, 0x7E

score_digits:
    .byte 0, 0, 0

; Writable buffers, initially included as zero bytes in the ROM.
; Ring entries outside the current length are ignored, so need not be cleared.
body:
    .byte 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0
    .byte 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0
    .byte 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0
    .byte 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0
    .byte 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0
    .byte 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0
    .byte 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0
    .byte 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0

occupied:
    .byte 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0
    .byte 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0
    .byte 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0
    .byte 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0
    .byte 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0
    .byte 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0
    .byte 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0
    .byte 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0
