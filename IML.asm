;**********************************************************************
;                  8080/8085 INTEGER MATH LIBRARY
; The Integer Math Library (IML) contains basic integer subroutines
; and functions.  The operations provided are: addition, subtraction,
; multiplication, division, value comparison, negation, absolute value,
; and conversion between decimal and binary integer representations.
;
; IML procedures operate on single precision integer binary numbers
; in the range: [-32767, +32767].  The value -32768 is invalid.
;
; Procedures & execution times (2 MHz 8080)
;   IADD  HL = HL + DE          20 to 42 uS
;   ISUB  HL = HL - DE          65 to 74 uS
;   IMUL  HL = HL * DE          150 to 553 uS
;   IDIV  HL = HL / DE          330 to 3082 uS
;   IABS  HL = |HL|
;   INEG  HL = -HL
;   ICMP  S & Z FLAGS SET TO REFLECT HL - DE
;   IFLG  S & Z FLAGS SET TO REFLECT HL
;   ID2B  DECIMAL NUMBER IS CONVERTED TO BINARY
;   IB2D  BINARY NUMBER IS CONVERTED TO DECIMAL
;
; Author: Leonard Visser
;**********************************************************************


ERROF:  HLT             ;Add code here to handle overflow errors
ERRUF:  HLT             ;Add code here to handle underflow errors
ERRCV:  HLT             ;Add code here to handle conversion errors


;------------------------------- IADD ---------------------------------
; Integer addition.
; On call: Registers DE and HL contain the addends.
; On retn: HL contains the result. Reg A trashed.
;----------------------------------------------------------------------
IADD:   MOV A,D         ;Clear Z flag if addend signs differ
        XRA H
        ANI 80H
        DAD D           ;Add without affecting Z flag
        RNZ             ;If signs differ, no need to check for overflow
        RAR             ;If signs same then XOR CY with sign of result
        XRA H           ;Now A is negative if overflow
        JM ERROF        ;Check for overflow error
        MOV A,H         ;Check for 8000H result (invalid) error
        XRI 80H
        ORA L
        JZ ERROF
        RET


;------------------------------- ISUB ---------------------------------
; Integer subtraction.
; On call: Register HL contains minuend and DE contains subtrahend.
; On retn: HL contains the result. Reg A trashed.
;----------------------------------------------------------------------
ISUB:   PUSH  B
        MOV A,D         ;XOR signs of operands...
        XRA H
        MOV B,A         ;...and save in msb of B
        MOV A,L
        SUB E           ;Subtract LSBs without borrow
        MOV L,A
        MOV A,H
        SBB D           ;Subtract MSBs with borrow
        MOV H,A         ;Now HL = result
        RAR             ;Move final borrow (CY) into bit 7
        MOV C,A         ;Save in C
        MOV A,B         ;Get XOR of operand signs
        ANI 80H
        JZ ISUB1        ;If signs same, no need to check for overflow
        MOV A,C         ;Exclusive or CY with sign of result
        XRA H           ;Now A msb = 0 if overflow
        JP ERRUF        ;Check for underflow.
ISUB1:  MOV A,H         ;Check for 8000H result (invalid) error
        XRI 80H
        ORA L
        JZ ERRUF
        POP B
        RET


;------------------------------- IMUL ---------------------------------
; Integer multiplication.
; On call: Registers DE and HL contain the multiplicands.
; On retn: HL contains the result. Reg A trashed.
;----------------------------------------------------------------------
IMUL:   PUSH B
        PUSH D
        CALL ISWP       ;Compute B=sign of result, abs(swap(DE,HL))
        MOV A,H         ;If HL > 255...
        ORA A
        JZ IMUL1
        MOV A,D         ;and DE is > 255...
        ORA A
        JNZ ERROF       ;...then overflow error
        XCHG            ;HL is now < 256
IMUL1:  MOV A,L         ;Move small multiplier to A
        LXI H,0         ;Initialize partial product
IMUL2:  ORA A           ;Clear carry
        RAR             ;Rotate multiplier lsb into CY
        JNC IMUL3       ;If bit = 0 then skip
        DAD D           ;else, add multiplicand to partial product
        JC  ERROF       ;If overflow then error
IMUL3:  XCHG
        DAD H           ;Shift multiplicand left 1 bit
        JC ERROF        ;Check for overflow error
        XCHG
        ORA A
        JNZ IMUL2       ;If multiplier > 0 then loop
        POP D           ;...else drop thru to sign result
; Compute final sign of result.
IFNL:   MOV A,H         ;If result > 32767...
        RLC
        JC  ERROF       ;...then overflow error
        MOV A,B         ;Get sign bit
        RAL
        CC  INEG        ;Change sign if negative
        POP B
        RET


;----------------------------------------------------------------------
; Compute result sign for * and /.  Return with |DE| and |HL| swapped.
;----------------------------------------------------------------------
ISWP:   MOV B,H         ;Move sign of 1st operand to B msb...
        MOV A,H
        RAL             ;...and also into CY
        CC  INEG        ;If negative the form absolute value |HL|
        XCHG            ;Swap DE and HL
        MOV A,H         ;Move sign of 2nd operand to A
        XRA B           ;...and exclusive or them
        MOV B,A         ;Save to B msb
        MOV A,H         ;Move sign of 2nd operand to A
        RAL             ;Rotate into CY
        JC INEG         ;If negative the form absolute value & return
        RET


;------------------------------- IDIV ---------------------------------
; Integer division.
; On call: HL = dividend, DE = divisor.
; On retn: HL = quotient, DE = remainder. Reg A trashed.
;----------------------------------------------------------------------
IDIV:   PUSH B
        MOV A,D         ;Check for divide by zero
        ORA E
        JZ  ERROF       ;If zero, then branch to error handler
        MOV C,H         ;We need to save dividend sign (later PUSH B)
        CALL ISWP       ;Compute result sign in B and swap(|DE|&|HL|)
        PUSH B          ;Save quotient & dividend sign bytes
        MOV C,E         ;Move dividend (REMainder) to BC
        MOV B,D
        LXI D,0         ;Initialize QUOtient on Top Of Stack (TOS)
        PUSH D
        XCHG            ;Now BC = REM, DE=DIV, TOS=QUO
        LXI H, 1        ;Initialize bit POSition = 1
IDIV1:  DAD H           ;Left shift POS
        XCHG            ;NOW BC=REM, DE=POS, HL=DIV, TOS=QUO
        DAD H           ;Left shift DIV
        CALL IDIVC      ;Compare DIV to REM
        XCHG            ;Now BC=REM, DE=DIV, HL=POS, TOS=QUO
        JNC IDIV1       ;Loop if DIV <= REM
        XCHG
IDIV2:  XCHG            ;Now BC=REM, DE=DIV, HL=POS, TOS=QUO
        CALL IDIVR      ;Right shift POS
        JZ IDIV3        ;IF POS = 0, we are done
        XCHG            ;Now BC=REM, DE=POS, HL=DIV, TOS=QUO
        CALL IDIVR      ;Right shift DIV
        CALL IDIVC      ;Compare DIV to REM...
        JM IDIV2        ;Loop if DIV > REM
        MOV A,C         ;REM = REM - DIV
        SUB L
        MOV C,A
        MOV A,B
        SBB H
        MOV B,A
        XTHL            ;Now BC=REM, DE=POS, HL=QUO, TOS=DIV
        DAD D           ;QUO = QUO + POS
        XTHL            ;Now BC=REM, DE=POS, HL=DIV, TOS=QUO
        JMP IDIV2       ;Loop
IDIV3:  POP H           ;HL = QUOtient from TOS
        MOV E,C         ;DE = REMainder
        MOV D,B
        POP B           ;Recall B = quotient sign, C = dividend sign
        MOV A,C         ;Examine original H sign...
        ORA A
        JP IFNL         ;...if positive then go compute result sign
        XCHG            ;...else HL = REM, DE = QUO
        CALL INEG       ;REM = -REM (B is preserved)
        XCHG            ;HL = QUO, DE = REM
        JMP IFNL        ;Compute sign of quotient and return

;Compare BC to HL.  Flags S and Z set per result of BC - HL
IDIVC:  MOV A,C
        SUB L
        MOV A,B
        SBB H           ;Sign, Zero now reflect BC - HL
        RET
;Right shift HL
IDIVR:  XRA A
        MOV A,H
        RAR
        MOV H,A
        MOV A,L
        RAR
        MOV L,A
        ORA H           ;Set Z flag if both H and L = 0
        RET


;------------------------------- INEG ---------------------------------
; Integer negation.  Returns -HL.  Note -(-32768) causes overflow.
; Reg A trashed.
;----------------------------------------------------------------------
INEG:   MOV A,H         ;If HL = -32768...
        CPI 80H
        JNZ INEG2
        MOV A,L
        ORA A
        JZ ERROF        ;...then overflow error
INEG2:  MOV A,H         ;Form 2s complement of HL
        CMA             ;Complement H
        MOV H,A
        MOV A,L
        CMA             ;Complement L
        MOV L,A
        INX H           ;Add 1
        RET


;------------------------------- ICMP ---------------------------------
; Integer compare.  Flags S and Z set per result of HL - DE
; Z flag is set if result is zero, S flag set if result is negative.
; HL and DE unchanged.  Reg A trashed.  CY is undefined.
;----------------------------------------------------------------------
ICMP:   MOV A,H         ;Check whether HL & DE have different signs
        XRA D
        JP ICMP1        ;Branch if same signs
        MOV A,H         ;Signs differ, so S = msb(H)...
        ORI 1           ;...and Z = 0
        RET
ICMP1:  MOV A,L         ;Same signs, so HL - DE can't overflow
        SUB E
        MOV A,H
        SBB D           ;A = high byte of difference
        RNZ             ;If non-zero, S & Z are correct
        MOV A,L
        SUB E           ;A = low byte of difference
        RZ              ;Both bytes zero: Z=1, S=0
        SUB A           ;Difference is 0001h..00FFh...
        INR A           ;...so force S=0, Z=0
        RET


;------------------------------- IABS ---------------------------------
; HL = |HL| absolute value.  A trashed.
;----------------------------------------------------------------------
IABS:   MOV A,H
        ORA A
        RP
        JMP INEG


;------------------------------- IFLG ---------------------------------
; Flags S and Z set per contents of HL, A trashed, CY=0
;----------------------------------------------------------------------
IFLG:   SUB A           ;A = 0
        CMP L           ;CY = 1 if L <> 0 (0 - L borrows)
        ADC A           ;A = 01h if L <> 0, else 00h
        ORA H           ;A = H OR that bit; sets S & Z, clears CY
        RET


;------------------------------- ID2B ---------------------------------
; Convert decimal number to binary
; On call: DE = ptr to decimal number in ASCII
; On retn: HL = binary result, DE is advanced past decimal number.
;----------------------------------------------------------------------
ID2B:   PUSH B
        MVI B,0         ;Initialize flags
        LXI H,0         ;Initialize result
ID2B1:  LDAX D          ;Get next char of number
        SUI 48          ;Attempt to convert char to BCD digit (char-48)
        MOV C,A         ;C = (char-48)
        JM ID2B2        ;Skip if not a digit 0 thru 9
        CPI 10
        JP ID2B2
        PUSH D          ;Save ptr
        LXI D,10
        CALL IMUL       ;Multiply partial result by 10
        MVI D,0
        MOV E,C
        CALL IADD       ;Add digit to partial result
        POP D           ;Recall and increment ptr
        INX D
        MVI A,1         ;Set digit encountered flag in B
        ORA B
        MOV B,A
        JMP ID2B1       ;Loop back for next char
ID2B2:  MOV A,C         ;Recall (char-48)
        CPI 0F0H        ;Is it a blank?  If so, set Z flag
        MOV A,B         ;Recall flags
        RRC             ;Rotate digit encountered flag into CY
        JC IFNL         ;Exit if digits encountered prior
        JNZ ID2B3       ;...else, if not blank try + or -
        INX D           ;...else, ignore leading blank
        JMP ID2B1       ;Loop back for next char
ID2B3:  MOV A,B         ;If sign encountered flag is set...
        RLC
        RLC
        JC ERRCV        ;...then branch to error handler
        MOV A,C         ;Recall (char-48)
        CPI 0FDH        ;Is it "-"?
        JNZ ID2B4       ;...no, then test for "+" sign
        MVI A,0C0H      ;...yes - set sign encountered and minus flags
        ORA B
        MOV B,A
        INX D           ;Inc ptr
        JMP ID2B1       ;Loop back for next char
ID2B4:  CPI 0FBH        ;Is it "+"?
        JNZ ERRCV       ;...no, then branch to error handler
        MVI A,40H       ;...yes - set sign encountered flag
        ORA B
        MOV B,A
        INX D           ;Inc ptr
        JMP ID2B1       ;Loop back for next char


;------------------------------- IB2D ---------------------------------
; Convert binary number to ASCII decimal
; On call: HL = binary number, DE = ptr to string location
; On retn: string 0 terminated, A = number of characters + terminator
;----------------------------------------------------------------------
IB2D:   PUSH B
        PUSH D
        PUSH H
        LXI B,0         ;B=minus flag, C=digit counter
        MOV A,H
        ORA A           ;Is number negative?
        JP IB2D0        ;...no, then skip
        MOV B,A         ;Set minus flag
        MVI A,'-'       ;Move '-' to string
        STAX D
        INX D           ;Inc ptr
        CALL INEG       ;Get absolute value of HL
IB2D0:  PUSH D          ;Save a copy of ptr
IB2D1:  PUSH D
        LXI D,10
        CALL IDIV       ;HL = HL / 10
        MOV A,E         ;E = remainder
        ADI 48          ;Convert to ASCII char
        POP D
        STAX D          ;Move char to string
        INX D           ;Inc ptr
        INR C           ;Inc counter
        MOV A,H         ;If HL > 0...
        ORA L
        JNZ IB2D1       ;Loop
        SUB A
        STAX D          ;Move 0 to end of string
        INR C           ;Inc digit count
;Reverse string
        DCX D           ;Ptr to end of string
        POP H           ;Ptr to beginning of string
        PUSH B          ;Save a copy of minus flag and digit count
        DCR C
IB2D2:  MOV B,M         ;Leading char to temp
        LDAX D          ;Get next trailing char
        MOV M,A         ;...move it
        MOV A,B         ;Get leading char
        STAX D          ;...move it
        INX H           ;Update pointers
        DCX D
        MOV A,C         ;Decrement count by 2
        SUI 2
        JZ IB2D3        ;Check whether done
        JC IB2D3
        MOV C,A
        JMP IB2D2       ;Loop
IB2D3:  POP B
        MOV A,B         ;If negative, inc count to include '-'
        ORA A
        JP IB2D4
        INR C
IB2D4:  MOV A,C         ;A = count
        POP H
        POP D
        POP B
        RET

