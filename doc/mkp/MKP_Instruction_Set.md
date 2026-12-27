# MKP Instruction Set

This document describes the MKP, the Modular Pipelined Processor (модульный конвейерный процессор), at the level of the machine language: registers, data formats, addressing, instructions, stack and interrupts. It holds what is needed to write or read MKP machine code.

## 1. Introduction

The MKP is a 64-bit vector and scalar computer designed at the Lebedev Institute of Precision Mechanics and Computer Engineering (ИТМиВТ) in Moscow. The source is the two-volume Russian description of the machine, 1990: volume 1 explains the architecture, volume 2 is a reference in appendices.

**Not covered.** The book leaves out the interrupt mechanism of the vector unit, the diagnostic registers, and the bit layout of the system control registers. So does this document.

**Mnemonics are ours.** The book gives instructions only Russian names and octal codes. The mnemonics and the assembly notation below are made up for this document; the octal code is what identifies an instruction. English names of control registers, their bits and interrupts are ours too. Appendix A and Appendix B lead back to the Russian names.

**Errors.** The book has misprints and places where the volumes disagree. Appendix C lists those that matter to a programmer.

## 2. Notation

- **Register numbers and operation codes are octal.** R177 is the last of 128 registers. Everything else is decimal, unless marked: 400₈.
- **Bits** are numbered from the right, starting at 0, in decimal. Bit 63 is the leftmost bit of a word.
- **Word** is 64 bits, **halfword** 32 bits. Memory addresses count words. Jump addresses count halfwords: 0 is the left half of word 0, 1 the right half.
- **⟨x⟩** in formulas is the content of x; `:=` is assignment.
- **Length** of a segment means its largest address, one less than the number of words.
- **Level** is the privilege level, 0 (most privileged) to 3.

**Bit templates** list the fields of an instruction from left to right. Digits are fixed bits; `name:n` is a field of n bits; a single letter without a number is a field of one bit; `-:n` is n bits that are not used and should be 0. For example, `1010000 0 I:4 off:20` is seven fixed bits, one fixed bit, a 4-bit register number and a 20-bit offset.

**Assembly notation** puts the destination first: `FADD S0, R5` is S0 := S0 + R5. `5(D34)` is the word at displacement 5 of the segment in D34; `0(D0,I1)` adds the index I1; `#3` is a count of registers.

## 3. Machine overview

| Part | Properties |
|---|---|
| Clock | 10 ns |
| Scalar units | 2, independent; each has its own instruction processor and registers |
| Processing unit | 8 pipelines: 2 add, 2 multiply, 2 divide, 2 logic; shared by scalar and vector units |
| Vector unit | runs 2 vector operators at once, and part of a third |
| Vector sort unit | moves, packs, gathers and scatters vectors in memory |
| Local memory | 2M words in the first machines, up to 8M; 32 banks; 8 words per cycle |
| System channel adapter | up to 32 transfers at once with other nodes; 800 Mbyte/s |
| Peak speed | 500 MFLOPS vector, 560 MFLOPS vector and scalar together |

![Structure of the MKP.](figures/machine.svg)

The two scalar units run two instruction streams over the common local memory. They share no registers. An operating system can use them as two processors, or as two branches of one program.

A scalar unit fetches all instructions. It executes jumps, register moves, index and descriptor operations itself. Scalar arithmetic goes to the processing unit. Vector operators, vector sorts and exchanges go into a buffer of 16 halfwords, from which the other units take them. The instruction stream continues meanwhile.

**Nodes.** The switching system joins up to 64 nodes (абоненты): MKPs, mass memory modules, disk and I/O adapters. A program cannot address mass memory with ordinary loads; it moves vectors between local and mass memory with exchange instructions (§15). A mass memory module has four sections of 128 Mbytes. In its 27-bit address, bits 26–25 are the section number.

**Order of execution.** The program behaves as if instructions ran one after another, with one large exception: the hardware does not see all dependences through memory. §13.1 says which waits are the program's duty.

Result delay of the pipelines, in cycles, including transfer:

| Add | Multiply | Divide | Logic |
|---|---|---|---|
| 14 | 14 | 22 | 14 |

## 4. Registers

![Registers and data paths of a scalar unit.](figures/scalar_unit.svg)

| Name | Count | Bits | Use |
|---|---|---|---|
| **R** | 128: R0–R177 | 64 | general registers |
| **S** | 4: S0–S3 | 64 | accumulators: every scalar data operation has its result here |
| **A** | 16: A0–A17 | 37 | address references: a D number and an index |
| **I** | 16: I0–I17 | 32 | the index part of the A register with the same number |
| **D** | 32: D0–D37 | 64 | segment descriptors; every memory access goes through one |
| **U** | see §4.3 | 1–34 | control registers |

### 4.1 Rules for R, S, A and D

- Data moves between R and memory, R and S, R and A, R and D. There is no direct move from S to memory, or from R to R.
- R0–R3 are always the physical registers 0–3. Numbers 4–177 are **virtual**: the physical number is RBASE + number (§6.6).
- In scalar data operations the operand numbers 0–3 mean S0–S3. So **R0–R3 cannot be operands there**; only the moves MOVSR and MOVRS reach them.
- A value shorter than the register is extended with zeros on the left.
- The number 17 as an index means "no index": the value 0 is used, whatever I17 holds (§6.3).

### 4.2 Special D registers

| Register | Holds the descriptor of | 
|---|---|
| D34 | the link area of the running module |
| D35 | the code segment |
| D36 | the stack segment |
| D37 | the partition table |

Only level 0 may write D34–D37. When an intermodule jump loads D35, it changes the type to "data in local memory", so that the program can read constants from its code segment through D35.

### 4.3 Control registers

Addressable control registers are read and written through A registers with the instructions of code 102 (§9.2).

| Name | Original | Bits | Use |
|---|---|---|---|
| STKX | ИСТЕКА | 23 | stack index: first free word of the stack segment |
| RBASE | РБР | 10 | base of the R window |
| RLIM | РГР | 10 | limit of the R window: largest virtual number |
| INTR | РПР | 28 | interrupt causes (§16.1) |
| IBLK | РБЛ | 28 | interrupt blocking, modes and cause details (§16.2) |
| XINT | РПРВ | 14 | external interrupt causes (§16.3) |
| XBLK | РБЛВ | 14 | external interrupt blocking |
| IVEC | РАМП | 23 | physical address of the entry label of the interrupt routine |
| TIMER | ТАЙМЕР | 34 | counts down every cycle; interrupt at 0 |
| CLOCK | ТАКТ | 28 | counts cycles up, if XMODE allows |
| CMPR | РФНОМР | 8 | interrupt on access to this physical R register |
| CMPM | РФАЛП | 25 | interrupt on access to this physical memory address |
| CMPI | РФАКОМ | 25 | interrupt on execution at this physical address |
| DIAG | РЧДР | 1 | mode of reading diagnostic registers |
| PNUM | НПК | 1 | number of this scalar unit |
| MNUM | НМКП | 6 | node number of this MKP |

In the first MKPs RBASE and RLIM have 7 bits.

The other control registers change only as a side effect of jumps, stack operations and special instructions:

| Name | Original | Bits | Use |
|---|---|---|---|
| IA | АКОМ | 25 | physical address of the current instruction, in 16-bit units |
| LEV | УВЫП | 2 | level of the running program |
| XMODE | РВК | 3 | execution mode: bit 0 interrupt on every instruction, bit 1 interrupt on every jump, bit 2 count cycles in CLOCK |
| SIT | РСИТ | 25 | situation register (§11.7): bits 19–0 ADDR, 23–20 N, 24 B |
| VMODE | РВР | 2 | vector mode: bit 0 vector section, bit 1 no overlap of vector operators (§13.5) |
| SMASK | РМС | 44 | A and D registers in use (§12.4) |
| SWF | ППКЛ | 1 | the last jump was a switch; the next instruction must be a jump |

![Position of control registers in the A register for moves of code 102. Bits 36–28 of A are read as 0.](figures/ureg_map.svg)

## 5. Data formats

![Data formats in R and S registers.](figures/data_formats.svg)

### 5.1 Floating point numbers

| Bits | Field |
|---|---|
| 63–53 | X, exponent + 1024 |
| 52 | S, sign: 1 is negative |
| 51–0 | K, coefficient, not in complement form |

The value is (−1)^S · (K · 2^−52) · 2^(X − 1024).

- Zero is the word of 64 zero bits.
- Any other number must be **normalized**: bit 51 = 1. There is no hidden bit.
- 1.0 is X = 1025, K = 2^51.
- The precision is 52 bits, the range of magnitudes about 2^−1025 to 2^1023.

**UNDEFINED** (НЕОПРЕДЕЛЕННОСТЬ) is the word with only bit 52 set, a "minus zero". It is the result of an operation that has no representable result: overflow, underflow, division by zero, a malformed operand. An operation with an UNDEFINED operand gives UNDEFINED. Each time, bit INTR.UNDEF is set, and an interrupt follows unless it is blocked by IBLK.NOUND. ISUND and ISDEF test for the value without an interrupt.

**Accuracy.** Addition and subtraction use a 64-bit intermediate coefficient and round the last bit by OR-ing it with the lost bits. Multiplication is commutative and has an error of at most one unit in the last place. Division is exact when an integer is divided by one of its divisors; for any two integers the integer part of the quotient is exact.

### 5.2 Integers

- **Standard integer**: 32 bits, two's complement. In a word it takes bits 31–0, and bits 63–32 must be 0, also for a negative number. In an I register it takes the whole register.
- **Short integer**: 7 bits, two's complement, −64 to 63. Used for shift counts.

Integer operations in S give UNDEFINED if the result does not fit into 32 bits. There is no integer division; divide as floating numbers and take the integer part with FTOI.

### 5.3 Binary numbers

A binary number is a 64-bit unsigned integer. Operations never give UNDEFINED. Addition loses the carry out of bit 63; cyclic addition adds it to bit 0. Subtraction works modulo 2^64. In instructions a short binary constant has 7 bits, 0 to 127.

### 5.4 Bit sets and logical values

A **bit set** is any 64-bit word. A **logical value** is 0 (false) or 1 (true) in bit 0; the other bits should be 0. Comparisons produce logical values.

### 5.5 Semaphores

A semaphore is a word in local memory.

| Bit | Meaning |
|---|---|
| 63 | 0 open, 1 closed |
| 62 | 1: closing the semaphore causes the interrupt SEMF |
| 61–0 | free; hardware puts error information (квитанция, "receipt") here when a sort or an exchange fails |

### 5.6 Address references

![Address reference and the halfwords that take part in addressing.](figures/addresses.svg)

An address reference is the content of an A register: a D register number (bits 36–32) and a 32-bit signed index (bits 31–0). In memory and in R it lies in the right part of a word, with zeros on the left. It is a pointer that a program may build freely, since access is checked by the descriptor.

### 5.7 Descriptors

![Descriptors.](figures/descriptors.svg)

| Field | Original | Meaning |
|---|---|---|
| type | ТД | see below |
| length | ДЛИНА | largest word address in the segment |
| WL | УЗ | write level |
| RL | УЧ | read level |
| node | НК | node number in the system channel; 0 for the own local memory |
| address | АДРЕС | address of the first word |
| partition | РАЗДЕЛ | partition number |

Types, in octal. The last two bits are common to the three kinds of descriptors.

| Segment holds | Physical | Virtual | Partition |
|---|---|---|---|
| code (partition: closed) | 10 | 14 | 0 |
| data in a memory on the system channel | 11 | 15 | 1 |
| entry labels, local memory | 12 | 16 | 2 |
| data, local memory | 13 | 17 | 3 |

- A word with bit 63 = 0 is not a descriptor. Such a word in a D register blocks access through it.
- Type 14 is never converted to a physical descriptor. The operating system uses it as a mark.

### 5.8 Entry labels

![Entry label: three words in a segment of type 12.](figures/entry_label.svg)

An entry label is the operand of an intermodule jump and of an interrupt. Both descriptors in it are physical. The instruction address is a physical halfword address. An intermodule jump needs LEV ≤ entry level.

### 5.9 Vectors

A **vector** is a set of words in one segment with a constant distance, the **step**. The step may be positive, negative or 0. Three special kinds:

- A **packed vector** has one value in all components. It is given by one word of memory or by an R register.
- A **mask** (шкала) holds 64 logical values per word, in consecutive words. The first value is in bit 63 of the first word.
- An **offset vector** holds one 32-bit integer per word, in consecutive words. All offsets are in the right halves, or all in the left halves.

## 6. Memory and addressing

### 6.1 Segments and physical addresses

A program sees a set of segments. Each access names a D register that holds a **physical** descriptor. The hardware makes these checks:

| Check | Interrupt |
|---|---|
| type is 10, 12 or 13 (local memory); 11 for the system channel; 12 for entry labels | DTYPE |
| 0 ≤ indexed offset ≤ length, for the first and the last word | SEGB |
| LEV ≤ RL for reading, LEV ≤ WL for writing | PROT |
| the sum of index and displacement fits into 32 bits | IOVF |

Physical descriptors cannot be forged: only level 0 may load one into a D register from memory or R. Other programs load virtual descriptors and convert them.

### 6.2 Virtual memory

A virtual address space has 2^14 **partitions** of 2^23 words. The partition table is an array of partition descriptors; the physical descriptor of the table is in D37. MOVDP converts a virtual descriptor to a physical one:

![Conversion of a virtual descriptor by MOVDP.](figures/translation.svg)

1. A physical descriptor is copied without change.
2. The partition number is an index into the table. The table must have type 13 and be long enough and readable.
3. The types of segment and partition must agree in the last two bits, and must not be 0: DTYPE.
4. The segment must lie inside the used part of the partition: SEGB.
5. The result takes the levels and the node from the partition, the length from the segment. Its address is the sum of both addresses.

There is no translation at the time of access. A physical descriptor stays valid until the operating system moves the memory; then the system must correct the D registers and the stack.

### 6.3 Addressing a word and a group

![Address of a group of words. For a single word the count is 1.](figures/addressing.svg)

The indexed offset is ⟨I⟩ + displacement, and the address is the start of the segment plus that offset. The displacement has 23 bits and is not negative; the index is signed. A = 17 in the instruction means that there is no index.

**Indirect D number.** Bit B of the command halfword selects where the D number comes from:

- B = 0: from field D of the address halfword;
- B = 1: from bits 36–32 of the A register named in field A. Field D is ignored. This also works for A17, although its index is not used.

With B = 1 one procedure can work on arrays whose descriptors lie in different D registers: the caller passes address references.

### 6.4 Addressing a halfword

Jumps use halfword offsets relative to the code segment in D35. The offset is the 20-bit constant from the instruction, plus an index in some instructions. That index must not be negative. The offset is checked against the segment length.

### 6.5 Addressing a vector

![Address of a vector with step 4.](figures/vector_addr.svg)

Field R of the vector halfword names an R register with the step in bits 55–32 (signed) and an additional offset in bits 22–0 (not negative). The first component is at ⟨I⟩ + offset. Fields R and H have shorthands for the common cases:

| H | R | Offset | Step |
|---|---|---|---|
| 0 | 4–177 | from R | from R |
| 0 | 0, 2 | 0 | 0 |
| 0 | 1, 3 | 0 | 1 |
| 1 | 4–177 | from R | 0 |
| 1 | 0–3 | 0 | 0 |

With H = 1 the vector is packed: the word is read once and repeated. The segment check covers the first component and the last, at first + step · (n − 1).

### 6.6 The R window

![R window of a caller and a callee.](figures/rwindow.svg)

RBASE maps virtual R numbers to physical ones, and RLIM records the largest virtual number that the program uses. A window for N registers has RLIM = N + 3, since the numbers 0–3 are not virtual. RLIM = 3 is an empty window.

- A physical number beyond the register file causes RNUM.
- The use of a number above RLIM is not detected.
- A window that does not fit into the register file causes WIN. The new values are already in RBASE and RLIM. The operating system can then save registers to memory and move the window, so that programs see an unlimited depth of calls.

The instructions RWL, RWB and RWS change the window (§11.4). BLOCK saves it on the stack.

### 6.7 Protection rings

![Protection levels.](figures/rings.svg)

The level of a program comes from the entry label by which it was called. The levels of a segment come from its partition. The convention is: levels 0 and 1 belong to the operating system, 2 and 3 to users.

A call may go to a more privileged level, if the entry level permits it. The called program then has more rights than its caller. Return restores the old level.

### 6.8 Program modules

A module consists of code segments, data segments, a segment of entry labels and a **link area** (зона связи). The link area is a data segment with descriptors of everything the module uses: its own data and the entry labels of other modules. An intermodule jump switches D34 and D35 together, so a module always finds its own link area in D34.

A link to an object that is not yet known holds a closed descriptor. Its first use causes DTYPE, the operating system puts the right descriptor there, and the instruction is repeated.

## 7. Instruction formats

An instruction consists of **elements** of 16 or 32 bits. The first bit tells which: 0 is a 16-bit element, 1 a 32-bit one.

![Instruction elements in a word.](figures/word_layout.svg)

- A 32-bit element occupies the left or the right half of a word. It never crosses this boundary.
- Two 16-bit elements fill a halfword. If only one is there, pad with NOP (000).
- Jump targets are halfwords, so a label must stand at a halfword boundary.
- NOPH (100) fills a whole halfword.

The operation code is written as three octal digits:

| Code | Format | Bits |
|---|---|---|
| 000–077 | 16 bits | bit 15 = 0, bits 14–9 = code |
| 100–177 | 32 bits | bits 31–25 = code, bit 31 = 1 |

Many 32-bit instructions have a **sub-code** in bits 14–10. Instructions of code 104 and 105 are followed by more halfwords: addresses, constants or vector descriptions. These have a fixed or variable number. Every halfword of a vector operator begins with its own code.

![Instruction formats.](figures/formats.svg)

Field T (bits 9–8) selects the kind of operand in codes 104, 110 and 111:

| T | Operand | Number in bits |
|---|---|---|
| 00 | R | 6–0 |
| 01 | A or I | 3–0 |
| 10 | D | 4–0 |
| 11 | constant 0–127 | 6–0 |

In these instructions R0–R3 are the physical registers, not S.

## 8. Scalar instructions

All have 16 bits and run at any level. In the tables **X** is the second operand, taken from field `r`: numbers 0–3 are S0–S3, numbers 4–177 are virtual R registers. The result goes to Si. An R number out of range causes RNUM. "U" in the last column means that the result may be UNDEFINED, with the interrupt UNDEF.

`0 010100 i:2 r:7`

Operations that do not commute exist in two forms. The reverse form (prefix R in the mnemonic) exchanges the operands.

### 8.1 Floating point

| Code | Mnemonic | Operation | |
|---|---|---|---|
| 024 | FADD | Si := Si + X | U |
| 021 | FSUB | Si := Si − X | U |
| 001 | RFSUB | Si := X − Si | U |
| 005 | FMUL | Si := Si · X | U |
| 006 | FDIV | Si := Si / X | U |
| 007 | RFDIV | Si := X / Si | U |
| 026 | FADDM | Si := abs Si + abs X | U |
| 022 | FSUBM | Si := abs Si − abs X | U |
| 002 | RFSUBM | Si := abs X − abs Si | U |
| 074 | FNEG | Si := −X | U |
| 075 | FABS | Si := abs X | U |
| 011 | FINT | Si := integer part of X, floating | U |
| 012 | FTOI | Si := integer part of X, integer | U |
| 013 | ITOF | Si := X, integer to floating | |

The integer part drops the fraction: −2.7 gives −2. FTOI gives UNDEFINED if the value does not fit into 32 bits.

### 8.2 Integers and binary numbers

| Code | Mnemonic | Operation | |
|---|---|---|---|
| 033 | IADD | Si := Si + X, integer | U |
| 031 | ISUB | Si := Si − X, integer | U |
| 030 | RISUB | Si := X − Si, integer | U |
| 032 | IMUL | Si := Si · X, integer | U |
| 025 | BADD | Si := Si + X, modulo 2^64 | |
| 027 | BADDC | Si := Si + X, end-around carry | |
| 023 | BSUB | Si := Si − X, modulo 2^64 | |
| 003 | RBSUB | Si := X − Si, modulo 2^64 | |

### 8.3 Bits and shifts

| Code | Mnemonic | Operation |
|---|---|---|
| 047 | AND | Si := Si and X |
| 066 | OR | Si := Si or X |
| 046 | XOR | Si := Si xor X |
| 072 | NOT | Si := not X, all bits |
| 062 | ANDL | Si := Si if bit 0 of X is 1, else 0 |
| 063 | ANDNL | Si := Si if bit 0 of X is 0, else 0 |
| 042 | RANDL | Si := X if bit 0 of Si is 1, else 0 |
| 043 | RANDNL | Si := X if bit 0 of Si is 0, else 0 |
| 064 | SHL | Si := Si shifted left by X |
| 044 | RSHL | Si := X shifted left by Si |
| 065 | SHR | Si := Si shifted right by X |
| 045 | RSHR | Si := X shifted right by Si |
| 076 | CLZ | Si := number of zeros left of the highest one in X; 64 if X = 0 |
| 077 | POP | Si := number of ones in X |

Shifts fill with zeros. The count is a short signed integer in bits 6–0; the other bits are ignored. A negative count shifts the other way.

ANDL, ANDNL and OR together select one of two values by a condition without a jump.

### 8.4 Comparisons and logical values

| Code | Mnemonic | Si := 1 if | |
|---|---|---|---|
| 050 | BEQZ | all 64 bits of X are 0 | |
| 051 | BNEZ | some bit of X is 1 | |
| 052 | FEQZ | X = 0, floating | U |
| 053 | FNEZ | X ≠ 0 | U |
| 054 | FGEZ | X ≥ 0 | U |
| 055 | FLTZ | X < 0 | U |
| 056 | FLEZ | X ≤ 0 | U |
| 057 | FGTZ | X > 0 | U |
| 070 | ISUND | X is UNDEFINED | |
| 071 | ISDEF | X is not UNDEFINED | |
| 073 | LNOT | bit 0 of X is 0 (logical negation) | |

Otherwise the result is 0. To compare two numbers, subtract first, or jump by the sign bit with JZ52 or JO52 (§11.1).

### 8.5 Constants and moves

| Code | Mnemonic | Template | Operation |
|---|---|---|---|
| 000 | NOP | `0 000000 000000000` | nothing |
| 035 | MOVCS | `0 011101 i:2 const:7` | Si := constant, 0–127 |
| 014 | SHLC | `0 001100 i:2 const:7` | Si := Si shifted left by the signed constant |
| 015 | SHRC | `0 001101 i:2 const:7` | Si := Si shifted right by the signed constant |
| 036 | MOVSR | `0 011110 i:2 r:7` | Rr := Si |
| 037 | MOVRS | `0 011111 i:2 r:7` | Si := Rr or Sr |

In the two moves, field `r` has special cases for numbers below 4:

- MOVSR with r = i stores Si into the physical register Ri.
- MOVRS with r = i loads Si from the physical register Ri.
- MOVRS with r ≠ i copies the accumulator: Si := Sr.

So S0 can exchange data with R0 only, S1 with R1, and so on.

While DIAG = 1, code 036 reads diagnostic registers instead. The operating system sets this mode only for short moments.

## 9. Index, address and control register instructions

### 9.1 Index arithmetic (110)

| Mnemonic | Template |
|---|---|
| QUO.R, REM.R | `1001000 O Iop:4 0 Ires:4 P:3 AO:2 00 -:1 R:7` |
| QUO.I, REM.I | `1001000 O Iop:4 0 Ires:4 P:3 AO:2 01 -:4 I:4` |
| QUO.C, REM.C | `1001000 O Iop:4 0 Ires:4 P:3 AO:2 11 -:1 const:7` |

First a sum or difference F is formed from ⟨Iop⟩ and the operand Y (R, I or a constant 0–127):

| AO | F |
|---|---|
| 00 | ⟨Iop⟩ + Y |
| 01 | ⟨Iop⟩ − Y |
| 11 | Y − ⟨Iop⟩ |

Then F is divided by 2^P, with P = 0–6. The value 7 is forbidden. The remainder is never negative, also for negative F.

- **QUO** (O = 0): Ires := quotient.
- **REM** (O = 1): Ires := remainder · 2^(6 − P).

Special cases:

- P = 0: QUO is plain addition or subtraction; REM gives 0.
- Iop = 17: the first operand is 0. QUO then loads a constant or copies an index, with AO = 01 negated.

The pair QUO and REM addresses elements smaller than a word. An array of 2^(6−P)-bit elements has 2^P elements per word. For the element number, QUO gives the index of its word, and REM the left shift that brings the element to the left edge of the word. §18.3 has an example.

Only the index part of the A register changes; the D part stays. Interrupts: IOVF, and RNUM for an R operand.

### 9.2 Moves of A registers (110, 102)

| Mnemonic | Template | Operation |
|---|---|---|
| MOVRA | `1001000 -:1 -:4 1 Ares:4 00000 00 -:1 R:7` | Ares := R bits 36–0 |
| MOVAR | `1001000 -:1 Aop:4 1 -:4 00001 00 -:1 R:7` | R := Aop, zeros on the left |
| MOVAA | `1001000 -:1 Aop:4 1 Ares:4 00000 01 -:8` | Ares := Aop |
| RD.*u* | `1000010 -:1 A:4 -:5 sub:5 -:9 s` | A := control register |
| WR.*u* | `1000010 -:1 A:4 -:5 sub:5 -:9 s` | control register := A |

Control registers and their codes. The position of the bits in A is shown in §4.3.

| Register | RD sub/s | WR sub/s | Notes |
|---|---|---|---|
| STKX | 00/0 | 20/0 | writing drops prefetched stack words |
| XBLK | 00/1 | 20/1 | writing may cause EXT at once |
| IDENT = MNUM, PNUM, DIAG | 01/0 | 21/0 | |
| IBLK | 02/1 | 22/1 | writes bits 13–0 only; may cause UNDEF, SEMF, EXT at once |
| IBLK4 | – | 23/0 | bits 3–0 of IBLK; at levels 1–3 only bits 1–0 |
| CMPM | 04/0 | 24/0 | |
| RWIN = CMPR, RLIM, RBASE | 06/0 | – | reads all three |
| RBASE | – | 26/1 | from A bits 6–0 |
| RLIM | – | 27/0 | from A bits 16–10 |
| CMPR | – | 27/1 | from A bits 27–20 |
| INTR | 10/0 | 30/0 | reading clears bits 27–1; writing sets only bit 17 |
| XINT | 12/0 | – | reading clears bits 13–11 and 2–1 |
| IVEC | – | 34/0 | |
| CMPI | 15/0 | 35/0 | |
| TIMER | 16/1 | 36/1 | writing sets the low 6 bits of the timer to ones |
| CLOCK | 17/0 | 37/0 | |

All WR except WR.IBLK4 need level 0: PRIV. Writing RBASE or RLIM this way does not check the window. **Precede every instruction of code 102 with WAIT 00011** (§13.2).

### 9.3 Moves of D registers (111)

| Mnemonic | Template | Operation | Interrupts |
|---|---|---|---|
| MOVRD | `1001001 -:5 Dres:5 00000 00 -:1 R:7` | Dres := R | PRIV RNUM DTYPE |
| MOVDD | `1001001 -:5 Dres:5 00000 10 -:3 Dop:5` | Dres := Dop, any type | PRIV |
| MOVDR | `1001001 -:5 Dop:5 00001 00 -:1 R:7` | R := Dop | RNUM |
| MOVDP | `1001001 -:5 Dres:5 00010 10 -:3 Dop:5` | Dres := Dop converted to physical (§6.2) | PRIV DTYPE SEGB PROT |

- PRIV: writing D34–D37 needs level 0. So does MOVRD with a physical descriptor.
- MOVRD checks the type after the move. A word that is not a descriptor causes DTYPE.

## 10. Group transfers (104)

These instructions load, store and compute groups of registers with consecutive numbers. They are the only way to move data between memory and registers.

The first halfword names the operation, the count and the first register. For the three kinds of registers:

| Form | First halfword |
|---|---|
| R | `1000100 B -:2 n:7 sub:5 00 L R:7` |
| A | `1000100 B -:5 n:4 sub:5 01 -:4 A:4` |
| D | `1000100 B -:4 n:5 sub:5 10 -:3 D:5` |

n is the number of registers **minus 1**. One or more operand halfwords follow. An address halfword is

`dhi:8 A:4 D:5 dlo:15`

where dhi and dlo are the high and low parts of the 23-bit displacement.

| Sub | Mnemonic | Forms | Operands | Operation |
|---|---|---|---|---|
| 10 | LD | R A D | 1 address | load from consecutive words |
| 30 | ST | R A D | 1 address | store to consecutive words |
| 00 | LDL | R A D | n + 1 addresses | load, each register from its own address |
| 20 | STL | R A D | n + 1 addresses | store, each register to its own address |
| 12 | IMM | R A D | 1 constant | put the 32-bit constant into every register |
| 02 | IMML | R A D | n + 1 constants | put each constant into its own register |
| 11 | REF | R A | 1 address | form address references with index + 0, 1, 2, … |
| 01 | REFL | R A | n + 1 addresses | form an address reference from each address |
| 04 | DWORD | D | n + 1 addresses | descriptor of the one addressed word |
| 05 | DLEN | D | n + 1 addresses | descriptor with a new length |
| 06 | DBASE | D | n + 1 addresses | descriptor with a new start |

**Loads and stores.** For LD.R and ST.R the count n has 9 bits: `1000100 B n:9 sub:5 00 -:1 R:7`. The value n = 400₈ means "from R up to RLIM". A words use bits 36–0; the rest is 0 in memory.

**Constants** go into bits 31–0, and bits 63–32 become 0. With L = 1 (R form only) the constant goes into bits 63–32, and the right half becomes 0. Field B has no use here.

**References.** REF and REFL do not access memory. The index part is ⟨I⟩ + displacement, the D part comes from the address halfword or, with B = 1, from the A register.

**Descriptors.** DWORD, DLEN and DBASE take the descriptor from the D register of the address, physical or virtual, and derive one for a part of the same segment. With off = ⟨I⟩ + displacement:

| | New length | New address |
|---|---|---|
| DWORD | 0 | address + off |
| DLEN | off | address |
| DBASE | length − off | address + off |

In all three 0 ≤ off ≤ length, otherwise SEGB. The operation is safe at any level: the new segment never exceeds the old one.

**Limits.** R numbers must not pass the end of the register file: RNUM. A numbers wrap around from 17 to 0. D numbers above 33 need level 0: PRIV.

**Loading D from memory.** LD.D and LDL.D check the type of each descriptor after loading it. Physical descriptors need level 0. A word that is not a descriptor causes DTYPE. IMM.D and IMML.D do not check; use them to put a blocking word into a D register.

**Interrupts and restart.** After an interrupt the instruction starts again from its first halfword. For LDL.D that means: do not overwrite a D register that an earlier address of the same instruction uses.

| Instructions | Interrupts |
|---|---|
| LD, LDL | RNUM (R form), PRIV (D form), IOVF DTYPE SEGB PROT |
| ST, STL | RNUM (R form), IOVF DTYPE SEGB PROT |
| IMM, IMML | RNUM (R form), PRIV (D form) |
| REF, REFL | RNUM (R form), IOVF |
| DWORD, DLEN, DBASE | PRIV IOVF DTYPE SEGB |

Code 104 also contains the semaphore operations (§13.4) and the intermodule jump (§11.6).

## 11. Control flow

Targets are halfword offsets `off` in the code segment. A target outside the segment causes SEGB. Sequential execution beyond the end of the segment is **not** checked; the loader puts a jump with a bad address after the last instruction.

### 11.1 Jumps

| Code | Mnemonic | Template | Jump if |
|---|---|---|---|
| 123 | JMP | `1010011 -:1 I:4 off:20` | always |
| 124 | JZ0, JO0 | `1010100 S:2 00z off:20` | bit 0 of S = z (z = 0 for JZ, 1 for JO) |
| 124 | JZ52, JO52 | `1010100 S:2 01z off:20` | bit 52 of S = z: sign of a floating number |
| 124 | JZ63, JO63 | `1010100 S:2 10z off:20` | bit 63 of S = z |
| 124 | JZ31, JO31 | `1010100 S:2 11z off:20` | bit 31 of S = z: sign of an integer |
| 125 | JINE, JIEQ | `1010101 z I:4 off:20` | I ≠ 0 (z = 0), I = 0 (z = 1) |
| 126 | JIGE, JILT | `1010110 z I:4 off:20` | I ≥ 0 (z = 0), I < 0 (z = 1) |
| 127 | JILE, JIGT | `1010111 z I:4 off:20` | I ≤ 0 (z = 0), I > 0 (z = 1) |

Interrupts: DTYPE, SEGB.

**Switch.** JMP with I = 17 is a plain jump. With any other I it is a switch: the target is off + ⟨I⟩, and the instruction there must again be a JMP, otherwise SWITCH. A negative index causes NEGJ. So a switch is a table of JMP instructions, one per halfword.

### 11.2 Loops

| Code | Mnemonic | Template | Step | Continue while |
|---|---|---|---|---|
| 120 | LPD0 | `1010000 0 I:4 off:20` | I := I − 1 | I ≥ 0 |
| 120 | LPU0 | `1010000 1 I:4 off:20` | I := I + 1 | I ≤ 0 |
| 121 | LPD | `1010001 0 I:4 off:20` | I := I − 1 | I ≥ ⟨next I⟩ |
| 121 | LPU | `1010001 1 I:4 off:20` | I := I + 1 | I ≤ ⟨next I⟩ |
| 122 | LP | `1010010 0 I:4 off:20` | I := I + ⟨I + 2⟩ | see below |

These stand at the end of the loop: they change the index, compare the new value with the limit, and jump back or go on. "Next I" is the register with the following number; numbers wrap around after 17. LP takes the limit from register I + 1 and the step from I + 2. It continues while the index ≤ limit for a step ≥ 0, or while the index ≥ limit for a negative step. Interrupts: IOVF, DTYPE, SEGB.

### 11.3 Calls and blocks

| Code | Mnemonic | Template | Interrupts |
|---|---|---|---|
| 115 | CALL | `1001101 -:1 I:4 off:20` | NEGJ IOVF DTYPE SEGB STKB |
| 116 | RET | `1001110 -:12 001 -:10` | STKR |
| 114 | BLOCK | `1001100 1 -:9 mhi:15` | STKB |
| 116 | ENDB | `1001110 -:12 000 -:10` | STKR BLKEND |
| 114 | SAVE | `1001100 0 -:9 mhi:15` | STKB |

- **CALL** saves the return address, LEV, XMODE and SIT.B on the stack (§12) and jumps. SIT.B becomes 1. With I ≠ 17 the target is a switch, as for JMP.
- **RET** restores saved state until the return address comes back. It works from inside a block too: open blocks of the procedure are closed on the way.
- **BLOCK** opens a new register context. It saves the A and D registers that are both named in its mask and marked as used in SMASK. It always saves SMASK, the R window, VMODE, bits 3–0 of IBLK, and SIT. Then it adds its mask to SMASK and clears SIT.B and SIT.N.
- **ENDB** restores state until SMASK comes back, that is, up to the matching BLOCK. If it meets a return address first, the nesting is wrong: BLKEND.
- **SAVE** saves exactly the registers of its mask. The next ENDB or RET restores them.

The usual procedure is: CALL; BLOCK naming all A and D registers that the procedure changes; RWS; body; RET. The registers for a result must not be in the mask.

BLOCK, SAVE and SMSET (§11.5) have a second halfword, `mlo:29 -:3`. The mask has 44 bits: mhi holds bits 43–29, mlo bits 28–0.

| Mask bits | 43–28 | 27–0 |
|---|---|---|
| Registers | A0 … A17 | D0 … D33 |

### 11.4 R window

| Code | Mnemonic | Template | Operation |
|---|---|---|---|
| 112 | RWL | `1001010 -:10 00000 -:3 lim:7` | RLIM := lim |
| 112 | RWB | `1001010 -:3 base:7 00001 -:3 lim:7` | RBASE := base, RLIM := lim |
| 112 | RWS | `1001010 -:3 base:7 00010 -:3 lim:7` | RBASE := RBASE + RLIM − base, RLIM := lim |

For N registers lim = N + 3. RWS moves to the window of a called procedure. The new window overlaps the old one by base − 3 registers: the caller's last registers become the callee's R4, R5, … Use them for parameters and results. With base = 3 there is no overlap. Interrupt: WIN.

There is no instruction to move the window back; ENDB and RET restore it.

### 11.5 SMASK

| Code | Mnemonic | Template | Operation |
|---|---|---|---|
| 113 | SMSET | `1001011 0 -:9 mhi:15` | SMASK := mask |

The second halfword is the same as in BLOCK. Level 0 only: PRIV.

### 11.6 Intermodule jump

| Code | Mnemonic | First halfword | Second |
|---|---|---|---|
| 104 17 | XCALL | `1000100 B:1 000000010 01111 10 000 11101` | address of an entry label |

1. The label is read from a segment of type 12. LEV ≤ entry level is checked: PROT.
2. The return address, LEV, XMODE, SIT.B, D34 and D35 are saved on the stack. SIT.B becomes 1.
3. D35, D34, XMODE, LEV and IA are loaded from the label (§5.8).

RET returns as from CALL. Interrupts: IOVF DTYPE SEGB STKB PROT.

### 11.7 Situations

A situation is an exception with a number from 0 to 14. A block can set handlers for the situations 0 … N − 1.

![Search for the handler of situation 1.](figures/situations.svg)

| Code | Mnemonic | Template | Interrupts |
|---|---|---|---|
| 117 | SITSET | `1001111 -:1 ksit:4 off:20` | |
| 116 | RAISE | `1001110 -:1 nsit:4 -:5 lev:2 010 -:10` | PRIV STKR DTYPE SEGB |

- **SITSET** puts the number of handlers N and the address of their switch into SIT. The switch is a table of JMP instructions. While SIT.B = 1, that is between a call and BLOCK, SITSET does nothing.
- **RAISE** raises situation `nsit` with level `lev`. LEV must not exceed lev: PRIV. If the current context has SIT.B = 0, SIT.N > nsit and LEV ≤ lev, control goes to JMP number nsit in the switch. Otherwise saved state is restored from the stack, one save area after another, until a context satisfies all three conditions.
- When the handler starts, SIT.N is 0, so a situation raised in the handler goes to an outer context.
- If a table entry is not a JMP, the interrupt SWITCH follows.

## 12. Hardware stack

The stack lies in the segment of D36. STKX is the index of the first free word; the stack grows to higher addresses. The first words of the segment are reserved for vector interrupts, and the segment must start at a physical address that is a multiple of 128.

![Stack segment and a complete save area.](figures/stack.svg)

### 12.1 Save areas

Each save operation writes one **save area**. Its last word, at the top, is the **save mask**, which tells which registers are there. Registers are written in the order of mask bits from left to right, bit 63 first; words for zero bits are left out. The largest area has 50 words, the smallest has the mask only.

![Save mask and the words that hold control registers.](figures/save_words.svg)

| Mask bit | Saved |
|---|---|
| 63 | IA, LEV, XMODE, SIT.B, SWF and two flags of the interrupted instruction |
| 62 | SMASK |
| 61 | SIT, RBASE, RLIM, VMODE, IBLK bits 3–0 |
| 60 | flag: restore reads the area, but does not change registers |
| 55–40 | A0 … A17 |
| 39–12 | D0 … D33 |
| 11, 10 | D34, D35 |
| 0 | flag: interrupt instead of restore |

D36 and D37 are never saved. Hardware always writes flags 60 and 0 as zeros. The operating system may set them later in memory. With flag 0 set, a restore stops before this area and causes STKR.

### 12.2 Masks of the operations

| Operation | Mask bits |
|---|---|
| CALL | 63 |
| XCALL, interrupt | 63, 11, 10 |
| SAVE | A and D bits of the instruction |
| BLOCK | 62, 61, and the instruction mask AND SMASK |

### 12.3 Restore

A restore takes areas from the top until its end condition holds:

| Operation | Ends after an area with |
|---|---|
| ENDB | bit 62 |
| RET | bit 63 |
| RAISE | a context that handles the situation |

If a save goes beyond the end of the segment, it is completed there, and then STKB follows. So the stack segment must be a part of a larger free area.

### 12.4 SMASK

SMASK has a 1 for each A and D register that holds a live value of some open block. BLOCK saves a register only if it is in SMASK, and then marks its own registers. A compiler therefore only lists the registers that a block changes, and does not need to know what the callers use.

## 13. Synchronization

### 13.1 What the hardware does not see

Hardware orders operations that depend on each other through **registers**, and scalar loads and stores through memory. For vectors it compares only the address of the **first component** of the result of one vector operator with the first components of the operands of the next one. The program must take care of:

- overlap of vectors other than in the first component;
- any overlap with a vector sort or an exchange;
- scalar access to memory used by a running vector operation;
- data shared by the two scalar units, or by several MKPs.

| To wait for | Use |
|---|---|
| vector operators of this unit | WAIT, or VSEQ mode |
| a sort or an exchange | its semaphore, or WAIT |
| another scalar unit or MKP | a semaphore |

### 13.2 WAIT and special waits (101)

`1000001 -:10 00000 -:5 mask:5`

| Mask bit | Wait for |
|---|---|
| 0–1 | scalar operations and transfers between memory and registers |
| 2 | vector operators |
| 3–4 | vector sorts and exchanges |

Fetching stops until the selected operations of this scalar unit are finished. WAIT with the mask 00011 is required before moves between A and control registers, and before loading D35.

### 13.3 Processor control (101)

Template: `1000001 -:10 sub:5 -:10`

| Sub | Mnemonic | Operation | Level |
|---|---|---|---|
| 01 | HALT | stop this processor | 0 |
| 02 | INTS | interrupt this processor (INTR.SELF) | 0–3 |
| 03 | RUN2 | start the other processor, if stopped | 0 |
| 04 | HALT2 | stop the other processor | 0 |
| 05 | INT2 | send the interrupt XINT.SIGNAL to the other processor | 0 |
| 06 | VSECB | begin a vector section | 0–3 |
| 07 | VSECE | end a vector section | 0–3 |
| 10 | VSEQ | run vector operators strictly one after another | 0–3 |
| 11 | VPAR | allow overlap of vector operators | 0–3 |
| 12 | CLRIB | clear the instruction buffer | 0 |

An instruction processor is running, waiting (in WAIT or for a resource) or stopped. An interrupt for a stopped processor is kept until it is started. After a reset a processor starts at physical address 0.

### 13.4 Semaphores (104)

| Mnemonic | Halfwords |
|---|---|
| SEMCL | `1000100 B:1 -:9 01000 10 0 0111100` |
| | address of the semaphore |
| | `1010011 1 1111 start:20` |
| | `1000100 B:1 -:9 10000 10 1 0111100` |
| | address of the semaphore, the same |
| SEMOP | `1000100 B:1 -:9 10000 10 0 0111100` |
| | address of the semaphore |

- **SEMCL** closes a semaphore. If it is already closed, the instruction repeats until somebody opens it, with a period of about 20 cycles. The third halfword is a jump, and `start` must be the offset of the SEMCL instruction itself. If bit 62 of the semaphore was 1, the interrupt SEMF follows after closing, unless IBLK.NOSEM is set.
- **SEMOP** sets bit 63 to 0 and leaves the other bits.

The change of a semaphore cannot be divided by an operation of the other processor. External interrupts are blocked during it. Interrupts: IOVF DTYPE SEGB PROT, and SEMF for SEMCL.

### 13.5 Vector modes

**Overlap.** Normally the vector unit runs several vector operators at the same time. VSEQ makes each operator of this scalar unit start after the previous one has finished; VPAR returns to overlap. Bit IBLK.VSEQ set by level 0 forces the sequential mode.

**Vector section.** Between VSECB and VSECE the vector unit serves only this scalar unit. Otherwise it takes operators from both units in turn. Level 0 can block this with IBLK.NOVSEC. The two scalar units must not ask for a section at the same time; the operating system has to see to it.

Both modes are bits of VMODE, so BLOCK saves them, and leaving the block restores them.

## 14. Vector operators

![Vector unit.](figures/vector_unit.svg)

A vector operator computes one result vector from a formula, for example r := (a + b) · abs c − d · e. It is a sequence of vector instructions, one halfword each. Vectors flow from memory through the pipelines back to memory; there are no vector registers. Intermediate vectors exist only inside the operator.

### 14.1 Instructions

| Code | Mnemonic | Template | Meaning |
|---|---|---|---|
| 105 | VBEG | `1000101 0 I:4 -:5 00000 00 -:8` | begin; I = number of components − 1 |
| 134 | VLD | `1011100 B:1 A:4 D:5 00000 -:2 0 R:7` | read a vector from memory |
| 134 | VLDP | `1011100 B:1 A:4 D:5 00000 -:2 1 R:7` | read a packed vector |
| 130 | VUN.*op* | `1011000 -:10 op:5 T:2 -:8` | unary operation |
| 131 | VRED.*op* | `1011001 -:10 op:5 T:2 -:8` | longitudinal operation |
| 136 | VBM.*op* | `1011110 B:1 A:4 D:5 op:5 T:2 h:1 R:7` | binary; right operand from memory |
| 133 | VBR.*op* | `1011011 -:10 op:5 T:2 -:1 R:7` | binary; right operand is a packed vector from R4–R177 |
| 132 | VBI.*op* | `1011010 -:10 op:5 T:2 -:6 V:2` | binary; operands selected by V |
| 134 | VST | `1011100 B:1 A:4 D:5 10000 -:2 0 R:7` | write the result vector |
| 134 | VSTS | `1011100 B:1 A:4 D:5 10000 -:2 1 R:7` | write the one-word result of a longitudinal operation |
| 134 | VSTM | `1011100 B:1 A:4 D:5 10010 -:2 0 R:7` | write a mask made by VRED.MASK |

Fields A, D, B, R and H address the vector as in §6.5. A negative length causes VLEN. Instructions with an R field cause RNUM; those with a memory vector also IOVF DTYPE SEGB PROT. UNDEFINED components that reach memory set INTR.UNDEF.

**Node type T** tells where the (left) operand comes from and where the result goes:

| T | Left or only operand | Result |
|---|---|---|
| 0 | last intermediate vector | intermediate |
| 1 | last intermediate vector | to memory |
| 2 | vector read by the preceding VLD | intermediate |
| 3 | vector read by the preceding VLD | to memory |

**Operand choice V** in VBI. t is the last intermediate vector:

| V | Left | Right | With T |
|---|---|---|---|
| 0 | the preceding vector (read or t) | the same vector | 0–3 |
| 1 | the one before t | t | 0, 1 |
| 2 | two before t | t | 0, 1 |

### 14.2 Operation codes

The component operations are those of §8, with a 5-bit code in bits 14–10.

Binary, for codes 132, 133 and 136:

| Op | Mnemonic | Op | Mnemonic | Op | Mnemonic | Op | Mnemonic |
|---|---|---|---|---|---|---|---|
| 00 | RISUB | 07 | RFDIV | 16 | FADDM | 27 | AND |
| 01 | RFSUB | 10 | IMUL | 17 | BADDC | 32 | ANDL |
| 02 | RFSUBM | 11 | FSUB | 22 | RANDL | 33 | ANDNL |
| 03 | RBSUB | 12 | FSUBM | 23 | RANDNL | 34 | SHL |
| 04 | ISUB | 13 | BSUB | 24 | RSHL | 35 | SHR |
| 05 | FMUL | 14 | FADD | 25 | RSHR | 36 | OR |
| 06 | FDIV | 15 | BADD | 26 | XOR | 37 | IADD |

Unary, for code 130:

| Op | Mnemonic | Op | Mnemonic | Op | Mnemonic |
|---|---|---|---|---|---|
| 01 | FINT | 23 | FNEZ | 32 | NOT |
| 02 | FTOI | 24 | FGEZ | 33 | LNOT |
| 03 | ITOF | 25 | FLTZ | 34 | FNEG |
| 06 | MOV | 26 | FLEZ | 35 | FABS |
| 20 | BEQZ | 27 | FGTZ | 36 | CLZ |
| 21 | BNEZ | 30 | ISUND | 37 | POP |
| 22 | FEQZ | 31 | ISDEF |  |  |

MOV copies the vector without change.

Longitudinal, for code 131:

| Op | Mnemonic | Result |
|---|---|---|
| 00 | FADD | sum of all components |
| 01 | FADDM | sum of their absolute values |
| 02 | AND | AND of all components |
| 03 | OR | OR of all components |
| 04 | BADD | binary sum |
| 05 | BADDC | binary sum with end-around carry |
| 37 | MASK | bits 0 of the components packed into a mask |

The first six give one word: finish with VSTS. MASK gives (n + 63) div 64 words: finish with VSTM.

The order of addition in a longitudinal sum is not left to right: the pipeline forms several partial sums and adds them at the end. The result may differ from a scalar loop in the last bits.

**Write control**, for codes 132 and 136 only. The left operand is written to memory, except the components for which the right operand, a logical vector, has a given value. These words of the result keep their old value.

| Op | Mnemonic | Not written where the logical value is |
|---|---|---|
| 30 | WF | false |
| 31 | WT | true |
| 20 | RWF | false; the logical vector is the left operand |
| 21 | RWT | true; the logical vector is the left operand |

### 14.3 Rules

1. An operator starts with VBEG, then VLD or VLDP.
2. It has at most 6 input vectors and 5 operations. At most two inputs come from R registers, and these only as right operands.
3. Each VLD is followed at once by the instruction that uses the vector.
4. Between the instruction that makes an intermediate vector and the one that uses it, at most two others may make intermediate vectors.
5. A vector can be used twice only in the very next instruction, by VBI with V = 0.
6. A longitudinal or write control operation can only be the last operation, with T = 1 or 3.
7. The operator ends with VST, VSTS or VSTM. The operation before it has T = 1 or 3.

If a formula does not fit because its operands come in the wrong order, use a reverse operation (RFSUB for FSUB) or exchange the operands.

![Vector operator as a graph and as instructions. The numbers at the nodes are instruction numbers.](figures/vector_graph.svg)

### 14.4 Speed

The vector unit runs two operators at full speed if together they have at most 6 operations, no more than two for the same kind of pipeline, and at most 6 vectors read from memory and 2 written. Three or more operations of one kind in an operator share the two pipelines in portions of 16 components.

Resources of each kind are handed out in turn. If a long operator holds one, the next ones in turn may wait, although others are free.

## 15. Vector sorts and exchange

These run in the vector sort unit and in the system channel adapter, in parallel with the instruction stream. Both use code 105 and have the same structure:

1. Command halfword: `1000101 B I:4 -:5 sub:5 VO -:8`. I holds the number of components − 1. VO = 01 is a sort, 10 an exchange.
2. Address halfword of a semaphore. B belongs to this address.
3. Vector halfwords in the format of code 134 (§14.1), with codes in field op as given below.

At the end the hardware **opens the semaphore**. On an error it also sets bit 62 and puts a code into the low bits. The program must close the semaphore before it starts the operation. To wait for the end, close it again; bit 62 then turns an error into the interrupt SEMF.

Interrupts at the start: RNUM IOVF DTYPE SEGB PROT; PRIV for exchanges of level 0.

### 15.1 Sorts

| Sub | Mnemonic | Vector halfwords, in order (op, H) | Operation |
|---|---|---|---|
| 00 | VMOV | read 00; write 20 | copy; steps may differ |
| 01 | VPACK | mask 02 or 06; read 00; write 20 | selected components, written densely |
| 02 | VUNPK | mask; read 00; write 20 | components read densely, written to selected places |
| 03 | VMRG | mask; read 00; write 20 | selected components, written to the same places |
| 04 | VGATH | offsets 00 or 01; set 10, H = 1; set 00, H = 1; write 20 | w[i] := set[offset[i]] |
| 05 | VSCAT | offsets 00 or 01; read 00; set 10, H = 1; set 20, H = 1 | set[offset[i]] := v[i] |

- **Mask.** op = 02 (binary 00010) selects components with mask bit 0; op = 06 (binary 00110) those with mask bit 1.
- **Offsets.** op = 00: offsets are in the right halves of the words; op = 01: in the left halves.
- **Set** is the memory area addressed by offsets. It is described twice, and the two halfwords must be equal except for op. Its base is ⟨I⟩ + offset from R; the offsets may be negative, but each address must lie inside the segment. A violation ends the operation with an error in the semaphore.
- Places that are not selected keep their old values.

Mask and offset vectors must have step 1.

### 15.2 Exchange with the system channel

All have two vector halfwords: read (op 00) and write (op 20).

| Sub | Mnemonic | Operation | Level |
|---|---|---|---|
| 02 | XMOV | copy a vector between local memory and a memory on the channel, in either direction | 0–3 |
| 03 | XTEST | the same in a special test mode | 0–3 |
| 05 | XMSG | send an interrupt message | 0 |
| 06 | XSEM | send a vector that contains a semaphore to another MKP | 0–3 |
| 10 | XCTL | write a system control register of a node | 0 |
| 14 | XBUF | set the place of a message buffer | 0 |
| 15 | XCNT | correct the count of occupied words in a message buffer | 0 |
| 16 | XBLOCK | block reception into a message buffer | 0 |
| 17 | XOPEN | allow reception into a message buffer | 0 |

The vector on the channel needs a descriptor of type 11 (physical), the local one a local type.

**XSEM** opens a semaphore in another MKP together with data. Put the semaphore word last, so that it arrives after the data. For the semaphore alone send one word.

**Interrupt messages.** An MKP can have 8 message buffers in local memory, 1024 words each, at addresses that are multiples of 1024. XBUF sets one up in the blocked state; XOPEN opens it. A message has 1–16 words with step 1. In its first word the sender puts its node number into bits 55–50 and the number of words − 1 into bits 59–56. The write vector names the buffer: address m is buffer m of the receiver.

While a buffer is not empty, bit XINT.M*m* is 1 in both scalar units of the receiver. After reading a message the program frees its words with XCNT. The buffer is used as a ring. A full or blocked buffer refuses messages, and the sender sees this in its semaphore.

**Values in addresses.** For XCTL, XBUF and XCNT the information is the *address* of the read vector, not the word there: the new register value, the start of the buffer, the correction. The address of the write vector is the number of the register or buffer. Both steps are 0 and the length is one word (I = 0). XBLOCK and XOPEN use only the write address.

## 16. Interrupts

An interrupt is an intermodule jump through the entry label at physical address IVEC. It saves the same state as XCALL; the entry level is not checked. The cause stays in INTR, the details in IBLK. The routine ends with RET.

The processor is then in **interrupt mode**: external interrupts and some others are blocked. An interrupt that cannot be blocked now makes the processor hang; the other processor sees HWIP2. Writing IBLK ends the interrupt mode, so the routine should do that early, after reading the causes.

Vector operations that already run continue during the interrupt. IBLK.SYNC makes the interrupt wait for them.

### 16.1 Causes: INTR

| Bit | Name | Original | Cause |
|---|---|---|---|
| 0 | EXT | ВНПР | external interrupt: some bit of XINT is 1 and not blocked in XBLK |
| 1 | SELF | ПРСЕБЯ | instruction INTS |
| 2 | MODE | ПРРВК | execution mode in XMODE |
| 3 | WIN | КРБГ | R window beyond the register file |
| 4 | DTYPE | КТД | wrong descriptor type |
| 5 | SEGB | ГСЕГ | address outside the segment, or segment outside the partition |
| 6 | STKR | ВОЗСТЕК | restore met a save mask with bit 0 set |
| 7 | STKB | ГСТК | save beyond the end of the stack segment |
| 8 | HANG | ЗПК | processor hung |
| 9 | SWITCH | КПЕРЕКЛ | switch element is not a JMP |
| 10 | NEGJ | КИПЕР | negative index in a switch |
| 11 | RNUM | КИНР | R number outside the register file |
| 12 | SEMF | КСЕМ | closed a semaphore with bit 62 set |
| 13 | VLEN | КДЛВ | negative vector length |
| 14 | PRIV | ПКОМ | level 0 operation at level 1–3 |
| 15 | VSEGB | ГСЕГВ | address outside the segment in a vector operation |
| 16 | IOVF | ПИН | overflow of an index or an indexed offset |
| 17 | UNDEF | НЕОПР | result UNDEFINED |
| 18 | PROT | КЗАЩ | access forbidden by level |
| 19 | BLKEND | КВОССТ | ENDB met a return address |
| 20 | HWFU | АВФУ | hardware fault: processing unit, scalar operation |
| 21 | HWIP | АВПК | fault: this instruction processor |
| 22, 23 | HWVW0, HWVW1 | АВГЗ0, АВГЗ1 | fault: vector operator on write line 0 or 1 |
| 24 | HWIP2 | АВПКС | fault: the other instruction processor |
| 25 | HWSORT | АВБВС | fault: vector sort unit |
| 26 | HWCH | АВАСК | fault: channel adapter, operation of this processor |
| 27 | HWCHG | АВАСКО | fault: channel adapter, general |

Bit 0 is not stored; it follows XINT and XBLK. Reading INTR clears the other bits.

### 16.2 Blocking and details: IBLK

| Bit | Name | Original | Meaning |
|---|---|---|---|
| 0 | NOUND | БНЕОПР | block UNDEF |
| 1 | NOSEM | БКСЕМ | block SEMF |
| 2 | NOEXT | БВНПР | block EXT |
| 3 | HANGM | РЗАВИС | external interrupts are blocked; any other interrupt hangs the processor |
| 4 | VINT | БПРВЕК | controls the interruption of vector operators |
| 5 | NOVSEC | РВУ | ignore the vector section mode |
| 6 | VSEQ | БСВО | force sequential vector operators |
| 7–11 | | БАВФУ, БАВГЗ, БАВАСК, БАВБВС, БАВПКС | block HWFU; HWVW0–1; HWCH and HWCHG; HWSORT; HWIP2 |
| 12 | SYNC | РСПРЕР | finish all started operations before an interrupt |
| 13 | ECC | РКОРР | control of single error correction |
| 16 | WR | ПЗАП | the access was a write |
| 17 | SWJ | ППКЛ | indexed JMP or CALL |
| 18 | IOP | ПОН | index arithmetic (else address) |
| 19 | XJ | ПМП | intermodule jump |
| 20 | VTOP | ПВФ | conversion to a physical descriptor |
| 21 | LINK | ПЗС | access to the link area |
| 22 | STAGE | ПЭК | 0 before, 1 after the memory access |
| 27–23 | DNUM | Д | number of the D register |

Bits 27–16 describe the last interrupt that has details. Software cannot write them.

A 1 blocks. A cause that was blocked stays in INTR, and the interrupt follows when the block is removed. IBLK bits 3–0 are saved by BLOCK, so ENDB, RET and RAISE can remove a block as well.

### 16.3 External interrupts: XINT and XBLK

| Bit | Name | Original | Source |
|---|---|---|---|
| 0 | TIMER | ТАЙМЕР | timer reached 0 |
| 1 | SIGNAL | СИГНАЛ | INT2 of the other processor |
| 2 | CONSOLE | ПУЛЬТ | console computer |
| 3–10 | M0–M7 | БВ0–БВ7 | message buffers |
| 11 | CMPR | ФНОМР | R number comparison |
| 12 | CMPM | ФАЛП | memory address comparison |
| 13 | CMPI | ФАКОМ | instruction address comparison |

XBLK has the same layout; a 1 blocks. Bits 1, 2 and 11–13 are cleared by reading XINT. The others last as long as their reason.

### 16.4 Timer and comparison registers

TIMER loses 1 every cycle and stops at 0. It is written in units of 64 cycles. The shortest interval, written as 0, is 0.63 µs, the longest about 160 s.

The comparison registers are for debuggers. In CMPM bit 24 selects reads and bit 23 writes; only one of them may be 1. In CMPR bit 27 of A is 0 for reads and 1 for writes of the R register.

## 17. Programming notes

- **Waits.** WAIT 00011 before any instruction of code 102 and before a load of D35.
- **Moved code.** After code is moved or replaced in memory, use CLRIB. A jump to the next instruction drops the prefetched instruction words.
- **Short loops.** The instruction buffer holds 64 words in 8 groups of 8 consecutive words. A loop that fits, up to 256 short instructions, runs without fetching from memory.
- **Four streams.** A scalar unit starts one accumulator operation every 2 cycles, but a result takes 14. Interleave up to four independent computations in S0–S3. S0 has the highest priority.
- **Window size.** Count registers from 4: N registers need RLIM = N + 3.
- **Two-step pointers.** Reaching an object through a chain of descriptors needs one D load per step. Keep often used descriptors in D registers after MOVDP.
- **Blocking a D register.** Put 0 into unused D registers with IMM.D. A wrong access then causes DTYPE.
- **Portable limits.** First machines have 2M words of memory. Physical addresses beyond the real memory cause a hardware interrupt.

**Operations of level 0:** HALT, RUN2, HALT2, INT2, CLRIB; all WR except WR.IBLK4; SMSET; XMSG, XCTL, XBUF, XCNT, XBLOCK, XOPEN; writing D34–D37; loading a physical descriptor from memory or R.

## 18. Examples

These fragments are ours, not from the book. They were assembled and decoded back with a table of the templates of this document; there was no machine or simulator to run them. The first column is the halfword offset in octal, with L or R for the left or right 16-bit element. The second is the element in hexadecimal. In the operands, register numbers are octal, other numbers decimal.

### 18.1 Scalar expression

Word 5 of the link area holds a virtual descriptor of a segment with x, y, z in words 0–2. Compute (x + y) · z and store it in word 3.

```
00   88002200            LD.D   D0, #1, 5(D34)      ; virtual descriptor
01   00FE0005
02   92000A00            MOVDP  D0, D0              ; make it physical
03   88012004            LD.R   R4, #3, 0(D0)       ; x, y, z
04   00F00000
05L  3E04                MOVRS  S0, R4              ; S0 := x
05R  2805                FADD   S0, R5              ; S0 := x + y
06L  0A06                FMUL   S0, R6              ; S0 := (x + y) · z
06R  3C07                MOVSR  R7, S0
07   88006007            ST.R   R7, #1, 3(D0)       ; store the result
10   00F00003
```

### 18.2 Loop

Sum of 100 numbers from the segment in D0.

```
00   90F08363            QUO.C  I1, I17 + 99        ; I1 := 99
01L  3A00                MOVCS  S0, 0               ; sum := 0
01R  0000                NOP                        ; fill the halfword
02   88002004     loop:  LD.R   R4, #1, 0(D0,I1)    ; R4 := a[I1]
03   00100000
04L  2804                FADD   S0, R4
04R  0000                NOP
05   A0100002            LPD0   I1, loop            ; again while I1 ≥ 0
```

### 18.3 Byte of an array

D0 has an array of bytes, 8 in a word, numbered from the left. Load byte number I1 into S0.

```
00   90113300            QUO.C  I2, (I1 + 0) / 8    ; word index
01   9111B300            REM.C  I3, (I1 + 0) / 8    ; (I1 mod 8) · 8 = shift
02   88002004            LD.R   R4, #1, 0(D0,I2)    ; the word with the byte
03   00200000
04   90380405            MOVAR  R5, A3
05L  3E04                MOVRS  S0, R4
05R  6805                SHL    S0, R5              ; byte to the left edge
06L  1A38                SHRC   S0, 56              ; and to the right edge
06R  0000                NOP
```

### 18.4 Procedure

A procedure that changes A0, A1 and D0, takes four parameters in R registers and needs ten registers. The caller has the parameters in the last four registers of its window.

```
00   9AF00008            CALL   sub                 ; save IA, LEV, XMODE; jump
                         …
10   99006000     sub:   BLOCK  A0, A1, D0          ; open a context
11   40000000
12   9403880D            RWS    7, 13               ; new window R4–R15
                         …                          ; body; result left in R4
20   9C000400            RET                        ; restore the caller
```

### 18.5 Vector operator

r := (a + b) · abs c − d · e for vectors of 100 components at the start of the segments in D0–D4; the result goes to the segment in D5. This is the graph of §14.3.

```
00   90F00363            QUO.C  I0, I17 + 99        ; length − 1
01   8A000000            VBEG   I0
02   B8F00001            VLD    D0, R1              ; a: offset 0, step 1
03   BCF0B201            VBM.FADD  D1, R1, T=2      ; t1 := a + b
04   B8F10001            VLD    D2, R1              ; c
05   B0007600            VUN.FABS  T=2              ; t2 := |c|
06   B4001401            VBI.FMUL  T=0, V=1         ; t3 := t1 · t2
07   B8F18001            VLD    D3, R1              ; d
10   BCF21601            VBM.FMUL  D4, R1, T=2      ; t4 := d · e
11   B4002501            VBI.FSUB  T=1, V=1         ; t3 − t4, to be written
12   B8F2C001            VST    D5, R1              ; r
13   82000004            WAIT   mask=00100          ; until r is complete
```

### 18.6 Sort with a semaphore

Collect the components of the vector in D0 that are marked in the mask in D1, and write them to D2. I0 is the number of components − 1. Word 16 of the link area is a semaphore, open at the start.

```
00   8800223C     first: SEMCL  16(D34)             ; close the semaphore
01   00FE0010
02   A7F00000
03   880042BC
04   00FE0010
05   8A000500            VPACK  I0, 16(D34), y=1    ; mask D1, from D0, to D2
06   00FE0010
07   B8F09801
10   B8F00001
11   B8F14001
                         …                          ; other work
20   8800223C     again: SEMCL  16(D34)             ; wait until the sort opens it
21   00FE0010
22   A7F00010
23   880042BC
24   00FE0010
25   8800423C            SEMOP  16(D34)             ; leave it open
26   00FE0010
```

## Appendix A. Instruction index

Codes and sub-codes are octal. The sub-code is the field in bits 14–10 where there is one; otherwise it is the value that tells the variants apart: the leftmost bit after the code for 113, 114, 120–122 and 125–127, bits 12–10 for 116, bits 22–20 for 124. For 102 it is sub/s, for 110 O/T, for 134 op/H, and for 105 VO/sub. An asterisk marks the special forms of code 104. "Level 0" means that the instruction is privileged.

| Code | Sub | Mnemonic | Name | Original name | Level |
|-------|---------|------------|------------------------------------------|----------------------------------------------------------------------|--------|
| 000 |  | NOP | no operation | Нет операции | 0–3 |
| 001 |  | RFSUB | reverse subtract | Вычитание обратное | 0–3 |
| 002 |  | RFSUBM | reverse subtract magnitudes | Вычитание модулей обратное | 0–3 |
| 003 |  | RBSUB | reverse binary subtract | Вычитание двоичных чисел обратное | 0–3 |
| 005 |  | FMUL | multiply | Умножение | 0–3 |
| 006 |  | FDIV | divide | Деление | 0–3 |
| 007 |  | RFDIV | reverse divide | Деление обратное | 0–3 |
| 011 |  | FINT | integer part, floating | Целая часть в формате числа с плавающей точкой | 0–3 |
| 012 |  | FTOI | integer part, integer | Целая часть в словном формате целого | 0–3 |
| 013 |  | ITOF | integer to floating | Преобразование целого числа в число с плавающей точкой | 0–3 |
| 014 |  | SHLC | shift left by constant | Сдвиг влево по константе | 0–3 |
| 015 |  | SHRC | shift right by constant | Сдвиг вправо по константе | 0–3 |
| 021 |  | FSUB | subtract | Вычитание | 0–3 |
| 022 |  | FSUBM | subtract magnitudes | Вычитание модулей | 0–3 |
| 023 |  | BSUB | binary subtract | Вычитание двоичных чисел | 0–3 |
| 024 |  | FADD | add | Сложение | 0–3 |
| 025 |  | BADD | binary add | Сложение двоичных чисел | 0–3 |
| 026 |  | FADDM | add magnitudes | Сложение модулей | 0–3 |
| 027 |  | BADDC | binary add, cyclic | Сложение двоичных чисел циклическое | 0–3 |
| 030 |  | RISUB | reverse integer subtract | Вычитание целых чисел обратное | 0–3 |
| 031 |  | ISUB | integer subtract | Вычитание целых чисел | 0–3 |
| 032 |  | IMUL | integer multiply | Умножение целых чисел | 0–3 |
| 033 |  | IADD | integer add | Сложение целых чисел | 0–3 |
| 035 |  | MOVCS | constant to S | Пересылка константы в С-регистр | 0–3 |
| 036 |  | MOVSR | S to R | Пересылка из С-регистра в Р-регистр | 0–3 |
| 037 |  | MOVRS | R or S to S | Пересылка из Р-регистра в С-регистр | 0–3 |
| 042 |  | RANDL | reverse AND with logical value | Логическое умножение на логическое значение обратное | 0–3 |
| 043 |  | RANDNL | reverse AND with negated logical value | Логическое умножение на отрицание логического значения обратное | 0–3 |
| 044 |  | RSHL | reverse shift left | Сдвиг влево обратный | 0–3 |
| 045 |  | RSHR | reverse shift right | Сдвиг вправо обратный | 0–3 |
| 046 |  | XOR | exclusive OR | Неэквивалентность | 0–3 |
| 047 |  | AND | AND | Логическое умножение | 0–3 |
| 050 |  | BEQZ | bit set is zero | Выработка логического значения сравнением с нулевым битовым набором | 0–3 |
| 051 |  | BNEZ | bit set is not zero | Выработка логического значения сравнением с ненулевым битовым набором | 0–3 |
| 052 |  | FEQZ | number = 0 | Выработка логического значения по условию «равно 0» | 0–3 |
| 053 |  | FNEZ | number ≠ 0 | Выработка логического значения по условию «не равно 0» | 0–3 |
| 054 |  | FGEZ | number ≥ 0 | Выработка логического значения по условию «больше или равно 0» | 0–3 |
| 055 |  | FLTZ | number < 0 | Выработка логического значения по условию «меньше 0» | 0–3 |
| 056 |  | FLEZ | number ≤ 0 | Выработка логического значения по условию «меньше или равно 0» | 0–3 |
| 057 |  | FGTZ | number > 0 | Выработка логического значения по условию «больше 0» | 0–3 |
| 062 |  | ANDL | AND with logical value | Логическое умножение на логическое значение | 0–3 |
| 063 |  | ANDNL | AND with negated logical value | Логическое умножение на отрицание логического значения | 0–3 |
| 064 |  | SHL | shift left | Сдвиг влево | 0–3 |
| 065 |  | SHR | shift right | Сдвиг вправо | 0–3 |
| 066 |  | OR | OR | Логическое сложение | 0–3 |
| 070 |  | ISUND | is UNDEFINED | Выработка логического значения по совпадению со значением «НЕОПРЕДЕЛЕННОСТЬ» | 0–3 |
| 071 |  | ISDEF | is not UNDEFINED | Выработка логического значения по несовпадению со значением «НЕОПРЕДЕЛЕННОСТЬ» | 0–3 |
| 072 |  | NOT | NOT | Отрицание | 0–3 |
| 073 |  | LNOT | logical negation | Логическое отрицание | 0–3 |
| 074 |  | FNEG | change sign | Изменение знака числа | 0–3 |
| 075 |  | FABS | absolute value | Модуль числа с плавающей точкой | 0–3 |
| 076 |  | CLZ | number of the highest one | Вычисление номера старшей единицы | 0–3 |
| 077 |  | POP | number of ones | Вычисление числа единиц | 0–3 |
| 100 |  | NOPH | no operation, halfword | – | 0–3 |
| 101 | 00 | WAIT | wait for completion | Ожидать завершения операций | 0–3 |
| 101 | 01 | HALT | stop this processor | Остановить процессор команд | 0 |
| 101 | 02 | INTS | interrupt this processor | Прервать процессор команд | 0–3 |
| 101 | 03 | RUN2 | start the second processor | Запустить второй процессор команд | 0 |
| 101 | 04 | HALT2 | stop the second processor | Остановить второй процессор команд | 0 |
| 101 | 05 | INT2 | interrupt the second processor | Прервать второй процессор команд | 0 |
| 101 | 06 | VSECB | begin vector section | Начало векторного участка | 0–3 |
| 101 | 07 | VSECE | end vector section | Конец векторного участка | 0–3 |
| 101 | 10 | VSEQ | forbid overlap of vector operators | Блокировать совмещение векторных операторов | 0–3 |
| 101 | 11 | VPAR | allow overlap of vector operators | Разрешить совмещение векторных операторов | 0–3 |
| 101 | 12 | CLRIB | clear the instruction buffer | Гашение буфера команд | 0 |
| 102 | 00/0 | RD.STKX | STKX to A | Пересылка из регистра ИСТЕКА в А-регистр | 0–3 |
| 102 | 00/1 | RD.XBLK | XBLK to A | Пересылка из регистра РБЛВ в А-регистр | 0–3 |
| 102 | 01/0 | RD.IDENT | IDENT to A | Пересылка из регистров РЧДР, НПК и НМКП в А-регистр | 0–3 |
| 102 | 02/1 | RD.IBLK | IBLK to A | Пересылка из регистра РБЛ в А-регистр | 0–3 |
| 102 | 04/0 | RD.CMPM | CMPM to A | Пересылка из регистра РФАЛП в А-регистр | 0–3 |
| 102 | 06/0 | RD.RWIN | RWIN to A | Пересылка из регистров РБР, РГР и РФНОМР в А-регистр | 0–3 |
| 102 | 10/0 | RD.INTR | INTR to A | Пересылка из регистра РПР в А-регистр | 0–3 |
| 102 | 12/0 | RD.XINT | XINT to A | Пересылка из регистра РПРВ в А-регистр | 0–3 |
| 102 | 15/0 | RD.CMPI | CMPI to A | Пересылка из регистра РФАКОМ в А-регистр | 0–3 |
| 102 | 16/1 | RD.TIMER | TIMER to A | Пересылка из регистра ТАЙМЕР в А-регистр | 0–3 |
| 102 | 17/0 | RD.CLOCK | CLOCK to A | Пересылка из регистра ТАКТ в А-регистр | 0–3 |
| 102 | 20/0 | WR.STKX | A to STKX | Пересылка из А-регистра в регистр ИСТЕКА | 0 |
| 102 | 20/1 | WR.XBLK | A to XBLK | Пересылка из А-регистра в регистр РБЛВ | 0 |
| 102 | 21/0 | WR.IDENT | A to IDENT | Пересылка из А-регистра в регистры РЧДР, НПК и НМКП | 0 |
| 102 | 22/1 | WR.IBLK | A to IBLK | Пересылка из А-регистра в регистр РБЛ | 0 |
| 102 | 23/0 | WR.IBLK4 | A to IBLK bits 0–3 | Пересылка из А-регистра в 0-3-й разряды регистра РБЛ | 0–3 |
| 102 | 24/0 | WR.CMPM | A to CMPM | Пересылка из А-регистра в регистр РФАЛП | 0 |
| 102 | 26/1 | WR.RBASE | A to RBASE | Пересылка из А-регистра в регистр РБР | 0 |
| 102 | 27/0 | WR.RLIM | A to RLIM | Пересылка из А-регистра в регистр РГР | 0 |
| 102 | 27/1 | WR.CMPR | A to CMPR | Пересылка из А-регистра в регистр РФНОМР | 0 |
| 102 | 30/0 | WR.INTR | A to INTR | Пересылка из А-регистра в регистр РПР | 0 |
| 102 | 34/0 | WR.IVEC | A to IVEC | Пересылка из А-регистра в регистр РАМП | 0 |
| 102 | 35/0 | WR.CMPI | A to CMPI | Пересылка из А-регистра в регистр РФАКОМ | 0 |
| 102 | 36/1 | WR.TIMER | A to TIMER | Пересылка из А-регистра в регистр ТАЙМЕР | 0 |
| 102 | 37/0 | WR.CLOCK | A to CLOCK | Пересылка из А-регистра в регистр ТАКТ | 0 |
| 104 | 00 | LDL.R/A/D | load registers by address list | Пересылка из локальной памяти в регистры по списку адресов | 0–3 |
| 104 | 01 | REFL.R/A | form address references by list | Засылка в регистры адресных ссылок по списку адресов | 0–3 |
| 104 | 02 | IMML.R/A/D | load a list of immediates | Засылка в регистры списка непосредственных данных | 0–3 |
| 104 | 04 | DWORD.D | form one-word descriptors | Формирование дескрипторов в Д-регистрах | 0–3 |
| 104 | 05 | DLEN.D | form descriptors, new length | Формирование дескрипторов в Д-регистрах | 0–3 |
| 104 | 06 | DBASE.D | form descriptors, new start | Формирование дескрипторов в Д-регистрах | 0–3 |
| 104 | 10 | LD.R/A/D | load consecutive words | Пересылки из локальной памяти в регистры по адресу | 0–3 |
| 104 | 11 | REF.R/A | form consecutive address references | Засылка в регистры последовательности адресных ссылок | 0–3 |
| 104 | 12 | IMM.R/A/D | replicate one immediate | Засылка в регистры непосредственного данного | 0–3 |
| 104 | 20 | STL.R/A/D | store registers by address list | Пересылки из регистров в локальную память по списку адресов | 0–3 |
| 104 | 30 | ST.R/A/D | store consecutive words | Пересылки из регистров в локальную память по адресу | 0–3 |
| 104 | 10\* | SEMCL | close semaphore | Закрыть семафор | 0–3 |
| 104 | 20\* | SEMOP | open semaphore | Открыть семафор | 0–3 |
| 104 | 17\* | XCALL | intermodule jump | Межмодульный переход | 0–3 |
| 105 | 00 | VBEG | begin vector operator | Начало векторного оператора | 0–3 |
| 105 | 01/00 | VMOV | sort: simple move | Векторная сортировка. Простая пересылка | 0–3 |
| 105 | 01/01 | VPACK | sort: pack by mask | Векторная сортировка. Упаковка. Распаковка. Слияние | 0–3 |
| 105 | 01/02 | VUNPK | sort: unpack by mask | Векторная сортировка. Упаковка. Распаковка. Слияние | 0–3 |
| 105 | 01/03 | VMRG | sort: merge by mask | Векторная сортировка. Упаковка. Распаковка. Слияние | 0–3 |
| 105 | 01/04 | VGATH | sort: gather | Векторная сортировка. Сборка | 0–3 |
| 105 | 01/05 | VSCAT | sort: scatter | Векторная сортировка. Расстановка | 0–3 |
| 105 | 10/02 | XMOV | exchange: vector transfer | Обмен | 0–3 |
| 105 | 10/03 | XTEST | exchange: vector transfer, special mode | Обмен | 0–3 |
| 105 | 10/05 | XMSG | exchange: send an interrupt message | Обмен | 0 |
| 105 | 10/06 | XSEM | exchange: send a vector with a semaphore | Обмен | 0–3 |
| 105 | 10/10 | XCTL | exchange: write a system control register | Обмен | 0 |
| 105 | 10/14 | XBUF | exchange: form a message buffer | Обмен | 0 |
| 105 | 10/15 | XCNT | exchange: correct the occupied count | Обмен | 0 |
| 105 | 10/16 | XBLOCK | exchange: block a message buffer | Обмен | 0 |
| 105 | 10/17 | XOPEN | exchange: unblock a message buffer | Обмен | 0 |
| 110 | 0/0 | QUO.R | quotient, operand R | Выделение частного. Операнд – Р-регистр | 0–3 |
| 110 | 0/1 | QUO.I | quotient, operand I | Выделение частного. Операнд – И-регистр | 0–3 |
| 110 | 0/3 | QUO.C | quotient, operand constant | Выделение частного. Операнд – константа | 0–3 |
| 110 | 1/0 | REM.R | scaled remainder, operand R | Выделение остатка. Операнд – Р-регистр | 0–3 |
| 110 | 1/1 | REM.I | scaled remainder, operand I | Выделение остатка. Операнд – И-регистр | 0–3 |
| 110 | 1/3 | REM.C | scaled remainder, operand constant | Выделение остатка. Операнд – константа | 0–3 |
| 110 | R→A | MOVRA | R to A | Пересылка Р-регистр – А-регистр | 0–3 |
| 110 | A→R | MOVAR | A to R | Пересылка А-регистр – Р-регистр | 0–3 |
| 110 | A→A | MOVAA | A to A | Пересылка А-регистр – А-регистр | 0–3 |
| 111 | R→D | MOVRD | R to D | Пересылка Р-регистр – Д-регистр | 0–3 |
| 111 | D→D | MOVDD | D to D | Пересылка Д-регистр – Д-регистр | 0–3 |
| 111 | D→R | MOVDR | D to R | Пересылка Д-регистр – Р-регистр | 0–3 |
| 111 | D→D′ | MOVDP | D to D, virtual to physical | Пересылка Д-регистр – Д-регистр с преобразованием | 0–3 |
| 112 | 0 | RWL | set window limit | Засылка в РГР | 0–3 |
| 112 | 1 | RWB | set window base and limit | Засылка в РБР и РГР | 0–3 |
| 112 | 2 | RWS | shift window, set limit | Изменение РБР и засылка в РГР | 0–3 |
| 113 | 0 | SMSET | load SMASK | Засылка шкалы в РМС | 0 |
| 114 | 0 | SAVE | save registers by mask | Сохранение регистров по шкале | 0–3 |
| 114 | 1 | BLOCK | begin block | Начало блока | 0–3 |
| 115 |  | CALL | jump, saving the return address | Переход с сохранением адреса возврата | 0–3 |
| 116 | 0 | ENDB | end block | Конец блока | 0–3 |
| 116 | 1 | RET | return | Возврат | 0–3 |
| 116 | 2 | RAISE | raise a situation | Возбуждение ситуации | 0–3 |
| 117 |  | SITSET | load the situation register | Засылка в регистр ситуаций | 0–3 |
| 120 | 0 | LPD0 | loop, step −1, limit 0 | Конец цикла (шаг=−1, граница=0) | 0–3 |
| 120 | 1 | LPU0 | loop, step +1, limit 0 | Конец цикла (шаг=+1, граница=0) | 0–3 |
| 121 | 0 | LPD | loop, step −1 | Конец цикла (шаг=−1) | 0–3 |
| 121 | 1 | LPU | loop, step +1 | Конец цикла (шаг=+1) | 0–3 |
| 122 | 0 | LP | loop, general | Конец цикла (общий) | 0–3 |
| 123 |  | JMP | jump; indexed: switch | Переход | 0–3 |
| 124 | 0 | JZ0 | jump if S bit 0 = 0 | Переход по 0 в 0-м разряде С-регистра | 0–3 |
| 124 | 1 | JO0 | jump if S bit 0 = 1 | Переход по 1 в 0-м разряде С-регистра | 0–3 |
| 124 | 2 | JZ52 | jump if S bit 52 = 0 | Переход по 0 в 52-м разряде С-регистра | 0–3 |
| 124 | 3 | JO52 | jump if S bit 52 = 1 | Переход по 1 в 52-м разряде С-регистра | 0–3 |
| 124 | 4 | JZ63 | jump if S bit 63 = 0 | Переход по 0 в 63-м разряде С-регистра | 0–3 |
| 124 | 5 | JO63 | jump if S bit 63 = 1 | Переход по 1 в 63-м разряде С-регистра | 0–3 |
| 124 | 6 | JZ31 | jump if S bit 31 = 0 | Переход по 0 в 31-м разряде С-регистра | 0–3 |
| 124 | 7 | JO31 | jump if S bit 31 = 1 | Переход по 1 в 31-м разряде С-регистра | 0–3 |
| 125 | 0 | JINE | jump if I ≠ 0 | Переход по ненулевому значению в И-регистре | 0–3 |
| 125 | 1 | JIEQ | jump if I = 0 | Переход по нулевому значению в И-регистре | 0–3 |
| 126 | 0 | JIGE | jump if I ≥ 0 | Переход по неотрицательному значению в И-регистре | 0–3 |
| 126 | 1 | JILT | jump if I < 0 | Переход по отрицательному значению в И-регистре | 0–3 |
| 127 | 0 | JILE | jump if I ≤ 0 | Переход по неположительному значению в И-регистре | 0–3 |
| 127 | 1 | JIGT | jump if I > 0 | Переход по положительному значению в И-регистре | 0–3 |
| 130 |  | VUN.*op* | unary operation | Унарная операция | 0–3 |
| 131 |  | VRED.*op* | longitudinal operation | Продольная операция | 0–3 |
| 132 |  | VBI.*op* | binary, variant operands | Бинарная операция. Вариантные операнды | 0–3 |
| 133 |  | VBR.*op* | binary, operand in R | Бинарная операция. Операнд – Р-регистр | 0–3 |
| 134 | 00/0 | VLD | read vector | Вектор в локальной памяти | 0–3 |
| 134 | 00/1 | VLDP | read packed vector | Вектор в локальной памяти | 0–3 |
| 134 | 20/0 | VST | write vector | Вектор в локальной памяти | 0–3 |
| 134 | 20/1 | VSTS | write longitudinal result | Вектор в локальной памяти | 0–3 |
| 134 | 22/0 | VSTM | write mask | Вектор в локальной памяти | 0–3 |
| 136 |  | VBM.*op* | binary, operand is a read vector | Бинарная операция. Операнд – вектор чтения | 0–3 |

Scalar codes 004, 010, 016, 017, 020, 034, 040, 041, 060, 061 and 067, and the other 32-bit codes, are not in the book.

## Appendix B. Glossary

| Russian | English here |
|---|---|
| Р-регистр | R register |
| С-регистр, сумматор | S register, accumulator |
| А-регистр, адресный регистр | A register |
| И-регистр, индекс | I register, index |
| Д-регистр, дисплей-регистр | D register |
| У-регистр, управляющий регистр | control register |
| скалярный блок | scalar unit |
| процессор команд | instruction processor |
| векторный блок | vector unit |
| блок сортировки векторов | vector sort unit |
| блок обработки данных | processing unit |
| функциональное устройство | pipeline |
| локальная память | local memory |
| массовая память | mass memory |
| системный канал | system channel |
| абонент | node |
| слово, полуслово | word, halfword |
| число с плавающей точкой | floating point number |
| целое число | integer |
| двоичное число | binary number |
| битовый набор | bit set |
| логическое значение | logical value |
| НЕОПРЕДЕЛЕННОСТЬ | UNDEFINED |
| семафор | semaphore |
| квитанция | receipt |
| адресная ссылка | address reference |
| дескриптор | descriptor |
| раздел, таблица разделов | partition, partition table |
| сегмент | segment |
| смещение | displacement, offset |
| метка входа | entry label |
| программный модуль | module |
| зона связи | link area |
| уровень выполнения (УВЫП) | level, LEV |
| уровень входа (УВХ) | entry level |
| зона обработки | R window |
| аппаратурный стек | hardware stack |
| зона упрятывания | save area |
| шкала упрятанных регистров | save mask |
| ситуация, исключение | situation |
| прерывание | interrupt |
| вектор, шаг | vector, step |
| упакованный вектор | packed vector |
| шкала | mask |
| вектор смещений | offset vector |
| множество | set |
| векторный оператор | vector operator |
| продольная операция | longitudinal operation |
| сборка, расстановка | gather, scatter |
| обмен | exchange |

Fields in the book's instruction pictures:

| Russian | Here | Meaning |
|---|---|---|
| КОП | op, sub | operation code |
| ТО | T | type of operand |
| ТУ | T | type of node in vector instructions |
| УВ | V | choice of operands |
| В | B | indirect D number |
| Ш | H | packed vector |
| КОЛ | n | count − 1 |
| Л | L | left half |
| СМ, ПСМ | disp, off | word displacement, halfword offset |
| ПД, АО, О | P, AO, O | divisor order, operation, result choice |
| Б, Г | base, lim | R window |
| КСИТ, АСИТ, НСИТ, БОС | SIT.N, SIT.ADDR, nsit, SIT.B | situations |
| УР | lev | level |
| ВО | VO | kind of vector action |

## Appendix C. Doubtful places in the book

"Used here" is the reading that this document follows. Volume 2 is preferred, because it is the reference part and its instruction pictures agree with each other.

| Place | Problem | Used here |
|---|---|---|
| Codes 120, 121 | Volume 1, §6, exchanges the two: it gives 121 to loops with limit 0. | volume 2: 120 has the limit 0 |
| 101 11 | The text says that the instruction sets VMODE bit 1 to 1, the same as 101 10. Volume 1 says 0. | sets it to 0 |
| 011–013 | The text takes the operand from Si, the formula from Sj. | formula |
| 065 | The text copies "left" from the shift left. | shift right |
| 073 | Volume 1: bits 63–1 do not change. Volume 2: they are set to 0. | the result is 0 or 1. The two agree if the operand is a proper logical value. |
| SEMCL | The heading says 104 00, the picture has sub-code 10. | picture |
| 115 | "АСИТ.БОС is set to 1" | SIT.B (РСИТ.БОС) |
| 116 2 | "address in РСИТ.АКОМ" | SIT.ADDR (РСИТ.АСИТ) |
| 115, 123 | The switch check is described as an interrupt on the next instruction and is not in the lists of interrupts. | SWITCH on the element of the switch |
| Address reference | Volume 1 puts the 5-bit D number into bits 32–37. | bits 32–36 |
| IA | The register has 25 bits, but the save word has room for 29 and the entry label for 28 bits. | the extra bits are taken as 0 |
| Word for mask bit 62 | The picture names I registers, the text A registers. | whole A registers |
| 100 | NOP of 32 bits is missing in the summary table. | exists |
| Interrupt names | The same bit is called ПРСЕБЯ and ПСЕБЯ; another КЗАЩ, ЗАЩ and КЗАП. | SELF, PROT |
| References | Volume 1 cites figure Ж.11 for vectors, but it is Ж.13. | Ж.13 |
