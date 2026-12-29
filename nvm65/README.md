# emu6502 за тестовете на NVM65

`emu6502lib.pas` (в корена) прави от emu6502 споделена библиотека, а `fast6502.py` я вика от Python.
BIOS-ът ($F000–$F01F) и входно-изходните портове в паметта се изпълняват в `host.py` на NVM65.

## Сглобяване

    fpc -O3 -fPIC emu6502lib.pas      # Linux: libemu6502lib.so
    fpc -O3 emu6502lib.pas            # Windows: emu6502lib.dll

`fast6502.py` търси библиотеката в корена на хранилището или в `EMU6502LIB`.

## Тестове

`NVM65` е папката `new6502` на NVM65 (N65FORTH.src, kernel.f, host.py, cpu6502.py …).

| файл | какво прави |
|---|---|
| `t_extra.py` | десетичен режим (W65C02 и NMOS), PHP/PLP, портове |
| `test_vm_fast.py` | test_vm: emu6502 срещу cpu6502.py и NVM, изход и брой инструкции |
| `t_cyc.py` | тактовете срещу отделен справочен брояч върху cpu6502.py (NMOS) |
| `xrun65_fast.py` | кроскомпилацията XCOMP KT.F на 6502 + профил по адреси (`CPU=nmos` за NMOS) |
| `t_65c02.py` | инструкциите само на 65C02: резултат, флагове, тактове; с `65C02_extended_opcodes_test.bin` пуска и разширения тест на Клаус Дорман (старт $0400, успех $24F1) |
| `t_dormann.py` | функционалният тест на Клаус Дорман (`6502_functional_test.bin`, старт $0400, успех $3469) и десетичният тест на Брус Кларк; BRK е истински (`emu_set_brk(1)`) |

`tests/t1.pas` проверява преходите (JMP, BNE, BEQ, JSR/RTS), `tests/bench.pas` – скоростта.

## Модел на процесора

По подразбиране W65C02 (Neo6502): в десетичен режим N и Z са от резултата, +1 такт;
`JMP (ind)` е 6 такта; ASL/LSR/ROL/ROR `abs,X` са 6 (+1 при нова страница).
Знае и инструкциите, които ги има само в W65C02S:

- `(zp)` за ORA AND EOR ADC STA LDA CMP SBC; `BIT` # / zp,X / abs,X; `INC A` `DEC A`; `JMP (abs,X)`;
- `BRA` `PHX` `PHY` `PLX` `PLY` `STZ` `TRB` `TSB`; `RMB0-7` `SMB0-7` `BBR0-7` `BBS0-7`; `WAI` `STP`;
- `JMP ($xxFF)` чете правилно през края на страницата, `BRK` нулира D, свободните кодове са NOP.

Прекъсвания няма: `WAI` и `STP` спират, `emu_run` връща 4.
`emu_set_cmos(0)` превключва на NMOS: там тези кодове са непознати.
