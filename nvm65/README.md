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
| `t_dormann.py` | функционалният тест на Клаус Дорман (`6502_functional_test.bin`, старт $0400, успех $3469) и десетичният тест на Брус Кларк; BRK е истински (`emu_set_brk(1)`) |

`tests/t1.pas` проверява преходите (JMP, BNE, BEQ, JSR/RTS), `tests/bench.pas` – скоростта.

## Модел на процесора

По подразбиране W65C02 (Neo6502): в десетичен режим N и Z са от резултата, +1 такт;
`JMP (ind)` е 6 такта; ASL/LSR/ROL/ROR `abs,X` са 6 (+1 при нова страница).
`emu_set_cmos(0)` превключва на NMOS.
