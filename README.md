# ft_turing

`ft_turing` is a small OCaml Turing machine simulator. It loads a machine definition from JSON, shows its transitions and tape, then steps through the machine interactively.

## Build

The build uses `opam` and the `yojson` package:

```sh
make
```

## Run

Pass a JSON machine definition and an optional input tape:

```sh
./ft_turing json/ex00.json "111+11="
```

Press Enter to advance each step. When the machine reaches a final state, the program prints the number of steps and the resulting tape. The repository includes additional machine definitions in `json/`.

## Display

The simulator draws the current state, next transition, and tape using this ASCII cabinet:

```text
                                .----------------------.
                               /________________________\
                      .-------|      D E E P             |-------.
.------------------.  |       |        T H O U G H T     |       |    .----------------------.
| STATE            |  | .---. | .----------------------. | .---. | -- | NEXT STATE           |
| scanright        |--| |:::| | |    |  |     +---+    | | |:::| |    | summand              |
'------------------'  | |:::| | |    +--+     .---+    | | |:::| |    | Printing: 1          |
                      | |:::| | |       |     +---.    | | |:::| |    | Action: RIGHT        |
                      | '---' | '----------------------' | '---' |    '----------------------'
        ...+-------+-------+-------+===============+-------+-------+-------+...
           |       |       |       |               |       |       |       |
           |   1   |   1   |   1   |     [ + ]     |   1   |   1   |   .   |
           |       |       |       |               |       |       |       |
        ...+-------+-------+-------+===============+-------+-------+-------+...
                      |  o o  |   LIFE, THE UNIVERSE,    |  o o  |
                      |       |      AND EVERYTHING      |       |
                      '-------+--------------------------+-------'
                             /  [] [] [] [] [] [] [] []   \
                            /______________________________\
                                | |                  | |
                             ___|_|__________________|_|___
                            /______________________________\
```
