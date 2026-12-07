# Installation

## Requirements

- Ubuntu (native or through a virtualized Linux environment)
- X11-compatible graphical display
- OCaml 5.3.0
- Dune 3.20 or later
- Graphics
- OUnit2

## 1. Install Dependencies

If OPAM and system dependencies are not already installed:

```sh
sudo apt update
sudo apt install opam build-essential m4 pkg-config libx11-dev
opam init
```

Create a fresh OPAM switch (skip if you already have a compatible switch):

```sh
opam switch create 5.3.0
```

Install the required OCaml packages:

```sh
eval "$(opam env)"
opam install dune graphics ounit2
```

## 2. Build and Test

Extract `source.zip` and navigate to the project root
(the directory containing `dune-project`).

```sh
dune build
dune test
```

All 33 automated tests should pass.

## 3. Run the Game

From the project root:

```sh
dune exec ./bin/main.exe
```

Select Classic on Easy difficulty, place a Cannon near the enemy
route, and press Play. Towers will attack enemies within range,
and defeating enemies will earn gold.

See How to Play in the main menu for the full game instructions.
All required maps and assets are included.

## 4. Installation Verification

- Tester: Pranav Kurungod Anoop
- Operating system: Windows 11 (Ubuntu via WSL2)
- OCaml version: 5.3.0
- Build and test results: Build successful; all 33 automated tests passed.
- Gameplay verification: Successfully launched the graphical interface
  and verified map selection, tower placement, combat, upgrades,
  and wave progression.