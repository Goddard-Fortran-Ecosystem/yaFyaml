# yaFyaml: yet another Fortran (implementation of) YAML


There is at least one other open source Fortran-based YAML parser.  

The rationale for this one is simply to be compatible with the containers in gFTL.   It is not intended to be a complete YAML parser, just the subset needed by my own projects.    (Happy to accept additional contributed YAML capabilities, of course!)

Requirements:
  - [gFTL 1.16.0](https://github.com/Goddard-Fortran-Ecosystem/gFTL) or later
  - [gFTL-shared 1.11.0](https://github.com/Goddard-Fortran-Ecosystem/gFTL-shared) or later

Supported Fortran compilers: see [Supported compilers](#supported-compilers) below.

# Supported compilers

yaFyaml follows the compiler policy of
[gFTL](https://github.com/Goddard-Fortran-Ecosystem/gFTL#supported-compilers),
which it builds on; the canonical text will be the GFE repository's
`COMPILER_SUPPORT.md`.

| Compiler | Tested (in CI) | Supported (in the window, not in CI) | Best effort |
|---|---|---|---|
| gfortran | 14, 15, 16 (Linux, macOS; Windows with 15) | | 13 (warns at configure) |
| Intel ifx | 2025.3 (Linux and Windows) | the other releases of the 3 most recent years (2024, 2025, 2026) | older releases |
| LLVM flang | 23 (Linux and macOS) | | older releases |
| NAG | | used internally only, so there is no window | |
| NVHPC | | | build only in CI (beta) |

* Dropping a compiler takes two releases: the first warns at configure
  time, the next one makes configure fail.  Use
  `-DYAFYAML_ALLOW_UNSUPPORTED_COMPILER=ON` to configure anyway.
* gfortran 12 and older are known-bad (gFTL's v2 container copies are
  wrong), so configure fails.
* ifort is no longer supported; use ifx.
* ifx 2026.1 is known-bad for gFTL and is not used in CI; configure does
  not refuse it.
