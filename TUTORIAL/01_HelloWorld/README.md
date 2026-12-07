# Example 01 – HelloWorld

## 1. Purpose

Demonstrate the absolute minimum HMG Extended application: a main window and the event loop that keeps it alive.

This example answers the question: *“What is the smallest complete HMG Extended program?”*

## 2. Learning Objectives

- Create a main window with `DEFINE WINDOW … MAIN`
- Activate the window and start the message loop with `ACTIVATE WINDOW`
- Understand the role of the `MAIN` clause
- See a clean, production-oriented source layout that will be reused in every subsequent example
- Observe the use of symbolic constants for window size and application metadata

## 3. Controls Demonstrated

| Control / Feature     | Purpose in this example                          |
|-----------------------|--------------------------------------------------|
| DEFINE WINDOW (MAIN)  | Creates the application’s main window            |
| Window properties     | TITLE, WIDTH, HEIGHT, NOSIZE, NOMAXIMIZE         |
| CENTER WINDOW         | Centers the window on the screen                 |
| ACTIVATE WINDOW       | Displays the window and enters the event loop    |

No additional visual controls are present; the empty client area is intentional.

## 4. Files

| File              | Description                                      |
|-------------------|--------------------------------------------------|
| HelloWorld.prg    | Complete source                                  |
| Build.bat         | Educational build script                         |
| Clean.bat         | Removes compiler/linker artifacts                |
| README.md         | This documentation                               |
| VERSION           | Example version (1.0.0)                          |

## 5. Build

1. Ensure Harbour MiniGUI Extended Edition (ANSI build for Borland C++ 5.8.2) and Borland C++ 5.8.2 are installed and the environment variable `MG_ROOT` points to the MiniGUI installation.
2. Open a command prompt in this directory:

   ```bat
   cd examples\01_HelloWorld
   ```

3. Run:

   ```bat
   Build.bat
   ```

The script invokes the standard HMG Extended `Compile.bat`. A successful build produces `HelloWorld.exe`.

## 6. Run

```bat
HelloWorld.exe
```

## 7. Expected Output

A small, non-resizable, non-maximizable window titled “Hello World - 1.0.0” appears centered on the screen. The client area is empty. Closing the window ends the application cleanly.

## 8. Source Walkthrough

1. **Header** – Identifies the example, its educational purpose, and the reference sample.
2. **Include** – `#include "minigui.ch"` brings in the HMG Extended command set.
3. **Metadata** – `APP_TITLE`, `APP_VERSION`, and `APP_AUTHOR` are defined once and reused.
4. **Constants** – `WIN_WIDTH` and `WIN_HEIGHT` eliminate magic numbers.
5. **Main()** – Performs minimal global settings and delegates to `CreateMainWindow()`. No application logic lives here.
6. **CreateMainWindow()** – Contains the complete window definition. The client area is deliberately left empty so the learner’s attention stays on the window lifecycle.
7. **CENTER WINDOW / ACTIVATE WINDOW** – Positions the window and starts the HMG event loop.

## 9. Key Concepts

- Every HMG Extended GUI application needs exactly one window declared with the `MAIN` clause.
- `ACTIVATE WINDOW` both shows the window and begins processing Windows messages; the program remains alive until that window is released.
- Separating window creation from `Main()` keeps the entry point clean and prepares the structure used by larger applications.
- Symbolic constants improve readability and make later maintenance trivial.

## 10. Related Examples

- **Next:** 02_MessageBox – introduces standard dialog functions while reusing the same window structure.

## 11. Reference HMG Samples

- `SAMPLES\BASIC\HELLO_WORLD`

Educational simplifications:

- Removed any extra controls or demonstration code that might distract from the window lifecycle.
- Applied the repository naming, constant, and section-order conventions.

## 12. Repository Version

This example is part of the official HMG Extended Tutorial Samples (derived from HMGEE-Sample-Library 1.0.0).


## Repository Version

1.0.0
