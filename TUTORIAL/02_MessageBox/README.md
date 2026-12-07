# Example 02 – MessageBox

## 1. Purpose

Demonstrate the four standard HMG Extended message dialogs and show how to react to the user’s choice in a Yes/No dialog.

This example answers the question: *“How do I display information, warnings, errors, and confirmation prompts to the user?”*

## 2. Learning Objectives

- Call `MsgInfo()`, `MsgStop()`, `MsgYesNo()`, and `MsgExclamation()`
- Capture and act on the logical return value of `MsgYesNo()`
- Keep each event handler focused on a single responsibility
- Reuse the clean window structure established in 01_HelloWorld

## 3. Controls Demonstrated

| Control / Feature     | Purpose in this example                          |
|-----------------------|--------------------------------------------------|
| BUTTON                | Triggers each message dialog                     |
| MsgInfo               | Informational dialog                             |
| MsgStop               | Error / stop dialog                              |
| MsgYesNo              | Confirmation dialog that returns a logical value |
| MsgExclamation        | Warning / exclamation dialog                     |

## 4. Files

| File              | Description                                      |
|-------------------|--------------------------------------------------|
| MessageBox.prg    | Complete source                                  |
| Build.bat         | Educational build script                         |
| Clean.bat         | Removes compiler/linker artifacts                |
| README.md         | This documentation                               |
| VERSION           | Example version (1.0.0)                          |

## 5. Build

1. Ensure the standard HMG Extended + Borland C++ 5.8 environment is configured (`MG_ROOT` defined).
2. From this directory:

   ```bat
   Build.bat
   ```

## 6. Run

```bat
MessageBox.exe
```

## 7. Expected Output

A centered, non-resizable window appears containing five buttons. Each of the first four buttons displays the corresponding standard dialog. The Yes/No button additionally shows a follow-up information dialog that reports the user’s choice. The Close button ends the application.

## 8. Source Walkthrough

1. **Header & metadata** – Standard repository header and symbolic constants.
2. **Layout constants** – Button size, gap, and margin values keep the layout readable and easy to adjust.
3. **Main()** – Minimal; delegates to window creation.
4. **CreateMainWindow()** – Defines five buttons, each wired to a dedicated event handler. Buttons are vertically centered for clarity.
5. **Event handlers** – Four thin procedures, each responsible for one dialog. The Yes/No handler demonstrates capturing the return value and branching on it.

## 9. Key Concepts

- HMG provides four ready-to-use message dialogs that cover the majority of user-notification needs.
- `MsgYesNo()` returns a logical value; always test it explicitly.
- Separating each dialog into its own handler keeps the code easy to read and to extend later.
- The window structure is identical in spirit to 01_HelloWorld, reinforcing the pattern.

## 10. Related Examples

- **Previous:** 01_HelloWorld
- **Next:** 03_BasicControls – introduces Label and more sophisticated Button usage together with basic layout techniques.

## 11. Reference HMG Samples

- Multiple samples throughout `SAMPLES\BASIC` that call the standard message functions.

Educational simplifications:

- Only the four core dialogs are shown.
- No additional controls or complex logic.

## 12. Repository Version

This example is part of the official HMG Extended Tutorial Samples (derived from HMGEE-Sample-Library 1.0.0).


## Repository Version

1.0.0
