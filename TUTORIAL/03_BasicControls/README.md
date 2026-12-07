# Example 03 – BasicControls

## 1. Purpose

Introduce the two most fundamental visual controls – **Label** and **Button** – and demonstrate clean, intentional layout using margins, consistent spacing, and symbolic constants.

This example answers the question: *“How do I place text and buttons on a window and make them interact?”*

## 2. Learning Objectives

- Create and position `LABEL` controls
- Create and position `BUTTON` controls
- Apply consistent margins and spacing with named constants
- Update a label from a button event handler
- Reinforce the window structure and single-responsibility handlers from previous examples

## 3. Controls Demonstrated

| Control / Feature | Purpose in this example                                      |
|-------------------|--------------------------------------------------------------|
| LABEL             | Static title text and a dynamic status line                  |
| BUTTON            | Three buttons that either update the status or close the form|

## 4. Files

| File                | Description                                      |
|---------------------|--------------------------------------------------|
| BasicControls.prg   | Complete source                                  |
| Build.bat           | Educational build script                         |
| Clean.bat           | Removes compiler/linker artifacts                |
| README.md           | This documentation                               |
| VERSION             | Example version (1.0.0)                          |

## 5. Build

1. Ensure the standard HMG Extended + Borland C++ 5.8 environment is configured (`MG_ROOT` defined).
2. From this directory:

   ```bat
   Build.bat
   ```

## 6. Run

```bat
BasicControls.exe
```

## 7. Expected Output

A centered, non-resizable window appears with:

- A bold, centered title label at the top
- A status label below it
- Three evenly spaced buttons: “Say Hello”, “Clear”, and “Close”

Clicking “Say Hello” or “Clear” updates the status label. “Close” ends the application.

## 8. Source Walkthrough

1. **Header & metadata** – Standard repository header and application constants.
2. **Layout constants** – `MARGIN`, `LABEL_HEIGHT`, `BUTTON_WIDTH`, `BUTTON_HEIGHT`, and `BUTTON_GAP` keep every position readable and easy to adjust.
3. **Main()** – Minimal; delegates to window creation.
4. **CreateMainWindow()** – Defines two labels and three buttons. The status label is the only dynamic element.
5. **Event handlers** – `OnButtonHelloClick()` and `OnButtonClearClick()` each perform one clear action: assign a new value to `Label_Status`.

## 9. Key Concepts

- Labels display static or dynamic text; their `Value` property can be changed at runtime.
- Buttons trigger actions via the `ACTION` clause; keep each handler focused.
- Consistent margins and gaps produce a professional appearance with almost no extra code.
- Symbolic constants eliminate magic numbers and make layout changes trivial.
- The overall structure (short `Main()`, dedicated creation procedure, thin event handlers) is identical to the previous examples, reinforcing the pattern.

## 10. Related Examples

- **Previous:** 02_MessageBox
- **Next:** 04_Menus – introduces main menus and popup menus while continuing to use labels and buttons.

## 11. Reference HMG Samples

- `SAMPLES\BASIC\HELLO_WORLD`
- Numerous samples under `SAMPLES\BASIC` that use `LABEL` and `BUTTON`

Educational simplifications:

- Only Label and Button are shown.
- Layout is deliberately simple and fully constant-driven.
- No fonts beyond Arial, no colors, no images.

## 12. Repository Version

This example is part of the official HMG Extended Tutorial Samples (derived from HMGEE-Sample-Library 1.0.0).


## Repository Version

1.0.0
