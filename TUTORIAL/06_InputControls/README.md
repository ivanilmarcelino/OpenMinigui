# Example 06 – InputControls

## 1. Purpose

Introduce the six principal input controls used in most HMG Extended forms and demonstrate the essential patterns of reading values, writing values, validating input, and restoring keyboard focus on error.

This example answers the question: *“How do I collect text, yes/no, exclusive choice, numeric, and date values from the user?”*

## 2. Learning Objectives

- Create and position TEXTBOX, EDITBOX, CHECKBOX, RADIOGROUP, SPINNER, and DATEPICKER
- Read and write each control’s `Value` property
- Perform basic validation before processing
- Restore focus to the first invalid control
- Present collected data in a clear summary dialog
- Apply consistent layout constants for a professional, maintainable form

## 3. Controls Demonstrated

| Control / Feature | Purpose in this example                                      |
|-------------------|--------------------------------------------------------------|
| TEXTBOX           | Single-line text input (Name)                                |
| EDITBOX           | Multi-line text input (Notes)                                |
| CHECKBOX          | Boolean flag (Active)                                        |
| RADIOGROUP        | Exclusive choice among three options (Gender)                |
| SPINNER           | Integer value with range limits (Quantity)                   |
| DATEPICKER        | Date selection (Birth date)                                  |
| BUTTON            | Show Values, Clear, Close                                    |
| LABEL             | Field captions                                               |
| MsgStop / MsgInfo | Validation feedback and summary display                      |

## 4. Files

| File                 | Description                                      |
|----------------------|--------------------------------------------------|
| InputControls.prg    | Complete source                                  |
| Build.bat            | Educational build script                         |
| Clean.bat            | Removes compiler/linker artifacts                |
| README.md            | This documentation                               |
| VERSION              | Example version (1.0.0)                          |

## 5. Build

1. Ensure the standard HMG Extended + Borland C++ 5.8 environment is configured (`MG_ROOT` defined).
2. From this directory:

   ```bat
   Build.bat
   ```

## 6. Run

```bat
InputControls.exe
```

## 7. Expected Output

A centered, non-resizable form appears containing:

- Name (TextBox)
- Notes (EditBox)
- Active record (CheckBox, default checked)
- Gender (RadioGroup with three options)
- Quantity (Spinner, range 0–999)
- Birth date (DatePicker)
- Three buttons: Show Values, Clear, Close

**Show Values** validates the form. If Name is empty, a stop dialog appears and focus returns to the Name field. On success, a summary dialog displays every collected value. **Clear** resets all controls to their initial state and returns focus to Name. **Close** ends the application.

## 8. Source Walkthrough

1. **Header & metadata** – Standard repository header and application constants.
2. **Layout constants** – All positions, sizes, and gaps are named, making the form easy to adjust.
3. **Main()** – Sets date format and epoch, then creates the window.
4. **CreateMainWindow()** – Builds a flat form (no containers) so the learner can concentrate on the input controls themselves. A running `nRow` variable keeps vertical placement readable.
5. **ValidateForm()** – Checks the required Name field and the spinner range; restores focus and returns `.F.` on failure.
6. **OnButtonShowClick()** – Calls validation, then assembles a readable summary from every control’s `Value`.
7. **OnButtonClearClick()** – Resets every control to a known starting state and returns focus to the first field.

## 9. Key Concepts

- Every input control exposes a `Value` property that can be read and written.
- Validation belongs in a dedicated function that both reports the problem and restores focus.
- RadioGroup `Value` is a numeric index (1-based) into the OPTIONS array.
- Spinner enforces RANGEMIN / RANGEMAX; additional checks can still be useful.
- DatePicker returns a date type; `DToC()` converts it for display.
- Keeping the form flat (no Frame/Tab yet) isolates the learning objective.

## 10. Related Examples

- **Previous:** 05_ToolbarsStatusBar
- **Next:** 07_Grid – introduces the Grid control for tabular data display and basic editing.

## 11. Reference HMG Samples

- Multiple samples under `SAMPLES\BASIC` that use TEXTBOX, EDITBOX, CHECKBOX, RADIOGROUP, SPINNER, and DATEPICKER.

Educational simplifications:

- No containers, lists, or database.
- Minimal validation (required name + non-negative quantity).
- Single flat form so layout and control behaviour remain the sole focus.

## 12. Repository Version

This example is part of the official HMG Extended Tutorial Samples (derived from HMGEE-Sample-Library 1.0.0).


## Repository Version

1.0.0
