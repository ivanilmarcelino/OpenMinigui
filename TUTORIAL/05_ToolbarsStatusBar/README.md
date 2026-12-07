# Example 05 – ToolbarsStatusBar

## 1. Purpose

Demonstrate a **Toolbar** and a **StatusBar**, the two most common pieces of application chrome after the menu bar, and show how the same actions can be reached from menu items and toolbar buttons while updating the status bar.

This example answers the question: *“How do I add a toolbar and a status bar to my application window?”*

## 2. Learning Objectives

- Create a `TOOLBAR` with `BUTTON` items (caption-only, no external images)
- Create a `STATUSBAR` with multiple `STATUSITEM` sections
- Update status-bar text at runtime with `StatusBar.Item(n)`
- Share the same event handlers between the menu and the toolbar
- Combine menu, toolbar, status bar, and a simple label in one coherent window

## 3. Controls Demonstrated

| Control / Feature     | Purpose in this example                                      |
|-----------------------|--------------------------------------------------------------|
| DEFINE TOOLBAR        | Horizontal button strip                                      |
| TOOLBAR BUTTON        | Caption + tooltip + action                                   |
| DEFINE STATUSBAR      | Multi-section status bar at the bottom of the window         |
| STATUSITEM            | Individual sections of the status bar                        |
| DEFINE MAIN MENU      | Menu bar (reused from previous example)                      |
| LABEL                 | Informational text in the client area                        |
| MsgInfo               | About dialog                                                 |

## 4. Files

| File                    | Description                                      |
|-------------------------|--------------------------------------------------|
| ToolbarsStatusBar.prg   | Complete source                                  |
| Build.bat               | Educational build script                         |
| Clean.bat               | Removes compiler/linker artifacts                |
| README.md               | This documentation                               |
| VERSION                 | Example version (1.0.0)                          |

## 5. Build

1. Ensure the standard HMG Extended + Borland C++ 5.8 environment is configured (`MG_ROOT` defined).
2. From this directory:

   ```bat
   Build.bat
   ```

## 6. Run

```bat
ToolbarsStatusBar.exe
```

## 7. Expected Output

A centered window appears with:

- A menu bar (File / Help)
- A flat toolbar with three caption-only buttons
- A three-section status bar at the bottom
- An informational label in the client area

Clicking toolbar buttons or menu items updates the first two status-bar sections. The third section permanently shows the example version. **File → Exit** closes the application.

## 8. Source Walkthrough

1. **Header & metadata** – Standard repository header.
2. **Main()** – Minimal.
3. **CreateMainWindow()** – Defines the main menu, a caption-only toolbar, a three-part status bar, and a simple label.
4. **Event handlers** – Three shared procedures (`OnActionHello`, `OnActionClear`, `OnActionAbout`) used by both the menu and the toolbar. Status-bar items are updated with the `StatusBar.Item(n)` syntax.

## 9. Key Concepts

- A toolbar is declared with `DEFINE TOOLBAR` and contains `BUTTON` items that behave like ordinary buttons.
- Caption-only toolbar buttons keep the example free of external image files.
- A status bar is declared with `DEFINE STATUSBAR` and one or more `STATUSITEM` clauses.
- Status-bar text is changed at runtime with `FormName.StatusBar.Item(n) := "text"`.
- Sharing handlers between menu and toolbar eliminates duplication and is the pattern used in real applications.
- The overall source organization remains identical to all previous examples.

## 10. Related Examples

- **Previous:** 04_Menus
- **Next:** 06_InputControls – introduces TextBox, EditBox, CheckBox, RadioGroup, Spinner, and DatePicker.

## 11. Reference HMG Samples

- Multiple samples under `SAMPLES\BASIC` that define `TOOLBAR` and `STATUSBAR`.

Educational simplifications:

- Toolbar buttons use captions only (no PICTURE / BMP files).
- Status bar has three simple text sections.
- No owner-draw, no drop-down toolbar buttons, no progress panels.

## 12. Repository Version

This example is part of the official HMG Extended Tutorial Samples (derived from HMGEE-Sample-Library 1.0.0).


## Repository Version

1.0.0
