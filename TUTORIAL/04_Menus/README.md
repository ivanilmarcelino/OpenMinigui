# Example 04 – Menus

## 1. Purpose

Demonstrate a main menu (menu bar) and a context (right-click) menu, and show how menu items trigger the same focused event handlers used by buttons in earlier examples.

This example answers the question: *“How do I add a menu bar and a right-click menu to my window?”*

## 2. Learning Objectives

- Create a main menu with `DEFINE MAIN MENU`, `POPUP`, `ITEM`, and `SEPARATOR`
- Attach actions to menu items
- Create a context menu with `DEFINE CONTEXT MENU`
- Reuse the same single-responsibility handlers from multiple entry points (menu bar and context menu)
- Continue using a status Label to give immediate visual feedback

## 3. Controls Demonstrated

| Control / Feature      | Purpose in this example                                      |
|------------------------|--------------------------------------------------------------|
| DEFINE MAIN MENU       | Application menu bar                                         |
| POPUP / ITEM           | Menu hierarchy and commands                                  |
| SEPARATOR              | Visual grouping inside menus                                 |
| DEFINE CONTEXT MENU    | Right-click popup menu                                       |
| LABEL                  | Status line updated by menu commands                         |
| MsgInfo                | About dialog (reused from 02_MessageBox)                     |

## 4. Files

| File         | Description                                      |
|--------------|--------------------------------------------------|
| Menus.prg    | Complete source                                  |
| Build.bat    | Educational build script                         |
| Clean.bat    | Removes compiler/linker artifacts                |
| README.md    | This documentation                               |
| VERSION      | Example version (1.0.0)                          |

## 5. Build

1. Ensure the standard HMG Extended + Borland C++ 5.8 environment is configured (`MG_ROOT` defined).
2. From this directory:

   ```bat
   Build.bat
   ```

## 6. Run

```bat
Menus.exe
```

## 7. Expected Output

A centered window appears with a menu bar containing **File** and **Help** menus. Right-clicking anywhere in the client area shows a context menu with the same commands. Selecting a command updates the status label (or shows the About dialog). **File → Exit** closes the application.

## 8. Source Walkthrough

1. **Header & metadata** – Standard repository header.
2. **Main()** – Minimal.
3. **CreateMainWindow()** – Defines the main menu, the context menu, and a single status label.
4. **Event handlers** – Three thin procedures (`OnMenuHello`, `OnMenuClear`, `OnMenuAbout`) shared by both the menu bar and the context menu. This demonstrates that the same action can be reached from multiple UI elements without code duplication.

## 9. Key Concepts

- A main menu is declared inside the window definition with `DEFINE MAIN MENU`.
- A context menu is declared with `DEFINE CONTEXT MENU` and appears on right-click.
- Menu items use the same `ACTION` mechanism already seen with buttons.
- Sharing handlers between menu bar and context menu keeps the code DRY and easy to maintain.
- The overall source layout remains identical to previous examples, reinforcing the educational pattern.

## 10. Related Examples

- **Previous:** 03_BasicControls
- **Next:** 05_ToolbarsStatusBar – introduces Toolbar and StatusBar while continuing to use menus and labels.

## 11. Reference HMG Samples

- Multiple samples under `SAMPLES\BASIC` that define `MAIN MENU` and `CONTEXT MENU`.

Educational simplifications:

- Only two top-level menus and a short context menu.
- No nested sub-menus, no owner-draw, no images on menu items.
- Status feedback is provided by a simple Label.

## 12. Repository Version

This example is part of the official HMG Extended Tutorial Samples (derived from HMGEE-Sample-Library 1.0.0).


## Repository Version

1.0.0
