# HMG Extended – Official Tutorial Samples

**Version:** 1.0.0  
**For:** Harbour MiniGUI Extended Edition
**Purpose:** Clean, progressive tutorial set that replaces the previous tutorial / beginner examples.

These samples are extracted and curated from the HMGEE-Sample-Library educational project.  
Each sample is self-contained, independently buildable, and focuses on **one primary concept**.

They are intended to be shipped inside the MiniGUI Extended distribution  
(typically under `SAMPLES\Tutorial` or a similar location).

---

## Learning Path (recommended order)

| #  | Folder                        | Primary Concept                                      | Difficulty |
|----|-------------------------------|------------------------------------------------------|------------|
| 1  | `01_HelloWorld`               | Minimal main window + event loop                     | Beginner   |
| 2  | `02_MessageBox`               | Standard dialogs (MsgInfo, MsgYesNo, etc.)           | Beginner   |
| 3  | `03_BasicControls`            | LABEL + BUTTON with clean layout                     | Beginner   |
| 4  | `04_Menus`                    | Main menu, popup menus, actions                      | Beginner   |
| 5  | `05_ToolbarsStatusBar`        | Toolbar + StatusBar                                  | Beginner   |
| 6  | `06_InputControls`            | TEXTBOX, EDITBOX, CHECKBOX, RADIOGROUP, SPINNER…     | Intermediate |
| 7  | `07_Grid`                     | GRID control (array-based tabular data)              | Intermediate |
| 8  | `08_DBF`                      | Working with DBF files and data-aware controls       | Intermediate |
| 9  | `09_CompleteDBFApplication`   | Small but complete DBF-based application             | Advanced   |

Work through them in order. Each README explains the purpose, learning objectives,  
controls used, source walkthrough, and references to the classic `SAMPLES\BASIC` examples.

---

## Prerequisites

- Harbour MiniGUI Extended Edition (ANSI + Borland C++ 5.8 / 5.8.2)
- Environment variable `MG_ROOT` pointing to the MiniGUI installation root
- Standard `Compile.bat` available under `%MG_ROOT%\batch\`

---

## How to Build a Sample

```bat
cd 01_HelloWorld
Build.bat
```

A successful build produces the `.exe` in the same folder.

To clean:

```bat
Clean.bat
```

---

## Build / Clean All Tutorials

From this directory:

```bat
BuildAll.bat
CleanAll.bat
```

---

## Design Principles

- One example = one primary concept
- Zero external source dependencies
- Consistent professional coding style and layout constants
- Full educational README in every folder
- Compatible with the standard HMG Extended build environment

---

## License

MIT License – see `LICENSE.txt`

---

## Origin

Derived from **HMGEE-Sample-Library 1.0.0** (canonical educational reference for HMG Extended).  
Curated subset prepared as the official tutorial replacement for MiniGUI Extended distributions.
