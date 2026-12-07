# Example 09 – CompleteDBFApplication

## 1. Purpose

Provide a complete, readable **customer-maintenance application** over a single DBF table, integrating menus, toolbar, status bar, form fields, side grid, navigation, CRUD, seek, and MiniPrint.

This example answers the question: *“How do I combine the techniques from earlier examples into one coherent business screen?”*

## 2. Learning Objectives

- Combine prior examples (window, menus, toolbar, status, form, grid, DBF, print) into one application
- Keep `Main()` / window creation / data access / event handlers clearly separated
- Apply `RLock` / `DbUnlock` on SHARED updates and deletes
- Bind a side Grid to the same work area via a parallel code list and `DbSeek`
- Print a simple customer list from the open work area with MiniPrint

## 3. Controls Demonstrated

| Control / Feature     | Purpose in this example                                      |
|-----------------------|--------------------------------------------------------------|
| MAIN MENU / TOOLBAR   | New, Save, Delete, Print, Navigate, Seek                     |
| TEXTBOX / CHECKBOX    | Code, Name, City, Phone, Active                              |
| BUTTON                | First / Prev / Next / Last / Seek                            |
| GRID                  | Side list of customers; click selects record                 |
| STATUSBAR             | Record position feedback                                     |
| MiniPrint             | Customer list report with preview                            |
| DBF + INDEX           | CUSTOMER.DBF created on first run; INDEX ON CODE             |

## 4. Files

| File                         | Description                                      |
|------------------------------|--------------------------------------------------|
| CompleteDBFApplication.prg   | Complete source                                  |
| Build.bat                    | Educational build script                         |
| Clean.bat                    | Removes compiler/linker artifacts                |
| README.md                    | This documentation                               |
| VERSION                      | Example version (1.0.0)                          |
| CUSTOMER.DBF / CUSTOMER.NTX  | Created automatically on first run               |

## 5. Build

1. Ensure the standard HMG Extended + Borland C++ 5.8 environment is configured (`MG_ROOT` defined).
2. From this directory:

   ```bat
   Build.bat
   ```

The source includes `minigui.ch` and `miniprint.ch`.

## 6. Run

```bat
CompleteDBFApplication.exe
```

On first run the program creates `CUSTOMER.DBF` and an index on `CODE` if they do not already exist.

## 7. Expected Output

A centered maintenance window appears with:

- Menu bar (File, Navigate, Help) and a caption-style toolbar (New, Save, Delete, Print)
- Form fields for Code, Name, City, Phone, and Active
- Navigation buttons and Seek
- A side Grid listing Code and Name; selecting a row seeks that customer
- Status bar showing record position and version
- **Print** opens a MiniPrint preview of the full customer list
- **Close / Exit** closes the work area cleanly via `ON RELEASE`

## 8. Source Walkthrough

1. **EnsureData()** — Creates CUSTOMER.DBF and sample rows on first run; builds INDEX ON CODE when needed.
2. **CreateMainWindow()** — Opens the work area SHARED with index; defines menu, toolbar, form, navigation, Grid, and status bar; registers `ON RELEASE CloseData()`.
3. **LoadForm()** — Copies the current record into the form controls.
4. **RefreshGrid()** — Rebuilds the side Grid and the parallel `aCodeList` array used for seek-by-click.
5. **OnGridChange()** — Maps Grid selection to `DbSeek` via `aCodeList`, then reloads the form.
6. **OnNew / OnSave / OnDelete / OnSeek** — Standard CRUD with validation, RLock on SHARED updates/deletes, and Grid refresh after changes.
7. **OnPrint()** — MiniPrint scan of the work area; restores the previous record pointer afterward.
8. **CloseData()** — Closes the CUSTOMER area on window release.

## 9. Key Concepts

- One table, one form, one grid is a realistic scope for a first complete application.
- Grid selection uses a parallel code array plus `DbSeek` so the form and list stay in sync.
- SHARED mode requires `RLock()` before `REPLACE` / `DELETE` and `DbUnlock()` afterward.
- Print should restore the prior record pointer after scanning the table.
- Structure remains the same as earlier examples: short `Main()`, dedicated creation procedure, focused handlers.

## 10. Related Examples

- **Builds on:** 08_DBF plus menus, toolbar, grid and form patterns from earlier tutorial samples
- **Previous:** 08_DBF – basic DBF handling and data-aware controls.

## 11. Reference HMG Samples

- Form-oriented DBF samples under `SAMPLES\BASIC`
- MiniPrint samples for list-style reports

Educational simplifications:

- Single CUSTOMER table only.
- No multi-user conflict UI beyond basic lock failure messages.
- Caption-only toolbar (no external images).

## 12. Repository Version

This example is part of the official HMG Extended Tutorial Samples (derived from HMGEE-Sample-Library 1.0.0).
