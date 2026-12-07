# Example 07 – Grid

## 1. Purpose

Demonstrate the **Grid** control for tabular (multi-column) display using an in-memory array of arrays. Show column definition, data loading, selected-row access, and cell value retrieval.

This example answers the question: *“How do I display multi-column data in a grid and read the selected row?”*

## 2. Learning Objectives

- Define a GRID with HEADERS and WIDTHS
- Load data from an array of arrays via ITEMS
- Read the selected row index (`Value`)
- Access individual cell values of the selected row
- React to ON CHANGE
- Keep all data in memory (no database)

## 3. Controls Demonstrated

| Control / Feature | Purpose in this example                                      |
|-------------------|--------------------------------------------------------------|
| GRID              | Tabular display of employee records                          |
| LABEL             | Title and live selection summary                             |
| BUTTON            | Show Row, Close                                              |
| STATUSBAR         | Feedback on selection                                        |
| MsgInfo / MsgStop | Row detail dialog and validation                             |

## 4. Files

| File       | Description                                      |
|------------|--------------------------------------------------|
| Grid.prg   | Complete source                                  |
| Build.bat  | Educational build script                         |
| Clean.bat  | Removes compiler/linker artifacts                |
| README.md  | This documentation                               |
| VERSION    | Example version (1.0.0)                          |

## 5. Build

1. Ensure the standard HMG Extended + Borland C++ 5.8 environment is configured (`MG_ROOT` defined).
2. From this directory:

   ```bat
   Build.bat
   ```

## 6. Run

```bat
Grid.exe
```

## 7. Expected Output

A centered window appears with a four-column Grid of employees (ID, Name, Department, Salary). Selecting a row updates the selection label and status bar. **Show Row** displays a message dialog with every field of the selected row. **Close** ends the application.

## 8. Source Walkthrough

1. **Header & metadata** – Standard repository header.
2. **Static data** – `aEmployees` is an array of arrays; each inner array is one row.
3. **Main()** – Minimal.
4. **CreateMainWindow()** – Defines the Grid with HEADERS, WIDTHS, ITEMS, VALUE, ON CHANGE, and JUSTIFY.
5. **OnGridChange()** – Reads `Grid_Employees.Value` (1-based row index), looks up the corresponding array element, and updates the selection label.
6. **OnButtonShowClick()** – Builds a detailed message from the selected row’s cells.

## 9. Key Concepts

- A Grid displays multi-column data; each row is typically an array.
- `HEADERS` and `WIDTHS` define the column structure.
- `ITEMS` accepts an array of arrays (or compatible structure).
- `Value` returns the 1-based index of the selected row.
- Cell values are obtained from the backing array (or via Grid methods in more advanced usage).
- Keeping data in memory isolates the learning objective to the Grid control itself.

## 10. Related Examples

- **Previous:** 06_InputControls
- **Next:** 08_DBF – introduces working with DBF files and data-aware patterns.

## 11. Reference HMG Samples

- `SAMPLES\BASIC\Grid`
- `SAMPLES\BASIC\Grid_1` … `Grid_9`

Educational simplifications:

- Array-based data only (no DBF/SQL).
- No inplace editing, no column images, no dynamic column creation.
- Minimal JUSTIFY demonstration for numeric alignment.

## 12. Repository Version

This example is part of the official HMG Extended Tutorial Samples (derived from HMGEE-Sample-Library 1.0.0).


## Repository Version

1.0.0
