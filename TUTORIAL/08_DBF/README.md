# Example 08 – DBF

## 1. Purpose

Demonstrate structured **DBF** access for a business form: open/close, navigate, append, edit, delete, and simple index seek. The form is bound to field values (not Browse-centric).

This example answers the question: *“How do I build a classic form over a DBF table?”*

## 2. Learning Objectives

- Create a DBF on first run and open it with an index
- Navigate First / Previous / Next / Last
- Load field values onto form controls
- Append or update a record on Save
- Mark a record for deletion (`DELETE` + `SET DELETED ON`)
- Seek by key using a simple index
- Close the work area cleanly on exit

## 3. Controls Demonstrated

| Control | Purpose |
|---------|---------|
| TEXTBOX | Code, Name, City, Phone |
| CHECKBOX | Active flag |
| BUTTON | Navigation and CRUD actions |
| STATUSBAR | Record position feedback |

## 4. Files

| File | Description |
|------|-------------|
| DBF.prg | Complete source |
| Build.bat / Clean.bat | Build scripts |
| README.md | This documentation |
| VERSION | 1.0.0 |
| CUSTOMER.DBF / CUSTOMER.NTX | Created on first run |

## 5. Build

```bat
Build.bat
```

## 6. Run

```bat
DBF.exe
```

## 7. Expected Output

A form showing one customer at a time. Navigation buttons move through the table. **New** clears the form; **Save** appends or updates by Code; **Delete** marks the record deleted; **Seek** finds by Code using the index.

## 8. Source Walkthrough

1. **EnsureSampleData()** – creates CUSTOMER.DBF and INDEX ON CODE.
2. **CreateMainWindow()** – opens work area with index, defines form controls.
3. **LoadForm()** – copies current record fields into controls.
4. **OnButtonSaveClick()** – DbSeek by code; update or APPEND BLANK + REPLACE.
5. **OnButtonDeleteClick()** – DELETE (hidden by SET DELETED ON).
6. **OnButtonSeekClick()** – DbSeek on the CODE index.
7. **CloseData()** – DbCloseArea on window release.

## 9. Key Concepts

- Form-centric DBF UI: controls mirror fields; navigation moves the record pointer.
- INDEX ON field TO file enables fast DbSeek.
- APPEND BLANK + REPLACE for inserts; REPLACE alone for updates.
- When the work area is opened SHARED, call RLock() before REPLACE/DELETE and DbUnlock() afterwards.
- DELETE marks records; SET DELETED ON hides them from navigation.
- Always close the work area on exit.

## 10. Related Examples

- **Previous:** 07_Grid  
- **Next:** 09_CompleteDBFApplication – a small but complete DBF-based application that ties the concepts together.  

## 11. Reference HMG Samples

- SAMPLES\BASIC DBF / form-oriented Browse samples  

## 12. Repository Version

This example is part of the official HMG Extended Tutorial Samples (derived from HMGEE-Sample-Library 1.0.0).

1.0.0
