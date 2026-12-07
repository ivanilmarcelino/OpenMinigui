/*
 * Example      : Grid
 * Category     : Core Controls
 * Directory    : examples/07_Grid
 * Filename     : Grid.prg
 * Repository Version: 1.0.0
 * Example Ver  : 1.0.0
 *
 * Purpose
 * -------
 * Demonstrates the Grid control for tabular (multi-column) display
 * using an in-memory array of arrays. Shows column definition,
 * loading data, reading the selected row, and accessing cell values.
 *
 * Learning Objectives
 * -------------------
 * - Define a GRID with HEADERS and WIDTHS
 * - Load data from an array of arrays via ITEMS
 * - Read the selected row index (Value)
 * - Access individual cell values of the selected row
 * - React to ON CHANGE
 * - Keep all data in memory (no database)
 *
 * Target Platform
 * ---------------
 * Harbour MiniGUI Extended Edition + Borland C++ 5.8
 *
 * Related Examples
 * ----------------
 * 06_InputControls (previous)
 * 08_DBF (next)
 *
 * Reference HMG Samples
 * ---------------------
 * SAMPLES\BASIC\Grid, Grid_1 upto Grid_9
 *
 * Notes
 * -----
 * Array-based data only. No DBF, no SQL, no inplace editing complexity.
 * The sole focus is tabular display and row/cell access.
 */

#include "minigui.ch"

/* ---------------------------------------------------------------------------
   Application metadata
--------------------------------------------------------------------------- */
#define APP_TITLE     "Grid Demo"
#define APP_VERSION   "1.0.0"
#define APP_AUTHOR    "HMGEE-Sample-Library"

/* ---------------------------------------------------------------------------
   Layout constants
--------------------------------------------------------------------------- */
#define WIN_WIDTH        640
#define WIN_HEIGHT       420
#define MARGIN           16
#define GRID_WIDTH       600
#define GRID_HEIGHT      260
#define BUTTON_WIDTH     100
#define BUTTON_HEIGHT    28
#define LABEL_HEIGHT     22

/* ---------------------------------------------------------------------------
   In-memory data (array of arrays – each inner array is one row)
--------------------------------------------------------------------------- */
STATIC aEmployees := { ;
   { "E001", "Alice Johnson",  "Engineering", 72000 }, ;
   { "E002", "Bob Smith",      "Sales",       58000 }, ;
   { "E003", "Carol Williams", "Marketing",   61000 }, ;
   { "E004", "David Brown",    "Support",     49000 }, ;
   { "E005", "Eva Davis",      "Engineering", 78000 }, ;
   { "E006", "Frank Miller",   "Accounting",  55000 }, ;
   { "E007", "Grace Lee",      "Human Resources", 53000 } ;
}

/* ---------------------------------------------------------------------------
   Main
--------------------------------------------------------------------------- */
FUNCTION Main()

   SET CENTURY ON

   CreateMainWindow()

RETURN NIL

/* ---------------------------------------------------------------------------
   Window creation
--------------------------------------------------------------------------- */
FUNCTION CreateMainWindow()

   DEFINE WINDOW Form_Main ;
      AT 0, 0 ;
      WIDTH WIN_WIDTH ;
      HEIGHT WIN_HEIGHT ;
      TITLE APP_TITLE + " - " + APP_VERSION ;
      MAIN ;
      NOSIZE ;
      NOMAXIMIZE

      DEFINE LABEL Label_Title
         ROW      MARGIN
         COL      MARGIN
         WIDTH    GRID_WIDTH
         HEIGHT   LABEL_HEIGHT
         VALUE    "Employees (array-based Grid)"
         FONTBOLD .T.
      END LABEL

      DEFINE GRID Grid_Employees
         ROW       MARGIN + LABEL_HEIGHT + 6
         COL       MARGIN
         WIDTH     GRID_WIDTH
         HEIGHT    GRID_HEIGHT
         HEADERS   { "ID", "Name", "Department", "Salary" }
         WIDTHS    { 70, 180, 150, 100 }
         ITEMS     aEmployees
         VALUE     1
         ON CHANGE OnGridChange()
         JUSTIFY   { GRID_JTFY_LEFT, GRID_JTFY_LEFT, GRID_JTFY_LEFT, GRID_JTFY_RIGHT }
      END GRID

      DEFINE LABEL Label_Selection
         ROW      MARGIN + LABEL_HEIGHT + GRID_HEIGHT + 20
         COL      MARGIN
         WIDTH    380
         HEIGHT   50
         VALUE    "Select a row to see its details here."
      END LABEL

      DEFINE BUTTON Button_Show
         ROW      MARGIN + LABEL_HEIGHT + GRID_HEIGHT + 20
         COL      MARGIN + 380
         WIDTH    BUTTON_WIDTH
         HEIGHT   BUTTON_HEIGHT
         CAPTION  "Show Row"
         ACTION   OnButtonShowClick()
      END BUTTON

      DEFINE BUTTON Button_Close
         ROW      MARGIN + LABEL_HEIGHT + GRID_HEIGHT + 20
         COL      MARGIN + 380 + BUTTON_WIDTH + 12
         WIDTH    BUTTON_WIDTH
         HEIGHT   BUTTON_HEIGHT
         CAPTION  "Close"
         ACTION   Form_Main.Release
      END BUTTON

      DEFINE STATUSBAR
         STATUSITEM "Grid - in-memory array of arrays" WIDTH 480
         STATUSITEM APP_VERSION WIDTH 80
      END STATUSBAR

   END WINDOW

   CENTER WINDOW Form_Main
   ACTIVATE WINDOW Form_Main

RETURN NIL

/* ---------------------------------------------------------------------------
   Event handlers
--------------------------------------------------------------------------- */
FUNCTION OnGridChange()

   LOCAL nRow := Form_Main.Grid_Employees.Value
   LOCAL aRow
   LOCAL cText

   IF nRow < 1 .OR. nRow > Len( aEmployees )
      Form_Main.Label_Selection.Value := "No row selected."
      RETURN NIL
   ENDIF

   aRow  := aEmployees[ nRow ]
   cText := "Row " + LTrim( Str( nRow ) ) + " selected" + CRLF + ;
            aRow[ 1 ] + " - " + aRow[ 2 ] + " (" + aRow[ 3 ] + ")"

   Form_Main.Label_Selection.Value := cText
   Form_Main.StatusBar.Item( 1 ) := "Selected row: " + LTrim( Str( nRow ) )

RETURN NIL

FUNCTION OnButtonShowClick()

   LOCAL nRow := Form_Main.Grid_Employees.Value
   LOCAL aRow
   LOCAL cMsg

   IF nRow < 1 .OR. nRow > Len( aEmployees )
      MsgStop( "Select a row first.", APP_TITLE )
      RETURN NIL
   ENDIF

   aRow := aEmployees[ nRow ]

   cMsg := "ID         : " + aRow[ 1 ] + CRLF + ;
           "Name       : " + aRow[ 2 ] + CRLF + ;
           "Department : " + aRow[ 3 ] + CRLF + ;
           "Salary     : " + LTrim( Transform( aRow[ 4 ], "999,999" ) )

   MsgInfo( cMsg, "Selected Row" )

RETURN NIL

/* ---------------------------------------------------------------------------
   End of file
--------------------------------------------------------------------------- */
