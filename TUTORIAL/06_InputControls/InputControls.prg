/*
 * Example      : InputControls
 * Category     : Core Controls
 * Directory    : examples/06_InputControls
 * Filename     : InputControls.prg
 * Repository Version: 1.0.0
 * Example Ver  : 1.0.0
 *
 * Purpose
 * -------
 * Demonstrates the principal input controls: TextBox, EditBox,
 * CheckBox, RadioGroup, Spinner, and DatePicker. Shows how to read
 * and write their values, perform basic validation, and restore
 * keyboard focus to an invalid control.
 *
 * Learning Objectives
 * -------------------
 * - Create and position the six core input controls
 * - Read and write control values at runtime
 * - Perform simple validation and restore focus on error
 * - Present collected values in a clear summary dialog
 * - Apply consistent layout constants for a professional appearance
 *
 * Target Platform
 * ---------------
 * Harbour MiniGUI Extended Edition + Borland C++ 5.8
 *
 * Related Examples
 * ----------------
 * 05_ToolbarsStatusBar (previous)
 * 07_Grid (next)
 *
 * Reference HMG Samples
 * ---------------------
 * SAMPLES\BASIC samples using TextBox, EditBox, CheckBox,
 * RadioGroup, Spinner, and DatePicker
 *
 * Notes
 * -----
 * No containers, no lists, no database. The form is intentionally
 * flat so the learner can focus exclusively on the input controls
 * and validation pattern.
 */

#include "minigui.ch"

/* ---------------------------------------------------------------------------
   Application metadata
--------------------------------------------------------------------------- */
#define APP_TITLE     "Input Controls"
#define APP_VERSION   "1.0.0"
#define APP_AUTHOR    "HMGEE-Sample-Library"

/* ---------------------------------------------------------------------------
   Layout constants
--------------------------------------------------------------------------- */
#define WIN_WIDTH        480
#define WIN_HEIGHT       520
#define MARGIN           20
#define LABEL_WIDTH      110
#define LABEL_HEIGHT     22
#define INPUT_WIDTH      300
#define INPUT_HEIGHT     24
#define EDIT_HEIGHT      70
#define BUTTON_WIDTH     100
#define BUTTON_HEIGHT    28
#define ROW_GAP          8
#define SECTION_GAP      14

/* ---------------------------------------------------------------------------
   Main
--------------------------------------------------------------------------- */
FUNCTION Main()

   SET CENTURY ON
   SET DATE BRITISH
   SET EPOCH TO 1950

   CreateMainWindow()

RETURN NIL

/* ---------------------------------------------------------------------------
   Window creation
--------------------------------------------------------------------------- */
FUNCTION CreateMainWindow()

   LOCAL nRow

   DEFINE WINDOW Form_Main ;
      AT 0, 0 ;
      WIDTH WIN_WIDTH ;
      HEIGHT WIN_HEIGHT ;
      TITLE APP_TITLE + " - " + APP_VERSION ;
      MAIN ;
      NOSIZE ;
      NOMAXIMIZE

      /* ----- Name ----- */
      nRow := MARGIN

      DEFINE LABEL Label_Name
         ROW      nRow
         COL      MARGIN
         WIDTH    LABEL_WIDTH
         HEIGHT   LABEL_HEIGHT
         VALUE    "Name:"
         VCENTERALIGN .T.
      END LABEL

      DEFINE TEXTBOX Text_Name
         ROW      nRow
         COL      MARGIN + LABEL_WIDTH
         WIDTH    INPUT_WIDTH
         HEIGHT   INPUT_HEIGHT
         VALUE    ""
         MAXLENGTH 40
      END TEXTBOX

      /* ----- Notes (multi-line) ----- */
      nRow += INPUT_HEIGHT + ROW_GAP

      DEFINE LABEL Label_Notes
         ROW      nRow
         COL      MARGIN
         WIDTH    LABEL_WIDTH
         HEIGHT   LABEL_HEIGHT
         VALUE    "Notes:"
         VCENTERALIGN .T.
      END LABEL

      DEFINE EDITBOX Edit_Notes
         ROW      nRow
         COL      MARGIN + LABEL_WIDTH
         WIDTH    INPUT_WIDTH
         HEIGHT   EDIT_HEIGHT
         VALUE    ""
         MAXLENGTH 200
      END EDITBOX

      /* ----- Active (checkbox) ----- */
      nRow += EDIT_HEIGHT + SECTION_GAP

      DEFINE CHECKBOX Check_Active
         ROW      nRow
         COL      MARGIN + LABEL_WIDTH
         WIDTH    INPUT_WIDTH
         HEIGHT   INPUT_HEIGHT
         CAPTION  "Active record"
         VALUE    .T.
      END CHECKBOX

      /* ----- Gender (radio group) ----- */
      nRow += INPUT_HEIGHT + SECTION_GAP

      DEFINE LABEL Label_Gender
         ROW      nRow
         COL      MARGIN
         WIDTH    LABEL_WIDTH
         HEIGHT   LABEL_HEIGHT
         VALUE    "Gender:"
         VCENTERALIGN .T.
      END LABEL

      DEFINE RADIOGROUP Radio_Gender
         ROW      nRow
         COL      MARGIN + LABEL_WIDTH
         WIDTH    INPUT_WIDTH
         HEIGHT   60
         OPTIONS  { "Female", "Male", "Other" }
         VALUE    1
         SPACING  25
      END RADIOGROUP

      /* ----- Quantity (spinner) ----- */
      nRow += 70 + SECTION_GAP

      DEFINE LABEL Label_Quantity
         ROW      nRow
         COL      MARGIN
         WIDTH    LABEL_WIDTH
         HEIGHT   LABEL_HEIGHT
         VALUE    "Quantity:"
         VCENTERALIGN .T.
      END LABEL

      DEFINE SPINNER Spinner_Quantity
         ROW      nRow
         COL      MARGIN + LABEL_WIDTH
         WIDTH    100
         HEIGHT   INPUT_HEIGHT
         VALUE    1
         RANGEMIN 0
         RANGEMAX 999
      END SPINNER

      /* ----- Birth date ----- */
      nRow += INPUT_HEIGHT + SECTION_GAP

      DEFINE LABEL Label_Birth
         ROW      nRow
         COL      MARGIN
         WIDTH    LABEL_WIDTH
         HEIGHT   LABEL_HEIGHT
         VALUE    "Birth date:"
         VCENTERALIGN .T.
      END LABEL

      DEFINE DATEPICKER Date_Birth
         ROW      nRow
         COL      MARGIN + LABEL_WIDTH
         WIDTH    140
         HEIGHT   INPUT_HEIGHT
         VALUE    Date() - 10000
         SHOWNONE .F.
      END DATEPICKER

      /* ----- Action buttons ----- */
      nRow += INPUT_HEIGHT + SECTION_GAP + 10

      DEFINE BUTTON Button_Show
         ROW      nRow
         COL      MARGIN + LABEL_WIDTH
         WIDTH    BUTTON_WIDTH
         HEIGHT   BUTTON_HEIGHT
         CAPTION  "Show Values"
         ACTION   OnButtonShowClick()
      END BUTTON

      DEFINE BUTTON Button_Clear
         ROW      nRow
         COL      MARGIN + LABEL_WIDTH + BUTTON_WIDTH + 12
         WIDTH    BUTTON_WIDTH
         HEIGHT   BUTTON_HEIGHT
         CAPTION  "Clear"
         ACTION   OnButtonClearClick()
      END BUTTON

      DEFINE BUTTON Button_Close
         ROW      nRow
         COL      MARGIN + LABEL_WIDTH + ( BUTTON_WIDTH + 12 ) * 2
         WIDTH    BUTTON_WIDTH
         HEIGHT   BUTTON_HEIGHT
         CAPTION  "Close"
         ACTION   Form_Main.Release
      END BUTTON

   END WINDOW

   CENTER WINDOW Form_Main
   ACTIVATE WINDOW Form_Main

RETURN NIL

/* ---------------------------------------------------------------------------
   Validation – returns .T. when all required fields are acceptable
--------------------------------------------------------------------------- */
FUNCTION ValidateForm()

   LOCAL cName := AllTrim( Form_Main.Text_Name.Value )

   IF Empty( cName )
      MsgStop( "Name is required.", APP_TITLE )
      Form_Main.Text_Name.SetFocus
      RETURN .F.
   ENDIF

   IF Form_Main.Spinner_Quantity.Value < 0
      MsgStop( "Quantity cannot be negative.", APP_TITLE )
      Form_Main.Spinner_Quantity.SetFocus
      RETURN .F.
   ENDIF

RETURN .T.

/* ---------------------------------------------------------------------------
   Event handlers
--------------------------------------------------------------------------- */
FUNCTION OnButtonShowClick()

   LOCAL cSummary
   LOCAL cGender
   LOCAL aGender := { "Female", "Male", "Other" }

   IF ! ValidateForm()
      RETURN NIL
   ENDIF

   cGender := aGender[ Form_Main.Radio_Gender.Value ]

   cSummary := "Name      : " + AllTrim( Form_Main.Text_Name.Value ) + CRLF + ;
               "Notes     : " + AllTrim( Form_Main.Edit_Notes.Value ) + CRLF + ;
               "Active    : " + iif( Form_Main.Check_Active.Value, "Yes", "No" ) + CRLF + ;
               "Gender    : " + cGender + CRLF + ;
               "Quantity  : " + LTrim( Str( Form_Main.Spinner_Quantity.Value ) ) + CRLF + ;
               "Birth date: " + DToC( Form_Main.Date_Birth.Value )

   MsgInfo( cSummary, "Collected Values" )

RETURN NIL

FUNCTION OnButtonClearClick()

   Form_Main.Text_Name.Value        := ""
   Form_Main.Edit_Notes.Value       := ""
   Form_Main.Check_Active.Value     := .T.
   Form_Main.Radio_Gender.Value     := 1
   Form_Main.Spinner_Quantity.Value := 1
   Form_Main.Date_Birth.Value       := Date() - 10000

   Form_Main.Text_Name.SetFocus

RETURN NIL

/* ---------------------------------------------------------------------------
   End of file
--------------------------------------------------------------------------- */
