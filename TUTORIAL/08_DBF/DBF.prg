/*
 * Example      : DBF
 * Category     : Advanced Controls & Data
 * Directory    : examples/08_DBF
 * Filename     : DBF.prg
 * Repository Version: 1.0.0
 * Example Ver  : 1.0.0
 *
 * Purpose
 * -------
 * Demonstrates structured DBF access for a business form: open/close,
 * navigate, append, edit, delete, and simple index usage. The form is
 * bound to field values rather than using Browse/Grid as the primary UI.
 *
 * Learning Objectives
 * -------------------
 * - Create a DBF on first run and open it as a work area
 * - Navigate first / previous / next / last
 * - Display and edit field values on a form
 * - Append a new record and save changes
 * - Mark a record for deletion
 * - Build a simple index and seek by key
 * - Close the work area cleanly on exit
 *
 * Target Platform
 * ---------------
 * Harbour MiniGUI Extended Edition + Borland C++ 5.8
 *
 * Related Examples
 * ----------------
 * 07_Grid (previous)
 * 09_CompleteDBFApplication (next)
 *
 * Reference HMG Samples
 * ---------------------
 * SAMPLES\BASIC DBF / Browse form-oriented samples
 *
 * Notes
 * -----
 * Single CUSTOMER.DBF. No SQL. Form-centric UI so the learner focuses
 * on the DBF lifecycle itself.
 */

#include "minigui.ch"

/* ---------------------------------------------------------------------------
   Application metadata
--------------------------------------------------------------------------- */
#define APP_TITLE     "DBF Demo"
#define APP_VERSION   "1.0.0"
#define APP_AUTHOR    "HMGEE-Sample-Library"

/* ---------------------------------------------------------------------------
   Layout constants
--------------------------------------------------------------------------- */
#define WIN_WIDTH        480
#define WIN_HEIGHT       380
#define MARGIN           16
#define LABEL_WIDTH      90
#define LABEL_HEIGHT     22
#define INPUT_WIDTH      280
#define INPUT_HEIGHT     24
#define BUTTON_WIDTH     70
#define BUTTON_HEIGHT    28
#define ROW_GAP          10

/* ---------------------------------------------------------------------------
   Main
--------------------------------------------------------------------------- */
FUNCTION Main()

   SET CENTURY ON
   SET DATE BRITISH
   SET EPOCH TO 1950
   SET DELETED ON

   EnsureSampleData()
   CreateMainWindow()

RETURN NIL

/* ---------------------------------------------------------------------------
   Create CUSTOMER.DBF + index on first run
--------------------------------------------------------------------------- */
FUNCTION EnsureSampleData()

   IF ! File( "CUSTOMER.DBF" )
      DbCreate( "CUSTOMER", { ;
         { "CODE",    "C",  6, 0 }, ;
         { "NAME",    "C", 30, 0 }, ;
         { "CITY",    "C", 20, 0 }, ;
         { "PHONE",   "C", 15, 0 }, ;
         { "ACTIVE",  "L",  1, 0 } ;
      } )

      USE CUSTOMER NEW
      APPEND BLANK
      REPLACE CODE WITH "C001", NAME WITH "Alice Johnson", CITY WITH "London", PHONE WITH "020-1111", ACTIVE WITH .T.
      APPEND BLANK
      REPLACE CODE WITH "C002", NAME WITH "Bob Smith", CITY WITH "Manchester", PHONE WITH "0161-2222", ACTIVE WITH .T.
      APPEND BLANK
      REPLACE CODE WITH "C003", NAME WITH "Carol Williams", CITY WITH "Bristol", PHONE WITH "0117-3333", ACTIVE WITH .F.
      APPEND BLANK
      REPLACE CODE WITH "C004", NAME WITH "David Brown", CITY WITH "Leeds", PHONE WITH "0113-4444", ACTIVE WITH .T.
      APPEND BLANK
      REPLACE CODE WITH "C005", NAME WITH "Eva Davis", CITY WITH "London", PHONE WITH "020-5555", ACTIVE WITH .T.
      INDEX ON CODE TO CUSTOMER
      CLOSE
   ENDIF

   IF ! File( "CUSTOMER.NTX" ) .AND. ! File( "CUSTOMER.CDX" )
      USE CUSTOMER NEW
      INDEX ON CODE TO CUSTOMER
      CLOSE
   ENDIF

RETURN NIL

/* ---------------------------------------------------------------------------
   Window creation
--------------------------------------------------------------------------- */
FUNCTION CreateMainWindow()

   LOCAL nRow

   USE CUSTOMER INDEX CUSTOMER NEW SHARED
   GO TOP

   DEFINE WINDOW Form_Main ;
      AT 0, 0 ;
      WIDTH WIN_WIDTH ;
      HEIGHT WIN_HEIGHT ;
      TITLE APP_TITLE + " - " + APP_VERSION ;
      MAIN ;
      NOSIZE ;
      NOMAXIMIZE ;
      ON RELEASE CloseData()

      /* ----- Code ----- */
      nRow := MARGIN

      DEFINE LABEL Label_Code
         ROW      nRow
         COL      MARGIN
         WIDTH    LABEL_WIDTH
         HEIGHT   LABEL_HEIGHT
         VALUE    "Code:"
         VCENTERALIGN .T.
      END LABEL

      DEFINE TEXTBOX Text_Code
         ROW      nRow
         COL      MARGIN + LABEL_WIDTH
         WIDTH    100
         HEIGHT   INPUT_HEIGHT
         VALUE    ""
         MAXLENGTH 6
      END TEXTBOX

      /* ----- Name ----- */
      nRow += INPUT_HEIGHT + ROW_GAP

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
         MAXLENGTH 30
      END TEXTBOX

      /* ----- City ----- */
      nRow += INPUT_HEIGHT + ROW_GAP

      DEFINE LABEL Label_City
         ROW      nRow
         COL      MARGIN
         WIDTH    LABEL_WIDTH
         HEIGHT   LABEL_HEIGHT
         VALUE    "City:"
         VCENTERALIGN .T.
      END LABEL

      DEFINE TEXTBOX Text_City
         ROW      nRow
         COL      MARGIN + LABEL_WIDTH
         WIDTH    INPUT_WIDTH
         HEIGHT   INPUT_HEIGHT
         VALUE    ""
         MAXLENGTH 20
      END TEXTBOX

      /* ----- Phone ----- */
      nRow += INPUT_HEIGHT + ROW_GAP

      DEFINE LABEL Label_Phone
         ROW      nRow
         COL      MARGIN
         WIDTH    LABEL_WIDTH
         HEIGHT   LABEL_HEIGHT
         VALUE    "Phone:"
         VCENTERALIGN .T.
      END LABEL

      DEFINE TEXTBOX Text_Phone
         ROW      nRow
         COL      MARGIN + LABEL_WIDTH
         WIDTH    160
         HEIGHT   INPUT_HEIGHT
         VALUE    ""
         MAXLENGTH 15
      END TEXTBOX

      /* ----- Active ----- */
      nRow += INPUT_HEIGHT + ROW_GAP

      DEFINE CHECKBOX Check_Active
         ROW      nRow
         COL      MARGIN + LABEL_WIDTH
         WIDTH    120
         HEIGHT   INPUT_HEIGHT
         CAPTION  "Active"
         VALUE    .T.
      END CHECKBOX

      /* ----- Navigation ----- */
      nRow := 210

      DEFINE BUTTON Button_First
         ROW      nRow
         COL      MARGIN
         WIDTH    BUTTON_WIDTH
         HEIGHT   BUTTON_HEIGHT
         CAPTION  "|<"
         ACTION   ( DbGoTop(), LoadForm() )
      END BUTTON

      DEFINE BUTTON Button_Prev
         ROW      nRow
         COL      MARGIN + BUTTON_WIDTH + 6
         WIDTH    BUTTON_WIDTH
         HEIGHT   BUTTON_HEIGHT
         CAPTION  "<"
         ACTION   ( DbSkip( -1 ), iif( Bof(), DbGoTop(), NIL ), LoadForm() )
      END BUTTON

      DEFINE BUTTON Button_Next
         ROW      nRow
         COL      MARGIN + ( BUTTON_WIDTH + 6 ) * 2
         WIDTH    BUTTON_WIDTH
         HEIGHT   BUTTON_HEIGHT
         CAPTION  ">"
         ACTION   ( DbSkip( 1 ), iif( Eof(), DbGoBottom(), NIL ), LoadForm() )
      END BUTTON

      DEFINE BUTTON Button_Last
         ROW      nRow
         COL      MARGIN + ( BUTTON_WIDTH + 6 ) * 3
         WIDTH    BUTTON_WIDTH
         HEIGHT   BUTTON_HEIGHT
         CAPTION  ">|"
         ACTION   ( DbGoBottom(), LoadForm() )
      END BUTTON

      /* ----- CRUD ----- */
      nRow := 250

      DEFINE BUTTON Button_New
         ROW      nRow
         COL      MARGIN
         WIDTH    BUTTON_WIDTH
         HEIGHT   BUTTON_HEIGHT
         CAPTION  "New"
         ACTION   OnButtonNewClick()
      END BUTTON

      DEFINE BUTTON Button_Save
         ROW      nRow
         COL      MARGIN + BUTTON_WIDTH + 6
         WIDTH    BUTTON_WIDTH
         HEIGHT   BUTTON_HEIGHT
         CAPTION  "Save"
         ACTION   OnButtonSaveClick()
      END BUTTON

      DEFINE BUTTON Button_Delete
         ROW      nRow
         COL      MARGIN + ( BUTTON_WIDTH + 6 ) * 2
         WIDTH    BUTTON_WIDTH
         HEIGHT   BUTTON_HEIGHT
         CAPTION  "Delete"
         ACTION   OnButtonDeleteClick()
      END BUTTON

      DEFINE BUTTON Button_Seek
         ROW      nRow
         COL      MARGIN + ( BUTTON_WIDTH + 6 ) * 3
         WIDTH    BUTTON_WIDTH
         HEIGHT   BUTTON_HEIGHT
         CAPTION  "Seek"
         ACTION   OnButtonSeekClick()
      END BUTTON

      DEFINE BUTTON Button_Close
         ROW      nRow
         COL      MARGIN + ( BUTTON_WIDTH + 6 ) * 4
         WIDTH    BUTTON_WIDTH
         HEIGHT   BUTTON_HEIGHT
         CAPTION  "Close"
         ACTION   Form_Main.Release
      END BUTTON

      DEFINE STATUSBAR
         STATUSITEM "" WIDTH 360
         STATUSITEM APP_VERSION WIDTH 80
      END STATUSBAR

   END WINDOW

   LoadForm()
   CENTER WINDOW Form_Main
   ACTIVATE WINDOW Form_Main

RETURN NIL

/* ---------------------------------------------------------------------------
   Load current record into the form
--------------------------------------------------------------------------- */
FUNCTION LoadForm()

   IF Eof() .OR. ( Bof() .AND. LastRec() == 0 )
      Form_Main.Text_Code.Value    := ""
      Form_Main.Text_Name.Value    := ""
      Form_Main.Text_City.Value    := ""
      Form_Main.Text_Phone.Value   := ""
      Form_Main.Check_Active.Value := .T.
      Form_Main.StatusBar.Item( 1 ) := "No records"
      RETURN NIL
   ENDIF

   Form_Main.Text_Code.Value    := AllTrim( CUSTOMER->CODE )
   Form_Main.Text_Name.Value    := AllTrim( CUSTOMER->NAME )
   Form_Main.Text_City.Value    := AllTrim( CUSTOMER->CITY )
   Form_Main.Text_Phone.Value   := AllTrim( CUSTOMER->PHONE )
   Form_Main.Check_Active.Value := CUSTOMER->ACTIVE

   Form_Main.StatusBar.Item( 1 ) := ;
      "Record " + LTrim( Str( RecNo() ) ) + " of " + LTrim( Str( LastRec() ) )

RETURN NIL

/* ---------------------------------------------------------------------------
   New / Save / Delete / Seek
--------------------------------------------------------------------------- */
FUNCTION OnButtonNewClick()

   Form_Main.Text_Code.Value    := ""
   Form_Main.Text_Name.Value    := ""
   Form_Main.Text_City.Value    := ""
   Form_Main.Text_Phone.Value   := ""
   Form_Main.Check_Active.Value := .T.
   Form_Main.Text_Code.SetFocus
   Form_Main.StatusBar.Item( 1 ) := "New record – enter data and Save"

RETURN NIL

FUNCTION OnButtonSaveClick()

   LOCAL cCode := AllTrim( Form_Main.Text_Code.Value )

   IF Empty( cCode )
      MsgStop( "Code is required.", APP_TITLE )
      Form_Main.Text_Code.SetFocus
      RETURN NIL
   ENDIF

   IF DbSeek( cCode )
      // update existing record
   ELSE
      APPEND BLANK
   ENDIF

   // SHARED mode requires a record lock before REPLACE
   IF ! RLock()
      MsgStop( "Cannot lock record for update.", APP_TITLE )
      RETURN NIL
   ENDIF

   REPLACE CODE   WITH cCode
   REPLACE NAME   WITH AllTrim( Form_Main.Text_Name.Value )
   REPLACE CITY   WITH AllTrim( Form_Main.Text_City.Value )
   REPLACE PHONE  WITH AllTrim( Form_Main.Text_Phone.Value )
   REPLACE ACTIVE WITH Form_Main.Check_Active.Value

   DbUnlock()

   LoadForm()
   Form_Main.StatusBar.Item( 1 ) := "Record saved"
   MsgInfo( "Record saved.", APP_TITLE )

RETURN NIL

FUNCTION OnButtonDeleteClick()

   IF LastRec() == 0 .OR. Eof()
      MsgStop( "No record to delete.", APP_TITLE )
      RETURN NIL
   ENDIF

   IF ! MsgYesNo( "Delete customer " + AllTrim( CUSTOMER->CODE ) + "?", APP_TITLE )
      RETURN NIL
   ENDIF

   // SHARED mode requires a record lock before DELETE
   IF ! RLock()
      MsgStop( "Cannot lock record for delete.", APP_TITLE )
      RETURN NIL
   ENDIF

   DELETE
   DbUnlock()

   DbSkip( 1 )
   IF Eof()
      DbGoBottom()
   ENDIF
   LoadForm()
   Form_Main.StatusBar.Item( 1 ) := "Record deleted (marked)"

RETURN NIL

FUNCTION OnButtonSeekClick()

   LOCAL cCode := AllTrim( Form_Main.Text_Code.Value )

   IF Empty( cCode )
      MsgStop( "Enter a Code to seek.", APP_TITLE )
      Form_Main.Text_Code.SetFocus
      RETURN NIL
   ENDIF

   IF DbSeek( cCode )
      LoadForm()
      Form_Main.StatusBar.Item( 1 ) := "Found: " + cCode
   ELSE
      MsgStop( "Code not found: " + cCode, APP_TITLE )
   ENDIF

RETURN NIL

/* ---------------------------------------------------------------------------
   Close work area
--------------------------------------------------------------------------- */
FUNCTION CloseData()

   IF Select( "CUSTOMER" ) > 0
      CUSTOMER->( DbCloseArea() )
   ENDIF

RETURN NIL

/* ---------------------------------------------------------------------------
   End of file
--------------------------------------------------------------------------- */
