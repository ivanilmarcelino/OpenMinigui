/*
 * Example      : CompleteDBFApplication
 * Category     : Complete Applications
 * Directory    : examples/09_CompleteDBFApplication
 * Filename     : CompleteDBFApplication.prg
 * Repository Version: 1.0.0
 * Example Ver  : 1.0.0
 *
 * Purpose
 * -------
 * A complete, readable DBF business application integrating menus,
 * toolbar, status bar, form fields, navigation, CRUD, seek, grid list,
 * and a simple MiniPrint report over a single CUSTOMER table.
 *
 * Learning Objectives
 * -------------------
 * - Combine techniques from examples 01-08 into one coherent app
 * - Structure Main / window / data / handlers clearly
 * - Provide a realistic but approachable maintenance screen
 *
 * Target Platform
 * ---------------
 * Harbour MiniGUI Extended Edition + Borland C++ 5.8
 *
 * Related Examples
 * ----------------
 * 08_DBF (previous)
 * (final sample in the tutorial path)
 *
 * Reference HMG Samples
 * ---------------------
 * Form-oriented DBF samples under SAMPLES\BASIC
 */

#include "minigui.ch"
#include "miniprint.ch"

#define APP_TITLE     "Customer Maintenance"
#define APP_VERSION   "1.0.0"
#define APP_AUTHOR    "HMGEE-Sample-Library"

#define WIN_WIDTH     720
#define WIN_HEIGHT    480
#define MARGIN        12
#define LABEL_WIDTH   80
#define INPUT_HEIGHT  24
#define BUTTON_WIDTH  70
#define BUTTON_HEIGHT 26

STATIC aCodeList := {}

FUNCTION Main()

   SET CENTURY ON
   SET DATE BRITISH
   SET EPOCH TO 1950
   SET DELETED ON

   EnsureData()
   CreateMainWindow()

RETURN NIL

FUNCTION EnsureData()

   IF ! File( "CUSTOMER.DBF" )
      DbCreate( "CUSTOMER", { ;
         { "CODE",   "C",  6, 0 }, ;
         { "NAME",   "C", 30, 0 }, ;
         { "CITY",   "C", 20, 0 }, ;
         { "PHONE",  "C", 15, 0 }, ;
         { "ACTIVE", "L",  1, 0 } ;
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

      DEFINE MAIN MENU
         POPUP "&File"
            ITEM "&New" ACTION OnNew()
            ITEM "&Save" ACTION OnSave()
            ITEM "&Delete" ACTION OnDelete()
            SEPARATOR
            ITEM "&Print" ACTION OnPrint()
            SEPARATOR
            ITEM "E&xit" ACTION Form_Main.Release
         END POPUP
         POPUP "&Navigate"
            ITEM "&First" ACTION ( DbGoTop(), LoadForm() )
            ITEM "&Previous" ACTION ( DbSkip( -1 ), iif( Bof(), DbGoTop(), NIL ), LoadForm() )
            ITEM "&Next" ACTION ( DbSkip( 1 ), iif( Eof(), DbGoBottom(), NIL ), LoadForm() )
            ITEM "&Last" ACTION ( DbGoBottom(), LoadForm() )
            SEPARATOR
            ITEM "&Seek" ACTION OnSeek()
         END POPUP
         POPUP "&Help"
            ITEM "&About" ACTION MsgInfo( APP_TITLE + " v" + APP_VERSION + CRLF + ;
               "HMGEE-Sample-Library complete DBF application.", "About" )
         END POPUP
      END MENU

      DEFINE TOOLBAR ToolBar_Main BUTTONSIZE 72, 26 FLAT BORDER
         BUTTON Button_TbNew CAPTION "New" ACTION OnNew() TOOLTIP "New record"
         BUTTON Button_TbSave CAPTION "Save" ACTION OnSave() TOOLTIP "Save record"
         BUTTON Button_TbDel CAPTION "Delete" ACTION OnDelete() TOOLTIP "Delete record"
         BUTTON Button_TbPrint CAPTION "Print" ACTION OnPrint() TOOLTIP "Print list"
      END TOOLBAR

      nRow := 50

      DEFINE LABEL Label_Code
         ROW      nRow
         COL      MARGIN
         WIDTH    LABEL_WIDTH
         HEIGHT   INPUT_HEIGHT
         VALUE    "Code:"
         VCENTERALIGN .T.
      END LABEL

      DEFINE TEXTBOX Text_Code
         ROW      nRow
         COL      MARGIN + LABEL_WIDTH
         WIDTH    90
         HEIGHT   INPUT_HEIGHT
         VALUE    ""
         MAXLENGTH 6
      END TEXTBOX

      nRow += INPUT_HEIGHT + 8

      DEFINE LABEL Label_Name
         ROW      nRow
         COL      MARGIN
         WIDTH    LABEL_WIDTH
         HEIGHT   INPUT_HEIGHT
         VALUE    "Name:"
         VCENTERALIGN .T.
      END LABEL

      DEFINE TEXTBOX Text_Name
         ROW      nRow
         COL      MARGIN + LABEL_WIDTH
         WIDTH    260
         HEIGHT   INPUT_HEIGHT
         VALUE    ""
         MAXLENGTH 30
      END TEXTBOX

      nRow += INPUT_HEIGHT + 8

      DEFINE LABEL Label_City
         ROW      nRow
         COL      MARGIN
         WIDTH    LABEL_WIDTH
         HEIGHT   INPUT_HEIGHT
         VALUE    "City:"
         VCENTERALIGN .T.
      END LABEL

      DEFINE TEXTBOX Text_City
         ROW      nRow
         COL      MARGIN + LABEL_WIDTH
         WIDTH    200
         HEIGHT   INPUT_HEIGHT
         VALUE    ""
         MAXLENGTH 20
      END TEXTBOX

      nRow += INPUT_HEIGHT + 8

      DEFINE LABEL Label_Phone
         ROW      nRow
         COL      MARGIN
         WIDTH    LABEL_WIDTH
         HEIGHT   INPUT_HEIGHT
         VALUE    "Phone:"
         VCENTERALIGN .T.
      END LABEL

      DEFINE TEXTBOX Text_Phone
         ROW      nRow
         COL      MARGIN + LABEL_WIDTH
         WIDTH    140
         HEIGHT   INPUT_HEIGHT
         VALUE    ""
         MAXLENGTH 15
      END TEXTBOX

      nRow += INPUT_HEIGHT + 8

      DEFINE CHECKBOX Check_Active
         ROW      nRow
         COL      MARGIN + LABEL_WIDTH
         WIDTH    120
         HEIGHT   INPUT_HEIGHT
         CAPTION  "Active"
         VALUE    .T.
      END CHECKBOX

      nRow += INPUT_HEIGHT + 16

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
         COL      MARGIN + BUTTON_WIDTH + 4
         WIDTH    BUTTON_WIDTH
         HEIGHT   BUTTON_HEIGHT
         CAPTION  "<"
         ACTION   ( DbSkip( -1 ), iif( Bof(), DbGoTop(), NIL ), LoadForm() )
      END BUTTON

      DEFINE BUTTON Button_Next
         ROW      nRow
         COL      MARGIN + ( BUTTON_WIDTH + 4 ) * 2
         WIDTH    BUTTON_WIDTH
         HEIGHT   BUTTON_HEIGHT
         CAPTION  ">"
         ACTION   ( DbSkip( 1 ), iif( Eof(), DbGoBottom(), NIL ), LoadForm() )
      END BUTTON

      DEFINE BUTTON Button_Last
         ROW      nRow
         COL      MARGIN + ( BUTTON_WIDTH + 4 ) * 3
         WIDTH    BUTTON_WIDTH
         HEIGHT   BUTTON_HEIGHT
         CAPTION  ">|"
         ACTION   ( DbGoBottom(), LoadForm() )
      END BUTTON

      DEFINE BUTTON Button_Seek
         ROW      nRow
         COL      MARGIN + ( BUTTON_WIDTH + 4 ) * 4
         WIDTH    BUTTON_WIDTH
         HEIGHT   BUTTON_HEIGHT
         CAPTION  "Seek"
         ACTION   OnSeek()
      END BUTTON

      DEFINE LABEL Label_List
         ROW      50
         COL      420
         WIDTH    260
         HEIGHT   20
         VALUE    "Customers"
         FONTBOLD .T.
      END LABEL

      DEFINE GRID Grid_List
         ROW      72
         COL      420
         WIDTH    270
         HEIGHT   280
         HEADERS  { "Code", "Name" }
         WIDTHS   { 60, 180 }
         ITEMS    {}
         VALUE    1
         ON CHANGE OnGridChange()
      END GRID

      DEFINE STATUSBAR
         STATUSITEM "" WIDTH 500
         STATUSITEM APP_VERSION WIDTH 80
      END STATUSBAR

   END WINDOW

   RefreshGrid()
   LoadForm()
   CENTER WINDOW Form_Main
   ACTIVATE WINDOW Form_Main

RETURN NIL

FUNCTION LoadForm()

   IF LastRec() == 0 .OR. Eof()
      Form_Main.Text_Code.Value := ""
      Form_Main.Text_Name.Value := ""
      Form_Main.Text_City.Value := ""
      Form_Main.Text_Phone.Value := ""
      Form_Main.Check_Active.Value := .T.
      Form_Main.StatusBar.Item( 1 ) := "No records"
      RETURN NIL
   ENDIF

   Form_Main.Text_Code.Value := AllTrim( CUSTOMER->CODE )
   Form_Main.Text_Name.Value := AllTrim( CUSTOMER->NAME )
   Form_Main.Text_City.Value := AllTrim( CUSTOMER->CITY )
   Form_Main.Text_Phone.Value := AllTrim( CUSTOMER->PHONE )
   Form_Main.Check_Active.Value := CUSTOMER->ACTIVE
   Form_Main.StatusBar.Item( 1 ) := "Record " + LTrim( Str( RecNo() ) ) + ;
      " of " + LTrim( Str( LastRec() ) )

RETURN NIL

FUNCTION RefreshGrid()

   LOCAL nRec := RecNo()

   aCodeList := {}
   Form_Main.Grid_List.DeleteAllItems
   GO TOP
   DO WHILE ! Eof()
      AAdd( aCodeList, AllTrim( CUSTOMER->CODE ) )
      Form_Main.Grid_List.AddItem( { AllTrim( CUSTOMER->CODE ), AllTrim( CUSTOMER->NAME ) } )
      SKIP
   ENDDO
   IF nRec > 0 .AND. nRec <= LastRec()
      GO nRec
   ELSE
      GO TOP
   ENDIF

RETURN NIL

FUNCTION OnGridChange()

   LOCAL n := Form_Main.Grid_List.Value
   LOCAL cCode

   IF n < 1 .OR. n > Len( aCodeList )
      RETURN NIL
   ENDIF
   cCode := aCodeList[ n ]
   IF DbSeek( cCode )
      LoadForm()
   ENDIF

RETURN NIL

FUNCTION OnNew()

   Form_Main.Text_Code.Value := ""
   Form_Main.Text_Name.Value := ""
   Form_Main.Text_City.Value := ""
   Form_Main.Text_Phone.Value := ""
   Form_Main.Check_Active.Value := .T.
   Form_Main.Text_Code.SetFocus
   Form_Main.StatusBar.Item( 1 ) := "New record - enter data and Save"

RETURN NIL

FUNCTION OnSave()

   LOCAL cCode := AllTrim( Form_Main.Text_Code.Value )

   IF Empty( cCode )
      MsgStop( "Code is required.", APP_TITLE )
      Form_Main.Text_Code.SetFocus
      RETURN NIL
   ENDIF

   IF ! DbSeek( cCode )
      APPEND BLANK
   ENDIF

   IF ! RLock()
      MsgStop( "Cannot lock record.", APP_TITLE )
      RETURN NIL
   ENDIF

   REPLACE CODE WITH cCode
   REPLACE NAME WITH AllTrim( Form_Main.Text_Name.Value )
   REPLACE CITY WITH AllTrim( Form_Main.Text_City.Value )
   REPLACE PHONE WITH AllTrim( Form_Main.Text_Phone.Value )
   REPLACE ACTIVE WITH Form_Main.Check_Active.Value
   DbUnlock()

   RefreshGrid()
   LoadForm()
   MsgInfo( "Record saved.", APP_TITLE )

RETURN NIL

FUNCTION OnDelete()

   IF LastRec() == 0 .OR. Eof()
      MsgStop( "No record to delete.", APP_TITLE )
      RETURN NIL
   ENDIF

   IF ! MsgYesNo( "Delete " + AllTrim( CUSTOMER->CODE ) + "?", APP_TITLE )
      RETURN NIL
   ENDIF

   IF ! RLock()
      MsgStop( "Cannot lock record.", APP_TITLE )
      RETURN NIL
   ENDIF

   DELETE
   DbUnlock()
   DbSkip( 1 )
   IF Eof()
      DbGoBottom()
   ENDIF
   RefreshGrid()
   LoadForm()

RETURN NIL

FUNCTION OnSeek()

   LOCAL cCode := AllTrim( Form_Main.Text_Code.Value )

   IF Empty( cCode )
      MsgStop( "Enter a Code to seek.", APP_TITLE )
      RETURN NIL
   ENDIF

   IF DbSeek( cCode )
      LoadForm()
   ELSE
      MsgStop( "Not found: " + cCode, APP_TITLE )
   ENDIF

RETURN NIL

FUNCTION OnPrint()

   LOCAL nRow
   LOCAL nRec
   LOCAL cLine

   nRec := RecNo()
   SELECT PRINTER DEFAULT PREVIEW
   START PRINTDOC NAME "Customer List"
   START PRINTPAGE
      nRow := 15
      @ nRow, 20 PRINT APP_TITLE FONT "Arial" SIZE 14 BOLD
      nRow += 10
      @ nRow, 20 PRINT "Code    Name                            City            Phone" ;
         FONT "Courier New" SIZE 9 BOLD
      nRow += 6
      @ nRow, 20 PRINT Replicate( "-", 72 ) FONT "Courier New" SIZE 9
      nRow += 6
      GO TOP
      DO WHILE ! Eof()
         cLine := PadR( AllTrim( CUSTOMER->CODE ), 6 ) + "  " + ;
                  PadR( AllTrim( CUSTOMER->NAME ), 30 ) + "  " + ;
                  PadR( AllTrim( CUSTOMER->CITY ), 14 ) + "  " + ;
                  AllTrim( CUSTOMER->PHONE )
         @ nRow, 20 PRINT cLine FONT "Courier New" SIZE 9
         nRow += 6
         IF nRow > 270
            END PRINTPAGE
            START PRINTPAGE
            nRow := 15
         ENDIF
         SKIP
      ENDDO
   END PRINTPAGE
   END PRINTDOC
   IF nRec > 0 .AND. nRec <= LastRec()
      GO nRec
   ENDIF
   LoadForm()

RETURN NIL

FUNCTION CloseData()

   IF Select( "CUSTOMER" ) > 0
      CUSTOMER->( DbCloseArea() )
   ENDIF

RETURN NIL
