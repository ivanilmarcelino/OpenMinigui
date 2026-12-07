/*
 * Example      : MessageBox
 * Category     : Basic
 * Directory    : examples/02_MessageBox
 * Filename     : MessageBox.prg
 * Repository Version: 1.0.0
 * Example Ver  : 1.0.0
 *
 * Purpose
 * -------
 * Demonstrates the four standard HMG Extended message dialogs:
 * MsgInfo, MsgStop, MsgYesNo, and MsgExclamation.
 *
 * Learning Objectives
 * -------------------
 * - Display informational, stop, yes/no, and exclamation dialogs
 * - Capture and act on the return value of MsgYesNo
 * - Keep event handlers focused on a single responsibility
 * - Reinforce the window structure introduced in 01_HelloWorld
 *
 * Target Platform
 * ---------------
 * Harbour MiniGUI Extended Edition + Borland C++ 5.8
 *
 * Related Examples
 * ----------------
 * 01_HelloWorld (previous)
 * 03_BasicControls (next)
 *
 * Reference HMG Samples
 * ---------------------
 * Various samples that call MsgInfo / MsgStop / MsgYesNo
 *
 * Notes
 * -----
 * The window contains only buttons that trigger the dialogs.
 * No other controls are introduced.
 */

#include "minigui.ch"

/* ---------------------------------------------------------------------------
   Application metadata
--------------------------------------------------------------------------- */
#define APP_TITLE     "MessageBox Demo"
#define APP_VERSION   "1.0.0"
#define APP_AUTHOR    "HMGEE-Sample-Library"

/* ---------------------------------------------------------------------------
   Layout constants
--------------------------------------------------------------------------- */
#define WIN_WIDTH       360
#define WIN_HEIGHT      280
#define MARGIN          20
#define BUTTON_WIDTH    140
#define BUTTON_HEIGHT   30
#define BUTTON_GAP      12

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

      DEFINE BUTTON Button_Info
         ROW      MARGIN
         COL      ( WIN_WIDTH - BUTTON_WIDTH ) / 2
         WIDTH    BUTTON_WIDTH
         HEIGHT   BUTTON_HEIGHT
         CAPTION  "MsgInfo"
         ACTION   OnButtonInfoClick()
      END BUTTON

      DEFINE BUTTON Button_Stop
         ROW      MARGIN + ( BUTTON_HEIGHT + BUTTON_GAP ) * 1
         COL      ( WIN_WIDTH - BUTTON_WIDTH ) / 2
         WIDTH    BUTTON_WIDTH
         HEIGHT   BUTTON_HEIGHT
         CAPTION  "MsgStop"
         ACTION   OnButtonStopClick()
      END BUTTON

      DEFINE BUTTON Button_Exclamation
         ROW      MARGIN + ( BUTTON_HEIGHT + BUTTON_GAP ) * 2
         COL      ( WIN_WIDTH - BUTTON_WIDTH ) / 2
         WIDTH    BUTTON_WIDTH
         HEIGHT   BUTTON_HEIGHT
         CAPTION  "MsgExclamation"
         ACTION   OnButtonExclamationClick()
      END BUTTON

      DEFINE BUTTON Button_YesNo
         ROW      MARGIN + ( BUTTON_HEIGHT + BUTTON_GAP ) * 3
         COL      ( WIN_WIDTH - BUTTON_WIDTH ) / 2
         WIDTH    BUTTON_WIDTH
         HEIGHT   BUTTON_HEIGHT
         CAPTION  "MsgYesNo"
         ACTION   OnButtonYesNoClick()
      END BUTTON

      DEFINE BUTTON Button_Close
         ROW      MARGIN + ( BUTTON_HEIGHT + BUTTON_GAP ) * 4 + 8
         COL      ( WIN_WIDTH - BUTTON_WIDTH ) / 2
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
   Event handlers – each performs one clear responsibility
--------------------------------------------------------------------------- */
FUNCTION OnButtonInfoClick()

   MsgInfo( "This is an informational message.", APP_TITLE )

RETURN NIL

FUNCTION OnButtonStopClick()

   MsgStop( "This is a stop (error) message.", APP_TITLE )

RETURN NIL

FUNCTION OnButtonYesNoClick()

   LOCAL lAnswer

   lAnswer := MsgYesNo( "Do you want to continue?", APP_TITLE )

   IF lAnswer
      MsgInfo( "You chose Yes.", APP_TITLE )
   ELSE
      MsgInfo( "You chose No.", APP_TITLE )
   ENDIF

RETURN NIL

FUNCTION OnButtonExclamationClick()

   MsgExclamation( "This is an exclamation message.", APP_TITLE )

RETURN NIL

/* ---------------------------------------------------------------------------
   End of file
--------------------------------------------------------------------------- */
