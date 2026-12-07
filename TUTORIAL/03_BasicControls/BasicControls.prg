/*
 * Example      : BasicControls
 * Category     : Basic
 * Directory    : examples/03_BasicControls
 * Filename     : BasicControls.prg
 * Repository Version: 1.0.0
 * Example Ver  : 1.0.0
 *
 * Purpose
 * -------
 * Demonstrates the two most fundamental visual controls – Label and
 * Button – together with clean, intentional layout using margins and
 * consistent spacing.
 *
 * Learning Objectives
 * -------------------
 * - Create and position LABEL controls
 * - Create and position BUTTON controls
 * - Apply consistent margins and spacing with symbolic constants
 * - Handle simple button actions that update a label
 * - Reinforce the window and event-handler structure from previous examples
 *
 * Target Platform
 * ---------------
 * Harbour MiniGUI Extended Edition + Borland C++ 5.8
 *
 * Related Examples
 * ----------------
 * 02_MessageBox (previous)
 * 04_Menus (next)
 *
 * Reference HMG Samples
 * ---------------------
 * SAMPLES\BASIC\HELLO_WORLD
 * Various SAMPLES\BASIC that use LABEL and BUTTON
 *
 * Notes
 * -----
 * Only Label and Button are introduced. No other controls appear so the
 * learner can focus on positioning, naming, and simple interaction.
 */

#include "minigui.ch"

/* ---------------------------------------------------------------------------
   Application metadata
--------------------------------------------------------------------------- */
#define APP_TITLE     "Basic Controls"
#define APP_VERSION   "1.0.0"
#define APP_AUTHOR    "HMGEE-Sample-Library"

/* ---------------------------------------------------------------------------
   Layout constants
--------------------------------------------------------------------------- */
#define WIN_WIDTH       420
#define WIN_HEIGHT      260
#define MARGIN          20
#define LABEL_HEIGHT    24
#define BUTTON_WIDTH    110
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

      DEFINE LABEL Label_Title
         ROW       MARGIN
         COL       MARGIN
         WIDTH     WIN_WIDTH - ( MARGIN * 2 )
         HEIGHT    LABEL_HEIGHT
         VALUE     "HMG Extended -> Basic Controls"
         FONTNAME  "Arial"
         FONTSIZE  12
         FONTBOLD  .T.
         CENTERALIGN .T.
      END LABEL

      DEFINE LABEL Label_Status
         ROW       MARGIN + LABEL_HEIGHT + 16
         COL       MARGIN
         WIDTH     WIN_WIDTH - ( MARGIN * 2 )
         HEIGHT    LABEL_HEIGHT
         VALUE     "Click a button to update this status line."
         FONTNAME  "Arial"
         FONTSIZE  10
         CENTERALIGN .T.
      END LABEL

      DEFINE BUTTON Button_Hello
         ROW       140
         COL       MARGIN
         WIDTH     BUTTON_WIDTH
         HEIGHT    BUTTON_HEIGHT
         CAPTION   "Say Hello"
         ACTION    OnButtonHelloClick()
      END BUTTON

      DEFINE BUTTON Button_Clear
         ROW       140
         COL       MARGIN + BUTTON_WIDTH + BUTTON_GAP
         WIDTH     BUTTON_WIDTH
         HEIGHT    BUTTON_HEIGHT
         CAPTION   "Clear"
         ACTION    OnButtonClearClick()
      END BUTTON

      DEFINE BUTTON Button_Close
         ROW       140
         COL       MARGIN + ( BUTTON_WIDTH + BUTTON_GAP ) * 2
         WIDTH     BUTTON_WIDTH
         HEIGHT    BUTTON_HEIGHT
         CAPTION   "Close"
         ACTION    Form_Main.Release
      END BUTTON

   END WINDOW

   CENTER WINDOW Form_Main
   ACTIVATE WINDOW Form_Main

RETURN NIL

/* ---------------------------------------------------------------------------
   Event handlers
--------------------------------------------------------------------------- */
FUNCTION OnButtonHelloClick()

   Form_Main.Label_Status.Value := "Hello from HMG Extended!"

RETURN NIL

FUNCTION OnButtonClearClick()

   Form_Main.Label_Status.Value := "Status cleared."

RETURN NIL

/* ---------------------------------------------------------------------------
   End of file
--------------------------------------------------------------------------- */
