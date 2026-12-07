/*
 * Example      : Menus
 * Category     : Basic
 * Directory    : examples/04_Menus
 * Filename     : Menus.prg
 * Repository Version: 1.0.0
 * Example Ver  : 1.0.0
 *
 * Purpose
 * -------
 * Demonstrates a main menu (menu bar) and a simple context (popup) menu.
 *
 * Learning Objectives
 * -------------------
 * - Create a main menu with POPUP and ITEM clauses
 * - Attach actions to menu items
 * - Create and display a context menu with DEFINE CONTEXT MENU
 * - Keep menu actions in dedicated, single-responsibility handlers
 * - Reinforce Label usage from the previous example
 *
 * Target Platform
 * ---------------
 * Harbour MiniGUI Extended Edition + Borland C++ 5.8
 *
 * Related Examples
 * ----------------
 * 03_BasicControls (previous)
 * 05_ToolbarsStatusBar (next)
 *
 * Reference HMG Samples
 * ---------------------
 * SAMPLES\BASIC samples that define MAIN MENU / CONTEXT MENU
 *
 * Notes
 * -----
 * Only menu-related features are introduced. The window contains a
 * status label so the effect of each menu command is immediately visible.
 */

#include "minigui.ch"

/* ---------------------------------------------------------------------------
   Application metadata
--------------------------------------------------------------------------- */
#define APP_TITLE     "Menus Demo"
#define APP_VERSION   "1.0.0"
#define APP_AUTHOR    "HMGEE-Sample-Library"

/* ---------------------------------------------------------------------------
   Layout constants
--------------------------------------------------------------------------- */
#define WIN_WIDTH     480
#define WIN_HEIGHT    300
#define MARGIN        20
#define LABEL_HEIGHT  24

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

      /* ----- Main menu (menu bar) ----- */
      DEFINE MAIN MENU
         POPUP "&File"
            ITEM "&Hello"       ACTION OnMenuHello()
            ITEM "&Clear Status" ACTION OnMenuClear()
            SEPARATOR
            ITEM "E&xit"        ACTION Form_Main.Release
         END POPUP

         POPUP "&Help"
            ITEM "&About"       ACTION OnMenuAbout()
         END POPUP
      END MENU

      /* ----- Context (right-click) menu ----- */
      DEFINE CONTEXT MENU
         ITEM "Say Hello"       ACTION OnMenuHello()
         ITEM "Clear Status"    ACTION OnMenuClear()
         SEPARATOR
         ITEM "About"           ACTION OnMenuAbout()
      END MENU

      DEFINE LABEL Label_Status
         ROW       MARGIN
         COL       MARGIN
         WIDTH     WIN_WIDTH - ( MARGIN * 2 )
         HEIGHT    LABEL_HEIGHT * 2
         VALUE     "Use the menu bar or right-click anywhere in the window."
         FONTNAME  "Arial"
         FONTSIZE  10
         CENTERALIGN .T.
      END LABEL

   END WINDOW

   CENTER WINDOW Form_Main
   ACTIVATE WINDOW Form_Main

RETURN NIL

/* ---------------------------------------------------------------------------
   Event handlers
--------------------------------------------------------------------------- */
FUNCTION OnMenuHello()

   Form_Main.Label_Status.Value := "Hello selected from the menu."

RETURN NIL

FUNCTION OnMenuClear()

   Form_Main.Label_Status.Value := "Status cleared."

RETURN NIL

FUNCTION OnMenuAbout()

   MsgInfo( APP_TITLE + " v" + APP_VERSION + CRLF + ;
            "HMGEE-Sample-Library educational example.", ;
            "About" )

RETURN NIL

/* ---------------------------------------------------------------------------
   End of file
--------------------------------------------------------------------------- */
