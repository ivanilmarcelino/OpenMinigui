/*
 * Example      : ToolbarsStatusBar
 * Category     : Basic
 * Directory    : examples/05_ToolbarsStatusBar
 * Filename     : ToolbarsStatusBar.prg
 * Repository Version: 1.0.0
 * Example Ver  : 1.0.0
 *
 * Purpose
 * -------
 * Demonstrates a Toolbar and a StatusBar, the two most common
 * application chrome elements after the menu bar.
 *
 * Learning Objectives
 * -------------------
 * - Create a TOOLBAR with BUTTON items
 * - Create a STATUSBAR with STATUSITEM sections
 * - Update status-bar text from toolbar and menu actions
 * - Combine menu, toolbar, and status bar in one coherent window
 * - Reinforce the established source layout and naming conventions
 *
 * Target Platform
 * ---------------
 * Harbour MiniGUI Extended Edition + Borland C++ 5.8
 *
 * Related Examples
 * ----------------
 * 04_Menus (previous)
 * 06_InputControls (next)
 *
 * Reference HMG Samples
 * ---------------------
 * SAMPLES\BASIC samples that define TOOLBAR and STATUSBAR
 *
 * Notes
 * -----
 * Toolbar buttons are caption-only (no external image files) so the
 * example remains completely self-contained. Status-bar items are
 * updated from the same handlers used by the menu and toolbar.
 */

#include "minigui.ch"

/* ---------------------------------------------------------------------------
   Application metadata
--------------------------------------------------------------------------- */
#define APP_TITLE     "Toolbars & StatusBar"
#define APP_VERSION   "1.0.0"
#define APP_AUTHOR    "HMGEE-Sample-Library"

/* ---------------------------------------------------------------------------
   Layout constants
--------------------------------------------------------------------------- */
#define WIN_WIDTH     520
#define WIN_HEIGHT    320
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

      /* ----- Main menu ----- */
      DEFINE MAIN MENU
         POPUP "&File"
            ITEM "&Hello"        ACTION OnActionHello()
            ITEM "&Clear Status" ACTION OnActionClear()
            SEPARATOR
            ITEM "E&xit"         ACTION Form_Main.Release
         END POPUP
         POPUP "&Help"
            ITEM "&About"        ACTION OnActionAbout()
         END POPUP
      END MENU

      /* ----- Toolbar (caption-only buttons – no external images) ----- */
      DEFINE TOOLBAR ToolBar_Main BUTTONSIZE 90, 28 FLAT BORDER
         BUTTON Button_Hello ;
            CAPTION "Hello" ;
            ACTION OnActionHello() ;
            TOOLTIP "Say Hello"
         BUTTON Button_Clear ;
            CAPTION "Clear" ;
            ACTION OnActionClear() ;
            TOOLTIP "Clear status"
         BUTTON Button_About ;
            CAPTION "About" ;
            ACTION OnActionAbout() ;
            TOOLTIP "About this example"
      END TOOLBAR

      /* ----- Status bar ----- */
      DEFINE STATUSBAR
         STATUSITEM "Ready" WIDTH 200
         STATUSITEM "" WIDTH 150
         STATUSITEM APP_VERSION WIDTH 80
      END STATUSBAR

      DEFINE LABEL Label_Info
         ROW       60
         COL       MARGIN
         WIDTH     WIN_WIDTH - ( MARGIN * 2 )
         HEIGHT    LABEL_HEIGHT * 3
         VALUE     "Use the toolbar buttons or the menu." + CRLF + ;
                   "Watch the status bar at the bottom of the window."
         FONTNAME  "Arial"
         FONTSIZE  10
         CENTERALIGN .T.
      END LABEL

   END WINDOW

   CENTER WINDOW Form_Main
   ACTIVATE WINDOW Form_Main

RETURN NIL

/* ---------------------------------------------------------------------------
   Event handlers – shared by menu and toolbar
--------------------------------------------------------------------------- */
FUNCTION OnActionHello()

   Form_Main.StatusBar.Item( 1 ) := "Hello from HMG Extended"
   Form_Main.StatusBar.Item( 2 ) := "Action: Hello"

RETURN NIL

FUNCTION OnActionClear()

   Form_Main.StatusBar.Item( 1 ) := "Ready"
   Form_Main.StatusBar.Item( 2 ) := ""

RETURN NIL

FUNCTION OnActionAbout()

   MsgInfo( APP_TITLE + " v" + APP_VERSION + CRLF + ;
            "HMGEE-Sample-Library educational example." + CRLF + CRLF + ;
            "Demonstrates Toolbar + StatusBar.", ;
            "About" )

RETURN NIL

/* ---------------------------------------------------------------------------
   End of file
--------------------------------------------------------------------------- */
