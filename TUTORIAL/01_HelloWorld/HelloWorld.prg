/*
 * Example      : HelloWorld
 * Category     : Basic
 * Directory    : examples/01_HelloWorld
 * Filename     : HelloWorld.prg
 * Repository Version: 1.0.0
 * Example Ver  : 1.0.0
 *
 * Purpose
 * -------
 * Demonstrates the minimal HMG Extended application: a main window
 * and the event loop.
 *
 * Learning Objectives
 * -------------------
 * - Create and activate a main window
 * - Understand the basic DEFINE WINDOW / ACTIVATE WINDOW pattern
 * - See the role of the MAIN clause
 * - Observe a clean, production-oriented source layout
 *
 * Target Platform
 * ---------------
 * Harbour MiniGUI Extended Edition + Borland C++ 5.8
 *
 * Related Examples
 * ----------------
 * 02_MessageBox
 *
 * Reference HMG Samples
 * ---------------------
 * SAMPLES\BASIC\HELLO_WORLD
 *
 * Notes
 * -----
 * This is the first example in the progressive learning path.
 * No additional controls are introduced so the window lifecycle
 * remains the sole focus.
 */

#include "minigui.ch"

/* ---------------------------------------------------------------------------
   Application metadata
--------------------------------------------------------------------------- */
#define APP_TITLE     "Hello World"
#define APP_VERSION   "1.0.0"
#define APP_AUTHOR    "HMGEE-Sample-Library"

/* ---------------------------------------------------------------------------
   Layout constants
--------------------------------------------------------------------------- */
#define WIN_WIDTH     400
#define WIN_HEIGHT    220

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

      // Intentionally empty client area – the goal is the window itself.

   END WINDOW

   CENTER WINDOW Form_Main
   ACTIVATE WINDOW Form_Main

RETURN NIL

/* ---------------------------------------------------------------------------
   End of file
--------------------------------------------------------------------------- */
