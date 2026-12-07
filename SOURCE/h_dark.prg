/*----------------------------------------------------------------------------
 MINIGUI Extended - dark mode, PRG side

 Adapted from HMG5 Phase 4 K (h_dark.prg) for MiniGUI Extended Edition.
 C side and what it covers: c_dark.c.

 Copyright 2026 HMG5 contributors / MiniGUI Extended contributors

 This program is free software; you can redistribute it and/or modify it under
 the terms of the GNU General Public License as published by the Free Software
 Foundation; either version 2 of the License, or (at your option) any later
 version.
---------------------------------------------------------------------------*/

#include "minigui.ch"

/* HMG_SetDarkMode( xMode ) -> lActive
   SET DARKMODE ON / OFF / AUTO.
   .T. or "ON"  : force dark
   "AUTO"       : dark when Windows app mode is dark
                  (Settings > Personalisation > Colours)
   .F. or "OFF" : light
   Must run before the first DEFINE WINDOW (form classes and control themes
   are set when windows are created); later calls only return the current state. */
FUNCTION HMG_SetDarkMode( xMode )

   LOCAL lWant

   IF HB_ISSTRING( xMode )
      xMode := Upper( AllTrim( xMode ) )
      lWant := iif( xMode == "AUTO", HMG_DARK_SYSTEMISDARK(), xMode == "ON" )
   ELSEIF HB_ISLOGICAL( xMode )
      lWant := xMode
   ELSE
      RETURN HMG_DARK_ISON()
   ENDIF

   IF ! lWant .OR. HMG_DARK_ISON() .OR. _HMG_AnyFormDefined()
      RETURN HMG_DARK_ISON()
   ENDIF

RETURN HMG_DARK_ENABLE()

/* HMG_IsDarkMode() -> lOn */
FUNCTION HMG_IsDarkMode()
RETURN HMG_DARK_ISON()

/* Internal helper used by c_dark.c to decide whether an HWND belongs to a
   MiniGUI form (so message boxes / common dialogs are left alone). */
FUNCTION HMG_DARK_ISFORM( hWnd )

   LOCAL n

   IF Empty( hWnd )
      RETURN .F.
   ENDIF

   n := AScan( _HMG_aFormHandles, hWnd )
   IF n > 0
      RETURN .T.
   ENDIF

   /* Also accept panels / child forms whose parent is a MiniGUI form */
   n := AScan( _HMG_aFormParentHandle, hWnd )
   IF n > 0
      RETURN .T.
   ENDIF

RETURN .F.

/* True when at least one form has already been defined (blocks late activation). */
STATIC FUNCTION _HMG_AnyFormDefined()
RETURN ( Len( _HMG_aFormHandles ) > 0 )
