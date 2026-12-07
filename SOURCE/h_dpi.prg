/*----------------------------------------------------------------------------
 MINIGUI Extended - per-monitor DPI, PRG side
 Modes: OFF (0), SYSTEM (1), PERMONITOR (2)
---------------------------------------------------------------------------*/

#include "hmg.ch"

#ifndef HMG_DPIMODE_OFF
#define HMG_DPIMODE_OFF         0
#define HMG_DPIMODE_SYSTEM      1
#define HMG_DPIMODE_PERMONITOR  2
#endif

/* HMG_SetDpiMode( nMode | cMode ) -> lOk
   cMode: "OFF" / "SYSTEM" / "PERMONITOR"
   Must be called before the first DEFINE WINDOW. */
FUNCTION HMG_SetDpiMode( xMode )

   LOCAL nMode

   IF HB_ISSTRING( xMode )
      xMode := Upper( AllTrim( xMode ) )
      nMode := iif( xMode == "PERMONITOR", HMG_DPIMODE_PERMONITOR, ;
               iif( xMode == "SYSTEM", HMG_DPIMODE_SYSTEM, HMG_DPIMODE_OFF ) )
   ELSEIF HB_ISNUMERIC( xMode )
      nMode := xMode
   ELSE
      RETURN .F.
   ENDIF

RETURN HMG_DPI_SETMODE( nMode )

/* Back-compat boolean API: .T. = PERMONITOR, .F. = OFF.
   When forms already exist, OFF is refused and the current ISON state is
   returned (HMG5 unit test: Check( "no switch off", HMG_SetPerMonitorDpi(.F.) )). */
FUNCTION HMG_SetPerMonitorDpi( lOn )

   IF ! HB_ISLOGICAL( lOn )
      RETURN HMG_DPI_ISON()
   ENDIF

   IF lOn
      IF HMG_DPI_ISON()
         RETURN HMG_DPI_ENABLE()
      ENDIF
      IF _HMG_DpiAnyFormDefined()
         RETURN .F.
      ENDIF
      RETURN HMG_DPI_ENABLE()
   ENDIF

   /* OFF */
   IF ! HMG_DPI_ISON()
      RETURN .T.
   ENDIF
   IF _HMG_DpiAnyFormDefined()
      RETURN HMG_DPI_ISON()   // refuse; still .T. while active
   ENDIF

RETURN HMG_DPI_DISABLE()

FUNCTION HMG_GetFormDpi( cForm )

   IF ! _IsWindowDefined( cForm )
      RETURN 96
   ENDIF

RETURN HMG_DPI_FORMDPI( GetFormHandle( cForm ) )

FUNCTION HMG_GetDpiMode()
RETURN HMG_DPI_GETMODE()

FUNCTION _HMG_DpiAnyFormDefined()
RETURN ( Len( _HMG_aFormHandles ) > 0 )

FUNCTION _HMG_DPIRESCALE( hWnd, nOldDpi )

   LOCAL nForm, cForm, k, cName, hFont, xHandle, nDpi, x, h, nSize
   LOCAL nPanel, cType, aWidths

   nForm := AScan( _HMG_aFormHandles, hWnd )
   IF nForm == 0
      RETURN NIL
   ENDIF
   cForm := _HMG_aFormNames[ nForm ]
   nDpi  := HMG_DPI_FORMDPI( hWnd )

   FOR k := 1 TO Len( _HMG_aControlHandles )
      IF Empty( _HMG_aControlType[ k ] )
         LOOP
      ENDIF
      IF ! ( _HMG_aControlParentHandles[ k ] == hWnd )
         LOOP
      ENDIF

      cName   := _HMG_aControlNames[ k ]
      xHandle := _HMG_aControlHandles[ k ]
      cType   := Upper( AllTrim( hb_ValToStr( _HMG_aControlType[ k ] ) ) )

      IF HB_ISNUMERIC( _HMG_aControlWidth[ k ] ) .AND. _HMG_aControlWidth[ k ] > 0
         BEGIN SEQUENCE WITH {| e | Break( e ) }
            _SetControlSizePos( cName, cForm, ;
               _GetControlRow( cName, cForm ), ;
               _GetControlCol( cName, cForm ), ;
               _GetControlWidth( cName, cForm ), ;
               _GetControlHeight( cName, cForm ) )
         END SEQUENCE
      ENDIF

      IF ( "GRID" $ cType .OR. "BROWSE" $ cType ) .AND. HB_ISNUMERIC( xHandle )
         aWidths := NIL
         IF HB_ISARRAY( _HMG_aControlMiscData1[ k ] ) .AND. Len( _HMG_aControlMiscData1[ k ] ) >= 2
            aWidths := _HMG_aControlMiscData1[ k, 2 ]
         ENDIF
         IF HB_ISARRAY( aWidths )
            HMG_DPI_RESCALECOLUMNS( xHandle, nOldDpi, nDpi, aWidths )
         ELSE
            HMG_DPI_RESCALECOLUMNS( xHandle, nOldDpi, nDpi )
         ENDIF
      ENDIF

      nSize := NIL
      IF HB_ISNUMERIC( _HMG_aControlFontSize[ k ] ) .AND. _HMG_aControlFontSize[ k ] > 0
         nSize := _HMG_aControlFontSize[ k ]
      ELSEIF HB_ISSTRING( _HMG_aControlFontSize[ k ] )
         nSize := Val( _HMG_aControlFontSize[ k ] )
         IF nSize <= 0
            nSize := NIL
         ENDIF
      ENDIF
      hFont := 0
      FOR EACH h IN iif( HB_ISARRAY( xHandle ), xHandle, { xHandle } )
         IF HB_ISNUMERIC( h ) .AND. h != 0
            IF hFont == 0
               IF nSize != NIL
                  hFont := HMG_DPI_SETFONTPT( h, nSize )
                  IF hFont == 0
                     hFont := HMG_DPI_REFONT( h, nOldDpi, nDpi, nSize )
                  ENDIF
               ELSE
                  hFont := HMG_DPI_REFONT( h, nOldDpi, nDpi )
               ENDIF
            ELSE
               SetWindowFont( h, hFont, .T. )
            ENDIF
         ENDIF
      NEXT
      IF hFont != 0
         IF HB_ISNUMERIC( _HMG_aControlFontHandle[ k ] ) .AND. _HMG_aControlFontHandle[ k ] != 0
            DeleteObject( _HMG_aControlFontHandle[ k ] )
         ENDIF
         _HMG_aControlFontHandle[ k ] := hFont
      ENDIF
   NEXT

   FOR x := 1 TO Len( _HMG_aFormHandles )
      IF ! Empty( _HMG_aFormType[ x ] ) .AND. Upper( AllTrim( hb_ValToStr( _HMG_aFormType[ x ] ) ) ) == "P" ;
            .AND. _HMG_aFormParentHandle[ x ] == hWnd
         nPanel := _HMG_aFormHandles[ x ]
         /* Force physical size from design units (avoids GetWindowWidth/MoveWindow drift). */
         HMG_DPI_APPLYSIZE( nPanel, GetWindowWidth( nPanel ), GetWindowHeight( nPanel ) )
         BEGIN SEQUENCE WITH {| e | Break( e ) }
            _SetWindowSizePos( _HMG_aFormNames[ x ], ;
               GetWindowRow( nPanel ), GetWindowCol( nPanel ), ;
               GetWindowWidth( nPanel ), GetWindowHeight( nPanel ) )
         END SEQUENCE
         _HMG_DPIRESCALE( nPanel, nOldDpi )
      ENDIF
   NEXT

RETURN NIL

FUNCTION HMG_DpiRememberColumnWidth( cControl, cForm, nCol, nDesignWidth )

   LOCAL k := GetControlIndex( cControl, cForm )

   IF k == 0 .OR. ! HB_ISNUMERIC( nCol ) .OR. nCol < 1
      RETURN .F.
   ENDIF
   IF ! HB_ISARRAY( _HMG_aControlMiscData1[ k ] ) .OR. Len( _HMG_aControlMiscData1[ k ] ) < 2
      RETURN .F.
   ENDIF
   IF ! HB_ISARRAY( _HMG_aControlMiscData1[ k, 2 ] )
      RETURN .F.
   ENDIF
   IF nCol > Len( _HMG_aControlMiscData1[ k, 2 ] )
      ASize( _HMG_aControlMiscData1[ k, 2 ], nCol )
   ENDIF
   _HMG_aControlMiscData1[ k, 2, nCol ] := nDesignWidth

RETURN .T.
