/*----------------------------------------------------------------------------
MINIGUI - Harbour Win32 GUI library source code

Copyright 2002-2010 Roberto Lopez <harbourminigui@gmail.com>
http://harbourminigui.googlepages.com/

PROGRESSWHEEL Control Source Code
Copyright 2020 Grigory Filatov <gfilatov@gmail.com>

This program is free software; you can redistribute it and/or modify it under
the terms of the GNU General Public License as published by the Free Software
Foundation; either version 2 of the License, or (at your option) any later
version.

This program is distributed in the hope that it will be useful, but WITHOUT
ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS
FOR A PARTICULAR PURPOSE. See the GNU General Public License for more details.

   You should have received a copy of the GNU General Public License along with
   this software; see the file COPYING. If not, write to the Free Software
   Foundation, Inc., 59 Temple Place, Suite 330, Boston, MA 02111-1307 USA (or
   visit the web site http://www.gnu.org/).

   As a special exception, you have permission for additional uses of the text
   contained in this release of Harbour Minigui.

   The exception is that, if you link the Harbour Minigui library with other
   files to produce an executable, this does not by itself cause the resulting
   executable to be covered by the GNU General Public License.
   Your use of that executable is in no way restricted on account of linking the
   Harbour-Minigui library code into it.

   Parts of this project are based upon:

   "Harbour GUI framework for Win32"
   Copyright 2001 Alexander S.Kresin <alex@kresin.ru>
   Copyright 2001 Antonio Linares <alinares@fivetech.com>
   www - https://harbour.github.io/

   "Harbour Project"
   Copyright 1999-2026, https://harbour.github.io/

   "WHAT32"
   Copyright 2002 AJ Wos <andrwos@aust1.net>

   "HWGUI"
   Copyright 2001-2021 Alexander S.Kresin <alex@kresin.ru>

---------------------------------------------------------------------------*/

#ifdef __XHARBOUR__
#define __MINIPRINT__

#endif

#include "hmg.ch"

#ifndef HMG_LEGACY_OFF
#undef _BT_

#endif

#ifdef _BT_
#include "i_winuser.ch"

STATIC hGradient

*------------------------------------------------------------------------------*
FUNCTION _DefineProgressWheel ( cControlName, cParentForm, nCol, nRow, nWidth, ;
      nHeight, nPosition, nStartAngle, nInnerSize, nGradientMode, lShowText, ;
      nMin, nMax, nColorDoneMin, nColorDoneMax, nColorRemain, nColorInner )
*------------------------------------------------------------------------------*
   LOCAL nParentFormHandle
   LOCAL nControlHandle
   LOCAL nId
   LOCAL cImageName
   LOCAL mVar
   LOCAL k

   // If defined inside DEFINE WINDOW structure, determine cParentForm
   IF _HMG_BeginWindowActive .OR. _HMG_BeginDialogActive
      cParentForm := iif ( _HMG_BeginDialogActive, _HMG_ActiveDialogName, _HMG_ActiveFormName )
   ENDIF

   IF .NOT. _IsWindowDefined ( cParentForm )
      MsgMiniGuiError ( "Window: " + cParentForm + " is not defined." )
   ENDIF

   IF _IsControlDefined ( cControlName, cParentForm )
      MsgMiniGuiError ( "Control: " + cControlName + " Of " + cParentForm + " Already defined." )
   ENDIF

   IF _SetGetGlobal( "BufScale" ) == NIL
      STATIC BufScale AS GLOBAL VALUE 3
   ENDIF

   hb_default( @nPosition, 0 )
   hb_default( @nStartAngle, 0 )
   hb_default( @nInnerSize, 75 )
   hb_default( @nGradientMode, 1 )
   hb_default( @lShowText, .T. )
   hb_default( @nMin, 0 )
   hb_default( @nMax, 100 )
   __defaultNIL( @nColorDoneMin, MAROON )
   __defaultNIL( @nColorDoneMax, RED )
   __defaultNIL( @nColorRemain, SILVER )
   __defaultNIL( @nColorInner, WHITE )

   nColorDoneMin := HMG_RGB2n( nColorDoneMin )
   nColorDoneMax := HMG_RGB2n( nColorDoneMax )
   nColorRemain := HMG_RGB2n( nColorRemain )
   nColorInner := HMG_RGB2n( nColorInner )

   nId := _GetId()

   cImageName := cControlName + hb_ntos( nId )

   @ nROW, nCol IMAGE ( cImageName ) PARENT ( cParentForm ) PICTURE NIL ;
      WIDTH nWidth HEIGHT nHeight

   nControlHandle := GetControlHandle ( cImageName, cParentForm )

   // Define public variable associated with control
   mVar := '_' + cParentForm + '_' + cControlName

   nParentFormHandle := GetFormHandle ( cParentForm )

   k := _GetControlFree()

#ifdef _NAMES_LIST_
   _SetNameList( mVar, k )

#else
   PUBLIC &mVar. := k

#endif

   _HMG_aControlType[ k ] := "PROGRESSWHEEL"
   _HMG_aControlNames[ k ] := cControlName
   _HMG_aControlHandles[ k ] := nControlHandle
   _HMG_aControlParentHandles[ k ] := nParentFormHandle
   _HMG_aControlIds[ k ] := nId
   _HMG_aControlProcedures[ k ] := cImageName
   _HMG_aControlPageMap[ k ] := {}
   _HMG_aControlValue[ k ] := nPosition
   _HMG_aControlInputMask[ k ] := nStartAngle
   _HMG_aControllostFocusProcedure[ k ] := ""
   _HMG_aControlGotFocusProcedure[ k ] := ""
   _HMG_aControlChangeProcedure[ k ] := ""
   _HMG_aControlDeleted[ k ] := .F.
   _HMG_aControlBkColor[ k ] := { nColorRemain, nColorInner }
   _HMG_aControlFontColor[ k ] := { nColorDoneMin, nColorDoneMax }
   _HMG_aControlDblClick[ k ] := lShowText
   _HMG_aControlHeadClick[ k ] := {}
   _HMG_aControlRow[ k ] := nRow
   _HMG_aControlCol[ k ] := nCol
   _HMG_aControlWidth[ k ] := nWidth
   _HMG_aControlHeight[ k ] := nHeight
   _HMG_aControlSpacing[ k ] := nInnerSize
   _HMG_aControlContainerRow[ k ] := -1
   _HMG_aControlContainerCol[ k ] := -1
   _HMG_aControlPicture[ k ] := nGradientMode
   _HMG_aControlContainerHandle[ k ] := 0
   _HMG_aControlFontName[ k ] := NIL
   _HMG_aControlFontSize[ k ] := NIL
   _HMG_aControlFontAttributes[ k ] := {}
   _HMG_aControlToolTip[ k ] := ''
   _HMG_aControlRangeMin[ k ] := nMin
   _HMG_aControlRangeMax[ k ] := nMax
   _HMG_aControlCaption[ k ] := ""
   _HMG_aControlVisible[ k ] := .T.
   _HMG_aControlHelpId[ k ] := 0
   _HMG_aControlFontHandle[ k ] := NIL
   _HMG_aControlBrushHandle[ k ] := 0
   _HMG_aControlEnabled[ k ] := .T.
   _HMG_aControlMiscData2[ k ] := ''

   ProgressWheelPaint( cParentForm, cImageName, nWidth, nHeight, nPosition, ;
      nStartAngle, nInnerSize, nGradientMode, _HMG_aControlCaption[ k ], lShowText, nMin, nMax, ;
      nColorDoneMin, nColorDoneMax, nColorRemain, nColorInner )

   UpdateAngleGradientBrush( nGradientMode, nWidth, nHeight, nStartAngle, nColorDoneMin, nColorDoneMax )

   nId := GetFormIndex ( cParentForm )

   AAdd ( _HMG_aFormGraphTasks[ nId ], ;
      {|| ProgressWheelPaint( cParentForm, cImageName, nWidth, nHeight, nPosition, ;
      nStartAngle, nInnerSize, nGradientMode, _HMG_aControlCaption[ k ], lShowText, nMin, nMax, ;
      nColorDoneMin, nColorDoneMax, nColorRemain, nColorInner ) } )

   _HMG_aControlMiscData1[ k ] := Len( _HMG_aFormGraphTasks[ nId ] )

RETURN NIL

*------------------------------------------------------------------------------*
FUNCTION PW_GetColorDoneMin( cControlName, cParentForm )
*------------------------------------------------------------------------------*

   LOCAL i := GetControlIndex ( cControlName, cParentForm )
   LOCAL ColorDoneMin

   IF i > 0
      ColorDoneMin := COLORREF_TO_ArrayRGB( _HMG_aControlFontColor[ i ][ 1 ] )
   ENDIF

RETURN ColorDoneMin

*------------------------------------------------------------------------------*
FUNCTION PW_GetColorDoneMax( cControlName, cParentForm )
*------------------------------------------------------------------------------*

   LOCAL i := GetControlIndex ( cControlName, cParentForm )
   LOCAL ColorDoneMax

   IF i > 0
      ColorDoneMax := COLORREF_TO_ArrayRGB( _HMG_aControlFontColor[ i ][ 2 ] )
   ENDIF

RETURN ColorDoneMax

*------------------------------------------------------------------------------*
FUNCTION PW_GetColorRemain( cControlName, cParentForm )
*------------------------------------------------------------------------------*

   LOCAL i := GetControlIndex ( cControlName, cParentForm )
   LOCAL ColorRemain

   IF i > 0
      ColorRemain := COLORREF_TO_ArrayRGB( _HMG_aControlBkColor[ i ][ 1 ] )
   ENDIF

RETURN ColorRemain

*------------------------------------------------------------------------------*
FUNCTION PW_GetColorInner( cControlName, cParentForm )
*------------------------------------------------------------------------------*

   LOCAL i := GetControlIndex ( cControlName, cParentForm )
   LOCAL ColorInner

   IF i > 0
      ColorInner := COLORREF_TO_ArrayRGB( _HMG_aControlBkColor[ i ][ 2 ] )
   ENDIF

RETURN ColorInner

*------------------------------------------------------------------------------*
PROCEDURE PW_SetShowText( cControlName, cParentForm, Value )
*------------------------------------------------------------------------------*

   LOCAL nParentFormHandle := GetFormHandle ( cParentForm )
   LOCAL i := GetControlIndex ( cControlName, cParentForm )

   IF ISBLOCK( Value )
      _HMG_aControlCaption[ i ] := VALUE
      BT_ClientAreaInvalidateRect( nParentFormHandle, _HMG_aControlRow[ i ], _HMG_aControlCol[ i ], ;
         _HMG_aControlWidth[ i ], _HMG_aControlHeight[ i ], .F. )
   ENDIF

RETURN

*------------------------------------------------------------------------------*
PROCEDURE PW_SetColorDoneMin( cControlName, cParentForm, VALUE, lErase )
*------------------------------------------------------------------------------*

   LOCAL nParentFormHandle := GetFormHandle ( cParentForm )
   LOCAL i := GetControlIndex ( cControlName, cParentForm )
   LOCAL n := _HMG_aControlMiscData1[ i ]
   LOCAL cImageName := _HMG_aControlProcedures[ i ]
   LOCAL WIDTH := _HMG_aControlWidth[ i ]
   LOCAL HEIGHT := _HMG_aControlHeight[ i ]
   LOCAL StartAngle := _HMG_aControlInputMask[ i ]
   LOCAL InnerSize := _HMG_aControlSpacing[ i ]
   LOCAL GradientMode := _HMG_aControlPicture[ i ]
   LOCAL cText := _HMG_aControlCaption[ i ]
   LOCAL ShowText := _HMG_aControlDblClick[ i ]
   LOCAL ColorDoneMax := _HMG_aControlFontColor[ i ][ 2 ]
   LOCAL ColorRemain := _HMG_aControlBkColor[ i ][ 1 ]
   LOCAL ColorInner := _HMG_aControlBkColor[ i ][ 2 ]
   LOCAL Min := _HMG_aControlRangeMin[ i ]
   LOCAL Max := _HMG_aControlRangeMax[ i ]
   LOCAL Position := _HMG_aControlValue[ i ]
   LOCAL ColorDoneMin := _HMG_aControlFontColor[ i ][ 1 ]

   IF IsArrayRGB ( Value )
      VALUE := HMG_RGB2n( Value )
   ENDIF
   IF ColorDoneMin <> VALUE
      _HMG_aControlFontColor[ i ][ 1 ] := VALUE
      UpdateAngleGradientBrush( GradientMode, WIDTH, HEIGHT, StartAngle, ColorDoneMin, ColorDoneMax )
      _HMG_aFormGraphTasks[ GetFormIndex ( cParentForm ) ][ n ] := ;
         {|| ProgressWheelPaint( cParentForm, cImageName, WIDTH, HEIGHT, Position, ;
         StartAngle, InnerSize, GradientMode, cText, ShowText, Min, Max, ;
         VALUE, ColorDoneMax, ColorRemain, ColorInner ) }
      IF PCount() == 3 .OR. ISLOGICAL( lErase ) .AND. lErase
         BT_ClientAreaInvalidateRect( nParentFormHandle, _HMG_aControlRow[ i ], _HMG_aControlCol[ i ], WIDTH, HEIGHT, hb_defaultValue( lErase, .F. ) )
      ENDIF
   ENDIF

RETURN

*------------------------------------------------------------------------------*
PROCEDURE PW_SetColorDoneMax( cControlName, cParentForm, VALUE, lErase )
*------------------------------------------------------------------------------*

   LOCAL nParentFormHandle := GetFormHandle ( cParentForm )
   LOCAL i := GetControlIndex ( cControlName, cParentForm )
   LOCAL n := _HMG_aControlMiscData1[ i ]
   LOCAL cImageName := _HMG_aControlProcedures[ i ]
   LOCAL WIDTH := _HMG_aControlWidth[ i ]
   LOCAL HEIGHT := _HMG_aControlHeight[ i ]
   LOCAL StartAngle := _HMG_aControlInputMask[ i ]
   LOCAL InnerSize := _HMG_aControlSpacing[ i ]
   LOCAL GradientMode := _HMG_aControlPicture[ i ]
   LOCAL cText := _HMG_aControlCaption[ i ]
   LOCAL ShowText := _HMG_aControlDblClick[ i ]
   LOCAL ColorDoneMin := _HMG_aControlFontColor[ i ][ 1 ]
   LOCAL ColorRemain := _HMG_aControlBkColor[ i ][ 1 ]
   LOCAL ColorInner := _HMG_aControlBkColor[ i ][ 2 ]
   LOCAL Min := _HMG_aControlRangeMin[ i ]
   LOCAL Max := _HMG_aControlRangeMax[ i ]
   LOCAL Position := _HMG_aControlValue[ i ]
   LOCAL ColorDoneMax := _HMG_aControlFontColor[ i ][ 2 ]

   IF IsArrayRGB ( Value )
      VALUE := HMG_RGB2n( Value )
   ENDIF
   IF ColorDoneMax <> VALUE
      _HMG_aControlFontColor[ i ][ 2 ] := VALUE
      UpdateAngleGradientBrush( GradientMode, WIDTH, HEIGHT, StartAngle, ColorDoneMin, ColorDoneMax )
      _HMG_aFormGraphTasks[ GetFormIndex ( cParentForm ) ][ n ] := ;
         {|| ProgressWheelPaint( cParentForm, cImageName, WIDTH, HEIGHT, Position, ;
         StartAngle, InnerSize, GradientMode, cText, ShowText, Min, Max, ;
         ColorDoneMin, VALUE, ColorRemain, ColorInner ) }
      IF PCount() == 3 .OR. ISLOGICAL( lErase ) .AND. lErase
         BT_ClientAreaInvalidateRect( nParentFormHandle, _HMG_aControlRow[ i ], _HMG_aControlCol[ i ], WIDTH, HEIGHT, hb_defaultValue( lErase, .F. ) )
      ENDIF
   ENDIF

RETURN

*------------------------------------------------------------------------------*
PROCEDURE PW_SetColorRemain( cControlName, cParentForm, VALUE, lErase )
*------------------------------------------------------------------------------*

   LOCAL nParentFormHandle := GetFormHandle ( cParentForm )
   LOCAL i := GetControlIndex ( cControlName, cParentForm )
   LOCAL n := _HMG_aControlMiscData1[ i ]
   LOCAL cImageName := _HMG_aControlProcedures[ i ]
   LOCAL WIDTH := _HMG_aControlWidth[ i ]
   LOCAL HEIGHT := _HMG_aControlHeight[ i ]
   LOCAL StartAngle := _HMG_aControlInputMask[ i ]
   LOCAL InnerSize := _HMG_aControlSpacing[ i ]
   LOCAL GradientMode := _HMG_aControlPicture[ i ]
   LOCAL cText := _HMG_aControlCaption[ i ]
   LOCAL ShowText := _HMG_aControlDblClick[ i ]
   LOCAL ColorDoneMin := _HMG_aControlFontColor[ i ][ 1 ]
   LOCAL ColorDoneMax := _HMG_aControlFontColor[ i ][ 2 ]
   LOCAL ColorInner := _HMG_aControlBkColor[ i ][ 2 ]
   LOCAL Min := _HMG_aControlRangeMin[ i ]
   LOCAL Max := _HMG_aControlRangeMax[ i ]
   LOCAL Position := _HMG_aControlValue[ i ]
   LOCAL ColorRemain := _HMG_aControlBkColor[ i ][ 1 ]

   IF IsArrayRGB ( Value )
      VALUE := HMG_RGB2n( Value )
   ENDIF
   IF ColorRemain <> VALUE
      _HMG_aControlBkColor[ i ][ 1 ] := VALUE
      UpdateAngleGradientBrush( GradientMode, WIDTH, HEIGHT, StartAngle, ColorDoneMin, ColorDoneMax )
      _HMG_aFormGraphTasks[ GetFormIndex ( cParentForm ) ][ n ] := ;
         {|| ProgressWheelPaint( cParentForm, cImageName, WIDTH, HEIGHT, Position, ;
         StartAngle, InnerSize, GradientMode, cText, ShowText, Min, Max, ;
         ColorDoneMin, ColorDoneMax, VALUE, ColorInner ) }
      IF PCount() == 3 .OR. ISLOGICAL( lErase ) .AND. lErase
         BT_ClientAreaInvalidateRect( nParentFormHandle, _HMG_aControlRow[ i ], _HMG_aControlCol[ i ], WIDTH, HEIGHT, hb_defaultValue( lErase, .F. ) )
      ENDIF
   ENDIF

RETURN

*------------------------------------------------------------------------------*
PROCEDURE PW_SetColorInner( cControlName, cParentForm, VALUE, lErase )
*------------------------------------------------------------------------------*

   LOCAL nParentFormHandle := GetFormHandle ( cParentForm )
   LOCAL i := GetControlIndex ( cControlName, cParentForm )
   LOCAL n := _HMG_aControlMiscData1[ i ]
   LOCAL cImageName := _HMG_aControlProcedures[ i ]
   LOCAL WIDTH := _HMG_aControlWidth[ i ]
   LOCAL HEIGHT := _HMG_aControlHeight[ i ]
   LOCAL StartAngle := _HMG_aControlInputMask[ i ]
   LOCAL InnerSize := _HMG_aControlSpacing[ i ]
   LOCAL GradientMode := _HMG_aControlPicture[ i ]
   LOCAL cText := _HMG_aControlCaption[ i ]
   LOCAL ShowText := _HMG_aControlDblClick[ i ]
   LOCAL ColorDoneMin := _HMG_aControlFontColor[ i ][ 1 ]
   LOCAL ColorDoneMax := _HMG_aControlFontColor[ i ][ 2 ]
   LOCAL ColorRemain := _HMG_aControlBkColor[ i ][ 1 ]
   LOCAL Min := _HMG_aControlRangeMin[ i ]
   LOCAL Max := _HMG_aControlRangeMax[ i ]
   LOCAL Position := _HMG_aControlValue[ i ]
   LOCAL ColorInner := _HMG_aControlBkColor[ i ][ 2 ]

   IF IsArrayRGB ( Value )
      VALUE := HMG_RGB2n( Value )
   ENDIF
   IF ColorInner <> VALUE
      _HMG_aControlBkColor[ i ][ 2 ] := VALUE
      UpdateAngleGradientBrush( GradientMode, WIDTH, HEIGHT, StartAngle, ColorDoneMin, ColorDoneMax )
      _HMG_aFormGraphTasks[ GetFormIndex ( cParentForm ) ][ n ] := ;
         {|| ProgressWheelPaint( cParentForm, cImageName, WIDTH, HEIGHT, Position, ;
         StartAngle, InnerSize, GradientMode, cText, ShowText, Min, Max, ;
         ColorDoneMin, ColorDoneMax, ColorRemain, Value ) }
      IF PCount() == 3 .OR. ISLOGICAL( lErase ) .AND. lErase
         BT_ClientAreaInvalidateRect( nParentFormHandle, _HMG_aControlRow[ i ], _HMG_aControlCol[ i ], WIDTH, HEIGHT, hb_defaultValue( lErase, .F. ) )
      ENDIF
   ENDIF

RETURN

*------------------------------------------------------------------------------*
PROCEDURE PW_SetStartAngle( cControlName, cParentForm, VALUE, lErase )
*------------------------------------------------------------------------------*

   LOCAL nParentFormHandle := GetFormHandle ( cParentForm )
   LOCAL i := GetControlIndex ( cControlName, cParentForm )
   LOCAL n := _HMG_aControlMiscData1[ i ]
   LOCAL cImageName := _HMG_aControlProcedures[ i ]
   LOCAL WIDTH := _HMG_aControlWidth[ i ]
   LOCAL HEIGHT := _HMG_aControlHeight[ i ]
   LOCAL InnerSize := _HMG_aControlSpacing[ i ]
   LOCAL GradientMode := _HMG_aControlPicture[ i ]
   LOCAL cText := _HMG_aControlCaption[ i ]
   LOCAL ShowText := _HMG_aControlDblClick[ i ]
   LOCAL ColorDoneMin := _HMG_aControlFontColor[ i ][ 1 ]
   LOCAL ColorDoneMax := _HMG_aControlFontColor[ i ][ 2 ]
   LOCAL ColorRemain := _HMG_aControlBkColor[ i ][ 1 ]
   LOCAL ColorInner := _HMG_aControlBkColor[ i ][ 2 ]
   LOCAL Min := _HMG_aControlRangeMin[ i ]
   LOCAL Max := _HMG_aControlRangeMax[ i ]
   LOCAL Position := _HMG_aControlValue[ i ]
   LOCAL StartAngle := _HMG_aControlInputMask[ i ]
   LOCAL V := VALUE

   IF V < 0
      V := 0
   ELSEIF V > 359
      V := 359
   ENDIF
   IF StartAngle <> V
      _HMG_aControlInputMask[ i ] := V
      UpdateAngleGradientBrush( GradientMode, WIDTH, HEIGHT, StartAngle, ColorDoneMin, ColorDoneMax )
      _HMG_aFormGraphTasks[ GetFormIndex ( cParentForm ) ][ n ] := ;
         {|| ProgressWheelPaint( cParentForm, cImageName, WIDTH, HEIGHT, Position, ;
         V, InnerSize, GradientMode, cText, ShowText, Min, Max, ;
         ColorDoneMin, ColorDoneMax, ColorRemain, ColorInner ) }
      BT_ClientAreaInvalidateRect( nParentFormHandle, _HMG_aControlRow[ i ], _HMG_aControlCol[ i ], WIDTH, HEIGHT, hb_defaultValue( lErase, .F. ) )
   ENDIF

RETURN

*------------------------------------------------------------------------------*
PROCEDURE PW_SetMin( cControlName, cParentForm, VALUE, lErase )
*------------------------------------------------------------------------------*

   LOCAL nParentFormHandle := GetFormHandle ( cParentForm )
   LOCAL i := GetControlIndex ( cControlName, cParentForm )
   LOCAL n := _HMG_aControlMiscData1[ i ]
   LOCAL cImageName := _HMG_aControlProcedures[ i ]
   LOCAL WIDTH := _HMG_aControlWidth[ i ]
   LOCAL HEIGHT := _HMG_aControlHeight[ i ]
   LOCAL StartAngle := _HMG_aControlInputMask[ i ]
   LOCAL InnerSize := _HMG_aControlSpacing[ i ]
   LOCAL GradientMode := _HMG_aControlPicture[ i ]
   LOCAL cText := _HMG_aControlCaption[ i ]
   LOCAL ShowText := _HMG_aControlDblClick[ i ]
   LOCAL ColorDoneMin := _HMG_aControlFontColor[ i ][ 1 ]
   LOCAL ColorDoneMax := _HMG_aControlFontColor[ i ][ 2 ]
   LOCAL ColorRemain := _HMG_aControlBkColor[ i ][ 1 ]
   LOCAL ColorInner := _HMG_aControlBkColor[ i ][ 2 ]
   LOCAL Min := _HMG_aControlRangeMin[ i ]
   LOCAL Max := _HMG_aControlRangeMax[ i ]
   LOCAL Position := _HMG_aControlValue[ i ]
   LOCAL V := VALUE

   IF V >= Max
      V := Max - 1
   ENDIF
   IF Min <> V
      Min := V
      _HMG_aControlRangeMin[ i ] := Min
      IF Position < Min
         _HMG_aControlValue[ i ] := Position := Min
      ENDIF
      UpdateAngleGradientBrush( GradientMode, WIDTH, HEIGHT, StartAngle, ColorDoneMin, ColorDoneMax )
      _HMG_aFormGraphTasks[ GetFormIndex ( cParentForm ) ][ n ] := ;
         {|| ProgressWheelPaint( cParentForm, cImageName, WIDTH, HEIGHT, Position, ;
         StartAngle, InnerSize, GradientMode, cText, ShowText, Min, Max, ;
         ColorDoneMin, ColorDoneMax, ColorRemain, ColorInner ) }
      BT_ClientAreaInvalidateRect( nParentFormHandle, _HMG_aControlRow[ i ], _HMG_aControlCol[ i ], WIDTH, HEIGHT, hb_defaultValue( lErase, .F. ) )
   ENDIF

RETURN

*------------------------------------------------------------------------------*
PROCEDURE PW_SetMax( cControlName, cParentForm, VALUE, lErase )
*------------------------------------------------------------------------------*

   LOCAL nParentFormHandle := GetFormHandle ( cParentForm )
   LOCAL i := GetControlIndex ( cControlName, cParentForm )
   LOCAL n := _HMG_aControlMiscData1[ i ]
   LOCAL cImageName := _HMG_aControlProcedures[ i ]
   LOCAL WIDTH := _HMG_aControlWidth[ i ]
   LOCAL HEIGHT := _HMG_aControlHeight[ i ]
   LOCAL StartAngle := _HMG_aControlInputMask[ i ]
   LOCAL InnerSize := _HMG_aControlSpacing[ i ]
   LOCAL GradientMode := _HMG_aControlPicture[ i ]
   LOCAL cText := _HMG_aControlCaption[ i ]
   LOCAL ShowText := _HMG_aControlDblClick[ i ]
   LOCAL ColorDoneMin := _HMG_aControlFontColor[ i ][ 1 ]
   LOCAL ColorDoneMax := _HMG_aControlFontColor[ i ][ 2 ]
   LOCAL ColorRemain := _HMG_aControlBkColor[ i ][ 1 ]
   LOCAL ColorInner := _HMG_aControlBkColor[ i ][ 2 ]
   LOCAL Min := _HMG_aControlRangeMin[ i ]
   LOCAL Max := _HMG_aControlRangeMax[ i ]
   LOCAL Position := _HMG_aControlValue[ i ]
   LOCAL V := VALUE

   IF V <= Min
      V := Min + 1
   ENDIF
   IF Max <> V
      Max := V
      _HMG_aControlRangeMax[ i ] := Max
      IF Position > Max
         _HMG_aControlValue[ i ] := Position := Max
      ENDIF
      UpdateAngleGradientBrush( GradientMode, WIDTH, HEIGHT, StartAngle, ColorDoneMin, ColorDoneMax )
      _HMG_aFormGraphTasks[ GetFormIndex ( cParentForm ) ][ n ] := ;
         {|| ProgressWheelPaint( cParentForm, cImageName, WIDTH, HEIGHT, Position, ;
         StartAngle, InnerSize, GradientMode, cText, ShowText, Min, Max, ;
         ColorDoneMin, ColorDoneMax, ColorRemain, ColorInner ) }
      BT_ClientAreaInvalidateRect( nParentFormHandle, _HMG_aControlRow[ i ], _HMG_aControlCol[ i ], WIDTH, HEIGHT, hb_defaultValue( lErase, .F. ) )
   ENDIF

RETURN

*------------------------------------------------------------------------------*
PROCEDURE PW_SetPosition( cControlName, cParentForm, VALUE, lErase )
*------------------------------------------------------------------------------*

   LOCAL nParentFormHandle := GetFormHandle ( cParentForm )
   LOCAL i := GetControlIndex ( cControlName, cParentForm )
   LOCAL n := _HMG_aControlMiscData1[ i ]
   LOCAL cImageName := _HMG_aControlProcedures[ i ]
   LOCAL WIDTH := _HMG_aControlWidth[ i ]
   LOCAL HEIGHT := _HMG_aControlHeight[ i ]
   LOCAL StartAngle := _HMG_aControlInputMask[ i ]
   LOCAL InnerSize := _HMG_aControlSpacing[ i ]
   LOCAL GradientMode := _HMG_aControlPicture[ i ]
   LOCAL cText := _HMG_aControlCaption[ i ]
   LOCAL ShowText := _HMG_aControlDblClick[ i ]
   LOCAL ColorDoneMin := _HMG_aControlFontColor[ i ][ 1 ]
   LOCAL ColorDoneMax := _HMG_aControlFontColor[ i ][ 2 ]
   LOCAL ColorRemain := _HMG_aControlBkColor[ i ][ 1 ]
   LOCAL ColorInner := _HMG_aControlBkColor[ i ][ 2 ]
   LOCAL Min := _HMG_aControlRangeMin[ i ]
   LOCAL Max := _HMG_aControlRangeMax[ i ]
   LOCAL Position := _HMG_aControlValue[ i ]
   LOCAL V := VALUE

   IF V < Min
      V := Min
   ELSEIF V > Max
      V := Max
   ENDIF
   IF Position <> V
      _HMG_aControlValue[ i ] := V
      _HMG_aFormGraphTasks[ GetFormIndex ( cParentForm ) ][ n ] := ;
         {|| ProgressWheelPaint( cParentForm, cImageName, WIDTH, HEIGHT, V, ;
         StartAngle, InnerSize, GradientMode, cText, ShowText, Min, Max, ;
         ColorDoneMin, ColorDoneMax, ColorRemain, ColorInner ) }
      BT_ClientAreaInvalidateRect( nParentFormHandle, _HMG_aControlRow[ i ], _HMG_aControlCol[ i ], WIDTH, HEIGHT, hb_defaultValue( lErase, .F. ) )
   ENDIF

RETURN

*------------------------------------------------------------------------------*
PROCEDURE PW_SetInnerSize( cControlName, cParentForm, VALUE, lErase )
*------------------------------------------------------------------------------*

   LOCAL nParentFormHandle := GetFormHandle ( cParentForm )
   LOCAL i := GetControlIndex ( cControlName, cParentForm )
   LOCAL n := _HMG_aControlMiscData1[ i ]
   LOCAL cImageName := _HMG_aControlProcedures[ i ]
   LOCAL WIDTH := _HMG_aControlWidth[ i ]
   LOCAL HEIGHT := _HMG_aControlHeight[ i ]
   LOCAL StartAngle := _HMG_aControlInputMask[ i ]
   LOCAL GradientMode := _HMG_aControlPicture[ i ]
   LOCAL cText := _HMG_aControlCaption[ i ]
   LOCAL ShowText := _HMG_aControlDblClick[ i ]
   LOCAL ColorDoneMin := _HMG_aControlFontColor[ i ][ 1 ]
   LOCAL ColorDoneMax := _HMG_aControlFontColor[ i ][ 2 ]
   LOCAL ColorRemain := _HMG_aControlBkColor[ i ][ 1 ]
   LOCAL ColorInner := _HMG_aControlBkColor[ i ][ 2 ]
   LOCAL Min := _HMG_aControlRangeMin[ i ]
   LOCAL Max := _HMG_aControlRangeMax[ i ]
   LOCAL Position := _HMG_aControlValue[ i ]
   LOCAL InnerSize := _HMG_aControlSpacing[ i ]
   LOCAL V := VALUE

   IF V < 0
      V := 0
   ELSEIF V > 99
      V := 99
   ENDIF
   IF InnerSize <> V
      _HMG_aControlSpacing[ i ] := V
      _HMG_aFormGraphTasks[ GetFormIndex ( cParentForm ) ][ n ] := ;
         {|| ProgressWheelPaint( cParentForm, cImageName, WIDTH, HEIGHT, Position, ;
         StartAngle, V, GradientMode, cText, ShowText, Min, Max, ;
         ColorDoneMin, ColorDoneMax, ColorRemain, ColorInner ) }
      BT_ClientAreaInvalidateRect( nParentFormHandle, _HMG_aControlRow[ i ], _HMG_aControlCol[ i ], WIDTH, HEIGHT, hb_defaultValue( lErase, .F. ) )
   ENDIF

RETURN

*------------------------------------------------------------------------------*
PROCEDURE PW_SetGradientMode( cControlName, cParentForm, VALUE, lErase )
*------------------------------------------------------------------------------*

   LOCAL nParentFormHandle := GetFormHandle ( cParentForm )
   LOCAL i := GetControlIndex ( cControlName, cParentForm )
   LOCAL n := _HMG_aControlMiscData1[ i ]
   LOCAL cImageName := _HMG_aControlProcedures[ i ]
   LOCAL WIDTH := _HMG_aControlWidth[ i ]
   LOCAL HEIGHT := _HMG_aControlHeight[ i ]
   LOCAL StartAngle := _HMG_aControlInputMask[ i ]
   LOCAL InnerSize := _HMG_aControlSpacing[ i ]
   LOCAL cText := _HMG_aControlCaption[ i ]
   LOCAL ShowText := _HMG_aControlDblClick[ i ]
   LOCAL ColorDoneMin := _HMG_aControlFontColor[ i ][ 1 ]
   LOCAL ColorDoneMax := _HMG_aControlFontColor[ i ][ 2 ]
   LOCAL ColorRemain := _HMG_aControlBkColor[ i ][ 1 ]
   LOCAL ColorInner := _HMG_aControlBkColor[ i ][ 2 ]
   LOCAL Min := _HMG_aControlRangeMin[ i ]
   LOCAL Max := _HMG_aControlRangeMax[ i ]
   LOCAL Position := _HMG_aControlValue[ i ]
   LOCAL GradientMode := _HMG_aControlPicture[ i ]

   IF GradientMode <> VALUE
      _HMG_aControlPicture[ i ] := VALUE
      UpdateAngleGradientBrush( VALUE, WIDTH, HEIGHT, StartAngle, ColorDoneMin, ColorDoneMax )
      _HMG_aFormGraphTasks[ GetFormIndex ( cParentForm ) ][ n ] := ;
         {|| ProgressWheelPaint( cParentForm, cImageName, WIDTH, HEIGHT, Position, ;
         StartAngle, InnerSize, VALUE, cText, ShowText, Min, Max, ;
         ColorDoneMin, ColorDoneMax, ColorRemain, ColorInner ) }
      BT_ClientAreaInvalidateRect( nParentFormHandle, _HMG_aControlRow[ i ], _HMG_aControlCol[ i ], WIDTH, HEIGHT, hb_defaultValue( lErase, .F. ) )
   ENDIF

RETURN

*------------------------------------------------------------------------------*
PROCEDURE ProgressWheelPaint( cParentForm, cImgName, WIDTH, HEIGHT, ;
      Position, StartAngle, InnerSize, GradientMode, cText, ShowText, ;
      Min, Max, ColorDoneMin, ColorDoneMax, ColorRemain, ColorInner )
*------------------------------------------------------------------------------*
   LOCAL hBitmap, hDC, BTStruct
   LOCAL nSize, x, y, cx, cy, nInner
   LOCAL nStart, nSweepDone
   LOCAL pGraphics, pBrush
   LOCAL nARGB, i, nStep
   LOCAL lGdiPlus
   LOCAL nRow, nCol

   nSize := Min( WIDTH, Height )
   x := ( WIDTH - nSize ) / 2
   y := ( HEIGHT - nSize ) / 2
   cx := x + nSize / 2
   cy := y + nSize / 2
   nStart := StartAngle - 90.0
   nSweepDone := 360.0 * ( Position - Min ) / Max( Max - Min, 1 )

   hBitmap := BT_BitmapCreateNew( WIDTH, HEIGHT, nRGB2Arr( GetSysColor( COLOR_BTNFACE ) ) )

   lGdiPlus := bt_Load_GDIplus() .AND. bt_Load_ExtraGdipDrawFunctions()

   IF ! lGdiPlus
      RETURN
   ENDIF

   hDC := BT_CreateDC( hBitmap, BT_HDC_BITMAP, @BTStruct )
   pGraphics := GdipCreateFromHDC( hDC )

   IF pGraphics != NIL
      GdipSetSmoothingMode( pGraphics, 4 ) // SmoothingModeAntiAlias
      GdipSetPixelOffsetMode( pGraphics, 2 ) // PixelOffsetModeHighQuality

      // ----- Remaining (full) disk -----
      nARGB := GradientColorARGB( ColorRemain, ColorRemain, 0, 1, 0 )
      pBrush := GdipCreateSolidFill( nARGB )
      GdipFillPie( pGraphics, pBrush, x, y, nSize, nSize, nStart, 360.0 )
      GdipDeleteBrush( pBrush )

      // ----- Done sector -----
      IF Position > Min
         DO CASE
         CASE GradientMode == 1 // GM_NONE
            nARGB := GradientColorARGB( ColorDoneMax, ColorDoneMax, 0, 1, 0 )
            pBrush := GdipCreateSolidFill( nARGB )
            GdipFillPie( pGraphics, pBrush, x, y, nSize, nSize, nStart, nSweepDone )
            GdipDeleteBrush( pBrush )

         CASE GradientMode == 2 // GM_POSITION
            nARGB := GradientColorARGB( ColorDoneMin, ColorDoneMax, Min, Max, Position )
            pBrush := GdipCreateSolidFill( nARGB )
            GdipFillPie( pGraphics, pBrush, x, y, nSize, nSize, nStart, nSweepDone )
            GdipDeleteBrush( pBrush )

         CASE GradientMode == 3 // GM_ANGLE
            nStep := 1.0
            FOR i := 0 TO nSweepDone STEP nStep
               nARGB := GradientColorARGB( ColorDoneMin, ColorDoneMax, 0, nSweepDone, i )
               pBrush := GdipCreateSolidFill( nARGB )
               GdipFillPie( pGraphics, pBrush, x, y, nSize, nSize, ;
                  nStart + i, Min( nStep, nSweepDone - i ) )
               GdipDeleteBrush( pBrush )
            NEXT
         ENDCASE
      ENDIF

      // ----- Inner disk -----
      IF InnerSize > 0
         nInner := nSize * ( 100 - InnerSize ) / 200.0
         nARGB := GradientColorARGB( ColorInner, ColorInner, 0, 1, 0 )
         pBrush := GdipCreateSolidFill( nARGB )
         GdipFillEllipse( pGraphics, pBrush, ;
            cx - nInner, cy - nInner, nInner * 2, nInner * 2 )
         GdipDeleteBrush( pBrush )
      ENDIF

      // ----- Text -----
      IF ShowText
         IF ISBLOCK( cText )
            cText := Eval( cText, Position, Max )
         ELSE
            cText := hb_ntos( Int( 100 * ( Position - Min ) / Max( Max - Min, 1 ) ) ) + "%"
         ENDIF
         nRow := cy - ( _HMG_DefaultFontSize * 0.7 )
         nCol := cx
         DrawTextInBitmap( hDC, nRow, nCol, cText, ;
            _HMG_DefaultFontName, _HMG_DefaultFontSize, ;
            iif( Empty( ColorInner ), WHITE, BLACK ), 2 )
      ENDIF

      GdipDeleteGraphics( pGraphics )
   ENDIF

   BT_DeleteDC( BTStruct )

   SetProperty( cParentForm, cImgName, "HBITMAP", hBitmap )

RETURN

*------------------------------------------------------------------------------*
FUNCTION UpdateAngleGradientBrush( GradientMode, WIDTH, HEIGHT, StartAngle, ;
      ColorDoneMin, ColorDoneMax )
*------------------------------------------------------------------------------*
   LOCAL nSize, pBitmap, pGraphics, pBrush, i, nARGB, nStart
   LOCAL lGdiPlus

   IF hGradient != NIL
      DeleteObject( hGradient )
      hGradient := NIL
   ENDIF

   IF GradientMode != 3
      RETURN NIL
   ENDIF

   lGdiPlus := bt_Load_GDIplus() .AND. bt_Load_ExtraGdipDrawFunctions()

   IF ! lGdiPlus
      RETURN NIL
   ENDIF

   nSize := Max( WIDTH, Height ) * 2 // higher resolution for better quality
   nStart := StartAngle - 90.0

   // Create a 32-bpp ARGB GDI+ bitmap
   pBitmap := GdipCreateBitmap( nSize, nSize ) // see C helper
   IF pBitmap == NIL
      RETURN NIL
   ENDIF

   pGraphics := GdipGetImageGraphicsContext( pBitmap )
   GdipSetSmoothingMode( pGraphics, 4 ) // AntiAlias
   GdipSetPixelOffsetMode( pGraphics, 2 ) // HighQuality

   FOR i := 0 TO 359
      nARGB := GradientColorARGB( ColorDoneMin, ColorDoneMax, 0, 360, i )
      pBrush := GdipCreateSolidFill( nARGB )
      GdipFillPie( pGraphics, pBrush, 0, 0, nSize, nSize, nStart + i, 1.0 )
      GdipDeleteBrush( pBrush )
   NEXT

   // Convert to HBITMAP for possible pattern-brush use / fallback
   hGradient := GdipCreateHBITMAPFromBitmap( pBitmap, 0xFF000000 )

   GdipDeleteGraphics( pGraphics )
   BT_GdipDisposeImage( pBitmap )

RETURN NIL

*------------------------------------------------------------------------------*
STATIC FUNCTION GradientColor( ColorBegin, ColorEnd, AMin, AMax, APosition )
*------------------------------------------------------------------------------*
   LOCAL aB, aE, nR, nG, nB, nP

   IF ValType( ColorBegin ) == "A"
      aB := ColorBegin
   ELSE
      aB := COLORREF_TO_ArrayRGB( ColorBegin )
   ENDIF

   IF ValType( ColorEnd ) == "A"
      aE := ColorEnd
   ELSE
      aE := COLORREF_TO_ArrayRGB( ColorEnd )
   ENDIF

   nP := iif( AMax != AMin, ( APosition - AMin ) / ( AMax - AMin ), 0 )
   nP := Max( 0, Min( 1, nP ) )

   nR := Max( 0, Min( 255, Round( aB[ 1 ] + ( aE[ 1 ] - aB[ 1 ] ) * nP, 0 ) ) )
   nG := Max( 0, Min( 255, Round( aB[ 2 ] + ( aE[ 2 ] - aB[ 2 ] ) * nP, 0 ) ) )
   nB := Max( 0, Min( 255, Round( aB[ 3 ] + ( aE[ 3 ] - aB[ 3 ] ) * nP, 0 ) ) )

RETURN nR + hb_bitShift( nG, 8 ) + hb_bitShift( nB, 16 )

*------------------------------------------------------------------------------*
STATIC FUNCTION GradientColorARGB( ColorBegin, ColorEnd, AMin, AMax, APosition, nAlpha )
*------------------------------------------------------------------------------*
   LOCAL nColor := GradientColor( ColorBegin, ColorEnd, AMin, AMax, APosition )
   LOCAL a := COLORREF_TO_ArrayRGB( nColor )

   hb_default( @nAlpha, 255 )

RETURN hb_bitShift( nAlpha, 24 ) + ;
      hb_bitShift( a[ 1 ], 16 ) + ;
      hb_bitShift( a[ 2 ], 8 ) + a[ 3 ]

*------------------------------------------------------------------------------*
STATIC PROCEDURE DrawTextInBitmap( hDC, ROW, COL, cText, cFontName, nFontSize, aColor, nAlign )
*------------------------------------------------------------------------------*

DEFAULT nAlign := 0

   SWITCH nAlign
   CASE 0
      BT_DrawText ( hDC, ROW, COL, cText, cFontName, nFontSize, aColor, , BT_TEXT_TRANSPARENT )
      EXIT
   CASE 1
      BT_DrawText ( hDC, ROW, COL, cText, cFontName, nFontSize, aColor, , , BT_TEXT_RIGHT + BT_TEXT_TOP )
      EXIT
   CASE 2
      BT_DrawText ( hDC, ROW, COL, cText, cFontName, nFontSize, aColor, , BT_TEXT_TRANSPARENT, BT_TEXT_CENTER + BT_TEXT_TOP )
      EXIT
   ENDSWITCH

RETURN

#endif
