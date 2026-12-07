/*
 * MiniGUI Extended - TOGGLE control (native Win32 switch)
 * Harbour side.  C side: c_toggle.c
 *   INITTOGGLE, HMG_TOGGLEGET, HMG_TOGGLESET, HMG_TOGGLEREFRESH
 *   callbacks from C: _HMG_ToggleEvent, _HMG_ToggleColors
 */

#include "minigui.ch"

FUNCTION _DefineToggle( ControlName, ParentForm, x, y, Caption, Value, ;
                        fontname, fontsize, tooltip, changeprocedure, w, h, ;
                        lostfocus, gotfocus, HelpId, invisible, notabstop, ;
                        bold, italic, underline, strikeout, backcolor, fontcolor )

   LOCAL cParentForm, mVar, k, ControlHandle, FontHandle
   LOCAL cParentTabName := "", cParentWindowName := ""

   hb_default( @Caption, "" )
   hb_default( @Value, .F. )
   hb_default( @w, 120 )
   hb_default( @h, 28 )
   __defaultNIL( @LostFocus, "" )
   __defaultNIL( @GotFocus, "" )
   __defaultNIL( @ChangeProcedure, "" )
   hb_default( @invisible, .F. )
   hb_default( @notabstop, .F. )

   IF _HMG_BeginWindowActive
      ParentForm := _HMG_ActiveFormName
      IF Empty( fontname )
         fontname := _HMG_DefaultFontName
      ENDIF
      IF Empty( fontsize )
         fontsize := _HMG_DefaultFontSize
      ENDIF
   ENDIF

   IF _HMG_FrameLevel > 0
      IF ! _HMG_ParentWindowActive
         x += _HMG_ActiveFrameCol[ _HMG_FrameLevel ]
         y += _HMG_ActiveFrameRow[ _HMG_FrameLevel ]
         ParentForm := _HMG_ActiveFrameParentFormName[ _HMG_FrameLevel ]
         cParentTabName := _HMG_ActiveTabName
         cParentWindowName := ParentForm
         backcolor := iif( HMG_IsDarkMode(), { 32, 32, 32 }, { 249, 249, 249 } )
      ENDIF
   ENDIF

   IF ! _IsWindowDefined( ParentForm )
      MsgMiniGuiError( "Window: " + hb_CStr( ParentForm ) + " is not defined. Program terminated." )
   ENDIF
   IF _IsControlDefined( ControlName, ParentForm )
      MsgMiniGuiError( "Control: " + ControlName + " Of " + ParentForm + " Already defined. Program Terminated." )
   ENDIF

   mVar := "_" + ParentForm + "_" + ControlName
   cParentForm := ParentForm

   ControlHandle := InitToggle( GetFormHandle( cParentForm ), Caption, x, y, w, h, Value, invisible, notabstop )

   IF Empty( ControlHandle )
      MsgMiniGuiError( "Control: " + ControlName + " Of " + ParentForm + " could not be created. Program Terminated." )
   ENDIF

   IF ! Empty( fontname ) .AND. ! Empty( fontsize )
      FontHandle := _SetFont( ControlHandle, fontname, fontsize, bold, italic, underline, strikeout )
   ELSE
      FontHandle := _SetFont( ControlHandle, _HMG_DefaultFontName, _HMG_DefaultFontSize, bold, italic, underline, strikeout )
   ENDIF

   IF _HMG_BeginTabActive
      AAdd( _HMG_ActiveTabCurrentPageMap, ControlHandle )
   ENDIF

   IF tooltip != NIL
      SetToolTip( ControlHandle, tooltip, GetFormToolTipHandle( cParentForm ) )
   ENDIF

   k := _GetControlFree()

#ifdef _NAMES_LIST_
   _SetNameList( mVar , k )
#else
   Public &mVar. := k
#endif

   _HMG_aControlType       [k] := "TOGGLE"
   _HMG_aControlNames      [k] := ControlName
   _HMG_aControlHandles    [k] := ControlHandle
   _HMG_aControlParentHandles[k] := GetFormHandle( cParentForm )
   _HMG_aControlIds        [k] := 0
   _HMG_aControlProcedures [k] := ""
   _HMG_aControlPageMap    [k] := {}
   _HMG_aControlValue      [k] := NIL
   _HMG_aControlInputMask  [k] := ""
   _HMG_aControllostFocusProcedure [k] := lostfocus
   _HMG_aControlGotFocusProcedure  [k] := gotfocus
   _HMG_aControlChangeProcedure    [k] := changeprocedure
   _HMG_aControlDeleted    [k] := .F.
   _HMG_aControlBkColor    [k] := backcolor
   _HMG_aControlFontColor  [k] := fontcolor
   _HMG_aControlDblClick   [k] := ""
   _HMG_aControlHeadClick  [k] := {}
   _HMG_aControlRow        [k] := y
   _HMG_aControlCol        [k] := x
   _HMG_aControlWidth      [k] := w
   _HMG_aControlHeight     [k] := h
   _HMG_aControlSpacing    [k] := 0
   _HMG_aControlContainerRow [k] := iif( _HMG_FrameLevel > 0, _HMG_ActiveFrameRow[ _HMG_FrameLevel ], -1 )
   _HMG_aControlContainerCol [k] := iif( _HMG_FrameLevel > 0, _HMG_ActiveFrameCol[ _HMG_FrameLevel ], -1 )
   _HMG_aControlPicture    [k] := ""
   _HMG_aControlContainerHandle [k] := 0
   _HMG_aControlFontName   [k] := fontname
   _HMG_aControlFontSize   [k] := fontsize
   _HMG_aControlFontAttributes [k] := { bold, italic, underline, strikeout }
   _HMG_aControlToolTip    [k] := tooltip
   _HMG_aControlRangeMin   [k] := cParentTabName
   _HMG_aControlRangeMax   [k] := cParentWindowName
   _HMG_aControlCaption    [k] := Caption
   _HMG_aControlVisible    [k] := ! invisible
   _HMG_aControlHelpId     [k] := HelpId
   _HMG_aControlFontHandle [k] := FontHandle
   _HMG_aControlBrushHandle[k] := 0
   _HMG_aControlEnabled    [k] := .T.
   _HMG_aControlMiscData1  [k] := 0
   _HMG_aControlMiscData2  [k] := {}

   /* The control is registered now: let the C side fetch its colors. */
   HMG_ToggleRefresh( ControlHandle )

RETURN ControlHandle

/* Called from C.  nEvent: 1 = changed by user, 2 = got focus, 3 = lost focus.
 * Programmatic changes (SetProperty VALUE) never raise event 1. */
FUNCTION _HMG_ToggleEvent( hWnd, nEvent )
   LOCAL k := AScan( _HMG_aControlHandles, hWnd )

   IF k > 0 .AND. ! _HMG_aControlDeleted[ k ]
      DO CASE
      CASE nEvent == 1
         _DoControlEventProcedure( _HMG_aControlChangeProcedure[ k ], k )
      CASE nEvent == 2
         _DoControlEventProcedure( _HMG_aControlGotFocusProcedure[ k ], k )
      CASE nEvent == 3
         _DoControlEventProcedure( _HMG_aControllostFocusProcedure[ k ], k )
      ENDCASE
   ENDIF

RETURN NIL

/* Called from C by HMG_ToggleRefresh() only (never from paint).
 * Returns { nBackColor, nForeColor }; -1 = use system color. */
FUNCTION _HMG_ToggleColors( hWnd )
   LOCAL k := AScan( _HMG_aControlHandles, hWnd )
   LOCAL aBack, aFore, i

   IF k == 0
      RETURN { -1, -1 }
   ENDIF

   aFore := _HMG_aControlFontColor[ k ]

   IF ! Empty( _HMG_aControlRangeMax[ k ] )   // placed inside a Tab/Frame page
      aBack := iif( HMG_IsDarkMode(), { 32, 32, 32 }, { 249, 249, 249 } )
   ELSE
      aBack := _HMG_aControlBkColor[ k ]
      IF ! IsArrayRGB( aBack )
         i := AScan( _HMG_aFormHandles, _HMG_aControlParentHandles[ k ] )
         aBack := iif( i > 0, _HMG_aFormBkColor[ i ], NIL )
      ENDIF
   ENDIF

RETURN { iif( IsArrayRGB( aBack ), RGB( aBack[1], aBack[2], aBack[3] ), -1 ), ;
         iif( IsArrayRGB( aFore ), RGB( aFore[1], aFore[2], aFore[3] ), -1 ) }

/* ---------- property helpers (call from the generic dispatchers) ---------- */

/* _GetValue / GetProperty VALUE:  CASE cType == "TOGGLE" */
FUNCTION _GetToggleValue( k )
RETURN HMG_ToggleGet( _HMG_aControlHandles[ k ] )

/* _SetValue / SetProperty VALUE:  CASE cType == "TOGGLE"   (no ON CHANGE) */
FUNCTION _SetToggleValue( k, lValue )
   HMG_ToggleSet( _HMG_aControlHandles[ k ], hb_defaultValue( lValue, .F. ) )
RETURN NIL

/* SetProperty BACKCOLOR (nWhich 1) / FONTCOLOR (nWhich 2) */
FUNCTION _SetToggleColor( k, nWhich, aColor )
   IF nWhich == 1
      _HMG_aControlBkColor[ k ] := aColor
   ELSE
      _HMG_aControlFontColor[ k ] := aColor
   ENDIF
   HMG_ToggleRefresh( _HMG_aControlHandles[ k ] )
RETURN NIL

/* Call after a form color change or a dark-mode switch. */
FUNCTION _HMG_ToggleRefreshAll()
   LOCAL k

   FOR k := 1 TO Len( _HMG_aControlType )
      IF _HMG_aControlType[ k ] == "TOGGLE" .AND. ! _HMG_aControlDeleted[ k ]
         HMG_ToggleRefresh( _HMG_aControlHandles[ k ] )
      ENDIF
   NEXT

RETURN NIL
