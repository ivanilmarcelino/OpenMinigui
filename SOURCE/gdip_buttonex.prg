/*
 * MINIGUI - Harbour Win32 GUI library Demo
 *
 * Copyright 2026 Verchenko Andrey <verchenkoag@gmail.com> Dmitrov, Moscow region
 *
 * Реализация расширения BUTTONEX: свойства, события, цветовые палитры и управление отрисовкой GDI+.
 * BUTTONEX extension implementation: properties, events, color palettes and GDI+ painting management.
*/
#include "minigui.ch"
#include "i_winuser.ch"

#define BX_HANDLE       1
#define BX_PARENT       2
#define BX_FORM         3
#define BX_NAME         4
#define BX_RADIUS       5
#define BX_BACK         6
#define BX_TEXT         7
#define BX_BORDER       8
#define BX_FOCUS        9
#define BX_WIDTH       10
#define BX_VERTICAL    11
#define BX_ICON        12
#define BX_HOVERICON   13
#define BX_HOVER       14
#define BX_ENTER       15
#define BX_LEAVE       16
#define BX_RIGHTICON   17

STATIC aButtons := {}
STATIC lStarted := .F., lInternalIcon := .F.

// Register local property hooks. Standard controls fall through to MiniGUI.
STATIC lHandlersRegistered := .F.

PROCEDURE ButtonExGdipRegister()
   LOCAL cProperty

   IF lHandlersRegistered
      RETURN
   ENDIF
   InstallEventHandler( "ButtonExGdipEvents" )
   FOR EACH cProperty IN { "Radius", "BackColors", "TextColors", "BorderColors", ;
         "FocusColor", "BorderWidth", "HoverIcon", "RightIcon", "BackColor", "FontColor", ;
         "BorderColor", "Icon", "OnGotFocus", "OnLostFocus" }
      InstallPropertyHandler( cProperty, "ButtonExGdipSet", "ButtonExGdipGet" )
   NEXT
   lHandlersRegistered := .T.
RETURN

// GDI+ belongs to the component. Application code needs no start/stop calls.
PROCEDURE ButtonExGdipShutdown()
   aButtons := {}
   IF lStarted
      GdipButtonStop()
      lStarted := .F.
   ENDIF
RETURN

// MiniGUI calls this block after native creation, icon loading and OOP setup.
FUNCTION ButtonExGdipInitBlock( nRadius, cHoverIcon, aBack, aText, aBorder, aFocus, nWidth, bInit, cRightIcon )
   // Plain BUTTONEX declarations keep native painting and their original ON INIT.
   IF nRadius == NIL .AND. cHoverIcon == NIL .AND. aBack == NIL .AND. ;
         aText == NIL .AND. aBorder == NIL .AND. aFocus == NIL .AND. nWidth == NIL .AND. cRightIcon == NIL
      RETURN bInit
   ENDIF
   ButtonExGdipRegister()
   IF nRadius == NIL
      nRadius := 0
   ENDIF
RETURN {|oWindow, oControl| ButtonExGdipAttach( nRadius, cHoverIcon, aBack, aText, aBorder, aFocus, nWidth, bInit, oWindow, oControl, cRightIcon ) }

// Attach appearance data to a real BUTTONEX. Resource handles stay in MiniGUI.
STATIC PROCEDURE ButtonExGdipAttach( nRadius, cHoverIcon, aBack, aText, aBorder, aFocus, nWidth, bInit, oWindow, oControl, cRightIcon )
   LOCAL cForm       := ThisWindow.Name, cName := This.Name
   LOCAL nIndex      := GetControlIndex( cName, cForm ), nButton := Len( aButtons ) + 1
   LOCAL aNormalBack := _HMG_aControlBkColor[nIndex]
   LOCAL aNormalText := _HMG_aControlFontColor[nIndex]
   LOCAL aItem

   IF ! lStarted
      IF ! GdipButtonStart()
         MsgMiniGuiError( "BUTTONEX: could not initialize GDI+." )
      ENDIF
      lStarted := .T.
   ENDIF
   aBack   := ButtonExGdipPalette( aBack, { { 240, 244, 248 }, { 218, 237, 252 }, { 178, 214, 242 }, { 235, 238, 241 } } )
   aText   := ButtonExGdipPalette( aText, { { 25, 30, 36 }, { 0, 72, 128 }, { 0, 46, 83 }, { 145, 150, 156 } } )
   aBorder := ButtonExGdipPalette( aBorder, { { 145, 154, 164 }, { 0, 120, 215 }, { 0, 84, 153 }, { 190, 196, 202 } } )
   IF IsArrayRGB( aNormalBack )
      aBack[1] := AClone( aNormalBack )
   ENDIF
   IF IsArrayRGB( aNormalText )
      aText[1] := AClone( aNormalText )
   ENDIF
   IF aFocus == NIL
      aFocus := { 0, 120, 215 }
   ENDIF
   IF nWidth == NIL
      nWidth := 1
   ENDIF
   IF cHoverIcon == NIL
      cHoverIcon := ""
   ENDIF
   IF cRightIcon == NIL
      cRightIcon := ""
   ENDIF
   IF ValType( cRightIcon ) != "C"
      MsgMiniGuiError( "BUTTONEX: RightIcon requires a resource name." )
   ENDIF
   aItem := { _HMG_aControlHandles[nIndex], _HMG_aControlParentHandles[nIndex], cForm, cName, ;
      ButtonExGdipNumber( nRadius ), aBack, aText, aBorder, ButtonExGdipColor( aFocus ), ;
      ButtonExGdipNumber( nWidth ), hb_bitAnd( _HMG_aControlSpacing[nIndex], 1 ) != 0, ;
      _HMG_aControlPicture[nIndex], cHoverIcon, .F., ;
      _HMG_aControlGotFocusProcedure[nIndex], _HMG_aControllostFocusProcedure[nIndex], cRightIcon }

   // Install native wrappers before registration so property hooks do not catch them.
   SetProperty( cForm, cName, "OnGotFocus", {|| ButtonExGdipHover( nButton, .T. ) } )
   SetProperty( cForm, cName, "OnLostFocus", {|| ButtonExGdipHover( nButton, .F. ) } )
   AAdd( aButtons, aItem )
   IF ValType( bInit ) == "B"
      Eval( bInit, oWindow, oControl )
   ENDIF
RETURN

// Keep saved callback indexes stable; released controls are marked NIL.
STATIC FUNCTION ButtonExGdipFind( cForm, cName )
   LOCAL hButton
   IF ! _IsControlDefined( cName, cForm )
      RETURN 0
   ENDIF
   hButton := GetControlHandle( cName, cForm )
RETURN AScan( aButtons, {|aItem| aItem != NIL .AND. aItem[BX_HANDLE] == hButton } )

// These setters also work through the ordinary Form.Control.Property syntax.
FUNCTION ButtonExGdipSet( cForm, cName, cProperty, uValue )
   LOCAL nButton := 0, aItem
   IF PCount() == 4 .AND. !( cProperty == "ICON" .AND. lInternalIcon )
      nButton := ButtonExGdipFind( cForm, cName )
   ENDIF
   _HMG_UserComponentProcess := nButton > 0
   IF nButton == 0
      RETURN NIL
   ENDIF
   IF cProperty == "ICON" .AND. ValType( uValue ) == "N"
      // Numeric icon handles are assigned by MiniGUI's standard Icon setter.
      _HMG_UserComponentProcess := .F.
      RETURN NIL
   ENDIF
   aItem := aButtons[nButton]
   DO CASE
   CASE cProperty == "RADIUS"       ; aItem[BX_RADIUS] := ButtonExGdipNumber( uValue )
   CASE cProperty == "BORDERWIDTH"  ; aItem[BX_WIDTH] := ButtonExGdipNumber( uValue )
   CASE cProperty == "BACKCOLORS"   ; aItem[BX_BACK] := ButtonExGdipPalette( uValue )
   CASE cProperty == "TEXTCOLORS"   ; aItem[BX_TEXT] := ButtonExGdipPalette( uValue )
   CASE cProperty == "BORDERCOLORS" ; aItem[BX_BORDER] := ButtonExGdipPalette( uValue )
   CASE cProperty == "FOCUSCOLOR"   ; aItem[BX_FOCUS] := ButtonExGdipColor( uValue )
   CASE cProperty == "BACKCOLOR"    ; aItem[BX_BACK, 1] := ButtonExGdipColor( uValue )
   CASE cProperty == "FONTCOLOR"    ; aItem[BX_TEXT, 1] := ButtonExGdipColor( uValue )
   CASE cProperty == "BORDERCOLOR"  ; aItem[BX_BORDER, 1] := ButtonExGdipColor( uValue )
   CASE cProperty == "ONGOTFOCUS"   ; aItem[BX_ENTER] := uValue
   CASE cProperty == "ONLOSTFOCUS"  ; aItem[BX_LEAVE] := uValue
   CASE cProperty == "RIGHTICON"
      IF ValType( uValue ) != "C"
         MsgMiniGuiError( "BUTTONEX: RightIcon requires a resource name." )
      ENDIF
      aItem[BX_RIGHTICON] := uValue
   CASE cProperty == "ICON" .OR. cProperty == "HOVERICON"
      IF ValType( uValue ) != "C"
         MsgMiniGuiError( "BUTTONEX: Icon and HoverIcon require a resource name." )
      ENDIF
      aItem[iif( cProperty == "ICON", BX_ICON, BX_HOVERICON )] := uValue
      ButtonExGdipApplyIcon( nButton )
   ENDCASE
   DoMethod( cForm, cName, "Redraw" )
   _HMG_UserComponentProcess := .T.
RETURN NIL

// Return copies of color arrays so editing a returned array cannot alter a control.
FUNCTION ButtonExGdipGet( cForm, cName, cProperty )
   LOCAL nButton := 0, aItem, uValue
   IF PCount() == 3
      nButton := ButtonExGdipFind( cForm, cName )
   ENDIF
   _HMG_UserComponentProcess := nButton > 0
   IF nButton == 0
      RETURN NIL
   ENDIF
   aItem := aButtons[nButton]
   DO CASE
   CASE cProperty == "RADIUS"       ; uValue := aItem[BX_RADIUS]
   CASE cProperty == "BORDERWIDTH"  ; uValue := aItem[BX_WIDTH]
   CASE cProperty == "BACKCOLORS"   ; uValue := aItem[BX_BACK]
   CASE cProperty == "TEXTCOLORS"   ; uValue := aItem[BX_TEXT]
   CASE cProperty == "BORDERCOLORS" ; uValue := aItem[BX_BORDER]
   CASE cProperty == "FOCUSCOLOR"   ; uValue := aItem[BX_FOCUS]
   CASE cProperty == "BACKCOLOR"    ; uValue := aItem[BX_BACK, 1]
   CASE cProperty == "FONTCOLOR"    ; uValue := aItem[BX_TEXT, 1]
   CASE cProperty == "BORDERCOLOR"  ; uValue := aItem[BX_BORDER, 1]
   CASE cProperty == "ICON"         ; uValue := aItem[BX_ICON]
   CASE cProperty == "HOVERICON"    ; uValue := aItem[BX_HOVERICON]
   CASE cProperty == "RIGHTICON"    ; uValue := aItem[BX_RIGHTICON]
   CASE cProperty == "ONGOTFOCUS"   ; uValue := aItem[BX_ENTER]
   CASE cProperty == "ONLOSTFOCUS"  ; uValue := aItem[BX_LEAVE]
   ENDCASE
   IF ValType( uValue ) == "A"
      uValue := AClone( uValue )
   ENDIF
RETURN uValue

// Let MiniGUI load and release icon resources through its own Icon property.
STATIC PROCEDURE ButtonExGdipApplyIcon( nButton )
   LOCAL aItem := aButtons[nButton], cIcon := aItem[BX_ICON]
   IF aItem[BX_HOVER] .AND. ! Empty( aItem[BX_HOVERICON] )
      cIcon := aItem[BX_HOVERICON]
   ENDIF
   lInternalIcon := .T.
   SetProperty( aItem[BX_FORM], aItem[BX_NAME], "Icon", cIcon )
   lInternalIcon := .F.
RETURN

// Preserve user mouse callbacks while adding the component's icon/state handling.
STATIC PROCEDURE ButtonExGdipHover( nButton, lHover )
   LOCAL aItem := aButtons[nButton]
   LOCAL bCallback
   IF aItem == NIL
      RETURN
   ENDIF
   bCallback       := aItem[iif( lHover, BX_ENTER, BX_LEAVE )]
   aItem[BX_HOVER] := lHover
   IF ! Empty( aItem[BX_HOVERICON] )
      ButtonExGdipApplyIcon( nButton )
   ENDIF
   DoMethod( aItem[BX_FORM], aItem[BX_NAME], "Redraw" )
   IF ValType( bCallback ) == "B"
      _DoControlEventProcedure( bCallback, GetControlIndex( aItem[BX_NAME], aItem[BX_FORM] ) )
   ENDIF
RETURN

// Only registered controls use GDI+; all other messages keep MiniGUI's behavior.
FUNCTION ButtonExGdipEvents( hWnd, nMsg, wParam, lParam )
   LOCAL nButton, aItem, hButton, nFlags, nState, nIndex, hIcon, aSize, aParentColor
   HB_SYMBOL_UNUSED( wParam )
   IF nMsg == WM_DESTROY
      FOR nButton := 1 TO Len( aButtons )
         IF aButtons[nButton] != NIL .AND. aButtons[nButton, BX_PARENT] == hWnd
            aButtons[nButton] := NIL
         ENDIF
      NEXT
   ELSEIF nMsg == WM_DRAWITEM .AND. GetOwnBtnCtlType( lParam ) == ODT_BUTTON
      hButton := GetOwnBtnHandle( lParam )
      nButton := AScan( aButtons, {|a| a != NIL .AND. a[BX_HANDLE] == hButton .AND. a[BX_PARENT] == hWnd } )
      IF nButton > 0
         aItem  := aButtons[nButton]
         nFlags := GetOwnBtnState( lParam )
         nState := iif( aItem[BX_HOVER], 2, 1 )
         IF hb_bitAnd( nFlags, ODS_SELECTED ) != 0
            nState := 3
         ENDIF
         IF hb_bitAnd( nFlags, ODS_DISABLED ) != 0
            nState := 4
         ENDIF
         nIndex := GetControlIndex( aItem[BX_NAME], aItem[BX_FORM] )
         hIcon  := _HMG_aControlBrushHandle[nIndex]
         aSize  := { 0, 0 }
         IF ! Empty( hIcon )
            aSize := GetIconSize( hIcon )
         ENDIF
         aParentColor := GetProperty( aItem[BX_FORM], "BackColor" )
         IF ! IsArrayRGB( aParentColor )
            aParentColor := nRGB2Arr( GetSysColor( COLOR_BTNFACE ) )
         ENDIF
         IF GdipButtonPaint( lParam, aItem[BX_RADIUS], aItem[BX_BACK, nState], ;
               aItem[BX_BORDER, nState], aItem[BX_TEXT, nState], ;
               aParentColor, aItem[BX_FOCUS], ;
               aItem[BX_WIDTH], hIcon, aItem[BX_VERTICAL], aSize, aItem[BX_RIGHTICON] )
            RETURN 1
         ENDIF
         RETURN OwnButtonPaint( lParam )
      ENDIF
   ENDIF
RETURN NIL

STATIC FUNCTION ButtonExGdipNumber( nValue )
   IF ValType( nValue ) != "N"
      MsgMiniGuiError( "BUTTONEX: radius and border width must be numeric." )
   ENDIF
RETURN Max( 0, nValue )

STATIC FUNCTION ButtonExGdipColor( aColor )
   IF ValType( aColor ) == "N"
      aColor := nRGB2Arr( aColor )
   ENDIF
   IF ! IsArrayRGB( aColor )
      MsgMiniGuiError( "BUTTONEX: expected an RGB color." )
   ENDIF
RETURN AClone( aColor )

// The palette order is normal, mouse hover, pressed, disabled.
STATIC FUNCTION ButtonExGdipPalette( aColors, aDefault )
   LOCAL aColor
   IF aColors == NIL
      aColors := aDefault
   ENDIF
   IF ValType( aColors ) != "A" .OR. Len( aColors ) != 4
      MsgMiniGuiError( "BUTTONEX: a palette requires four RGB colors." )
   ENDIF
   FOR EACH aColor IN aColors
      IF ! IsArrayRGB( aColor )
         MsgMiniGuiError( "BUTTONEX: a palette requires four RGB colors." )
      ENDIF
   NEXT
RETURN AClone( aColors )
