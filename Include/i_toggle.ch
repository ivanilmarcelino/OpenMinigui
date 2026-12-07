/* TOGGLE – on/off switch for MiniGUI Extended */

#xcommand @ <row>, <col> TOGGLE <name> ;
      [ <dummy1: OF, PARENT> <parent> ] ;
      [ CAPTION <caption> ] ;
      [ WIDTH <w> ] ;
      [ HEIGHT <h> ] ;
      [ VALUE <value> ] ;
      [ FONT <f> ] ;
      [ SIZE <n> ] ;
      [ <bold: BOLD> ] ;
      [ <italic: ITALIC> ] ;
      [ <underline: UNDERLINE> ] ;
      [ <strikeout: STRIKEOUT> ] ;
      [ TOOLTIP <tooltip> ] ;
      [ BACKCOLOR <backcolor> ] ;
      [ FONTCOLOR <fontcolor> ] ;
      [ ON GOTFOCUS <gotfocus> ] ;
      [ ON CHANGE <change> ] ;
      [ ON LOSTFOCUS <lostfocus> ] ;
      [ HELPID <helpid> ] ;
      [ <invisible: INVISIBLE> ] ;
      [ <notabstop: NOTABSTOP> ] ;
   => ;
   _DefineToggle( <"name">, <"parent">, <col>, <row>, <caption>, <value>, ;
                  <f>, <n>, <tooltip>, <{change}>, [<w>], [<h>], ;
                  <{lostfocus}>, <{gotfocus}>, <helpid>, <.invisible.>, <.notabstop.>, ;
                  <.bold.>, <.italic.>, <.underline.>, <.strikeout.>, ;
                  <backcolor>, <fontcolor> )

#xcommand DEFINE TOGGLE <name> ;
   => ;
   _HMG_ActiveControlName      := <"name"> ;;
   _HMG_ActiveControlOf        := NIL ;;
   _HMG_ActiveControlRow       := NIL ;;
   _HMG_ActiveControlCol       := NIL ;;
   _HMG_ActiveControlWidth     := NIL ;;
   _HMG_ActiveControlHeight    := NIL ;;
   _HMG_ActiveControlCaption   := NIL ;;
   _HMG_ActiveControlValue     := .F. ;;
   _HMG_ActiveControlFont      := NIL ;;
   _HMG_ActiveControlSize      := NIL ;;
   _HMG_ActiveControlTooltip   := NIL ;;
   _HMG_ActiveControlOnChange  := NIL ;;
   _HMG_ActiveControlLostFocus := NIL ;;
   _HMG_ActiveControlGotFocus  := NIL ;;
   _HMG_ActiveControlHelpId    := NIL ;;
   _HMG_ActiveControlInvisible := .F. ;;
   _HMG_ActiveControlNoTabStop := .F. ;;
   _HMG_ActiveControlFontBold  := .F. ;;
   _HMG_ActiveControlFontItalic:= .F. ;;
   _HMG_ActiveControlFontUnderline := .F. ;;
   _HMG_ActiveControlFontStrikeout := .F. ;;
   _HMG_ActiveControlBackColor := NIL ;;
   _HMG_ActiveControlFontColor := NIL

#xcommand END TOGGLE ;
   => ;
   _DefineToggle( _HMG_ActiveControlName, _HMG_ActiveControlOf, ;
                  _HMG_ActiveControlCol, _HMG_ActiveControlRow, ;
                  _HMG_ActiveControlCaption, _HMG_ActiveControlValue, ;
                  _HMG_ActiveControlFont, _HMG_ActiveControlSize, ;
                  _HMG_ActiveControlTooltip, _HMG_ActiveControlOnChange, ;
                  _HMG_ActiveControlWidth, _HMG_ActiveControlHeight, ;
                  _HMG_ActiveControlLostFocus, _HMG_ActiveControlGotFocus, ;
                  _HMG_ActiveControlHelpId, _HMG_ActiveControlInvisible, ;
                  _HMG_ActiveControlNoTabStop, ;
                  _HMG_ActiveControlFontBold, _HMG_ActiveControlFontItalic, ;
                  _HMG_ActiveControlFontUnderline, _HMG_ActiveControlFontStrikeout, ;
                  _HMG_ActiveControlBackColor, _HMG_ActiveControlFontColor )