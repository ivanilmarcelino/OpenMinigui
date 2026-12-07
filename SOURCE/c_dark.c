/*----------------------------------------------------------------------------
 MINIGUI Extended - dark mode support

 Adapted from HMG5 dark mode (c_dark.c) for MiniGUI Extended Edition.

 Copyright 2026 HMG5 contributors / MiniGUI Extended contributors

 This program is free software; you can redistribute it and/or modify it under
 the terms of the GNU General Public License as published by the Free Software
 Foundation; either version 2 of the License, or (at your option) any later
 version. As a special exception, linking the MiniGUI library with other files
 to produce an executable does not by itself cause the executable to be covered
 by the GNU General Public License.

 Opt-in (SET DARKMODE ON | AUTO, before the first window). Without it every
 function here is a no-op. Pieces:

   - HMG_SysColor(): a dark palette for the system colours MiniGUI uses as
     control defaults (COLOR_3DFACE, COLOR_WINDOW, COLOR_MENU, text colours).
   - WndProc (c_windows.c): on WM_CTLCOLOR* the DC gets dark defaults before
     Events() runs; if Events() does not answer, a dark brush is returned.
   - REGISTERWINDOW: forms without BACKCOLOR can get a dark class brush.
   - a thread WH_CALLWNDPROCRET hook styles each window when its WM_CREATE
     returns, by class: dark title bar, dark themes (DarkMode_Explorer / _CFD /
     _ItemsView), list/tree colours, classic check boxes and radio buttons.
     Only windows inside a MiniGUI form are touched: message boxes and common
     dialogs stay as Windows draws them.
   - popup menus follow the app mode (uxtheme ordinals 135/136, Windows 10
     1903+; skipped when not present). The menu bar stays light.
---------------------------------------------------------------------------*/
#if !defined( _INC_WINDOWS ) && !defined( _WINDOWS_ )
typedef int WINBOOL;
#endif // _INC_WINDOWS
#include <mgdefs.h>
#include <commctrl.h>
// Manage compiler-specific warnings for Microsoft Visual C++ compiler
#if defined( _MSC_VER )
#pragma warning( push )
#pragma warning( disable : 4201 )   // Suppress warning 4201 (nonstandard extension used: nameless struct/union)
#endif
#include <richedit.h>
#if defined( _MSC_VER )
#pragma warning( pop )              // Restore previous warning settings
#endif
#include <uxtheme.h>

#include "hbapi.h"
#include "hbapiitm.h"
#include "hbvm.h"

/* palette */
#define DK_BG           RGB( 32, 32, 32 )    /* forms, buttons face, labels          */
#define DK_INPUT        RGB( 45, 45, 45 )    /* edits, lists, grids (COLOR_WINDOW)   */
#define DK_MENU         RGB( 43, 43, 43 )    /* read-only edits (COLOR_MENU)         */
#define DK_TEXT         RGB( 235, 235, 235 )
#define DK_GRAY         RGB( 140, 140, 140 )
#define DK_STRIP        RGB( 24, 24, 24 )    /* tab strip behind the tabs            */
#define DK_EDGE         RGB( 80, 80, 80 )    /* border of text boxes, lists, grids   */
#define DK_EDGEFOCUS    RGB( 0, 120, 215 )   /* ... while the control has the focus  */

#define PW_CLIENTONLY   0x00000001

WINUSERAPI WINBOOL WINAPI  PrintWindow( HWND hwnd, HDC hdcBlt, UINT nFlags );

typedef LRESULT ( CALLBACK *SUBCLASSPROC ) ( HWND hWnd, UINT uMsg, WPARAM wParam, LPARAM lParam, UINT_PTR uIdSubclass, DWORD_PTR dwRefData );

WINBOOL WINAPI SetWindowSubclass( HWND hWnd, SUBCLASSPROC pfnSubclass, UINT_PTR uIdSubclass, DWORD_PTR dwRefData );
WINBOOL WINAPI GetWindowSubclass( HWND hWnd, SUBCLASSPROC pfnSubclass, UINT_PTR uIdSubclass, DWORD_PTR *pdwRefData );
WINBOOL WINAPI RemoveWindowSubclass( HWND hWnd, SUBCLASSPROC pfnSubclass, UINT_PTR uIdSubclass );
LRESULT WINAPI DefSubclassProc( HWND hWnd, UINT uMsg, WPARAM wParam, LPARAM lParam );

typedef HRESULT ( WINAPI *PFN_DWMSETATTR ) ( HWND, DWORD, LPCVOID, DWORD );
typedef HRESULT ( WINAPI *PFN_SETWINDOWTHEME ) ( HWND, LPCWSTR, LPCWSTR );
typedef int ( WINAPI *PFN_SETPREFERREDAPPMODE ) ( int );
typedef void ( WINAPI *PFN_FLUSHMENUTHEMES ) ( void );
typedef BOOL ( WINAPI *PFN_ALLOWDARKFORWINDOW ) ( HWND, BOOL );
typedef LONG ( WINAPI *PFN_RTLGETVERSION ) ( OSVERSIONINFOW * );

static BOOL                   s_bDark = FALSE;
static HHOOK                  s_hHook = NULL;
static HBRUSH                 s_brBg = NULL;
static HBRUSH                 s_brInput = NULL;
static PFN_DWMSETATTR         s_pDwmAttr = NULL;
static PFN_SETWINDOWTHEME     s_pSetTheme = NULL;
static PFN_ALLOWDARKFORWINDOW s_pAllowWnd = NULL;

/* Forward declarations of helpers that live in other MiniGUI modules */
extern HINSTANCE              GetInstance( void );

// Function to get the address of a specified procedure within a DLL
extern HB_PTRUINT             wapi_GetProcAddress( HMODULE hModule, LPCSTR lpProcName );
extern BOOL HMG_TabApplyModern( HWND, COLORREF, COLORREF, COLORREF, COLORREF );

/* ------------------------------------------------------------------------ */
BOOL HMG_DarkIsOn( void )
{
   return s_bDark;
}

COLORREF HMG_SysColor( int nIndex )
{
   if( s_bDark )
   {
      switch( nIndex )
      {
         case COLOR_3DFACE:
         case COLOR_APPWORKSPACE:
            return DK_BG;

         case COLOR_WINDOW:
         case COLOR_INFOBK:
            return DK_INPUT;

         case COLOR_MENU:
            return DK_MENU;

         case COLOR_WINDOWTEXT:
         case COLOR_BTNTEXT:
         case COLOR_MENUTEXT:
         case COLOR_INFOTEXT:
            return DK_TEXT;

         case COLOR_GRAYTEXT:
            return DK_GRAY;
      }
   }

   return GetSysColor( nIndex );
}

/* class brush for a form without BACKCOLOR (REGISTERWINDOW), NULL = keep COLOR_BTNFACE */
HBRUSH HMG_DarkFormBrush( void )
{
   return s_bDark ? CreateSolidBrush( DK_BG ) : NULL;
}

/* WM_CTLCOLOR*: dark defaults on the DC before Events() runs */
void HMG_DarkPrepareDC( UINT nMsg, HDC hDC )
{
   if( !s_bDark || hDC == NULL )
   {
      return;
   }

   SetTextColor( hDC, DK_TEXT );
   SetBkColor( hDC, ( nMsg == WM_CTLCOLOREDIT || nMsg == WM_CTLCOLORLISTBOX ) ? DK_INPUT : DK_BG );
}

/* WM_CTLCOLOR* that Events() did not answer: a dark brush (shared, never deleted) */
HBRUSH HMG_DarkCtlBrush( UINT nMsg )
{
   if( !s_bDark )
   {
      return NULL;
   }

   return( nMsg == WM_CTLCOLOREDIT || nMsg == WM_CTLCOLORLISTBOX ) ? s_brInput : s_brBg;
}

/* ------------------------------------------------------------------------ */
/* Helpers                                                                  */
/* ------------------------------------------------------------------------ */

/* True when the given HWND is a registered MiniGUI form (or a panel of one).
   Uses the internal form-handle array exposed via a small PRG helper. */
static BOOL dk_IsHmgForm( HWND h )
{
   static PHB_DYNS   pDyn = NULL;
   BOOL              bRet = FALSE;

   if( h == NULL || !IsWindow( h ) )
   {
      return FALSE;
   }

   if( pDyn == NULL )
   {
      pDyn = hb_dynsymFindName( "HMG_DARK_ISFORM" );
   }

   if( pDyn )
   {
#ifndef __XHARBOUR__
      if( hb_vmRequestReenter() )
      {
#endif
         hb_vmPushSymbol( hb_dynsymSymbol( pDyn ) );
         hb_vmPushNil();
         hb_vmPushNumInt( ( HB_PTRUINT ) h );
         hb_vmDo( 1 );
         bRet = hb_parl( -1 );
#ifndef __XHARBOUR__
         hb_vmRequestRestore();
      }
#endif
   }

   return bRet;
}

static HMODULE dk_LoadSystemLibrary( const TCHAR *name )
{
   HMODULE  h = GetModuleHandle( name );
   if( h == NULL )
   {
      h = LoadLibrary( name );
   }

   return h;
}

/* ------------------------------------------------------------------------ */
/* Styling when a window is created                                         */
/* ------------------------------------------------------------------------ */
static void dk_theme( HWND h, LPCWSTR app, LPCWSTR ids )
{
   if( s_pAllowWnd )
   {
      s_pAllowWnd( h, TRUE );                /* scroll bars follow the window's dark flag */
   }

   if( s_pSetTheme )
   {
      s_pSetTheme( h, app, ids );
   }
}

static BOOL dk_IsDialogClass( HWND h )
{
   WCHAR cls[32];
   return GetClassNameW( h, cls, 32 ) > 0 && lstrcmpiW( cls, L"#32770" ) == 0;
}

/*
 * Window that should get an immersive dark title bar.
 * Does NOT use _HMG_aFormHandles (empty during WM_CREATE).
 */
static BOOL dk_NeedsDarkTitle( HWND h )
{
   LONG_PTR s;

   if( h == NULL || !IsWindow( h ) )
   {
      return FALSE;
   }

   s = GetWindowLongPtr( h, GWL_STYLE );

   /* child controls never own a DWM caption */
   if( s & WS_CHILD )
   {
      return FALSE;
   }

   /* need a caption/frame for DWMWA_USE_IMMERSIVE_DARK_MODE */
   if( !( s & WS_CAPTION ) )
   {
      return FALSE;
   }

   /* leave system message boxes / common dialogs alone */
   if( dk_IsDialogClass( h ) )
   {
      return FALSE;
   }

   return TRUE;
}

/* Returns TRUE if DWM accepted dark title (attr 20 or 19). */
static BOOL dk_titleBar( HWND h )
{
   BOOL     on = TRUE;
   HRESULT  hr20, hr19 = E_FAIL;

   if( h == NULL || !IsWindow( h ) || s_pDwmAttr == NULL )
   {
      return FALSE;
   }

   if( s_pAllowWnd )
   {
      s_pAllowWnd( h, TRUE );
   }

   hr20 = s_pDwmAttr( h, 20 /* DWMWA_USE_IMMERSIVE_DARK_MODE */, &on, sizeof( on ) );
   if( FAILED( hr20 ) )
   {
      hr19 = s_pDwmAttr( h, 19 /* Win10 before 20H1 */, &on, sizeof( on ) );
   }

   return SUCCEEDED( hr20 ) || SUCCEEDED( hr19 );
}

/*--------------------------------------------------------------------
 * Grid / ListView header (SysHeader32) — dark mode
 * Body uses DK_INPUT (45,45,45); header is one step lighter.
 *------------------------------------------------------------------*/
#define DK_HEADER_ID    0x484D4B46
#define DK_HEADER       RGB( 60, 60, 60 )    /* bar — lighter than DK_INPUT */
#define DK_HEADER_LINE  RGB( 90, 90, 90 )    /* column separators           */
#define DK_HEADER_TEXT  RGB( 235, 235, 235 )

static void dk_HeaderPaint( HWND h )
{
   PAINTSTRUCT ps;
   HDC         hdc;
   RECT        rcClient, rcItem;
   HBRUSH      brBar, brLine;
   int         nCount, i;
   HFONT       hFont;
   HGDIOBJ     hOldFont = NULL;
   BOOL        bFontSelected = FALSE;
   HDITEM      hdi;
   TCHAR       sz[256];

   hdc = BeginPaint( h, &ps );
   if( hdc == NULL )
   {
      EndPaint( h, &ps );
      return;
   }

   if( !GetClientRect( h, &rcClient ) )
   {
      EndPaint( h, &ps );
      return;
   }

   brBar = CreateSolidBrush( DK_HEADER );
   brLine = CreateSolidBrush( DK_HEADER_LINE );
   if( brBar == NULL || brLine == NULL )
   {
      if( brBar != NULL )
      {
         DeleteObject( brBar );
      }

      if( brLine != NULL )
      {
         DeleteObject( brLine );
      }

      EndPaint( h, &ps );
      return;
   }

   FillRect( hdc, &rcClient, brBar );

   hFont = ( HFONT ) SendMessage( h, WM_GETFONT, 0, 0 );
   if( hFont != NULL )
   {
      hOldFont = SelectObject( hdc, hFont );
      if( hOldFont != NULL && hOldFont != HGDI_ERROR )
      {
         bFontSelected = TRUE;
      }
      else
      {
         hOldFont = NULL;
      }
   }

   SetBkMode( hdc, TRANSPARENT );
   SetTextColor( hdc, DK_HEADER_TEXT );

   nCount = ( int ) SendMessage( h, HDM_GETITEMCOUNT, 0, 0 );

   for( i = 0; i < nCount; i++ )
   {
      if( !Header_GetItemRect( h, i, &rcItem ) )
      {
         continue;
      }

      /* right edge as separator (skip last if it fills the control) */
      if( i < nCount - 1 || rcItem.right < rcClient.right )
      {
         RECT  rcSep = rcItem;
         rcSep.left = rcItem.right - 1;
         FillRect( hdc, &rcSep, brLine );
      }

      memset( &hdi, 0, sizeof( hdi ) );
      hdi.mask = HDI_TEXT | HDI_FORMAT;
      hdi.pszText = sz;
      hdi.cchTextMax = 255;
      sz[0] = 0;
      if( !Header_GetItem( h, i, &hdi ) )
      {
         sz[0] = 0;
         hdi.fmt = HDF_LEFT;
      }
      {
         RECT  rcText = rcItem;
         UINT  dt = DT_VCENTER | DT_SINGLELINE | DT_END_ELLIPSIS | DT_NOPREFIX;

         InflateRect( &rcText, -6, 0 );
         if( hdi.fmt & HDF_CENTER )
         {
            dt |= DT_CENTER;
         }
         else if( hdi.fmt & HDF_RIGHT )
         {
            dt |= DT_RIGHT;
         }
         else
         {
            dt |= DT_LEFT;
         }

         DrawText( hdc, sz, -1, &rcText, dt );
      }
   }

   /* bottom edge — separates header from grid body */
   {
      RECT  rcBottom = rcClient;
      rcBottom.top = rcBottom.bottom - 1;
      FillRect( hdc, &rcBottom, brLine );
   }

   if( bFontSelected )
   {
      SelectObject( hdc, hOldFont );
   }

   DeleteObject( brBar );
   DeleteObject( brLine );
   EndPaint( h, &ps );
}

static LRESULT CALLBACK dk_HeaderProc( HWND h, UINT msg, WPARAM wParam, LPARAM lParam, UINT_PTR uId, DWORD_PTR dwRef )
{
   ( void ) dwRef;

   if( msg == WM_NCDESTROY )
   {
      RemoveWindowSubclass( h, dk_HeaderProc, uId );
      return DefSubclassProc( h, msg, wParam, lParam );
   }

   switch( msg )
   {
      case WM_PAINT:
         dk_HeaderPaint( h );
         return 0;   /* do not call DefSubclassProc — no theme face */

      case WM_ERASEBKGND:
         return 1;

      case WM_SETFONT:
      case WM_THEMECHANGED:
      case HDM_LAYOUT:
      case HDM_SETITEM:
      case HDM_INSERTITEM:
      case HDM_DELETEITEM:
         {
            LRESULT  r = DefSubclassProc( h, msg, wParam, lParam );
            InvalidateRect( h, NULL, FALSE );
            return r;
         }
   }

   return DefSubclassProc( h, msg, wParam, lParam );
}

/* Controls with WS_EX_CLIENTEDGE (text boxes, lists, grids, trees): Windows draws the
   2-pixel sunken edge with light system colours; it is painted over in dark grey after
   the default non-client painting (which also draws the scroll bars). */
#define DK_EDGE_ID   0x484D4B44

static LRESULT CALLBACK dk_EdgeProc( HWND h, UINT msg, WPARAM wParam, LPARAM lParam, UINT_PTR uId, DWORD_PTR dwRef )
{
   LRESULT  r;
   ( void ) dwRef;
   if( msg == WM_NCDESTROY )
   {
      RemoveWindowSubclass( h, dk_EdgeProc, uId );
      return DefSubclassProc( h, msg, wParam, lParam );
   }

   r = DefSubclassProc( h, msg, wParam, lParam );
   if( msg == WM_NCPAINT && ( GetWindowLongPtr( h, GWL_EXSTYLE ) & WS_EX_CLIENTEDGE ) )
   {
      HDC   hdc = GetWindowDC( h );
      if( hdc != NULL )
      {
         RECT     rc;
         HBRUSH   b1 = NULL, b2 = NULL;

         if( GetWindowRect( h, &rc ) )
         {
            OffsetRect( &rc, -rc.left, -rc.top );
            b1 = CreateSolidBrush( DK_EDGE );
            b2 = CreateSolidBrush( GetFocus() == h ? DK_EDGEFOCUS : DK_INPUT );

            if( b1 != NULL )
            {
               FrameRect( hdc, &rc, b1 );
            }

            if( InflateRect( &rc, -1, -1 ) && b2 != NULL )
            {
               FrameRect( hdc, &rc, b2 );
            }
         }

         if( b1 != NULL )
         {
            DeleteObject( b1 );
         }

         if( b2 != NULL )
         {
            DeleteObject( b2 );
         }

         ReleaseDC( h, hdc );
      }
   }
   else if( msg == WM_SETFOCUS || msg == WM_KILLFOCUS )
   {
      RedrawWindow( h, NULL, NULL, RDW_FRAME | RDW_INVALIDATE );
   }

   return r;
}

static void dk_style( HWND h )
{
   WCHAR    cls[64];
   HWND     hRoot;
   LONG_PTR style;
   BOOL     bFrame;

   if( GetClassNameW( h, cls, 64 ) == 0 )
   {
      return;
   }

   /* tooltips are popups owned by the form */
   if( lstrcmpiW( cls, TOOLTIPS_CLASSW ) == 0 )
   {
      HWND  owner = GetAncestor( h, GA_ROOTOWNER );
      if( owner && ( dk_IsHmgForm( owner ) || dk_NeedsDarkTitle( owner ) ) )
      {
         dk_theme( h, L"DarkMode_Explorer", NULL );
      }

      return;
   }

   hRoot = GetAncestor( h, GA_ROOT );
   style = GetWindowLongPtr( h, GWL_STYLE );
   bFrame = dk_NeedsDarkTitle( h );

   /*
    * Title bar FIRST — must not wait for _HMG_aFormHandles.
    * Old logic: if( !dk_IsHmgForm(hRoot) ) return;  then if( h == hRoot )
    * never reached dk_titleBar on WM_CREATE.
    */
   if( bFrame )
   {
      dk_titleBar( h );
      dk_theme( h, L"DarkMode_Explorer", NULL );   /* scroll bars */
      return;
   }

   /*
    * Non-frame controls: only style UI belonging to our app.
    * Form list may still be empty; accept children of a caption top-level
    * that is not a system dialog.
    */
   {
      BOOL  appUi = dk_IsHmgForm( hRoot ) || ( hRoot != NULL && dk_NeedsDarkTitle( hRoot ) );
      if( !appUi )
      {
         return;           /* message boxes / foreign windows */
      }
   }

   if( h != hRoot && ( GetWindowLongPtr( h, GWL_EXSTYLE ) & WS_EX_CLIENTEDGE ) )
   {
      SetWindowSubclass( h, dk_EdgeProc, DK_EDGE_ID, 0 );
   }

   if( dk_IsHmgForm( h ) ) /* panel / child form without WS_CAPTION path above */
   {
      dk_theme( h, L"DarkMode_Explorer", NULL );
      return;
   }

   /* ----- control-class theming ----- */
   if( lstrcmpiW( cls, L"Button" ) == 0 )
   {
      switch( style & BS_TYPEMASK )
      {
         case BS_PUSHBUTTON:
         case BS_DEFPUSHBUTTON:
            dk_theme( h, L"DarkMode_Explorer", NULL );
            break;

         default:
            /* check box, radio, group box: themed ones draw their text black
               whatever WM_CTLCOLORSTATIC says; classic ones use the DC colours */
            dk_theme( h, L"", L"" );
      }
   }
   else if( lstrcmpiW( cls, L"Edit" ) == 0 )
   {  /* multi-line: the Explorer theme also darkens its scroll bars */
      dk_theme( h, ( style & ES_MULTILINE ) ? L"DarkMode_Explorer" : L"DarkMode_CFD", NULL );
   }
   else if( lstrcmpiW( cls, L"ComboBox" ) == 0 )
   {
      dk_theme( h, L"DarkMode_CFD", NULL );
   }
   else if
      (
         lstrcmpiW( cls, L"ListBox" ) == 0
      || lstrcmpiW( cls, L"ScrollBar" ) == 0
      || lstrcmpiW( cls, UPDOWN_CLASSW ) == 0
      || lstrcmpiW( cls, L"ComboLBox" ) == 0
      )
   {
      dk_theme( h, L"DarkMode_Explorer", NULL );
   }
   else if( lstrcmpiW( cls, WC_LISTVIEWW ) == 0 )
   {
      HWND  hHdr;

      dk_theme( h, L"DarkMode_Explorer", NULL );
      ListView_SetBkColor( h, DK_INPUT );
      ListView_SetTextBkColor( h, DK_INPUT );
      ListView_SetTextColor( h, DK_TEXT );

      /* header may already exist at listview WM_CREATE */
      hHdr = ListView_GetHeader( h );
      if( hHdr )
      {
         dk_theme( hHdr, L"", L"" );   /* avoid theme overpaint (esp. Win11) */
         SetWindowSubclass( hHdr, dk_HeaderProc, DK_HEADER_ID, 0 );
         InvalidateRect( hHdr, NULL, FALSE );
      }
   }
   else if( lstrcmpiW( cls, WC_HEADERW ) == 0 )
   {
      /* header created as its own HWND (hook sees it separately) */
      if( !GetWindowSubclass( h, dk_HeaderProc, DK_HEADER_ID, NULL ) )
      {
         dk_theme( h, L"", L"" );
         SetWindowSubclass( h, dk_HeaderProc, DK_HEADER_ID, 0 );
      }
   }
   else if( lstrcmpiW( cls, WC_TREEVIEWW ) == 0 )
   {
      dk_theme( h, L"DarkMode_Explorer", NULL );
      SendMessageW( h, TVM_SETBKCOLOR, 0, ( LPARAM ) DK_INPUT );
      SendMessageW( h, TVM_SETTEXTCOLOR, 0, ( LPARAM ) DK_TEXT );
   }
   else if( lstrcmpiW( cls, WC_TABCONTROLW ) == 0 )
   {
      /* Modern TabView look with dark palette (implemented in c_moderntab.c) */
      HMG_TabApplyModern( h, DK_STRIP, DK_BG, DK_GRAY, DK_TEXT );
   }
   else if( _wcsnicmp( cls, L"RichEdit", 8 ) == 0 )
   {
      CHARFORMAT2W   cf;
      SendMessageW( h, EM_SETBKGNDCOLOR, 0, ( LPARAM ) DK_INPUT );
      memset( &cf, 0, sizeof( cf ) );
      cf.cbSize = sizeof( cf );
      cf.dwMask = CFM_COLOR;
      cf.crTextColor = DK_TEXT;
      SendMessageW( h, EM_SETCHARFORMAT, SCF_ALL, ( LPARAM ) & cf );
      dk_theme( h, L"DarkMode_Explorer", NULL );
   }
}

static LRESULT CALLBACK dk_RetProc( int nCode, WPARAM wParam, LPARAM lParam )
{
   if( nCode == HC_ACTION && s_bDark )
   {
      const CWPRETSTRUCT   *p = ( const CWPRETSTRUCT * ) lParam;
      if( p->message == WM_CREATE && p->lResult != -1 )
      {
         dk_style( p->hwnd );
      }
   }

   return CallNextHookEx( s_hHook, nCode, wParam, lParam );
}

/* ------------------------------------------------------------------------ */
/* Harbour API                                                              */
/* ------------------------------------------------------------------------ */

/* HMG_DARK_SYSTEMISDARK() -> lDark   Windows' "app mode" setting (Settings > Colours) */
HB_FUNC( HMG_DARK_SYSTEMISDARK )
{
   HKEY  hKey;
   DWORD val = 1, cb = sizeof( val ), type = 0;
   if( RegOpenKeyExW( HKEY_CURRENT_USER, L"Software\\Microsoft\\Windows\\CurrentVersion\\Themes\\Personalize", 0, KEY_READ, &hKey ) == ERROR_SUCCESS )
   {
      if( RegQueryValueExW( hKey, L"AppsUseLightTheme", NULL, &type, ( LPBYTE ) & val, &cb ) != ERROR_SUCCESS || type != REG_DWORD )
      {
         val = 1;
      }

      RegCloseKey( hKey );
   }

   hmg_ret_L( val == 0 );
}

/* HMG_DARK_ENABLE() -> lOn   switch dark mode on for this (the GUI) thread */
HB_FUNC( HMG_DARK_ENABLE )
{
   HMODULE                 hUx, hDwm;
   PFN_SETPREFERREDAPPMODE pMode = NULL;
   PFN_FLUSHMENUTHEMES     pFlush = NULL;
   PFN_RTLGETVERSION       pGet;
   OSVERSIONINFOW          ov;

   if( s_bDark )
   {
      hb_retl( HB_TRUE );
      return;
   }

   hUx = dk_LoadSystemLibrary( TEXT( "uxtheme.dll" ) );
   hDwm = dk_LoadSystemLibrary( TEXT( "dwmapi.dll" ) );

   if( hUx )
   {
      s_pSetTheme = ( PFN_SETWINDOWTHEME ) wapi_GetProcAddress( hUx, "SetWindowTheme" );

      /* undocumented, used by Explorer and Notepad: only from 1903 (build 18362),
         where ordinal 135 is SetPreferredAppMode. RtlGetVersion is not shimmed. */
      memset( &ov, 0, sizeof( ov ) );
      ov.dwOSVersionInfoSize = sizeof( ov );
      pGet = ( PFN_RTLGETVERSION ) wapi_GetProcAddress( GetModuleHandleW( L"ntdll.dll" ), "RtlGetVersion" );
      if( pGet != NULL )
      {
         pGet( &ov );
      }

      if( ov.dwMajorVersion >= 10 && ov.dwBuildNumber >= 18362 )
      {
         pMode = ( PFN_SETPREFERREDAPPMODE ) wapi_GetProcAddress( hUx, MAKEINTRESOURCEA( 135 ) );
         pFlush = ( PFN_FLUSHMENUTHEMES ) wapi_GetProcAddress( hUx, MAKEINTRESOURCEA( 136 ) );
         s_pAllowWnd = ( PFN_ALLOWDARKFORWINDOW ) wapi_GetProcAddress( hUx, MAKEINTRESOURCEA( 133 ) );
      }
   }

   if( hDwm )
   {
      s_pDwmAttr = ( PFN_DWMSETATTR ) wapi_GetProcAddress( hDwm, "DwmSetWindowAttribute" );
   }

   /* Allocate every required resource before installing the hook or changing
      the process-wide preferred application mode. */
   s_brBg = CreateSolidBrush( DK_BG );
   s_brInput = CreateSolidBrush( DK_INPUT );
   if( s_brBg == NULL || s_brInput == NULL )
   {
      if( s_brBg != NULL )
      {
         DeleteObject( s_brBg );
         s_brBg = NULL;
      }

      if( s_brInput != NULL )
      {
         DeleteObject( s_brInput );
         s_brInput = NULL;
      }

      s_pAllowWnd = NULL;
      s_pSetTheme = NULL;
      s_pDwmAttr = NULL;
      hb_retl( HB_FALSE );
      return;
   }

   s_hHook = SetWindowsHookEx( WH_CALLWNDPROCRET, dk_RetProc, NULL, GetCurrentThreadId() );
   if( s_hHook == NULL )
   {
      DeleteObject( s_brBg );
      DeleteObject( s_brInput );
      s_brBg = NULL;
      s_brInput = NULL;
      s_pAllowWnd = NULL;
      s_pSetTheme = NULL;
      s_pDwmAttr = NULL;
      hb_retl( HB_FALSE );
      return;
   }

   /* The hook and brushes are now ready; only now change the process mode. */
   s_bDark = TRUE;
   if( pMode != NULL )
   {
      pMode( 2 /* ForceDark */ );
   }

   if( pFlush != NULL )
   {
      pFlush();
   }

   hb_retl( HB_TRUE );
}

/* HMG_DARK_ISON() -> lOn */
HB_FUNC( HMG_DARK_ISON )
{
   hb_retl( s_bDark );
}

#ifdef _DEBUG

/* HMG_DARK_TITLEISDARK( hWnd ) -> lDark */
HB_FUNC( HMG_DARK_TITLEISDARK )
{
   BOOL  on = FALSE;
   typedef HRESULT ( WINAPI *PFN_DWMGETATTR ) ( HWND, DWORD, PVOID, DWORD );

   HMODULE        hDwm = GetModuleHandleW( L"dwmapi.dll" );
   PFN_DWMGETATTR pGet = hDwm ? ( PFN_DWMGETATTR ) wapi_GetProcAddress( hDwm, "DwmGetWindowAttribute" ) : NULL;
   HWND           h = ( HWND ) ( HB_PTRUINT ) hb_parnll( 1 );

   if( pGet && IsWindow( h ) )
   {
      if( FAILED( pGet( h, 20 /* DWMWA_USE_IMMERSIVE_DARK_MODE */, &on, sizeof( on ) ) ) )
      {
         on = FALSE;
         if( FAILED( pGet( h, 19, &on, sizeof( on ) ) ) )
         {
            on = FALSE;
         }
      }
   }

   hb_retl( on );
}

/*
 * HMG_DARK_APPLYTITLE( hWnd ) -> lOk
 * Call from form ON INIT so DWM sees a realized frame (WM_CREATE can be early).
 */
HB_FUNC( HMG_DARK_APPLYTITLE )
{
   HWND  h = ( HWND ) ( HB_PTRUINT ) hb_parnll( 1 );
   if( !s_bDark || !IsWindow( h ) )
   {
      hb_retl( FALSE );
      return;
   }

   hb_retl( dk_titleBar( h ) );
}

/* HMG_DARK_LISTVIEWBK( hWnd ) -> nColor */
HB_FUNC( HMG_DARK_LISTVIEWBK )
{
   hmg_ret_NINT( ListView_GetBkColor( ( HWND ) ( HB_PTRUINT ) hb_parnll( 1 ) ) );
}

/* HMG_DARK_PIXEL( hWnd, x, y ) -> nColor
   Colour at client point x,y as the window renders itself (PrintWindow); -1 on failure. */
HB_FUNC( HMG_DARK_PIXEL )
{
   HWND     h = ( HWND ) ( HB_PTRUINT ) hb_parnll( 1 );
   RECT     rc;
   HDC      hdc, hMem;
   HBITMAP  hBmp, hOld;
   COLORREF c = ( COLORREF ) - 1;

   if( !IsWindow( h ) || !GetClientRect( h, &rc ) || rc.right <= 0 || rc.bottom <= 0 )
   {
      hb_retnl( -1 );
      return;
   }

   hdc = GetDC( h );
   hMem = CreateCompatibleDC( hdc );
   hBmp = CreateCompatibleBitmap( hdc, rc.right, rc.bottom );
   hOld = ( HBITMAP ) SelectObject( hMem, hBmp );
   if( PrintWindow( h, hMem, PW_CLIENTONLY | 2 /* PW_RENDERFULLCONTENT */ ) )
   {
      c = GetPixel( hMem, hb_parni( 2 ), hb_parni( 3 ) );
   }

   SelectObject( hMem, hOld );
   DeleteObject( hBmp );
   DeleteDC( hMem );
   ReleaseDC( h, hdc );
   if( c != CLR_INVALID )
   {
      hmg_ret_COLORREF( c );
   }
   else
   {
      hb_retnl( -1 );
   }
}

/* HMG_DARK_REALSYSCOLOR( nIndex ) -> nColor the Windows colour, bypassing the dark palette */
HB_FUNC( HMG_DARK_REALSYSCOLOR )
{
   hmg_ret_DWORD( GetSysColor( hb_parni( 1 ) ) );
}
#endif
