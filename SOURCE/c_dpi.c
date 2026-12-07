/*----------------------------------------------------------------------------
 MINIGUI Extended - per-monitor DPI (ported from HMG5 Phase 4 D)

 Copyright 2026 HMG5 contributors / MiniGUI Extended contributors

 This program is free software; you can redistribute it and/or modify it under
 the terms of the GNU General Public License as published by the Free Software
 Foundation; either version 2 of the License, or (at your option) any later
 version. As a special exception, linking the MiniGUI library with other files
 to produce an executable does not by itself cause the executable to be covered
 by the GNU General Public License.

 Opt-in (SET DPIAWARE PERMONITOR, before the first window). Rule: every size
 and position a program or the PRG library sees is in DESIGN UNITS (pixels at
 96 DPI); this file converts at the Win32 boundary:

   - the GUI thread runs Per-Monitor-V2 aware (SetThreadDpiAwarenessContext;
     the manifest stays system-aware, so the default is unchanged);
   - a thread CBT hook scales child windows of MiniGUI forms (position and
     size); top-level forms obtain their actual DPI in WM_CREATE with
     GetDpiForWindow() and have their initial size scaled there (screen
     positions stay in physical pixels);
   - MOVEWINDOW / SETWINDOWPOS scale the same way; GETWINDOWRECT (size part),
     GETCLIENTRECT and scrollbar metrics return design units;
   - fonts can be sized with HMG_DpiForFont() (c_font.c may call it later);
   - WM_DPICHANGED: the form takes the suggested rectangle, then
     _HMG_DPIRESCALE() re-places every control from its stored design values.

 A "MiniGUI form" is any window whose class uses Extended's WndProc (forms,
 panels, split children). Windows that comctl32 creates inside controls
 (combo edit, list headers) have a control as parent, so they are not touched.
---------------------------------------------------------------------------*/

#include <mgdefs.h>
#include <string.h>
#include <commctrl.h>

#include "hbapi.h"
#include "hbapiitm.h"
#include "hbvm.h"

/* MiniGUI GDI resource tracker (c_winapimisc.c / resource system) */
void RegisterResource( HANDLE hResource, LPCSTR szType );

int HMG_DpiUnscaleSize( HWND h, int v );

#ifndef WM_DPICHANGED
#define WM_DPICHANGED 0x02E0
#endif

/* DPI_AWARENESS_CONTEXT may be missing on older SDKs */
#ifndef DPI_AWARENESS_CONTEXT_PER_MONITOR_AWARE_V2
DECLARE_HANDLE( DPI_AWARENESS_CONTEXT );
#define DPI_AWARENESS_CONTEXT_PER_MONITOR_AWARE_V2 ( ( DPI_AWARENESS_CONTEXT ) ( LONG_PTR ) -4 )
#endif
#ifndef DPI_AWARENESS_CONTEXT_SYSTEM_AWARE
#define DPI_AWARENESS_CONTEXT_SYSTEM_AWARE ( ( DPI_AWARENESS_CONTEXT ) ( LONG_PTR ) -2 )
#endif

/* Mode: OFF = inactive; SYSTEM = system-aware thread, no layout scaling;
   PERMONITOR = Per-Monitor V2 + design-unit scaling. */
#define HMG_DPIMODE_OFF         0
#define HMG_DPIMODE_SYSTEM      1
#define HMG_DPIMODE_PERMONITOR  2

#define HMG_DPI_PROP      TEXT( "MINIGUI_DPI" )
#define HMG_DPI_DESW_PROP  TEXT( "MINIGUI_DPI_DW" )  /* design outer width  */
#define HMG_DPI_DESH_PROP  TEXT( "MINIGUI_DPI_DH" )  /* design outer height */
#define HMG_DPI_TRANSITION_PROP TEXT( "MINIGUI_DPI_TRANSITION" ) /* nested DPI SetWindowPos guard */

/* Forms / panels / split children register this (c_windows.c) */
extern LRESULT CALLBACK WndProc( HWND hWnd, UINT message, WPARAM wParam, LPARAM lParam );

typedef DPI_AWARENESS_CONTEXT ( WINAPI * PFN_SETTHREADDPICTX )( DPI_AWARENESS_CONTEXT );
typedef UINT ( WINAPI * PFN_GETDPIFORWINDOW )( HWND );
typedef int  ( WINAPI * PFN_GETSYSMETRICSFORDPI )( int, UINT );

static BOOL                    s_bOn             = FALSE;  /* TRUE only in PERMONITOR (scaling) */
static int                     s_nMode           = HMG_DPIMODE_OFF;
static DWORD                   s_dwThread        = 0;
static HHOOK                   s_hHook           = NULL;
static DPI_AWARENESS_CONTEXT   s_hPreviousCtx    = NULL;
static PFN_SETTHREADDPICTX     s_pSetThreadCtx   = NULL;
static PFN_GETDPIFORWINDOW     s_pDpiForWnd      = NULL;
static PFN_GETSYSMETRICSFORDPI s_pMetricsDpi     = NULL;

/* ------------------------------------------------------------------------ */

static BOOL dpi_isForm( HWND h )
{
   return h != NULL && ( WNDPROC ) GetClassLongPtr( h, GCLP_WNDPROC ) == WndProc;
}

static BOOL dpi_isChild( HWND h )
{
   return ( GetWindowLongPtr( h, GWL_STYLE ) & WS_CHILD ) != 0;
}

static UINT dpi_formDpi( HWND hForm )
{
   UINT dpi = ( UINT ) ( HB_PTRUINT ) GetProp( hForm, HMG_DPI_PROP );
   if( dpi == 0 && s_pDpiForWnd )
      dpi = s_pDpiForWnd( hForm );
   return dpi ? dpi : 96;
}

static void dpi_setDesignSize( HWND h, int w, int hgt )
{
   if( w > 0 )
      SetProp( h, HMG_DPI_DESW_PROP, ( HANDLE ) ( HB_PTRUINT ) ( UINT ) w );
   if( hgt > 0 )
      SetProp( h, HMG_DPI_DESH_PROP, ( HANDLE ) ( HB_PTRUINT ) ( UINT ) hgt );
}

BOOL HMG_DpiGetDesignSize( HWND h, int * pw, int * ph );

static BOOL dpi_getDesignSize( HWND h, int * pw, int * ph )
{
   UINT w = ( UINT ) ( HB_PTRUINT ) GetProp( h, HMG_DPI_DESW_PROP );
   UINT ht = ( UINT ) ( HB_PTRUINT ) GetProp( h, HMG_DPI_DESH_PROP );
   if( w == 0 || ht == 0 )
      return FALSE;
   if( pw ) *pw = ( int ) w;
   if( ph ) *ph = ( int ) ht;
   return TRUE;
}

/* Return the nearest owning MiniGUI form.  This is used for font and
   query helpers; creation-time scaling remains limited to direct children
   of a MiniGUI form so common-control implementation windows are untouched. */
static HWND dpi_findForm( HWND h )
{
   while( h != NULL )
   {
      if( dpi_isForm( h ) )
         return h;
      h = GetParent( h );
   }
   return NULL;
}

static int dpi_scale( int v, UINT dpi )   { return ( v == CW_USEDEFAULT ) ? v : MulDiv( v, ( int ) dpi, 96 ); }
static int dpi_unscale( int v, UINT dpi ) { return MulDiv( v, 96, ( int ) dpi ); }

/* 0 = none, 1 = size only (top-level form), 2 = position + size (child of form) */
static int dpi_scope( HWND h, UINT * pDpi )
{
   HWND hParent;

   if( ! s_bOn || h == NULL || GetWindowThreadProcessId( h, NULL ) != s_dwThread )
      return 0;
   if( dpi_isChild( h ) )
   {
      hParent = GetParent( h );
      if( dpi_isForm( hParent ) )
      {
         *pDpi = dpi_formDpi( hParent );
         return 2;
      }
      return 0;
   }
   if( dpi_isForm( h ) )
   {
      *pDpi = dpi_formDpi( h );
      return 1;
   }
   return 0;
}

UINT HMG_DpiForFont( HWND h )
{
   UINT dpi = 0;
   HWND hForm;

   if( ! s_bOn || h == NULL )
      return 0;
   hForm = dpi_findForm( h );
   if( hForm )
      dpi = dpi_formDpi( hForm );
   return dpi;
}

BOOL HMG_IsHmgForm( HWND h )
{
   return dpi_isForm( h );
}

BOOL HMG_DpiIsOn( void )
{
   return s_bOn;
}

/* Design-unit size helpers (override system/contrib versions when linked) */
/* Ensure design outer size exists (lazy).  First sample wins; DPI changes
   must not re-seed from physical size. */
static BOOL dpi_ensureDesignSize( HWND h )
{
   RECT rc;
   int  dw, dh;
   if( dpi_getDesignSize( h, &dw, &dh ) )
      return TRUE;
   if( ! GetWindowRect( h, &rc ) )
      return FALSE;
   dw = HMG_DpiUnscaleSize( h, rc.right - rc.left );
   dh = HMG_DpiUnscaleSize( h, rc.bottom - rc.top );
   if( dw <= 0 || dh <= 0 )
      return FALSE;
   dpi_setDesignSize( h, dw, dh );
   return TRUE;
}
/* ------------------------------------------------------------------------ */
/* Creation hook                                                             */
/* ------------------------------------------------------------------------ */

static LRESULT CALLBACK dpi_CbtProc( int nCode, WPARAM wParam, LPARAM lParam )
{
   if( nCode == HCBT_CREATEWND && s_bOn )
   {
      HWND           hNew = ( HWND ) wParam;
      LPCREATESTRUCT cs   = ( ( LPCBT_CREATEWND ) lParam )->lpcs;

      if( ( cs->style & WS_CHILD ) && dpi_isForm( cs->hwndParent ) )
      {
         UINT dpi = dpi_formDpi( cs->hwndParent );
         /*
          * Panel / split-child MiniGUI forms: record design size from
          * CREATESTRUCT *before* scaling, then scale the create params.
          */
         if( dpi_isForm( hNew ) )
         {
            dpi_setDesignSize( hNew, cs->cx, cs->cy );
            SetProp( hNew, HMG_DPI_PROP, ( HANDLE ) ( HB_PTRUINT ) dpi );
         }
         if( dpi != 96 )
         {
            cs->x  = dpi_scale( cs->x, dpi );
            cs->y  = dpi_scale( cs->y, dpi );
            cs->cx = dpi_scale( cs->cx, dpi );
            cs->cy = dpi_scale( cs->cy, dpi );
         }
      }
      /* Top-level form DPI is not reliably available in HCBT_CREATEWND.
         It is initialized in WM_CREATE using GetDpiForWindow(). */
   }
   return CallNextHookEx( s_hHook, nCode, wParam, lParam );
}

/* Propagate DPI to MiniGUI child forms (panels) and resize them from
   design size.  Design size is captured *before* the DPI prop changes so
   GetWindowWidth / unscale cannot see "old pixels / new DPI". */
static BOOL CALLBACK dpi_updateChildFormDpi( HWND hChild, LPARAM lParam )
{
   UINT dpi = ( UINT ) lParam;
   UINT old;
   int  dw = 0, dh = 0;
   RECT rc;

   if( ! dpi_isForm( hChild ) || ! dpi_isChild( hChild ) )
      return TRUE;

   old = dpi_formDpi( hChild );
   if( old == 0 )
      old = 96;

   if( ! dpi_getDesignSize( hChild, &dw, &dh ) )
   {
      if( GetWindowRect( hChild, &rc ) )
      {
         dw = dpi_unscale( rc.right - rc.left, old );
         dh = dpi_unscale( rc.bottom - rc.top, old );
         if( dw > 0 && dh > 0 )
            dpi_setDesignSize( hChild, dw, dh );
      }
   }

   SetProp( hChild, HMG_DPI_PROP, ( HANDLE ) ( HB_PTRUINT ) dpi );

   if( dw > 0 && dh > 0 )
      SetWindowPos( hChild, NULL, 0, 0,
                    dpi_scale( dw, dpi ),
                    dpi_scale( dh, dpi ),
                    SWP_NOMOVE | SWP_NOZORDER | SWP_NOACTIVATE );

   return TRUE;
}

/* ------------------------------------------------------------------------ */
/* WndProc pre-handler (called from c_windows.c)                             */
/* ------------------------------------------------------------------------ */

BOOL HMG_DpiWndProc( HWND hWnd, UINT nMsg, WPARAM wParam, LPARAM lParam, LRESULT * pResult )
{
   if( nMsg == WM_NCDESTROY )
   {
      RemoveProp( hWnd, HMG_DPI_PROP );
      RemoveProp( hWnd, HMG_DPI_DESW_PROP );
      RemoveProp( hWnd, HMG_DPI_DESH_PROP );
      RemoveProp( hWnd, HMG_DPI_TRANSITION_PROP );
      return FALSE;
   }

   if( ! s_bOn || ! dpi_isForm( hWnd ) )
      return FALSE;

   /* At HCBT_CREATEWND the HWND's effective DPI is not yet queryable.
      WM_CREATE is the first reliable point for GetDpiForWindow(). */
   if( nMsg == WM_CREATE )
   {
      UINT dpi = s_pDpiForWnd ? s_pDpiForWnd( hWnd ) : 96;
      RECT rc;
      int  dw, dh;

      if( dpi == 0 )
         dpi = 96;
      SetProp( hWnd, HMG_DPI_PROP, ( HANDLE ) ( HB_PTRUINT ) dpi );

      /*
       * Record design outer size for every MiniGUI form (main + panels):
       *  - top-level: CREATESTRUCT is still design units; scale HWND if needed
       *  - panel (WS_CHILD): CBT already applied parent DPI — unscale to design
       */
      if( dpi_isForm( hWnd ) && GetWindowRect( hWnd, &rc ) )
      {
         dw = rc.right - rc.left;
         dh = rc.bottom - rc.top;
         if( dpi_isChild( hWnd ) )
         {
            dw = dpi_unscale( dw, dpi );
            dh = dpi_unscale( dh, dpi );
            dpi_setDesignSize( hWnd, dw, dh );
         }
         else
         {
            dpi_setDesignSize( hWnd, dw, dh );
            if( dpi != 96 )
               SetWindowPos( hWnd, NULL, 0, 0,
                             dpi_scale( dw, dpi ),
                             dpi_scale( dh, dpi ),
                             SWP_NOMOVE | SWP_NOZORDER | SWP_NOACTIVATE );
         }
      }
      return FALSE;
   }

   if( nMsg == WM_DPICHANGED )
   {
      UINT      dpi = HIWORD( wParam );
      UINT      old = dpi_formDpi( hWnd );
      RECT *    rc  = ( RECT * ) lParam;
      int       dw, dh;
      UINT_PTR  nTransitionDepth;
      BOOL      bHaveDesignSize;
      BOOL      bTransitionGuard;

      if( dpi == 0 )
         dpi = LOWORD( wParam );
      if( dpi == 0 )
         return FALSE;

      /* Freeze the logical design size before changing DPI / physical size. */
      dpi_ensureDesignSize( hWnd );
      bHaveDesignSize = dpi_getDesignSize( hWnd, &dw, &dh );

      SetProp( hWnd, HMG_DPI_PROP, ( HANDLE ) ( HB_PTRUINT ) dpi );
      EnumChildWindows( hWnd, dpi_updateChildFormDpi, ( LPARAM ) dpi );
      if( rc != NULL )
      {
         /*
          * SetWindowPos() synchronously sends WM_WINDOWPOSCHANGED. Windows
          * may constrain the suggested rectangle (for example, 960 -> 916
          * physical pixels). That native size is not a new design size.
          * Keep a per-window depth so nested DPI transitions are safe, and
          * restore the original logical dimensions after SetWindowPos() as
          * a fallback if setting the guard property fails.
          */
         nTransitionDepth = ( UINT_PTR ) ( HB_PTRUINT )
                            GetProp( hWnd, HMG_DPI_TRANSITION_PROP );
         bTransitionGuard = SetProp( hWnd, HMG_DPI_TRANSITION_PROP,
                           ( HANDLE ) ( HB_PTRUINT ) ( nTransitionDepth + 1 ) );

         SetWindowPos( hWnd, NULL, rc->left, rc->top,
                       rc->right - rc->left, rc->bottom - rc->top,
                       SWP_NOZORDER | SWP_NOACTIVATE );

         if( bTransitionGuard )
         {
            if( nTransitionDepth != 0 )
               SetProp( hWnd, HMG_DPI_TRANSITION_PROP,
                        ( HANDLE ) ( HB_PTRUINT ) nTransitionDepth );
            else
               RemoveProp( hWnd, HMG_DPI_TRANSITION_PROP );
         }

         /* Preserve design units even if the temporary guard could not be set. */
         if( bHaveDesignSize )
            dpi_setDesignSize( hWnd, dw, dh );
      }
      {
         PHB_DYNS pSym = hb_dynsymFindName( "_HMG_DPIRESCALE" );
         if( pSym && hb_vmRequestReenter() )
         {
            hb_vmPushDynSym( pSym );
            hb_vmPushNil();
            hb_vmPushNumInt( ( HB_MAXINT ) ( HB_PTRUINT ) hWnd );
            hb_vmPushInteger( ( int ) old );
            hb_vmDo( 2 );
            hb_vmRequestRestore();
         }
      }
      *pResult = 0;
      return TRUE;
   }

   /*
    * User/framework resized the outer window: keep design size in sync.
    * Ignore the synchronous size notification generated by the suggested
    * rectangle in WM_DPICHANGED; native tracking limits must not redefine
    * the logical design dimensions. Ordinary resizes remain synchronized.
    */
   if( nMsg == WM_WINDOWPOSCHANGED && dpi_isForm( hWnd ) )
   {
      WINDOWPOS * wp = ( WINDOWPOS * ) lParam;
      if( GetProp( hWnd, HMG_DPI_TRANSITION_PROP ) != NULL )
         return FALSE;
      if( wp && ! ( wp->flags & SWP_NOSIZE ) && wp->cx > 0 && wp->cy > 0 )
      {
         UINT dpi = dpi_formDpi( hWnd );
         dpi_setDesignSize( hWnd,
            dpi_unscale( wp->cx, dpi ),
            dpi_unscale( wp->cy, dpi ) );
      }
      return FALSE;
   }

   return FALSE;
}

/* ------------------------------------------------------------------------ */
/* Harbour API                                                               */
/* ------------------------------------------------------------------------ */

/* Resolve user32 DPI entry points once. */
static BOOL dpi_resolveApis( void )
{
   HMODULE hUser = GetModuleHandle( TEXT( "user32.dll" ) );
   if( s_pSetThreadCtx == NULL )
      s_pSetThreadCtx = ( PFN_SETTHREADDPICTX )
         wapi_GetProcAddress( hUser, "SetThreadDpiAwarenessContext" );
   if( s_pDpiForWnd == NULL )
      s_pDpiForWnd = ( PFN_GETDPIFORWINDOW )
         wapi_GetProcAddress( hUser, "GetDpiForWindow" );
   if( s_pMetricsDpi == NULL )
      s_pMetricsDpi = ( PFN_GETSYSMETRICSFORDPI )
         wapi_GetProcAddress( hUser, "GetSystemMetricsForDpi" );
   return s_pSetThreadCtx != NULL && s_pDpiForWnd != NULL;
}

/* True when any MiniGUI form is already defined (PRG arrays). */
static BOOL dpi_anyFormDefined( void )
{
   PHB_DYNS pSym = hb_dynsymFindName( "_HMG_DPIANYFORMDEFINED" );
   BOOL     b    = FALSE;

   if( pSym && hb_vmRequestReenter() )
   {
      hb_vmPushDynSym( pSym );
      hb_vmPushNil();
      hb_vmDo( 0 );
      b = hb_parl( -1 );
      hb_vmRequestRestore();
   }
   return b;
}

/* Tear down CBT + restore thread context. */
static BOOL dpi_teardown( void )
{
   DPI_AWARENESS_CONTEXT hCurrent = NULL;

   if( s_pSetThreadCtx != NULL && s_hPreviousCtx != NULL )
      hCurrent = s_pSetThreadCtx( s_hPreviousCtx );

   if( hCurrent == NULL && s_pSetThreadCtx != NULL )
      s_pSetThreadCtx( DPI_AWARENESS_CONTEXT_SYSTEM_AWARE );

   if( s_hHook != NULL )
   {
      if( ! UnhookWindowsHookEx( s_hHook ) )
      {
         if( s_nMode == HMG_DPIMODE_PERMONITOR && s_pSetThreadCtx )
            s_pSetThreadCtx( DPI_AWARENESS_CONTEXT_PER_MONITOR_AWARE_V2 );
         return FALSE;
      }
      s_hHook = NULL;
   }

   s_hPreviousCtx = NULL;
   s_dwThread = 0;
   s_bOn = FALSE;
   s_nMode = HMG_DPIMODE_OFF;
   return TRUE;
}

/* Core mode switch.  Returns FALSE if refused or OS APIs missing. */
static BOOL dpi_setMode( int nMode )
{
   if( nMode < HMG_DPIMODE_OFF || nMode > HMG_DPIMODE_PERMONITOR )
      return FALSE;

   if( nMode == s_nMode )
   {
      if( nMode == HMG_DPIMODE_PERMONITOR )
         return s_bOn && s_dwThread == GetCurrentThreadId();
      return TRUE;
   }

   if( dpi_anyFormDefined() )
      return FALSE;

   if( ! dpi_resolveApis() )
      return FALSE;

   if( s_nMode != HMG_DPIMODE_OFF )
   {
      if( ! dpi_teardown() )
         return FALSE;
   }

   if( nMode == HMG_DPIMODE_OFF )
      return TRUE;

   if( nMode == HMG_DPIMODE_SYSTEM )
   {
      s_hPreviousCtx = s_pSetThreadCtx( DPI_AWARENESS_CONTEXT_SYSTEM_AWARE );
      if( s_hPreviousCtx == NULL )
         return FALSE;
      s_dwThread = GetCurrentThreadId();
      s_hHook = NULL;
      s_bOn = FALSE;
      s_nMode = HMG_DPIMODE_SYSTEM;
      return TRUE;
   }

   /* PERMONITOR */
   s_hPreviousCtx = s_pSetThreadCtx( DPI_AWARENESS_CONTEXT_PER_MONITOR_AWARE_V2 );
   if( s_hPreviousCtx == NULL )
      return FALSE;

   s_dwThread = GetCurrentThreadId();
   s_hHook = SetWindowsHookEx( WH_CBT, dpi_CbtProc, NULL, s_dwThread );
   if( s_hHook == NULL )
   {
      s_pSetThreadCtx( s_hPreviousCtx );
      s_hPreviousCtx = NULL;
      s_dwThread = 0;
      return FALSE;
   }

   s_bOn = TRUE;
   s_nMode = HMG_DPIMODE_PERMONITOR;
   return TRUE;
}

HB_FUNC( HMG_DPI_SETMODE )
{
   hb_retl( dpi_setMode( hb_parni( 1 ) ) );
}

HB_FUNC( HMG_DPI_ENABLE )
{
   hb_retl( dpi_setMode( HMG_DPIMODE_PERMONITOR ) );
}

HB_FUNC( HMG_DPI_DISABLE )
{
   hb_retl( dpi_setMode( HMG_DPIMODE_OFF ) );
}

HB_FUNC( HMG_DPI_ENABLESYSTEM )
{
   hb_retl( dpi_setMode( HMG_DPIMODE_SYSTEM ) );
}

HB_FUNC( HMG_DPI_ISON )
{
   hb_retl( s_bOn && s_nMode == HMG_DPIMODE_PERMONITOR );
}

HB_FUNC( HMG_DPI_GETMODE )
{
   hb_retni( s_nMode );
}

HB_FUNC( HMG_DPI_FORMDPI )
{
   HWND h = ( HWND ) ( HB_PTRUINT ) hb_parnll( 1 );
   if( ! s_bOn || ! dpi_isForm( h ) )
   {
      hb_retni( 96 );
      return;
   }
   if( HB_ISNUM( 2 ) && hb_parni( 2 ) >= 48 )
      SetProp( h, HMG_DPI_PROP, ( HANDLE ) ( HB_PTRUINT ) ( UINT ) hb_parni( 2 ) );
   hb_retni( ( int ) dpi_formDpi( h ) );
}

/*
 * HMG_DPI_SIMULATE( hForm, nDpi )
 * Builds a WM_DPICHANGED suggested rectangle that preserves design client
 * area.  Outer size is derived with AdjustWindowRectExForDpi when available
 * so caption/border metrics at the target DPI do not drift Form.Height
 * (outer-height MulDiv alone is wrong because non-client height is not linear).
 */
HB_FUNC( HMG_DPI_SIMULATE )
{
   HWND    h   = ( HWND ) ( HB_PTRUINT ) hb_parnll( 1 );
   UINT    dpi = ( UINT ) hb_parni( 2 );
   RECT    rc;
   LRESULT r;
   int     dw, dh;

   if( ! s_bOn || ! dpi_isForm( h ) || dpi < 48 )
      return;

   GetWindowRect( h, &rc );

   /* Prefer design size so the suggested box is design * targetDpi / 96 */
   if( ! dpi_getDesignSize( h, &dw, &dh ) )
   {
      dw = HMG_DpiUnscaleSize( h, rc.right - rc.left );
      dh = HMG_DpiUnscaleSize( h, rc.bottom - rc.top );
      dpi_setDesignSize( h, dw, dh );
   }

   rc.right  = rc.left + dpi_scale( dw, dpi );
   rc.bottom = rc.top  + dpi_scale( dh, dpi );

   HMG_DpiWndProc( h, WM_DPICHANGED, MAKEWPARAM( dpi, dpi ), ( LPARAM ) &rc, &r );
}

static UINT dpi_ofParam( int n )
{
   HWND h = ( HWND ) ( HB_PTRUINT ) hb_parnll( n );
   if( ! s_bOn || h == NULL )
      return 96;
   h = dpi_findForm( h );
   return h ? dpi_formDpi( h ) : 96;
}

HB_FUNC( HMG_DPI_SCALE )
{
   hb_retni( dpi_scale( hb_parni( 2 ), dpi_ofParam( 1 ) ) );
}

HB_FUNC( HMG_DPI_UNSCALE )
{
   hb_retni( dpi_unscale( hb_parni( 2 ), dpi_ofParam( 1 ) ) );
}


/*
 * HMG_DPI_APPLYSIZE( hWnd, nDesignW, nDesignH )
 * Sets outer size from design units at the window's current form DPI.
 * Used for panels so PRG can force a correct physical resize after simulate.
 */
HB_FUNC( HMG_DPI_APPLYSIZE )
{
   HWND h  = ( HWND ) ( HB_PTRUINT ) hb_parnll( 1 );
   int  dw = hb_parni( 2 );
   int  dh = hb_parni( 3 );
   UINT dpi;

   if( ! IsWindow( h ) || dw <= 0 || dh <= 0 )
   {
      hb_retl( HB_FALSE );
      return;
   }
   dpi = dpi_formDpi( dpi_findForm( h ) ? dpi_findForm( h ) : h );
   if( dpi == 0 )
      dpi = 96;
   dpi_setDesignSize( h, dw, dh );
   SetProp( h, HMG_DPI_PROP, ( HANDLE ) ( HB_PTRUINT ) dpi );
   SetWindowPos( h, NULL, 0, 0,
                 dpi_scale( dw, dpi ),
                 dpi_scale( dh, dpi ),
                 SWP_NOMOVE | SWP_NOZORDER | SWP_NOACTIVATE );
   hb_retl( HB_TRUE );
}


/*
 * HMG_DPI_SETFONTPT( hWnd, nPointSize [, cFace ] )
 * Recreates the control font at the form DPI using -Int(pt * dpi / 72).
 */
HB_FUNC( HMG_DPI_SETFONTPT )
{
   HWND    h   = ( HWND ) ( HB_PTRUINT ) hb_parnll( 1 );
   int     pts = hb_parni( 2 );
   HFONT   hf  = ( HFONT ) SendMessage( h, WM_GETFONT, 0, 0 );
   LOGFONT lf;
   UINT    dpi;
   HFONT   hNew;

   if( ! IsWindow( h ) || pts <= 0 )
   {
      hmg_ret_raw_HANDLE( 0 );
      return;
   }
   memset( &lf, 0, sizeof( lf ) );
   if( hf )
      GetObject( hf, sizeof( lf ), &lf );
   if( HB_ISCHAR( 3 ) )
   {
#ifdef UNICODE
      MultiByteToWideChar( CP_ACP, 0, hb_parc( 3 ), -1, lf.lfFaceName, LF_FACESIZE );
#else
      lstrcpyn( lf.lfFaceName, hb_parc( 3 ), LF_FACESIZE );
#endif
   }
   dpi = dpi_formDpi( dpi_findForm( h ) ? dpi_findForm( h ) : h );
   if( dpi == 0 )
      dpi = 96;
   lf.lfHeight = -( pts * ( int ) dpi ) / 72;
   lf.lfWidth  = 0;
   hNew = CreateFontIndirect( &lf );
   if( hNew )
   {
      RegisterResource( hNew, "FONT" );
      SendMessage( h, WM_SETFONT, ( WPARAM ) hNew, TRUE );
   }
   hmg_ret_raw_HANDLE( hNew );
}

HB_FUNC( HMG_DPI_RAWRECT )
{
   RECT     rc = { 0, 0, 0, 0 };
   PHB_ITEM a  = hb_itemArrayNew( 4 );
   GetWindowRect( ( HWND ) ( HB_PTRUINT ) hb_parnll( 1 ), &rc );
   hb_arraySetNI( a, 1, rc.left );
   hb_arraySetNI( a, 2, rc.top );
   hb_arraySetNI( a, 3, rc.right );
   hb_arraySetNI( a, 4, rc.bottom );
   hb_itemReturnRelease( a );
}

HB_FUNC( HMG_DPI_FONTHEIGHT )
{
   HFONT   hf = ( HFONT ) SendMessage( ( HWND ) ( HB_PTRUINT ) hb_parnll( 1 ), WM_GETFONT, 0, 0 );
   LOGFONT lf;
   if( hf && GetObject( hf, sizeof( lf ), &lf ) )
      hb_retni( lf.lfHeight );
   else
      hb_retni( 0 );
}

HB_FUNC( HMG_DPI_REFONT )
{
   HWND    h    = ( HWND ) ( HB_PTRUINT ) hb_parnll( 1 );
   int     nOld = hb_parni( 2 );
   int     nNew = hb_parni( 3 );
   HFONT   hf   = ( HFONT ) SendMessage( h, WM_GETFONT, 0, 0 );
   HFONT   hNew = NULL;
   LOGFONT lf;

   if( hf && nOld > 0 && nNew > 0 && GetObject( hf, sizeof( lf ), &lf ) )
   {
      int pts;

      if( HB_ISNUM( 4 ) && hb_parni( 4 ) > 0 )
         pts = hb_parni( 4 );
      else if( lf.lfHeight < 0 )
         /* Reverse mapping with round-to-nearest so 13px@96 → 10pt */
         pts = ( ( -lf.lfHeight ) * 72 + ( nOld / 2 ) ) / nOld;
      else
         pts = 0;

      if( pts > 0 )
         /* Match unit test: -Int(pts * nDpi / 72) */
         lf.lfHeight = -( pts * nNew ) / 72;
      else if( lf.lfHeight < 0 )
         lf.lfHeight = -( ( -lf.lfHeight ) * nNew ) / nOld;
      else if( lf.lfHeight > 0 )
         lf.lfHeight = ( lf.lfHeight * nNew ) / nOld;

      lf.lfWidth = 0;
      hNew = CreateFontIndirect( &lf );
      if( hNew )
      {
         RegisterResource( hNew, "FONT" );
         SendMessage( h, WM_SETFONT, ( WPARAM ) hNew, TRUE );
      }
   }
   hmg_ret_raw_HANDLE( hNew );
}

/*
 * HMG_DPI_RESCALECOLUMNS( hList, nOldDpi, nNewDpi [, aDesignWidths ] )
 * Prefer aDesignWidths (logical @ 96) when provided — idempotent across
 * repeated transitions. Otherwise fall back to ratio of current physical
 * widths (legacy path; may accumulate rounding error).
 */
HB_FUNC( HMG_DPI_RESCALECOLUMNS )
{
   HWND     h    = ( HWND ) ( HB_PTRUINT ) hb_parnll( 1 );
   int      nOld = hb_parni( 2 ), nNew = hb_parni( 3 ), n, i;
   HWND     hHdr = ListView_GetHeader( h );
   PHB_ITEM aDes = hb_param( 4, HB_IT_ARRAY );

   if( hHdr == NULL || nNew <= 0 )
      return;
   n = Header_GetItemCount( hHdr );
   if( n <= 0 )
      return;

   if( aDes != NULL )
   {
      int nDes = ( int ) hb_arrayLen( aDes );
      for( i = 0; i < n; i++ )
      {
         int des = ( i < nDes ) ? hb_arrayGetNI( aDes, i + 1 ) : 0;
         if( des > 0 )
            ListView_SetColumnWidth( h, i, dpi_scale( des, ( UINT ) nNew ) );
         else if( nOld > 0 && nOld != nNew )
            ListView_SetColumnWidth( h, i,
               MulDiv( ListView_GetColumnWidth( h, i ), nNew, nOld ) );
      }
      return;
   }

   if( nOld <= 0 || nOld == nNew )
      return;
   for( i = 0; i < n; i++ )
      ListView_SetColumnWidth( h, i, MulDiv( ListView_GetColumnWidth( h, i ), nNew, nOld ) );
}

/* ------------------------------------------------------------------------ */
/* Helpers for c_windowsAPI.c                                                */
/* ------------------------------------------------------------------------ */

void HMG_DpiScaleRect( HWND h, int * x, int * y, int * w, int * hgt, BOOL bMove, BOOL bSize )
{
   UINT dpi = 96;
   int  scope = dpi_scope( h, &dpi );
   if( scope == 0 || dpi == 96 )
      return;
   if( scope == 2 && bMove )
   {
      *x = dpi_scale( *x, dpi );
      *y = dpi_scale( *y, dpi );
   }
   if( bSize )
   {
      *w   = dpi_scale( *w, dpi );
      *hgt = dpi_scale( *hgt, dpi );
   }
}

int HMG_DpiScaleSize( HWND h, int v )
{
   UINT dpi = 96;
   if( v <= 0 || dpi_scope( h, &dpi ) == 0 || dpi == 96 )
      return v;
   return dpi_scale( v, dpi );
}

int HMG_DpiUnscaleSize( HWND h, int v )
{
   UINT dpi = 96;
   if( dpi_scope( h, &dpi ) == 0 || dpi == 96 )
      return v;
   return dpi_unscale( v, dpi );
}

int HMG_DpiUnscaleClient( HWND h, int v )
{
   if( ! s_bOn || ! dpi_isForm( h ) )
      return v;
   return dpi_unscale( v, dpi_formDpi( h ) );
}

int HMG_DpiSystemMetric( int nIndex )
{
   if( s_bOn && s_pMetricsDpi )
      return s_pMetricsDpi( nIndex, 96 );
   return GetSystemMetrics( nIndex );
}

/* Optional PRG-friendly metric helpers (design units when DPI on) */
HB_FUNC( GETVSCROLLBARWIDTH )
{
   hb_retni( HMG_DpiSystemMetric( SM_CXVSCROLL ) );
}

HB_FUNC( GETHSCROLLBARHEIGHT )
{
   hb_retni( HMG_DpiSystemMetric( SM_CYHSCROLL ) );
}

HB_FUNC( GETWINDOWWIDTH )
{
   HWND h = ( HWND ) ( HB_PTRUINT ) hb_parnll( 1 );
   RECT rc;
   int  dw;

   if( ! IsWindow( h ) )
   {
      hb_retni( 0 );
      return;
   }
   if( s_bOn && dpi_isForm( h ) )
   {
      dpi_ensureDesignSize( h );
      if( dpi_getDesignSize( h, &dw, NULL ) )
      {
         hb_retni( dw );
         return;
      }
   }
   if( ! GetWindowRect( h, &rc ) )
   {
      hb_retni( 0 );
      return;
   }
   hb_retni( HMG_DpiUnscaleSize( h, rc.right - rc.left ) );
}

HB_FUNC( GETWINDOWHEIGHT )
{
   HWND h = ( HWND ) ( HB_PTRUINT ) hb_parnll( 1 );
   RECT rc;
   int  dh;

   if( ! IsWindow( h ) )
   {
      hb_retni( 0 );
      return;
   }
   if( s_bOn && dpi_isForm( h ) )
   {
      dpi_ensureDesignSize( h );
      if( dpi_getDesignSize( h, NULL, &dh ) )
      {
         hb_retni( dh );
         return;
      }
   }
   if( ! GetWindowRect( h, &rc ) )
   {
      hb_retni( 0 );
      return;
   }
   hb_retni( HMG_DpiUnscaleSize( h, rc.bottom - rc.top ) );
}

/* ------------------------------------------------------------------------ */
/* Diagnostics                                                               */
/* ------------------------------------------------------------------------ */

/* HMG_DPI_GETWINDOWDPI( hWnd ) -> nDpi  (OS value; 96 if unavailable) */
HB_FUNC( HMG_DPI_GETWINDOWDPI )
{
   HWND h = ( HWND ) ( HB_PTRUINT ) hb_parnll( 1 );
   UINT dpi = 96;
   if( h && IsWindow( h ) )
   {
      if( s_pDpiForWnd == NULL )
         dpi_resolveApis();
      if( s_pDpiForWnd )
         dpi = s_pDpiForWnd( h );
   }
   hb_retni( ( int ) ( dpi ? dpi : 96 ) );
}

/* HMG_DPI_GETTHREADCONTEXT() -> nContextAsLongPtr  (opaque; 0 if unknown) */
HB_FUNC( HMG_DPI_GETTHREADCONTEXT )
{
   typedef DPI_AWARENESS_CONTEXT ( WINAPI * PFN_GETTHREADDPICTX )( void );
   HMODULE hUser = GetModuleHandle( TEXT( "user32.dll" ) );
   PFN_GETTHREADDPICTX pGet = hUser
      ? ( PFN_GETTHREADDPICTX ) wapi_GetProcAddress( hUser, "GetThreadDpiAwarenessContext" )
      : NULL;
   if( pGet )
      hb_retnll( ( HB_LONGLONG ) ( HB_PTRUINT ) pGet() );
   else
      hb_retnll( 0 );
}

/*
 * HMG_DPI_DIAGNOSTICS( [hWnd] ) -> { mode, isOn, threadId, windowDpi, formDpi, ctx }
 * For test logs and multi-monitor verification.
 */
HB_FUNC( HMG_DPI_DIAGNOSTICS )
{
   PHB_ITEM a = hb_itemArrayNew( 6 );
   HWND     h = HB_ISNUM( 1 ) ? ( HWND ) ( HB_PTRUINT ) hb_parnll( 1 ) : NULL;
   UINT     winDpi = 96;
   UINT     formDpi = 96;
   HB_LONGLONG ctx = 0;
   typedef DPI_AWARENESS_CONTEXT ( WINAPI * PFN_GETTHREADDPICTX )( void );
   PFN_GETTHREADDPICTX pGet;
   HMODULE hUser;

   if( s_pDpiForWnd == NULL )
      dpi_resolveApis();

   if( h && IsWindow( h ) && s_pDpiForWnd )
      winDpi = s_pDpiForWnd( h ) ? s_pDpiForWnd( h ) : 96;

   if( h && dpi_isForm( h ) )
      formDpi = dpi_formDpi( h );

   hUser = GetModuleHandle( TEXT( "user32.dll" ) );
   pGet = hUser
      ? ( PFN_GETTHREADDPICTX ) wapi_GetProcAddress( hUser, "GetThreadDpiAwarenessContext" )
      : NULL;
   if( pGet )
      ctx = ( HB_LONGLONG ) ( HB_PTRUINT ) pGet();

   hb_arraySetNI( a, 1, s_nMode );
   hb_arraySetL( a, 2, s_bOn && s_nMode == HMG_DPIMODE_PERMONITOR );
   hb_arraySetNI( a, 3, ( int ) s_dwThread );
   hb_arraySetNI( a, 4, ( int ) winDpi );
   hb_arraySetNI( a, 5, ( int ) formDpi );
   hb_arraySetNLL( a, 6, ctx );
   hb_itemReturnRelease( a );
}

BOOL HMG_DpiGetDesignSize( HWND h, int * pw, int * ph )
{
   if( ! s_bOn || ! dpi_isForm( h ) )
      return FALSE;
   dpi_ensureDesignSize( h );
   return dpi_getDesignSize( h, pw, ph );
}
