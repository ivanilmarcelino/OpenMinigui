/*
 * MiniGUI Extended - TOGGLE control (native Win32 child window)
 *
 * Public interface (unchanged from the original implementation):
 *   INITTOGGLE( hParent, cCaption, nCol, nRow, nWidth, nHeight, lValue, lInvisible, lNoTabStop )
 *   HMG_TOGGLEGET( hWnd ) -> lValue          HMG_TOGGLESET( hWnd, lValue )  (no event)
 *   HMG_TOGGLEREFRESH( hWnd )  re-read colors via _HMG_TOGGLECOLORS; call after
 *       registration, on color changes and on dark-mode/form-color changes.
 * Harbour callbacks (h_toggle.prg): _HMG_TOGGLEEVENT( hWnd, nEvent )
 *       nEvent 1 = changed by user, 2 = got focus, 3 = lost focus
 *       _HMG_TOGGLECOLORS( hWnd ) -> { nBack, nFore }, -1 = system color
 *
 * Design rules (keep when maintaining):
 *   - All per-window data lives in TGL_STATE (GWLP_USERDATA); no window properties.
 *   - Paint never calls into the Harbour VM.
 *   - The finished track bitmap is cached; TGL_KEY lists everything that affects it.
 *     Add any new visual input to TGL_KEY, or the cache will show stale pixels.
 *   - Harbour events are raised last; never touch TGL_STATE after tgl_notify().
 *   - Space toggles on key-up (native button behavior); clicks toggle on mouse-up inside.
 *   - Build: BCC32/BCC64, ANSI and Unicode; C89-style declarations at block start.
 */

#include <mgdefs.h>
#include <windowsx.h>
#include "hbapi.h"
#include "hbapiitm.h"
#include "hbstack.h"
#include "hbvm.h"
#include "hmg_dpi.h"

#ifndef WM_DPICHANGED
#define WM_DPICHANGED 0x02E0
#endif
#ifndef WM_DPICHANGED_AFTERPARENT
#define WM_DPICHANGED_AFTERPARENT 0x02E3
#endif
#ifndef WM_MOUSELEAVE
#define WM_MOUSELEAVE 0x02A3
#endif
#ifndef GWLP_USERDATA
#define GWLP_USERDATA        GWL_USERDATA
#define GetWindowLongPtr     GetWindowLong
#define SetWindowLongPtr     SetWindowLong
#endif

#define TGL_MIN( a, b )  ( ( a ) < ( b ) ? ( a ) : ( b ) )
#define TGL_MAX( a, b )  ( ( a ) > ( b ) ? ( a ) : ( b ) )

BOOL     HMG_DarkIsOn( void );
COLORREF HMG_SysColor( int nIndex );
#ifdef UNICODE
LPWSTR   AnsiToWide( LPCSTR );
#endif

#ifdef UNICODE
   #define TGL_CLASS  L"HMGEX_Toggle"
#else
   #define TGL_CLASS  "HMGEX_Toggle"
#endif

#define TGL_SS            4              /* supersampling factor        */
#define TGL_MAX_TRACK     8191
#define TGL_WM_REFRESH    ( WM_APP + 1 ) /* re-read colors from Harbour */
#define TGL_NO_COLOR      ( ( COLORREF ) 0xFFFFFFFF )

/* ------------------------------------------------------------------ */
/* State                                                              */
/* ------------------------------------------------------------------ */

/* Everything that influences the pixels of the cached track bitmap. */
typedef struct
{
   int      tw, th, penW, nBase;
   int      nBpp;                 /* pixel format of the reference DC */
   BOOL     bOn;
   COLORREF cBack, cTrack, cEdge, cKnob;
} TGL_KEY;

typedef struct
{
   BOOL     bOn;
   BOOL     bPressed;
   BOOL     bFocused;
   BOOL     bHover;              /* cursor inside client area          */
   BOOL     bTracking;           /* TrackMouseEvent( TME_LEAVE ) armed */
   BOOL     bKeyDown;            /* Space held down                    */
   HFONT    hFont;               /* not owned                          */
   COLORREF cBackOvr, cForeOvr;  /* Harbour overrides or TGL_NO_COLOR  */
   HBITMAP  hCache;              /* owned: finished track, tw x th     */
   TGL_KEY  key;                 /* key the cache was built with       */
} TGL_STATE;

typedef struct
{
   COLORREF cBack, cFore, cTrack, cEdge, cKnob, cText;
} TGL_PALETTE;

static TGL_STATE * tgl_state( HWND hWnd )
{
   TCHAR szClass[ 32 ];

   if( ! hWnd || ! IsWindow( hWnd ) )
      return NULL;
   if( ! GetClassName( hWnd, szClass, 32 ) || lstrcmp( szClass, TGL_CLASS ) != 0 )
      return NULL;
   return ( TGL_STATE * ) GetWindowLongPtr( hWnd, GWLP_USERDATA );
}

static void tgl_cache_free( TGL_STATE * p )
{
   if( p->hCache )
   {
      DeleteObject( p->hCache );
      p->hCache = NULL;
   }
}

static BOOL tgl_initialize( HWND hWnd )
{
   TGL_STATE * p = ( TGL_STATE * ) HeapAlloc( GetProcessHeap(), HEAP_ZERO_MEMORY, sizeof( TGL_STATE ) );

   if( ! p )
      return FALSE;
   p->cBackOvr = p->cForeOvr = TGL_NO_COLOR;
   SetWindowLongPtr( hWnd, GWLP_USERDATA, ( LONG_PTR ) p );
   return TRUE;
}

static void tgl_destroy( HWND hWnd )
{
   TGL_STATE * p = ( TGL_STATE * ) GetWindowLongPtr( hWnd, GWLP_USERDATA );

   SetWindowLongPtr( hWnd, GWLP_USERDATA, 0 );
   if( p )
   {
      tgl_cache_free( p );
      HeapFree( GetProcessHeap(), 0, p );
   }
}

/* ------------------------------------------------------------------ */
/* Harbour bridge (never called from paint)                           */
/* ------------------------------------------------------------------ */

static PHB_ITEM tgl_call( const char * szFunc, HWND hWnd, int nEvent, BOOL bArg )
{
   PHB_DYNS pSym = hb_dynsymFindName( szFunc );
   PHB_ITEM pRet = NULL;

   if( pSym && hb_dynsymIsFunction( pSym ) && hb_vmRequestReenter() )
   {
      hb_vmPushDynSym( pSym );
      hb_vmPushNil();
      hb_vmPushNumInt( ( HB_MAXINT )( HB_PTRUINT ) hWnd );
      if( bArg )
      {
         hb_vmPushInteger( nEvent );
         hb_vmDo( 2 );
      }
      else
         hb_vmDo( 1 );
      pRet = hb_itemNew( hb_stackReturnItem() );
      hb_vmRequestRestore();
   }
   return pRet;
}

/* The handler may destroy the control: callers must not touch state after. */
static void tgl_notify( HWND hWnd, int nEvent )
{
   PHB_ITEM p = tgl_call( "_HMG_TOGGLEEVENT", hWnd, nEvent, TRUE );
   if( p )
      hb_itemRelease( p );
}

static void tgl_refresh_colors( HWND hWnd, TGL_STATE * p )
{
   PHB_ITEM pRet = tgl_call( "_HMG_TOGGLECOLORS", hWnd, 0, FALSE );

   p->cBackOvr = p->cForeOvr = TGL_NO_COLOR;
   if( pRet )
   {
      if( HB_IS_ARRAY( pRet ) && hb_arrayLen( pRet ) >= 2 )
      {
         if( hb_arrayGetNL( pRet, 1 ) >= 0 )
            p->cBackOvr = ( COLORREF ) hb_arrayGetNL( pRet, 1 );
         if( hb_arrayGetNL( pRet, 2 ) >= 0 )
            p->cForeOvr = ( COLORREF ) hb_arrayGetNL( pRet, 2 );
      }
      hb_itemRelease( pRet );
   }
   InvalidateRect( hWnd, NULL, FALSE );
}

/* ------------------------------------------------------------------ */
/* Colors and layout                                                  */
/* ------------------------------------------------------------------ */

static COLORREF tgl_mix( COLORREF a, COLORREF b, int nPctB )
{
   return RGB( ( GetRValue( a ) * ( 100 - nPctB ) + GetRValue( b ) * nPctB ) / 100,
               ( GetGValue( a ) * ( 100 - nPctB ) + GetGValue( b ) * nPctB ) / 100,
               ( GetBValue( a ) * ( 100 - nPctB ) + GetBValue( b ) * nPctB ) / 100 );
}

/* 0 = normal, 1 = hover, 2 = pressed (mouse inside, or Space held). */
static int tgl_visual_state( const TGL_STATE * p )
{
   if( p->bKeyDown || ( p->bPressed && p->bHover ) )
      return 2;
   if( p->bHover && ! p->bPressed )
      return 1;
   return 0;
}

/* Pure function: same inputs -> same palette. Cheap, safe to call in paint. */
static void tgl_resolve_colors( const TGL_STATE * p, BOOL bEnabled, TGL_PALETTE * pal )
{
   BOOL bDark = HMG_DarkIsOn();
   COLORREF cAccent = HMG_SysColor( COLOR_HIGHLIGHT );
   int nVis = tgl_visual_state( p );

   pal->cBack = ( p->cBackOvr != TGL_NO_COLOR ) ? p->cBackOvr : HMG_SysColor( COLOR_BTNFACE );
   pal->cFore = ( p->cForeOvr != TGL_NO_COLOR ) ? p->cForeOvr : HMG_SysColor( COLOR_BTNTEXT );

   if( ! bEnabled )
   {
      pal->cEdge  = tgl_mix( pal->cBack, pal->cFore, 35 );
      pal->cTrack = p->bOn ? pal->cEdge : pal->cBack;
      pal->cKnob  = p->bOn ? pal->cBack : pal->cEdge;
      pal->cText  = tgl_mix( pal->cBack, pal->cFore, 45 );
   }
   else if( p->bOn )
   {
      int nPct = nVis == 2 ? 30 : nVis == 1 ? 15 : 0;

      pal->cEdge = pal->cTrack = nPct ? tgl_mix( cAccent, pal->cFore, nPct ) : cAccent;
      pal->cKnob = bDark ? RGB( 0, 0, 0 ) : RGB( 255, 255, 255 );
      pal->cText = pal->cFore;
   }
   else
   {
      pal->cEdge  = tgl_mix( pal->cBack, pal->cFore, nVis == 2 ? 100 : nVis == 1 ? 85 : 70 );
      pal->cTrack = nVis == 2 ? tgl_mix( pal->cBack, pal->cFore, 12 ) : pal->cBack;
      pal->cKnob  = pal->cEdge;
      pal->cText  = pal->cFore;
   }
}

/* Track rectangle in client coordinates; 2:1 ratio, DPI aware. */
static void tgl_calculate_layout( HWND hWnd, RECT * prcTrack )
{
   RECT rc;
   int  h, nLeft, nMargin, nBase, nMax;

   SetRectEmpty( prcTrack );
   if( ! GetClientRect( hWnd, &rc ) )
      return;

   nLeft   = HMG_DpiScaleSize( hWnd, 1 );
   nMargin = HMG_DpiScaleSize( hWnd, 4 );
   nBase   = HMG_DpiScaleSize( hWnd, 20 );
   nMax    = HMG_DpiScaleSize( hWnd, 48 );

   if( rc.right <= nLeft + 1 || rc.bottom <= 2 )
      return;

   h = rc.bottom - 2 * nMargin;
   h = TGL_MAX( h, nBase );
   h = TGL_MIN( h, nMax );
   h = TGL_MIN( h, rc.bottom - 2 );
   h = TGL_MIN( h, ( rc.right - nLeft - 1 ) / 2 );
   if( h <= 0 )
      return;

   prcTrack->left   = nLeft;
   prcTrack->top    = ( rc.bottom - h ) / 2;
   prcTrack->right  = nLeft + h * 2;
   prcTrack->bottom = prcTrack->top + h;
}

/* ------------------------------------------------------------------ */
/* GDI helpers                                                        */
/* ------------------------------------------------------------------ */

static BOOL tgl_select( HDC hDC, HGDIOBJ hObj, HGDIOBJ * phPrev )
{
   HGDIOBJ h = SelectObject( hDC, hObj );
   if( ! h || h == HGDI_ERROR )
      return FALSE;
   *phPrev = h;
   return TRUE;
}

static void tgl_restore( HDC hDC, HGDIOBJ hPrev )
{
   if( hPrev && hPrev != HGDI_ERROR )
      SelectObject( hDC, hPrev );
}

static void tgl_fill( HDC hDC, const RECT * prc, COLORREF c )
{
   HBRUSH hBr = CreateSolidBrush( c );

   if( hBr )
   {
      FillRect( hDC, prc, hBr );
      DeleteObject( hBr );
   }
   else
   {
      SetDCBrushColor( hDC, c );
      FillRect( hDC, prc, ( HBRUSH ) GetStockObject( DC_BRUSH ) );
   }
}

/* Draw one shape with the given pen/brush colors. Returns FALSE on failure. */
static BOOL tgl_shape( HDC hDC, COLORREF cPen, int nPenW, COLORREF cBrush,
                       BOOL bRound, int l, int t, int r, int b, int nRound )
{
   HPEN    hPen = CreatePen( PS_SOLID, nPenW, cPen );
   HBRUSH  hBr  = CreateSolidBrush( cBrush );
   HGDIOBJ hOldPen = NULL, hOldBr = NULL;
   BOOL    bOk = FALSE;

   if( hPen && hBr && tgl_select( hDC, hPen, &hOldPen ) )
   {
      if( tgl_select( hDC, hBr, &hOldBr ) )
      {
         if( bRound )
            bOk = RoundRect( hDC, l, t, r, b, nRound, nRound );
         else
            bOk = Ellipse( hDC, l, t, r, b );
         tgl_restore( hDC, hOldBr );
      }
      tgl_restore( hDC, hOldPen );
   }
   if( hBr )  DeleteObject( hBr );
   if( hPen ) DeleteObject( hPen );
   return bOk;
}

/* ------------------------------------------------------------------ */
/* Track cache                                                        */
/* ------------------------------------------------------------------ */

static BOOL tgl_key_equal( const TGL_KEY * a, const TGL_KEY * b )
{
   return a->tw == b->tw && a->th == b->th && a->penW == b->penW &&
          a->nBase == b->nBase && a->nBpp == b->nBpp && a->bOn == b->bOn &&
          a->cBack == b->cBack && a->cTrack == b->cTrack &&
          a->cEdge == b->cEdge && a->cKnob == b->cKnob;
}

/* Render the supersampled track once, downscale into a tw x th bitmap.
 * The large bitmap lives only inside this function.  Returns NULL if ANY
 * drawing step fails, so an incomplete bitmap is never cached. */
static HBITMAP tgl_build_track( HDC hRef, const TGL_KEY * k )
{
   HDC     hBig, hSmall;
   HBITMAP hBigBmp = NULL, hOut = NULL, hFinal = NULL;
   HGDIOBJ hOldBig = NULL, hOldSmall = NULL;
   RECT    rBig;
   BOOL    bKnob;
   int     bw = k->tw * TGL_SS, bh = k->th * TGL_SS, pad, d;

   hBig   = CreateCompatibleDC( hRef );
   hSmall = CreateCompatibleDC( hRef );
   if( ! hBig || ! hSmall )
      goto done;

   hBigBmp = CreateCompatibleBitmap( hRef, bw, bh );
   hOut    = CreateCompatibleBitmap( hRef, k->tw, k->th );
   if( ! hBigBmp || ! hOut ||
       ! tgl_select( hBig, hBigBmp, &hOldBig ) ||
       ! tgl_select( hSmall, hOut, &hOldSmall ) )
      goto done;

   SetRect( &rBig, 0, 0, bw, bh );
   tgl_fill( hBig, &rBig, k->cBack );

   if( ! tgl_shape( hBig, k->cEdge, TGL_MAX( 1, TGL_SS * k->penW ), k->cTrack, TRUE,
                    TGL_SS / 2, TGL_SS / 2, bw - TGL_SS / 2, bh - TGL_SS / 2, bh ) )
      goto done;

   if( k->th > k->nBase )
      pad = k->bOn ? bh * 18 / 100 : bh * 22 / 100;
   else
      pad = k->bOn ? bh * 22 / 100 : bh * 27 / 100;
   d = bh - 2 * pad;
   if( d > 0 )
   {
      bKnob = k->bOn
         ? tgl_shape( hBig, k->cKnob, 1, k->cKnob, FALSE, bw - pad - d, pad, bw - pad, pad + d, 0 )
         : tgl_shape( hBig, k->cKnob, 1, k->cKnob, FALSE, pad, pad, pad + d, pad + d, 0 );
      if( ! bKnob )
         goto done;
   }

   SetStretchBltMode( hSmall, HALFTONE );
   SetBrushOrgEx( hSmall, 0, 0, NULL );
   if( StretchBlt( hSmall, 0, 0, k->tw, k->th, hBig, 0, 0, bw, bh, SRCCOPY ) )
   {
      hFinal = hOut;
      hOut = NULL;           /* ownership moves to the caller */
   }

done:
   tgl_restore( hSmall, hOldSmall );
   tgl_restore( hBig, hOldBig );
   if( hOut )    DeleteObject( hOut );
   if( hBigBmp ) DeleteObject( hBigBmp );
   if( hSmall )  DeleteDC( hSmall );
   if( hBig )    DeleteDC( hBig );
   return hFinal;
}

/* Returns TRUE when p->hCache is valid for the given key. */
static BOOL tgl_cache_ensure( HDC hRef, TGL_STATE * p, const TGL_KEY * k )
{
   HBITMAP hNew;

   if( p->hCache && tgl_key_equal( &p->key, k ) )
      return TRUE;

   hNew = tgl_build_track( hRef, k );
   if( ! hNew )
   {
      tgl_cache_free( p );   /* old bitmap no longer matches; freeing it also
                                releases a GDI object for the next attempt */
      return FALSE;
   }

   tgl_cache_free( p );
   p->hCache = hNew;
   p->key = *k;
   return TRUE;
}

/* ------------------------------------------------------------------ */
/* Painting                                                           */
/* ------------------------------------------------------------------ */

static void tgl_draw_text( HWND hWnd, HDC hMem, TGL_STATE * p, const TGL_PALETTE * pal,
                           const RECT * prcClient, const RECT * prcTrack )
{
   RECT    rTxt, rf;
   HGDIOBJ hOldFont = NULL;
   int     n = GetWindowTextLength( hWnd );
   TCHAR * psz = NULL;

   if( n > 0 )
   {
      psz = ( TCHAR * ) HeapAlloc( GetProcessHeap(), 0, ( n + 1 ) * sizeof( TCHAR ) );
      if( psz && GetWindowText( hWnd, psz, n + 1 ) <= 0 )
      {
         HeapFree( GetProcessHeap(), 0, psz );
         psz = NULL;
      }
   }

   rTxt.left   = prcTrack->right + HMG_DpiScaleSize( hWnd, 8 );
   rTxt.top    = 0;
   rTxt.right  = prcClient->right;
   rTxt.bottom = prcClient->bottom;

   if( p->hFont )
      tgl_select( hMem, p->hFont, &hOldFont );

   SetBkMode( hMem, TRANSPARENT );
   SetTextColor( hMem, pal->cText );
   SetRectEmpty( &rf );

   if( psz )
   {
      RECT rCalc = rTxt;
      DrawText( hMem, psz, -1, &rTxt, DT_LEFT | DT_VCENTER | DT_SINGLELINE | DT_END_ELLIPSIS );
      DrawText( hMem, psz, -1, &rCalc, DT_LEFT | DT_SINGLELINE | DT_CALCRECT );
      rf.left   = rTxt.left - 2;
      rf.right  = TGL_MIN( rCalc.right + 2, prcClient->right );
      rf.top    = ( prcClient->bottom - ( rCalc.bottom - rCalc.top ) ) / 2 - 1;
      rf.bottom = rf.top + ( rCalc.bottom - rCalc.top ) + 2;
   }
   else if( ! IsRectEmpty( prcTrack ) )
   {
      rf = *prcTrack;
      InflateRect( &rf, 1, 1 );
   }

   if( p->bFocused && ! IsRectEmpty( &rf ) &&
       ! ( SendMessage( hWnd, WM_QUERYUISTATE, 0, 0 ) & UISF_HIDEFOCUS ) )
   {
      SetTextColor( hMem, pal->cFore );
      SetBkColor( hMem, pal->cBack );
      DrawFocusRect( hMem, &rf );
   }

   tgl_restore( hMem, hOldFont );
   if( psz )
      HeapFree( GetProcessHeap(), 0, psz );
}

static void tgl_paint( HWND hWnd, HDC hDC )
{
   TGL_STATE * p = ( TGL_STATE * ) GetWindowLongPtr( hWnd, GWLP_USERDATA );
   RECT        rc, rt;
   TGL_PALETTE pal;
   TGL_KEY     key;
   HDC         hMem, hSrc;
   HBITMAP     hBmp;
   HGDIOBJ     hOldBmp = NULL, hOldSrc = NULL;
   int         tw, th;

   if( ! p || ! hDC || ! GetClientRect( hWnd, &rc ) || rc.right <= 0 || rc.bottom <= 0 )
      return;

   tgl_resolve_colors( p, IsWindowEnabled( hWnd ), &pal );
   tgl_calculate_layout( hWnd, &rt );
   tw = rt.right - rt.left;
   th = rt.bottom - rt.top;

   hMem = CreateCompatibleDC( hDC );
   if( ! hMem )
      return;
   hBmp = CreateCompatibleBitmap( hDC, rc.right, rc.bottom );
   if( ! hBmp || ! tgl_select( hMem, hBmp, &hOldBmp ) )
      goto cleanup;

   tgl_fill( hMem, &rc, pal.cBack );

   if( tw > 0 && th > 0 && tw <= TGL_MAX_TRACK && th <= TGL_MAX_TRACK )
   {
      key.tw = tw;  key.th = th;
      key.penW  = TGL_MAX( 1, HMG_DpiScaleSize( hWnd, 1 ) );
      key.nBase = HMG_DpiScaleSize( hWnd, 20 );
      key.nBpp  = GetDeviceCaps( hDC, BITSPIXEL ) * GetDeviceCaps( hDC, PLANES );
      key.bOn   = p->bOn;
      key.cBack = pal.cBack;  key.cTrack = pal.cTrack;
      key.cEdge = pal.cEdge;  key.cKnob  = pal.cKnob;

      if( tgl_cache_ensure( hDC, p, &key ) )
      {
         hSrc = CreateCompatibleDC( hDC );
         if( hSrc )
         {
            if( tgl_select( hSrc, p->hCache, &hOldSrc ) )
            {
               BitBlt( hMem, rt.left, rt.top, tw, th, hSrc, 0, 0, SRCCOPY );
               tgl_restore( hSrc, hOldSrc );
            }
            DeleteDC( hSrc );
         }
      }
   }

   tgl_draw_text( hWnd, hMem, p, &pal, &rc, &rt );
   BitBlt( hDC, 0, 0, rc.right, rc.bottom, hMem, 0, 0, SRCCOPY );

cleanup:
   tgl_restore( hMem, hOldBmp );
   if( hBmp ) DeleteObject( hBmp );
   DeleteDC( hMem );
}

/* ------------------------------------------------------------------ */
/* Logical state and input                                            */
/* ------------------------------------------------------------------ */

static void tgl_set_value( HWND hWnd, BOOL bOn, BOOL bNotify )
{
   TGL_STATE * p = ( TGL_STATE * ) GetWindowLongPtr( hWnd, GWLP_USERDATA );

   if( p && p->bOn != ( bOn ? TRUE : FALSE ) )
   {
      p->bOn = bOn ? TRUE : FALSE;
      InvalidateRect( hWnd, NULL, FALSE );
      if( bNotify )
         tgl_notify( hWnd, 1 );          /* last: handler may destroy hWnd */
   }
}

static void tgl_toggle( HWND hWnd )
{
   TGL_STATE * p = ( TGL_STATE * ) GetWindowLongPtr( hWnd, GWLP_USERDATA );

   if( p && IsWindowEnabled( hWnd ) )
      tgl_set_value( hWnd, ! p->bOn, TRUE );
}

/* Drop any in-progress press (mouse or keyboard). */
static void tgl_clear_input( HWND hWnd, TGL_STATE * p )
{
   BOOL bWas = p->bPressed || p->bKeyDown;

   p->bPressed = FALSE;
   p->bKeyDown = FALSE;
   if( GetCapture() == hWnd )
      ReleaseCapture();
   if( bWas )
      InvalidateRect( hWnd, NULL, FALSE );
}

static void tgl_track_mouse( HWND hWnd, TGL_STATE * p )
{
   TRACKMOUSEEVENT tme;

   if( p->bTracking )
      return;
   memset( &tme, 0, sizeof( tme ) );
   tme.cbSize    = sizeof( tme );
   tme.dwFlags   = TME_LEAVE;
   tme.hwndTrack = hWnd;
   if( TrackMouseEvent( &tme ) )
      p->bTracking = TRUE;
}

static void tgl_set_hover( HWND hWnd, TGL_STATE * p, BOOL bHover )
{
   if( p->bHover != bHover )
   {
      p->bHover = bHover;
      InvalidateRect( hWnd, NULL, FALSE );
   }
}

/* A click is: press on the control, release inside it (standard button
 * behavior).  Any Harbour event is raised last; callers must not touch
 * the state afterwards. */
static LRESULT tgl_handle_mouse( HWND hWnd, TGL_STATE * p, UINT msg, LPARAM lParam )
{
   RECT  rc;
   POINT pt;
   BOOL  bInside;

   pt.x = GET_X_LPARAM( lParam );
   pt.y = GET_Y_LPARAM( lParam );
   bInside = GetClientRect( hWnd, &rc ) && PtInRect( &rc, pt );

   switch( msg )
   {
      case WM_MOUSEMOVE:
         if( bInside )
            tgl_track_mouse( hWnd, p );
         tgl_set_hover( hWnd, p, bInside && IsWindowEnabled( hWnd ) );
         return 0;

      case WM_MOUSELEAVE:
         p->bTracking = FALSE;
         if( ! p->bPressed )          /* while captured, WM_MOUSEMOVE decides */
            tgl_set_hover( hWnd, p, FALSE );
         return 0;

      case WM_LBUTTONDOWN:
      case WM_LBUTTONDBLCLK:
         if( ! IsWindowEnabled( hWnd ) || p->bKeyDown )
            return 0;
         if( GetFocus() != hWnd )
         {
            SetFocus( hWnd );            /* raises event 2: re-validate */
            if( ! IsWindow( hWnd ) )
               return 0;
            p = ( TGL_STATE * ) GetWindowLongPtr( hWnd, GWLP_USERDATA );
            if( ! p )
               return 0;
         }
         p->bPressed = TRUE;
         p->bHover   = TRUE;
         SetCapture( hWnd );
         InvalidateRect( hWnd, NULL, FALSE );
         return 0;

      case WM_LBUTTONUP:
         if( ! p->bPressed )
            return 0;
         p->bPressed = FALSE;
         p->bHover   = bInside;
         ReleaseCapture();
         InvalidateRect( hWnd, NULL, FALSE );
         if( bInside )
            tgl_toggle( hWnd );
         return 0;

      case WM_CAPTURECHANGED:
      {
         POINT ptc;
         BOOL  bIn;

         if( p->bPressed )
         {
            p->bPressed = FALSE;
            InvalidateRect( hWnd, NULL, FALSE );
         }
         bIn = GetCursorPos( &ptc ) && WindowFromPoint( ptc ) == hWnd && IsWindowEnabled( hWnd );
         tgl_set_hover( hWnd, p, bIn );
         return 0;
      }
   }
   return 0;
}

/* Space follows native button behavior: pressed on key-down, toggled on
 * key-up.  Losing focus in between cancels the press.  Returns -1 when the
 * message is not handled. */
static LRESULT tgl_handle_keyboard( HWND hWnd, TGL_STATE * p, UINT msg, WPARAM wParam, LPARAM lParam )
{
   if( wParam != VK_SPACE )
      return -1;

   switch( msg )
   {
      case WM_KEYDOWN:
         if( IsWindowEnabled( hWnd ) && ! p->bPressed &&
             ! ( lParam & 0x40000000 ) )        /* ignore auto-repeat */
         {
            p->bKeyDown = TRUE;
            InvalidateRect( hWnd, NULL, FALSE );
         }
         return 0;

      case WM_KEYUP:
         if( p->bKeyDown )
         {
            p->bKeyDown = FALSE;
            InvalidateRect( hWnd, NULL, FALSE );
            tgl_toggle( hWnd );
         }
         return 0;
   }
   return -1;
}

/* BM_* compatibility for scripts, accessibility tools and test harnesses. */
static LRESULT tgl_handle_button_msg( HWND hWnd, TGL_STATE * p, UINT msg, WPARAM wParam )
{
   switch( msg )
   {
      case BM_GETCHECK:
         return p->bOn ? BST_CHECKED : BST_UNCHECKED;

      case BM_SETCHECK:
         tgl_set_value( hWnd, wParam == BST_CHECKED, FALSE );
         return 0;

      case BM_GETSTATE:
         return ( p->bOn ? BST_CHECKED : 0 ) |
                ( ( p->bPressed || p->bKeyDown ) ? BST_PUSHED : 0 ) |
                ( p->bFocused ? BST_FOCUS : 0 );

      case BM_CLICK:
         tgl_toggle( hWnd );
         return 0;
   }
   return 0;
}

/* ------------------------------------------------------------------ */
/* Window procedure                                                   */
/* ------------------------------------------------------------------ */

static LRESULT CALLBACK tgl_wndproc( HWND hWnd, UINT msg, WPARAM wParam, LPARAM lParam )
{
   TGL_STATE * p;

   if( msg == WM_NCCREATE )
   {
      if( ! tgl_initialize( hWnd ) )
         return FALSE;
      return DefWindowProc( hWnd, msg, wParam, lParam );
   }

   p = ( TGL_STATE * ) GetWindowLongPtr( hWnd, GWLP_USERDATA );
   if( ! p )
      return DefWindowProc( hWnd, msg, wParam, lParam );

   switch( msg )
   {
      case WM_ERASEBKGND:
         return 1;

      case WM_PAINT:
      {
         PAINTSTRUCT ps;
         HDC hDC = BeginPaint( hWnd, &ps );
         if( hDC )
            tgl_paint( hWnd, hDC );
         EndPaint( hWnd, &ps );
         return 0;
      }

      case WM_PRINTCLIENT:
         tgl_paint( hWnd, ( HDC ) wParam );
         return 0;

      case WM_SETFONT:
         p->hFont = ( HFONT ) wParam;
         if( LOWORD( lParam ) )
            InvalidateRect( hWnd, NULL, FALSE );
         return 0;

      case WM_GETFONT:
         return ( LRESULT ) p->hFont;

      case TGL_WM_REFRESH:
         tgl_refresh_colors( hWnd, p );
         return 0;

      case WM_SETTEXT:
      case WM_UPDATEUISTATE:
      case WM_SYSCOLORCHANGE:
      case WM_THEMECHANGED:
      case WM_SETTINGCHANGE:
      case WM_DPICHANGED:
      case WM_DPICHANGED_AFTERPARENT:
      case WM_SIZE:
      {
         LRESULT r = DefWindowProc( hWnd, msg, wParam, lParam );
         InvalidateRect( hWnd, NULL, FALSE );
         return r;
      }

      case WM_ENABLE:
         tgl_clear_input( hWnd, p );
         p->bHover = FALSE;
         InvalidateRect( hWnd, NULL, FALSE );
         return DefWindowProc( hWnd, msg, wParam, lParam );

      case WM_CANCELMODE:
         tgl_clear_input( hWnd, p );
         return DefWindowProc( hWnd, msg, wParam, lParam );

      case WM_SETFOCUS:
         p->bFocused = TRUE;
         InvalidateRect( hWnd, NULL, FALSE );
         tgl_notify( hWnd, 2 );
         return 0;

      case WM_KILLFOCUS:
         p->bFocused = FALSE;
         tgl_clear_input( hWnd, p );
         InvalidateRect( hWnd, NULL, FALSE );
         tgl_notify( hWnd, 3 );
         return 0;

      case WM_GETDLGCODE:
         return DLGC_BUTTON;

      case WM_MOUSEMOVE:
      case WM_MOUSELEAVE:
      case WM_LBUTTONDOWN:
      case WM_LBUTTONDBLCLK:
      case WM_LBUTTONUP:
      case WM_CAPTURECHANGED:
         return tgl_handle_mouse( hWnd, p, msg, lParam );

      case WM_KEYDOWN:
      case WM_KEYUP:
      {
         LRESULT r = tgl_handle_keyboard( hWnd, p, msg, wParam, lParam );
         if( r != -1 )
            return r;
         break;
      }

      case WM_CHAR:
         if( wParam == TEXT( ' ' ) )
            return 0;
         break;

      case BM_GETCHECK:
      case BM_SETCHECK:
      case BM_GETSTATE:
      case BM_CLICK:
         return tgl_handle_button_msg( hWnd, p, msg, wParam );

      case WM_NCDESTROY:
         tgl_destroy( hWnd );
         break;
   }
   return DefWindowProc( hWnd, msg, wParam, lParam );
}

/* ------------------------------------------------------------------ */
/* Harbour interface                                                   */
/* ------------------------------------------------------------------ */

static BOOL tgl_register_class( void )
{
   static BOOL s_bClass = FALSE;
   WNDCLASS wc;

   if( s_bClass )
      return TRUE;

   memset( &wc, 0, sizeof( wc ) );
   wc.style         = CS_DBLCLKS;
   wc.lpfnWndProc   = tgl_wndproc;
   wc.hInstance     = GetModuleHandle( NULL );
   wc.hCursor       = LoadCursor( NULL, IDC_ARROW );
   wc.lpszClassName = TGL_CLASS;

   if( ! RegisterClass( &wc ) && GetLastError() != ERROR_CLASS_ALREADY_EXISTS )
      return FALSE;
   s_bClass = TRUE;
   return TRUE;
}

/* INITTOGGLE( hParent, cCaption, nCol, nRow, nWidth, nHeight, lValue, lInvisible, lNoTabStop ) */
HB_FUNC( INITTOGGLE )
{
   HWND  hParent = hmg_par_raw_HWND( 1 );
   HWND  hWnd;
   int   nWidth  = hb_parni( 5 );
   int   nHeight = hb_parni( 6 );
   DWORD style   = WS_CHILD | WS_CLIPSIBLINGS;
#ifdef UNICODE
   LPWSTR szCaption;
#else
   LPCSTR szCaption;
#endif

   if( ! IsWindow( hParent ) || nWidth <= 0 || nHeight <= 0 || ! tgl_register_class() )
   {
      hmg_ret_raw_HWND( NULL );
      return;
   }

   if( ! hb_parl( 8 ) )
      style |= WS_VISIBLE;
   if( ! hb_parl( 9 ) )
      style |= WS_TABSTOP;

#ifdef UNICODE
   szCaption = AnsiToWide( hb_parc( 2 ) );
#else
   szCaption = hb_parc( 2 );
#endif

   hWnd = CreateWindowEx( 0, TGL_CLASS, szCaption, style,
                          hb_parni( 3 ), hb_parni( 4 ), nWidth, nHeight,
                          hParent, NULL, GetModuleHandle( NULL ), NULL );
#ifdef UNICODE
   if( szCaption )
      hb_xfree( szCaption );
#endif

   if( hWnd )   /* initial value: no event; colors come via HMG_TOGGLEREFRESH */
      tgl_set_value( hWnd, hb_parl( 7 ), FALSE );
   hmg_ret_raw_HWND( hWnd );
}

HB_FUNC( HMG_TOGGLEGET )
{
   TGL_STATE * p = tgl_state( hmg_par_raw_HWND( 1 ) );
   hb_retl( p ? p->bOn : FALSE );
}

HB_FUNC( HMG_TOGGLESET )
{
   HWND hWnd = hmg_par_raw_HWND( 1 );
   if( tgl_state( hWnd ) )
      tgl_set_value( hWnd, hb_parl( 2 ), FALSE );
}

HB_FUNC( HMG_TOGGLEREFRESH )
{
   HWND hWnd = hmg_par_raw_HWND( 1 );
   if( tgl_state( hWnd ) )
      SendMessage( hWnd, TGL_WM_REFRESH, 0, 0 );
}
