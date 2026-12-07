/*
 * MiniGUI Extended - toast notifications (ported from HMG5 5.2).
 *
 * HMG_TOAST( cText [, cTitle] [, nSeconds] [, nIcon] ) -> hWnd
 *   A small window that slides in at the bottom right of the work area (the monitor of the
 *   active window) and fades out after nSeconds (default 4; 0: stays until clicked). It never
 *   takes the focus or activates. Several toasts stack, the newest at the bottom; when one goes, the
 *   ones above it move down. A click closes it; while the mouse is on it, it stays.
 *   nIcon: 0 none (default), 1 information, 2 warning, 3 error.
 * HMG_TOASTCOUNT() -> n          toasts on the screen (tests)
 * HMG_TOASTCLOSEALL( [lNow] )    fades them out (lNow: closes them at once)
 *
 * Not the Windows notification centre: that needs an app identity and a Start menu shortcut.
 * Colours follow SET DARKMODE; sizes follow the monitor's DPI.
 */
#include <mgdefs.h>

#include <windowsx.h>
#include <string.h>
#include "hbapi.h"
#include "hmg_dpi.h"

#ifdef UNICODE
LPWSTR            AnsiToWide( LPCSTR );
LPSTR             WideToAnsi( LPWSTR );
#endif

/* Function to get the address of a specified procedure within a DLL */
extern HB_PTRUINT wapi_GetProcAddress( HMODULE hModule, LPCSTR lpProcName );

BOOL              HMG_DarkIsOn( void );

#define TST_CLASS    TEXT( "MINIGUI_Toast" )
#define TST_MAX      16
#define TST_ANIM     1              /* timer: 20 ms animation */
#define TST_LIFE     2              /* timer: time to live */
#define TST_W        360            /* width, 96 DPI pixels */
#define TST_MARGIN   12
#define TST_GAP      8
#define TST_PAD      14

typedef struct
{
   HWND  hWnd;
   TCHAR *pText;
   TCHAR *pTitle;
   int   nIcon;
   int   nSeconds;
   int   x, y, tx, ty;              /* where it is, where it goes */
   int   nAlpha;                    /* 0..255 */
   BOOL  bClosing;
   int   w, h;
   HFONT hFont, hBold;
   int   nDpi;
   BOOL  bOwnFont, bOwnBold;        /* stock-font fallbacks must not be deleted */
} TOAST;

/*
 * Registry is intentionally process-local and unsynchronized. All entry
 * points and window procedures must therefore run on the GUI thread; this
 * implementation is not a cross-thread notification API.
 */
static TOAST   *s_pToast[TST_MAX];  /* oldest first */
static int     s_nToast = 0;

static int tst_scale( TOAST *t, int v )
{
   return MulDiv( v, t->nDpi, 96 );
}

static TCHAR *tst_dup( const TCHAR *s )
{
   size_t   n = s ? lstrlen( s ) : 0;
   TCHAR    *p = ( TCHAR * ) hb_xgrab( ( n + 1 ) * sizeof( TCHAR ) );
   if( n )
   {
      memcpy( p, s, n * sizeof( TCHAR ) );
   }

   p[n] = 0;
   return p;
}

static void tst_workarea( RECT *prc, UINT *pDpi )
{
   HWND        h = GetActiveWindow();
   HMONITOR    hMon;
   MONITORINFO mi;
   HDC         hDC;

   /* Safe defaults if monitor information or a DPI API is unavailable. */
   *pDpi = 96;
   SetRect( prc, 0, 0, GetSystemMetrics( SM_CXSCREEN ), GetSystemMetrics( SM_CYSCREEN ) );
   SystemParametersInfo( SPI_GETWORKAREA, 0, prc, 0 );

   if( h == NULL )
   {
      h = GetForegroundWindow();
   }

   hMon = MonitorFromWindow( h, MONITOR_DEFAULTTOPRIMARY );
   mi.cbSize = sizeof( mi );
   if( GetMonitorInfo( hMon, &mi ) )
   {
      *prc = mi.rcWork;
   }
   {
      typedef HRESULT ( WINAPI *PFN ) ( HMONITOR, int, UINT *, UINT * );

      static PFN  s_pfn = NULL;
      static BOOL s_bTried = FALSE;
      UINT        dx = 0, dy = 0;

      if( !s_bTried )
      {
         HMODULE  hShcore = LoadLibrary( TEXT( "shcore.dll" ) );
         s_bTried = TRUE;
         if( hShcore )
         {
            s_pfn = ( PFN ) wapi_GetProcAddress( hShcore, "GetDpiForMonitor" );
         }
      }

      if( s_pfn && SUCCEEDED( s_pfn( hMon, 0 /* MDT_EFFECTIVE_DPI */, &dx, &dy ) ) && dy )
      {
         *pDpi = dy;
         return;
      }
   }

   /*
    * GetDpiForMonitor is optional (Windows 8.1+). If it is unavailable or
    * fails, use the process-visible screen DPI. Always return a usable DPI:
    * a zero value would collapse all scaled dimensions to zero.
    */
   hDC = GetDC( NULL );
   if( hDC )
   {
      int   nScreenDpi = GetDeviceCaps( hDC, LOGPIXELSY );
      if( nScreenDpi > 0 )
      {
         *pDpi = ( UINT ) nScreenDpi;
      }

      ReleaseDC( NULL, hDC );
   }

   if( *pDpi == 0 )
   {
      *pDpi = 96;
   }
}

/* where every toast goes: the newest at the bottom right, the older ones above it */
static void tst_layout( void )
{
   RECT  rcWork;
   UINT  nDpi;
   int   i, y, nLast;

   tst_workarea( &rcWork, &nDpi );

   /* the bottom margin belongs to the lowest visible (non-finished) toast */
   nLast = s_nToast - 1;
   while( nLast >= 0 && s_pToast[nLast]->bClosing && s_pToast[nLast]->nAlpha == 0 )
   {
      nLast--;
   }

   y = rcWork.bottom;

   for( i = s_nToast - 1; i >= 0; i-- )
   {
      TOAST *t = s_pToast[i];

      if( t->bClosing && t->nAlpha == 0 )
      {
         continue;
      }

      y -= tst_scale( t, i == nLast ? TST_MARGIN : TST_GAP ) + t->h;
      t->tx = rcWork.right - tst_scale( t, TST_MARGIN ) - t->w;
      t->ty = y;
   }
}

/*
 * Remove a toast from the registry. WM_NCDESTROY is the single ownership
 * release point, so every successful CreateWindowEx is removed here exactly
 * once. Re-layout remaining windows after the removed slot is compacted.
 */
static void tst_remove( TOAST *t )
{
   int   i, j;

   for( i = 0; i < s_nToast; i++ )
   {
      if( s_pToast[i] == t )
      {
         for( j = i; j < s_nToast - 1; j++ )
         {
            s_pToast[j] = s_pToast[j + 1];
         }

         s_nToast--;
         break;
      }
   }

   tst_layout();

   for( i = 0; i < s_nToast; i++ )
   {
      if( !s_pToast[i]->bClosing )
      {
         SetTimer( s_pToast[i]->hWnd, TST_ANIM, 20, NULL );
      }
   }
}

static void tst_colors( COLORREF *pBg, COLORREF *pEdge, COLORREF *pText, COLORREF *pSub )
{
   if( HMG_DarkIsOn() )
   {
      *pBg = RGB( 43, 43, 43 );
      *pEdge = RGB( 75, 75, 75 );
      *pText = RGB( 240, 240, 240 );
      *pSub = RGB( 205, 205, 205 );
   }
   else
   {
      *pBg = RGB( 249, 249, 249 );
      *pEdge = RGB( 200, 200, 200 );
      *pText = RGB( 0, 0, 0 );
      *pSub = RGB( 60, 60, 60 );
   }
}

static HICON tst_icon( TOAST *t )
{
   LPCTSTR  id = NULL;

   switch( t->nIcon )
   {
      case 1:
         id = IDI_INFORMATION;
         break;

      case 2:
         id = IDI_WARNING;
         break;

      case 3:
         id = IDI_ERROR;
         break;
   }

   if( id == NULL )
   {
      return NULL;
   }

   /*
    * System icons: hInstance must be NULL and LR_SHARED is required,
    * otherwise LoadImage fails. Load at the default (standard) size;
    * DrawIconEx stretches it to the DPI-scaled size when painting.
    */
   return( HICON ) LoadImage( NULL, id, IMAGE_ICON, 0, 0, LR_DEFAULTSIZE | LR_SHARED );
}

/* text sizes: sets t->w and t->h */

/* Measure wrapped text before creating the popup; all dimensions are in
 * this toast's monitor-scaled pixels. */
static void tst_measure( TOAST *t )
{
   HDC   hDC = GetDC( NULL );
   RECT  r;
   int   pad = tst_scale( t, TST_PAD ), x0 = pad, h = pad;
   int   nTextW;

   t->w = tst_scale( t, TST_W );

   /* A screen DC is normally available. If not, retain a conservative
    * one-line height rather than passing a NULL DC to GDI. */
   if( hDC == NULL )
   {
      t->h = tst_scale( t, 56 );
      return;
   }

   if( t->nIcon )
   {
      x0 += tst_scale( t, 32 ) + tst_scale( t, 12 );
   }

   nTextW = t->w - x0 - pad;

   if( t->pTitle[0] )
   {
      SetRect( &r, 0, 0, nTextW, 0 );
      SelectObject( hDC, t->hBold );
      DrawText( hDC, t->pTitle, -1, &r, DT_CALCRECT | DT_WORDBREAK | DT_NOPREFIX );
      h += r.bottom + tst_scale( t, 4 );
   }

   SetRect( &r, 0, 0, nTextW, 0 );
   SelectObject( hDC, t->hFont );
   DrawText( hDC, t->pText[0] ? t->pText : TEXT( " " ), -1, &r, DT_CALCRECT | DT_WORDBREAK | DT_NOPREFIX );
   h += r.bottom + pad;

   if( t->nIcon && h < tst_scale( t, 32 ) + 2 * pad )
   {
      h = tst_scale( t, 32 ) + 2 * pad;
   }

   ReleaseDC( NULL, hDC );
   t->h = h;
}

static void tst_paint( TOAST *t, HDC hDC )
{
   RECT     rc, r;
   COLORREF cBg, cEdge, cText, cSub;
   HBRUSH   hBr;
   HDC      hMem;
   HBITMAP  hBmp, hOld;
   HICON    hIcon;
   BOOL     bDirect;
   int      nSavedDC;
   HGDIOBJ  hOldFontDC;
   int      nOldBkMode;
   COLORREF cOldText;
   int      pad = tst_scale( t, TST_PAD ), x0 = pad, y = pad;

   GetClientRect( t->hWnd, &rc );
   tst_colors( &cBg, &cEdge, &cText, &cSub );

   /* Use a memory bitmap to avoid flicker. Under GDI resource pressure,
    * paint directly to the supplied DC instead of dereferencing failed GDI
    * allocations. */
   hMem = CreateCompatibleDC( hDC );
   hBmp = hMem ? CreateCompatibleBitmap( hDC, rc.right, rc.bottom ) : NULL;
   hOld = NULL;

   if( hBmp )
   {
      hOld = ( HBITMAP ) SelectObject( hMem, hBmp );
   }

   if( hOld && hOld != ( HBITMAP ) HGDI_ERROR )
   {
      /* hMem is the buffered drawing target. */
   }
   else
   {
      if( hBmp )
      {
         DeleteObject( hBmp );
      }

      if( hMem )
      {
         DeleteDC( hMem );
      }

      hMem = NULL;
      hBmp = NULL;
   }

   if( hMem == NULL )
   {
      hMem = hDC;
   }

   /*
    * The supplied DC belongs to Windows/the caller (notably WM_PRINTCLIENT).
    * Preserve its state when the allocation fallback paints directly into it.
    * SaveDC is preferred; retain a small manual fallback in case SaveDC itself
    * fails under severe GDI resource pressure.
    */
   bDirect = ( hMem == hDC );
   nSavedDC = 0;
   hOldFontDC = NULL;
   nOldBkMode = 0;
   cOldText = CLR_INVALID;

   if( bDirect )
   {
      nSavedDC = SaveDC( hDC );
      if( nSavedDC == 0 )
      {
         hOldFontDC = GetCurrentObject( hDC, OBJ_FONT );
         nOldBkMode = GetBkMode( hDC );
         cOldText = GetTextColor( hDC );
      }
   }

   hBr = CreateSolidBrush( cBg );
   if( hBr )
   {
      FillRect( hMem, &rc, hBr );
      DeleteObject( hBr );
   }

   hBr = CreateSolidBrush( cEdge );
   if( hBr )
   {
      FrameRect( hMem, &rc, hBr );
      DeleteObject( hBr );
   }

   hIcon = tst_icon( t );
   if( hIcon )
   {
      DrawIconEx( hMem, pad, pad, hIcon, tst_scale( t, 32 ), tst_scale( t, 32 ), 0, NULL, DI_NORMAL );

      /* LR_SHARED icons are shared system resources: never destroy them */
      x0 += tst_scale( t, 32 ) + tst_scale( t, 12 );
   }

   SetBkMode( hMem, TRANSPARENT );

   if( t->pTitle[0] )
   {
      SetRect( &r, x0, y, rc.right - pad, rc.bottom );
      SelectObject( hMem, t->hBold );
      SetTextColor( hMem, cText );
      DrawText( hMem, t->pTitle, -1, &r, DT_CALCRECT | DT_WORDBREAK | DT_NOPREFIX );
      DrawText( hMem, t->pTitle, -1, &r, DT_WORDBREAK | DT_NOPREFIX );
      y = r.bottom + tst_scale( t, 4 );
   }

   SetRect( &r, x0, y, rc.right - pad, rc.bottom - pad );
   SelectObject( hMem, t->hFont );
   SetTextColor( hMem, t->pTitle[0] ? cSub : cText );
   DrawText( hMem, t->pText[0] ? t->pText : TEXT( " " ), -1, &r, DT_WORDBREAK | DT_NOPREFIX );

   if( !bDirect )
   {
      BitBlt( hDC, 0, 0, rc.right, rc.bottom, hMem, 0, 0, SRCCOPY );
      SelectObject( hMem, hOld );
      DeleteObject( hBmp );
      DeleteDC( hMem );
   }
   else if( nSavedDC != 0 )
   {
      RestoreDC( hDC, nSavedDC );
   }
   else
   {
      /* Best-effort restoration if SaveDC could not allocate a state frame. */
      if( hOldFontDC )
      {
         SelectObject( hDC, hOldFontDC );
      }

      if( nOldBkMode != 0 )
      {
         SetBkMode( hDC, nOldBkMode );
      }

      if( cOldText != CLR_INVALID )
      {
         SetTextColor( hDC, cOldText );
      }
   }
}

static void tst_close( TOAST *t )
{
   if( !t->bClosing )
   {
      t->bClosing = TRUE;
      KillTimer( t->hWnd, TST_LIFE );

      /* Do not leave a closing toast permanently registered if Windows
       * cannot allocate its animation timer; destroy it as a safe fallback. */
      if( !SetTimer( t->hWnd, TST_ANIM, 20, NULL ) )
      {
         DestroyWindow( t->hWnd );
      }
   }
}

/* one animation step: towards (tx, ty), alpha towards 255 or 0; FALSE when done */
static BOOL tst_step( TOAST *t )
{
   int   dx = t->tx - t->x, dy = t->ty - t->y;
   int   nTarget = t->bClosing ? 0 : 255;
   BOOL  bMore = FALSE;

   if( dx || dy )
   {
      int   sx = dx * 30 / 100, sy = dy * 30 / 100;

      if( sx == 0 && dx )
      {
         sx = dx > 0 ? 1 : -1;
      }

      if( sy == 0 && dy )
      {
         sy = dy > 0 ? 1 : -1;
      }

      t->x += sx;
      t->y += sy;
      SetWindowPos( t->hWnd, HWND_TOPMOST, t->x, t->y, 0, 0, SWP_NOSIZE | SWP_NOACTIVATE );
      bMore = TRUE;
   }

   if( t->nAlpha != nTarget )
   {
      int   s = t->bClosing ? 12 : 40;

      t->nAlpha = t->nAlpha < nTarget ? min( nTarget, t->nAlpha + s ) : max( nTarget, t->nAlpha - s );

      SetLayeredWindowAttributes( t->hWnd, 0, ( BYTE ) t->nAlpha, LWA_ALPHA );
      bMore = TRUE;
   }

   return bMore;
}

static LRESULT CALLBACK tst_proc( HWND hWnd, UINT msg, WPARAM wParam, LPARAM lParam )
{
   TOAST *t = ( TOAST * ) GetWindowLongPtr( hWnd, GWLP_USERDATA );

   switch( msg )
   {
      case WM_MOUSEACTIVATE:
         return MA_NOACTIVATE;

      case WM_ERASEBKGND:
         return 1;

      case WM_PAINT:
         {
            PAINTSTRUCT ps;
            HDC         hDC = BeginPaint( hWnd, &ps );

            if( t )
            {
               tst_paint( t, hDC );
            }

            EndPaint( hWnd, &ps );
            return 0;
         }

      case WM_PRINTCLIENT:
         if( t )
         {
            tst_paint( t, ( HDC ) wParam );
         }

         return 0;

      case WM_TIMER:
         /* Timer callbacks are delivered on the creating GUI thread. The
          * lifetime timer checks the cursor position directly because a
          * moving toast may not receive WM_MOUSELEAVE when the pointer rests
          * at its destination. */
         if( t == NULL )
         {
            break;
         }

         if( wParam == TST_LIFE )
         {
            /* time is up; while the mouse pointer is on it, it stays (asked where the pointer
               is, not told by mouse messages: a toast that moves away from a pointer resting
               in the corner gets no WM_MOUSELEAVE until the mouse moves) */
            POINT pt;
            RECT  rc;

            if( GetCursorPos( &pt ) && GetWindowRect( hWnd, &rc ) && PtInRect( &rc, pt ) )
            {
               if( !SetTimer( hWnd, TST_LIFE, 500, NULL ) )
               {
                  tst_close( t );
               }
            }
            else
            {
               tst_close( t );
            }
         }
         else if( wParam == TST_ANIM )
         {
            if( !tst_step( t ) )
            {
               KillTimer( hWnd, TST_ANIM );

               if( t->bClosing )
               {
                  DestroyWindow( hWnd );
               }
            }
         }

         return 0;

      case WM_LBUTTONUP:
         if( t )
         {
            tst_close( t );
         }

         return 0;

      case WM_NCDESTROY:
         /* This is the ownership boundary: detach userdata first, remove the
          * toast from the global stack, then release all toast-owned memory
          * and GDI fonts. Shared stock fonts and system icons are not deleted. */
         if( t )
         {
            SetWindowLongPtr( hWnd, GWLP_USERDATA, 0 );
            tst_remove( t );
            if( t->bOwnFont )
            {
               DeleteObject( t->hFont );
            }

            if( t->bOwnBold )
            {
               DeleteObject( t->hBold );
            }

            hb_xfree( t->pText );
            hb_xfree( t->pTitle );
            hb_xfree( t );
         }
         break;
   }

   return DefWindowProc( hWnd, msg, wParam, lParam );
}

HB_FUNC( HMG_TOAST )
{
   static BOOL       s_bClass = FALSE;
   TOAST             *t;
   RECT              rcWork;
   UINT              nDpi;
   NONCLIENTMETRICS  ncm;

   if( !s_bClass )
   {
      WNDCLASS wc;
      BOOL     bOk;

      memset( &wc, 0, sizeof( wc ) );
      wc.lpfnWndProc = tst_proc;
      wc.hInstance = GetModuleHandle( NULL );
      wc.hCursor = LoadCursor( NULL, IDC_HAND );
      wc.lpszClassName = TST_CLASS;

      bOk = RegisterClass( &wc ) != 0 || GetLastError() == ERROR_CLASS_ALREADY_EXISTS;

      if( !bOk )
      {
         hmg_ret_raw_HANDLE( 0 );
         return;
      }

      s_bClass = TRUE;
   }

   /*
    * Keep the fixed-size registry bounded. DestroyWindow synchronously sends
    * WM_NCDESTROY, which removes and frees the oldest toast from the registry.
    * Check the count afterwards rather than assuming destruction succeeded.
    */
   if( s_nToast >= TST_MAX && s_pToast[0]->hWnd )
   {
      DestroyWindow( s_pToast[0]->hWnd );
   }

   if( s_nToast >= TST_MAX )
   {
      hmg_ret_raw_HANDLE( 0 );
      return;
   }

   t = ( TOAST * ) hb_xgrabz( sizeof( TOAST ) );

#ifdef UNICODE
   {
      LPWSTR   pTmp;

      pTmp = HB_ISCHAR( 1 ) ? AnsiToWide( hb_parc( 1 ) ) : NULL;
      t->pText = tst_dup( pTmp );
      if( pTmp )
      {
         hb_xfree( pTmp );
      }

      pTmp = HB_ISCHAR( 2 ) ? AnsiToWide( hb_parc( 2 ) ) : NULL;
      t->pTitle = tst_dup( pTmp );
      if( pTmp )
      {
         hb_xfree( pTmp );
      }
   }

#else
   t->pText = tst_dup( HB_ISCHAR( 1 ) ? ( TCHAR * ) hb_parc( 1 ) : NULL );
   t->pTitle = tst_dup( HB_ISCHAR( 2 ) ? ( TCHAR * ) hb_parc( 2 ) : NULL );
#endif
   t->nSeconds = HB_ISNUM( 3 ) ? hb_parni( 3 ) : 4;
   t->nIcon = HB_ISNUM( 4 ) ? hb_parni( 4 ) : 0;

   if( t->nSeconds < 0 )
   {
      t->nSeconds = 0;              /* 0 means: stays until clicked */
   }
   else if( t->nSeconds > 2147483 )
   {
      t->nSeconds = 2147483;        /* keep milliseconds within SetTimer's range */
      }

   if( t->nIcon < 0 || t->nIcon > 3 )
   {
      t->nIcon = 0;
   }

   /* Select the active window's monitor (or the primary monitor when the
    * application has no active window) and retain its DPI for this toast. */
   tst_workarea( &rcWork, &nDpi );
   t->nDpi = ( int ) nDpi;

   memset( &ncm, 0, sizeof( ncm ) );
   ncm.cbSize = sizeof( ncm );
   {
      LOGFONT  lf;
      HDC      hDC;
      int      nSys;

      /* Prefer the system message font. SPI_GETNONCLIENTMETRICS can fail on
       * restricted/older systems, so fall back to DEFAULT_GUI_FONT rather
       * than reading uninitialized data from ncm. */
      if( SystemParametersInfo( SPI_GETNONCLIENTMETRICS, sizeof( ncm ), &ncm, 0 ) )
      {
         lf = ncm.lfMessageFont;
      }
      else
      {
         HFONT hDefault = ( HFONT ) GetStockObject( DEFAULT_GUI_FONT );
         memset( &lf, 0, sizeof( lf ) );
         if( hDefault )
         {
            GetObject( hDefault, sizeof( lf ), &lf );
         }

         if( lf.lfHeight == 0 )
         {
            lf.lfHeight = -MulDiv( 9, t->nDpi, 96 );
            lf.lfCharSet = DEFAULT_CHARSET;
         }
      }

      hDC = GetDC( NULL );
      nSys = hDC ? GetDeviceCaps( hDC, LOGPIXELSY ) : 96;
      if( hDC )
      {
         ReleaseDC( NULL, hDC );
      }

      if( nSys <= 0 )
      {
         nSys = 96;
      }

      /* Scale the font's logical height from the system DC DPI to this
       * toast's monitor DPI; width and other font attributes are preserved. */
      lf.lfHeight = MulDiv( lf.lfHeight, t->nDpi, nSys );
      t->hFont = CreateFontIndirect( &lf );
      if( t->hFont )
      {
         t->bOwnFont = TRUE;
      }
      else
      {
         t->hFont = ( HFONT ) GetStockObject( DEFAULT_GUI_FONT );
      }

      lf.lfWeight = FW_SEMIBOLD;
      t->hBold = CreateFontIndirect( &lf );
      if( t->hBold )
      {
         t->bOwnBold = TRUE;
      }
      else
      {
         t->hBold = ( HFONT ) GetStockObject( DEFAULT_GUI_FONT );
      }
   }

   tst_measure( t );

   s_pToast[s_nToast++] = t;
   tst_layout();

   t->x = rcWork.right;             /* slides in from the right edge */
   t->y = t->ty;
   t->nAlpha = 0;

   t->hWnd = CreateWindowEx
      (
         WS_EX_TOOLWINDOW | WS_EX_TOPMOST | WS_EX_NOACTIVATE | WS_EX_LAYERED,
         TST_CLASS,
         TEXT( "" ),
         WS_POPUP,
         t->x,
         t->y,
         t->w,
         t->h,
         NULL,
         NULL,
         GetModuleHandle( NULL ),
         NULL
      );

   if( t->hWnd == NULL )
   {
      /* Remove through the common path so the remaining toasts get new
       * target positions after the failed creation. */
      tst_remove( t );
      if( t->bOwnFont )
      {
         DeleteObject( t->hFont );
      }

      if( t->bOwnBold )
      {
         DeleteObject( t->hBold );
      }

      hb_xfree( t->pText );
      hb_xfree( t->pTitle );
      hb_xfree( t );
      hmg_ret_raw_HANDLE( 0 );
      return;
   }

   /* Attach the per-window state after CreateWindowEx returns. The window is
    * not shown until this association is installed, so paint/timer messages
    * cannot observe an uninitialized TOAST pointer. */
   SetWindowLongPtr( t->hWnd, GWLP_USERDATA, ( LONG_PTR ) t );
   {
      /* Windows 11: rounded corners (ignored elsewhere) */
      typedef HRESULT ( WINAPI *PFN ) ( HWND, DWORD, LPCVOID, DWORD );

      static HMODULE s_hDwm = NULL;
      static PFN     s_pfnDwm = NULL;
      static BOOL    s_bDwmTried = FALSE;
      PFN            pfn;

      /* Cache the optional DWM entry point. Keep a LoadLibrary reference for
       * the lifetime of the process because the cached function pointer is
       * used by subsequent toast creations. */
      if( !s_bDwmTried )
      {
         s_hDwm = GetModuleHandle( TEXT( "dwmapi.dll" ) );
         if( s_hDwm == NULL )
         {
            s_hDwm = LoadLibrary( TEXT( "dwmapi.dll" ) );
         }

         s_pfnDwm = s_hDwm ? ( PFN ) wapi_GetProcAddress( s_hDwm, "DwmSetWindowAttribute" ) : NULL;
         s_bDwmTried = TRUE;
      }

      pfn = s_pfnDwm;

      if( pfn )
      {
         DWORD v = 2;               /* DWMWA_WINDOW_CORNER_PREFERENCE = 33, DWMWCP_ROUND */
         pfn( t->hWnd, 33, &v, sizeof( v ) );
      }
   }

   SetLayeredWindowAttributes( t->hWnd, 0, 0, LWA_ALPHA );
   ShowWindow( t->hWnd, SW_SHOWNOACTIVATE );

   /* If animation timer creation fails, show the toast in its final state
    * instead of leaving an invisible, non-interactive popup. */
   if( !SetTimer( t->hWnd, TST_ANIM, 20, NULL ) )
   {
      t->x = t->tx;
      t->y = t->ty;
      t->nAlpha = 255;
      SetWindowPos( t->hWnd, HWND_TOPMOST, t->x, t->y, 0, 0, SWP_NOSIZE | SWP_NOACTIVATE );
      SetLayeredWindowAttributes( t->hWnd, 0, 255, LWA_ALPHA );
   }

   if( t->nSeconds > 0 && !SetTimer( t->hWnd, TST_LIFE, ( UINT ) t->nSeconds * 1000, NULL ) )
   {
      /*
       * A positive timeout is part of the requested behavior. Do not silently
       * leave such a toast visible forever if Windows cannot allocate its
       * lifetime timer. DestroyWindow normally performs the complete cleanup
       * synchronously through WM_NCDESTROY. If destruction itself fails, keep
       * the live HWND and expose it to the caller as a manually closable toast.
       */
      if( DestroyWindow( t->hWnd ) )
      {
         hmg_ret_raw_HANDLE( 0 );
         return;
      }

      /* Destruction failed: make the degraded, persistent behavior explicit. */
      t->nSeconds = 0;
   }
   {
      int   i; /* the older ones move up */

      for( i = 0; i < s_nToast - 1; i++ )
      {
         if( !s_pToast[i]->bClosing )
         {
            SetTimer( s_pToast[i]->hWnd, TST_ANIM, 20, NULL );
         }
      }
   }

   hmg_ret_raw_HANDLE( t->hWnd );
}

HB_FUNC( HMG_TOASTCOUNT )
{
   hb_retni( s_nToast );
}

HB_FUNC( HMG_TOASTCLOSEALL )
{
   BOOL  bNow = hb_parl( 1 );

   /* Immediate destruction is synchronous: WM_NCDESTROY compacts the
    * registry before the next loop iteration. Animated closing leaves each
    * toast registered until its fade-out completes. */
   while( bNow && s_nToast > 0 )
   {
      HWND  hWnd = s_pToast[s_nToast - 1]->hWnd;

      /* Avoid an infinite loop if Windows refuses to destroy a window. In
       * that exceptional case the remaining registry entries are retained. */
      if( hWnd == NULL || !DestroyWindow( hWnd ) )
      {
         break;
      }
   }

   if( !bNow )
   {
      int   i;

      /* Iterate backwards because tst_close() may destroy a window
       * immediately if Windows cannot create its animation timer. */
      for( i = s_nToast - 1; i >= 0; i-- )
      {
         tst_close( s_pToast[i] );
      }
   }
}
