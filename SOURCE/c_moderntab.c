/*----------------------------------------------------------------------------
 MINIGUI Extended - Modern Tab ("TabView") look

 Adapted from HMG 3.7 / HMG5 (Oct 2026) for MiniGUI Extended Edition.

 TAB with a "TabView" look: accent-coloured strip behind the tabs and the
 selected tab drawn as a rounded pill.

   TabSetModern ( hTab, [nR,nG,nB strip], [nR,nG,nB pill], [nR,nG,nB text],
                  [nR,nG,nB selected text], [nMinTabWidth] ) --> lOk
   TabClearModern ( hTab ) --> lOk          back to the native look
   IsTabModern ( hTab ) --> lModern
   TabDrawItem ( lParam ) --> lHandled      called from Events on WM_DRAWITEM

 What was measured on a themed tab (comctl32 6.10):
   - SysTabControl32 sends no NM_CUSTOMDRAW, but TCS_OWNERDRAWFIXED works and
     can be switched on at run time (SetWindowLongPtr + SWP_FRAMECHANGED): the
     parent then gets WM_DRAWITEM with CtlType ODT_TAB;
   - the strip behind the tabs is not an item, so it is painted from a subclass
     answering WM_ERASEBKGND;
   - TCM_SETMINTABWIDTH widens the tabs.
 Owner-drawn tabs show text only (no tab images).

 Design notes (from HMG5):
   Colours live in per-window data hung on the subclass (dwRefData) instead of
   a fixed slot table, so there is no limit, no stale "already subclassed"
   flag when a slot is reused, and the data is freed on WM_NCDESTROY; brushes
   are created once per TabSetModern, not on every erase.

 Copyright 2026 HMG5 / MiniGUI Extended contributors
---------------------------------------------------------------------------*/
#define _WIN32_IE 0x0501

#include <mgdefs.h>
#include <commctrl.h>

#include "hbapi.h"

/* Required dependency: c_dark.c supplies the active system / dark palette. */
extern COLORREF   HMG_SysColor( int nIndex );

#define HMG_MODERNTAB_ID   0x484D5203

typedef struct
{
   COLORREF cStrip;
   COLORREF cPill;
   COLORREF cText;
   COLORREF cTextSel;
   HBRUSH   hStrip;
   HBRUSH   hPill;
   BOOL     bAddedOwnerDraw;
   BOOL     bMinWidthChanged;
   int      nOldMinWidth;
} HMG_MODERN_TAB;

static LRESULT CALLBACK HMG_ModernTabProc( HWND, UINT, WPARAM, LPARAM, UINT_PTR, DWORD_PTR );

static HMG_MODERN_TAB *HMG_ModernTabGet( HWND hWnd )
{
   DWORD_PTR   dwRef = 0;
   if( hWnd != NULL && GetWindowSubclass( hWnd, HMG_ModernTabProc, HMG_MODERNTAB_ID, &dwRef ) )
   {
      return ( HMG_MODERN_TAB * ) dwRef;
   }

   return NULL;
}

static void HMG_ModernTabFreeBrushes( HMG_MODERN_TAB *p )
{
   if( p == NULL )
   {
      return;
   }

   if( p->hStrip != NULL )
   {
      DeleteObject( p->hStrip );
      p->hStrip = NULL;
   }

   if( p->hPill != NULL )
   {
      DeleteObject( p->hPill );
      p->hPill = NULL;
   }
}

/* Change a window style and force non-client recalculation. Roll back the
   style if SetWindowPos fails. */
static BOOL HMG_SetWindowStyle( HWND hWnd, LONG_PTR lOldStyle, LONG_PTR lNewStyle )
{
   LONG_PTR lResult;

   SetLastError( 0 );
   lResult = SetWindowLongPtr( hWnd, GWL_STYLE, lNewStyle );
   if( lResult == 0 && GetLastError() != 0 )
   {
      return FALSE;
   }

   if( !SetWindowPos( hWnd, NULL, 0, 0, 0, 0, SWP_NOMOVE | SWP_NOSIZE | SWP_NOZORDER | SWP_FRAMECHANGED ) )
   {
      SetLastError( 0 );
      SetWindowLongPtr( hWnd, GWL_STYLE, lOldStyle );
      SetWindowPos( hWnd, NULL, 0, 0, 0, 0, SWP_NOMOVE | SWP_NOSIZE | SWP_NOZORDER | SWP_FRAMECHANGED );
      return FALSE;
   }

   return TRUE;
}

static LRESULT CALLBACK HMG_ModernTabProc( HWND hWnd, UINT msg, WPARAM wParam, LPARAM lParam, UINT_PTR uIdSubclass, DWORD_PTR dwRefData )
{
   HMG_MODERN_TAB *p = ( HMG_MODERN_TAB * ) dwRefData;

   switch( msg )
   {
      case WM_ERASEBKGND:
         {
            RECT  rc, rcDisp;

            if( p == NULL || p->hPill == NULL || p->hStrip == NULL || !GetClientRect( hWnd, &rc ) )
            {
               break;
            }

            /* The page area gets the pill colour so the selected tab (same colour)
            looks joined to its content. Body first, then only the tab strip
            (top of the control down to the top of the display rectangle). */
            rcDisp = rc;
            SendMessage( hWnd, TCM_ADJUSTRECT, ( WPARAM ) FALSE, ( LPARAM ) & rcDisp );
            FillRect( ( HDC ) wParam, &rc, p->hPill );
            rc.bottom = rcDisp.top;
            FillRect( ( HDC ) wParam, &rc, p->hStrip );
            return 1;
         }

      case WM_NCDESTROY:
         RemoveWindowSubclass( hWnd, HMG_ModernTabProc, uIdSubclass );
         HMG_ModernTabFreeBrushes( p );
         LocalFree( ( HLOCAL ) p );
         break;
   }

   return DefSubclassProc( hWnd, msg, wParam, lParam );
}

static void HMG_DrawModernTabItem( HMG_MODERN_TAB *p, LPDRAWITEMSTRUCT pDI )
{
   TCHAR    szText[256];
   TCITEM   tii;
   HFONT    hFont;
   RECT     rcText = pDI->rcItem;
   HPEN     hPen = NULL;
   int      nSavedDC;

   if( p == NULL || pDI == NULL || pDI->hDC == NULL )
   {
      return;
   }

   nSavedDC = SaveDC( pDI->hDC );
   if( nSavedDC == 0 )
   {
      return;
   }

   szText[0] = 0;
   tii.mask = TCIF_TEXT;
   tii.pszText = szText;
   tii.cchTextMax = 255;
   TabCtrl_GetItem( pDI->hwndItem, pDI->itemID, &tii );

   hFont = ( HFONT ) SendMessage( pDI->hwndItem, WM_GETFONT, 0, 0 );
   if( hFont != NULL )
   {
      SelectObject( pDI->hDC, hFont );
   }

   SetBkMode( pDI->hDC, TRANSPARENT );

   if( pDI->itemState & ODS_SELECTED )
   {
      HGDIOBJ  hOldB = HGDI_ERROR;
      HGDIOBJ  hOldP = HGDI_ERROR;

      hPen = CreatePen( PS_SOLID, 1, p->cPill );
      if( p->hPill != NULL )
      {
         hOldB = SelectObject( pDI->hDC, p->hPill );
      }

      if( hPen != NULL )
      {
         hOldP = SelectObject( pDI->hDC, hPen );
      }

      /* Draw only when both GDI objects were selected successfully. */
      if( hOldB != NULL && hOldB != HGDI_ERROR && hOldP != NULL && hOldP != HGDI_ERROR )
      {
         /* selected tab's rcItem is taller; sink the pill by a couple of pixels */
         RoundRect( pDI->hDC, pDI->rcItem.left + 2, pDI->rcItem.top + 2, pDI->rcItem.right - 2, pDI->rcItem.bottom - 1, 8, 8 );
      }

      SetTextColor( pDI->hDC, p->cTextSel );
   }
   else
   {
      SetTextColor( pDI->hDC, p->cText );
   }

   rcText.left += 8;
   rcText.right -= 4;
   DrawText( pDI->hDC, szText, -1, &rcText, DT_LEFT | DT_VCENTER | DT_SINGLELINE | DT_END_ELLIPSIS );

   RestoreDC( pDI->hDC, nSavedDC );
   if( hPen != NULL )
   {
      DeleteObject( hPen );
   }
}

/* Controls of a TAB PAGE are siblings (children of the form) placed over the
   display area: repainting the whole TAB covers them. So the TAB is repainted
   first, then, bottom to top in z-order, the visible siblings that overlap it. */
static void HMG_RepaintModernTab( HWND hTab )
{
   HWND  hParent = GetParent( hTab );
   HWND  hSib;
   RECT  rcTab, rcSib, rcIntersect;

   InvalidateRect( hTab, NULL, TRUE );
   if( hParent == NULL )
   {
      return;
   }

   if( !GetWindowRect( hTab, &rcTab ) )
   {
      return;
   }

   UpdateWindow( hTab );

   for( hSib = GetWindow( hTab, GW_HWNDPREV ); hSib != NULL; hSib = GetWindow( hSib, GW_HWNDPREV ) )
   {
      if( !IsWindowVisible( hSib ) )
      {
         continue;
      }

      if( GetWindowRect( hSib, &rcSib ) && IntersectRect( &rcIntersect, &rcSib, &rcTab ) )
      {
         RedrawWindow( hSib, NULL, NULL, RDW_INVALIDATE | RDW_ERASE | RDW_UPDATENOW );
      }
   }
}

static BOOL HMG_IsTabControl( HWND hWnd )
{
   TCHAR aClass[32];
   return IsWindow( hWnd ) && GetClassName( hWnd, aClass, 31 ) > 0 && _tcsicmp( aClass, WC_TABCONTROL ) == 0;
}

static COLORREF HMG_ModernTabColor( int nParam, int nSysColor )
{
   if( HB_ISNUM( nParam ) && HB_ISNUM( nParam + 1 ) && HB_ISNUM( nParam + 2 ) )
   {
      return RGB( hb_parni( nParam ), hb_parni( nParam + 1 ), hb_parni( nParam + 2 ) );
   }

   /* Prefer dark palette when dark mode is active */
   return HMG_SysColor( nSysColor );
}

/* Callable from C (used by c_dark.c) */
static BOOL HMG_TabModernApply( HWND hWnd, COLORREF cStrip, COLORREF cPill, COLORREF cText, COLORREF cTextSel, int nMinWidth );

BOOL HMG_TabApplyModern( HWND hTab, COLORREF cStrip, COLORREF cPill, COLORREF cText, COLORREF cTextSel )
{
   return HMG_IsTabControl( hTab ) && HMG_TabModernApply( hTab, cStrip, cPill, cText, cTextSel, -1 );
}

HB_FUNC( TABSETMODERN )
{
   HWND  hWnd = hmg_par_raw_HWND( 1 );

   if( !HMG_IsTabControl( hWnd ) )
   {
      hb_retl( FALSE );
      return;
   }

   /* colours: each RGB triple is optional; missing -> system / dark palette */
   hb_retl
   (
      HMG_TabModernApply
         (
            hWnd,
            HMG_ModernTabColor( 2, COLOR_HIGHLIGHT ),
            HMG_ModernTabColor( 5, COLOR_WINDOW ),
            HMG_ModernTabColor( 8, COLOR_HIGHLIGHTTEXT ),
            HMG_ModernTabColor( 11, COLOR_WINDOWTEXT ),
            HB_ISNUM( 14 ) ? hb_parni( 14 ) : -1
         )
   );
}

static BOOL HMG_TabModernApply( HWND hWnd, COLORREF cStrip, COLORREF cPill, COLORREF cText, COLORREF cTextSel, int nMinWidth )
{
   HMG_MODERN_TAB *p;
   HBRUSH         hStrip, hPill;
   BOOL           bNew, bAddedStyle = FALSE;
   LONG_PTR       lStyle, lNewStyle;

   if( !HMG_IsTabControl( hWnd ) )
   {
      return FALSE;
   }

   p = HMG_ModernTabGet( hWnd );
   bNew = ( p == NULL );
   if( bNew )
   {
      p = ( HMG_MODERN_TAB * ) LocalAlloc( LPTR, sizeof( HMG_MODERN_TAB ) );
      if( p == NULL )
      {
         return FALSE;
      }
   }

   /* Allocate both replacement brushes before changing the live state. */
   hStrip = CreateSolidBrush( cStrip );
   hPill = CreateSolidBrush( cPill );
   if( hStrip == NULL || hPill == NULL )
   {
      if( hStrip != NULL )
      {
         DeleteObject( hStrip );
      }

      if( hPill != NULL )
      {
         DeleteObject( hPill );
      }

      if( bNew )
      {
         LocalFree( ( HLOCAL ) p );
      }

      return FALSE;
   }

   if( bNew && !SetWindowSubclass( hWnd, HMG_ModernTabProc, HMG_MODERNTAB_ID, ( DWORD_PTR ) p ) )
   {
      DeleteObject( hStrip );
      DeleteObject( hPill );
      LocalFree( ( HLOCAL ) p );
      return FALSE;
   }

   lStyle = GetWindowLongPtr( hWnd, GWL_STYLE );
   if( !( lStyle & TCS_OWNERDRAWFIXED ) )
   {
      lNewStyle = lStyle | TCS_OWNERDRAWFIXED;
      if( !HMG_SetWindowStyle( hWnd, lStyle, lNewStyle ) )
      {
         if( bNew )
         {
            RemoveWindowSubclass( hWnd, HMG_ModernTabProc, HMG_MODERNTAB_ID );
            LocalFree( ( HLOCAL ) p );
         }

         DeleteObject( hStrip );
         DeleteObject( hPill );
         return FALSE;
      }

      bAddedStyle = TRUE;
   }

   if( bNew )
   {
      p->bAddedOwnerDraw = bAddedStyle;
   }

   HMG_ModernTabFreeBrushes( p );
   p->cStrip = cStrip;
   p->cPill = cPill;
   p->cText = cText;
   p->cTextSel = cTextSel;
   p->hStrip = hStrip;
   p->hPill = hPill;

   if( nMinWidth >= 0 )
   {
      if( !p->bMinWidthChanged )
      {
         p->nOldMinWidth = ( int ) SendMessage( hWnd, TCM_SETMINTABWIDTH, 0, ( LPARAM ) nMinWidth );
         p->bMinWidthChanged = TRUE;
      }
      else
      {
         SendMessage( hWnd, TCM_SETMINTABWIDTH, 0, ( LPARAM ) nMinWidth );
      }
   }

   HMG_RepaintModernTab( hWnd );
   return TRUE;
}

HB_FUNC( TABCLEARMODERN )
{
   HWND           hWnd = hmg_par_raw_HWND( 1 );
   HMG_MODERN_TAB *p = HMG_ModernTabGet( hWnd );
   LONG_PTR       lStyle, lNewStyle;

   if( p == NULL )
   {
      hb_retl( FALSE );
      return;
   }

   /* Restore only the style this implementation added. If that operation
      fails, keep the subclass and its resources intact for a later retry. */
   if( p->bAddedOwnerDraw )
   {
      lStyle = GetWindowLongPtr( hWnd, GWL_STYLE );
      lNewStyle = lStyle &~( ( LONG_PTR ) TCS_OWNERDRAWFIXED );
      if( !HMG_SetWindowStyle( hWnd, lStyle, lNewStyle ) )
      {
         hb_retl( FALSE );
         return;
      }
   }

   if( p->bMinWidthChanged )
   {
      SendMessage( hWnd, TCM_SETMINTABWIDTH, 0, ( LPARAM ) p->nOldMinWidth );
   }

   if( !RemoveWindowSubclass( hWnd, HMG_ModernTabProc, HMG_MODERNTAB_ID ) )
   {
      hb_retl( FALSE );
      return;
   }

   HMG_ModernTabFreeBrushes( p );
   LocalFree( ( HLOCAL ) p );

   HMG_RepaintModernTab( hWnd );
   hb_retl( TRUE );
}

HB_FUNC( TABDRAWITEM )
{
   LPDRAWITEMSTRUCT  pDI = ( LPDRAWITEMSTRUCT ) hmg_par_raw_HANDLE( 1 );
   HMG_MODERN_TAB    *p;

   if( pDI == NULL || pDI->CtlType != ODT_TAB || ( p = HMG_ModernTabGet( pDI->hwndItem ) ) == NULL )
   {
      hb_retl( FALSE );
      return;
   }

   HMG_DrawModernTabItem( p, pDI );
   hb_retl( TRUE );
}

HB_FUNC( ISTABMODERN )
{
   hb_retl( HMG_ModernTabGet( hmg_par_raw_HWND( 1 ) ) != NULL );
}
