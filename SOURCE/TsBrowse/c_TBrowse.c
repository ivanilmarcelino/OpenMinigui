/***************************************************************
   This file contains the special painting routines used by TSBrowse Class
   Last update: 04/19/2017
***************************************************************/
#define _WIN32_IE    0x0500

#include <mgdefs.h>
#include <commctrl.h>

#include "hbvm.h"

#ifdef UNICODE
#include "hbwinuni.h"
LPWSTR            AnsiToWide( LPCSTR );
#endif
void              WndBoxDraw( HDC, LPRECT, HPEN, HPEN, int, BOOL );
void              cDrawCursor( HWND, LPRECT, long, COLORREF );
static void       DrawCheck( HDC, LPRECT, HPEN, int, BOOL );
static void       GoToPoint( HDC, int, int );
static void       DegradColor( HDC, RECT *, COLORREF, signed long );

// static variable
static HWND       hwndMDIClient;

// global variable
extern PHB_DYNS   g_ListenerDyns;

LRESULT CALLBACK WndProcBrw( HWND hWnd, UINT message, WPARAM wParam, LPARAM lParam )
{
   static PHB_SYMB   pSymbol = NULL;
   LRESULT           r = 0;

   if( !pSymbol )
   {
      pSymbol = hb_dynsymSymbol( hb_dynsymGet( hb_dynsymName( g_ListenerDyns ) ) );
   }

   if( pSymbol )
   {
#ifndef __XHARBOUR__
      // Do not touch the Harbour VM stack unless this thread can re-enter it.
      if( hb_vmRequestReenter() )
      {
#endif
         hb_vmPushSymbol( pSymbol );
         hb_vmPushNil();
         hb_vmPushNumInt( ( LONG_PTR ) hWnd );
         hb_vmPushLong( message );
         hb_vmPushNumInt( wParam );
         hb_vmPushNumInt( lParam );
         hb_vmDo( 4 );

         r = hmg_par_LRESULT( -1 );

#ifndef __XHARBOUR__
         // Restore only after reading the callback's return value.
         hb_vmRequestRestore();
      }
#endif
   }
   if( r != 0 )
   {
      return r;
   }
   else
   {
      return DefWindowProc( hWnd, message, wParam, lParam );
   }
}

LRESULT CALLBACK WndProcMDI( HWND hWnd, UINT message, WPARAM wParam, LPARAM lParam )
{
   static PHB_SYMB   pSymbol = NULL;
   long int          r;

   if( !pSymbol )
   {
      pSymbol = hb_dynsymSymbol( hb_dynsymGet( hb_dynsymName( g_ListenerDyns ) ) );
   }

   if( pSymbol )
   {
      hb_vmPushSymbol( pSymbol );
      hb_vmPushNil();
      hb_vmPushNumInt( ( LONG_PTR ) hWnd );
      hb_vmPushLong( message );
      hb_vmPushNumInt( wParam );
      hb_vmPushNumInt( lParam );
      hb_vmDo( 4 );
   }

   r = hb_parnl( -1 );

   if( r != 0 )
   {
      return r;
   }
   else
   {
      return DefFrameProc( hWnd, hwndMDIClient, message, wParam, lParam );
   }
}

HB_FUNC( REGISTER_CLASS )
{
#ifdef UNICODE
   void        *hClassName;
   LPCTSTR     lpClassName = HB_PARSTR( 1, &hClassName, NULL );
#else
   const char  *lpClassName = hb_parc( 1 );
#endif
   WNDCLASS    WndClass;

   WndClass.style = CS_DBLCLKS;
   hwndMDIClient = HB_ISNIL( 3 ) ? 0 : hmg_par_raw_HWND( 3 );
   if( hwndMDIClient )
   {
      WndClass.lpfnWndProc = WndProcMDI;
   }
   else
   {
      WndClass.lpfnWndProc = WndProcBrw;
   }

   WndClass.cbClsExtra = 0;
   WndClass.cbWndExtra = 0;
   WndClass.hInstance = GetModuleHandle( NULL );
   WndClass.hIcon = 0;
   WndClass.hCursor = LoadCursor( NULL, IDC_ARROW );
   WndClass.hbrBackground = HB_ISNIL( 2 ) ? ( HBRUSH ) ( COLOR_WINDOW + 1 ) : hmg_par_raw_HBRUSH( 2 );
   WndClass.lpszMenuName = NULL;
   WndClass.lpszClassName = lpClassName;

   hb_retl( RegisterClass( &WndClass ) );

#ifdef UNICODE
   hb_strfree( hClassName );
#endif
}

HB_FUNC( _CREATEWINDOWEX )
{
   HWND        hWnd;
   DWORD       dwExStyle = hmg_par_DWORD( 1 );
#ifdef UNICODE
   void        *hClassName;
   LPCTSTR     cClass = HB_PARSTR( 2, &hClassName, NULL );
   void        *hTitle;
   LPCTSTR     cTitle = HB_PARSTR( 3, &hTitle, NULL );
#else
   LPCSTR      cClass = ( LPCSTR ) hb_parc( 2 );
   LPCSTR      cTitle = ( LPCSTR ) hb_parc( 3 );
#endif
   DWORD       dwStyle = hmg_par_DWORD( 4 );
   int         x = HB_ISNIL( 5 ) ? 0 : hb_parni( 5 );
   int         y = HB_ISNIL( 6 ) ? 0 : hb_parni( 6 );
   int         nWidth = HB_ISNIL( 7 ) ? 0 : hb_parni( 7 );
   int         nHeight = HB_ISNIL( 8 ) ? 0 : hb_parni( 8 );
   HWND        hWndParent = hmg_par_raw_HWND( 9 );
   HMENU       hMenu = ( HMENU ) NULL;
   HINSTANCE   hInstance = hmg_par_raw_HINSTANCE( 11 );

   hWnd = CreateWindowEx( dwExStyle, cClass, cTitle, dwStyle, x, y, nWidth, nHeight, hWndParent, hMenu, hInstance, NULL );

   hmg_ret_raw_HWND( hWnd );

#ifdef UNICODE
   hb_strfree( hClassName );
   hb_strfree( hTitle );
#endif
}

void MaskRegion( HDC hdc, RECT *rct, COLORREF cTransparentColor, COLORREF cBackgroundColor )
{
   HDC      hdcTemp, hdcObject, hdcBack, hdcMem;
   POINT    ptSize;
   COLORREF cColor;
   HBITMAP  bmAndObject, bmAndBack, bmBackOld, bmObjectOld, bmAndTemp, bmTempOld, bmAndMem, bmMemOld;
   HBRUSH   hBrush, hBrOld;

   ptSize.x = rct->right - rct->left + 1;
   ptSize.y = rct->bottom - rct->top + 1;

   hBrush = CreateSolidBrush( cBackgroundColor );

   hdcTemp = CreateCompatibleDC( hdc );
   hdcObject = CreateCompatibleDC( hdc );
   hdcBack = CreateCompatibleDC( hdc );
   hdcMem = CreateCompatibleDC( hdc );

   bmAndTemp = CreateCompatibleBitmap( hdc, ptSize.x, ptSize.y );
   bmAndMem = CreateCompatibleBitmap( hdc, ptSize.x, ptSize.y );
   bmAndObject = CreateBitmap( ptSize.x, ptSize.y, 1, 1, NULL );
   bmAndBack = CreateBitmap( ptSize.x, ptSize.y, 1, 1, NULL );

   bmTempOld = ( HBITMAP ) SelectObject( hdcTemp, bmAndTemp );
   bmMemOld = ( HBITMAP ) SelectObject( hdcMem, bmAndMem );
   bmBackOld = ( HBITMAP ) SelectObject( hdcBack, bmAndBack );
   bmObjectOld = ( HBITMAP ) SelectObject( hdcObject, bmAndObject );

   hBrOld = ( HBRUSH ) SelectObject( hdcMem, hBrush );

   BitBlt( hdcTemp, 0, 0, ptSize.x, ptSize.y, hdc, rct->left, rct->top, SRCCOPY );

   SetMapMode( hdcTemp, GetMapMode( hdc ) );

   cColor = SetBkColor( hdcTemp, cTransparentColor );

   BitBlt( hdcObject, 0, 0, ptSize.x, ptSize.y, hdcTemp, 0, 0, SRCCOPY );

   SetBkColor( hdcTemp, cColor );

   BitBlt( hdcBack, 0, 0, ptSize.x, ptSize.y, hdcObject, 0, 0, NOTSRCCOPY );
   PatBlt( hdcMem, 0, 0, ptSize.x, ptSize.y, PATCOPY );
   BitBlt( hdcMem, 0, 0, ptSize.x, ptSize.y, hdcObject, 0, 0, SRCAND );
   BitBlt( hdcTemp, 0, 0, ptSize.x, ptSize.y, hdcBack, 0, 0, SRCAND );
   BitBlt( hdcMem, 0, 0, ptSize.x, ptSize.y, hdcTemp, 0, 0, SRCPAINT );
   BitBlt( hdc, rct->left, rct->top, ptSize.x, ptSize.y, hdcMem, 0, 0, SRCCOPY );

   DeleteObject( SelectObject( hdcMem, hBrOld ) );
   DeleteObject( SelectObject( hdcTemp, bmTempOld ) );
   DeleteObject( SelectObject( hdcMem, bmMemOld ) );
   DeleteObject( SelectObject( hdcBack, bmBackOld ) );
   DeleteObject( SelectObject( hdcObject, bmObjectOld ) );
   DeleteDC( hdcMem );
   DeleteDC( hdcBack );
   DeleteDC( hdcObject );
   DeleteDC( hdcTemp );
}

void DrawBitmap( HDC hDC, HBITMAP hBitmap, int wRow, int wCol, int wWidth, int wHeight, DWORD dwRaster )
{
   HDC      hDCmem = CreateCompatibleDC( hDC );
   BITMAP   bitmap;
   HBITMAP  hBmpOld;

   if( !dwRaster )
   {
      dwRaster = SRCCOPY;
   }

   hBmpOld = ( HBITMAP ) SelectObject( hDCmem, hBitmap );
   GetObject( hBitmap, sizeof( BITMAP ), ( LPVOID ) &bitmap );

   if( wWidth && ( wWidth != bitmap.bmWidth || wHeight != bitmap.bmHeight ) )
   {
      StretchBlt( hDC, wCol, wRow, wWidth, wHeight, hDCmem, 0, 0, bitmap.bmWidth, bitmap.bmHeight, dwRaster );
   }
   else
   {
      BitBlt( hDC, wCol, wRow, bitmap.bmWidth, bitmap.bmHeight, hDCmem, 0, 0, dwRaster );
   }

   SelectObject( hDCmem, hBmpOld );
   DeleteDC( hDCmem );
}

void DrawMasked( HDC hDC, HBITMAP hbm, int wRow, int wCol )
{
   HDC      hDcBmp = CreateCompatibleDC( hDC );
   HDC      hDcMask;
   HBITMAP  hBmpMask, hOldBmp2, hOldBmp1 = ( HBITMAP ) SelectObject( hDcBmp, hbm );
   BITMAP   bm;
   COLORREF rgbBack;

   if( GetPixel( hDcBmp, 0, 0 ) != GetSysColor( 15 ) )
   {
      GetObject( hbm, sizeof( BITMAP ), ( LPSTR ) & bm );
      hDcMask = CreateCompatibleDC( hDC );
      hBmpMask = CreateCompatibleBitmap( hDcMask, bm.bmWidth, bm.bmHeight );
      hOldBmp2 = ( HBITMAP ) SelectObject( hDcMask, hBmpMask );
      rgbBack = SetBkColor( hDcBmp, GetPixel( hDcBmp, 0, 0 ) );
      BitBlt( hDcMask, wRow, wCol, bm.bmWidth, bm.bmHeight, hDcBmp, 0, 0, SRCCOPY );
      SetBkColor( hDcBmp, rgbBack );

      BitBlt( hDC, wRow, wCol, bm.bmWidth, bm.bmHeight, hDcBmp, 0, 0, SRCINVERT );
      BitBlt( hDC, wRow, wCol, bm.bmWidth, bm.bmHeight, hDcMask, 0, 0, SRCAND );
      BitBlt( hDC, wRow, wCol, bm.bmWidth, bm.bmHeight, hDcBmp, 0, 0, SRCINVERT );

      BitBlt( hDcBmp, 0, 0, bm.bmWidth, bm.bmHeight, hDC, wRow, wCol, SRCCOPY );

      SelectObject( hDcMask, hOldBmp2 );
      DeleteObject( hBmpMask );
      DeleteDC( hDcMask );
   }

   SelectObject( hDcBmp, hOldBmp1 );
   DeleteDC( hDcBmp );
}

extern HINSTANCE GetResources( void );
extern HBITMAP HMG_LoadPngPicture( const char *, int, int, HWND, int, long, BOOL );
WINGDIAPI BOOL WINAPI GdiFlush( void );
extern BOOL HMG_DrawPngBitmap( HDC, HBITMAP, int, int, int, int, BOOL );
extern void RegisterResource( HANDLE, LPCSTR );

static HBITMAP CreateAlphaBitmap( int width, int height, DWORD ** pixels )
{
   BITMAPINFO info;

   ZeroMemory( &info, sizeof( info ) );
   info.bmiHeader.biSize = sizeof( BITMAPINFOHEADER );
   info.bmiHeader.biWidth = width;
   info.bmiHeader.biHeight = -height;
   info.bmiHeader.biPlanes = 1;
   info.bmiHeader.biBitCount = 32;
   info.bmiHeader.biCompression = BI_RGB;
   return CreateDIBSection( NULL, &info, DIB_RGB_COLORS, ( void ** ) pixels, NULL, 0 );
}

static HBITMAP IconToAlphaBitmap( HICON icon, int size )
{
   HDC     dc;
   HBITMAP dark, light, old;
   DWORD   * darkPixels, * lightPixels;
   size_t  i, count;
   BOOL    drawn = FALSE;

   dc = CreateCompatibleDC( NULL );
   if( !dc )
   {
      return NULL;
   }

   dark = CreateAlphaBitmap( size, size, &darkPixels );
   light = CreateAlphaBitmap( size, size, &lightPixels );
   if( dark && light )
   {
      old = ( HBITMAP ) SelectObject( dc, dark );
      if( old )
      {
         // On black the RGB is premultiplied; the difference on white gives
         // the uncovered fraction for both alpha icons and classic AND masks.
         drawn = PatBlt( dc, 0, 0, size, size, BLACKNESS ) &&
                 DrawIconEx( dc, 0, 0, icon, size, size, 0, NULL, DI_NORMAL );
         if( drawn && SelectObject( dc, light ) )
         {
            drawn = PatBlt( dc, 0, 0, size, size, WHITENESS ) &&
                    DrawIconEx( dc, 0, 0, icon, size, size, 0, NULL, DI_NORMAL );
         }
         else
         {
            drawn = FALSE;
         }
         SelectObject( dc, old );
      }
   }

   if( drawn )
   {
      GdiFlush();
      count = ( size_t ) size * size;
      for( i = 0; i < count; ++i )
      {
         int alpha = 255 - ( ( int ) ( lightPixels[ i ] & 0xFF ) -
                             ( int ) ( darkPixels[ i ] & 0xFF ) );
         darkPixels[ i ] = ( darkPixels[ i ] & 0x00FFFFFFUL ) |
                           ( ( DWORD ) HB_MIN( 255, alpha ) << 24 );
      }
   }
   else if( dark )
   {
      DeleteObject( dark );
      dark = NULL;
   }

   if( light )
   {
      DeleteObject( light );
   }
   DeleteDC( dc );
   return dark;
}

HB_FUNC( LOADPNGBITMAP )
{
   HBITMAP bitmap = HMG_LoadPngPicture( hb_parc( 1 ), hb_parnidef( 2, -1 ),
                                       hb_parnidef( 3, -1 ), NULL, 0, -1, TRUE );

   if( bitmap )
   {
      DIBSECTION dib;

      // A few resources have a solid background baked into the image.
      // Only remove a colour explicitly supplied by the caller.
      if( HB_ISNUM( 4 ) && GetObject( bitmap, sizeof( dib ), &dib ) == sizeof( dib ) )
      {
         COLORREF key = ( COLORREF ) hb_parnl( 4 );
         DWORD    opaqueKey = 0xFF000000UL | ( ( DWORD ) GetRValue( key ) << 16 ) |
                              ( ( DWORD ) GetGValue( key ) << 8 ) | GetBValue( key );
         DWORD    * pixels = ( DWORD * ) dib.dsBm.bmBits;
         size_t   i, count = ( size_t ) dib.dsBm.bmWidth * dib.dsBm.bmHeight;

         for( i = 0; i < count; ++i )
         {
            if( pixels[ i ] == opaqueKey )
            {
               pixels[ i ] = 0;
            }
         }
      }
      RegisterResource( bitmap, "BMP" );
   }
   hmg_ret_raw_HANDLE( bitmap );
}

HB_FUNC( LOADICONBITMAPSIZE )
{
   int     size = hb_parni( 2 );
   HBITMAP bitmap = NULL;

   if( size > 0 && hb_parclen( 1 ) )
   {
      HICON icon = ( HICON ) LoadImageA( GetResources(), hb_parc( 1 ), IMAGE_ICON,
                                       size, size, LR_DEFAULTCOLOR );
      if( icon )
      {
         bitmap = IconToAlphaBitmap( icon, size );
         DestroyIcon( icon );
      }
   }
   if( bitmap )
   {
      RegisterResource( bitmap, "BMP" );
   }
   hmg_ret_raw_HANDLE( bitmap );
}

// Alpha-aware raster operations are opt-in to preserve the historical TSBrowse
// bitmap path unless the Harbour side explicitly enables this compatibility mode.
static BOOL s_applyAlphaRaster = FALSE;

HB_FUNC( TSSETALPHARASTER )
{
   s_applyAlphaRaster = hb_parl( 1 );
}

static DWORD ScaleRgbChannels( DWORD pixel, unsigned factor, unsigned divisor )
{
   DWORD rgb = 0;
   unsigned shift;

   for( shift = 0; shift < 24; shift += 8 )
   {
      unsigned channel = ( pixel >> shift ) & 0xFF;
      channel = ( channel * factor + divisor / 2 ) / divisor;
      rgb |= ( DWORD ) HB_MIN( channel, 255U ) << shift;
   }
   return rgb;
}

static BOOL DrawAlphaRaster( HDC dc, const BITMAP * bitmap, int row, int col,
                             int width, int height, DWORD raster )
{
   HDC      sourceDC, resultDC;
   HBITMAP  source, result, oldSource = NULL, oldResult = NULL;
   DWORD    * sourcePixels, * resultPixels;
   POINT    origin;
   HBRUSH   brush;
   int      x, y;
   size_t   i, count;
   BOOL     success = FALSE;

   // Validate dimensions and the source DIB layout before calculating row offsets
   // or allocating temporary 32-bit surfaces. This also prevents divide-by-zero
   // in the nearest-neighbour source-pixel mapping below.
   if( !dc || !bitmap || !bitmap->bmBits || bitmap->bmWidth <= 0 ||
       bitmap->bmHeight <= 0 || bitmap->bmWidthBytes <= 0 ||
       width <= 0 || height <= 0 )
   {
      return FALSE;
   }

   sourceDC = CreateCompatibleDC( dc );
   resultDC = CreateCompatibleDC( dc );
   source = CreateAlphaBitmap( width, height, &sourcePixels );
   result = CreateAlphaBitmap( width, height, &resultPixels );
   if( !sourceDC || !resultDC || !source || !result )
   {
      goto done;
   }

   // GDI raster operations work on RGB values, not premultiplied-alpha pixels.
   // Unpremultiply each source pixel for the ROP pass, while retaining its
   // original alpha in the high byte so that transparency can be restored later.
   for( y = 0; y < height; ++y )
   {
      const BYTE * bits = ( const BYTE * ) bitmap->bmBits;
      // Map each destination row to a source row (nearest-neighbour scaling).
      const DWORD * line = ( const DWORD * ) ( bits +
         ( size_t ) y * bitmap->bmHeight / height * bitmap->bmWidthBytes );
      DWORD * target = sourcePixels + ( size_t ) y * width;

      for( x = 0; x < width; ++x )
      {
         DWORD pixel = line[ ( size_t ) x * bitmap->bmWidth / width ];
         unsigned alpha = pixel >> 24;
         target[ x ] = alpha ? ( pixel & 0xFF000000UL ) |
                               ScaleRgbChannels( pixel, 255, alpha ) : 0;
      }
   }

   oldSource = ( HBITMAP ) SelectObject( sourceDC, source );
   oldResult = ( HBITMAP ) SelectObject( resultDC, result );
   if( !oldSource || !oldResult ||
       !BitBlt( resultDC, 0, 0, width, height, dc, col, row, SRCCOPY ) )
   {
      goto done;
   }

   brush = ( HBRUSH ) GetCurrentObject( dc, OBJ_BRUSH );
   if( brush )
   {
      SelectObject( resultDC, brush );
      if( GetBrushOrgEx( dc, &origin ) )
      {
         SetBrushOrgEx( resultDC, origin.x - col, origin.y - row, NULL );
      }
      SetTextColor( resultDC, GetTextColor( dc ) );
      SetBkColor( resultDC, GetBkColor( dc ) );
   }
   if( !BitBlt( resultDC, 0, 0, width, height, sourceDC, 0, 0, raster ) )
   {
      goto done;
   }
   GdiFlush();

   // The ROP result is opaque RGB. Premultiply it by the saved source alpha
   // before handing the DIB to HMG_DrawPngBitmap; this preserves antialiased
   // edges instead of turning every non-transparent source pixel fully opaque.
   count = ( size_t ) width * height;
   for( i = 0; i < count; ++i )
   {
      DWORD alpha = sourcePixels[ i ] >> 24;
      resultPixels[ i ] = alpha ? ( alpha << 24 ) |
                                    ScaleRgbChannels( resultPixels[ i ], alpha, 255 ) : 0;
   }

   SelectObject( resultDC, oldResult );
   oldResult = NULL;
   success = HMG_DrawPngBitmap( dc, result, col, row, width, height, FALSE );

done:
   if( oldResult )
   {
      SelectObject( resultDC, oldResult );
   }
   if( oldSource )
   {
      SelectObject( sourceDC, oldSource );
   }
   if( resultDC )
   {
      DeleteDC( resultDC );
   }
   if( sourceDC )
   {
      DeleteDC( sourceDC );
   }
   if( result )
   {
      DeleteObject( result );
   }
   if( source )
   {
      DeleteObject( source );
   }
   return success;
}

static BOOL DrawAlphaBitmap( HDC dc, HBITMAP bitmap, int row, int col, int width, int height,
                             DWORD raster )
{
   DIBSECTION dib;

   // PNG and ICO loaders return 32-bit DIB sections; the demo loads BMPs as DDBs.
   if( GetObject( bitmap, sizeof( dib ), &dib ) != sizeof( dib ) ||
       dib.dsBm.bmBitsPixel != 32 || !dib.dsBm.bmBits )
   {
      return FALSE;
   }
   width = width ? width : dib.dsBm.bmWidth;
   height = height ? height : dib.dsBm.bmHeight;
   if( s_applyAlphaRaster && raster && raster != SRCCOPY && width > 0 && height > 0 &&
       DrawAlphaRaster( dc, &dib.dsBm, row, col, width, height, raster ) )
   {
      return TRUE;
   }
   return HMG_DrawPngBitmap( dc, bitmap, col, row, width, height, FALSE );
}

HB_FUNC( TSDRAWCELL )
{
   HWND     hWnd = hmg_par_raw_HWND( 1 );
   HDC      hDC = hmg_par_raw_HDC( 2 );
   int      nRow = hb_parni( 3 );
   int      nColumn = hb_parni( 4 );
   int      nWidth = hb_parni( 5 );
#ifndef UNICODE
   LPSTR    cData = ( LPSTR ) hb_parc( 6 );
#else
   LPWSTR   cData = AnsiToWide( ( char * ) hb_parc( 6 ) );
#endif
   int      nLen = ( int ) lstrlen( cData );
   DWORD    nAlign = hb_parnl( 7 );
   COLORREF clrFore = hb_parnl( 8 );
   COLORREF clrBack = hb_parnl( 9 );
   HFONT    hFont = hmg_par_raw_HFONT( 10 );
   HBITMAP  hBitMap = hmg_par_raw_HBITMAP( 11 );
   int      nHeightCell = hb_parni( 12 );
   BOOL     b3DLook = hb_parl( 13 );
   int      nLineStyle = hb_parni( 14 );
   COLORREF clrLine = hb_parnl( 15 );
   int      nHeadFoot = hb_parni( 16 );
   int      nHeightHead = hb_parni( 17 );
   int      nHeightFoot = hb_parni( 18 );
   int      nHeightSuper = hb_parni( 19 );
   int      nHeightSpec = hb_parni( 20 );
   BOOL     bAdjBmp = hb_parl( 21 );
   BOOL     bMultiLine = hb_parl( 22 );
   int      nVAlign = hb_parni( 23 );
   int      nVertText = hb_parni( 24 );
   COLORREF clrTo = hb_parnl( 25 );
   BOOL     bOpaque = hb_parl( 26 );

   // HBRUSH   wBrush       = ( HBRUSH ) HB_PARNL( 27 );
   BOOL     b3DInv = HB_ISNIL( 28 ) ? FALSE : !hb_parl( 28 );
   BOOL     b3D = HB_ISNIL( 28 ) ? FALSE : TRUE;
   COLORREF nClr3DL = hb_parnl( 29 );
   COLORREF nClr3DS = hb_parnl( 30 );
   long     lCursor = hb_parnl( 31 );
   BOOL     bSelec = HB_ISNIL( 32 ) ? FALSE : hb_parl( 32 );
   int      nBitmapMask = hb_parni( 33 ); // SergKis 11.11.21
   int      ixLayOut = HIWORD( nAlign );
   int      iAlign = LOWORD( nAlign );

   BOOL     bGrid = ( nLineStyle > 0 ? TRUE : FALSE );
   BOOL     bHeader = ( nHeadFoot == 1 ? TRUE : FALSE );
   BOOL     bFooter = ( nHeadFoot == 2 ? TRUE : FALSE );
   BOOL     bSuper = ( nHeadFoot == 3 ? TRUE : FALSE );
   BOOL     bSpecHd = ( nHeadFoot == 4 ? TRUE : FALSE );
   BOOL     bChecked = ( nVertText == 3 ? TRUE : FALSE );
   BOOL     bBrush = FALSE;
   BOOL     bDegrad = ( bBrush || clrTo == clrBack ? FALSE : TRUE );
   HFONT    hOldFont = NULL;
   BOOL     bDestroyDC = FALSE;
   HPEN     hGrayPen = CreatePen( PS_SOLID, 1, clrLine );
   HPEN     hWhitePen = CreatePen( PS_SOLID, 1, GetSysColor( COLOR_BTNHIGHLIGHT ) );

   RECT     rct;
   BITMAP   bm;
   int      nTop, nLeft, nBkOld, iFlags;
   SIZE     size;
   int      iTxtW = 0;
   BOOL     bDraw = FALSE;

   memset( &bm, 0, sizeof( BITMAP ) );

   // A caller may pass a NULL HDC; acquire one before making any GDI calls.
   if( !hDC )
   {
      bDestroyDC = TRUE;
      hDC = GetDC( hWnd );
   }

   if( !hDC )
   {
      // Release resources allocated before the DC acquisition attempt.
      DeleteObject( hGrayPen );
      DeleteObject( hWhitePen );
      hb_retl( FALSE );
#ifdef UNICODE
      hb_xfree( ( TCHAR * ) cData );
#endif
      return;
   }

   if( GetTextExtentPoint32( hDC, cData, nLen, &size ) )
   {
      iTxtW = size.cx;
   }

   if( hFont )
   {
      hOldFont = ( HFONT ) SelectObject( hDC, hFont );
   }

   GetClientRect( hWnd, &rct );

   SetTextColor( hDC, clrFore );
   SetBkColor( hDC, clrBack );
   if( nRow == 0 )
   {
      if( bSpecHd )
      {
         rct.top = ( nHeightHead + nHeightSuper - ( nHeightSuper ? 1 : 0 ) );
      }
      else
      {
         rct.top = ( bHeader ? nHeightSuper - ( nHeightSuper ? 1 : 0 ) : 0 );
      }
   }
   else
   {
      rct.top = ( bFooter ? rct.bottom - nHeightFoot + 1 : nHeightHead + nHeightSuper - ( nHeightSuper ? 1 : 0 ) + nHeightSpec + ( nHeightCell * ( nRow - 1 ) ) );
   }

   rct.bottom = rct.top + ( bHeader ? nHeightHead : ( bSuper ? nHeightSuper : nHeightCell ) - 1 );
   rct.bottom = ( bSpecHd ? rct.bottom + nHeightSpec : rct.bottom );

   /* Don't let left side go beyond rct.right of Client Rect. */
   if( nColumn - ( rct.right - rct.left ) <= 0 )
   {
      rct.left = nColumn;

      /* if nWidth == -1 or -2, it indicates the last column so go to limit,
         Don't let right side go beyond rct.right of Client Rect. */
      if( ( nWidth >= 0 ) && ( ( rct.left + nWidth - rct.right ) <= 0 ) )
      {  // negative values have different meanings
         rct.right = rct.left + nWidth;
      }

      if( !bDegrad )
      {
         rct.bottom += ( bHeader ? 0 : 1 );
         rct.right += 1;

         if( !bBrush )
         {
            ExtTextOut( hDC, rct.left, rct.top, ETO_OPAQUE | ETO_CLIPPED, &rct, TEXT( "" ), 0, 0 );
         }

         rct.bottom -= ( bHeader ? 0 : 1 );
         rct.right -= 1;
      }
      else
      {
         DegradColor( hDC, &rct, clrBack, clrTo );
      }

      if( hBitMap )
      {
         if( !bAdjBmp )
         {
            GetObject( hBitMap, sizeof( BITMAP ), ( LPSTR ) & bm );
            nTop = rct.top + ( ( rct.bottom - rct.top + 1 ) / 2 ) - ( bm.bmHeight / 2 );

            switch( ixLayOut )   // bitmap layout x coordinate
            {
               case 0:           // column left
                  nLeft = rct.left;
                  break;

               case 1:           // column center (text -if any- may overwrite the bitmap)
                  nLeft = rct.left + ( ( rct.right - rct.left + 1 ) / 2 ) - ( bm.bmWidth / 2 ) - 1;
                  break;

               case 2:           // column right
                  nLeft = rct.right - ( bm.bmWidth + 1 );
                  break;

               case 3:           // left of centered text
                  nLeft = HB_MAX( rct.left, rct.left + ( ( rct.right - rct.left + 1 ) / 2 ) - ( iTxtW / 2 ) - bm.bmWidth - 2 );
                  break;

               case 4:           // right of centered text
                  nLeft = rct.left + ( ( rct.right - rct.left + 1 ) / 2 ) + ( iTxtW / 2 ) + 2;
                  break;

               default:          // a value > 4 means specific pixel location from column left
                  nLeft = rct.left + ixLayOut;
                  break;
            }
         }
         else
         {
            nTop = rct.top;
            nLeft = rct.left;
         }

         if( DrawAlphaBitmap( hDC, hBitMap, bAdjBmp && b3DLook ? nTop + 1 : nTop,
                              bAdjBmp ? rct.left - ( b3DLook ? 1 : 2 ) : nLeft,
                              bAdjBmp ? rct.right - rct.left + ( b3DLook ? 1 : 3 ) : 0,
                              bAdjBmp ? rct.bottom - rct.top - 1 : 0,
                              bSelec ? 0 : nBitmapMask ) )
         {
            if( bAdjBmp )
            {
               hBitMap = 0;
            }
         }
         else if( b3DLook )
         {
            if( bAdjBmp )
            {
               nTop = rct.top + 1;
               DrawBitmap( hDC, hBitMap, nTop, rct.left - 1, rct.right - rct.left + 1, rct.bottom - rct.top - 1, bSelec ? 0 : nBitmapMask );
               hBitMap = 0;

               if( !bOpaque )
               {
                  MaskRegion( hDC, &rct, GetPixel( hDC, nLeft, nTop ), GetBkColor( hDC ) );
               }
            }
            else if( bOpaque )
            {
               DrawBitmap( hDC, hBitMap, nTop, nLeft, 0, 0, bSelec ? 0 : nBitmapMask );
            }
            else
            {
               DrawMasked( hDC, hBitMap, nTop, nLeft );
            }
         }
         else
         {
            if( bAdjBmp )
            {
               DrawBitmap( hDC, hBitMap, rct.top, rct.left - 2, rct.right - rct.left + 3, rct.bottom - rct.top - 1, bSelec ? 0 : nBitmapMask );
               hBitMap = 0;

               if( !bOpaque )
               {
                  MaskRegion( hDC, &rct, GetPixel( hDC, nLeft, nTop ), GetBkColor( hDC ) );
               }
            }
            else if( bOpaque )
            {
               DrawBitmap( hDC, hBitMap, nTop, nLeft, 0, 0, bSelec ? 0 : nBitmapMask );
            }
            else
            {
               DrawMasked( hDC, hBitMap, nTop, nLeft );
            }
         }
      }

      if( nLen )
      {
         if( iAlign == DT_LEFT )
         {
            rct.left += ( 2 + ( hBitMap && ixLayOut == 0 ? bm.bmWidth + 1 : 0 ) );
         }

         if( iAlign == DT_RIGHT )
         {
            rct.right -= ( 2 + ( hBitMap && ixLayOut == 2 ? bm.bmWidth + 1 : 0 ) );
         }

         if( nVertText == 1 )
         {
            rct.right += ( 4 * nLen );
            rct.bottom += 10;
         }

         iFlags = iAlign | DT_NOPREFIX | nVAlign * 4 | ( bMultiLine && nVAlign < 2 ? 0 : DT_SINGLELINE );

         if( ( nVertText == 3 || nVertText == 4 ) )
         {
            DrawCheck( hDC, &rct, hWhitePen, iAlign, bChecked );
         }
         else
         {
            nBkOld = SetBkMode( hDC, TRANSPARENT );

            if( b3D )
            {
               rct.top -= 1;
               rct.left -= 1;
               rct.bottom -= 1;
               rct.right -= 1;

               SetTextColor( hDC, b3DInv ? nClr3DS : nClr3DL );
               DrawTextEx( hDC, cData, nLen, &rct, iFlags, NULL );

               rct.top += 2;
               rct.left += 2;
               rct.bottom += 2;
               rct.right += 2;

               SetTextColor( hDC, b3DInv ? nClr3DL : nClr3DS );
               DrawTextEx( hDC, cData, nLen, &rct, iFlags, NULL );

               rct.top -= 1;
               rct.left -= 1;
               rct.bottom -= 1;
               rct.right -= 1;

               SetTextColor( hDC, clrFore );
            }

            DrawTextEx( hDC, cData, nLen, &rct, iFlags, NULL );
            SetBkMode( hDC, nBkOld );
         }

         if( iAlign == DT_LEFT )
         {
            rct.left -= ( 2 + ( hBitMap && ixLayOut == 0 ? bm.bmWidth + 1 : 0 ) );
         }

         if( iAlign == DT_RIGHT )
         {
            rct.right += ( 2 + ( hBitMap && ixLayOut == 2 ? bm.bmWidth + 1 : 0 ) );
         }

         if( nVertText == 1 )
         {
            rct.right -= ( 4 * nLen );
            rct.bottom -= 10;
         }
      }

      if( b3DLook )
      {
         bHeader = ( bSuper ? bSuper : bHeader );

         if( ( nWidth != -2 ) && bGrid )
         {  // -1 draw gridline in phantom column; -2 don't draw gridline in phantom column
            WndBoxDraw( hDC, &rct, hWhitePen, hGrayPen, b3DLook ? 4 : nLineStyle, bHeader );
         }

         if( lCursor )
         {
            cDrawCursor( hWnd, &rct, lCursor, clrFore );
         }
      }
      else
      {
         bHeader = ( bFooter ? bFooter : ( bHeader || bSuper ) );

         if( ( nWidth != -2 ) && bGrid )
         {  // -1 draw gridline in phantom column; -2 don't draw gridline in phantom column
            WndBoxDraw( hDC, &rct, hGrayPen, hGrayPen, nLineStyle, bHeader );
         }

         if( lCursor )
         {
            cDrawCursor( hWnd, &rct, lCursor, clrFore );
         }
      }

      bDraw = TRUE;
   }

   DeleteObject( hGrayPen );
   DeleteObject( hWhitePen );

   hb_retl( bDraw );

#ifdef UNICODE
   hb_xfree( ( TCHAR * ) cData );
#endif
   if( hFont )
   {
      SelectObject( hDC, hOldFont );
   }

   if( bDestroyDC )
   {
      ReleaseDC( hWnd, hDC );
   }
}

void WndBoxDraw( HDC hDC, RECT *rct, HPEN hPUpLeft, HPEN hPBotRit, int nLineStyle, BOOL bHeader )
{
   HPEN  hOldPen = ( HPEN ) SelectObject( hDC, hPUpLeft );
   HPEN  hBlack = CreatePen( PS_SOLID, 1, 0 );

   switch( nLineStyle )
   {
      case 0:
         break;

      case 1:
         SelectObject( hDC, hPBotRit );
         GoToPoint( hDC, rct->left, rct->bottom - ( bHeader ? 1 : 0 ) );
         LineTo( hDC, rct->right - 1, rct->bottom - ( bHeader ? 1 : 0 ) );
         LineTo( hDC, rct->right - 1, rct->top - 1 );
         if( bHeader )
         {
            LineTo( hDC, rct->left - 1, rct->top - 1 );
         }
         break;

      case 2:
         SelectObject( hDC, hPBotRit );
         GoToPoint( hDC, rct->right - 1, rct->bottom );
         LineTo( hDC, rct->right - 1, rct->top - 1 );
         break;

      case 3:
         SelectObject( hDC, hPBotRit );
         GoToPoint( hDC, rct->left, rct->bottom );
         LineTo( hDC, rct->right, rct->bottom );
         break;

      case 4:
         SelectObject( hDC, hPUpLeft );
         GoToPoint( hDC, rct->left, rct->bottom );
         LineTo( hDC, rct->left, rct->top );
         LineTo( hDC, rct->right, rct->top );
         SelectObject( hDC, hPBotRit );
         GoToPoint( hDC, rct->left, rct->bottom - ( bHeader ? 1 : 0 ) );
         LineTo( hDC, rct->right - 1, rct->bottom - ( bHeader ? 1 : 0 ) );
         LineTo( hDC, rct->right - 1, rct->top - 1 );
         break;

      case 5:
         rct->top += 1;
         rct->left += 1;
         rct->bottom -= 1;
         rct->right -= 1;
         DrawFocusRect( hDC, rct );
         break;
   }

   SelectObject( hDC, hOldPen );
   DeleteObject( hBlack );
}

HB_FUNC( TSBRWSCROLL )
{
   HWND  hWnd = hmg_par_raw_HWND( 1 );
   int   iRows = hb_parni( 2 );
   HFONT hFont = hmg_par_raw_HFONT( 3 );
   int   nHeightCell = hb_parni( 4 );
   int   nHeightHead = hb_parni( 5 );
   int   nHeightFoot = hb_parni( 6 );
   int   nHeightSuper = hb_parni( 7 );
   int   nHeightSpecHd = hb_parni( 8 );

   HFONT hOldFont = NULL;
   HDC   hDC = GetDC( hWnd );
   RECT  rct;

   // A zero/negative cell height would make the alignment modulo invalid.
   // Also stop if the window DC could not be acquired.
   if( nHeightCell <= 0 || !hDC )
   {
      if( hDC )
         ReleaseDC( hWnd, hDC );
      return;
   }

   if( hFont )
   {
      hOldFont = ( HFONT ) SelectObject( hDC, hFont );
   }

   GetClientRect( hWnd, &rct );

   // Exclude the heading and super-header from the scrolling area.
   rct.top += ( nHeightHead + nHeightSuper - ( nHeightSuper ? 1 : 0 ) + nHeightSpecHd - ( nHeightSpecHd ? 1 : 0 ) );
   rct.bottom -= nHeightFoot; // Exclude the footing.
   rct.bottom -= ( ( rct.bottom - rct.top ) % nHeightCell ); // Exclude the unused bottom portion.
   if( iRows > 0 )
   {
      rct.bottom -= nHeightCell;
   }
   else
   {
      rct.top += nHeightCell;
   }

   ScrollWindowEx( hWnd, 0, ( int ) -( nHeightCell * iRows ), 0, &rct, 0, 0, 0 );

   if( hFont )
   {
      SelectObject( hDC, hOldFont );
   }

   ReleaseDC( hWnd, hDC );
}

HB_FUNC( TSBRWHSCROLL )
{
   HWND  hWnd = hmg_par_raw_HWND( 1 );
   int   iCols = hb_parni( 2 );
   int   nLeft = hb_parni( 3 );
   int   nRight = hb_parni( 4 );

   HDC   hDC = GetDC( hWnd );
   RECT  rct;

   GetClientRect( hWnd, &rct );

   if( nLeft )
   {
      rct.left = nLeft;
   }

   if( nRight )
   {
      rct.right = nRight;
   }

   ScrollWindowEx( hWnd, iCols, 0, 0, &rct, 0, 0, 0 );

   ReleaseDC( hWnd, hDC );
}

HB_FUNC( ROWFROMPIX )
{
   HWND  hWnd = hmg_par_raw_HWND( 1 );
   int   iPixR = hb_parni( 2 );
   int   iCell = hb_parni( 3 );
   int   iHead = hb_parni( 4 );
   int   iFoot = hb_parni( 5 );
   int   iSupH = hb_parni( 6 );
   int   iSpcH = hb_parni( 7 );

   RECT  rct;
   int   iRow;

   GetClientRect( hWnd, &rct );

   // A non-positive cell height cannot be used to calculate a data-row index.
   if( iCell <= 0 )
   {
      hb_retni( -1 );
      return;
   }

   if( iPixR <= ( rct.top + iHead + iSupH ) )
   {
      iRow = 0;
   }
   else if( iPixR >= ( rct.top + iHead + iSupH ) && iPixR <= ( rct.top + iHead + iSupH + iSpcH ) )
   {
      iRow = -2;
   }
   else if( iPixR >= ( rct.bottom - iFoot ) )
   {
      iRow = -1;
   }
   else
   {
      rct.top += ( iHead + iSupH + iSpcH );
      iRow = ( ( iPixR - rct.top ) / iCell ) + 1;
   }

   hb_retni( iRow );
}

HB_FUNC( SBGETHEIGHT )  // ( hWnd, hFont, nTotal )
{
   HWND        hWnd = hmg_par_raw_HWND( 1 );
   HFONT       hFont = hmg_par_raw_HFONT( 2 );
   int         iTotal = hb_parni( 3 );

   TEXTMETRIC  tm;

   RECT        rct;
   HDC         hDC = GetDC( hWnd );
   HFONT       hOldFont = NULL;
   LONG        lTotHeight, lReturn;

   if( iTotal < 2 )
   {
      if( hFont )
      {
         hOldFont = ( HFONT ) SelectObject( hDC, hFont );
      }

      GetTextMetrics( hDC, &tm );
      if( hFont )
      {
         SelectObject( hDC, hOldFont );
      }

      ReleaseDC( hWnd, hDC );
      lReturn = ( iTotal == 1 ? tm.tmAveCharWidth : tm.tmHeight );
      hb_retnl( lReturn );
   }
   else
   {
      GetWindowRect( hWnd, &rct );
      lTotHeight = rct.bottom - rct.top + 1;
      ReleaseDC( hWnd, hDC );
      hb_retnl( lTotHeight );
   }
}

HB_FUNC( COUNTROWS )   // ( hWnd, nHeightCell, nHeightHead, nHeightFoot, nHeightSuper, nHeightSpec ) -> nRows
{
   HWND  hWnd = hmg_par_raw_HWND( 1 );
   int   iCell = hb_parni( 2 );

   int   iHead = hb_parni( 3 );
   int   iFoot = hb_parni( 4 );
   int   iSupH = hb_parni( 5 );
   int   iSpcH = hb_parni( 6 );

   RECT  rct;
   int   iRows, iFree;

   GetClientRect( hWnd, &rct );

   iFree = rct.bottom - iSupH - iHead - iFoot - iSpcH;
   // Avoid division by zero; a zero/negative row height yields no rows.
   iRows = iCell > 0 ? iFree / iCell : 0;

   hb_retni( iRows );
}

HB_FUNC( SBMPHEIGHT )   // ( hBmp )
{
   HBITMAP  hBmp = hmg_par_raw_HBITMAP( 1 );
   BITMAP   bm;

   GetObject( hBmp, sizeof( BITMAP ), ( LPSTR ) & bm );

   hb_retni( bm.bmHeight );
}

HB_FUNC( SBMPWIDTH )
{
   HBITMAP  hBmp = hmg_par_raw_HBITMAP( 1 );
   BITMAP   bm;

   GetObject( hBmp, sizeof( BITMAP ), ( LPSTR ) & bm );

   hb_retni( bm.bmWidth );
}

static void DrawCheck( HDC hDC, LPRECT rct, HPEN hWhitePen, int nAlign, BOOL bChecked )
{
   RECT     lrct;
   HPEN     hOldPen;
   HBRUSH   hOldBrush;

   HBRUSH   hGrayBrush = CreateSolidBrush( RGB( 192, 192, 192 ) );
   HBRUSH   hWhiteBrush = CreateSolidBrush( RGB( 255, 255, 255 ) );
   HPEN     hBlackPen = CreatePen( PS_SOLID, 1, RGB( 0, 0, 0 ) );
   HPEN     hLGrayPen = CreatePen( PS_SOLID, 1, RGB( 192, 192, 192 ) );
   HPEN     hGrayPen = CreatePen( PS_SOLID, 1, RGB( 128, 128, 128 ) );

   hOldBrush = ( HBRUSH ) SelectObject( hDC, hGrayBrush );

   lrct.top = rct->top + ( ( ( rct->bottom - rct->top + 1 ) / 2 ) - 8 );

   switch( nAlign )
   {
      case 0:
         lrct.left = rct->left;
         break;

      case 1:
         lrct.left = rct->left + ( ( rct->right - rct->left + 1 ) / 2 ) - 8;
         break;

      case 2:
         lrct.left = rct->right - 16;
         break;

      default:
         lrct.left = rct->left;
   }

   lrct.bottom = lrct.top + 16;
   lrct.right = lrct.left + 16;

   lrct.left -= 1;
   lrct.top -= 1;
   lrct.right += 1;
   lrct.bottom += 1;

   hOldPen = ( HPEN ) SelectObject( hDC, hBlackPen );
   Rectangle( hDC, lrct.left, lrct.top, lrct.right, lrct.bottom );

   lrct.left += 1;
   lrct.top += 1;
   lrct.right -= 1;
   lrct.bottom -= 1;

   FillRect( hDC, &lrct, hGrayBrush );

   lrct.top += 2;
   lrct.left += 2;
   lrct.right -= 1;
   lrct.bottom -= 1;

   FillRect( hDC, &lrct, hWhiteBrush );

   SelectObject( hDC, hOldBrush );
   DeleteObject( hGrayBrush );
   DeleteObject( hWhiteBrush );

   lrct.right -= 1;
   lrct.bottom -= 1;

   SelectObject( hDC, hGrayPen );
   Rectangle( hDC, lrct.left, lrct.top, lrct.right, lrct.bottom );

   lrct.top += 1;
   lrct.left += 1;
   lrct.right -= 1;
   lrct.bottom -= 1;

   SelectObject( hDC, hBlackPen );
   Rectangle( hDC, lrct.left, lrct.top, lrct.right, lrct.bottom );

   lrct.top += 1;
   lrct.left += 1;

   SelectObject( hDC, hWhitePen );
   Rectangle( hDC, lrct.left, lrct.top, lrct.right, lrct.bottom );

   lrct.top += 1;
   lrct.right -= 2;
   lrct.bottom -= 1;

   if( bChecked )
   {
      GoToPoint( hDC, lrct.right, lrct.top );

      SelectObject( hDC, hBlackPen );

      LineTo( hDC, lrct.right - 4, lrct.bottom - 3 );
      LineTo( hDC, lrct.right - 6, lrct.bottom - 5 );

      GoToPoint( hDC, lrct.right, lrct.top + 1 );
      LineTo( hDC, lrct.right - 4, lrct.bottom - 2 );
      LineTo( hDC, lrct.right - 6, lrct.bottom - 4 );

      GoToPoint( hDC, lrct.right, lrct.top + 2 );
      LineTo( hDC, lrct.right - 4, lrct.bottom - 1 );
      LineTo( hDC, lrct.right - 6, lrct.bottom - 3 );
   }

   SelectObject( hDC, hOldPen );
   DeleteObject( hGrayPen );
   DeleteObject( hLGrayPen );
   DeleteObject( hBlackPen );
}

static void GoToPoint( HDC hDC, int ix, int iy )
{
   POINT pt;

   MoveToEx( hDC, ix, iy, &pt );
}

static void DegradColor( HDC hDC, RECT *rori, COLORREF cFrom, signed long cTo )
{
   BOOL     bHoriz = cTo < 0;
   COLORREF cEnd = ( COLORREF ) ( bHoriz ? -cTo : cTo );
   int      nCount = bHoriz ? rori->right - rori->left
                            : rori->bottom - rori->top;
   int      nLast = nCount - 1;

   // extract start (r0,g0,b0) and end (r1,g1,b1)
   int      r0 = GetRValue( cFrom ), g0 = GetGValue( cFrom ),
            b0 = GetBValue( cFrom );
   int      r1 = GetRValue( cEnd ), g1 = GetGValue( cEnd ),
            b1 = GetBValue( cEnd );
   int      i, r, g, b;
   RECT     stripe;
   HBRUSH   hBrush;

   if( nCount <= 0 )
      return;

   for( i = 0; i < nCount; ++i )
   {
      /* MulDiv preserves the fractional part until this pixel.
         For a one-pixel span, display the starting color. */
      r = r0 + ( nLast ? MulDiv( r1 - r0, i, nLast ) : 0 );
      g = g0 + ( nLast ? MulDiv( g1 - g0, i, nLast ) : 0 );
      b = b0 + ( nLast ? MulDiv( b1 - b0, i, nLast ) : 0 );

      // build a 1-pixel-wide/high stripe and FillRect it
      // (brush created & deleted each iteration)
      stripe = *rori;
      if( bHoriz )
      {
         stripe.left  = rori->left + i;
         stripe.right = stripe.left + 1;
      }
      else
      {
         stripe.top    = rori->top + i;
         stripe.bottom = stripe.top + 1;
      }

      hBrush = CreateSolidBrush( RGB( r, g, b ) );
      if( hBrush != NULL )
      {
         FillRect( hDC, &stripe, hBrush );
         DeleteObject( hBrush );
      }
   }
}

void cDrawCursor( HWND hWnd, RECT *rctc, long lCursor, COLORREF nClr )
{
   HDC      hDC = GetDC( hWnd );
   HRGN     hReg;
   COLORREF lclr = ( lCursor == 1 ? RGB( 5, 5, 5 ) : lCursor == 2 ? nClr : ( COLORREF ) lCursor );
   HBRUSH   hBr;
   RECT     rct;

   if( lCursor != 3 )
   {
      hBr = CreateSolidBrush( lclr );
      hReg = CreateRectRgn( rctc->left, rctc->top, rctc->right - 1, rctc->bottom );

      FrameRgn( hDC, hReg, hBr, 2, 2 );

      DeleteObject( hReg );
      DeleteObject( hBr );
   }
   else
   {
      rct.top = rctc->top + 1;
      rct.left = rctc->left + 1;
      rct.bottom = rctc->bottom - 1;
      rct.right = rctc->right - 1;

      DrawFocusRect( hDC, &rct );
   }

   ReleaseDC( hWnd, hDC );
}

HB_FUNC( GETSCRLRANGE ) // ( hWnd, nFlags )
{
   int   iMin = 0, iMax = 0;

   GetScrollRange( hmg_par_raw_HWND( 1 ), // its hWnd
   hb_parni( 2 ), // Scroll bar flags
   &iMin, &iMax );

   hb_reta( 2 );  // { nMin, nMax }
   HB_STORNI( iMin, -1, 1 );
   HB_STORNI( iMax, -1, 2 );
}

HB_FUNC( INITEDSPINNER )
{
   HWND                 hwnd;
   HWND                 hedit;
   HWND                 hupdown;
   DWORD                dwStyle = WS_CHILD | WS_VISIBLE | UDS_ARROWKEYS | UDS_ALIGNRIGHT | UDS_SETBUDDYINT | UDS_NOTHOUSANDS | UDS_HOTTRACK;
   int                  iMin, iMax;

   INITCOMMONCONTROLSEX i;

   i.dwSize = sizeof( INITCOMMONCONTROLSEX );
   i.dwICC = ICC_UPDOWN_CLASS;
   InitCommonControlsEx( &i );

   hwnd = hmg_par_raw_HWND( 1 );
   hedit = hmg_par_raw_HWND( 2 );

   iMin = hb_parni( 7 );
   iMax = hb_parni( 8 );

   hupdown = CreateUpDownControl( dwStyle, hb_parni( 3 ), hb_parni( 4 ), hb_parni( 5 ), hb_parni( 6 ), hwnd, 0, GetModuleHandle( NULL ), hedit, iMax, iMin, hb_parni( 9 ) );

   SendMessage( hupdown, UDM_SETRANGE32, ( WPARAM ) iMin, ( LPARAM ) iMax );

   hmg_ret_raw_HWND( hupdown );
}

HB_FUNC( SETINCREMENTSPINNER )
{
   UDACCEL  inc;

   SendMessage( hmg_par_raw_HWND( 1 ), UDM_GETACCEL, ( WPARAM ) 1, ( LPARAM ) & inc );

   inc.nSec = 1;
   inc.nInc = hb_parni( 2 );

   SendMessage( hmg_par_raw_HWND( 1 ), UDM_SETACCEL, ( WPARAM ) 1, ( LPARAM ) & inc );
}
