/*
   MINIGUI - Harbour Win32 GUI library source code

   Copyright 2002-2010 Roberto Lopez <harbourminigui@gmail.com>
   http://harbourminigui.googlepages.com/

   This    program  is  free  software;  you can redistribute it and/or modify
   it under  the  terms  of the GNU General Public License as published by the
   Free  Software   Foundation;  either  version 2 of the License, or (at your
   option) any later version.

   This   program   is   distributed  in  the hope that it will be useful, but
   WITHOUT    ANY    WARRANTY;    without   even   the   implied  warranty  of
   MERCHANTABILITY  or  FITNESS  FOR A PARTICULAR PURPOSE. See the GNU General
   Public License for more details.

   You   should  have  received a copy of the GNU General Public License along
   with   this   software;   see  the  file COPYING. If not, write to the Free
   Software   Foundation,   Inc.,   59  Temple  Place,  Suite  330, Boston, MA
   02111-1307 USA (or visit the web site http://www.gnu.org/).

   As   a   special  exception, you have permission for additional uses of the
   text  contained  in  this  release  of  Harbour Minigui.

   The   exception   is that,   if   you  link  the  Harbour  Minigui  library
   with  other    files   to  produce   an   executable,   this  does  not  by
   itself   cause  the   resulting   executable    to   be  covered by the GNU
   General  Public  License.  Your    use  of that   executable   is   in   no
   way  restricted on account of linking the Harbour-Minigui library code into
   it.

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

   Parts of this code are contributed and used here under permission of the
   author: Copyright 2016 (C) P.Chornyj <myorg63@mail.ru>
*/
#ifndef CINTERFACE
#define CINTERFACE
#endif
#include <mgdefs.h>
#include <commctrl.h>

#if ( defined( __BORLANDC__ ) && __BORLANDC__ < 1410 )
#define WC_STATIC "Static"
#endif
#if defined( _MSC_VER )
#pragma warning( push )
#pragma warning( disable : 4201 )
#endif
#include <olectl.h>                 // Include OLE control definitions
#if defined( _MSC_VER )
#pragma warning( pop )              // Restore warning settings after including OLE definitions
#endif
#ifdef __XCC__
#include "ocidl.h"
#endif
#include "hbgdiplus.h"
#include "hbapiitm.h"
#include "hbapistr.h"
#include "hbvm.h"

#define HB_GPLUS_MSG_ERROR( text ) \
   do \
   { \
      MessageBox( NULL, TEXT( text ), TEXT( "GPlus error" ), MB_OK | MB_ICONERROR ); \
   } \
   while( 0 )
#define LOGHIMETRIC_TO_PIXEL( hm, ppli )  MulDiv( ( hm ), ( ppli ), 2540 )
#define PIXEL_TO_LOGHIMETRIC( px, ppli )  MulDiv( ( px ), 2540, ( ppli ) )
   // Function declarations for resource handling, image loading, and conversions
   LRESULT APIENTRY  ImageSubClassFunc( HWND hwnd, UINT Msg, WPARAM wParam, LPARAM lParam );
HB_EXPORT IStream    *HMG_CreateMemStreamFromResource( HINSTANCE instance, const char *res_type, const char *res_name );
HB_EXPORT IStream    *HMG_CreateMemStream( const BYTE *pInit, UINT cbInitSize );
HB_EXPORT HBITMAP    HMG_GdiCreateHBITMAP( HDC hDC_mem, int width, int height, WORD iBitCount );
HB_EXPORT HBITMAP    HMG_LoadImage( const char *pszImageName, const char *pszTypeOfRes );
HB_EXPORT HBITMAP    HMG_LoadPicture
                     (
                        const char  *pszName,
                        int         width,
                        int         height,
                        HWND        hWnd,
                        int         ScaleStretch,
                        int         Transparent,
                        long        BackgroundColor,
                        int         AdjustImage,
                        HB_BOOL     bAlphaFormat,
                        int         iAlphaConstant
                     );
HB_EXPORT HBITMAP    HMG_OleLoadPicturePath( const char *pszURLorPath );

#ifdef UNICODE
LPWSTR               AnsiToWide( LPCSTR );
#endif
HINSTANCE            GetResources( void );

void                 RegisterResource( HANDLE hResource, LPCSTR szType );

/* PNGs stay premultiplied until composited. Never use a colour key for PNG. */
typedef GpStatus ( WINAPI *PNG_SCAN ) ( INT, INT, INT, INT, BYTE *, GpBitmap ** );
typedef GpStatus ( WINAPI *PNG_SIZE ) ( GpImage *, UINT * );
typedef GpStatus ( WINAPI *PNG_CONTEXT ) ( GpImage *, GpGraphics ** );
typedef GpStatus ( WINAPI *PNG_MODE ) ( GpGraphics *, INT );
typedef GpStatus ( WINAPI *PNG_DRAW ) ( GpGraphics *, GpImage *, INT, INT, INT, INT );
typedef GpStatus ( WINAPI *PNG_DELETE ) ( GpGraphics * );

static HBITMAP PNG_NewDIB( int width, int height, void **bits )
{
   BITMAPINFO  bi;
   ZeroMemory( &bi, sizeof( bi ) );
   bi.bmiHeader.biSize = sizeof( BITMAPINFOHEADER );
   bi.bmiHeader.biWidth = width;
   bi.bmiHeader.biHeight = -height;
   bi.bmiHeader.biPlanes = 1;
   bi.bmiHeader.biBitCount = 32;
   bi.bmiHeader.biCompression = BI_RGB;
   return CreateDIBSection( NULL, &bi, DIB_RGB_COLORS, bits, NULL, 0 );
}

/* GDI+ resamples colour and alpha together, including when reducing images. */
static BOOL PNG_Render( GpImage *source, HBITMAP dest, int x, int y, int w, int h )
{
   HMODULE     module = GetModuleHandle( TEXT( "gdiplus.dll" ) );
   PNG_SCAN    scan;
   PNG_CONTEXT context;
   PNG_MODE    mode;
   PNG_MODE    pixel;
   PNG_DRAW    draw;
   PNG_DELETE  dispose;
   DIBSECTION  ds;
   GpBitmap    *target = NULL;
   GpGraphics  *graphics = NULL;
   BOOL        ok = FALSE;

   if( !module )
   {
      return FALSE;
   }

   scan = ( PNG_SCAN ) wapi_GetProcAddress( module, "GdipCreateBitmapFromScan0" );
   context = ( PNG_CONTEXT ) wapi_GetProcAddress( module, "GdipGetImageGraphicsContext" );
   mode = ( PNG_MODE ) wapi_GetProcAddress( module, "GdipSetInterpolationMode" );
   pixel = ( PNG_MODE ) wapi_GetProcAddress( module, "GdipSetPixelOffsetMode" );
   draw = ( PNG_DRAW ) wapi_GetProcAddress( module, "GdipDrawImageRectI" );
   dispose = ( PNG_DELETE ) wapi_GetProcAddress( module, "GdipDeleteGraphics" );

   if( !scan || !context || !mode || !pixel || !draw || !dispose || GetObject( dest, sizeof( ds ), &ds ) != sizeof( ds ) || !ds.dsBm.bmBits || ds.dsBm.bmBitsPixel != 32 )
   {
      return FALSE;
   }

   if( scan( ds.dsBm.bmWidth, ds.dsBm.bmHeight, ds.dsBm.bmWidthBytes, 0x000E200B /* PixelFormat32bppPARGB */, ds.dsBm.bmBits, &target ) == Ok )
   {
      if( context( target, &graphics ) == Ok )
      {
         mode( graphics, 7 /* HighQualityBicubic */ );
         pixel( graphics, 4 /* Half */ );
         ok = draw( graphics, source, x, y, w, h ) == Ok;
         dispose( graphics );
      }

      fn_GdipDisposeImage( target );
   }

   return ok;
}

/* Convert Harbour VM strings to Windows paths without using the CRT locale. */
static wchar_t *HMG_ImageNameToWide( const char *name )
{
#ifdef UNICODE
   PHB_ITEM       item = hb_itemPutC( NULL, name );
   void           *string = NULL;
   const HB_WCHAR *wide = hb_itemGetStrU16( item, HB_CDP_ENDIAN_NATIVE, &string, NULL );
   wchar_t        *result = wide ? ( wchar_t * ) hb_wstrdup( wide ) : NULL;
   hb_strfree( string );
   hb_itemRelease( item );
   return result;
#else
   return hb_mbtowc( name );
#endif
}

/* Exported for owner-drawn buttons. The returned DIB owns its pixel buffer. */
HBITMAP HMG_LoadPngPicture( const char *name, int width, int height, HWND wnd, int stretch, long background, BOOL keepAlpha )
{
   IStream  *stream;
   GpBitmap *image = NULL;
   GpStatus status = GenericError;
   HBITMAP  result = NULL;
   UINT     sw = 0, sh = 0;
   int      dw, dh, x = 0, y = 0;
   void     *bits = NULL;
   HMODULE  module = GetModuleHandle( TEXT( "gdiplus.dll" ) );
   PNG_SIZE getWidth, getHeight;
   if( !name || !module || !fn_GdipCreateBitmapFromStream || !fn_GdipDisposeImage )
   {
      return NULL;
   }

   getWidth = ( PNG_SIZE ) wapi_GetProcAddress( module, "GdipGetImageWidth" );
   getHeight = ( PNG_SIZE ) wapi_GetProcAddress( module, "GdipGetImageHeight" );
   if( !getWidth || !getHeight )
   {
      return NULL;
   }

   stream = HMG_CreateMemStreamFromResource( GetResources(), name, "PNG" );
   if( stream )
   {
      status = fn_GdipCreateBitmapFromStream( stream, &image );
   }
   else
   {
      const char  *ext = strrchr( name, '.' );
      if( ext && hb_stricmp( ext, ".png" ) == 0 && fn_GdipCreateBitmapFromFile )
      {
         wchar_t  *wide = HMG_ImageNameToWide( name );
         if( wide )
         {
            status = fn_GdipCreateBitmapFromFile( wide, &image );
            hb_xfree( wide );
         }
      }
   }

   if( status != Ok )
   {
      goto done;
   }

   if( getWidth( image, &sw ) != Ok || getHeight( image, &sh ) != Ok || !sw || !sh )
   {
      goto done;
   }

   if( width <= 0 )
   {
      width = sw;
   }

   if( height <= 0 )
   {
      height = sh;
   }

   dw = width;
   dh = height;
   if( !stretch )
   {
      if( ( double ) sw * height <= ( double ) sh * width )
      {
         dw = MulDiv( sw, height, sh );
      }
      else
      {
         dh = MulDiv( sh, width, sw );
      }

      x = ( width - dw ) / 2;
      y = ( height - dh ) / 2;
   }

   result = PNG_NewDIB( width, height, &bits );
   if( result )
   {
      DWORD    color = 0;
      DWORD    *p = ( DWORD * ) bits;
      size_t   n = ( size_t ) width * height;
      if( !keepAlpha )
      {
         COLORREF bg = background == -1 ? GetSysColor( COLOR_BTNFACE ) : ( COLORREF ) background;
         if( background == -1 && IsWindow( wnd ) )
         {
            HDC      dc = GetDC( wnd );
            HBRUSH   brush = ( HBRUSH ) SendMessage( GetParent( wnd ), WM_CTLCOLORSTATIC, ( WPARAM ) dc, ( LPARAM ) wnd );
            LOGBRUSH lb;
            if( brush && GetObject( brush, sizeof( lb ), &lb ) && lb.lbStyle == BS_SOLID )
            {
               bg = lb.lbColor;
            }

            ReleaseDC( wnd, dc );
         }

         color = 0xFF000000 | ( GetRValue( bg ) << 16 ) | ( GetGValue( bg ) << 8 ) | GetBValue( bg );
      }

      while( n-- )
      {
         *p++ = color;
      }

      if( !PNG_Render( image, result, x, y, dw, dh ) )
      {
         DeleteObject( result );
         result = NULL;
      }
   }

done:
   if( image )
   {
      fn_GdipDisposeImage( image );
   }

   /* GDI+ requires the stream to live as long as the decoded image. */
   if( stream )
   {
      stream->lpVtbl->Release( stream );
   }

   return result;
}

BOOL HMG_DrawPngBitmap( HDC dc, HBITMAP bitmap, int x, int y, int w, int h, BOOL disabled )
{
   DIBSECTION     ds;
   HMODULE        module = GetModuleHandle( TEXT( "gdiplus.dll" ) );
   PNG_SCAN       scan;
   GpBitmap       *image = NULL;
   HBITMAP        scaled, old;
   HDC            mem;
   void           *bits;
   BOOL           ok;
   BLENDFUNCTION  blend = { AC_SRC_OVER, 0, 255, AC_SRC_ALPHA };

   if( !dc || !bitmap || !module || w <= 0 || h <= 0 )
   {
      return FALSE;
   }

   if( GetObject( bitmap, sizeof( ds ), &ds ) != sizeof( ds ) || ds.dsBm.bmBitsPixel != 32 || !ds.dsBm.bmBits )
   {
      return FALSE;
   }

   /* Fast path: source already matches destination size — AlphaBlend only. */
   if( ds.dsBm.bmWidth == w && ds.dsBm.bmHeight == h )
   {
      mem = CreateCompatibleDC( dc );
      if( !mem )
      {
         return FALSE;
      }

      old = ( HBITMAP ) SelectObject( mem, bitmap );
      blend.SourceConstantAlpha = ( BYTE ) ( disabled ? 128 : 255 );
      ok = AlphaBlend( dc, x, y, w, h, mem, 0, 0, w, h, blend );
      SelectObject( mem, old );
      DeleteDC( mem );
      return ok;
   }

   scan = ( PNG_SCAN ) wapi_GetProcAddress( module, "GdipCreateBitmapFromScan0" );
   if( !scan )
   {
      return FALSE;
   }

   if( scan( ds.dsBm.bmWidth, ds.dsBm.bmHeight, ds.dsBm.bmWidthBytes, 0x000E200B /* PixelFormat32bppPARGB */, ds.dsBm.bmBits, &image ) != Ok )
   {
      return FALSE;
   }

   scaled = PNG_NewDIB( w, h, &bits );
   if( !scaled )
   {
      fn_GdipDisposeImage( image );
      return FALSE;
   }

   ZeroMemory( bits, ( size_t ) w * h * 4 );
   ok = PNG_Render( image, scaled, 0, 0, w, h );
   fn_GdipDisposeImage( image );
   if( ok )
   {
      mem = CreateCompatibleDC( dc );
      if( mem )
      {
         old = ( HBITMAP ) SelectObject( mem, scaled );
         blend.SourceConstantAlpha = ( BYTE ) ( disabled ? 128 : 255 );
         ok = AlphaBlend( dc, x, y, w, h, mem, 0, 0, w, h, blend );
         SelectObject( mem, old );
         DeleteDC( mem );
      }
      else
      {
         ok = FALSE;
      }
   }

   DeleteObject( scaled );
   return ok;
}

/* Composite the logo onto the actual pixels beneath its position in the header.
   Return the replaced STATIC bitmap so Harbour can release both owners safely. */
HB_FUNC( PNGCOMPOSEHEADER )
{
   HWND     logo = hmg_par_raw_HWND( 1 );
   HWND     header = hmg_par_raw_HWND( 2 );
   HBITMAP  background, foreground, composed, previous;
   HBITMAP  oldSource, oldTarget;
   HDC      screen, source, target;
   RECT     bounds;
   POINT    origin;
   int      width, height;

   hb_reta( 2 );
   if( !IsWindow( logo ) || !IsWindow( header ) )
   {
      return;
   }

   background = ( HBITMAP ) SendMessage( header, STM_GETIMAGE, IMAGE_BITMAP, 0 );
   if( !background )
   {
      return;
   }

   GetClientRect( logo, &bounds );
   width = bounds.right;
   height = bounds.bottom;
   if( width <= 0 || height <= 0 )
   {
      return;
   }

   foreground = HMG_LoadPngPicture( hb_parc( 3 ), width, height, logo, 1, -1, TRUE );
   if( !foreground )
   {
      return;
   }

   GetWindowRect( logo, &bounds );
   origin.x = bounds.left;
   origin.y = bounds.top;
   MapWindowPoints( NULL, header, &origin, 1 );
   screen = GetDC( logo );
   source = CreateCompatibleDC( screen );
   target = CreateCompatibleDC( screen );
   composed = CreateCompatibleBitmap( screen, width, height );
   if( source && target && composed )
   {
      BOOL  ok;
      oldSource = ( HBITMAP ) SelectObject( source, background );
      oldTarget = ( HBITMAP ) SelectObject( target, composed );
      ok = BitBlt( target, 0, 0, width, height, source, origin.x, origin.y, SRCCOPY );
      if( ok )
      {
         ok = HMG_DrawPngBitmap( target, foreground, 0, 0, width, height, FALSE );
      }

      SelectObject( source, oldSource );
      SelectObject( target, oldTarget );
      if( !ok )
      {
         DeleteObject( composed );
         composed = NULL;
      }
   }
   else if( composed )
   {
      DeleteObject( composed );
      composed = NULL;
   }

   if( source )
   {
      DeleteDC( source );
   }

   if( target )
   {
      DeleteDC( target );
   }

   ReleaseDC( logo, screen );
   DeleteObject( foreground );
   if( !composed )
   {
      return;
   }

   previous = ( HBITMAP ) SendMessage( logo, STM_SETIMAGE, IMAGE_BITMAP, ( LPARAM ) composed );
   RegisterResource( composed, "BMP" );
   hmg_storvnl_HANDLE( composed, -1, 1 );
   hmg_storvnl_HANDLE( previous, -1, 2 );
   InvalidateRect( logo, NULL, FALSE );
}

/* ReleaseAllWindows may exit without sending WM_NCDESTROY to every child. */
HB_FUNC( PNGSTOPHOVERTRACKING )
{
   HWND  window = hmg_par_raw_HWND( 1 );
   if( IsWindow( window ) )
   {
      KillTimer( window, 0x504E4701 );
      KillTimer( window, 0x504E4702 );
      RemoveProp( window, TEXT( "MiniGUI_PngMouseTracking" ) );
   }
}

static WNDPROC s_Image_WNDPROC;
static char    *MimeTypeOld;
static int     s_nWidth, s_nHeight;

/*
 * HMG_CreateMemStreamFromResource
 *
 * Creates a memory stream from a resource file within an application.
 *
 * Parameters:
 *   hinstance: Handle to the instance containing the resource.
 *   res_name: Name of the resource.
 *   res_type: Type of the resource.
 *
 * Return Value:
 *   Returns a pointer to the created IStream object.
 *
 * Purpose:
 *   This function creates a memory stream from a resource file within an application.
 */
HB_EXPORT IStream *HMG_CreateMemStreamFromResource( HINSTANCE hinstance, const char *res_name, const char *res_type )
{
   HRSRC    resource;               // Resource handle
   DWORD    res_size;               // Size of resource data
   HGLOBAL  res_global;             // Handle to loaded resource data
   void     *res_data;              // Pointer to resource data
   wchar_t  *res_nameW, *res_typeW; // Wide strings for resource name and type
   IStream  *stream;                // Stream for memory data

   // Return NULL if resource name or type is missing
   if( NULL == res_name || NULL == res_type )
   {
      return NULL;
   }

   // Convert resource name and type to wide characters
   res_nameW = hb_mbtowc( res_name );
   res_typeW = hb_mbtowc( res_type );

   // Find the specified resource
   resource = FindResourceW( hinstance, res_nameW, res_typeW );

   // Free converted strings and check if resource was found
   hb_xfree( res_nameW );
   hb_xfree( res_typeW );

   if( NULL == resource )
   {
      return NULL;
   }

   // Load the resource and obtain a pointer to its data
   res_size = SizeofResource( hinstance, resource );
   res_global = LoadResource( hinstance, resource );

   if( NULL == res_global )
   {
      return NULL;
   }

   res_data = LockResource( res_global );

   if( NULL == res_data )
   {
      return NULL;
   }

   // Create a memory stream from the resource data
   stream = HMG_CreateMemStream( ( const BYTE * ) res_data, ( UINT ) res_size );
   return stream;
}

/*
 * HMG_CreateMemStream
 *
 * Creates a memory stream from byte data.
 *
 * Parameters:
 *   pInit: Pointer to the initial data.
 *   cbInitSize: Size of the initial data.
 *
 * Return Value:
 *   Returns a pointer to the created IStream object.
 *
 * Purpose:
 *   This function creates a memory stream from byte data.
 */
HB_EXPORT IStream *HMG_CreateMemStream( const BYTE *pInit, UINT cbInitSize )
{
   HMODULE  hShlDll = LoadLibrary( TEXT( "shlwapi.dll" ) ); // Load shell DLL for memory stream function
   IStream  *stream = NULL;

   if( NULL != hShlDll )
   {
      // Define function pointer for SHCreateMemStream and attempt to load it
      typedef IStream * ( __stdcall * SHCreateMemStreamPtr ) ( const BYTE *pInit, UINT cbInitSize );
      SHCreateMemStreamPtr f_SHCreateMemStream = ( SHCreateMemStreamPtr ) wapi_GetProcAddress( hShlDll, ( LPCSTR ) 12 );

      // If the function is available, create a memory stream
      if( f_SHCreateMemStream != NULL )
      {
         stream = f_SHCreateMemStream( pInit, cbInitSize );
      }

      FreeLibrary( hShlDll );             // Free the shell DLL
   }

   return stream;                         // Return created memory stream
}

/*
 * HMG_GdiCreateHBITMAP
 *
 * Creates a DIB section (bitmap) with specified dimensions and bit count.
 *
 * Parameters:
 *   hDC_mem: Handle to the device context.
 *   width: Width of the bitmap.
 *   height: Height of the bitmap.
 *   iBitCount: Bit count of the bitmap.
 *
 * Return Value:
 *   Returns a handle to the created bitmap.
 *
 * Purpose:
 *   This function creates a DIB section (bitmap) with specified dimensions and bit count.
 */
HB_EXPORT HBITMAP HMG_GdiCreateHBITMAP( HDC hDC_mem, int width, int height, WORD iBitCount )
{
   LPBYTE      pBits;                     // Pointer to bitmap bits
   HBITMAP     hBitmap;                   // Handle to bitmap
   BITMAPINFO  BI;                        // Bitmap info structure

   // Set up BITMAPINFOHEADER with specified width, height, and bit count
   BI.bmiHeader.biSize = sizeof( BITMAPINFOHEADER );
   BI.bmiHeader.biWidth = width;
   BI.bmiHeader.biHeight = height;
   BI.bmiHeader.biPlanes = 1;
   BI.bmiHeader.biBitCount = iBitCount;
   BI.bmiHeader.biCompression = BI_RGB;   // No compression
   BI.bmiHeader.biSizeImage = 0;
   BI.bmiHeader.biXPelsPerMeter = 0;
   BI.bmiHeader.biYPelsPerMeter = 0;
   BI.bmiHeader.biClrUsed = 0;
   BI.bmiHeader.biClrImportant = 0;

   // Create a DIB section and return the bitmap handle
   hBitmap = CreateDIBSection( hDC_mem, ( BITMAPINFO * ) &BI, DIB_RGB_COLORS, ( VOID ** ) &pBits, NULL, 0 );
   return hBitmap;
}

/*
 * HMG_GdipLoadBitmap
 *
 * Loads a bitmap from a resource or file using GDI+.
 *
 * Parameters:
 *   res_name: Name of the resource.
 *   res_type: Type of the resource.
 *
 * Return Value:
 *   Returns a handle to the loaded bitmap.
 *
 * Purpose:
 *   This function loads a bitmap from a resource or file using GDI+.
 */
static HBITMAP HMG_GdipLoadBitmap( const char *res_name, const char *res_type )
{
   HBITMAP  hBitmap = ( HBITMAP ) NULL;
   GpStatus status = GenericError;
   GpBitmap *gpBitmap = NULL;
   wchar_t  *res_nameW;

   if( NULL == res_name )
   {
      return hBitmap;                     // NULL
   }

   res_nameW = HMG_ImageNameToWide( res_name );
   if( !res_nameW )
   {
      return NULL;
   }

   if( NULL != fn_GdipCreateBitmapFromResource )
   {
      status = fn_GdipCreateBitmapFromResource( GetResources(), res_nameW, &gpBitmap );
   }

   if( Ok != status && NULL != res_type )
   {
      IStream  *stream;
      stream = HMG_CreateMemStreamFromResource( GetResources(), res_name, res_type );

      if( NULL != stream )
      {
         if( NULL != fn_GdipCreateBitmapFromStream )
         {
            status = fn_GdipCreateBitmapFromStream( stream, &gpBitmap );
         }

         stream->lpVtbl->Release( stream );
      }
   }

   if( Ok != status && NULL == res_type && NULL != fn_GdipCreateBitmapFromFile )
   {
      status = fn_GdipCreateBitmapFromFile( res_nameW, &gpBitmap );
   }

   if( Ok == status )
   {
      ARGB  BkColor = 0x00000000UL;       // TODO
      if( NULL != fn_GdipCreateHBITMAPFromBitmap )
      {
         fn_GdipCreateHBITMAPFromBitmap( gpBitmap, &hBitmap, BkColor );
      }

      if( NULL != fn_GdipDisposeImage )
      {
         fn_GdipDisposeImage( gpBitmap );
      }
   }

   hb_xfree( res_nameW );
   return hBitmap;
}

/*
 * ImageSubClassFunc
 *
 * Subclass function for handling image control events.
 *
 * Parameters:
 *   hwnd: Handle to the window.
 *   Msg: Message to handle.
 *   wParam: Additional message information.
 *   lParam: Additional message information.
 *
 * Return Value:
 *   Returns the result of the message handling.
 *
 * Purpose:
 *   This function is a subclass function for handling image control events.
 */
LRESULT APIENTRY ImageSubClassFunc( HWND hWnd, UINT Msg, WPARAM wParam, LPARAM lParam )
{
   /* Mouse tracking belongs to each IMAGE, not to the shared window proc. */
   const TCHAR *trackingProperty = TEXT( "MiniGUI_PngMouseTracking" );

   /* Some STATIC/owner-draw combinations lose WM_MOUSELEAVE during repaint.
      Verify the real cursor position until this IMAGE has received its leave. */
   if( Msg == WM_TIMER && wParam == 0x504E4701 )
   {
      POINT pt;
      HWND  underMouse;
      if( GetCursorPos( &pt ) )
      {
         underMouse = WindowFromPoint( pt );
         if( underMouse != hWnd && !IsChild( hWnd, underMouse ) )
         {
            SendMessage( hWnd, WM_MOUSELEAVE, 0, 0 );
         }
      }

      return 0;
   }

   // Track mouse movement and leave events
   if( Msg == WM_MOUSEMOVE || Msg == WM_MOUSELEAVE )
   {
      static PHB_SYMB   pSymbol = NULL;   // Symbol for event handling
      LRESULT           r = 0;            // Result variable

      // Handle mouse movement by starting tracking if not active
      if( Msg == WM_MOUSEMOVE )
      {
         if( !GetProp( hWnd, trackingProperty ) )
         {
            TRACKMOUSEEVENT   tme;

            // Configure and start mouse event tracking
            tme.cbSize = sizeof( TRACKMOUSEEVENT );
            tme.dwFlags = TME_LEAVE;
            tme.hwndTrack = hWnd;
            tme.dwHoverTime = HOVER_DEFAULT;
            TrackMouseEvent( &tme );
            SetProp( hWnd, trackingProperty, ( HANDLE ) ( INT_PTR ) 1 );
            SetTimer( hWnd, 0x504E4701, 50, NULL );
         }
      }
      else
      {
         KillTimer( hWnd, 0x504E4701 );
         RemoveProp( hWnd, trackingProperty );
      }

      // Retrieve and execute custom "OLABELEVENTS" function (if defined) for event handling
      if( !pSymbol )
      {
         pSymbol = hb_dynsymSymbol( hb_dynsymGet( "OLABELEVENTS" ) );
      }

      if( pSymbol && hb_vmRequestReenter() )
      {
         hb_vmPushSymbol( pSymbol );
         hb_vmPushNil();
         hb_vmPushNumInt( ( HB_PTRUINT ) hWnd );
         hb_vmPushLong( Msg );
         hb_vmPushNumInt( wParam );
         hb_vmPushNumInt( lParam );
         hb_vmDo( 4 );
         r = hmg_par_LRESULT( -1 );
         hb_vmRequestRestore();
      }

      // Call the original window procedure if necessary
      return( r != 0 ) ? r : CallWindowProc( s_Image_WNDPROC, hWnd, Msg, wParam, lParam );
   }

   if( Msg == WM_NCDESTROY )
   {
      KillTimer( hWnd, 0x504E4701 );
      RemoveProp( hWnd, trackingProperty );
   }

   return CallWindowProc( s_Image_WNDPROC, hWnd, Msg, wParam, lParam );
}

/*
 * INITIMAGE
 *
 * Initializes and creates an image control.
 *
 * Parameters:
 *   1. hWndParent: Handle to the parent window.
 *   2. hMenu: Handle to the menu.
 *   3. nX: X-coordinate of the image control.
 *   4. nY: Y-coordinate of the image control.
 *   5. lVisible: Flag to indicate if the image control is visible.
 *   6. lNotify: Flag to indicate if the image control should send notifications.
 *   7. lSubclass: Flag to indicate if the image control should be subclassed.
 *
 * Return Value:
 *   Returns the handle to the created image control.
 *
 * Purpose:
 *   This function initializes and creates an image control with the specified parameters.
 */
HB_FUNC( INITIMAGE )
{
   HWND  hWnd; // Handle for the image window
   DWORD Style = WS_CHILD | SS_BITMAP;    // Basic style: child window with bitmap support

   // If the 5th parameter is false, make the window visible by adding WS_VISIBLE style
   if( !hb_parl( 5 ) )
   {
      Style |= WS_VISIBLE;
   }

   // If the 6th or 7th parameters are true, add SS_NOTIFY style to handle mouse events
   if( hb_parl( 6 ) || hb_parl( 7 ) )
   {
      Style |= SS_NOTIFY;
   }

   // Create the static control (image window) with the defined styles
   hWnd = CreateWindow( WC_STATIC, NULL, Style, hb_parni( 3 ), hb_parni( 4 ), 0, 0, hmg_par_raw_HWND( 1 ), hmg_par_raw_HMENU( 2 ), GetResources(), NULL );

   // If the 7th parameter is true, subclass the window to handle custom image events
   if( hb_parl( 7 ) )
   {
      s_Image_WNDPROC = SubclassWindow1( hWnd, ImageSubClassFunc );
   }

   hmg_ret_raw_HWND( hWnd );
}

/*
 * C_SETPICTURE
 *
 * Sets a picture to an image control.
 *
 * Parameters:
 *   1. hWnd: Handle to the image control.
 *   2. pszImageName: Name of the image file or resource.
 *   3. width: Width of the image.
 *   4. height: Height of the image.
 *   5. ScaleStretch: Scale factor for resizing.
 *   6. Transparent: Transparency option.
 *   7. BackgroundColor: Background color for transparency.
 *   8. AdjustImage: Adjustment factor for image display.
 *   9. bAlphaFormat: Alpha channel option for transparency.
 *   10. iAlphaConstant: Alpha transparency level.
 *
 * Return Value:
 *   Returns the handle to the loaded bitmap.
 *
 * Purpose:
 *   This function sets a picture to an image control with the specified parameters.
 */
HB_FUNC( C_SETPICTURE )
{
   HWND     hWnd = hmg_par_raw_HWND( 1 ); // Get the window handle for the image control
   HBITMAP  hBitmap = NULL;               // Bitmap handle for the image to load

   // Check if the window is valid and there is a path to the image (second parameter)
   if( IsWindow( hWnd ) && ( hb_parclen( 2 ) > 0 ) )
   {
      // Load the picture based on specified parameters
      hBitmap = HMG_LoadPicture
         (
            hb_parc( 2 ),                 // Filename, resource, or URL for the image
            hb_parni( 3 ),                // Width of the image
            hb_parni( 4 ),                // Height of the image
            hWnd,          // Handle of the image control
            hb_parni( 5 ), // Scale factor for resizing
            hb_parni( 6 ), // Transparency option
            hb_parnl( 7 ), // Background color for transparency
            hb_parni( 8 ), // Adjustment factor for image display
            hb_parldef( 9, HB_TRUE ),        // Alpha channel option for transparency
            hb_parnidef( 10, 255 )           // Alpha constant for transparency level
         );

      // If a bitmap is successfully loaded
      if( hBitmap != NULL )
      {
         // Set the new bitmap to the image control, replacing the old one if necessary
         HBITMAP  hOldBitmap = ( HBITMAP ) SendMessage( hWnd, STM_SETIMAGE, ( WPARAM ) IMAGE_BITMAP, ( LPARAM ) hBitmap );
         RegisterResource( hBitmap, "BMP" ); // Register the bitmap resource

         // Delete the old bitmap if it exists to avoid memory leaks
         if( hOldBitmap != NULL )
         {
            DeleteObject( hOldBitmap );
         }
      }
   }

   // Return the bitmap handle as the function result
   hmg_ret_raw_HANDLE( hBitmap );
}

/*
 * LOADIMAGE
 *
 * Loads and displays an image in a specified or active window.
 *
 * Parameters:
 *   1. pszImageName: Name of the image file or resource.
 *   2. hWnd: Handle to the window (optional).
 *   3. width: Width of the image (optional).
 *   4. height: Height of the image (optional).
 *   5. ScaleStretch: Scale factor for resizing (optional).
 *   6. Transparent: Transparency option (optional).
 *   7. BackgroundColor: Background color for transparency (optional).
 *   8. AdjustImage: Adjustment factor for image display (optional).
 *   9. bAlphaFormat: Alpha channel option for transparency (optional).
 *   10. iAlphaConstant: Alpha transparency level (optional).
 *
 * Return Value:
 *   Returns the handle to the loaded bitmap.
 *
 * Purpose:
 *   This function loads and displays an image in a specified or active window with the specified parameters.
 */
HB_FUNC( LOADIMAGE )
{
   HWND     hWnd = HB_ISNIL( 2 ) ? GetActiveWindow() : hmg_par_raw_HWND( 2 );
   HBITMAP  hBitmap = NULL;                  // Handle for the bitmap to load
   if( hb_parclen( 1 ) > 0 )
   {
      // Load the picture with given parameters
      hBitmap = HMG_LoadPicture
         (
            hb_parc( 1 ),                    // Image file path, resource, or URL
            hb_parnidef( 3, -1 ),            // Width (-1 if not specified)
            hb_parnidef( 4, -1 ),            // Height (-1 if not specified)
            hWnd,                   // Target window handle
            hb_parnidef( 5, 1 ),    // Scale factor
            hb_parnidef( 6, 1 ),    // Transparency option
            hb_parnldef( 7, -1 ),   // Background color for transparency
            hb_parnidef( 8, 0 ),    // Adjustment factor
            hb_parldef( 9, HB_FALSE ), // Alpha channel support
            hb_parnidef( 10, 255 )     // Alpha transparency level
         );

      // If the bitmap loaded successfully, register it as a resource
      if( hBitmap != NULL )
      {
         RegisterResource( hBitmap, "BMP" );
      }
   }

   hmg_ret_raw_HANDLE( hBitmap );
}

/*
 * C_GETRESPICTURE
 *
 * Gets a picture from a specified resource and loads it.
 *
 * Parameters:
 *   1. pszImageName: Name of the resource.
 *   2. pszTypeOfRes: Type of the resource.
 *
 * Return Value:
 *   Returns the handle to the loaded bitmap.
 *
 * Purpose:
 *   This function gets a picture from a specified resource and loads it.
 */
HB_FUNC( C_GETRESPICTURE )
{
   HBITMAP  hBitmap;

   hBitmap = HMG_LoadPngPicture( hb_parc( 1 ), -1, -1, NULL, 1, -1, TRUE );
   if( !hBitmap )
   {
      hBitmap = HMG_LoadImage( hb_parc( 1 ), hb_parc( 2 ) );
   }

   if( hBitmap != NULL )
   {
      RegisterResource( hBitmap, "BMP" );
   }

   hmg_ret_raw_HANDLE( hBitmap );
}

/*
 * HMG_LoadImage
 *
 * Loads an image from a file or resource.
 *
 * Parameters:
 *   pszImageName: Name of the image file or resource.
 *   pszTypeOfRes: Type of the resource.
 *
 * Return Value:
 *   Returns the handle to the loaded bitmap.
 *
 * Purpose:
 *   This function loads an image from a file or resource.
 */
HB_EXPORT HBITMAP HMG_LoadImage( const char *pszImageName, const char *pszTypeOfRes )
{
   HBITMAP  hBitmap;

   HB_SYMBOL_UNUSED( pszTypeOfRes );

   // Find PNG Image in resources
   hBitmap = HMG_GdipLoadBitmap( pszImageName, "PNG" );

   if( hBitmap == NULL )
   {
      hBitmap = HMG_GdipLoadBitmap( pszImageName, "JPG" );
   }

   if( hBitmap == NULL )
   {
      hBitmap = HMG_GdipLoadBitmap( pszImageName, "GIF" );
   }

   if( hBitmap == NULL )
   {
      hBitmap = HMG_GdipLoadBitmap( pszImageName, "ICO" );
   }

   if( hBitmap == NULL )
   {
      hBitmap = HMG_GdipLoadBitmap( pszImageName, "TIF" );
   }

   if( hBitmap == NULL )
   {
      hBitmap = HMG_GdipLoadBitmap( pszImageName, "WMF" );
   }

   if( hBitmap == NULL )
   {
      hBitmap = HMG_GdipLoadBitmap( pszImageName, NULL );
   }

   return hBitmap;
}

/*
 * HMG_LoadPicture
 *
 * Loads a picture from a file, resource, or URL.
 *
 * Parameters:
 *   pszName: Name of the image file, resource, or URL.
 *   width: Width of the image.
 *   height: Height of the image.
 *   hWnd: Handle to the window.
 *   ScaleStretch: Scale factor for resizing.
 *   Transparent: Transparency option.
 *   BackgroundColor: Background color for transparency.
 *   AdjustImage: Adjustment factor for image display.
 *   bAlphaFormat: Alpha channel option for transparency.
 *   iAlphaConstant: Alpha transparency level.
 *
 * Return Value:
 *   Returns the handle to the loaded bitmap.
 *
 * Purpose:
 *   This function loads a picture from a file, resource, or URL with the specified parameters.
 */
HB_EXPORT HBITMAP HMG_LoadPicture
(
   const char  *pszName,
   int         width,
   int         height,
   HWND        hWnd,
   int         ScaleStretch,
   int         Transparent,
   long        BackgroundColor,
   int         AdjustImage,
   HB_BOOL     bAlphaFormat,
   int         iAlphaConstant
)
{
   UINT     fuLoad = !Transparent ? LR_CREATEDIBSECTION | LR_LOADMAP3DCOLORS : LR_CREATEDIBSECTION | LR_LOADMAP3DCOLORS | LR_LOADTRANSPARENT;
   HBITMAP  old_hBitmap, new_hBitmap, hBitmap_old, hBitmap_new = NULL;
   RECT     rect, rect2;
   BITMAP   bm;
   LONG     bmWidth, bmHeight;
   HDC      hDC, memDC1, memDC2;
   HB_BOOL  bUseAlpha = bAlphaFormat && Transparent && ScaleStretch;

   if( NULL == pszName )
   {
      return NULL;
   }

   if( !ScaleStretch )
   {
      hBitmap_new = HMG_LoadPngPicture( pszName, width, height, hWnd, ScaleStretch, BackgroundColor, bAlphaFormat );
      if( hBitmap_new )
      {
         return hBitmap_new;
      }
   }

   if( bAlphaFormat == HB_FALSE )      // Firstly find BMP image in resources (.EXE file)
   {
#ifndef UNICODE
      LPCSTR   lpImageName = pszName;
#else
      LPWSTR   lpImageName = AnsiToWide( ( char * ) pszName );
#endif
      hBitmap_new = ( HBITMAP ) LoadImage( GetResources(), lpImageName, IMAGE_BITMAP, 0, 0, fuLoad );

      if( hBitmap_new == NULL )
      {
         hBitmap_new = ( HBITMAP ) LoadImage( NULL, lpImageName, IMAGE_BITMAP, 0, 0, LR_LOADFROMFILE | fuLoad );
      }

#ifdef UNICODE
      hb_xfree( lpImageName );
#endif
   }

   // Secondly find BMP (bitmap), ICO (icon), JPEG, GIF, WMF (metafile) file on disk or URL
   if( hBitmap_new == NULL && hb_strnicmp( "http", pszName, 4 ) == 0 )
   {
      hBitmap_new = HMG_OleLoadPicturePath( pszName );
   }

   if( hBitmap_new == NULL )
   {
      hBitmap_new = HMG_LoadImage( pszName, NULL );
   }

   if( hBitmap_new == NULL )
   {
      return NULL;
   }

   GetObject( hBitmap_new, sizeof( BITMAP ), &bm );
   bmWidth = bm.bmWidth;
   bmHeight = bm.bmHeight;

   if( width < 0 )
   {
      // load image with original Width
      width = bmWidth;
   }

   if( height < 0 )
   {
      // load image with original Height
      height = bmHeight;
   }

   if( width == 0 || height == 0 )
   {
      GetClientRect( hWnd, &rect );
   }
   else
   {
      SetRect( &rect, 0, 0, width, height );
   }

   SetRect( &rect2, 0, 0, rect.right, rect.bottom );
   hDC = GetDC( hWnd );
   memDC1 = CreateCompatibleDC( hDC );
   memDC2 = CreateCompatibleDC( hDC );
   if( ScaleStretch == 0 )
   {
      if( ( int ) bmWidth * rect.bottom / bmHeight <= rect.right )
      {
         rect.right = ( int ) bmWidth * rect.bottom / bmHeight;
      }
      else
      {
         rect.bottom = ( int ) bmHeight * rect.right / bmWidth;
      }

      if( AdjustImage == 1 )
      {
         width = ( long ) rect.right;
         height = ( long ) rect.bottom;
      }
      else  // Center Image
      {
         rect.left = ( int ) ( width - rect.right ) / 2;
         rect.top = ( int ) ( height - rect.bottom ) / 2;
      }
   }

   hBitmap_old = ( HBITMAP ) SelectObject( memDC1, hBitmap_new );
   new_hBitmap = CreateCompatibleBitmap( hDC, width, height );
   old_hBitmap = ( HBITMAP ) SelectObject( memDC2, new_hBitmap );

   if( BackgroundColor == -1 )
   {
      FillRect( memDC2, &rect2, ( HBRUSH ) ( COLOR_BTNFACE + 1 ) );
   }
   else
   {
      HBRUSH   hBrush = CreateSolidBrush( BackgroundColor );
      FillRect( memDC2, &rect2, hBrush );
      DeleteObject( hBrush );
   }

   if( ScaleStretch == 1 )
   {
      SetStretchBltMode( memDC2, COLORONCOLOR );
   }
   else
   {
      POINT Point;
      GetBrushOrgEx( memDC2, &Point );
      SetStretchBltMode( memDC2, HALFTONE );
      SetBrushOrgEx( memDC2, Point.x, Point.y, NULL );
   }

   if( bUseAlpha )
   {
      BLENDFUNCTION  ftn;
      ftn.BlendOp = AC_SRC_OVER;
      ftn.BlendFlags = 0;
      ftn.SourceConstantAlpha = ( BYTE ) iAlphaConstant;
      ftn.AlphaFormat = AC_SRC_ALPHA;  // per-pixel alpha
      AlphaBlend( memDC2, rect.left, rect.top, rect.right, rect.bottom, memDC1, 0, 0, bmWidth, bmHeight, ftn );
   }
   else if( Transparent )
   {
      TransparentBlt( memDC2, rect.left, rect.top, rect.right, rect.bottom, memDC1, 0, 0, bmWidth, bmHeight, GetPixel( memDC1, 0, 0 ) );
   }
   else
   {
      StretchBlt( memDC2, rect.left, rect.top, rect.right, rect.bottom, memDC1, 0, 0, bmWidth, bmHeight, SRCCOPY );
   }

   SelectObject( memDC2, old_hBitmap );
   SelectObject( memDC1, hBitmap_old );
   DeleteDC( memDC1 );
   DeleteDC( memDC2 );
   ReleaseDC( hWnd, hDC );
   DeleteObject( hBitmap_new );
   return new_hBitmap;
}

/*
 * HMG_OleLoadPicturePath
 *
 * Loads a picture from a URL or file path using OLE.
 *
 * Parameters:
 *   pszURLorPath: URL or file path of the image.
 *
 * Return Value:
 *   Returns the handle to the loaded bitmap.
 *
 * Purpose:
 *   This function loads a picture from a URL or file path using OLE.
 */
HB_EXPORT HBITMAP HMG_OleLoadPicturePath( const char *pszURLorPath )
{
   IPicture *iPicture = NULL;
   HRESULT  hres = E_FAIL;
   HBITMAP  hBitmap = NULL;
   HDC      memDC;
   LONG     hmWidth, hmHeight;         // HiMetric
   if( NULL != pszURLorPath )
   {
      LPOLESTR lpURLorPath = ( LPOLESTR ) ( LPCTSTR ) hb_mbtowc( pszURLorPath );
      hres = OleLoadPicturePath( lpURLorPath, NULL, 0, 0, &IID_IPicture, ( LPVOID * ) &iPicture );
      hb_xfree( lpURLorPath );
   }

   if( S_OK != hres )
   {
      return hBitmap;                  // NULL
   }

   iPicture->lpVtbl->get_Width( iPicture, &hmWidth );
   iPicture->lpVtbl->get_Height( iPicture, &hmHeight );

   if( NULL != ( memDC = CreateCompatibleDC( NULL ) ) )
   {
      POINT Point;
      INT   pxWidth, pxHeight;         // Pixel
      GetBrushOrgEx( memDC, &Point );
      SetStretchBltMode( memDC, HALFTONE );
      SetBrushOrgEx( memDC, Point.x, Point.y, NULL );

      // Convert HiMetric to Pixel
      pxWidth = LOGHIMETRIC_TO_PIXEL( hmWidth, GetDeviceCaps( memDC, LOGPIXELSX ) );
      pxHeight = LOGHIMETRIC_TO_PIXEL( hmHeight, GetDeviceCaps( memDC, LOGPIXELSY ) );
      hBitmap = HMG_GdiCreateHBITMAP( memDC, pxWidth, pxHeight, 32 );
      SelectObject( memDC, hBitmap );
      iPicture->lpVtbl->Render( iPicture, memDC, 0, 0, pxWidth, pxHeight, 0, hmHeight, hmWidth, -hmHeight, NULL );
      iPicture->lpVtbl->Release( iPicture );
      DeleteDC( memDC );
   }
   else
   {
      iPicture->lpVtbl->Release( iPicture );
   }

   return hBitmap;
}

/*
 * GPLUSGETENCODERSNUM
 *
 * Gets the number of image encoders.
 *
 * Parameters:
 *   None.
 *
 * Return Value:
 *   Returns the number of image encoders.
 *
 * Purpose:
 *   This function gets the number of image encoders.
 */
HB_FUNC( GPLUSGETENCODERSNUM )
{
   UINT  num = 0;                // number of image encoders
   UINT  size = 0;               // size of the image encoder array in bytes
   fn_GdipGetImageEncodersSize( &num, &size );
   hmg_ret_UINT( num );
}

/*
 * GPLUSGETENCODERSSIZE
 *
 * Gets the size of the image encoders array.
 *
 * Parameters:
 *   None.
 *
 * Return Value:
 *   Returns the size of the image encoders array.
 *
 * Purpose:
 *   This function gets the size of the image encoders array.
 */
HB_FUNC( GPLUSGETENCODERSSIZE )
{
   UINT  num = 0;
   UINT  size = 0;
   fn_GdipGetImageEncodersSize( &num, &size );
   hmg_ret_UINT( size );
}

/*
 * GPLUSGETENCODERSMIMETYPE
 *
 * Gets the MIME types of the image encoders.
 *
 * Parameters:
 *   None.
 *
 * Return Value:
 *   Returns an array of MIME types of the image encoders.
 *
 * Purpose:
 *   This function gets the MIME types of the image encoders.
 */
HB_FUNC( GPLUSGETENCODERSMIMETYPE )
{
   UINT           num = 0;
   UINT           size = 0;
   UINT           i;
   ImageCodecInfo *pImageCodecInfo;
   PHB_ITEM       pResult = hb_itemArrayNew( 0 );
   PHB_ITEM       pItem;
   char           *RecvMimeType;

   fn_GdipGetImageEncodersSize( &num, &size );

   if( size == 0 )
   {
      hb_itemReturnRelease( pResult );
      return;
   }

   pImageCodecInfo = ( ImageCodecInfo * ) hb_xalloc( size );

   if( pImageCodecInfo == NULL )
   {
      hb_itemReturnRelease( pResult );
      return;
   }

   RecvMimeType = LocalAlloc( LPTR, size );

   if( RecvMimeType == NULL )
   {
      hb_xfree( pImageCodecInfo );
      hb_itemReturnRelease( pResult );
      return;
   }

   fn_GdipGetImageEncoders( num, size, pImageCodecInfo );
   pItem = hb_itemNew( NULL );

   for( i = 0; i < num; ++i )
   {
      WideCharToMultiByte( CP_ACP, 0, pImageCodecInfo[i].MimeType, -1, RecvMimeType, size, NULL, NULL );
      pItem = hb_itemPutC( NULL, RecvMimeType );
      hb_arrayAdd( pResult, pItem );
   }

   // free resource
   LocalFree( RecvMimeType );
   hb_xfree( pImageCodecInfo );
   hb_itemRelease( pItem );

   hb_itemReturnRelease( pResult );
}

/*
 * GetEnCodecClsid
 *
 * Gets the CLSID of an image encoder based on its MIME type.
 *
 * Parameters:
 *   MimeType: MIME type of the image encoder.
 *   Clsid: Pointer to the CLSID structure to be filled.
 *
 * Return Value:
 *   Returns TRUE if the CLSID was found, otherwise FALSE.
 *
 * Purpose:
 *   This function gets the CLSID of an image encoder based on its MIME type.
 */
static BOOL GetEnCodecClsid( const char *MimeType, CLSID *Clsid )
{
   UINT           num = 0;
   UINT           size = 0;
   ImageCodecInfo *pImageCodecInfo;
   UINT           CodecIndex;
   char           *RecvMimeType;
   BOOL           bFounded = FALSE;

   hb_xmemset( Clsid, 0, sizeof( CLSID ) );

   if( ( MimeType == NULL ) || ( Clsid == NULL ) || ( g_GpModule == NULL ) )
   {
      return FALSE;
   }

   if( fn_GdipGetImageEncodersSize( &num, &size ) )
   {
      return FALSE;
   }

   if( ( pImageCodecInfo = hb_xalloc( size ) ) == NULL )
   {
      return FALSE;
   }

   hb_xmemset( pImageCodecInfo, 0, sizeof( ImageCodecInfo ) );

   if( fn_GdipGetImageEncoders( num, size, pImageCodecInfo ) || ( pImageCodecInfo == NULL ) )
   {
      hb_xfree( pImageCodecInfo );
      return FALSE;
   }

   if( ( RecvMimeType = LocalAlloc( LPTR, size ) ) == NULL )
   {
      hb_xfree( pImageCodecInfo );
      return FALSE;
   }

   for( CodecIndex = 0; CodecIndex < num; ++CodecIndex )
   {
      WideCharToMultiByte( CP_ACP, 0, pImageCodecInfo[CodecIndex].MimeType, -1, RecvMimeType, size, NULL, NULL );

      if( strcmp( MimeType, RecvMimeType ) == 0 )
      {
         bFounded = TRUE;
         break;
      }
   }

   if( bFounded )
   {
      CopyMemory( Clsid, &pImageCodecInfo[CodecIndex].Clsid, sizeof( CLSID ) );
   }

   hb_xfree( pImageCodecInfo );
   LocalFree( RecvMimeType );

   return bFounded ? TRUE : FALSE;
}

/*
 * SaveHBitmapToFile
 *
 * Saves an HBITMAP to a file.
 *
 * Parameters:
 *   HBitmap: Handle to the bitmap.
 *   FileName: Name of the file to save the bitmap to.
 *   Width: Width of the bitmap.
 *   Height: Height of the bitmap.
 *   MimeType: MIME type of the image.
 *   JpgQuality: Quality of the JPEG image.
 *
 * Return Value:
 *   Returns TRUE if the bitmap was saved successfully, otherwise FALSE.
 *
 * Purpose:
 *   This function saves an HBITMAP to a file.
 */
static BOOL SaveHBitmapToFileWide( void *HBitmap, LPCWSTR FileName, unsigned int Width, unsigned int Height, const char *MimeType, ULONG JpgQuality )
{
   GpBitmap          *GBitmap;
   GpBitmap          *GBitmapThumbnail;
   static CLSID      Clsid;
   EncoderParameters EncoderParameters;

   if( ( HBitmap == NULL ) || ( FileName == NULL ) || ( MimeType == NULL ) || ( g_GpModule == NULL ) )
   {
      HB_GPLUS_MSG_ERROR( "Wrong Param" );
      return FALSE;
   }

   if( MimeTypeOld == NULL )
   {
      if( !GetEnCodecClsid( MimeType, &Clsid ) )
      {
         HB_GPLUS_MSG_ERROR( "Wrong MimeType" );
         return FALSE;
      }

      MimeTypeOld = LocalAlloc( LPTR, strlen( MimeType ) + 1 );

      if( MimeTypeOld == NULL )
      {
         HB_GPLUS_MSG_ERROR( "LocalAlloc Error" );
         return FALSE;
      }

      strcpy( MimeTypeOld, MimeType );
   }
   else
   {
      if( strcmp( ( const char * ) MimeTypeOld, MimeType ) != 0 )
      {
         LocalFree( MimeTypeOld );

         if( !GetEnCodecClsid( MimeType, &Clsid ) )
         {
            HB_GPLUS_MSG_ERROR( "Wrong MimeType" );
            return FALSE;
         }

         MimeTypeOld = LocalAlloc( LPTR, strlen( MimeType ) + 1 );

         if( MimeTypeOld == NULL )
         {
            HB_GPLUS_MSG_ERROR( "LocalAlloc Error" );
            return FALSE;
         }

         strcpy( MimeTypeOld, MimeType );
      }
   }

   ZeroMemory( &EncoderParameters, sizeof( EncoderParameters ) );
   EncoderParameters.Count = 1;
   EncoderParameters.Parameter[0].Guid.Data1 = 0x1d5be4b5;
   EncoderParameters.Parameter[0].Guid.Data2 = 0xfa4a;
   EncoderParameters.Parameter[0].Guid.Data3 = 0x452d;
   EncoderParameters.Parameter[0].Guid.Data4[0] = 0x9c;
   EncoderParameters.Parameter[0].Guid.Data4[1] = 0xdd;
   EncoderParameters.Parameter[0].Guid.Data4[2] = 0x5d;
   EncoderParameters.Parameter[0].Guid.Data4[3] = 0xb3;
   EncoderParameters.Parameter[0].Guid.Data4[4] = 0x51;
   EncoderParameters.Parameter[0].Guid.Data4[5] = 0x05;
   EncoderParameters.Parameter[0].Guid.Data4[6] = 0xe7;
   EncoderParameters.Parameter[0].Guid.Data4[7] = 0xeb;
   EncoderParameters.Parameter[0].NumberOfValues = 1;
   EncoderParameters.Parameter[0].Type = 4;
   EncoderParameters.Parameter[0].Value = ( void * ) &JpgQuality;

   GBitmap = 0;

   if( fn_GdipCreateBitmapFromHBITMAP( HBitmap, NULL, &GBitmap ) )
   {
      HB_GPLUS_MSG_ERROR( "CreateBitmap Operation Error" );
      return FALSE;
   }

   if( ( Width > 0 ) && ( Height > 0 ) )
   {
      GBitmapThumbnail = NULL;

      if( Ok != fn_GdipGetImageThumbnail( GBitmap, Width, Height, &GBitmapThumbnail, NULL, NULL ) )
      {
         fn_GdipDisposeImage( GBitmap );
         HB_GPLUS_MSG_ERROR( "Thumbnail Operation Error" );
         return FALSE;
      }

      fn_GdipDisposeImage( GBitmap );
      GBitmap = GBitmapThumbnail;
   }

   if( Ok != fn_GdipSaveImageToFile( GBitmap, FileName, &Clsid, &EncoderParameters ) )
   {
      fn_GdipDisposeImage( GBitmap );
      HB_GPLUS_MSG_ERROR( "Save Operation Error" );
      return FALSE;
   }

   fn_GdipDisposeImage( GBitmap );
   return TRUE;
}

/* Keep the existing C entry point and its ANSI filename contract. */
BOOL SaveHBitmapToFile( void *HBitmap, const char *FileName, unsigned int Width, unsigned int Height, const char *MimeType, ULONG JpgQuality )
{
   int      iLen;
   LPWSTR   pWide;
   BOOL     bResult;

   if( !FileName )
   {
      return SaveHBitmapToFileWide( HBitmap, NULL, Width, Height, MimeType, JpgQuality );
   }

   iLen = MultiByteToWideChar( CP_ACP, 0, FileName, -1, NULL, 0 );
   if( iLen <= 0 || ( pWide = ( LPWSTR ) LocalAlloc( LPTR, iLen * sizeof( WCHAR ) ) ) == NULL )
   {
      return FALSE;
   }

   if( !MultiByteToWideChar( CP_ACP, 0, FileName, -1, pWide, iLen ) )
   {
      LocalFree( pWide );
      return FALSE;
   }

   bResult = SaveHBitmapToFileWide( HBitmap, pWide, Width, Height, MimeType, JpgQuality );
   LocalFree( pWide );
   return bResult;
}

/*
 * C_SAVEHBITMAPTOFILE
 *
 * Saves an HBITMAP to a file.
 *
 * Parameters:
 *   1. hbmp: Handle to the bitmap.
 *   2. FileName: Name of the file to save the bitmap to.
 *   3. Width: Width of the bitmap.
 *   4. Height: Height of the bitmap.
 *   5. MimeType: MIME type of the image.
 *   6. JpgQuality: Quality of the JPEG image.
 *
 * Return Value:
 *   Returns TRUE if the bitmap was saved successfully, otherwise FALSE.
 *
 * Purpose:
 *   This function saves an HBITMAP to a file.
 */
HB_FUNC( C_SAVEHBITMAPTOFILE )
{
   HBITMAP  hbmp = hmg_par_raw_HBITMAP( 1 );
#ifdef UNICODE
   void     *hFileName = NULL;
   LPCWSTR  pFileName = ( LPCWSTR ) hb_parstr_u16( 2, HB_CDP_ENDIAN_NATIVE, &hFileName, NULL );
   hb_retl( SaveHBitmapToFileWide( ( void * ) hbmp, pFileName, hmg_par_UINT( 3 ), hmg_par_UINT( 4 ), hb_parc( 5 ), ( ULONG ) hb_parnl( 6 ) ) );
   hb_strfree( hFileName );
#else
   hb_retl( SaveHBitmapToFile( ( void * ) hbmp, hb_parc( 2 ), hmg_par_UINT( 3 ), hmg_par_UINT( 4 ), hb_parc( 5 ), ( ULONG ) hb_parnl( 6 ) ) );
#endif
}

/*
 * ICONHEADER
 *
 * Structure for the header of an icon or cursor file.
 *
 * Members:
 *   idReserved: Reserved, must be 0.
 *   idType: Type of the image (1 for icon, 2 for cursor).
 *   idCount: Number of images.
 *
 * Purpose:
 *   This structure defines the header of an icon or cursor file.
 */
typedef struct
{
   WORD  idReserved;             // must be 0
   WORD  idType;                 // 1 = ICON, 2 = CURSOR
   WORD  idCount;                // number of images (and ICONDIRs)
} ICONHEADER;

/*
 * ICONDIR
 *
 * Structure for the directory entry of an icon or cursor file.
 *
 * Members:
 *   bWidth: Width of the image.
 *   bHeight: Height of the image.
 *   bColorCount: Number of colors.
 *   bReserved: Reserved.
 *   wPlanes: Number of planes (for cursors, this field is wXHotSpot).
 *   wBitCount: Number of bits per pixel (for cursors, this field is wYHotSpot).
 *   dwBytesInRes: Number of bytes in the resource.
 *   dwImageOffset: File offset to the start of the image.
 *
 * Purpose:
 *   This structure defines the directory entry of an icon or cursor file.
 */
typedef struct
{
   BYTE  bWidth;
   BYTE  bHeight;
   BYTE  bColorCount;
   BYTE  bReserved;
   WORD  wPlanes;                // for cursors, this field = wXHotSpot
   WORD  wBitCount;              // for cursors, this field = wYHotSpot
   DWORD dwBytesInRes;
   DWORD dwImageOffset;          // file-offset to the start of ICONIMAGE
} ICONDIR;

/*
 * ICONIMAGE
 *
 * Structure for the image data of an icon or cursor file.
 *
 * Members:
 *   biHeader: Header for the color bitmap (no mask header).
 *
 * Purpose:
 *   This structure defines the image data of an icon or cursor file.
 */
typedef struct
{
   BITMAPINFOHEADER  biHeader;   // header for color bitmap (no mask header)
} ICONIMAGE;

/*
 * WriteIconHeader
 *
 * Writes the header of an icon file to disk.
 *
 * Parameters:
 *   hFile: Handle to the file.
 *   nImages: Number of images.
 *
 * Return Value:
 *   Returns the number of bytes written.
 *
 * Purpose:
 *   This function writes the header of an icon file to disk.
 */
static UINT WriteIconHeader( HANDLE hFile, int nImages )
{
   ICONHEADER  iconheader;
   UINT        nWritten;

   // Setup the icon header
   iconheader.idReserved = 0;    // Must be 0
   iconheader.idType = 1;        // Type 1 = ICON (type 2 = CURSOR)
   iconheader.idCount = ( WORD ) nImages;       // number of ICONDIRs

   // Write the header to disk
   WriteFile( hFile, ( LPVOID ) & iconheader, sizeof( iconheader ), ( LPDWORD ) & nWritten, NULL );

   // following ICONHEADER is a series of ICONDIR structures (idCount of them, in fact)
   return nWritten;
}

/*
 * NumBitmapBytes
 *
 * Calculates the number of bytes a bitmap will take on disk.
 *
 * Parameters:
 *   pBitmap: Pointer to the bitmap.
 *
 * Return Value:
 *   Returns the number of bytes the bitmap will take on disk.
 *
 * Purpose:
 *   This function calculates the number of bytes a bitmap will take on disk.
 */
static UINT NumBitmapBytes( BITMAP *pBitmap )
{
   int   nWidthBytes = pBitmap->bmWidthBytes;

   // bitmap scanlines MUST be a multiple of 4 bytes when stored
   // inside a bitmap resource, so round up if necessary
   if( nWidthBytes & 3 )
   {
      nWidthBytes = ( nWidthBytes + 4 ) &~3;
   }

   return nWidthBytes * pBitmap->bmHeight;
}

/*
 * WriteIconImageHeader
 *
 * Writes the image header of an icon file to disk.
 *
 * Parameters:
 *   hFile: Handle to the file.
 *   pbmpColor: Pointer to the color bitmap.
 *   pbmpMask: Pointer to the mask bitmap.
 *
 * Return Value:
 *   Returns the number of bytes written.
 *
 * Purpose:
 *   This function writes the image header of an icon file to disk.
 */
static UINT WriteIconImageHeader( HANDLE hFile, BITMAP *pbmpColor, BITMAP *pbmpMask )
{
   BITMAPINFOHEADER  biHeader;
   UINT              nWritten;
   UINT              nImageBytes;

   // calculate how much space the COLOR and MASK bitmaps take
   nImageBytes = NumBitmapBytes( pbmpColor ) + NumBitmapBytes( pbmpMask );

   // write the ICONIMAGE to disk (first the BITMAPINFOHEADER)
   ZeroMemory( &biHeader, sizeof( biHeader ) );

   // Fill in only those fields that are necessary
   biHeader.biSize = sizeof( biHeader );
   biHeader.biWidth = pbmpColor->bmWidth;
   biHeader.biHeight = pbmpColor->bmHeight * 2; // height of color+mono
   biHeader.biPlanes = pbmpColor->bmPlanes;
   biHeader.biBitCount = pbmpColor->bmBitsPixel;
   biHeader.biSizeImage = nImageBytes;

   // write the BITMAPINFOHEADER
   WriteFile( hFile, ( LPVOID ) & biHeader, sizeof( biHeader ), ( LPDWORD ) & nWritten, NULL );

   return nWritten;
}

/*
 * GetIconBitmapInfo
 *
 * Gets information about an icon's bitmaps.
 *
 * Parameters:
 *   hIcon: Handle to the icon.
 *   pIconInfo: Pointer to the ICONINFO structure.
 *   pbmpColor: Pointer to the color bitmap.
 *   pbmpMask: Pointer to the mask bitmap.
 *
 * Return Value:
 *   Returns TRUE if the information was retrieved successfully, otherwise FALSE.
 *
 * Purpose:
 *   This function gets information about an icon's bitmaps.
 */
static BOOL GetIconBitmapInfo( HICON hIcon, ICONINFO *pIconInfo, BITMAP *pbmpColor, BITMAP *pbmpMask )
{
   if( !GetIconInfo( hIcon, pIconInfo ) )
   {
      return FALSE;
   }

   if( !GetObject( pIconInfo->hbmColor, sizeof( BITMAP ), pbmpColor ) )
   {
      return FALSE;
   }

   if( !GetObject( pIconInfo->hbmMask, sizeof( BITMAP ), pbmpMask ) )
   {
      return FALSE;
   }

   return TRUE;
}

/*
 * WriteIconDirectoryEntry
 *
 * Writes a directory entry of an icon file to disk.
 *
 * Parameters:
 *   hFile: Handle to the file.
 *   hIcon: Handle to the icon.
 *   nImageOffset: Offset of the image.
 *
 * Return Value:
 *   Returns the number of bytes written.
 *
 * Purpose:
 *   This function writes a directory entry of an icon file to disk.
 */
static UINT WriteIconDirectoryEntry( HANDLE hFile, HICON hIcon, UINT nImageOffset )
{
   ICONINFO iconInfo;
   ICONDIR  iconDir;
   BITMAP   bmpColor;
   BITMAP   bmpMask;
   UINT     nWritten;
   UINT     nColorCount;
   UINT     nImageBytes;

   GetIconBitmapInfo( hIcon, &iconInfo, &bmpColor, &bmpMask );
   nImageBytes = NumBitmapBytes( &bmpColor ) + NumBitmapBytes( &bmpMask );

   if( bmpColor.bmBitsPixel >= 8 )
   {
      nColorCount = 0;
   }
   else
   {
      nColorCount = 1 << ( bmpColor.bmBitsPixel * bmpColor.bmPlanes );
   }

   iconDir.bWidth = ( BYTE ) bmpColor.bmWidth;
   iconDir.bHeight = ( BYTE ) bmpColor.bmHeight;
   iconDir.bColorCount = ( BYTE ) nColorCount;
   iconDir.bReserved = 0;
   iconDir.wPlanes = bmpColor.bmPlanes;
   iconDir.wBitCount = bmpColor.bmBitsPixel;
   iconDir.dwBytesInRes = sizeof( BITMAPINFOHEADER ) + nImageBytes;
   iconDir.dwImageOffset = nImageOffset;

   WriteFile( hFile, ( LPVOID ) & iconDir, sizeof( iconDir ), ( LPDWORD ) & nWritten, NULL );

   DeleteObject( iconInfo.hbmColor );
   DeleteObject( iconInfo.hbmMask );

   return nWritten;
}

/*
 * WriteIconData
 *
 * Writes the image data of an icon file to disk.
 *
 * Parameters:
 *   hFile: Handle to the file.
 *   hBitmap: Handle to the bitmap.
 *
 * Return Value:
 *   Returns the number of bytes written.
 *
 * Purpose:
 *   This function writes the image data of an icon file to disk.
 */
static UINT WriteIconData( HANDLE hFile, HBITMAP hBitmap )
{
   BITMAP   bmp;
   int      i;
   BYTE     *pIconData;
   UINT     nBitmapBytes;
   UINT     nWritten;

   GetObject( hBitmap, sizeof( BITMAP ), &bmp );
   nBitmapBytes = NumBitmapBytes( &bmp );
   pIconData = ( BYTE * ) malloc( nBitmapBytes );
   GetBitmapBits( hBitmap, nBitmapBytes, pIconData );

   // bitmaps are stored inverted (vertically) when on disk
   // so write out each line in turn, starting at the bottom + working
   // towards the top of the bitmap. Also, the bitmaps are stored in packed
   // in memory - scanlines are NOT 32bit aligned, just 1-after-the-other
   for( i = bmp.bmHeight - 1; i >= 0; i-- )
   {
      // Write the bitmap scanline
      WriteFile( hFile, pIconData + ( i * bmp.bmWidthBytes ), // calculate offset to the line
      bmp.bmWidthBytes, // 1 line of BYTES
      ( LPDWORD ) & nWritten, NULL );

      // extend to a 32bit boundary (in the file) if necessary
      if( bmp.bmWidthBytes & 3 )
      {
         DWORD padding = 0;
         WriteFile( hFile, ( LPVOID ) & padding, 4 - bmp.bmWidthBytes, ( LPDWORD ) & nWritten, NULL );
      }
   }

   free( pIconData );
   return nBitmapBytes;
}

/*
 * SaveIconToFile
 *
 * Saves an icon to a file.
 *
 * Parameters:
 *   szIconFile: Name of the file to save the icon to.
 *   hIcon: Array of handles to the icons.
 *   nNumIcons: Number of icons.
 *
 * Return Value:
 *   Returns TRUE if the icon was saved successfully, otherwise FALSE.
 *
 * Purpose:
 *   This function saves an icon to a file.
 */
BOOL SaveIconToFile( TCHAR *szIconFile, HICON hIcon[], int nNumIcons )
{
   HANDLE   hFile;
   int      i;
   int      *pImageOffset;

   if( hIcon == 0 || nNumIcons < 1 )
   {
      return FALSE;
   }

   // Save icon to disk:
   hFile = CreateFile( szIconFile, GENERIC_WRITE, 0, 0, CREATE_ALWAYS, 0, 0 );

   if( hFile == INVALID_HANDLE_VALUE )
   {
      return FALSE;
   }

   //
   // Write the iconheader first of all
   //
   WriteIconHeader( hFile, nNumIcons );

   //
   // Leave space for the IconDir entries
   //
   SetFilePointer( hFile, sizeof( ICONDIR ) * nNumIcons, 0, FILE_CURRENT );
   pImageOffset = ( int * ) malloc( nNumIcons * sizeof( int ) );

   //
   // Now write the actual icon images
   //
   for( i = 0; i < nNumIcons; i++ )
   {
      ICONINFO iconInfo;
      BITMAP   bmpColor, bmpMask;

      GetIconBitmapInfo( hIcon[i], &iconInfo, &bmpColor, &bmpMask );

      // record the file-offset of the icon image for when we write the icon directories
      pImageOffset[i] = SetFilePointer( hFile, 0, 0, FILE_CURRENT );

      // bitmapinfoheader + colortable
      WriteIconImageHeader( hFile, &bmpColor, &bmpMask );

      // color and mask bitmaps
      WriteIconData( hFile, iconInfo.hbmColor );
      WriteIconData( hFile, iconInfo.hbmMask );

      DeleteObject( iconInfo.hbmColor );
      DeleteObject( iconInfo.hbmMask );
   }

   //
   // Lastly, skip back and write the icon directories.
   //
   SetFilePointer( hFile, sizeof( ICONHEADER ), 0, FILE_BEGIN );

   for( i = 0; i < nNumIcons; i++ )
   {
      WriteIconDirectoryEntry( hFile, hIcon[i], pImageOffset[i] );
   }

   free( pImageOffset );

   // finished
   CloseHandle( hFile );
   return TRUE;
}

/*
 * C_SAVEHICONTOFILE
 *
 * Saves an icon to a file.
 *
 * Parameters:
 *   1. szIconFile: Name of the file to save the icon to.
 *   2. pArray: Array of handles to the icons.
 *   3. nLen: Number of icons.
 *
 * Return Value:
 *   Returns TRUE if the icon was saved successfully, otherwise FALSE.
 *
 * Purpose:
 *   This function saves an icon to a file.
 */
HB_FUNC( C_SAVEHICONTOFILE )
{
#ifndef UNICODE
   const char  *szIconFile = hb_parc( 1 );
#else
   TCHAR       *szIconFile = AnsiToWide( hb_parc( 1 ) );
#endif
   HICON       hIcon[9];
   PHB_ITEM    pArray = hb_param( 2, HB_IT_ARRAY );
   int         nLen;

   if( pArray && ( ( nLen = ( int ) hb_arrayLen( pArray ) ) > 0 ) )
   {
      int   i;

      for( i = 0; i < nLen; i++ )
      {
         hIcon[i] = ( HICON ) ( LONG_PTR ) hb_arrayGetNL( pArray, i + 1 );
      }

      hmg_ret_L( SaveIconToFile( ( TCHAR * ) szIconFile, hIcon, hb_parnidef( 3, nLen ) ) );

      for( i = 0; i < nLen; i++ )
      {
         DestroyIcon( hIcon[i] );
      }
   }
   else
   {
      hb_retl( FALSE );
   }

#ifdef UNICODE
   hb_xfree( szIconFile );
#endif
}

/*
 * bmp_SaveFile
 *
 * Saves a bitmap to a file.
 *
 * Parameters:
 *   hBitmap: Handle to the bitmap.
 *   FileName: Name of the file to save the bitmap to.
 *
 * Return Value:
 *   Returns TRUE if the bitmap was saved successfully, otherwise FALSE.
 *
 * Purpose:
 *   This function saves a bitmap to a file.
 */
BOOL bmp_SaveFile( HBITMAP hBitmap, TCHAR *FileName )
{
   HGLOBAL           hBits;
   LPBYTE            lp_hBits;
   HANDLE            hFile;
   HDC               memDC;
   BITMAPFILEHEADER  BIFH;
   BITMAPINFO        Bitmap_Info;
   BITMAP            bm;
   DWORD             nBytes_Bits, nBytes_Written;
   BOOL              ret;

   memDC = CreateCompatibleDC( NULL );
   SelectObject( memDC, hBitmap );
   GetObject( hBitmap, sizeof( BITMAP ), ( LPBYTE ) & bm );
   bm.bmBitsPixel = 24;
   bm.bmWidthBytes = ( bm.bmWidth * bm.bmBitsPixel + 31 ) / 32 * 4;
   nBytes_Bits = ( DWORD ) ( bm.bmWidthBytes * labs( bm.bmHeight ) );
   BIFH.bfType = ( 'M' << 8 ) + 'B';
   BIFH.bfSize = sizeof( BITMAPFILEHEADER ) + sizeof( BITMAPINFOHEADER ) + nBytes_Bits;
   BIFH.bfReserved1 = 0;
   BIFH.bfReserved2 = 0;
   BIFH.bfOffBits = sizeof( BITMAPFILEHEADER ) + sizeof( BITMAPINFOHEADER );
   Bitmap_Info.bmiHeader.biSize = sizeof( BITMAPINFOHEADER );
   Bitmap_Info.bmiHeader.biWidth = bm.bmWidth;
   Bitmap_Info.bmiHeader.biHeight = bm.bmHeight;
   Bitmap_Info.bmiHeader.biPlanes = 1;
   Bitmap_Info.bmiHeader.biBitCount = 24;
   Bitmap_Info.bmiHeader.biCompression = BI_RGB;
   Bitmap_Info.bmiHeader.biSizeImage = 0;
   Bitmap_Info.bmiHeader.biXPelsPerMeter = 0;
   Bitmap_Info.bmiHeader.biYPelsPerMeter = 0;
   Bitmap_Info.bmiHeader.biClrUsed = 0;
   Bitmap_Info.bmiHeader.biClrImportant = 0;

   hBits = GlobalAlloc( GHND, ( DWORD ) nBytes_Bits );

   if( hBits == NULL )
   {
      return FALSE;
   }

   lp_hBits = ( LPBYTE ) GlobalLock( hBits );
   GetDIBits( memDC, hBitmap, 0, Bitmap_Info.bmiHeader.biHeight, ( LPVOID ) lp_hBits, &Bitmap_Info, DIB_RGB_COLORS );

   hFile = CreateFile( FileName, GENERIC_WRITE, 0, NULL, CREATE_ALWAYS, FILE_ATTRIBUTE_NORMAL | FILE_FLAG_SEQUENTIAL_SCAN, NULL );

   if( hFile != INVALID_HANDLE_VALUE )
   {
      WriteFile( hFile, ( LPBYTE ) & BIFH, sizeof( BITMAPFILEHEADER ), &nBytes_Written, NULL );
      WriteFile( hFile, ( LPBYTE ) & Bitmap_Info.bmiHeader, sizeof( BITMAPINFOHEADER ), &nBytes_Written, NULL );
      WriteFile( hFile, ( LPBYTE ) lp_hBits, nBytes_Bits, &nBytes_Written, NULL );
      CloseHandle( hFile );
      ret = TRUE;
   }
   else
   {
      ret = FALSE;
   }

   GlobalUnlock( hBits );
   GlobalFree( hBits );
   DeleteDC( memDC );

   return ret;
}

/*
 * HMG_ImageListLoadFirst
 *
 * Loads the first image from a file into an image list.
 *
 * Parameters:
 *   FileName: Name of the file to load the image from.
 *   cGrow: Number of images to grow the image list by.
 *   Transparent: Transparency option.
 *   nWidth: Pointer to the width of the image.
 *   nHeight: Pointer to the height of the image.
 *
 * Return Value:
 *   Returns the handle to the created image list.
 *
 * Purpose:
 *   This function loads the first image from a file into an image list.
 */
HIMAGELIST HMG_ImageListLoadFirst( const char *FileName, int cGrow, int Transparent, int *nWidth, int *nHeight )
{
   HIMAGELIST  hImageList;
   HBITMAP     hBitmap;
   BITMAP      Bmp;
   TCHAR       TempPath[MAX_PATH];
   TCHAR       TempPathFileName[MAX_PATH];

   s_nWidth = *nWidth;
   s_nHeight = *nHeight;

   hBitmap = HMG_LoadPicture( FileName, s_nWidth, s_nHeight, NULL, 0, 0, -1, 0, HB_FALSE, 255 );

   if( hBitmap == NULL )
   {
      return NULL;
   }

   GetObject( hBitmap, sizeof( BITMAP ), &Bmp );

   if( nWidth != NULL )
   {
      *nWidth = Bmp.bmWidth;
   }

   if( nHeight != NULL )
   {
      *nHeight = Bmp.bmHeight;
   }

   GetTempPath( MAX_PATH, TempPath );
   GetTempFileName( TempPath, TEXT( "HMG" ), 0, TempPathFileName );

   bmp_SaveFile( hBitmap, TempPathFileName );
   DeleteObject( hBitmap );

   if( Transparent == 1 )
   {
      hImageList = ImageList_LoadImage
         (
            GetResources(),
            TempPathFileName,
            Bmp.bmWidth,
            cGrow,
            CLR_DEFAULT,
            IMAGE_BITMAP,
            LR_LOADFROMFILE | LR_CREATEDIBSECTION | LR_LOADMAP3DCOLORS | LR_LOADTRANSPARENT
         );
   }
   else
   {
      hImageList = ImageList_LoadImage( GetResources(), TempPathFileName, Bmp.bmWidth, cGrow, CLR_NONE, IMAGE_BITMAP, LR_LOADFROMFILE | LR_CREATEDIBSECTION | LR_LOADMAP3DCOLORS );
   }

   DeleteFile( TempPathFileName );
   return hImageList;
}

/*
 * HMG_ImageListAdd
 *
 * Adds an image to an image list.
 *
 * Parameters:
 *   hImageList: Handle to the image list.
 *   FileName: Name of the file to load the image from.
 *   Transparent: Transparency option.
 *
 * Return Value:
 *   None.
 *
 * Purpose:
 *   This function adds an image to an image list.
 */
void HMG_ImageListAdd( HIMAGELIST hImageList, char *FileName, int Transparent )
{
   HBITMAP  hBitmap;

   if( hImageList == NULL )
   {
      return;
   }

   hBitmap = HMG_LoadPicture( FileName, s_nWidth, s_nHeight, NULL, 0, 0, -1, 0, HB_FALSE, 255 );

   if( hBitmap == NULL )
   {
      return;
   }

   if( Transparent == 1 )
   {
      ImageList_AddMasked( hImageList, hBitmap, CLR_DEFAULT );
   }
   else
   {
      ImageList_AddMasked( hImageList, hBitmap, CLR_NONE );
   }

   DeleteObject( hBitmap );
}
