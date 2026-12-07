/*
 * MINIGUI - Harbour Win32 GUI library source code
 *
 * Copyright 2026 Verchenko Andrey <verchenkoag@gmail.com> Dmitrov, Moscow region
 *
 * GDI+ background painter for MiniGUI BUTTONEX (WM_DRAWITEM).
 * GDI+ Flat API functions are loaded dynamically to avoid relying on
 * compiler-specific imported declarations. Function signatures below
 * follow the GDI+ Flat API and use the Windows x64 ABI.
 */
#include <mgdefs.h>
#include <hbapiitm.h>
#include <string.h>

#include <hbgdiplus.h>

extern HB_PTRUINT wapi_GetProcAddress( HMODULE hModule, LPCSTR lpProcName );
extern HINSTANCE GetResources( void );

/* ------------------------------------------------------------------ */
/* GDI+ Flat API function pointer declarations                         */
/* ------------------------------------------------------------------ */
typedef GpStatus ( WINGDIPAPI *PFN_GdipCreateFromHDC ) ( HDC, GpGraphics ** );
typedef GpStatus ( WINGDIPAPI *PFN_GdipDeleteGraphics ) ( GpGraphics * );
typedef GpStatus ( WINGDIPAPI *PFN_GdipSetSmoothingMode ) ( GpGraphics *, SmoothingMode );
typedef GpStatus ( WINGDIPAPI *PFN_GdipGraphicsClear ) ( GpGraphics *, ARGB );
typedef GpStatus ( WINGDIPAPI *PFN_GdipCreatePath ) ( GpFillMode, GpPath ** );
typedef GpStatus ( WINGDIPAPI *PFN_GdipDeletePath ) ( GpPath * );
typedef GpStatus ( WINGDIPAPI *PFN_GdipAddPathRectangle ) ( GpPath *, REAL, REAL, REAL, REAL );
typedef GpStatus ( WINGDIPAPI *PFN_GdipAddPathArc ) ( GpPath *, REAL, REAL, REAL, REAL, REAL, REAL );
typedef GpStatus ( WINGDIPAPI *PFN_GdipClosePathFigure ) ( GpPath * );
typedef GpStatus ( WINGDIPAPI *PFN_GdipCreateSolidFill ) ( ARGB, GpSolidFill ** );
typedef GpStatus ( WINGDIPAPI *PFN_GdipDeleteBrush ) ( GpBrush * );
typedef GpStatus ( WINGDIPAPI *PFN_GdipFillPath ) ( GpGraphics *, GpBrush *, GpPath * );
typedef GpStatus ( WINGDIPAPI *PFN_GdipCreatePen1 ) ( ARGB, REAL, GpUnit, GpPen ** );
typedef GpStatus ( WINGDIPAPI *PFN_GdipDeletePen ) ( GpPen * );
typedef GpStatus ( WINGDIPAPI *PFN_GdipDrawPath ) ( GpGraphics *, GpPen *, GpPath * );
typedef GpStatus ( WINGDIPAPI *PFN_GdiplusStartup ) ( ULONG_PTR *, const GdiplusStartupInput *, void * );
typedef void ( WINGDIPAPI *PFN_GdiplusShutdown ) ( ULONG_PTR );

static PFN_GdipCreateFromHDC     pGdipCreateFromHDC = NULL;
static PFN_GdipDeleteGraphics    pGdipDeleteGraphics = NULL;
static PFN_GdipSetSmoothingMode  pGdipSetSmoothingMode = NULL;
static PFN_GdipGraphicsClear     pGdipGraphicsClear = NULL;
static PFN_GdipCreatePath        pGdipCreatePath = NULL;
static PFN_GdipDeletePath        pGdipDeletePath = NULL;
static PFN_GdipAddPathRectangle  pGdipAddPathRectangle = NULL;
static PFN_GdipAddPathArc        pGdipAddPathArc = NULL;
static PFN_GdipClosePathFigure   pGdipClosePathFigure = NULL;
static PFN_GdipCreateSolidFill   pGdipCreateSolidFill = NULL;
static PFN_GdipDeleteBrush       pGdipDeleteBrush = NULL;
static PFN_GdipFillPath          pGdipFillPath = NULL;
static PFN_GdipCreatePen1        pGdipCreatePen1 = NULL;
static PFN_GdipDeletePen         pGdipDeletePen = NULL;
static PFN_GdipDrawPath          pGdipDrawPath = NULL;
static PFN_GdiplusStartup        pGdiplusStartup = NULL;
static PFN_GdiplusShutdown       pGdiplusShutdown = NULL;

static ULONG_PTR                 s_buttonToken = 0;

#define BX_GDIP_FUNCTIONS_READY() \
      ( \
         pGdiplusStartup \
      && pGdiplusShutdown \
      && pGdipCreateFromHDC \
      && pGdipDeleteGraphics \
      && pGdipSetSmoothingMode \
      && pGdipGraphicsClear \
      && pGdipCreatePath \
      && pGdipDeletePath \
      && pGdipAddPathRectangle \
      && pGdipAddPathArc \
      && pGdipClosePathFigure \
      && pGdipCreateSolidFill \
      && pGdipDeleteBrush \
      && pGdipFillPath \
      && pGdipCreatePen1 \
      && pGdipDeletePen \
      && pGdipDrawPath \
      )

/*
 * Resolve into local variables first. Do not publish a partially populated
 * function table: a later call must never mistake one resolved entry for a
 * completely initialized table and call a NULL function pointer.
 */
static BOOL loadGdipFunctions( void )
{
   HMODULE                    hGdip;
   BOOL                       loadedHere = FALSE;

   PFN_GdiplusStartup         pStartup;
   PFN_GdiplusShutdown        pShutdown;
   PFN_GdipCreateFromHDC      pCreateFromHDC;
   PFN_GdipDeleteGraphics     pDeleteGraphics;
   PFN_GdipSetSmoothingMode   pSetSmoothingMode;
   PFN_GdipGraphicsClear      pGraphicsClear;
   PFN_GdipCreatePath         pCreatePath;
   PFN_GdipDeletePath         pDeletePath;
   PFN_GdipAddPathRectangle   pAddPathRectangle;
   PFN_GdipAddPathArc         pAddPathArc;
   PFN_GdipClosePathFigure    pClosePathFigure;
   PFN_GdipCreateSolidFill    pCreateSolidFill;
   PFN_GdipDeleteBrush        pDeleteBrush;
   PFN_GdipFillPath           pFillPath;
   PFN_GdipCreatePen1         pCreatePen1;
   PFN_GdipDeletePen          pDeletePen;
   PFN_GdipDrawPath           pDrawPath;

   if( BX_GDIP_FUNCTIONS_READY() )
   {
      return TRUE;
   }

   hGdip = GetModuleHandle( TEXT( "gdiplus.dll" ) );
   if( !hGdip )
   {
      hGdip = LoadLibrary( TEXT( "gdiplus.dll" ) );
      if( !hGdip )
      {
         return FALSE;
      }

      loadedHere = TRUE;
   }

   /* GetProcAddress returns FARPROC, a native function pointer. */
   pStartup = ( PFN_GdiplusStartup ) wapi_GetProcAddress( hGdip, "GdiplusStartup" );
   pShutdown = ( PFN_GdiplusShutdown ) wapi_GetProcAddress( hGdip, "GdiplusShutdown" );
   pCreateFromHDC = ( PFN_GdipCreateFromHDC ) wapi_GetProcAddress( hGdip, "GdipCreateFromHDC" );
   pDeleteGraphics = ( PFN_GdipDeleteGraphics ) wapi_GetProcAddress( hGdip, "GdipDeleteGraphics" );
   pSetSmoothingMode = ( PFN_GdipSetSmoothingMode ) wapi_GetProcAddress( hGdip, "GdipSetSmoothingMode" );
   pGraphicsClear = ( PFN_GdipGraphicsClear ) wapi_GetProcAddress( hGdip, "GdipGraphicsClear" );
   pCreatePath = ( PFN_GdipCreatePath ) wapi_GetProcAddress( hGdip, "GdipCreatePath" );
   pDeletePath = ( PFN_GdipDeletePath ) wapi_GetProcAddress( hGdip, "GdipDeletePath" );
   pAddPathRectangle = ( PFN_GdipAddPathRectangle ) wapi_GetProcAddress( hGdip, "GdipAddPathRectangle" );
   pAddPathArc = ( PFN_GdipAddPathArc ) wapi_GetProcAddress( hGdip, "GdipAddPathArc" );
   pClosePathFigure = ( PFN_GdipClosePathFigure ) wapi_GetProcAddress( hGdip, "GdipClosePathFigure" );
   pCreateSolidFill = ( PFN_GdipCreateSolidFill ) wapi_GetProcAddress( hGdip, "GdipCreateSolidFill" );
   pDeleteBrush = ( PFN_GdipDeleteBrush ) wapi_GetProcAddress( hGdip, "GdipDeleteBrush" );
   pFillPath = ( PFN_GdipFillPath ) wapi_GetProcAddress( hGdip, "GdipFillPath" );
   pCreatePen1 = ( PFN_GdipCreatePen1 ) wapi_GetProcAddress( hGdip, "GdipCreatePen1" );
   pDeletePen = ( PFN_GdipDeletePen ) wapi_GetProcAddress( hGdip, "GdipDeletePen" );
   pDrawPath = ( PFN_GdipDrawPath ) wapi_GetProcAddress( hGdip, "GdipDrawPath" );

   if
   (
      !( pStartup
      && pShutdown
      && pCreateFromHDC
      && pDeleteGraphics
      && pSetSmoothingMode
      && pGraphicsClear
      && pCreatePath
      && pDeletePath
      && pAddPathRectangle
      && pAddPathArc
      && pClosePathFigure
      && pCreateSolidFill
      && pDeleteBrush
      && pFillPath
      && pCreatePen1
      && pDeletePen
      && pDrawPath
      )
   )
   {
      if( loadedHere )
      {
         FreeLibrary( hGdip );
      }

      return FALSE;
   }

   /* Publish the complete table only after every required export is found. */
   pGdiplusStartup = pStartup;
   pGdiplusShutdown = pShutdown;
   pGdipCreateFromHDC = pCreateFromHDC;
   pGdipDeleteGraphics = pDeleteGraphics;
   pGdipSetSmoothingMode = pSetSmoothingMode;
   pGdipGraphicsClear = pGraphicsClear;
   pGdipCreatePath = pCreatePath;
   pGdipDeletePath = pDeletePath;
   pGdipAddPathRectangle = pAddPathRectangle;
   pGdipAddPathArc = pAddPathArc;
   pGdipClosePathFigure = pClosePathFigure;
   pGdipCreateSolidFill = pCreateSolidFill;
   pGdipDeleteBrush = pDeleteBrush;
   pGdipFillPath = pFillPath;
   pGdipCreatePen1 = pCreatePen1;
   pGdipDeletePen = pDeletePen;
   pGdipDrawPath = pDrawPath;

   return TRUE;
}

/* ------------------------------------------------------------------ */
/* Colour and geometry helpers                                         */
/* ------------------------------------------------------------------ */
#define BX_FMIN( a, b ) ( ( ( a ) < ( b ) ) ? ( a ) : ( b ) )
#define BX_FMAX( a, b ) ( ( ( a ) > ( b ) ) ? ( a ) : ( b ) )

static COLORREF buttonColor( int parameter )
{
   PHB_ITEM color = hb_param( parameter, HB_IT_ARRAY );

   if( !color || hb_arrayLen( color ) < 3 )
   {
      return RGB( 0, 0, 0 );
   }
   {
      int   r = hb_arrayGetNI( color, 1 );
      int   g = hb_arrayGetNI( color, 2 );
      int   b = hb_arrayGetNI( color, 3 );

      r = r < 0 ? 0 : ( r > 255 ? 255 : r );
      g = g < 0 ? 0 : ( g > 255 ? 255 : g );
      b = b < 0 ? 0 : ( b > 255 ? 255 : b );

      return RGB( r, g, b );
   }
}

static ARGB buttonARGB( int parameter )
{
   COLORREF clr = buttonColor( parameter );

   return( ARGB ) ( 0xFF000000UL | ( ( DWORD ) GetRValue( clr ) << 16 ) | ( ( DWORD ) GetGValue( clr ) << 8 ) | ( DWORD ) GetBValue( clr ) );
}

#if defined( __BORLANDC__ )
#pragma warn -sig   // disable "Conversion may lose significant digits"
#endif

/* Clamp the radius to the available rectangle; zero produces a square button. */
static GpPath *buttonPath( REAL x, REAL y, REAL width, REAL height, REAL radius )
{
   GpPath   *path = NULL;
   REAL     diameter;
   GpStatus status;

   if( width <= 0.0f || height <= 0.0f )
   {
      return NULL;
   }

   status = pGdipCreatePath( FillModeWinding, &path );
   if( status != Ok || !path )
   {
      if( path )
      {
         pGdipDeletePath( path );
      }

      return NULL;
   }

   radius = BX_FMAX( 0.0f, BX_FMIN( radius, BX_FMIN( width, height ) / 2.0f ) );
   diameter = radius * 2.0f;

   if( radius <= 0.0f )
   {
      status = pGdipAddPathRectangle( path, x, y, width, height );
   }
   else
   {
      status = pGdipAddPathArc( path, x, y, diameter, diameter, 180.0f, 90.0f );
      if( status == Ok )
      {
         status = pGdipAddPathArc( path, x + width - diameter, y, diameter, diameter, 270.0f, 90.0f );
      }

      if( status == Ok )
      {
         status = pGdipAddPathArc( path, x + width - diameter, y + height - diameter, diameter, diameter, 0.0f, 90.0f );
      }

      if( status == Ok )
      {
         status = pGdipAddPathArc( path, x, y + height - diameter, diameter, diameter, 90.0f, 90.0f );
      }

      if( status == Ok )
      {
         status = pGdipClosePathFigure( path );
      }
   }

   if( status != Ok )
   {
      pGdipDeletePath( path );
      return NULL;
   }

   return path;
}

/* Obtain dimensions from the native icon if the Harbour size array is absent
 * or invalid. GetIconInfo creates bitmap copies; this function always deletes
 * those copies and never destroys the caller-owned HICON. */
static BOOL buttonIconSize( HICON icon, PHB_ITEM iconSize, int *pWidth, int *pHeight )
{
   ICONINFO ii;
   BITMAP   bm;
   int      width = 0;
   int      height = 0;

   if( !icon || !GetIconInfo( icon, &ii ) )
   {
      return FALSE;
   }

   if( iconSize && hb_arrayLen( iconSize ) >= 2 )
   {
      width = hb_arrayGetNI( iconSize, 1 );
      height = hb_arrayGetNI( iconSize, 2 );
   }

   if( ( width <= 0 || height <= 0 ) && ii.hbmColor && GetObject( ii.hbmColor, sizeof( bm ), &bm ) == sizeof( bm ) )
   {
      width = bm.bmWidth;
      height = bm.bmHeight;
   }

   if( ( width <= 0 || height <= 0 ) && ii.hbmMask && GetObject( ii.hbmMask, sizeof( bm ), &bm ) == sizeof( bm ) )
   {
      width = bm.bmWidth;

      /* A monochrome icon mask stores AND and XOR masks vertically. */
      height = bm.bmHeight / 2;
   }

   if( ii.hbmColor )
   {
      DeleteObject( ii.hbmColor );
   }

   if( ii.hbmMask )
   {
      DeleteObject( ii.hbmMask );
   }

   if( width <= 0 || height <= 0 )
   {
      width = GetSystemMetrics( SM_CXSMICON );
      height = GetSystemMetrics( SM_CYSMICON );
   }

   if( width <= 0 || height <= 0 )
   {
      return FALSE;
   }

   *pWidth = width;
   *pHeight = height;
   return TRUE;
}

/* ------------------------------------------------------------------ */
/* GDI+ startup / shutdown                                             */
/* ------------------------------------------------------------------ */
HB_FUNC( GDIPBUTTONSTART )
{
   GdiplusStartupInput  input;
   GpStatus             status;

   if( s_buttonToken != 0 )
   {
      hb_retl( TRUE );
      return;
   }

   if( !loadGdipFunctions() )
   {
      hb_retl( FALSE );
      return;
   }

   memset( &input, 0, sizeof( input ) );
   input.GdiplusVersion = 1;

   status = pGdiplusStartup( &s_buttonToken, &input, NULL );
   if( status != Ok )
   {
      s_buttonToken = 0;
      hb_retl( FALSE );
      return;
   }

   hb_retl( TRUE );
}

HB_FUNC( GDIPBUTTONSTOP )
{
   if( s_buttonToken != 0 && pGdiplusShutdown )
   {
      pGdiplusShutdown( s_buttonToken );
      s_buttonToken = 0;
   }
}

/* Create one owned HICON from two shared icon resources, preserving alpha. */
HB_FUNC( GDIPBUTTONCOMBINEICONS )
{
   const char * firstName = hb_parc( 1 );
   const char * secondName = hb_parc( 2 );
   HICON first, second, result = NULL;
   GpBitmap * firstImage = NULL, * secondImage = NULL, * combined = NULL;
   GpGraphics * graphics = NULL;
   UINT firstWidth = 0, firstHeight = 0, secondWidth = 0, secondHeight = 0;
   UINT height;

   if( !s_buttonToken || !firstName || !*firstName || !secondName || !*secondName ) goto cleanup;
   first = ( HICON ) LoadImageA( GetResources(), firstName, IMAGE_ICON, 0, 0, LR_SHARED );
   second = ( HICON ) LoadImageA( GetResources(), secondName, IMAGE_ICON, 0, 0, LR_SHARED );
   if( !first || !second ) goto cleanup;
   if( GdipCreateBitmapFromHICON( first, &firstImage ) != Ok ) goto cleanup;
   if( GdipCreateBitmapFromHICON( second, &secondImage ) != Ok ) goto cleanup;
   if( GdipGetImageWidth( ( GpImage * ) firstImage, &firstWidth ) != Ok ||
       GdipGetImageHeight( ( GpImage * ) firstImage, &firstHeight ) != Ok ||
       GdipGetImageWidth( ( GpImage * ) secondImage, &secondWidth ) != Ok ||
       GdipGetImageHeight( ( GpImage * ) secondImage, &secondHeight ) != Ok ) goto cleanup;
   height = max( firstHeight, secondHeight );
   if( !firstWidth || !secondWidth || !height ) goto cleanup;
   if( GdipCreateBitmapFromScan0( firstWidth + secondWidth, height, 0, PixelFormat32bppARGB, NULL, &combined ) != Ok ) goto cleanup;
   if( GdipGetImageGraphicsContext( ( GpImage * ) combined, &graphics ) != Ok ) goto cleanup;
   if( GdipGraphicsClear( graphics, 0 ) != Ok ) goto cleanup;
   if( GdipDrawImageRectI( graphics, ( GpImage * ) firstImage, 0, ( height - firstHeight ) / 2, firstWidth, firstHeight ) != Ok ) goto cleanup;
   if( GdipDrawImageRectI( graphics, ( GpImage * ) secondImage, firstWidth, ( height - secondHeight ) / 2, secondWidth, secondHeight ) != Ok ) goto cleanup;
   GdipDeleteGraphics( graphics );
   graphics = NULL;
   if( GdipCreateHICONFromBitmap( combined, &result ) != Ok ) result = NULL;

cleanup:
   if( graphics ) GdipDeleteGraphics( graphics );
   if( combined ) GdipDisposeImage( ( GpImage * ) combined );
   if( secondImage ) GdipDisposeImage( ( GpImage * ) secondImage );
   if( firstImage ) GdipDisposeImage( ( GpImage * ) firstImage );
   hmg_ret_raw_HANDLE( result );
}

/* ------------------------------------------------------------------ */
/* BUTTONEX owner-draw routine                                         */
/* ------------------------------------------------------------------ */
HB_FUNC( GDIPBUTTONPAINT )
{
   DRAWITEMSTRUCT *dis = hmg_par_raw_DITEMSTRUCT( 1 );
   HDC            buffer;
   HBITMAP        bitmap = NULL;
   HGDIOBJ        oldBitmap = NULL;
   HGDIOBJ        oldFont = NULL;
   GpGraphics     *graphics = NULL;
   GpPath         *path = NULL;
   GpPath         *focusPath = NULL;
   GpSolidFill    *fill = NULL;
   GpPen          *border = NULL;
   GpPen          *focus = NULL;
   HICON          icon = hmg_par_raw_HICON( 9 );
   PHB_ITEM       iconSize = hb_param( 11, HB_IT_ARRAY );
   const char     *rightName = hb_parc( 12 );
   HICON          rightIcon = NULL;
   ICONINFO       rightInfo;
   BITMAP         rightBitmap;
   TCHAR          *caption = NULL;
   RECT           textRect;
   HFONT          font;
   HGDIOBJ        selectedFont;
   REAL           radius = ( REAL ) hb_parnd( 2 );
   REAL           borderWidth = ( REAL ) hb_parnd( 8 );
   REAL           inset;
   int            width, height;
   int            iconWidth = 0, iconHeight = 0;
   int            iconX, iconY, textHeight, shift, length;
   int            rightWidth = 0, rightHeight = 0, rightX = 0, rightY = 0;
   UINT           textFlags = DT_CENTER;
   BOOL           vertical = hb_parl( 10 );
   BOOL           success = FALSE;
   BOOL           disabled, focused;

   if( !s_buttonToken || !BX_GDIP_FUNCTIONS_READY() || !dis )
   {
      hb_retl( FALSE );
      return;
   }

   if( dis->CtlType != ODT_BUTTON || !dis->hwndItem || !dis->hDC )
   {
      hb_retl( FALSE );
      return;
   }

   width = dis->rcItem.right - dis->rcItem.left;
   height = dis->rcItem.bottom - dis->rcItem.top;

   if( width < 8 || height < 8 )
   {
      hb_retl( FALSE );
      return;
   }

   disabled = ( dis->itemState & ODS_DISABLED ) != 0;
   focused = !disabled && ( dis->itemState & ODS_FOCUS ) && !( dis->itemState & ODS_NOFOCUSRECT );
   shift = ( !disabled && ( dis->itemState & ODS_SELECTED ) ) ? 1 : 0;

   borderWidth = BX_FMAX( 0.0f, BX_FMIN( borderWidth, BX_FMIN( ( REAL ) width, ( REAL ) height ) / 4.0f ) );
   inset = borderWidth / 2.0f + 0.5f;

   buffer = CreateCompatibleDC( dis->hDC );
   if( !buffer )
   {
      goto cleanup;
   }

   bitmap = CreateCompatibleBitmap( dis->hDC, width, height );
   if( !bitmap )
   {
      goto cleanup;
   }

   oldBitmap = SelectObject( buffer, bitmap );
   if( !oldBitmap || oldBitmap == HGDI_ERROR )
   {
      goto cleanup;
   }

   if( pGdipCreateFromHDC( buffer, &graphics ) != Ok || !graphics )
   {
      goto cleanup;
   }

   if( pGdipSetSmoothingMode( graphics, SmoothingModeAntiAlias ) != Ok )
   {
      goto cleanup;
   }

   if( pGdipGraphicsClear( graphics, buttonARGB( 6 ) ) != Ok )
   {
      goto cleanup;
   }

   path = buttonPath( inset, inset, ( REAL ) width - 2.0f * inset, ( REAL ) height - 2.0f * inset, radius );
   if( !path )
   {
      goto cleanup;
   }

   if( pGdipCreateSolidFill( buttonARGB( 3 ), &fill ) != Ok || !fill )
   {
      goto cleanup;
   }

   if( pGdipFillPath( graphics, ( GpBrush * ) fill, path ) != Ok )
   {
      goto cleanup;
   }

   if( borderWidth > 0.0f )
   {
      if( pGdipCreatePen1( buttonARGB( 4 ), borderWidth, UnitPixel, &border ) != Ok || !border )
      {
         goto cleanup;
      }

      if( pGdipDrawPath( graphics, border, path ) != Ok )
      {
         goto cleanup;
      }
   }

   if( focused )
   {
      REAL  fw = ( REAL ) width - 2.0f * inset - 6.0f;
      REAL  fh = ( REAL ) height - 2.0f * inset - 6.0f;
      REAL  fr = radius - 3.0f;

      focusPath = buttonPath( inset + 3.0f, inset + 3.0f, fw, fh, fr );
      if( !focusPath )
      {
         goto cleanup;
      }

      if( pGdipCreatePen1( buttonARGB( 7 ), 1.0f, UnitPixel, &focus ) != Ok || !focus )
      {
         goto cleanup;
      }

      if( pGdipDrawPath( graphics, focus, focusPath ) != Ok )
      {
         goto cleanup;
      }
   }

   /* Release the GDI+ graphics before using GDI text/icon functions. */
   pGdipDeleteGraphics( graphics );
   graphics = NULL;

   font = ( HFONT ) SendMessage( dis->hwndItem, WM_GETFONT, 0, 0 );
   selectedFont = font ? ( HGDIOBJ ) font : GetStockObject( DEFAULT_GUI_FONT );
   oldFont = SelectObject( buffer, selectedFont );
   if( !oldFont || oldFont == HGDI_ERROR )
   {
      goto cleanup;
   }

   SetBkMode( buffer, TRANSPARENT );
   SetTextColor( buffer, buttonColor( 5 ) );

   if( dis->itemState & ODS_NOACCEL )
   {
      textFlags |= DT_HIDEPREFIX;
   }

   length = GetWindowTextLength( dis->hwndItem );
   if( length < 0 )
   {
      length = 0;
   }

   caption = ( TCHAR * ) hb_xgrab( ( ( size_t ) length + 1 ) * sizeof( TCHAR ) );
   caption[0] = TEXT( '\0' );

   if( length > 0 )
   {
      int   copied = GetWindowText( dis->hwndItem, caption, length + 1 );
      if( copied < 0 )
      {
         copied = 0;
      }

      if( copied > length )
      {
         copied = length;
      }

      caption[copied] = TEXT( '\0' );
   }

   if( icon && !buttonIconSize( icon, iconSize, &iconWidth, &iconHeight ) )
   {
      icon = NULL;
   }

   /* Avoid pathological dimensions from a malformed Harbour size array. */
   if( icon && ( ( LONGLONG ) iconWidth > ( ( LONGLONG ) width * 4 ) || ( LONGLONG ) iconHeight > ( ( LONGLONG ) height * 4 ) ) )
   {
      iconWidth = GetSystemMetrics( SM_CXSMICON );
      iconHeight = GetSystemMetrics( SM_CYSMICON );
      if( iconWidth <= 0 || iconHeight <= 0 )
      {
         icon = NULL;
      }
   }

   /* Shared resource icons are owned by Windows, not by the control. */
   if( rightName && *rightName )
   {
      rightIcon = ( HICON ) LoadImageA( GetResources(), rightName, IMAGE_ICON, 0, 0, LR_SHARED );
   }
   if( rightIcon && GetIconInfo( rightIcon, &rightInfo ) )
   {
      HBITMAP sizeBitmap = rightInfo.hbmColor ? rightInfo.hbmColor : rightInfo.hbmMask;
      if( GetObject( sizeBitmap, sizeof( rightBitmap ), &rightBitmap ) )
      {
         rightWidth = rightBitmap.bmWidth;
         rightHeight = rightBitmap.bmHeight / ( rightInfo.hbmColor ? 1 : 2 );
      }
      if( rightInfo.hbmColor )
      {
         DeleteObject( rightInfo.hbmColor );
      }
      if( rightInfo.hbmMask )
      {
         DeleteObject( rightInfo.hbmMask );
      }
   }

   SetRect( &textRect, 12, 0, width - 12, height );

   if( vertical && !rightIcon )
   {
      DrawText( buffer, caption, -1, &textRect, textFlags | DT_WORDBREAK | DT_CALCRECT );
      textHeight = textRect.bottom - textRect.top;

      iconX = ( width - iconWidth ) / 2;
      iconY = ( iconHeight > 0 ) ? ( int ) BX_FMAX( 8.0f, ( height - iconHeight - 8 - textHeight ) / 2.0f ) : ( int ) BX_FMAX( 8.0f, ( height - textHeight ) / 2.0f );

      SetRect( &textRect, 12, iconY + iconHeight + ( icon ? 8 : 0 ), width - 12, height - 8 );
      textFlags |= DT_WORDBREAK;
   }
   else
   {
      iconX = 12;
      iconY = ( height - iconHeight ) / 2;
      textRect.left = icon ? ( iconX + iconWidth + 8 ) : 12;
      rightX = width - 12 - rightWidth;
      rightY = ( height - rightHeight ) / 2;
      if( rightIcon )
      {
         textRect.right = rightX - 8;
      }
      if( textRect.right < textRect.left )
      {
         textRect.right = textRect.left;
      }
      textFlags |= DT_SINGLELINE | DT_VCENTER;
   }

   OffsetRect( &textRect, shift, shift );

   if( icon )
   {
      if( disabled )
      {
         DrawState( buffer, NULL, NULL, ( LPARAM ) icon, 0, iconX, iconY, iconWidth, iconHeight, DST_ICON | DSS_DISABLED );
      }
      else
      {
         DrawIconEx( buffer, iconX + shift, iconY + shift, icon, iconWidth, iconHeight, 0, NULL, DI_NORMAL );
      }
   }

   if( rightIcon )
   {
      if( disabled )
      {
         DrawState( buffer, NULL, NULL, ( LPARAM ) rightIcon, 0, rightX, rightY, rightWidth, rightHeight, DST_ICON | DSS_DISABLED );
      }
      else
      {
         DrawIconEx( buffer, rightX + shift, rightY + shift, rightIcon, rightWidth, rightHeight, 0, NULL, DI_NORMAL );
      }
   }

   DrawText( buffer, caption, -1, &textRect, textFlags );

   success = BitBlt( dis->hDC, dis->rcItem.left, dis->rcItem.top, width, height, buffer, 0, 0, SRCCOPY );

cleanup:
   if( caption )
   {
      hb_xfree( caption );
   }

   if( graphics )
   {
      pGdipDeleteGraphics( graphics );
   }

   if( focus )
   {
      pGdipDeletePen( focus );
   }

   if( border )
   {
      pGdipDeletePen( border );
   }

   if( fill )
   {
      pGdipDeleteBrush( ( GpBrush * ) fill );
   }

   if( focusPath )
   {
      pGdipDeletePath( focusPath );
   }

   if( path )
   {
      pGdipDeletePath( path );
   }

   if( buffer && oldFont && oldFont != HGDI_ERROR )
   {
      SelectObject( buffer, oldFont );
   }

   if( buffer && oldBitmap && oldBitmap != HGDI_ERROR )
   {
      SelectObject( buffer, oldBitmap );
   }

   if( bitmap )
   {
      DeleteObject( bitmap );
   }

   if( buffer )
   {
      DeleteDC( buffer );
   }

   hb_retl( success );
}
