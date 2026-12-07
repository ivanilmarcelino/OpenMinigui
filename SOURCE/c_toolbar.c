/*
   MINIGUI - Harbour Win32 GUI library source code

   Copyright 2002-2010 Roberto Lopez <harbourminigui@gmail.com>
   http://harbourminigui.googlepages.com/

   This program is free software; you can redistribute it and/or modify it under
   the terms of the GNU General Public License as published by the Free Software
   Foundation; either version 2 of the License, or (at your option) any later
   version.

   This program is distributed in the hope that it will be useful, but WITHOUT
   ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS
   FOR A PARTICULAR PURPOSE. See the GNU General Public License for more details.

   You should have received a copy of the GNU General Public License along with
   this software; see the file COPYING. If not, write to the Free Software
   Foundation, Inc., 59 Temple Place, Suite 330, Boston, MA 02111-1307 USA (or
   visit the web site http://www.gnu.org/).

   As a special exception, you have permission for additional uses of the text
   contained in this release of Harbour Minigui.

   The exception is that, if you link the Harbour Minigui library with other
   files to produce an executable, this does not by itself cause the resulting
   executable to be covered by the GNU General Public License.
   Your use of that executable is in no way restricted on account of linking the
   Harbour-Minigui library code into it.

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

   TOOLBAREX and TOOLBUTTONEX controls source code
   (C)2005 Janusz Pora <januszpora@onet.eu>
*/

#define _WIN32_IE 0x0501
#undef _WIN32_WINNT
#define _WIN32_WINNT 0x0502

#include <mgdefs.h>

// Suppress warnings for older Win32 API functions replaced by secure versions
#if defined( _MSC_VER )
#pragma warning( disable : 4996 )
#endif
#include <commctrl.h>

// Maximum number of buttons processed in a single batch operation
#define NUM_TOOLBAR_BUTTONS   10

/*
 * External HMG Image Loader
 * Used to handle various image formats (BMP, JPG, PNG) and convert them 
 * to Win32 HBITMAPs compatible with toolbar image lists.
 */
extern HBITMAP    HMG_LoadPicture
                  (
                     const char  *FileName,
                     int         New_Width,
                     int         New_Height,
                     HWND        hWnd,
                     int         ScaleStretch,
                     int         Transparent,
                     long        BackgroundColor,
                     int         AdjustImage,
                     HB_BOOL     bAlphaFormat,
                     int         iAlpfaConstant
                  );

#ifdef UNICODE
LPWSTR            AnsiToWide( LPCSTR );
#endif
HINSTANCE         GetInstance( void );
HINSTANCE         GetResources( void );

void              RegisterResource( HANDLE hResource, LPCSTR szType );
void pascal       DelResource( HANDLE hResource );

/*--------------------------------------------------------------------*/
/*  Icon / Alpha support                                              */
/*--------------------------------------------------------------------*/

/* Check ICO before the Harbour toolbar code substitutes a dummy bitmap. */
HB_FUNC( TOOLBARISICON )
{
   HICON icon = NULL;
   if( hb_parclen( 1 ) > 0 )
   {
#ifndef UNICODE
      const char * name = hb_parc( 1 );
#else
      LPWSTR name = AnsiToWide( hb_parc( 1 ) );
#endif
      icon = ( HICON ) LoadImage( GetResources(), name, IMAGE_ICON, 0, 0, LR_DEFAULTCOLOR );
      if( !icon )
         icon = ( HICON ) LoadImage( NULL, name, IMAGE_ICON, 0, 0, LR_LOADFROMFILE | LR_DEFAULTCOLOR );
#ifdef UNICODE
      hb_xfree( name );
#endif
   }
   hb_retl( icon != NULL );
   if( icon ) DestroyIcon( icon );
}

/* Convert an HICON to an HBITMAP (used as fallback for TB_ADDBITMAP). */
static HBITMAP ToolBarIconToBitmap( HICON icon )
{
   ICONINFO info;
   BITMAP dimensions;
   HDC screen, memory;
   HBITMAP bitmap = NULL, previous;
   int width, height;

   if( !GetIconInfo( icon, &info ) )
      return NULL;

   if( GetObject( info.hbmColor ? info.hbmColor : info.hbmMask,
                  sizeof( dimensions ), &dimensions ) )
   {
      width  = dimensions.bmWidth;
      height = info.hbmColor ? dimensions.bmHeight : dimensions.bmHeight / 2;

      screen = GetDC( NULL );
      if( screen )
      {
         memory = CreateCompatibleDC( screen );
         if( memory )
         {
            bitmap = CreateCompatibleBitmap( screen, width, height );
            if( bitmap )
            {
               previous = ( HBITMAP ) SelectObject( memory, bitmap );
               PatBlt( memory, 0, 0, width, height, BLACKNESS );
               DrawIconEx( memory, 0, 0, icon, width, height, 0, NULL, DI_NORMAL );
               SelectObject( memory, previous );
            }
            DeleteDC( memory );
         }
         ReleaseDC( NULL, screen );
      }
   }

   if( info.hbmColor ) DeleteObject( info.hbmColor );
   if( info.hbmMask )  DeleteObject( info.hbmMask );

   return bitmap;
}

/* Try to load an icon first; fall back to the classic HMG bitmap loader. */
static HBITMAP ToolBarLoadPicture( const char * name, int width, int height,
                                  HWND hwnd, int scale, int transparent,
                                  long background, int adjust, HB_BOOL alpha,
                                  int alphaConstant )
{
   HBITMAP bitmap;
   HICON   icon;
#ifndef UNICODE
   const char * iconName = name;
#else
   LPWSTR iconName;
#endif

   if( !name || !*name )
      return NULL;

#ifdef UNICODE
   iconName = AnsiToWide( name );
#endif

   icon = ( HICON ) LoadImage( GetResources(), iconName, IMAGE_ICON,
                               width > 0 ? width : 0, height > 0 ? height : 0,
                               LR_DEFAULTCOLOR );
   if( !icon )
      icon = ( HICON ) LoadImage( NULL, iconName, IMAGE_ICON,
                                  width > 0 ? width : 0, height > 0 ? height : 0,
                                  LR_LOADFROMFILE | LR_DEFAULTCOLOR );
#ifdef UNICODE
   hb_xfree( iconName );
#endif

   if( !icon )
      return HMG_LoadPicture( name, width, height, hwnd, scale, transparent,
                              background, adjust, alpha, alphaConstant );

   bitmap = ToolBarIconToBitmap( icon );
   DestroyIcon( icon );
   return bitmap;
}

/* Property names for per-toolbar icon size and owned alpha imagelist. */
#define TOOLBAR_ALPHA_LIST   TEXT( "MiniGUI.ToolBarEx.AlphaList" )
#define TOOLBAR_ICON_WIDTH   TEXT( "MiniGUI.ToolBarEx.IconWidth" )
#define TOOLBAR_ICON_HEIGHT  TEXT( "MiniGUI.ToolBarEx.IconHeight" )

/* Runtime helper – still available for advanced use before any button is added. */
HB_FUNC( TOOLBAREX_SETICONSIZE )
{
   HWND hwnd   = hmg_par_raw_HWND( 1 );
   int  width  = hb_parni( 2 );
   int  height = hb_parni( 3 );

   if( IsWindow( hwnd ) && width > 0 && height > 0 &&
       SendMessage( hwnd, TB_BUTTONCOUNT, 0, 0 ) == 0 )
   {
      BOOL ok = SetProp( hwnd, TOOLBAR_ICON_WIDTH, ( HANDLE ) ( UINT_PTR ) width );
      if( ok && SetProp( hwnd, TOOLBAR_ICON_HEIGHT, ( HANDLE ) ( UINT_PTR ) height ) )
      {
         hb_retl( HB_TRUE );
         return;
      }
      RemoveProp( hwnd, TOOLBAR_ICON_WIDTH );
   }
   hb_retl( HB_FALSE );
}

static HICON ToolBarLoadIcon( const char * name, int width, int height )
{
   HICON icon;
#ifndef UNICODE
   const char * nativeName = name;
#else
   LPWSTR nativeName;
#endif

   if( !name || !*name )
      return NULL;

#ifdef UNICODE
   nativeName = AnsiToWide( name );
#endif

   icon = ( HICON ) LoadImage( GetResources(), nativeName, IMAGE_ICON,
                              width > 0 ? width : 0, height > 0 ? height : 0,
                              LR_DEFAULTCOLOR );
   if( !icon )
      icon = ( HICON ) LoadImage( NULL, nativeName, IMAGE_ICON,
                                  width > 0 ? width : 0, height > 0 ? height : 0,
                                  LR_LOADFROMFILE | LR_DEFAULTCOLOR );
#ifdef UNICODE
   hb_xfree( nativeName );
#endif
   return icon;
}

/* Subclass that destroys the owned alpha imagelist when the toolbar is destroyed. */
static LRESULT CALLBACK ToolBarAlphaSubclass( HWND hwnd, UINT msg, WPARAM wp, LPARAM lp,
                                               UINT_PTR id, DWORD_PTR data )
{
   if( msg == WM_NCDESTROY )
   {
      HIMAGELIST owned = ( HIMAGELIST ) RemoveProp( hwnd, TOOLBAR_ALPHA_LIST );
      LRESULT result;

      RemoveWindowSubclass( hwnd, ToolBarAlphaSubclass, id );
      result = DefSubclassProc( hwnd, msg, wp, lp );

      if( owned )
         ImageList_Destroy( owned );

      RemoveProp( hwnd, TOOLBAR_ICON_WIDTH );
      RemoveProp( hwnd, TOOLBAR_ICON_HEIGHT );

      return result;
   }

   HB_SYMBOL_UNUSED( data );
   return DefSubclassProc( hwnd, msg, wp, lp );
}

/* Add an icon to an owned 32-bit imagelist (creates the list on first use). */
static int ToolBarAddAlphaIcon( HWND hwnd, HICON icon, int width, int height )
{
   HIMAGELIST list = ( HIMAGELIST ) GetProp( hwnd, TOOLBAR_ALPHA_LIST );
   HIMAGELIST old  = ( HIMAGELIST ) SendMessage( hwnd, TB_GETIMAGELIST, 0, 0 );

   if( list && list != old )
      return -1;   /* application replaced the list */

   if( !list )
   {
      int i, count = old ? ImageList_GetImageCount( old ) : 0;

      if( old )
         ImageList_GetIconSize( old, &width, &height );

      if( width <= 0 || height <= 0 )
         return -1;

      list = ImageList_Create( width, height, ILC_COLOR32 | ILC_MASK, count + 1, 8 );
      if( !list )
         return -1;

      for( i = 0; i < count; ++i )
      {
         HICON previous = ImageList_GetIcon( old, i, ILD_TRANSPARENT );
         if( !previous || ImageList_AddIcon( list, previous ) < 0 )
         {
            if( previous ) DestroyIcon( previous );
            ImageList_Destroy( list );
            return -1;
         }
         DestroyIcon( previous );
      }

      if( !SetWindowSubclass( hwnd, ToolBarAlphaSubclass, 1, 0 ) )
      {
         ImageList_Destroy( list );
         return -1;
      }

      if( !SetProp( hwnd, TOOLBAR_ALPHA_LIST, ( HANDLE ) list ) )
      {
         RemoveWindowSubclass( hwnd, ToolBarAlphaSubclass, 1 );
         ImageList_Destroy( list );
         return -1;
      }

      SendMessage( hwnd, TB_SETIMAGELIST, 0, ( LPARAM ) list );
   }

   return ImageList_AddIcon( list, icon );
}

/*--------------------------------------------------------------------*/
/*  Static state for toolbar customization                            */
/*--------------------------------------------------------------------*/
static LPTBBUTTON lpSaveButtons;
static int        nResetCount, buttonCount;
static int        isInSizeMsg = 0;

/*--------------------------------------------------------------------*/
/*  INITTOOLBAR                                                       */
/*--------------------------------------------------------------------*/
HB_FUNC( INITTOOLBAR )
{
   HWND  hwndTB;
   DWORD Style   = WS_CHILD | WS_VISIBLE | WS_CLIPCHILDREN | WS_CLIPSIBLINGS | TBSTYLE_TOOLTIPS;
   DWORD ExStyle = 0;
   DWORD TbExStyle = TBSTYLE_EX_DRAWDDARROWS;

   if( hb_parl( 14 ) )
      ExStyle |= WS_EX_CLIENTEDGE;

   if( hb_parl( 10 ) )
      Style |= TBSTYLE_FLAT;

   if( hb_parl( 11 ) )
      Style |= CCS_BOTTOM;

   if( hb_parl( 12 ) )
      Style |= TBSTYLE_LIST;

   if( hb_parl( 13 ) )
      Style |= CCS_NOPARENTALIGN | CCS_NODIVIDER | CCS_NORESIZE;

   if( hb_parl( 15 ) )
      Style |= TBSTYLE_WRAPABLE;

   if( hb_parl( 16 ) )
      Style |= CCS_ADJUSTABLE;

   hwndTB = CreateWindowEx( ExStyle, TOOLBARCLASSNAME, NULL, Style,
                            0, 0, 0, 0,
                            hmg_par_raw_HWND( 1 ), hmg_par_raw_HMENU( 3 ),
                            GetInstance(), NULL );

   if( hb_parni( 6 ) && hb_parni( 7 ) )
   {
      SendMessage( hwndTB, TB_SETBUTTONSIZE, hb_parni( 6 ), hb_parni( 7 ) );
      SendMessage( hwndTB, TB_SETBITMAPSIZE, 0,
                   ( LPARAM ) MAKELONG( hb_parni( 6 ), hb_parni( 7 ) ) );
   }

   SendMessage( hwndTB, TB_SETEXTENDEDSTYLE, 0, ( LPARAM ) TbExStyle );

   hmg_ret_raw_HWND( hwndTB );
}

/*--------------------------------------------------------------------*/
/*  INITTOOLBUTTON                                                    */
/*--------------------------------------------------------------------*/
HB_FUNC( INITTOOLBUTTON )
{
   HWND        hwndTB = hmg_par_raw_HWND( 1 );
   HBITMAP     himage = NULL;
   TBADDBITMAP tbab;
   TBBUTTON    tbb[ NUM_TOOLBAR_BUTTONS ];
   int         nBtn = 0, nPoz;
   int         Style = TBSTYLE_BUTTON;
#ifndef UNICODE
   LPCSTR      lpText;
#else
   LPWSTR      lpText;
#endif

   memset( tbb, 0, sizeof( tbb ) );

   if( hb_parclen( 8 ) > 0 )
   {
      DWORD tSize = ( DWORD ) SendMessage( hwndTB, TB_GETPADDING, 0, 0 );
      int   px = LOWORD( tSize ), py = HIWORD( tSize );
      int   ix = hb_parl( 16 ) ? hb_parni( 6 ) - px : -1;
      int   iy = hb_parl( 16 ) ? hb_parni( 7 ) - py : -1;

      himage = ( HBITMAP ) ToolBarLoadPicture( hb_parc( 8 ), ix, iy, hwndTB,
                                               1, hb_parl( 9 ) ? 0 : 1, -1,
                                               hb_parl( 16 ) ? 1 : 0, HB_FALSE, 255 );
   }

   if( hb_parl( 11 ) )
      Style |= TBSTYLE_AUTOSIZE;

   tbab.hInst = NULL;
   tbab.nID   = ( UINT_PTR ) himage;

   nPoz = ( int ) SendMessage( hwndTB, TB_ADDBITMAP, 1, ( LPARAM ) &tbab );

   if( hb_parclen( 2 ) > 0 )
   {
#ifndef UNICODE
      lpText = hb_parc( 2 );
#else
      lpText = AnsiToWide( ( char * ) hb_parc( 2 ) );
#endif
      tbb[ nBtn ].iString = ( int ) SendMessage( hwndTB, TB_ADDSTRING, 0, ( LPARAM ) lpText );
#ifdef UNICODE
      hb_xfree( lpText );
#endif
   }

   if( hb_parl( 12 ) ) Style |= BTNS_CHECK;
   if( hb_parl( 13 ) ) Style |= BTNS_GROUP;
   if( hb_parl( 14 ) ) Style |= BTNS_DROPDOWN;
   if( hb_parl( 15 ) ) Style |= BTNS_WHOLEDROPDOWN;

   tbb[ nBtn ].iBitmap   = nPoz;
   tbb[ nBtn ].idCommand = hb_parni( 3 );
   tbb[ nBtn ].fsState   = TBSTATE_ENABLED;
   tbb[ nBtn ].fsStyle   = ( BYTE ) Style;
   nBtn++;

   if( hb_parl( 10 ) )
   {
      tbb[ nBtn ].fsState = 0;
      tbb[ nBtn ].fsStyle = TBSTYLE_SEP;
      nBtn++;
   }

   SendMessage( hwndTB, TB_BUTTONSTRUCTSIZE, sizeof( TBBUTTON ), 0 );
   SendMessage( hwndTB, TB_ADDBUTTONS, nBtn, ( LPARAM ) tbb );
   SendMessage( hwndTB, TB_AUTOSIZE, 0, 0 );

   hmg_ret_raw_HANDLE( himage );
}

/*--------------------------------------------------------------------*/
/*  WidestBtn – measure text with the system icon-title font          */
/*--------------------------------------------------------------------*/
LONG WidestBtn( LPCTSTR pszStr, HWND hwnd )
{
   SIZE     sz;
   LOGFONT  lf;
   HFONT    hFont;
   HDC      hdc;
#ifndef UNICODE
   LPCSTR   lpString = pszStr;
#else
   LPCWSTR  lpString = AnsiToWide( ( char * ) pszStr );
#endif

   SystemParametersInfo( SPI_GETICONTITLELOGFONT, sizeof( LOGFONT ), &lf, 0 );
   hdc   = GetDC( hwnd );
   hFont = CreateFontIndirect( &lf );
   SelectObject( hdc, hFont );
   GetTextExtentPoint32( hdc, lpString, ( int ) lstrlen( lpString ), &sz );
   ReleaseDC( hwnd, hdc );
   DeleteObject( hFont );
#ifdef UNICODE
   hb_xfree( ( TCHAR * ) lpString );
#endif
   return MAKELONG( sz.cx, sz.cy );
}

/*--------------------------------------------------------------------*/
/*  INITTOOLBAREX                                                     */
/*  Now accepts optional ICONSIZE (params 18 = width, 19 = height)    */
/*--------------------------------------------------------------------*/
HB_FUNC( INITTOOLBAREX )
{
   HWND                 hwndTB;
   DWORD                Style     = WS_CHILD | WS_VISIBLE | WS_CLIPCHILDREN | WS_CLIPSIBLINGS | TBSTYLE_TOOLTIPS;
   DWORD                ExStyle   = 0;
   DWORD                TbExStyle = TBSTYLE_EX_DRAWDDARROWS;
   INITCOMMONCONTROLSEX icex;

   icex.dwSize = sizeof( INITCOMMONCONTROLSEX );
   icex.dwICC  = ICC_BAR_CLASSES;
   InitCommonControlsEx( &icex );

   if( hb_parl( 14 ) )
      ExStyle |= WS_EX_CLIENTEDGE;
   else
      TbExStyle |= TBSTYLE_EX_HIDECLIPPEDBUTTONS;

   if( hb_parl( 10 ) ) Style |= TBSTYLE_FLAT;
   if( hb_parl( 11 ) ) Style |= CCS_BOTTOM;
   if( hb_parl( 12 ) ) Style |= TBSTYLE_LIST;
   if( hb_parl( 13 ) ) Style |= CCS_NOPARENTALIGN | CCS_NODIVIDER | CCS_NORESIZE;
   if( hb_parl( 15 ) ) TbExStyle |= TBSTYLE_EX_MIXEDBUTTONS;
   if( hb_parl( 16 ) ) Style |= TBSTYLE_WRAPABLE;
   if( hb_parl( 17 ) ) Style |= CCS_ADJUSTABLE;

   hwndTB = CreateWindowEx( ExStyle, TOOLBARCLASSNAME, NULL, Style,
                            0, 0, 0, 0,
                            hmg_par_raw_HWND( 1 ), hmg_par_raw_HMENU( 3 ),
                            GetInstance(), NULL );

   if( hb_parni( 6 ) && hb_parni( 7 ) )
   {
      DWORD nPadd = ( DWORD ) SendMessage( hwndTB, TB_GETPADDING, 0, 0 );

      SendMessage( hwndTB, TB_SETBUTTONSIZE, hb_parni( 6 ), hb_parni( 7 ) );
      SendMessage( hwndTB, TB_SETBITMAPSIZE, 0,
                   ( LPARAM ) MAKELONG( hb_parni( 6 ) - LOWORD( nPadd ),
                                        hb_parni( 7 ) - HIWORD( nPadd ) ) );
   }

   SendMessage( hwndTB, TB_SETBUTTONWIDTH, 0,
                ( LPARAM ) MAKELONG( hb_parni( 6 ), hb_parni( 6 ) ) );
   SendMessage( hwndTB, TB_SETEXTENDEDSTYLE, 0, ( LPARAM ) TbExStyle );

   /* ICONSIZE supplied at DEFINE time (params 18 & 19) */
   if( hb_parni( 18 ) > 0 && hb_parni( 19 ) > 0 )
   {
      SetProp( hwndTB, TOOLBAR_ICON_WIDTH,  ( HANDLE ) ( UINT_PTR ) hb_parni( 18 ) );
      SetProp( hwndTB, TOOLBAR_ICON_HEIGHT, ( HANDLE ) ( UINT_PTR ) hb_parni( 19 ) );
   }

   hmg_ret_raw_HWND( hwndTB );
}

/*--------------------------------------------------------------------*/
/*  INITTOOLBUTTONEX                                                  */
/*--------------------------------------------------------------------*/
HB_FUNC( INITTOOLBUTTONEX )
{
   HWND           hwndTB = hmg_par_raw_HWND( 1 );
   HBITMAP        himage = NULL;
   HICON          alphaIcon = NULL;
   BITMAP         bm = { 0 };
   TBADDBITMAP    tbab;
   TBBUTTON       tbb[ NUM_TOOLBAR_BUTTONS ];
   TBBUTTON       lpBtn;
   DWORD          tSize, TbStyle;
   int            nBtn = 0, nPoz, xBtn, Style = TBSTYLE_BUTTON;
   int            ix = 0, iy = 0, px, py, tmax = 0, i;
   int            iconWidth, iconHeight;
   TCHAR          cBuff[ 255 ] = { 0 };
#ifndef UNICODE
   LPCSTR         lpText;
#else
   LPWSTR         lpText;
#endif

   memset( tbb, 0, sizeof( tbb ) );

   TbStyle = ( DWORD ) SendMessage( hwndTB, TB_GETSTYLE, 0, 0 );
   xBtn    = ( int ) SendMessage( hwndTB, TB_BUTTONCOUNT, 0, 0 );

   if( hb_parclen( 2 ) > 0 )
   {
#ifndef UNICODE
      lpText = hb_parc( 2 );
#else
      lpText = AnsiToWide( ( char * ) hb_parc( 2 ) );
#endif
      tbb[ nBtn ].iString = ( int ) SendMessage( hwndTB, TB_ADDSTRING, 0, ( LPARAM ) lpText );
      Style |= BTNS_SHOWTEXT;
#ifdef UNICODE
      hb_xfree( lpText );
#endif
      tSize = WidestBtn( ( LPCTSTR ) hb_parc( 2 ), hwndTB );
      tmax  = HIWORD( tSize );

      for( i = 0; i < xBtn; i++ )
      {
         SendMessage( hwndTB, TB_GETBUTTON, i, ( LPARAM ) &lpBtn );
         SendMessage( hwndTB, TB_GETBUTTONTEXT, lpBtn.idCommand, ( LPARAM ) cBuff );
         tSize = WidestBtn( cBuff, hwndTB );
         if( tmax < HIWORD( tSize ) )
            tmax = HIWORD( tSize );
      }
   }

   tSize = ( DWORD ) SendMessage( hwndTB, TB_GETPADDING, 0, 0 );
   px = LOWORD( tSize );
   py = HIWORD( tSize );

   if( hb_parl( 16 ) )
   {
      ix = hb_parni( 6 ) - px;
      iy = hb_parni( 7 ) - py;
   }

   if( HB_ISCHAR( 8 ) )
   {
      iconWidth  = ( int ) ( UINT_PTR ) GetProp( hwndTB, TOOLBAR_ICON_WIDTH );
      iconHeight = ( int ) ( UINT_PTR ) GetProp( hwndTB, TOOLBAR_ICON_HEIGHT );

      if( iconWidth <= 0 || iconHeight <= 0 )
      {
         iconWidth  = hb_parl( 16 ) ? ix : 0;
         iconHeight = hb_parl( 16 ) ? iy : 0;
      }

      if( hb_parni( 17 ) < 0 )
         alphaIcon = ToolBarLoadIcon( hb_parc( 8 ), iconWidth, iconHeight );

      himage = alphaIcon ? ToolBarIconToBitmap( alphaIcon ) :
               ( HBITMAP ) ToolBarLoadPicture( hb_parc( 8 ),
                                               hb_parl( 16 ) ? ix : -1,
                                               hb_parl( 16 ) ? iy : -1,
                                               hwndTB, 1, hb_parl( 9 ) ? 0 : 1, -1,
                                               hb_parl( 16 ) ? 1 : 0, HB_FALSE, 255 );
   }

   if( himage != NULL && GetObject( himage, sizeof( BITMAP ), &bm ) != 0 )
   {
      ix = bm.bmWidth;
      iy = bm.bmHeight;

      if( TbStyle & TBSTYLE_LIST )
         tmax = 0;

      if( ( ix + px ) > hb_parni( 6 ) )
         ix = hb_parni( 6 ) - px;
      else
         px = hb_parni( 6 ) - ix;

      if( ( iy + tmax + py ) > hb_parni( 7 ) )
         iy = hb_parni( 7 ) - tmax - py;
      else
         py = hb_parni( 7 ) - tmax - iy;

      if( !( Style & BTNS_SHOWTEXT ) )
      {
         SendMessage( hwndTB, TB_SETPADDING, 0, MAKELPARAM( px, py ) );
      }

      SendMessage( hwndTB, TB_SETBITMAPSIZE, 0, ( LPARAM ) MAKELONG( ix, iy ) );
   }

   if( hb_parl( 11 ) )
      Style |= TBSTYLE_AUTOSIZE;

   /* System image-list path */
   if( hb_parni( 17 ) > -1 )
   {
      if( xBtn == 0 )
      {
         if( hb_parni( 18 ) > IDB_HIST_LARGE_COLOR )
         {
            SendMessage( hwndTB, TB_SETIMAGELIST, 0, ( LPARAM ) hmg_par_raw_HIMAGELIST( 18 ) );
            if( hb_parni( 19 ) )
               SendMessage( hwndTB, TB_SETHOTIMAGELIST, 0, ( LPARAM ) hmg_par_raw_HIMAGELIST( 19 ) );
            tbab.nID = hb_parni( 18 );
         }
         else
         {
            tbab.hInst = HINST_COMMCTRL;
            tbab.nID   = hb_parni( 18 );
            SendMessage( hwndTB, TB_ADDBITMAP, 1, ( LPARAM ) &tbab );
         }
      }
      nPoz = hb_parni( 17 );
   }
   else
   {
      /* Prefer alpha imagelist when we have a real icon */
      nPoz = ( alphaIcon && himage ) ?
             ToolBarAddAlphaIcon( hwndTB, alphaIcon, bm.bmWidth, bm.bmHeight ) : -1;

      if( nPoz < 0 )
      {
         tbab.hInst = NULL;
         tbab.nID   = ( UINT_PTR ) himage;
         nPoz = ( int ) SendMessage( hwndTB, TB_ADDBITMAP, 1, ( LPARAM ) &tbab );
      }
   }

   if( alphaIcon )
      DestroyIcon( alphaIcon );

   if( hb_parl( 12 ) ) Style |= BTNS_CHECK;
   if( hb_parl( 13 ) ) Style |= BTNS_GROUP;
   if( hb_parl( 14 ) ) Style |= BTNS_DROPDOWN;
   if( hb_parl( 15 ) ) Style |= BTNS_WHOLEDROPDOWN;

   SendMessage( hwndTB, TB_AUTOSIZE, 0, 0 );

   tbb[ nBtn ].iBitmap   = nPoz;
   tbb[ nBtn ].idCommand = hb_parni( 3 );
   tbb[ nBtn ].fsState   = TBSTATE_ENABLED;
   tbb[ nBtn ].fsStyle   = ( BYTE ) Style;
   nBtn++;

   if( hb_parl( 10 ) )
   {
      tbb[ nBtn ].fsState = 0;
      tbb[ nBtn ].fsStyle = TBSTYLE_SEP;
      nBtn++;
   }

   SendMessage( hwndTB, TB_BUTTONSTRUCTSIZE, sizeof( TBBUTTON ), 0 );
   SendMessage( hwndTB, TB_ADDBUTTONS, nBtn, ( LPARAM ) tbb );

   hmg_ret_raw_HANDLE( himage );
}

/*
 * Get the DPI associated with a window.
 *
 * Uses GetDpiForWindow() when available.
 * Falls back to GetDeviceCaps() for older Windows versions.
 *
 * Parameters:
 *   hwnd - Window handle.
 *
 * Returns:
 *   Window DPI, or 96 if DPI detection fails.
 */
static UINT GetWindowDPI( HWND hwnd )
{
   typedef UINT ( WINAPI * PFN_GETDPIFORWINDOW )( HWND );

   static PFN_GETDPIFORWINDOW pGetDpiForWindow = NULL;
   static BOOL bInitialized = FALSE;

   UINT nDpi = 96;

   if( !bInitialized )
   {
      HMODULE hUser32 = GetModuleHandle( TEXT( "User32.dll" ) );

      if( hUser32 )
         pGetDpiForWindow = ( PFN_GETDPIFORWINDOW )
                            wapi_GetProcAddress( hUser32, "GetDpiForWindow" );

      bInitialized = TRUE;
   }

   if( pGetDpiForWindow )
      nDpi = pGetDpiForWindow( hwnd );

   if( nDpi == 0 )
   {
      HDC hDC = GetDC( hwnd );

      if( hDC )
      {
         nDpi = ( UINT ) GetDeviceCaps( hDC, LOGPIXELSX );
         ReleaseDC( hwnd, hDC );
      }
   }

   return nDpi ? nDpi : 96;
}

/*--------------------------------------------------------------------*/
/*  GETSIZETOOLBAR                                                    */
/*--------------------------------------------------------------------*/
HB_FUNC( GETSIZETOOLBAR )
{
   SIZE           lpSize;
   TBBUTTON       lpBtn;
   HWND           hwndTB = hmg_par_raw_HWND( 1 );
   int            i, nBtn;
   UINT           nDpi;
   int            nArrowWidth;

   if( !IsWindow( hwndTB ) )
   {
      hb_retnl( 0 );
      return;
   }

   SendMessage( hwndTB, TB_GETMAXSIZE, 0, ( LPARAM ) &lpSize );

   nBtn = ( int ) SendMessage( hwndTB, TB_BUTTONCOUNT, 0, 0 );

   nDpi = GetWindowDPI( hwndTB );

   /* Scale the default 16-pixel dropdown arrow width. */
   nArrowWidth = MulDiv( 16, nDpi, 96 );

   for( i = 0; i < nBtn; i++ )
   {
      if( SendMessage( hwndTB, TB_GETBUTTON, i,
                       ( LPARAM ) &lpBtn ) &&
          ( lpBtn.fsStyle & BTNS_DROPDOWN ) )
      {
         lpSize.cx += nArrowWidth;
      }
   }

   hb_retnl( MAKELONG( lpSize.cy, lpSize.cx ) );
}

/*--------------------------------------------------------------------*/
/*  MAXTEXTBTNTOOLBAR                                                 */
/*--------------------------------------------------------------------*/
HB_FUNC( MAXTEXTBTNTOOLBAR )
{
   TCHAR cString[ 255 ] = { 0 };
   HWND  hwndTB = hmg_par_raw_HWND( 1 );
   int   i, nBtn = ( int ) SendMessage( hwndTB, TB_BUTTONCOUNT, 0, 0 );
   int   tmax = 0, ty = 0;
   DWORD tSize, Style;

   for( i = 0; i < nBtn; i++ )
   {
      TBBUTTON lpBtn;
      SendMessage( hwndTB, TB_GETBUTTON, i, ( LPARAM ) &lpBtn );
      SendMessage( hwndTB, TB_GETBUTTONTEXT, lpBtn.idCommand, ( LPARAM ) cString );
      tSize = WidestBtn( cString, hwndTB );
      ty = HIWORD( tSize );
      if( tmax < ( int ) LOWORD( tSize ) )
         tmax = LOWORD( tSize );
   }

   if( tmax == 0 )
   {
      SendMessage( hwndTB, TB_SETBUTTONSIZE, hb_parni( 2 ), hb_parni( 3 ) );
      SendMessage( hwndTB, TB_SETBITMAPSIZE, 0,
                   ( LPARAM ) MAKELONG( hb_parni( 2 ), hb_parni( 3 ) ) );
   }
   else
   {
      Style = ( DWORD ) SendMessage( hwndTB, TB_GETSTYLE, 0, 0 );
      if( Style & TBSTYLE_LIST )
      {
         SendMessage( hwndTB, TB_SETBUTTONSIZE, hb_parni( 2 ), hb_parni( 3 ) + 2 );
         SendMessage( hwndTB, TB_SETBITMAPSIZE, 0,
                      ( LPARAM ) MAKELONG( hb_parni( 3 ), hb_parni( 3 ) ) );
      }
      else
      {
         SendMessage( hwndTB, TB_SETBUTTONSIZE, hb_parni( 2 ), hb_parni( 3 ) - ty + 2 );
         SendMessage( hwndTB, TB_SETBITMAPSIZE, 0,
                      ( LPARAM ) MAKELONG( hb_parni( 3 ) - ty, hb_parni( 3 ) - ty ) );
      }
      SendMessage( hwndTB, TB_SETBUTTONWIDTH, 0,
                   ( LPARAM ) MAKELONG( hb_parni( 2 ), hb_parni( 2 ) + 2 ) );
   }

   SendMessage( hwndTB, TB_AUTOSIZE, 0, 0 );
}

/*--------------------------------------------------------------------*/
/*  Simple button state helpers                                       */
/*--------------------------------------------------------------------*/
HB_FUNC( ISBUTTONBARCHECKED )
{
   TBBUTTON lpBtn;
   SendMessage( hmg_par_raw_HWND( 1 ), TB_GETBUTTON, ( WPARAM ) hb_parni( 2 ), ( LPARAM ) &lpBtn );
   hb_retl( ( int ) SendMessage( hmg_par_raw_HWND( 1 ), TB_ISBUTTONCHECKED, lpBtn.idCommand, 0 ) );
}

HB_FUNC( CHECKBUTTONBAR )
{
   TBBUTTON lpBtn;
   SendMessage( hmg_par_raw_HWND( 1 ), TB_GETBUTTON, ( WPARAM ) hb_parni( 2 ), ( LPARAM ) &lpBtn );
   SendMessage( hmg_par_raw_HWND( 1 ), TB_CHECKBUTTON, lpBtn.idCommand, hb_parl( 3 ) );
}

HB_FUNC( ISBUTTONENABLED )
{
   TBBUTTON lpBtn;
   SendMessage( hmg_par_raw_HWND( 1 ), TB_GETBUTTON, ( WPARAM ) hb_parni( 2 ), ( LPARAM ) &lpBtn );
   hb_retl( ( int ) SendMessage( hmg_par_raw_HWND( 1 ), TB_ISBUTTONENABLED, lpBtn.idCommand, 0 ) );
}

HB_FUNC( GETBUTTONBARRECT )
{
   RECT rc;
   SendMessage( hmg_par_raw_HWND( 1 ), TB_GETITEMRECT, ( WPARAM ) hb_parni( 2 ), ( LPARAM ) &rc );
   hmg_ret_LONG( MAKELONG( rc.left, rc.bottom ) );
}

HB_FUNC( GETBUTTONPOS )
{
   hmg_ret_NINT( ( ( NMTOOLBAR FAR * ) HB_PARNL( 1 ) )->iItem );
}

/*--------------------------------------------------------------------*/
/*  Image replacement helpers (improved for alpha icons)              */
/*--------------------------------------------------------------------*/
HB_FUNC( SETTOOLBUTTONBITMAP )
{
   HWND     hwndTB     = hmg_par_raw_HWND( 1 );
   HBITMAP  hBitmapOld = hmg_par_raw_HBITMAP( 2 );
   int      iImageIdx  = hb_parl( 4 ) ? I_IMAGECALLBACK : I_IMAGENONE;
   int      nButtonID  = hmg_par_INT( 5 );
   HBITMAP  hBitmapNew;
   HICON    icon;
   HIMAGELIST owned;

   icon  = ToolBarLoadIcon( hb_parc( 3 ),
                            ( int ) ( UINT_PTR ) GetProp( hwndTB, TOOLBAR_ICON_WIDTH ),
                            ( int ) ( UINT_PTR ) GetProp( hwndTB, TOOLBAR_ICON_HEIGHT ) );
   owned = ( HIMAGELIST ) GetProp( hwndTB, TOOLBAR_ALPHA_LIST );

   hBitmapNew = ( HBITMAP ) ToolBarLoadPicture( hb_parc( 3 ), -1, -1, hwndTB,
                                                1, 1, -1, 0, HB_FALSE, 255 );

   if( icon || owned )
   {
      int index = iImageIdx;
      TBBUTTONINFO info;
      BITMAP dimensions = { 0 };

      if( hBitmapNew )
         GetObject( hBitmapNew, sizeof( dimensions ), &dimensions );

      if( icon )
         index = ToolBarAddAlphaIcon( hwndTB, icon, dimensions.bmWidth, dimensions.bmHeight );
      else if( owned && hBitmapNew &&
               owned == ( HIMAGELIST ) SendMessage( hwndTB, TB_GETIMAGELIST, 0, 0 ) )
         index = ImageList_AddMasked( owned, hBitmapNew, CLR_DEFAULT );

      if( icon )
         DestroyIcon( icon );

      memset( &info, 0, sizeof( info ) );
      info.cbSize = sizeof( info );
      info.dwMask = TBIF_IMAGE;
      info.iImage = index < 0 ? iImageIdx : index;
      SendMessage( hwndTB, TB_SETBUTTONINFO, ( WPARAM ) nButtonID, ( LPARAM ) &info );

      if( hBitmapNew )
         RegisterResource( hBitmapNew, "BMP" );

      hmg_ret_raw_HWND( hBitmapNew );
      return;
   }

   /* Classic path */
   if( ( hBitmapOld != NULL ) && ( hBitmapNew != NULL ) )
   {
      TBREPLACEBITMAP tbrb;
      tbrb.hInstOld = NULL;
      tbrb.nIDOld   = ( UINT_PTR ) hBitmapOld;
      tbrb.hInstNew = NULL;
      tbrb.nIDNew   = ( UINT_PTR ) hBitmapNew;
      tbrb.nButtons = 1;
      SendMessage( hwndTB, TB_REPLACEBITMAP, 0, ( LPARAM ) &tbrb );
   }
   else if( hBitmapNew != NULL )
   {
      TBADDBITMAP tbab;
      int iBitMapIndex;
      TBBUTTONINFO tbinfo = { 0 };

      tbab.hInst = NULL;
      tbab.nID   = ( UINT_PTR ) hBitmapNew;
      iBitMapIndex = ( int ) SendMessage( hwndTB, TB_ADDBITMAP, 1, ( LPARAM ) &tbab );

      tbinfo.cbSize = sizeof( TBBUTTONINFO );
      tbinfo.dwMask = TBIF_IMAGE;
      SendMessage( hwndTB, TB_GETBUTTONINFO, ( WPARAM ) nButtonID, ( LPARAM ) &tbinfo );

      tbinfo.iImage = iBitMapIndex;
      SendMessage( hwndTB, TB_SETBUTTONINFO, ( WPARAM ) nButtonID, ( LPARAM ) &tbinfo );
   }

   RegisterResource( hBitmapNew, "BMP" );
   hmg_ret_raw_HWND( hBitmapNew );
}

/*
 * FUNCTION: SETBUTTONTIP
 *
 * Sets the tooltip text for a toolbar button.
 *
 * Parameters:
 *   lParam: The LPARAM value containing the tooltip information.
 *   Text: The tooltip text.
 *
 * Returns:
 *   None.
 */
HB_FUNC( SETBUTTONTIP )
{
#ifndef UNICODE
   LPSTR          lpText = ( LPSTR ) hb_parc( 2 );
#else
   LPWSTR         lpText = AnsiToWide( ( char * ) hb_parc( 2 ) );
#endif
   LPTOOLTIPTEXT  lpttt;

   lpttt = ( LPTOOLTIPTEXT ) HB_PARNL( 1 );
   lpttt->hinst = GetModuleHandle( NULL );
   lpttt->lpszText = lpText;
}

/*
 * FUNCTION: SETTOOLBUTTONCAPTION
 *
 * Sets the caption for a toolbar button.
 *
 * Parameters:
 *   hwndTB: The handle to the toolbar window.
 *   Button index: The index of the button.
 *   Text: The caption text.
 *
 * Returns:
 *   None.
 */
HB_FUNC( SETTOOLBUTTONCAPTION )
{
#ifndef UNICODE
   LPSTR          lpText = ( LPSTR ) hb_parc( 3 );
#else
   LPWSTR         lpText = AnsiToWide( ( char * ) hb_parc( 3 ) );
#endif
   TBBUTTONINFO   tbinfo;

   tbinfo.cbSize = sizeof( tbinfo );
   tbinfo.dwMask = TBIF_TEXT;
   tbinfo.pszText = lpText;

   SendMessage( hmg_par_raw_HWND( 1 ), TB_SETBUTTONINFO, ( WPARAM ) hb_parni( 2 ), ( LPARAM ) & tbinfo );

#ifdef UNICODE
   hb_xfree( lpText );
#endif
}

/*
 * FUNCTION: SETTOOLBUTTONIMAGE
 *
 * Sets the image for a toolbar button.
 *
 * Parameters:
 *   hwndTB: The handle to the toolbar window.
 *   Button index: The index of the button.
 *   Image index: The index of the image.
 *
 * Returns:
 *   None.
 */
HB_FUNC( SETTOOLBUTTONIMAGE )
{
   TBBUTTONINFO   tbinfo;

   tbinfo.cbSize = sizeof( tbinfo );
   tbinfo.dwMask = TBIF_IMAGE;
   SendMessage( hmg_par_raw_HWND( 1 ), TB_GETBUTTONINFO, ( WPARAM ) hb_parni( 2 ), ( LPARAM ) & tbinfo );

   tbinfo.iImage = hb_parni( 3 );
   SendMessage( hmg_par_raw_HWND( 1 ), TB_SETBUTTONINFO, ( WPARAM ) hb_parni( 2 ), ( LPARAM ) & tbinfo );
}

/*
 * FUNCTION: REPLACETOOLBUTTONIMAGE
 *
 * Replaces the image of a toolbar button.
 *
 * Parameters:
 *   hwndTB: The handle to the toolbar window.
 *   Old bitmap handle: The handle to the old bitmap.
 *   Image file: The file name of the new image.
 *   Use callback: TRUE to use a callback for the image.
 *   Button index: The index of the button.
 *
 * Returns:
 *   The handle to the new bitmap.
 */
HB_FUNC( REPLACETOOLBUTTONIMAGE )
{
   HWND     hwndTB = hmg_par_raw_HWND( 1 );
   HBITMAP  hBitmapOld = hmg_par_raw_HBITMAP( 2 );
   int      iImageIdx = hb_parl( 4 ) ? I_IMAGECALLBACK : I_IMAGENONE;
   int      nButtonID = hmg_par_INT( 5 );
   HBITMAP  hBitmapNew;
   HICON    icon = ToolBarLoadIcon( hb_parc( 3 ),
                           ( int ) ( UINT_PTR ) GetProp( hwndTB, TOOLBAR_ICON_WIDTH ),
                           ( int ) ( UINT_PTR ) GetProp( hwndTB, TOOLBAR_ICON_HEIGHT ) );
   HIMAGELIST owned = ( HIMAGELIST ) GetProp( hwndTB, TOOLBAR_ALPHA_LIST );

   hBitmapNew = ( HBITMAP ) ToolBarLoadPicture( hb_parc( 3 ), -1, -1, hwndTB, 1, 1, -1, 0, HB_FALSE, 255 );

   if( icon || owned )
   {
      int index = iImageIdx;
      TBBUTTONINFO info;
      BITMAP dimensions;
      memset( &dimensions, 0, sizeof( dimensions ) );
      if( hBitmapNew ) GetObject( hBitmapNew, sizeof( dimensions ), &dimensions );
      if( icon )
         index = ToolBarAddAlphaIcon( hwndTB, icon, dimensions.bmWidth, dimensions.bmHeight );
      else if( owned && hBitmapNew && owned == ( HIMAGELIST ) SendMessage( hwndTB, TB_GETIMAGELIST, 0, 0 ) )
         index = ImageList_AddMasked( owned, hBitmapNew, CLR_DEFAULT );
      if( icon ) DestroyIcon( icon );
      memset( &info, 0, sizeof( info ) );
      info.cbSize = sizeof( info );
      info.dwMask = TBIF_IMAGE;
      info.iImage = index < 0 ? iImageIdx : index;
      SendMessage( hwndTB, TB_SETBUTTONINFO, ( WPARAM ) nButtonID, ( LPARAM ) &info );
      if( hBitmapNew ) RegisterResource( hBitmapNew, "BMP" );
      hmg_ret_raw_HWND( hBitmapNew );
      return;
   }

   if( ( hBitmapOld != NULL ) && ( hBitmapNew != NULL ) )
   {
      TBREPLACEBITMAP   tbrb;
      tbrb.hInstOld = NULL;
      tbrb.nIDOld = ( UINT_PTR ) hBitmapOld;
      tbrb.hInstNew = NULL;
      tbrb.nIDNew = ( UINT_PTR ) hBitmapNew;
      tbrb.nButtons = 1;
      SendMessage( hwndTB, TB_REPLACEBITMAP, 0, ( LPARAM ) & tbrb );
   }
   else
   {
      TBBUTTONINFO   tbinfo;
      int            iBitMapIndex;

      if( hBitmapNew != NULL )
      {
         TBADDBITMAP tbab;
         tbab.hInst = NULL;
         tbab.nID = ( UINT_PTR ) hBitmapNew;
         iBitMapIndex = ( int ) SendMessage( hwndTB, TB_ADDBITMAP, 1, ( LPARAM ) & tbab );
      }
      else
      {
         iBitMapIndex = iImageIdx;
      }

      tbinfo.cbSize = sizeof( tbinfo );
      tbinfo.dwMask = TBIF_IMAGE;
      SendMessage( hwndTB, TB_GETBUTTONINFO, ( WPARAM ) nButtonID, ( LPARAM ) & tbinfo );

      tbinfo.iImage = iBitMapIndex;
      SendMessage( hwndTB, TB_SETBUTTONINFO, ( WPARAM ) nButtonID, ( LPARAM ) & tbinfo );
   }

   RegisterResource( hBitmapNew, "BMP" );
   hmg_ret_raw_HWND( hBitmapNew );
}

/*--------------------------------------------------------------------*/
/*  SETROWSBUTTON                                                     */
/*--------------------------------------------------------------------*/
HB_FUNC( SETROWSBUTTON )
{
   RECT rc;
   SendMessage( hmg_par_raw_HWND( 1 ), TB_SETROWS,
                ( WPARAM ) MAKEWPARAM( hb_parni( 2 ), hb_parl( 3 ) ), ( LPARAM ) &rc );

   hb_reta( 2 );
   HB_STORVNL( rc.right - rc.left, -1, 1 );
   HB_STORVNL( rc.bottom - rc.top, -1, 2 );
}

/*--------------------------------------------------------------------*/
/*  ReBar / SplitBox helpers                                          */
/*--------------------------------------------------------------------*/
HB_FUNC( RESIZESPLITBOXITEM )
{
   REBARBANDINFO rbBand;

   rbBand.cbSize = sizeof( REBARBANDINFO );
   rbBand.fMask  = RBBIM_CHILDSIZE | RBBIM_IDEALSIZE;

   SendMessage( hmg_par_raw_HWND( 1 ), RB_GETBANDINFO, ( WPARAM ) hb_parni( 2 ), ( LPARAM ) &rbBand );

   rbBand.fStyle    = rbBand.fStyle | RBBS_USECHEVRON;
   rbBand.cxMinChild = hb_parni( 3 );
   rbBand.cyMinChild = hb_parni( 4 );
   rbBand.cxIdeal    = hb_parni( 5 );
   rbBand.cx         = hb_parni( 5 );

   SendMessage( hmg_par_raw_HWND( 1 ), RB_SETBANDINFO, ( WPARAM ) hb_parni( 2 ), ( LPARAM ) &rbBand );
}

HB_FUNC( SETCHEVRONSTYLESPLITBOXITEM )
{
   REBARBANDINFO rbBand;

   rbBand.cbSize = sizeof( REBARBANDINFO );
   rbBand.fMask  = RBBIM_STYLE | RBBIM_IDEALSIZE;

   SendMessage( hmg_par_raw_HWND( 1 ), RB_GETBANDINFO, ( WPARAM ) hb_parni( 2 ), ( LPARAM ) &rbBand );

   rbBand.fStyle  = rbBand.fStyle | RBBS_USECHEVRON;
   rbBand.cxIdeal = hb_parni( 3 ) + 50;

   hb_retl( ( int ) SendMessage( hmg_par_raw_HWND( 1 ), RB_SETBANDINFO,
                                 ( WPARAM ) hb_parni( 2 ), ( LPARAM ) &rbBand ) );
}

HB_FUNC( SETCAPTIONSPLITBOXITEM )
{
#ifndef UNICODE
   LPSTR  lpText = ( LPSTR ) hb_parc( 3 );
#else
   LPWSTR lpText = AnsiToWide( ( char * ) hb_parc( 3 ) );
#endif
   REBARBANDINFO rbBand;

   rbBand.cbSize = sizeof( REBARBANDINFO );
   rbBand.fMask  = RBBIM_TEXT;
   rbBand.lpText = lpText;

   SendMessage( hmg_par_raw_HWND( 1 ), RB_SETBANDINFO, ( WPARAM ) hb_parni( 2 ), ( LPARAM ) &rbBand );

#ifdef UNICODE
   hb_xfree( lpText );
#endif
}

/*--------------------------------------------------------------------*/
/*  Chevron / popup helpers                                           */
/*--------------------------------------------------------------------*/
int TestHidenBtn( HWND tbHwnd, RECT rcRb, INT dv, INT nBtn )
{
   RECT rcDst, rcBt;
   int  nBtnV = 0;
   int  i;

   for( i = 0; i < nBtn; i++ )
   {
      SendMessage( tbHwnd, TB_GETITEMRECT, ( WPARAM ) ( UINT ) i, ( LPARAM ) &rcBt );

      rcBt.left   += dv;
      rcBt.top    += rcRb.top;
      rcBt.right  += dv;
      rcBt.bottom += rcRb.top;

      IntersectRect( &rcDst, &rcRb, &rcBt );
      if( EqualRect( &rcDst, &rcBt ) )
         nBtnV++;
   }
   return nBtnV;
}

HB_FUNC( CREATEPOPUPCHEVRON )
{
   HWND             hwnd = hmg_par_raw_HWND( 1 );
   HWND             tbHwnd;
   RECT             rcRb, rcTB, rcRR, rcCvr;
   int              uBand, tx, dv, nBtn;
   LPNMREBARCHEVRON lpRB;
   REBARBANDINFO    rbbi;

   GetWindowRect( hwnd, &rcRR );

   lpRB  = ( LPNMREBARCHEVRON ) HB_PARNL( 2 );
   uBand = lpRB->uBand;
   rcCvr = lpRB->rc;

   SendMessage( hwnd, RB_GETRECT, ( WPARAM ) uBand, ( LPARAM ) &rcRb );
   rcRb.right -= ( rcCvr.right - rcCvr.left );

   rbbi.cbSize = sizeof( REBARBANDINFO );
   rbbi.fMask  = RBBIM_SIZE | RBBIM_CHILD | RBBIM_CHILDSIZE;
   SendMessage( hwnd, RB_GETBANDINFO, ( WPARAM ) uBand, ( LPARAM ) &rbbi );

   tbHwnd = ( HWND ) rbbi.hwndChild;
   GetWindowRect( tbHwnd, &rcTB );

   dv   = rcTB.left - rcRR.left + 1;
   nBtn = ( int ) SendMessage( tbHwnd, TB_BUTTONCOUNT, 0, 0 );
   tx   = TestHidenBtn( tbHwnd, rcRb, dv, nBtn );

   hb_reta( 7 );
   HB_STORVNL( rcCvr.left,   -1, 1 );
   HB_STORVNL( rcCvr.top,    -1, 2 );
   HB_STORVNL( rcCvr.right,  -1, 3 );
   HB_STORVNL( rcCvr.bottom, -1, 4 );
   hmg_storvnl_HANDLE( tbHwnd, -1, 5 );
   HB_STORNI( tx,   -1, 6 );
   HB_STORNI( nBtn, -1, 7 );
}

HB_FUNC( GETBUTTONBAR )
{
   TBBUTTON lpBtn;
   BOOL     lSep, lEnable;

   SendMessage( hmg_par_raw_HWND( 1 ), TB_GETBUTTON, ( WPARAM ) hb_parni( 2 ), ( LPARAM ) &lpBtn );

   lSep    = ( lpBtn.fsStyle & TBSTYLE_SEP ) ? TRUE : FALSE;
   lEnable = ( lpBtn.fsState & TBSTATE_ENABLED ) ? TRUE : FALSE;

   hb_reta( 4 );
   HB_STORNI( lpBtn.iBitmap,   -1, 1 );
   HB_STORNI( lpBtn.idCommand, -1, 2 );
   HB_STORL( lSep,    -1, 3 );
   HB_STORL( lEnable, -1, 4 );
}

HB_FUNC( GETIMAGELIST )
{
   HIMAGELIST himl;
   HBITMAP    himage;
   IMAGEINFO  ImageInfo;

   himl = ( HIMAGELIST ) SendMessage( hmg_par_raw_HWND( 1 ), TB_GETIMAGELIST, 0, 0 );
   ImageList_GetImageInfo( himl, hmg_par_INT( 2 ), &ImageInfo );
   himage = ImageInfo.hbmImage;

   RegisterResource( himage, "BMP" );
   hmg_ret_raw_HANDLE( himage );
}

HB_FUNC( SETCHEVRONIMAGE )
{
   HBITMAP himage = hmg_par_raw_HBITMAP( 3 );
   SetMenuItemBitmaps( hmg_par_raw_HMENU( 1 ), hb_parni( 2 ), MF_BYCOMMAND, himage, himage );
}

HB_FUNC( DESTROYMENU )
{
   DestroyMenu( hmg_par_raw_HMENU( 1 ) );
}

/*--------------------------------------------------------------------*/
/*  Floating toolbar helpers                                          */
/*--------------------------------------------------------------------*/
HB_FUNC( ADJUSTFLOATTOOLBAR )
{
   HWND  hwndTB;
   RECT  rc;
   int   nbuttons, height, width;
   POINT pt;

   hwndTB = hmg_par_raw_HWND( 3 );

   SendMessage( hwndTB, TB_GETITEMRECT, 0, ( LPARAM ) &rc );
   nbuttons = ( int ) SendMessage( hwndTB, TB_BUTTONCOUNT, 0, 0 );

   height  = rc.bottom + GetSystemMetrics( SM_CYCAPTION ) + GetSystemMetrics( SM_CYFRAME )
           + 2 * GetSystemMetrics( SM_CYDLGFRAME );
   height += 2 * GetSystemMetrics( SM_CYBORDER );

   width  = nbuttons * rc.right;
   width += 2 * GetSystemMetrics( SM_CXDLGFRAME );

   pt.x = pt.y = 50;
   MapWindowPoints( hmg_par_raw_HWND( 1 ), HWND_DESKTOP, ( LPPOINT ) &pt, 1 );

   MoveWindow( hmg_par_raw_HWND( 2 ), pt.x, pt.y, width, height, TRUE );
}

/* Fixed ResizeToolbar – uses formal parameters only. */
int ResizeToolbar( HWND hwndTB, int widthTb )
{
   RECT  rcb, rc;
   int   n, width, height, nrow;
   HWND  hwndParent;
   DWORD style;
   int   nButtons, bwidth, nBtnRow;
   int   heightTB;

   if( !hwndTB || widthTb <= 0 )
      return 0;

   SendMessage( hwndTB, TB_GETITEMRECT, 0, ( LPARAM ) &rc );
   bwidth = rc.right;

   if( widthTb < bwidth )
      return 0;

   GetWindowRect( hwndTB, &rc );
   heightTB = rc.bottom - rc.top;

   nButtons = ( int ) SendMessage( hwndTB, TB_BUTTONCOUNT, 0, 0 );
   memset( &rcb, 0, sizeof( RECT ) );

   if( bwidth > 0 )
      n = widthTb / bwidth;
   else
      return 0;

   nrow = ( nButtons % n == 0 ) ? ( nButtons / n ) : ( nButtons / n + 1 );

   SendMessage( hwndTB, TB_SETROWS, ( WPARAM ) MAKEWPARAM( nrow, TRUE ), ( LPARAM ) &rcb );
   SendMessage( hwndTB, TB_AUTOSIZE, 0, 0 );

   hwndParent = GetParent( hwndTB );
   style = GetWindowLong( hwndParent, GWL_STYLE );

   AdjustWindowRect( &rcb, style, 0 );
   MapWindowPoints( hwndParent, HWND_DESKTOP, ( LPPOINT ) &rcb, 2 );

   nBtnRow = nButtons / nrow;
   if( nrow > 1 )
      nBtnRow += nButtons & 1;

   width  = nBtnRow * bwidth;
   width += 2 * GetSystemMetrics( SM_CXDLGFRAME );
   width += 2 * GetSystemMetrics( SM_CXBORDER );
   height = rcb.bottom - rcb.top;
   height += 2 * GetSystemMetrics( SM_CYBORDER );

   if( width != widthTb || height != heightTB )
      MoveWindow( hwndParent, rcb.left, rcb.top, width, height, TRUE );

   return 1;
}

HB_FUNC( RESIZEFLOATTOOLBAR )
{
   HWND hwndTB  = hmg_par_raw_HWND( 1 );
   int  widthTb = hb_parni( 2 );

   if( isInSizeMsg )
   {
      hb_retl( HB_FALSE );
      return;
   }

   isInSizeMsg = 1;

   if( hwndTB )
      ResizeToolbar( hwndTB, widthTb );

   isInSizeMsg = 0;
   hb_retl( HB_TRUE );
}

/*--------------------------------------------------------------------*/
/*  Customization notification handler                                */
/*--------------------------------------------------------------------*/
HB_FUNC( TOOLBAREXCUSTFUNC )
{
   TBBUTTON   lpBtn;
   UINT       Msg    = hmg_par_UINT( 2 );
   LPARAM     lParam = hmg_par_raw_LPARAM( 4 );
   LPTBNOTIFY lpTB   = ( LPTBNOTIFY ) lParam;
   int        i;

   switch( Msg )
   {
      case WM_NOTIFY:
         switch( ( ( LPNMHDR ) lParam )->code )
         {
            case TBN_BEGINADJUST:
               nResetCount = ( int ) SendMessage( lpTB->hdr.hwndFrom, TB_BUTTONCOUNT, 0, 0 );
               buttonCount = nResetCount;
               lpSaveButtons = ( LPTBBUTTON ) GlobalAlloc( GPTR, sizeof( TBBUTTON ) * nResetCount );

               for( i = 0; i < nResetCount; i++ )
                  SendMessage( lpTB->hdr.hwndFrom, TB_GETBUTTON, i, ( LPARAM ) ( lpSaveButtons + i ) );

               hb_retl( HB_TRUE );
               break;

            case TBN_GETBUTTONINFO:
            {
               LPTBNOTIFY lpTbNotify = ( LPTBNOTIFY ) lParam;

               if( lpTbNotify->iItem >= buttonCount || lpTbNotify->iItem < 0 )
               {
                  hb_retl( HB_FALSE );
               }
               else
               {
                  SendMessage( lpTB->hdr.hwndFrom, TB_GETBUTTON, lpTbNotify->iItem, ( LPARAM ) &lpBtn );
                  lpTbNotify->tbButton = lpSaveButtons[ lpTbNotify->iItem ];
                  hb_retl( HB_TRUE );
               }
            }
            break;

            case TBN_RESET:
            {
               int nCount = ( int ) SendMessage( lpTB->hdr.hwndFrom, TB_BUTTONCOUNT, 0, 0 );

               for( i = nCount - 1; i >= 0; i-- )
                  SendMessage( lpTB->hdr.hwndFrom, TB_DELETEBUTTON, i, 0 );

               SendMessage( lpTB->hdr.hwndFrom, TB_ADDBUTTONS,
                            ( WPARAM ) nResetCount, ( LPARAM ) lpSaveButtons );
               hb_retl( HB_TRUE );
            }
            break;

            case TBN_ENDADJUST:
               GlobalFree( ( HGLOBAL ) lpSaveButtons );
               hb_retl( HB_TRUE );
               break;

            default:
               hb_retl( HB_FALSE );
         }
         break;

      default:
         hb_retl( HB_FALSE );
   }
}
