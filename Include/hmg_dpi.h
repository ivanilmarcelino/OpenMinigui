/* MiniGUI Extended - per-monitor DPI helpers (SOURCE/c_dpi.c).
   Include after windows.h / mgdefs.h when calling from other C modules. */
#ifndef HMG_DPI_H
#define HMG_DPI_H

UINT HMG_DpiForFont      ( HWND h );
BOOL HMG_DpiIsOn         ( void );
BOOL HMG_DpiWndProc      ( HWND hWnd, UINT nMsg, WPARAM wParam, LPARAM lParam, LRESULT * pResult );
void HMG_DpiScaleRect    ( HWND h, int * x, int * y, int * w, int * hgt, BOOL bMove, BOOL bSize );
int  HMG_DpiScaleSize    ( HWND h, int v );
int  HMG_DpiUnscaleSize  ( HWND h, int v );
int  HMG_DpiUnscaleClient( HWND h, int v );
int  HMG_DpiSystemMetric ( int nIndex );
BOOL HMG_IsHmgForm       ( HWND h );

#endif
