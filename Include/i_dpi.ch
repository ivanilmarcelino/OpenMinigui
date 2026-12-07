#ifndef _I_DPI_CH
#define _I_DPI_CH

#define HMG_DPIMODE_OFF         0
#define HMG_DPIMODE_SYSTEM      1
#define HMG_DPIMODE_PERMONITOR  2

#command SET DPIAWARE PERMONITOR => HMG_SetDpiMode( HMG_DPIMODE_PERMONITOR )
#command SET DPIAWARE SYSTEM     => HMG_SetDpiMode( HMG_DPIMODE_SYSTEM )
#command SET DPIAWARE OFF        => HMG_SetDpiMode( HMG_DPIMODE_OFF )
#command SET DPIAWARE <x:ON,OFF> => HMG_SetDpiMode( iif( Upper( <(x)> ) == "ON", HMG_DPIMODE_PERMONITOR, HMG_DPIMODE_OFF ) )

#endif
