/*
 * MiniGUI Extended - long jobs without freezing the program: HMG_Busy()
 *
 *   xResult := HMG_Busy( cTitle, {| oBusy | MyJob( oBusy ) } [, lCancelButton] )
 *
 * A modal window (a text line, a progress bar and an optional Cancel button) runs the
 * job on the GUI thread. The job reports progress with oBusy:Step( nDone, nTotal [, cText] )
 * or updates the text with oBusy:Text( cText ). Both methods periodically dispatch Windows
 * messages (at most every 50 ms), allowing painting and cancellation while a tight loop runs.
 *
 * Step() and Text() return .F. after Cancel, Esc or the window's X has requested cancellation.
 * The job must check that return value (or oBusy:Cancelled) and return promptly.
 *
 * If nTotal is NIL or zero, marquee mode is used when supported (Windows XP or later
 * with visual styles). Otherwise, the standard progress bar remains at zero.
 *
 * The modal window disables its owner window while the job is running. HMG_Busy() returns
 * the value returned by the job block. Job errors are forwarded through the original
 * ErrorBlock only after the modal window has been released and _ActivateWindow() returns.
 */

#include "hmg.ch"
#include "hbclass.ch"

#define BUSY_PUMP_MS   50
#define BUSY_DAY_MS    86400000

FUNCTION HMG_Busy( cTitle, bJob, lCancelButton )
   LOCAL oBusy := HMG_BusyJob():New()
RETURN oBusy:Run( cTitle, bJob, lCancelButton )

CREATE CLASS HMG_BusyJob

   VAR cForm        INIT ""
   VAR lCancelled   INIT .F.
   VAR xResult      INIT NIL
   VAR nLastPump    INIT 0
   VAR nPercent     INIT -1
   VAR lMarquee     INIT .F.
   VAR cText        INIT ""
   VAR nSteps       INIT 0
   VAR nPumps       INIT 0
   VAR lDone        INIT .F.
   VAR oError       INIT NIL

   METHOD New()
   METHOD Run( cTitle, bJob, lCancelButton )
   METHOD Step( nDone, nTotal, cText )
   METHOD Text( cText )
   METHOD Pump( lForce )
   METHOD Cancel()
   METHOD CloseQuery()

   ACCESS Cancelled INLINE ::lCancelled

ENDCLASS

METHOD New() CLASS HMG_BusyJob
RETURN Self

METHOD Run( cTitle, bJob, lCancelButton ) CLASS HMG_BusyJob
   LOCAL oSelf := Self
   LOCAL cForm
   LOCAL nHeight

   hb_default( @cTitle, "Please wait" )
   hb_default( @lCancelButton, .T. )

   IF ! HB_ISBLOCK( bJob )
      MsgMiniGuiError( "HMG_Busy: a codeblock job is expected. Program Terminated" )
   ENDIF

   cForm   := HMG_GetUniqueName( "_HMG_Busy_" )
   ::cForm := cForm
   nHeight := iif( lCancelButton, 150, 115 ) + GetTitleHeight() + GetBorderHeight()

   /*
    * MiniGUI Extended's DEFINE WINDOW ... MODAL expands to _DefineModalWindow().
    * Its modal message loop disables the owner window and restores it on release.
    */
   DEFINE WINDOW &cForm AT 0, 0 WIDTH 440 HEIGHT nHeight TITLE cTitle MODAL NOSIZE ;
      ON INIT _HMG_BusyDo( oSelf, bJob ) ;
      ON INTERACTIVECLOSE {|| oSelf:CloseQuery() }

      ON KEY ESCAPE ACTION oSelf:Cancel()

      @ 15, 15 LABEL Lbl_Text VALUE "" WIDTH 400 HEIGHT 22
      @ 45, 15 PROGRESSBAR Prg_Done RANGE 0, 100 VALUE 0 WIDTH 400 HEIGHT 20

      IF lCancelButton
         @ 80, 315 BUTTON Btn_Cancel CAPTION "Cancel" WIDTH 100 HEIGHT 28 ACTION oSelf:Cancel()
      ENDIF

   END WINDOW

   DoMethod( cForm, "Center" )

   _ActivateWindow( { cForm } )

   /*
    * Re-raise the captured error after _ActivateWindow() returns.
    * The caller's BEGIN SEQUENCE / RECOVER can now catch it.
    */
   IF ::oError != NIL
      Break( ::oError )
   ENDIF

RETURN ::xResult

/* nDone of nTotal done (nTotal NIL or zero: marquee); .F. once cancellation is requested. */
METHOD Step( nDone, nTotal, cText ) CLASS HMG_BusyJob
   LOCAL nPercent
   LOCAL hProgress

   IF ::lCancelled
      RETURN .F.
   ENDIF

   ::nSteps++

   IF HB_ISNUMERIC( nTotal ) .AND. nTotal > 0

      IF ! HB_ISNUMERIC( nDone )
         nDone := 0
      ENDIF

      nPercent := Int( Max( 0, Min( nDone, nTotal ) ) * 100 / nTotal )

      IF ::lMarquee .AND. _IsWindowDefined( ::cForm )
         hProgress := GetControlHandle( "Prg_Done", ::cForm )

         SendMessage( hProgress, PBM_SETMARQUEE, 0, 0 )
         ChangeStyle( hProgress, , PBS_MARQUEE )

         ::lMarquee := .F.
      ENDIF

      IF nPercent != ::nPercent .AND. _IsWindowDefined( ::cForm )
         SetProperty( ::cForm, "Prg_Done", "Value", nPercent )
         hb_idleSleep( 0.005 )
         ::nPercent := nPercent
      ENDIF

   ELSEIF ! ::lMarquee .AND. _IsWindowDefined( ::cForm )

      IF _HMG_IsXPorLater .AND. _HMG_IsThemed

         hProgress := GetControlHandle( "Prg_Done", ::cForm )

         ChangeStyle( hProgress, PBS_MARQUEE, 0 )
         SendMessage( hProgress, PBM_SETMARQUEE, 1, 30 )

         ::lMarquee := .T.
      ENDIF

   ENDIF

   IF HB_ISSTRING( cText )
      ::Text( cText )
   ELSE
      ::Pump()
   ENDIF

RETURN ! ::lCancelled

/* Updates the text line; .F. once cancellation has been requested. */
METHOD Text( cText ) CLASS HMG_BusyJob

   IF ::lCancelled
      RETURN .F.
   ENDIF

   IF HB_ISSTRING( cText )

      ::cText := cText

      IF _IsWindowDefined( ::cForm )
         SetProperty( ::cForm, "Lbl_Text", "Value", cText )
      ENDIF

   ENDIF

   ::Pump()

RETURN ! ::lCancelled

/* Dispatches Windows messages no more frequently than BUSY_PUMP_MS unless forced. */
METHOD Pump( lForce ) CLASS HMG_BusyJob
   LOCAL nNow := hb_MilliSeconds()

   IF hb_defaultValue( lForce, .F. ) .OR. ;
      ( nNow >= ::nLastPump .AND. ;
        nNow - ::nLastPump >= BUSY_PUMP_MS ) .OR. ;
      ( nNow < ::nLastPump .AND. ;
        BUSY_DAY_MS - ::nLastPump + nNow >= BUSY_PUMP_MS )

      ::nLastPump := nNow
      ::nPumps++

      DO EVENTS
   ENDIF

RETURN ! ::lCancelled

METHOD Cancel() CLASS HMG_BusyJob

   IF ! ::lCancelled
      ::lCancelled := .T.

      IF _IsWindowDefined( ::cForm )
         SetProperty( ::cForm, "Lbl_Text", "Value", "Cancelling..." )
         ::cText := "Cancelling..."
      ENDIF
   ENDIF

RETURN NIL

/* The busy window cannot be closed while the job is running. */
METHOD CloseQuery() CLASS HMG_BusyJob

   IF ! ::lDone
      ::Cancel()
      RETURN .F.
   ENDIF

RETURN .T.

/* ON INIT: run the job while Pump() dispatches the modal window's messages. */
PROCEDURE _HMG_BusyDo( oBusy, bJob )

   LOCAL bPreviousErrorBlock := ErrorBlock()
   LOCAL oJobError := NIL
   LOCAL oCleanupError := NIL

   ErrorBlock( {|oErr| Break( oErr ) } )

   BEGIN SEQUENCE

      BEGIN SEQUENCE

         oBusy:Pump( .T. )

         IF ! oBusy:lCancelled
            oBusy:xResult := Eval( bJob, oBusy )
         ENDIF

      RECOVER USING oJobError

         oBusy:oError := oJobError

      END SEQUENCE

      oBusy:lDone := .T.

      IF _IsWindowDefined( oBusy:cForm )
         DoMethod( oBusy:cForm, "Release" )
      ENDIF

   RECOVER USING oCleanupError

      IF oBusy:oError == NIL
         oBusy:oError := oCleanupError
      ENDIF

   ALWAYS

      ErrorBlock( bPreviousErrorBlock )

   END SEQUENCE

RETURN