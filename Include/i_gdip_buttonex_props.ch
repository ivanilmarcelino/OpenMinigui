#ifndef I_GDIP_BUTTONEX_PROPS_CH
#define I_GDIP_BUTTONEX_PROPS_CH

#xtranslate <!w!> . <!c!> . <p:Radius,BackColors,TextColors,BorderColors,FocusColor,BorderWidth,HoverIcon,RightIcon,BorderColor> ;
   => GetProperty( <(w)>, <(c)>, <"p"> )
#xtranslate <!w!> . <!c!> . <p:Radius,BackColors,TextColors,BorderColors,FocusColor,BorderWidth,HoverIcon,RightIcon,BorderColor> := <value> ;
   => SetProperty( <(w)>, <(c)>, <"p">, <value> )
#xtranslate This . <p:Radius,BackColors,TextColors,BorderColors,FocusColor,BorderWidth,HoverIcon,RightIcon,BorderColor> ;
   => GetProperty( _HMG_ThisFormName, _HMG_ThisControlName, <"p"> )
#xtranslate This . <p:Radius,BackColors,TextColors,BorderColors,FocusColor,BorderWidth,HoverIcon,RightIcon,BorderColor> := <value> ;
   => SetProperty( _HMG_ThisFormName, _HMG_ThisControlName, <"p">, <value> )

#endif
