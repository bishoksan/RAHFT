:- module(yices_stub, [yices_init/0, yices_exit/0], [assertions]).

:- doc(title, "Stub of ciao_yices_2 for RAHFT").

:- doc(module, "The predicates of @tt{ciao_yices(ciao_yices_2)} that
   RAHFT calls directly (the rest through @tt{chclibs(yices2_sat)}),
   without a definition, for RAHFT without ciao_yices (disabled or
   absent): a call raises an existence error.").

:- impl_defined([yices_init/0, yices_exit/0]).
