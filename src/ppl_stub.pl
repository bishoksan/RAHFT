:- module(ppl_stub, [ppl_initialize/0, ppl_finalize/0], [assertions]).

:- doc(title, "Stub of library(ppl) for RAHFT").

:- doc(module, "The predicates of @lib{ppl} that RAHFT calls directly
   (the rest through @tt{chclibs(ppl_ops)}), without a definition, for
   RAHFT without ciao_ppl (disabled or absent): a call raises an
   existence error.").

:- impl_defined([ppl_initialize/0, ppl_finalize/0]).
