:- module(_, [], [ciaobld(bundlehooks)]).

:- doc(title, "Bundle Hooks for RAHFT").

:- use_module(ciaobld(builder_aux), [generate_config_auto/2]).
:- use_module(library(bundle/bundle_paths), [bundle_path/3]).

% (hook) has_ciao_ppl and has_ciao_yices, for the optional
% dependencies that are enabled
prepare_build_bin :-
    generate_config_auto(~bundle_path('RAHFT', 'src/rahft_config_auto.pl'), 'RAHFT').
