:- bundle('RAHFT').
version('1.0').
depends([
    core-[version>='1.18'],
    chclibs,
    'github.com/ciao-lang/ciao_ppl'-[optional], % (src/ppl_stub.pl without it)
    'github.com/ciao-lang/ciao_yices'-[optional] % (src/yices_stub.pl without it)
]).
alias_paths([
    rahft = 'src'
]).
lib('src').
cmd('src/rahft').
