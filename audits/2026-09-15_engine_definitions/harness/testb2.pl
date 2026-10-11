% Test B sweep, generalized: corpus leg + config overrides as arguments.
%   swipl -g main -t 'halt(1)' testb2.pl <corpus_dir> <out.jsonl> [param=value ...]
% Same scoring vector as ../../2026-09-15_engine_testb_claim/harness/testb.pl. Overrides are
% asserta'd on config:param/2 BEFORE the corpus loads (perturb.py's overlay dialect).
:- use_module(config).
preload :-
    current_prolog_flag(argv, Argv),
    ( Argv = [_, _ | Overrides] -> true ; Overrides = [] ),
    forall(member(Ov, Overrides),
        ( atomic_list_concat([P, VA], '=', Ov), atom_number(VA, V),
          ( config:param(P, Old) -> true ; Old = '<absent>' ),
          retractall(config:param(P, _)), asserta(config:param(P, V)),
          format(user_error, "override ~w: ~w -> ~w~n", [P, Old, V]) )).
:- initialization(preload, now).   % must FOLLOW the definition: a `now` directive runs at its own line
:- [stack].
:- use_module(probe_harness).
:- use_module(cache_registry).
:- use_module(library(json)).

types([mountain, rope, tangled_rope, snare, scaffold, piton]).
ctx_power(context(agent_power(P), _, _, _), P).
seat_types(C, Pairs) :-
    findall(P-T, ( drl_core:standard_context(Ctx), ctx_power(Ctx, P),
                   ( catch(drl_core:dr_type(C, Ctx, T0), _, T0 = error) -> T = T0 ; T = fail ) ), Pairs).
mismatches(C, Ms) :-
    findall([P, Kind, Sev], ( drl_core:standard_context(Ctx), ctx_power(Ctx, P),
                              catch(drl_core:dr_claim_mismatch(C, Ctx, Kind, Sev), _, fail) ), Ms0), sort(Ms0, Ms).
opt(G, V, D) :- ( catch(G, _, fail) -> true ; V = D ).
score(C, Dict) :-
    cache_registry:clear_all_caches,
    seat_types(C, ST), dict_pairs(Seats, seats, ST),
    opt(signature_detection:constraint_signature(C, Sig), Sig, none),
    opt(signature_detection:claimed_natural(C, CN), CN, none),
    opt(signature_detection:appears_as_rope(C, AR), AR, none),
    ( catch(signature_detection:nl_certification_chain(C), _, fail) -> NL = true ; NL = false ),
    mismatches(C, Ms),
    ( Sig \== none, catch(signature_detection:signature_diagnostic_severity(C, Sig, SS), _, fail) -> true ; SS = none ),
    findall(K, narrative_ontology:constraint_claim(C, K), Claims),
    Dict = _{ seats: Seats, signature: Sig, claimed_natural: CN, appears_as_rope: AR, nl_chain: NL,
              mismatches: Ms, sig_severity: SS, claims_seen: Claims }.
emit(S, C, Phase, From, To, Dict) :-
    json_write_dict(S, _{ c: C, phase: Phase, from: From, to: To, v: Dict }, [width(0)]), nl(S), flush_output(S).
run_one(S, C, T0) :-
    score(C, Base), emit(S, C, baseline, T0, T0, Base), types(Ts),
    forall(member(T1, Ts),
        ( ( T1 == T0 -> Phase = selfdiff ; Phase = overlay ),
          catch(probe_harness:with_overlay([ narrative_ontology:constraint_claim(C, _) ],
                                           [ narrative_ontology:constraint_claim(C, T1) ],
                                           ( score(C, V), emit(S, C, Phase, T0, T1, V) )),
                E, ( format(codes(Cs), "~q", [E]), atom_codes(EA, Cs), emit(S, C, error, T0, T1, _{ error: EA }) )) )),
    score(C, Post), emit(S, C, post, T0, T0, Post).
main :-
    current_prolog_flag(argv, [Corpus, Out | _]),
    retractall(config:param(corpus_path, _)), asserta(config:param(corpus_path, Corpus)),
    corpus_loader:ensure_corpus_loaded,
    findall(C-T0, ( narrative_ontology:constraint_claim(C, T0), atom(C), types(Ts), memberchk(T0, Ts) ), All0), sort(All0, All),
    open(Out, write, S), length(All, N), format(user_error, "test B on ~w: ~w constraints -> ~w~n", [Corpus, N, Out]),
    forall(member(C-T0, All), run_one(S, C, T0)), close(S), halt.
main :- format(user_error, "PROBE FAILED~n", []), halt(1).
