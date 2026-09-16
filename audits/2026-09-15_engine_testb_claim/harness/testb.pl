% Test B on the engine: overlay a different constraint_claim, hold every other fact, score the
% verdict vector. See ../PREREGISTRATION.md. Run from prolog/:
%   swipl -g main -t 'halt(1)' ../audits/2026-09-15_engine_testb_claim/harness/testb.pl [N]
% Writes JSON lines to ../audits/2026-09-15_engine_testb_claim/results.jsonl (or results_pilot.jsonl
% when a pilot size N is given).
:- [stack].
:- use_module(probe_harness).
:- use_module(cache_registry).
:- use_module(library(http/json)).

types([mountain, rope, tangled_rope, snare, scaffold, piton]).

ctx_power(context(agent_power(P), _, _, _), P).

seat_types(C, Pairs) :-
    findall(P-T, ( drl_core:standard_context(Ctx), ctx_power(Ctx, P),
                   ( catch(drl_core:dr_type(C, Ctx, T0), _, T0 = error) -> T = T0 ; T = fail ) ),
            Pairs).

mismatches(C, Ms) :-
    findall([P, Kind, Sev], ( drl_core:standard_context(Ctx), ctx_power(Ctx, P),
                              catch(drl_core:dr_claim_mismatch(C, Ctx, Kind, Sev), _, fail) ),
            Ms0),
    sort(Ms0, Ms).

opt(G, V, Default) :- ( catch(G, _, fail) -> true ; V = Default ).

score(C, Dict) :-
    cache_registry:clear_all_caches,
    seat_types(C, ST),
    findall(P-T, member(P-T, ST), STL),
    dict_pairs(Seats, seats, STL),
    opt(signature_detection:constraint_signature(C, Sig), Sig, none),
    opt(signature_detection:claimed_natural(C, CN), CN, none),
    opt(signature_detection:appears_as_rope(C, AR), AR, none),
    ( catch(signature_detection:nl_certification_chain(C), _, fail) -> NL = true ; NL = false ),
    mismatches(C, Ms),
    ( Sig \== none, catch(signature_detection:signature_diagnostic_severity(C, Sig, SS), _, fail)
    -> true ; SS = none ),
    findall(K, narrative_ontology:constraint_claim(C, K), Claims),
    Dict = _{ seats: Seats, signature: Sig, claimed_natural: CN, appears_as_rope: AR,
              nl_chain: NL, mismatches: Ms, sig_severity: SS, claims_seen: Claims }.

emit(S, C, Phase, From, To, Dict) :-
    json_write_dict(S, _{ c: C, phase: Phase, from: From, to: To, v: Dict }, [width(0)]),
    nl(S), flush_output(S).

run_one(S, C, T0) :-
    score(C, Base), emit(S, C, baseline, T0, T0, Base),
    types(Ts),
    forall(member(T1, Ts),
        ( ( T1 == T0 -> Phase = selfdiff ; Phase = overlay ),
          catch(
            probe_harness:with_overlay(
                [ narrative_ontology:constraint_claim(C, _) ],   % unbound 2nd arg: template must COVER the replacement (harness check 4'); constraint_claim/2 is a fact table, so this is safe
                [ narrative_ontology:constraint_claim(C, T1) ],
                ( score(C, V), emit(S, C, Phase, T0, T1, V) )),
            E,
            ( message_to_codes(E, Codes), atom_codes(EA, Codes),
              emit(S, C, error, T0, T1, _{ error: EA }) ))
        )),
    score(C, Post), emit(S, C, post, T0, T0, Post).

message_to_codes(E, Codes) :- format(codes(Codes), "~q", [E]).

main :-
    corpus_loader:ensure_corpus_loaded,
    current_prolog_flag(argv, Argv),
    ( Argv = [NA|_], atom_number(NA, N) -> Pilot = N ; Pilot = 0 ),
    findall(C-T0, ( narrative_ontology:constraint_claim(C, T0), atom(C), types(Ts), memberchk(T0, Ts) ), All0),
    sort(All0, All),
    ( Pilot > 0 -> length(Take, Pilot), append(Take, _, All), Out = 'results_pilot.jsonl'
    ; Take = All, Out = 'results.jsonl' ),
    atom_concat('../audits/2026-09-15_engine_testb_claim/', Out, Path),
    open(Path, write, S),
    length(Take, NTake), format(user_error, "test B: ~w constraints -> ~w~n", [NTake, Path]),
    forall(member(C-T0, Take), ( run_one(S, C, T0), format(user_error, ".", []) )),
    close(S), nl(user_error), halt.
main :- format(user_error, "PROBE FAILED~n", []), halt(1).
