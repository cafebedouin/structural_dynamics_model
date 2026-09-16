% T2/T3/T4/T6 census over a corpus leg. swipl -g main -t 'halt(1)' census.pl <corpus_dir>
:- use_module(config).
:- [stack].
nl_metric_profile(C) :-            % nl_certification_chain minus the claim clause (C3 candidate)
    drl_core:emerges_naturally(C),
    narrative_ontology:constraint_metric(C, accessibility_collapse, AC), number(AC),
    config:param(natural_law_collapse_min, Min), AC >= Min,
    narrative_ontology:constraint_metric(C, resistance, R), number(R),
    config:param(natural_law_resistance_max, Max), R =< Max.
main :-
    current_prolog_flag(argv, [Corpus|_]),
    retractall(config:param(corpus_path, _)), asserta(config:param(corpus_path, Corpus)),
    corpus_loader:ensure_corpus_loaded,
    findall(C, narrative_ontology:constraint_claim(C, _), Cs), length(Cs, N),
    % T2
    findall(C, (member(C, Cs), narrative_ontology:piton_candidate(C)), Ps), length(Ps, NP),
    findall(C, (member(C, Ps), narrative_ontology:constraint_beneficiary(C, _)), PB0), sort(PB0, PB), length(PB, NPB),
    % T3
    findall(C, (member(C, Cs), catch(signature_detection:constraint_signature(C, coupling_invariant_rope), _, fail)), CI), length(CI, NCI),
    config:param(rope_epsilon_ceiling, Ceil),
    findall(C-E, (member(C, CI), drl_core:base_extractiveness(C, E), E > Ceil), CIhi), length(CIhi, NCIhi),
    % T4
    findall(C, (member(C, Cs), catch(signature_detection:nl_certification_chain(C), _, fail)), G1), sort(G1, G1s),
    findall(C, (member(C, Cs), nl_metric_profile(C)), G2), sort(G2, G2s),
    subtract(G2s, G1s, OnlyProfile), subtract(G1s, G2s, OnlyChain), length(G1s, NG1), length(G2s, NG2),
    % T6
    findall(V, (member(C, Cs), narrative_ontology:constraint_claim(C, mountain), narrative_ontology:disappearance_verdict(C, V)), MV), msort(MV, MVs), clumped(MVs, MVc),
    findall(V, (member(C, Ps), narrative_ontology:disappearance_verdict(C, V)), PV), msort(PV, PVs), clumped(PVs, PVc),
    findall(V, (member(C, Cs), narrative_ontology:disappearance_verdict(C, V)), AV), msort(AV, AVs), clumped(AVs, AVc),
    format("corpus=~w claim-bearing=~w~n", [Corpus, N]),
    format("T2 piton_candidate=~w  with>=1 beneficiary fact=~w~n", [NP, NPB]),
    format("T3 coupling_invariant_rope signature=~w  with eps>~w: ~w  ~w~n", [NCI, Ceil, NCIhi, CIhi]),
    format("T4 guard Arm2 (chain, reads claim)=~w  NL-profile-without-claim=~w  only_profile=~w  only_chain=~w~n", [NG1, NG2, OnlyProfile, OnlyChain]),
    format("T6 disappearance_verdict: all=~w  mountain-claimed=~w  piton_candidates=~w~n", [AVc, MVc, PVc]),
    halt.
main :- format("CENSUS FAILED~n"), halt(1).
