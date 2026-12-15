% OQ-390 Mountain positive control. Read-only. Run from prolog/:
%   swipl -q -l stack.pl -g "consult('../python/audits/oq390_mountain_control.pl'),run,halt" -t "halt(1)"
run :-
    asserta(config:param(corpus_path, 'archives/datasets/original_v6')),
    corpus_loader:load_all_testsets,
    findall(C, corpus_loader:corpus_constraint(C), Cs0), sort(Cs0, Cs),
    findall(X, drl_core:standard_context(X), Ctxs),
    length(Ctxs, NC), format("H\tcontexts\t~w~n", [NC]),
    forall(member(X, Ctxs), format("H\t~q~n", [X])),
    forall(member(C, Cs), row(C, Ctxs)).
row(C, Ctxs) :-
    findall(T, constraint_indexing:constraint_classification(C, T, _), As),
    findall(T, (member(X, Ctxs), once(drl_core:dr_type(C, X, T))), Es),
    ( domain_priors:emerges_naturally(C) -> N = 1 ; N = 0 ),
    ( narrative_ontology:constraint_beneficiary(C, _) -> B = 1 ; B = 0 ),
    atomic_list_concat(As, ',', A), atomic_list_concat(Es, ',', E),
    format("R\t~w\t~w\t~w\t~w\t~w~n", [C, A, E, N, B]).
