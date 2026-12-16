% ============================================================================
% test_oq317_retired_signatures.pl — OQ-317: the natural_law and
% coordination_scaffold signatures stay retired, and epistemic_access_check/2
% stays safe to call bound. Replaces test_oq113_dead_natural_law.pl.
%
% Run: cd prolog && swipl -g "[stack], corpus_loader:load_all_testsets, \
%   [tests/test_oq317_retired_signatures], run_tests(oq317_retired_signatures), halt" \
%   -t "halt(1)"
% ============================================================================

:- begin_tests(oq317_retired_signatures).

retired(natural_law).
retired(coordination_scaffold).

% A synthetic story that authors a viable alternative: the one input that used to
% produce coordination_scaffold. Before the retirement this read coordination_scaffold.
story_facts([ narrative_ontology:constraint_metric(oq317_syn, extractiveness, 0.05),
              narrative_ontology:constraint_metric(oq317_syn, accessibility_collapse, 0.92),
              narrative_ontology:constraint_metric(oq317_syn, suppression_requirement, 0.03),
              narrative_ontology:constraint_metric(oq317_syn, resistance, 0.03),
              narrative_ontology:affects_constraint(oq317_int, oq317_syn),
              narrative_ontology:intent_viable_alternative(oq317_int, alt, 0.8) ]).

plant :- story_facts(Fs), forall(member(F, Fs), assertz(F)).
unplant :- story_facts(Fs), forall(member(F, Fs), retract(F)).

test(authored_alternative_no_longer_labels, [setup(plant), cleanup(unplant)]) :-
    signature_detection:has_viable_alternatives(oq317_syn, Alt),
    assertion(Alt == true),
    once(signature_detection:constraint_signature(oq317_syn, Sig)),
    assertion(Sig == ambiguous).

test(no_corpus_story_carries_a_retired_label) :-
    corpus_loader:ensure_corpus_loaded,
    findall(S, ( corpus_loader:corpus_constraint(C),
                 once(signature_detection:constraint_signature(C, S)) ), Ss),
    assertion(Ss \== []),
    forall(member(S, Ss), \+ retired(S)).

% has_viable_alternatives/2 survives. If this stops being constant, someone is now
% authoring alternatives: that is news for GAP-08, not a regression.
test(has_viable_alternatives_is_constant_unknown) :-
    corpus_loader:ensure_corpus_loaded,
    findall(V, ( corpus_loader:corpus_constraint(C),
                 signature_detection:has_viable_alternatives(C, V) ), Vs),
    sort(Vs, Range),
    assertion(Range == [unknown]).

% Bound and unbound calls agree, and both answers occur, so agreement is not vacuous.
test(epistemic_access_check_bound_agrees) :-
    corpus_loader:ensure_corpus_loaded,
    findall(A, ( corpus_loader:corpus_constraint(C),
                 once(boltzmann_compliance:epistemic_access_check(C, A)),
                 forall(member(B, [true, false]),
                        ( boltzmann_compliance:epistemic_access_check(C, B)
                        ->  A == B
                        ;   A \== B )) ), As),
    aggregate_all(count, corpus_loader:corpus_constraint(_), N),
    length(As, NA),
    assertion(NA =:= N),
    sort(As, Seen),
    assertion(Seen == [false, true]).

:- end_tests(oq317_retired_signatures).
