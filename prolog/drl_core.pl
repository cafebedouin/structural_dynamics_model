% ============================================================================
% DRL CORE - INDEXICAL CONSTRAINT CLASSIFICATION v4.0
% ============================================================================
% This module implements context-indexed Deferential Realism classification.
% Every Mountain/Rope/Snare judgment is INDEXED to WHO/WHEN/WHERE/HOW.
%
% BREAKING CHANGES FROM v3.x:
% - dr_type/2 now defaults to analytical context (backward compatible)
% - dr_type/3 is PRIMARY API (adds Context parameter)
% - All classification uses power-scaled extractiveness
% - Structural signatures integrated with indexical logic
% - Action routing context-aware
%
% Integration: Load after constraint_indexing.pl, before drl_modal_logic.pl
% ============================================================================

:- module(drl_core, [
    % PRIMARY API - Context-Indexed Classification
    dr_type/3,                      % dr_type(Constraint, Context, Type)
    dr_type/2,                      % Backward compat: uses default context
    dr_type_with_d/4,               % OQ-83: dr_type with explicit directionality
    
    % Action Routing (Indexed)
    dr_action/3,                    % dr_action(Constraint, Context, Action)
    dr_action/2,                    % Backward compat
    
    % Error Detection (Indexed)
    dr_mismatch/4,                  % dr_mismatch(C, Context, ErrorType, Severity)
    dr_mismatch/3,                  % Backward compat
    
    % Structural Signature Integration
    dr_signature/2,                 % dr_signature(Constraint, Signature)
    
    % Re-exported from constraint_indexing
    constraint_classification/3,    % Multifile hook for data files
    constraint_claim_indexed/2,     % Legacy wrapper
    multi_index_report/1,
    compare_perspectives/2,
    discover_my_context/1,

    % Centralize module references
    base_extractiveness/2,
    suppression_score/2,
    requires_active_enforcement/1,
    emerges_naturally/1,
    
    % Exposed helpers for modal_logic and testing
    is_mountain/3,                  % Indexed version
    is_rope/3,
    is_snare/3,
    is_tangled_rope/3,
    is_scaffold/3,
    is_piton/3,
    get_raw_suppression/2,          % Raw suppression (no temporal/scope scaling)

    % Gate precondition for natural laws
    natural_law_without_beneficiary/1,

    % Shared classification (Single Source of Truth)
    classify_from_metrics/6,        % classify_from_metrics(C, BaseEps, Chi, Supp, Context, Type)

    % Reform threshold (minimum power to change a snare)
    snare_reform_threshold/2        % snare_reform_threshold(Context, PowerLevel)
]).

:- use_module(narrative_ontology).
:- use_module(config).
:- use_module(signature_detection, [constraint_signature/2, integrate_signature_with_modal/3]).
:- use_module(constraint_indexing).
:- use_module(constraint_data).
:- use_module(constraint_instances).
:- use_module(domain_priors).

% Declare these as multifile to allow other modules to contribute data
:- multifile 
    base_extractiveness/2, 
    suppression_score/2, 
    requires_active_enforcement/1, 
    emerges_naturally/1.

% Delegate to domain_priors as the canonical source of truth.
% Multifile declarations above allow testsets to contribute directly,
% but v3.4 testsets assert into domain_priors: namespace, so we bridge here.
% Delegate to narrative_ontology for dynamic metric retrieval
base_extractiveness(C, V) :- constraint_data:base_extractiveness(C, V).
suppression_score(C, V) :- constraint_data:suppression_score(C, V).
requires_active_enforcement(C) :- domain_priors:requires_active_enforcement(C).
emerges_naturally(C) :- domain_priors:emerges_naturally(C).

%% get_raw_suppression(+Constraint, -Value)
%  Suppression is a structural property of the constraint - no temporal or scope scaling.
%  Power-scaled extractiveness already handles the perspectival dimension.
%  Temporal scaling on suppression made it mathematically impossible for constraints
%  to reach snare (0.60) or tangled_rope (0.40) floors from analytical context.
%  OQ-44 policy fail-close (2026-06-11): absence used to fabricate Value = 0 — the
%  value most mountain-shaped (0 =< mountain_suppression_ceiling 0.15), inside the
%  central classification path. Now the `unknown` sentinel, same as
%  get_metric_average/3; the number/1 guard clause at classify_from_metrics/6
%  fails closed on it. Witnessed unreachable on the live corpus (only the
%  non-story cs_axiom_contradiction files lack the scalar, and they fail
%  base_extractiveness/2 first) — this kills the dormant reactivation, it does
%  not change live output. Archive-overlay sweeps: a constraint without the
%  scalar now classifies to no type (fail) instead of fabricated-0 types.
get_raw_suppression(Constraint, Value) :-
    config:param(suppression_metric_name, ActualMetricName),
    (   narrative_ontology:constraint_metric(Constraint, ActualMetricName, Value)
    ->  true
    ;   Value = unknown
    ).

% Re-export indexed classification predicates from constraint_indexing
:- reexport(constraint_indexing, [
    constraint_classification/3,
    constraint_claim_indexed/2,
    multi_index_report/1,
    compare_perspectives/2,
    discover_my_context/1
]).

% ============================================================================
% CLASSIFICATION LOGIC - INDEXED VERSION (PRIMARY)
% ============================================================================

% ----------------------------------------------------------------------------
% Type-Specific Tests (Indexed) — delegate to classify_from_metrics/6
% ----------------------------------------------------------------------------
% Each is_X/3 computes metrics and calls classify_from_metrics with Type bound.
% Succeeds with the type atom if matched, or 'fail' otherwise.
% External callers (dr_mismatch, psych_bridge, constraint_instances) unchanged.

is_mountain(C, Context, mountain) :-
    base_extractiveness(C, BaseEps),
    constraint_indexing:extractiveness_for_agent(C, Context, Chi),
    get_raw_suppression(C, Supp),
    classify_from_metrics(C, BaseEps, Chi, Supp, Context, mountain), !.
is_mountain(_C, _Context, fail).

is_snare(C, Context, snare) :-
    base_extractiveness(C, BaseEps),
    constraint_indexing:extractiveness_for_agent(C, Context, Chi),
    get_raw_suppression(C, Supp),
    classify_from_metrics(C, BaseEps, Chi, Supp, Context, snare), !.
is_snare(_C, _Context, fail).

is_scaffold(C, Context, scaffold) :-
    base_extractiveness(C, BaseEps),
    constraint_indexing:extractiveness_for_agent(C, Context, Chi),
    get_raw_suppression(C, Supp),
    classify_from_metrics(C, BaseEps, Chi, Supp, Context, scaffold), !.
is_scaffold(_C, _Context, fail).

is_rope(C, Context, rope) :-
    base_extractiveness(C, BaseEps),
    constraint_indexing:extractiveness_for_agent(C, Context, Chi),
    get_raw_suppression(C, Supp),
    classify_from_metrics(C, BaseEps, Chi, Supp, Context, rope), !.
is_rope(_C, _Context, fail).

is_tangled_rope(C, Context, tangled_rope) :-
    base_extractiveness(C, BaseEps),
    constraint_indexing:extractiveness_for_agent(C, Context, Chi),
    get_raw_suppression(C, Supp),
    classify_from_metrics(C, BaseEps, Chi, Supp, Context, tangled_rope), !.
is_tangled_rope(_C, _Context, fail).

is_piton(C, Context, piton) :-
    base_extractiveness(C, BaseEps),
    constraint_indexing:extractiveness_for_agent(C, Context, Chi),
    get_raw_suppression(C, Supp),
    classify_from_metrics(C, BaseEps, Chi, Supp, Context, piton), !.
is_piton(_C, _Context, fail).

% ============================================================================
% SHARED THRESHOLD CLASSIFICATION (Single Source of Truth)
% ============================================================================
% Categorical: Stalk computation — threshold logic evaluating the presheaf at each context
% classify_from_metrics(+C, +BaseEps, +Chi, +Supp, +Context, -Type)
%
% Given pre-computed metrics, determines classification.
% This is the CANONICAL threshold logic — all modules delegate here.
% C needed for structural property lookups (coordination, enforcement, theater).
%
% Priority: Mountain > Piton(dead-coordination) > Snare > Scaffold > Rope >
%           Tangled Rope > Piton(fallback) > Naturalized > unknown
%
% TWO-HUB ARCHITECTURE:
%   Classification variation across observers originates from TWO independent hubs:
%
%   Hub 1 — Power-scaling sigmoid (constraint_indexing.pl:231-238)
%     derive_directionality/3 → sigmoid_f/2 → χ = ε × f(d) × σ(S)
%     Drives: snare Chi gate, tangled_rope Chi gate, rope Chi gate,
%             scaffold Chi ceiling, piton Chi ceiling.
%     Source of variation: different observer positions yield different d values,
%     producing different χ values that cross different threshold gates.
%
%   Hub 2 — Effective immutability table (constraint_indexing.pl:151-177)
%     effective_immutability(TimeHorizon, ExitOptions) → mountain | rope
%     Drives: mountain gate (requires immutability = mountain),
%             rope gate (requires immutability = rope OR emerges_naturally),
%             snare_immutability_check (cross-stalk: ANY context sees rope).
%     Source of variation: different time/exit positions yield different
%     mutability perceptions, independently of power-scaling.
%
%   Hub interaction points:
%     - Mountain gate: a PURE Hub-2 type — requires immutability = mountain (Hub 2) plus the RAW
%       ε/suppression gates (ε ≤ mountain_extractiveness_max, Supp ≤ mountain_suppression_ceiling,
%       emerges_naturally).  It does NOT check χ (Hub 1): clause classify_from_metrics/6 mountain
%       ignores _Chi.  This is intended — canonical spec docs/logic.md:644 "Mountains don't check χ …
%       they use raw ε and Supp directly" (natural laws affect everyone equally, so a power-indexed χ
%       is the wrong instrument).  [Corrected 2026-06-28, OQ-22: the prior text "requires BOTH low χ
%       AND immutability" forked from logic.md; code+spec agree, the comment was the stale fork.]
%     - snare_immutability_check/1: crosses stalk boundaries via Hub 2 to verify
%       that at least one standard context perceives changeability (rope)
%     - False mountains are excluded by the RAW ε/suppression gates (a heavily-extracting or
%       enforcement-requiring constraint fails ε ≤ max / Supp ≤ ceiling), NOT by a χ gate
%
%   Outside both hubs:
%     - Piton: uses theater_ratio, which is structurally fixed (not power-indexed).
%       Pitons appear in H^0 (global sections) — same type from every position.
%     - Boolean features (emerges_naturally, requires_active_enforcement,
%       has_coordination_function): structural facts, not observer-indexed.

% Categorical: Cross-stalk query (existential) — checks mutability across site points
%% snare_immutability_check(+Context)
%  Hub 2 interaction point: this predicate crosses stalk boundaries by
%  checking Hub 2 (effective_immutability) across ALL standard contexts.
%  This is where the two hubs interact most critically — Hub 1 (sigmoid)
%  may push Chi above the snare floor, but Hub 2 must confirm that the
%  constraint is perceived as changeable from at least one position.
%
%  The snare gate should only be blocked by STRUCTURAL immutability
%  (genuine mountains like gravity), not POWER-INDEXED immutability
%  (constraints that appear immutable from powerless but are changeable
%  from organized/institutional power levels).
%
%  A serf cannot individually abolish serfdom — it appears as immutable
%  as gravity from biographical/trapped perspective. But organized
%  collective action CAN change it, proving it is a snare, not a mountain.
%  Mountains are immutable at EVERY power level.
%
%  Fast path: if changeable from current perspective, pass immediately.
%  Slow path: if current perspective says mountain, check whether ANY
%  standard higher-power perspective sees changeability (rope).
snare_immutability_check(Context) :-
    constraint_indexing:effective_immutability_for_context(Context, rope), !.
snare_immutability_check(_Context) :-
    standard_context(AltCtx),
    constraint_indexing:effective_immutability_for_context(AltCtx, rope), !.

%% power_order(?PowerAtom, ?Rank)
%  Ascending power ordering used by snare_reform_threshold/2.
%  Lower rank = less power. Analytical is highest because it requires
%  systemic-level view to perceive changeability.
power_order(powerless,     1).
power_order(moderate,      2).
power_order(powerful,      3).
power_order(organized,     4).
power_order(institutional, 5).
power_order(analytical,    6).

%% snare_reform_threshold(+Context, -PowerLevel)
%  Returns the minimum power level at which effective immutability
%  transitions from mountain (unchangeable) to rope (changeable).
%
%  When the snare gate fires via power-indexed immutability (the
%  current context sees mountain but a higher-power context sees rope),
%  this predicate identifies WHERE on the power ladder the transition
%  happens. This is actionable: "requires organized collective action"
%  vs "requires institutional capture."
%
%  If changeable from the current perspective already, returns that
%  power level (the constraint isn't power-indexed immutable at all).
snare_reform_threshold(Context, PowerLevel) :-
    % Fast path: changeable from current perspective
    constraint_indexing:effective_immutability_for_context(Context, rope), !,
    Context = context(agent_power(PowerLevel), _, _, _).
snare_reform_threshold(Context, PowerLevel) :-
    % Walk standard contexts in ascending power order
    Context = context(agent_power(CurrentPower), _, _, _),
    power_order(CurrentPower, CurrentRank),
    % Find the lowest-rank standard context above current that sees rope
    standard_context(AltCtx),
    AltCtx = context(agent_power(AltPower), _, _, _),
    power_order(AltPower, AltRank),
    AltRank > CurrentRank,
    constraint_indexing:effective_immutability_for_context(AltCtx, rope), !,
    PowerLevel = AltPower.

%% scaffold_temporality_check(+C)
%  Soft temporality gate: explicit sunset clause is strongest signal,
%  but absence of enforcement requirement also qualifies (non-enforced
%  coordination is inherently scaffold-like, not tangled-rope-like).
scaffold_temporality_check(C) :-
    narrative_ontology:has_sunset_clause(C), !.
scaffold_temporality_check(C) :-
    \+ requires_active_enforcement(C).

%% natural_law_without_beneficiary(+C)
%  True when a constraint emerges naturally, requires no enforcement,
%  and has no identifiable AGENT-KIND beneficiary. Such constraints are
%  Mountains regardless of metric values — asymmetric impact is not
%  asymmetric extraction.
%
%  Reads agent_beneficiary/2, not raw constraint_beneficiary/2 (OQ-66,
%  2026-07-25). This predicate is agency-dependent by its own name: it
%  gates whether a beneficiary's presence counts as evidence of constructed
%  extraction (snare/tangled_rope blocks at :361 and :396, plus the MaxEnt
%  forbidden-features at maxent_classifier.pl:182,186). Ruling 63-A
%  (2026-06-05) settled that such consumers read the filtered view; a
%  proposition-kind beneficiary is a claim the constraint vindicates, not a
%  party that gains, so reading it as extraction evidence is exactly what
%  63-A prohibits. This was the last unmigrated instance of that class.
%
%  NOT "behaviourally free" — say it precisely. At cutover: ZERO OBSERVABLE
%  DIFF on six legs (five live + archives/datasets/kernel_v1), under
%  cache-cleared and MaxEnt-refitted arms, with a planted-flip fixture leg
%  proving the harness can see a change. But ONE PREDICATE-TRUTH FLIP did
%  occur, at maxwell_demon_impossibility (kernel_v1): its nlwb truth changes
%  under the two views and is downstream-invisible only because it classifies
%  rope in BOTH arms.
%
%  The no-op is STRUCTURAL on the five live legs (forced by registry_hits=0 —
%  no beneficiary fact carries a registered non-agent value, so the two views
%  are extensionally identical) and CONTINGENT on kernel_v1 (it holds because
%  one constraint's metrics land in rope territory). Forward statement:
%  *the first live constraint carrying a registered non-agent beneficiary with
%  snare-range metrics will classify differently than it would have
%  pre-cutover.* tests/fixtures/nlwb_controls/nlwb_ctl_nonagent_only is the
%  standing proof that the engine now behaves differently under the two views.
%
%  Evidence: audits/2026-07-25_oq66_nlwb_filter_cutover/ (RELEASE_NOTE.md for
%  the consumer surface). Enforced by tests/test_agent_beneficiary.pl (pipeline
%  gate _prolog_agency_gate).
natural_law_without_beneficiary(C) :-
    emerges_naturally(C),
    \+ requires_active_enforcement(C),
    \+ narrative_ontology:agent_beneficiary(C, _).

%% effective_theater_ratio(+C, +MetricName, -TR)
%  Reads the temporal theater_ratio threaded by classify_at_time/4 via nb_setval;
%  falls back to the static constraint_metric fact when called outside that context.
effective_theater_ratio(C, MetricName, TR) :-
    (   catch(nb_getval(classify_at_time_theater, tr(C, TR)), _, fail)
    ->  true
    ;   narrative_ontology:constraint_metric(C, MetricName, TR)
    ).

%% coordination_dead(+C)
%  True when coordination vitality is declared dead or degrading.
%  Degrading pitons behave like terminal pitons (diagnostic evidence:
%  mean epsilon 0.66 for both, vs 0.39 for transitional).
%  Default (no declaration): coordination assumed alive — falls through
%  to normal priority chain.
coordination_dead(C) :-
    narrative_ontology:coordination_vitality(C, dead).
coordination_dead(C) :-
    narrative_ontology:coordination_vitality(C, degrading).

% OQ-44 fail-close guard (2026-06-11): a non-numeric Supp is the `unknown`
% absence sentinel from get_raw_suppression/2 (or any future producer). Fail
% the whole classification rather than throw type_error in the comparisons
% below or, worse, classify on a fabricated number. number/1, never
% arithmetic, so it cannot itself throw.
classify_from_metrics(_C, _BaseEps, _Chi, Supp, _Context, _Type) :-
    \+ number(Supp), !, fail.

% FRESH-VARIABLE HEADS + UNIFY-AFTER-CUT (2026-08-17, the dr_type/3 idiom;
% audits/2026-08-17_bound_dispatch_hardening/). Every clause head below binds Type
% AFTER its cut, never in the head — so a caller with Type pre-bound cannot skip an
% earlier clause's commitment: the cascade runs in authored order and the bound atom
% is compared against the engine's own answer. Reverting any head to the atom form
% re-arms the bound-probe shape (build_discipline Pattern 7); gate row
% `dispatch head` (python/dispatch_head_check.py) goes RED on that revert.
classify_from_metrics(C, BaseEps, _Chi, Supp, Context, Type) :-
    config:param(mountain_suppression_ceiling, SuppCeil),
    Supp =< SuppCeil,
    config:param(mountain_extractiveness_max, MaxX),
    BaseEps =< MaxX,
    emerges_naturally(C),
    constraint_indexing:effective_immutability_for_context(Context, mountain), !,
    Type = mountain.

% v7.0: Piton pre-check — dead coordination + high theater overrides extraction-based
% classification.  Fires before snare gate when coordination vitality is explicitly
% declared dead/degrading.  Without declaration, falls through to normal priority chain.
% Does NOT check Chi or suppression: a dead-coordination constraint with high theater
% is a piton regardless of extraction level.  Epsilon > 0.10 floor retained to prevent
% zero-extraction mountains from misclassifying.
classify_from_metrics(C, BaseEps, _Chi, _Supp, _Context, Type) :-
    coordination_dead(C),
    config:param(piton_epsilon_floor, EpsFloor),
    BaseEps > EpsFloor,
    config:param(theater_metric_name, TheaterMetricName),
    effective_theater_ratio(C, TheaterMetricName, TR),
    config:param(piton_theater_floor, TRFloor),
    TR >= TRFloor, !,
    Type = piton.

classify_from_metrics(C, BaseEps, Chi, Supp, Context, Type) :-
    \+ natural_law_without_beneficiary(C),            % Block snare for natural laws
    config:param(snare_chi_floor, ChiFloor),
    Chi >= ChiFloor,
    config:param(snare_epsilon_floor, EpsFloor),
    BaseEps >= EpsFloor,
    config:param(snare_suppression_floor, SuppFloor),
    Supp >= SuppFloor,
    snare_immutability_check(Context), !,
    Type = snare.

classify_from_metrics(C, _BaseEps, Chi, _Supp, _Context, Type) :-
    config:param(scaffold_extraction_ceil, MaxX),
    Chi =< MaxX,
    narrative_ontology:has_coordination_function(C),
    % OQ-94 row-1 gate (ruled 2026-06-10): a constraint whose gains demonstrably
    % accrue to a seat must not certify as benign scaffold — if it genuinely
    % coordinates, tangled_rope is the cell that says so. Computed capture only
    % (authored gain_flow); absent surface changes nothing (fail-closed).
    % Maxent mirror: boolean_spec(scaffold, constraint_captured, forbidden) —
    % same-commit congruence rule.
    \+ narrative_ontology:constraint_captured(C),
    scaffold_temporality_check(C),
    config:param(theater_metric_name, TheaterMetricName),
    \+ (narrative_ontology:constraint_metric(C, TheaterMetricName, TR), TR > 0.70), !,
    Type = scaffold.

classify_from_metrics(C, BaseEps, Chi, _Supp, Context, Type) :-
    config:param(rope_chi_ceiling, ChiCeil),
    Chi =< ChiCeil,
    % v6.0: When Chi =< 0, agent is a net beneficiary — skip base extraction gate.
    % Negative effective extraction means the constraint is experienced as
    % coordination infrastructure regardless of how high the raw base is.
    (Chi =< 0 -> true ; config:param(rope_epsilon_ceiling, EpsCeil), BaseEps =< EpsCeil),
    (   constraint_indexing:effective_immutability_for_context(Context, rope)
    ;   emerges_naturally(C)  % Domain-invariant: bypass power-indexed immutability
    ), !,
    Type = rope.

classify_from_metrics(C, BaseEps, Chi, Supp, _Context, Type) :-
    \+ natural_law_without_beneficiary(C),            % Block tangled_rope for natural laws
    config:param(tangled_rope_chi_floor, ChiFloor),
    config:param(tangled_rope_chi_ceil, ChiCeil),
    Chi > ChiFloor,   % STRICT (OQ-37 Move 1): rope owns χ=0.35 (χ ≤ ceiling); TR owns (0.35,0.90].
    Chi =< ChiCeil,   % Strict floor keeps the χ partition single-valued at the rope/TR seam.
    config:param(tangled_rope_epsilon_floor, EpsFloor),
    BaseEps >= EpsFloor,
    config:param(tangled_rope_suppression_floor, MinS),
    Supp >= MinS,
    requires_active_enforcement(C),
    narrative_ontology:has_coordination_function(C),
    narrative_ontology:has_asymmetric_extraction(C), !,
    Type = tangled_rope.

classify_from_metrics(C, BaseEps, Chi, _Supp, _Context, Type) :-
    config:param(piton_extraction_ceiling, XCeil),
    Chi =< XCeil,
    config:param(piton_epsilon_floor, EpsFloor),
    BaseEps > EpsFloor,
    config:param(theater_metric_name, TheaterMetricName),
    effective_theater_ratio(C, TheaterMetricName, TR),
    config:param(piton_theater_floor, TRFloor),
    TR >= TRFloor, !,
    Type = piton.

% Naturalized: high structural extraction (ε > rope ceiling) compressed below
% detection threshold (χ < tangled_rope floor) by power scaling.  This is the
% primary substrate for false_summit rhetoric — see dr_claim_mismatch/4 Type 1.
classify_from_metrics(_C, BaseEps, Chi, _Supp, _Context, Type) :-
    config:param(rope_epsilon_ceiling, EpsCeil),
    BaseEps > EpsCeil,
    config:param(tangled_rope_chi_floor, ChiFloor),
    Chi < ChiFloor, !,
    Type = naturalized.

classify_from_metrics(_C, _BaseEps, _Chi, _Supp, _Context, Type) :-
    Type = unknown.

% ============================================================================
% CANONICAL TYPE DETERMINATION (INDEXED)
% ============================================================================

% ----------------------------------------------------------------------------
% Primary Classification: dr_type/3
% ----------------------------------------------------------------------------
% Categorical: Presheaf evaluation — computes local truth value from Omega at a point of the site
% Determines constraint type FROM A SPECIFIC CONTEXT
% Integrates: (1) Metric-based classification, (2) Structural signatures

dr_type(C, Context, Type) :-
    % Validate context
    constraint_indexing:valid_context(Context),

    % First: Try metric-based classification with power scaling
    metric_based_type_indexed(C, Context, MetricType),

    % Second: Check if structural signature overrides
    % IMPORTANT: Use fresh variable FinalType to prevent pre-bound Type
    % from leaking into resolve_modal_signature_conflict head unification,
    % which would bypass override clauses and fall through to the identity
    % fallback. Unify with caller's Type AFTER computation completes.
    signature_detection:integrate_signature_with_modal(C, MetricType, FinalType),
    !,
    Type = FinalType.

dr_type(_C, _Context, unknown).

% ----------------------------------------------------------------------------
% dr_type_with_d/4 — dr_type with EXPLICIT directionality (OQ-83 step 3)
% ----------------------------------------------------------------------------
% Same chain as dr_type/3 (metric classification via classify_from_metrics/6,
% then signature integration), with the caller supplying d instead of the
% atom-keyed derivation. χ comes from extractiveness_for_agent_d/4.
% DOCUMENTED DIFFERENCE from dr_type/3: skips resolve_coalition_power — the
% caller owns d and any power resolution (the per-stakeholder path resolves
% neither; a stakeholder's power atom is authored, not coalition-upgraded).

dr_type_with_d(C, Context, D, Type) :-
    constraint_indexing:valid_context(Context),
    base_extractiveness(C, BaseEps),
    constraint_indexing:extractiveness_for_agent_d(C, Context, D, Chi),
    get_raw_suppression(C, Supp),
    classify_from_metrics(C, BaseEps, Chi, Supp, Context, MetricType),
    signature_detection:integrate_signature_with_modal(C, MetricType, FinalType),
    !,
    Type = FinalType.
dr_type_with_d(_C, _Context, _D, unknown).

% ----------------------------------------------------------------------------
% Metric-Based Classification (Indexed) - Helper
% ----------------------------------------------------------------------------
% Delegates to classify_from_metrics/6 (Single Source of Truth).

metric_based_type_indexed(C, Context, Type) :-
    base_extractiveness(C, BaseEps),
    constraint_indexing:extractiveness_for_agent(C, Context, Chi),
    get_raw_suppression(C, Supp),
    classify_from_metrics(C, BaseEps, Chi, Supp, Context, Type).

% ============================================================================
% BACKWARD COMPATIBILITY LAYER
% ============================================================================

% ----------------------------------------------------------------------------
% Legacy dr_type/2 - Defaults to Analytical Context
% ----------------------------------------------------------------------------

dr_type(C, Type) :-
    constraint_indexing:default_context(Ctx),
    dr_type(C, Ctx, Type).

% ============================================================================
% ACTION ROUTING (INDEXED)
% ============================================================================

% ----------------------------------------------------------------------------
% Primary Action Router: dr_action/3
% ----------------------------------------------------------------------------
% Recommends action based on constraint type FROM SPECIFIC CONTEXT

dr_action(C, Context, accept) :-
    dr_type(C, Context, mountain), !.

dr_action(C, Context, maintain) :-
    dr_type(C, Context, rope), !.

dr_action(C, Context, reform) :-
    dr_type(C, Context, tangled_rope), !.

dr_action(C, Context, cut) :-
    dr_type(C, Context, snare), !.

dr_action(C, Context, monitor_sunset) :-
    dr_type(C, Context, scaffold), !.

dr_action(C, Context, bypass) :-
    dr_type(C, Context, piton), !.

dr_action(C, Context, investigate_naturalization) :-
    dr_type(C, Context, naturalized), !.

dr_action(_C, _Context, investigate).

% ----------------------------------------------------------------------------
% Legacy dr_action/2 - Defaults to Analytical Context
% ----------------------------------------------------------------------------

dr_action(C, Action) :-
    constraint_indexing:default_context(Ctx),
    dr_action(C, Ctx, Action).

% ============================================================================
% ERROR DETECTION (INDEXED)
% ============================================================================
% Coverage gap fix (abductive engine finding): 88 constraints with multi-type
% Dirac orbits were invisible to perspectival_incoherence detection. Three
% root causes fixed below:
%
% 1. Stored-fact dependency: the old perspectival_incoherence clause queried
%    constraint_classification/3, which typically stores only 1-3 perspectives
%    per constraint. gauge_orbit/2 computes types on-the-fly via dr_type/3
%    across all 4 standard contexts. Fix: match gauge_orbit methodology.
%
% 2. Cut isolation: claim-vs-reality clauses (false_summit, snare_as_rope,
%    piton_as_snare) used cuts that prevented perspectival_incoherence from
%    firing for the same constraint when ErrorType was unbound. Fix: delegate
%    claim mismatches to a helper predicate so cuts are local.
%
% 3. Analytical context exclusion: perspectival_incoherence excluded context
%    pairs involving the analytical observer, but gauge_orbit/2 includes all
%    4 standard contexts. 87/88 coverage-gap constraints have variance between
%    non-analytical contexts, so this was not the primary blocker, but
%    excluding a calibrated observer position was over-conservative. Fix:
%    include all standard contexts (matching gauge_orbit/2).

% ----------------------------------------------------------------------------
% Route 1: Claim-vs-Reality Mismatches (delegated for cut isolation)
% ----------------------------------------------------------------------------

dr_mismatch(C, Context, ErrorType, Severity) :-
    dr_claim_mismatch(C, Context, ErrorType, Severity).

% ----------------------------------------------------------------------------
% Route 2: Perspectival Incoherence (independent of claim mismatches)
% ----------------------------------------------------------------------------
% Same constraint classified differently across standard observer positions.
% This is NOT an error but a FEATURE — it indicates indexical relativity.
%
% Computes classifications on the fly via dr_type/3 across standard_context/1,
% matching gauge_orbit/2 methodology. All 4 standard contexts are included.

dr_mismatch(C, perspectival_gap(Type1, Ctx1, Type2, Ctx2),
            perspectival_incoherence, informational) :-
    standard_context(Ctx1),
    standard_context(Ctx2),
    Ctx1 = context(agent_power(P1), _, _, _),
    Ctx2 = context(agent_power(P2), _, _, _),
    P1 @< P2,
    dr_type(C, Ctx1, Type1),
    dr_type(C, Ctx2, Type2),
    Type1 \= Type2.

% ----------------------------------------------------------------------------
% Claim-vs-Reality Helper (cuts are local to this predicate)
% ----------------------------------------------------------------------------

% Type 1: False Mountain (Indexed)
% Claimed as Mountain but ISN'T from this context.
% Naturalized constraints are the primary vector: extraction so structurally
% pervasive it registers as ambient background, letting a false Mountain claim
% go unchallenged from lower-power positions.  See classify_from_metrics/6.
%
% Context is ENUMERATED over the standard observer site (like the perspectival_gap
% clause above) so this fires once per observer context from which the mountain-claim
% fails, locating the break. The earlier form `is_mountain(C, Context, fail)` was a vacuous
% gate: is_mountain/3 clause 2 (`is_mountain(_,_,fail)`) is an unconditional catch-all,
% so it succeeded for every mountain-claimer (even genuine mountains) and never ran the
% test — and with Context unbound it left the reported seat unbound.
%
% The test negates dr_type/3 (the post-signature authoritative classification), NOT the
% metric-level is_mountain/3. Evidence forced this: is_mountain (classify_from_metrics,
% pre-signature) returns non-mountain at the moderate/institutional power seats for ALL
% mountain-claimers — a power-scaling artifact (χ = ε·f(d)·σ(S) shifts the mid-power
% contexts off the mountain band) that the signature layer then restores in dr_type for
% genuine mountains.
% Negating is_mountain therefore flags every claimer, including genuine mountains; negating
% dr_type flags only constraints whose authoritative classification actually departs from
% the mountain claim. dr_type does not depend on dr_mismatch, so there is no recursion.
% DISCRIMINATED SEVERITY (OQ-128, 2026-06-17). The type_1 `severe` was OVERLOADED:
% it fired identically on (a) the engine degrading a mountain-claim to SNARE — a
% high-extraction false summit, a real defect — and (b) degrading it to rope/other
% — the arc's UNIVERSAL non-diagnostic degradation of genuine low-ε mountains (the
% same artifact that made natural_law a free retirement). Witnessed clean ε gap in
% the mountain-claimed population: snare-at-seat ε≥0.50, rope-at-seat ε≤0.25, nothing
% between, KILL=0 across six corpora (~7,000 constraints). So discriminate:
%   degrade→snare  : SEVERE  (withhold — real false summit, RED floor stays)
%   degrade→other  : informational (routes via the sink, NO headline floor — the
%                    non-diagnostic artifact is flagged for review, not certified RED).
% Kill condition for this split: a future corpus authoring a mountain-claimed
% snare-at-seat at 0.25 < ε < 0.50 (a middle-ε case) breaks the clean gap and the
% discriminant needs a judgment call — re-run the χ-decomposition when a new corpus
% lands (OQ-128 record). `informational` raises no floor (severity_floor/2 is closed
% on severe→red, moderate→yellow); the sink still records the diff in provenance.
dr_claim_mismatch(C, Context, type_1_false_summit, severe) :-
    narrative_ontology:constraint_claim(C, mountain),
    standard_context(Context),
    dr_type(C, Context, snare).
dr_claim_mismatch(C, Context, type_1_false_summit, informational) :-
    narrative_ontology:constraint_claim(C, mountain),
    standard_context(Context),
    dr_type(C, Context, ActualType),
    ActualType \= mountain,
    ActualType \= snare.

% Type 3: Snare Misidentified as Rope (Indexed)
% Claimed as Rope but is actually Snare from this context.
% OQ-50 OPEN-2: enumerate standard_context/1 (like type_1) and drop the cut, so
% the break is located per observer seat and an unbound-Context caller gets the
% per-seat list instead of a mis-bound single solution at a non-standard context.
% The legacy dr_mismatch/3 path binds Context=default_context (== the analytical
% standard_context), so standard_context(Context) there succeeds exactly once and
% the /3 path stays single-solution.
dr_claim_mismatch(C, Context, type_3_snare_as_rope, severe) :-
    narrative_ontology:constraint_claim(C, rope),
    standard_context(Context),
    is_snare(C, Context, snare).

% Type 5: Piton Misidentified as Snare (Indexed)
% Claimed as Snare but is actually Piton from this context. OQ-50 OPEN-2: same
% per-context enumeration as type_3 (lead with standard_context(Context), drop the cut).
dr_claim_mismatch(C, Context, type_5_piton_as_snare, moderate) :-
    narrative_ontology:constraint_claim(C, theater_ratio, TR), TR >= 0.70,
    standard_context(Context),
    is_piton(C, Context, piton).

% ----------------------------------------------------------------------------
% Legacy dr_mismatch/3 - Defaults to Analytical Context
% ----------------------------------------------------------------------------

dr_mismatch(C, ErrorType, Severity) :-
    constraint_indexing:default_context(Ctx),
    dr_mismatch(C, Ctx, ErrorType, Severity).
% Perspectival incoherence uses perspectival_gap/4 as its Context arg,
% which cannot unify with a bound context term. Expose it via /3 directly.
dr_mismatch(C, perspectival_incoherence, informational) :-
    dr_mismatch(C, _, perspectival_incoherence, informational).

% ============================================================================
% STRUCTURAL SIGNATURE DETECTION
% ============================================================================

%% dr_signature(+Constraint, -Signature)
%  Detects structural signature: false_natural_law | coupling_invariant_rope |
%  constructed_constraint | ambiguous
%
%  NOTE: Signatures are NOT indexed - they represent the constraint's
%        fundamental structure, not perspectival appearance

dr_signature(C, Signature) :-
    signature_detection:constraint_signature(C, Signature).

% ============================================================================
% PERSPECTIVAL GAP DETECTION (NEW)
% ============================================================================

%% perspectival_gap(+Constraint, -GapReport)
%  Detects when same constraint classifies differently across perspectives
%  Returns structured gap information for Omega generation

perspectival_gap(C, gap(Type1, Ctx1, Type2, Ctx2, PowerDelta)) :-
    % OQ-109 Phase B / A3 (2026-06-12): COMPUTED over the standard observer
    % site (dr_type/3 across standard_context/1 — same methodology as
    % dr_mismatch's perspectival_incoherence clause above). Formerly read the
    % authored constraint_classification/3 table, which Phase C retires.
    % Zero call sites at migration time (witnessed:
    % audits/2026-06-11_oq109_phase_b/b3_pgap_zero_caller_witness.out);
    % API kept per R1 — the computed perceived-vs-real gap is the surviving
    % object. Gap shape now reflects computed types at canonical seats, not
    % authored cells, so the report is seat-stable across Phase C.
    standard_context(Ctx1),
    standard_context(Ctx2),
    Ctx1 = context(agent_power(P1), _, _, _),
    Ctx2 = context(agent_power(P2), _, _, _),

    % Must be non-analytical, differing in power
    P1 \= analytical,
    P2 \= analytical,
    P1 \= P2,

    % Compute both types; must differ
    dr_type(C, Ctx1, Type1),
    dr_type(C, Ctx2, Type2),
    Type1 \= Type2,

    % Calculate power delta using directionality (v5.0)
    constraint_indexing:canonical_d_for_power(P1, D1),
    constraint_indexing:canonical_d_for_power(P2, D2),
    PowerDelta is abs(D1 - D2),
    !.

% ============================================================================
% INDEXICAL ANALYSIS UTILITIES (NEW)
% ============================================================================

%% cross_context_analysis(+Constraint, -Analysis)
%  Analyzes how constraint appears across standard contexts
%  Useful for validation and debugging

cross_context_analysis(C, Analysis) :-
    findall(
        context_result(Ctx, Type),
        (standard_context(Ctx),
         dr_type(C, Ctx, Type)),
        Results
    ),
    Analysis = cross_context(C, Results).

% Standard contexts for testing
standard_context(context(agent_power(powerless), 
                        time_horizon(biographical), 
                        exit_options(trapped), 
                        spatial_scope(local))).

standard_context(context(agent_power(moderate),
                        time_horizon(biographical),
                        exit_options(mobile),
                        spatial_scope(national))).

standard_context(context(agent_power(institutional), 
                        time_horizon(generational), 
                        exit_options(arbitrage), 
                        spatial_scope(national))).

standard_context(context(agent_power(analytical), 
                        time_horizon(civilizational), 
                        exit_options(analytical), 
                        spatial_scope(global))).

% ============================================================================
% VERSION & COMPATIBILITY INFO
% ============================================================================

/*
VERSION HISTORY:
v4.0 (2025-01-17):
  - BREAKING: dr_type/3 is now primary API (added Context)
  - NEW: Full indexical relativity integration
  - NEW: Power-scaled extractiveness in all classifications
  - NEW: Perspectival gap detection
  - NEW: dr_action/3, dr_mismatch/4 (indexed versions)
  - CHANGED: All classification uses effective_extractiveness
  - MAINTAIN: Backward compatibility via dr_type/2, dr_action/2

v3.2:
  - Added structural signature integration
  - Signature overrides metric-based classification

v3.1:
  - Consolidated namespace
  - Added piton detection

v3.0:
  - Initial metric-based classification

MIGRATION GUIDE v3.x → v4.0:
  Old: dr_type(constraint, Type)
  New: dr_type(constraint, Context, Type)
  
  For backward compat, old form still works (uses analytical context).
  
  To get indexed classification:
    constraint_indexing:default_context(Ctx),  % or build custom context
    dr_type(constraint, Ctx, Type)
*/
