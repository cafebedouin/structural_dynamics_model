% ============================================================================
% CONSTRAINT STORY: vatican_ii_authority__continuity_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_vatican_ii_authority__continuity_reading, []).

:- use_module(constraint_indexing).
:- use_module(domain_priors).
:- use_module(narrative_ontology).

% --- Constraint Identity Rule (DP-001: ε-Invariance) ---
% Each constraint story must have a single, stable base extractiveness (ε).
% If changing the observable used to evaluate this constraint would change ε,
% you are looking at two distinct constraints. Write separate .pl files for
% each, link them with affects_constraint/2, and document the relationship
% in both files' narrative context sections.
%
% The context tuple is CLOSED at arity 4: (P, T, E, S).
% Do not add measurement_basis, beneficiary/victim, or any other arguments.
% Linter Rule 23 enforces context/4.
%
% See: epsilon_invariance_principle.md

% --- Namespace Hooks (Required for loading) ---
:- multifile
    domain_priors:base_extractiveness/2,
    domain_priors:suppression_score/2,
    domain_priors:theater_ratio/2,
    domain_priors:requires_active_enforcement/1,
    narrative_ontology:has_sunset_clause/1,
    narrative_ontology:interval/3,
    narrative_ontology:measurement/5,
    narrative_ontology:constraint_metric/3,
    narrative_ontology:constraint_beneficiary/2,
    narrative_ontology:constraint_victim/2,
    narrative_ontology:constraint_claim/2,
    narrative_ontology:constraint_vindicates/2,
    narrative_ontology:affects_constraint/2,
    narrative_ontology:coordination_type/2,
    constraint_indexing:constraint_classification/3,
    narrative_ontology:constraint_stakeholder/7,
    narrative_ontology:stakeholder_secondary_role/3,
    narrative_ontology:disappearance_verdict/2,
    narrative_ontology:founding_problem_status/2,
    narrative_ontology:stakeholder_gain_flow/2,
    narrative_ontology:fixing_cost_class/2,
    narrative_ontology:omega_variable/3,
    narrative_ontology:cs_story_uid/2,
    narrative_ontology:cs_kernel_codification/2,
    narrative_ontology:cs_authority_grounding/2,
    narrative_ontology:cs_interpretation_layer_present/1,
    narrative_ontology:cs_kernel_id/2,
    narrative_ontology:cs_reading_relation/3,
    narrative_ontology:cs_axiom/3,
    narrative_ontology:cs_axiom_status/2,
    narrative_ontology:cs_axiom_grounding/3,
    narrative_ontology:cs_reference_frame/2,
    narrative_ontology:cs_drift_state/3,
    narrative_ontology:cs_created_at/2,
    narrative_ontology:epsilon_provenance/5,
    narrative_ontology:human_readable/2,
    narrative_ontology:topic_domain/2.

/* ==========================================================================
   1. NARRATIVE CONTEXT
   ========================================================================== */

/**
 * CONSTRAINT IDENTIFICATION
 *   constraint_id: vatican_ii_authority__continuity_reading
 *   human_readable: Vatican II Continuity Hermeneutic and Post-Conciliar Magisterial Authority
 *   domain: theology/ecclesiology/religious_authority
 *
 * SUMMARY:
 *   The constraint is the authoritative interpretation that Vatican II's
 *   sixteen documents represent organic doctrinal development in continuity
 *   with tradition, so that post-conciliar reforms are legitimate expressions
 *   of an unchanging deposit of faith. The story models the post-conciliar
 *   settlement over six decades (interval 0-60): the initial claim of
 *   continuity, the institutional enforcement of reformed liturgy and
 *   teaching, and the sustained contest over whether continuity is
 *   demonstrated or asserted. The constraint is not the conciliar texts alone
 *   but the magisterial and theological apparatus that reads them as
 *   continuous and administers the consequences.
 *
 * KEY AGENTS:
 *   - magisterial_interpreters: Primary agenda setter (institutional/arbitrage) - adjudicates continuity and administers enforcement
 *   - progressive_reformers: Primary beneficiary (organized/constrained) - gains legitimacy for reforms
 *   - traditionalist_catholics: Primary payer (organized/identity_locked) - bears canonical and social costs of dissent
 *   - diocesan_bureaucracy: Secondary beneficiary and local administrator (organized/mobile)
 *   - council_fathers: Originary agenda setters (organized/analytical) - their texts are the kernel
 *   - lay_faithful: Mixed beneficiary/payer (moderate/constrained) - receives renewal and bears disruption
 *   - historical_theologians: Analytical observers (moderate/analytical) - reconstruct evidence without collecting or paying
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(vatican_ii_authority__continuity_reading, 0.41).
domain_priors:suppression_score(vatican_ii_authority__continuity_reading, 0.47).
domain_priors:theater_ratio(vatican_ii_authority__continuity_reading, 0.38).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(vatican_ii_authority__continuity_reading, extractiveness, 0.41).
narrative_ontology:constraint_metric(vatican_ii_authority__continuity_reading, suppression_requirement, 0.47).
narrative_ontology:constraint_metric(vatican_ii_authority__continuity_reading, theater_ratio, 0.38).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(vatican_ii_authority__continuity_reading, accessibility_collapse, 0.52).
narrative_ontology:constraint_metric(vatican_ii_authority__continuity_reading, resistance, 0.58).

% --- Constraint claim ---
narrative_ontology:constraint_claim(vatican_ii_authority__continuity_reading, tangled_rope).
narrative_ontology:human_readable(vatican_ii_authority__continuity_reading, "Vatican II Continuity Hermeneutic and Post-Conciliar Magisterial Authority").
narrative_ontology:topic_domain(vatican_ii_authority__continuity_reading, "theology/ecclesiology/religious_authority").

domain_priors:requires_active_enforcement(vatican_ii_authority__continuity_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(vatican_ii_authority__continuity_reading, 'c9e59574-be36-4055-9628-063c4bcab78a').
narrative_ontology:cs_kernel_codification('c9e59574-be36-4055-9628-063c4bcab78a', fixed_text).
narrative_ontology:cs_authority_grounding('c9e59574-be36-4055-9628-063c4bcab78a', lineage).
narrative_ontology:cs_interpretation_layer_present('c9e59574-be36-4055-9628-063c4bcab78a').
narrative_ontology:cs_reading_relation('c9e59574-be36-4055-9628-063c4bcab78a', vatican_ii_authority__rupture_reading, forecloses).
narrative_ontology:cs_reading_relation('c9e59574-be36-4055-9628-063c4bcab78a', vatican_ii_authority__composite_overdetermination_reading, forecloses).
narrative_ontology:cs_axiom('c9e59574-be36-4055-9628-063c4bcab78a', foundational, deposit_of_faith_develops_without_reversal).
narrative_ontology:cs_axiom_status(deposit_of_faith_develops_without_reversal, holdable).
narrative_ontology:cs_axiom_grounding('c9e59574-be36-4055-9628-063c4bcab78a', deposit_of_faith_develops_without_reversal, theological).
narrative_ontology:cs_axiom('c9e59574-be36-4055-9628-063c4bcab78a', foundational, conciliar_ambiguities_resolve_through_tradition).
narrative_ontology:cs_axiom_status(conciliar_ambiguities_resolve_through_tradition, holdable).
narrative_ontology:cs_axiom_grounding('c9e59574-be36-4055-9628-063c4bcab78a', conciliar_ambiguities_resolve_through_tradition, conventional).
narrative_ontology:cs_reference_frame('c9e59574-be36-4055-9628-063c4bcab78a', conciliar_texts_within_living_tradition).
narrative_ontology:cs_drift_state('c9e59574-be36-4055-9628-063c4bcab78a', post_conciliar_reception, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('c9e59574-be36-4055-9628-063c4bcab78a', '').
narrative_ontology:cs_kernel_id(vatican_ii_authority__continuity_reading, vatican_ii_authority).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(vatican_ii_authority__continuity_reading, progressive_reformers).
narrative_ontology:constraint_beneficiary(vatican_ii_authority__continuity_reading, magisterial_interpreters).
narrative_ontology:constraint_beneficiary(vatican_ii_authority__continuity_reading, diocesan_bureaucracy).
narrative_ontology:constraint_victim(vatican_ii_authority__continuity_reading, traditionalist_catholics).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(vatican_ii_authority__continuity_reading, lay_faithful).
narrative_ontology:constraint_victim(vatican_ii_authority__continuity_reading, lay_faithful).
narrative_ontology:constraint_vindicates(vatican_ii_authority__continuity_reading, hermeneutic_of_continuity).
narrative_ontology:constraint_vindicates(vatican_ii_authority__continuity_reading, immutable_deposit_of_faith).
narrative_ontology:constraint_vindicates(vatican_ii_authority__continuity_reading, magisterial_authority_over_interpretation).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% The papacy, doctrinal congregations, and curial offices define what counts as continuity, approve reform documents, and discipline dissent. They hold the authority to declare a text compatible with tradition and can change enforcement. They collect legitimacy and administrative control, while remaining bound by their own prior pronouncements.
narrative_ontology:constraint_stakeholder(vatican_ii_authority__continuity_reading, magisterial_interpreters, agenda_setter,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(vatican_ii_authority__continuity_reading, magisterial_interpreters, beneficiary).

% Theologians, clerical reformers, and lay movements who promoted the council's changes. They cite the continuity reading to defend reforms as legitimate development. They gain legitimacy and institutional space, but remain dependent on magisterial approval and cannot unilaterally secure their interpretation.
narrative_ontology:constraint_stakeholder(vatican_ii_authority__continuity_reading, progressive_reformers, beneficiary,
    organized, biographical, constrained, global).

% Diocesan offices, liturgical commissions, and seminary administrators implement the reforms. They gain expanded administrative scope and control over parishes and schools. Their position is relatively mobile because they can adjust to whichever interpretive line prevails, but their local authority depends on the continuity settlement holding.
narrative_ontology:constraint_stakeholder(vatican_ii_authority__continuity_reading, diocesan_bureaucracy, beneficiary,
    organized, biographical, mobile, regional).
narrative_ontology:stakeholder_secondary_role(vatican_ii_authority__continuity_reading, diocesan_bureaucracy, agenda_setter).

% Communities attached to the pre-conciliar liturgy and doctrinal formulations. They bear canonical restrictions, unstable access to the old rite, and social marginalization when they contest the continuity narrative. Their objection is treated as dissent rather than an authorized reading. Some have negotiated limited access; others remain outside ordinary structures. Their religious identity makes exit from the dispute costly.
narrative_ontology:constraint_stakeholder(vatican_ii_authority__continuity_reading, traditionalist_catholics, payer,
    organized, generational, identity_locked, global).
narrative_ontology:stakeholder_secondary_role(vatican_ii_authority__continuity_reading, traditionalist_catholics, excluded).

% The bishops assembled at Vatican II who authored the sixteen documents. Their texts are the kernel all parties cite. They are historical actors now; their intentions are reconstructed by later interpreters. They neither collect present rents nor bear present costs, but their authority is invoked to settle disputes.
narrative_ontology:constraint_stakeholder(vatican_ii_authority__continuity_reading, council_fathers, agenda_setter,
    organized, generational, analytical, global).

% Ordinary Catholics who receive the renewed liturgy, catechesis, and ecumenical posture. They gain intelligibility and participation in some areas, while bearing liturgical disruption, catechetical unevenness, and the burden of living with unresolved doctrinal disputes. Their exit is constrained by sacramental and communal ties.
narrative_ontology:constraint_stakeholder(vatican_ii_authority__continuity_reading, lay_faithful, beneficiary,
    moderate, biographical, constrained, global).
narrative_ontology:stakeholder_secondary_role(vatican_ii_authority__continuity_reading, lay_faithful, payer).

% Scholars who reconstruct the council's debates, textual history, and reception. They produce the evidence all parties use, but they do not collect from the settlement or bear its canonical costs. Their exit is analytical: they can revise their accounts without changing their ecclesial position.
narrative_ontology:constraint_stakeholder(vatican_ii_authority__continuity_reading, historical_theologians, observer,
    moderate, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(vatican_ii_authority__continuity_reading, magisterial_interpreters).
narrative_ontology:fixing_cost_class(vatican_ii_authority__continuity_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains ecclesial unity and doctrinal identity across substantial liturgical, ecumenical, and institutional change by presenting the changes as organic development of an unchanging deposit of faith.
% TRANSFER_FUNCTION: Moves interpretive authority and legitimating prestige toward magisterial interpreters and reform coalitions, while traditionalist communities transfer liturgical stability and canonical standing; ordinary Catholics transfer deference and receive a reformed ritual order.
% ABSENT_VOICES: Traditionalist Catholics, and some Eastern Catholic communities attached to inherited Liturgies, would object that continuity is asserted rather than demonstrated; they are present as dissenters but excluded from authoritative interpretation. Women and lay Catholics who object to the pace or direction of reform also lack formal interpretive seats.
% DISAPPEARANCE_RATIONALE: If the continuity hermeneutic vanished overnight, the magisterial authority that ratified the council's reforms would have to justify them as rupture or as an unresolved composite; liturgical, ecumenical, and institutional arrangements built on the continuity premise would be renegotiated, and traditionalist dissent would gain a different canonical status.
% FOUNDING_PROBLEM: How can the Church authorize substantial doctrinal, liturgical, and institutional change while maintaining its identity as guardian of an unchanging deposit of faith?
% FOUNDING_PROBLEM_CORROBORATION: The magisterium attests that the problem is live and that continuity is the authoritative solution; traditionalist critics attest the same problem but deny the solution; independent historians of doctrine and ecumenical observers attest the underlying problem of doctrinal development from outside the beneficiary set.
narrative_ontology:disappearance_verdict(vatican_ii_authority__continuity_reading, world_rearranges).
narrative_ontology:founding_problem_status(vatican_ii_authority__continuity_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(vatican_ii_authority__continuity_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(vatican_ii_authority__continuity_reading, 'none', 1).
narrative_ontology:epsilon_provenance(vatican_ii_authority__continuity_reading, 0.41, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(vatican_ii_authority__continuity_reading_tests).
:- end_tests(vatican_ii_authority__continuity_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.41: the arrangement redistributes authority, legitimacy, and administrative control more than material wealth, but the redistribution is real. Suppression is 0.47: canonical and social pressure against traditionalist dissent is substantial without being total. Theater is 0.38: continuity language does genuine hermeneutic work, yet it also legitimates reforms whose direction was often settled before the continuity argument was constructed. Accessibility collapse is 0.52 because traditionalist alternatives remain available in limited forms; resistance is 0.58 because traditionalist objection is sustained and organized. The measurement grid is shared across all three tracked metrics at every authored time point. The claimed type is authored independently of the metrics: tangled_rope reflects a judgment that a real coordination function and asymmetric extraction are both present.
 *
 * PERSPECTIVAL GAP:
 *   From the magisterial seat the constraint is stewardship of an unchanging deposit through legitimate development. From the progressive seat it is a warrant for reform that protects the council's authority. From the traditionalist seat the same structure operates as enforced reinterpretation under continuity rhetoric. From the lay seat it is mixed: renewed participation alongside liturgical and catechetical disruption. The engine computes per-seat classifications from power and exit; the authored claim does not adjudicate that divergence.
 *
 * DIRECTIONALITY LOGIC:
 *   Magisterial interpreters, progressive reformers, and diocesan bureaucracies are declared beneficiaries because they gain authority, legitimacy, or administrative scope. Traditionalist Catholics are declared victims because they bear canonical restrictions, loss of stable liturgical patrimony, and social marginalization; their identity-locked exit pushes them toward the target end. Lay faithful sit near symmetric: real benefits from reform plus real costs from disruption. Council fathers and historical theologians are analytical seats, neither collecting present rents nor paying present canonical costs.
 *
 * MANDATROPHY ANALYSIS:
 *   The continuity mandate is not clearly dead: the problem of doctrinal development remains live, which is why the founding-problem status is contested rather than dead. But enforcement of a single continuity account may have become partly inertial. Classifying the constraint as tangled_rope rather than rope keeps the asymmetric extraction visible; classifying it rather than snare preserves the genuine identity-coordination function. The omega on victim absence prevents the reading's self-report from settling the payer question.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_underdetermination,
    'Which reading of the Vatican II authority kernel is adequate: continuity, rupture, or composite overdetermination?',
    'Close textual analysis of all sixteen documents against the pre-conciliar magisterial corpus, plus reception history and authoritative magisterial interpretations.',
    'If continuity is not the adequate reading, the beneficiary/victim structure and extraction profile of this constraint shift toward the sibling readings.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_underdetermination, conceptual, 'This constraint is one reading of the Vatican II authority kernel; sibling readings are separate constraints.').

omega_variable(
    victim_absence_under_continuity,
    'Does the continuity reading truly produce no victims, as its own account claims, or does it relocate costs onto traditionalist communities?',
    'Comparative analysis of canonical penalties, liturgical access, and social marginalization before and after the council, controlling for traditionalist self-report.',
    'If costs are real, the constraint is at least a tangled rope with a payer seat; if not, it is closer to a rope with beneficiaries only.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(victim_absence_under_continuity, empirical, 'Whether the reading''s no-victim claim survives structural accounting.').

omega_variable(
    theater_vs_hermeneutic_function,
    'Is the continuity hermeneutic doing genuine coordination work, or is it largely post hoc legitimation for changes already enacted?',
    'Test whether continuity arguments predict or constrain reform decisions, or only rationalize them after the fact; compare with cases where continuity claims blocked reforms.',
    'High theater would support a piton or snare characterization; low theater supports tangled rope or rope.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(theater_vs_hermeneutic_function, conceptual, 'Whether continuity is functional coordination or retrospective legitimation.').

omega_variable(
    enforcement_mechanism_ambiguity,
    'Is the suppression borne by traditionalists primarily canonical, social, or internalized?',
    'Post-removal trajectory: observe whether traditionalist marginalization persists after canonical restrictions are lifted.',
    'If internalized, effective suppression is higher than the structural measure; if canonical, the constraint is more directly coercive.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(enforcement_mechanism_ambiguity, empirical, 'Structural versus internalized suppression in the traditionalist seat.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(vatican_ii_authority__continuity_reading, 0, 60).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(vatican_ii_continuity_tr_t0, vatican_ii_authority__continuity_reading, theater_ratio, 0, 0.1).
narrative_ontology:measurement(vatican_ii_continuity_tr_t10, vatican_ii_authority__continuity_reading, theater_ratio, 10, 0.16).
narrative_ontology:measurement(vatican_ii_continuity_tr_t20, vatican_ii_authority__continuity_reading, theater_ratio, 20, 0.22).
narrative_ontology:measurement(vatican_ii_continuity_tr_t30, vatican_ii_authority__continuity_reading, theater_ratio, 30, 0.28).
narrative_ontology:measurement(vatican_ii_continuity_tr_t40, vatican_ii_authority__continuity_reading, theater_ratio, 40, 0.32).
narrative_ontology:measurement(vatican_ii_continuity_tr_t50, vatican_ii_authority__continuity_reading, theater_ratio, 50, 0.35).
narrative_ontology:measurement(vatican_ii_continuity_tr_t60, vatican_ii_authority__continuity_reading, theater_ratio, 60, 0.38).

% Extraction over time
narrative_ontology:measurement(vatican_ii_continuity_be_t0, vatican_ii_authority__continuity_reading, base_extractiveness, 0, 0.18).
narrative_ontology:measurement(vatican_ii_continuity_be_t10, vatican_ii_authority__continuity_reading, base_extractiveness, 10, 0.24).
narrative_ontology:measurement(vatican_ii_continuity_be_t20, vatican_ii_authority__continuity_reading, base_extractiveness, 20, 0.31).
narrative_ontology:measurement(vatican_ii_continuity_be_t30, vatican_ii_authority__continuity_reading, base_extractiveness, 30, 0.36).
narrative_ontology:measurement(vatican_ii_continuity_be_t40, vatican_ii_authority__continuity_reading, base_extractiveness, 40, 0.39).
narrative_ontology:measurement(vatican_ii_continuity_be_t50, vatican_ii_authority__continuity_reading, base_extractiveness, 50, 0.4).
narrative_ontology:measurement(vatican_ii_continuity_be_t60, vatican_ii_authority__continuity_reading, base_extractiveness, 60, 0.41).

% Suppression requirement over time
narrative_ontology:measurement(vatican_ii_continuity_su_t0, vatican_ii_authority__continuity_reading, suppression_requirement, 0, 0.2).
narrative_ontology:measurement(vatican_ii_continuity_su_t10, vatican_ii_authority__continuity_reading, suppression_requirement, 10, 0.3).
narrative_ontology:measurement(vatican_ii_continuity_su_t20, vatican_ii_authority__continuity_reading, suppression_requirement, 20, 0.38).
narrative_ontology:measurement(vatican_ii_continuity_su_t30, vatican_ii_authority__continuity_reading, suppression_requirement, 30, 0.43).
narrative_ontology:measurement(vatican_ii_continuity_su_t40, vatican_ii_authority__continuity_reading, suppression_requirement, 40, 0.45).
narrative_ontology:measurement(vatican_ii_continuity_su_t50, vatican_ii_authority__continuity_reading, suppression_requirement, 50, 0.46).
narrative_ontology:measurement(vatican_ii_continuity_su_t60, vatican_ii_authority__continuity_reading, suppression_requirement, 60, 0.47).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(vatican_ii_authority__continuity_reading, identity_coordination).
narrative_ontology:affects_constraint(vatican_ii_authority__continuity_reading, vatican_ii_authority__rupture_reading).
narrative_ontology:affects_constraint(vatican_ii_authority__continuity_reading, vatican_ii_authority__composite_overdetermination_reading).

% DUAL FORMULATION NOTE:
% The Vatican II authority kernel decomposes into three linked readings: continuity, rupture, and composite overdetermination. They share the same referent - the council's authority and reception - but instantiate different constraints with different epsilon values. The continuity reading links to both siblings while the composite reading is downstream of the polarity dispute.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
