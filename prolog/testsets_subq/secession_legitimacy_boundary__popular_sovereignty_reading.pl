% ============================================================================
% CONSTRAINT STORY: secession_legitimacy_boundary__popular_sovereignty_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_secession_legitimacy_boundary__popular_sovereignty_reading, []).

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
 *   constraint_id: secession_legitimacy_boundary__popular_sovereignty_reading
 *   human_readable: Provincial Referendum Mandate against Federal Exit Control
 *   domain: political_economy/federalism/resource_politics
 *
 * SUMMARY:
 *   A resource-rich province's sovereigntist movement has won or nearly won a
 *   referendum on sovereignty, and the federal government has declined to
 *   treat the result as binding. The contested kernel is the
 *   secession-legitimacy boundary: under what conditions may a province leave
 *   a voluntary union? This story instantiates the popular sovereignty
 *   reading, which holds that the democratic majority inside the province is
 *   the ultimate sovereign and that a referendum result is self-legitimating.
 *   The extraction referent is the standing federal arrangement that
 *   conditions exit, assessed by this reading's own lights, not the
 *   referendum regime the reading would install. The reading is one of four
 *   linked in network.affects_constraints; the others locate authority in the
 *   constitutional text, in a measured injustice threshold, or in prior
 *   Indigenous treaty title.
 *
 * KEY AGENTS:
 *   - federal_government: administers the boundary and holds the fiscal capacity (institutional/arbitrage)
 *   - provincial_government: runs the referendum while depending on federal transfers (institutional/constrained)
 *   - provincial_sovereigntist_majority: the reading's target group, whose mandate binds no one federally (organized/constrained)
 *   - internal_minority_populations: protected by the boundary, outvoted inside the province (powerless/constrained)
 *   - indigenous_nations: excluded from both governments' claims, treaty holders with prior title (organized/identity_locked)
 *   - energy_and_mining_firms: gain from the common market, bear federal regulation (powerful/mobile)
 *   - net_recipient_provinces: fiscal beneficiaries of the transfer system (organized/mobile)
 *   - constitutional_tribunal: adjudicates the boundary without settling it (institutional/analytical)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(secession_legitimacy_boundary__popular_sovereignty_reading, 0.62).
domain_priors:suppression_score(secession_legitimacy_boundary__popular_sovereignty_reading, 0.5).
domain_priors:theater_ratio(secession_legitimacy_boundary__popular_sovereignty_reading, 0.36).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(secession_legitimacy_boundary__popular_sovereignty_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(secession_legitimacy_boundary__popular_sovereignty_reading, suppression_requirement, 0.5).
narrative_ontology:constraint_metric(secession_legitimacy_boundary__popular_sovereignty_reading, theater_ratio, 0.36).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(secession_legitimacy_boundary__popular_sovereignty_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(secession_legitimacy_boundary__popular_sovereignty_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(secession_legitimacy_boundary__popular_sovereignty_reading, tangled_rope).
narrative_ontology:human_readable(secession_legitimacy_boundary__popular_sovereignty_reading, "Provincial Referendum Mandate against Federal Exit Control").
narrative_ontology:topic_domain(secession_legitimacy_boundary__popular_sovereignty_reading, "political_economy/federalism/resource_politics").

domain_priors:requires_active_enforcement(secession_legitimacy_boundary__popular_sovereignty_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(secession_legitimacy_boundary__popular_sovereignty_reading, '471be5e1-b79b-42e1-8002-b53aa7469a3c').
narrative_ontology:cs_kernel_codification('471be5e1-b79b-42e1-8002-b53aa7469a3c', distributed).
narrative_ontology:cs_authority_grounding('471be5e1-b79b-42e1-8002-b53aa7469a3c', distributed).
narrative_ontology:cs_reading_relation('471be5e1-b79b-42e1-8002-b53aa7469a3c', secession_legitimacy_boundary__constitutional_impossibility_reading, forecloses).
narrative_ontology:cs_reading_relation('471be5e1-b79b-42e1-8002-b53aa7469a3c', secession_legitimacy_boundary__grievance_threshold_reading, coexists_with).
narrative_ontology:cs_reading_relation('471be5e1-b79b-42e1-8002-b53aa7469a3c', secession_legitimacy_boundary__treaty_primacy_reading, coexists_with).
narrative_ontology:cs_axiom('471be5e1-b79b-42e1-8002-b53aa7469a3c', foundational, provincial_majority_holds_ultimate_sovereignty).
narrative_ontology:cs_axiom_status(provincial_majority_holds_ultimate_sovereignty, holdable).
narrative_ontology:cs_axiom_grounding('471be5e1-b79b-42e1-8002-b53aa7469a3c', provincial_majority_holds_ultimate_sovereignty, deontological).
narrative_ontology:cs_axiom('471be5e1-b79b-42e1-8002-b53aa7469a3c', foundational, referendum_expression_self_legitimates).
narrative_ontology:cs_axiom_status(referendum_expression_self_legitimates, holdable).
narrative_ontology:cs_axiom_grounding('471be5e1-b79b-42e1-8002-b53aa7469a3c', referendum_expression_self_legitimates, conventional).
narrative_ontology:cs_reference_frame('471be5e1-b79b-42e1-8002-b53aa7469a3c', provincial_majority_sovereignty).
narrative_ontology:cs_drift_state('471be5e1-b79b-42e1-8002-b53aa7469a3c', contemporary_resource_politics, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('471be5e1-b79b-42e1-8002-b53aa7469a3c', '').
narrative_ontology:cs_kernel_id(secession_legitimacy_boundary__popular_sovereignty_reading, secession_legitimacy_boundary).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(secession_legitimacy_boundary__popular_sovereignty_reading, federal_government).
narrative_ontology:constraint_beneficiary(secession_legitimacy_boundary__popular_sovereignty_reading, net_recipient_provinces).
narrative_ontology:constraint_beneficiary(secession_legitimacy_boundary__popular_sovereignty_reading, internal_minority_populations).
narrative_ontology:constraint_victim(secession_legitimacy_boundary__popular_sovereignty_reading, provincial_sovereigntist_majority).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(secession_legitimacy_boundary__popular_sovereignty_reading, energy_and_mining_firms).
narrative_ontology:constraint_victim(secession_legitimacy_boundary__popular_sovereignty_reading, internal_minority_populations).
narrative_ontology:constraint_victim(secession_legitimacy_boundary__popular_sovereignty_reading, energy_and_mining_firms).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the constitutional order that determines whether a provincial referendum can produce exit. It collects transfer capacity and routes it onward to recipient provinces, sets carbon and pipeline rules that apply inside the province, and litigates to establish that a referendum is advisory rather than binding. It is not obliged to act on the result, and it can choose among negotiating, delaying, hardening, or conceding.
narrative_ontology:constraint_stakeholder(secession_legitimacy_boundary__popular_sovereignty_reading, federal_government, agenda_setter,
    institutional, generational, arbitrage, national).
narrative_ontology:stakeholder_secondary_role(secession_legitimacy_boundary__popular_sovereignty_reading, federal_government, beneficiary).

% Administers the province, drafts the referendum question, funds the campaign machinery, and claims a mandate from the result. Part of its budget depends on federal transfers and its major resource projects depend on federal approval, so it is split between representing the majority and preserving the fiscal relationship. Its realistic options are to escalate, to settle, or to lose office.
narrative_ontology:constraint_stakeholder(secession_legitimacy_boundary__popular_sovereignty_reading, provincial_government, agenda_setter,
    institutional, biographical, constrained, regional).

% A majority or near-majority of the provincial electorate supports a sovereignty referendum. It carries a net share of transfers to the federal centre and to recipient provinces, and its votes for exit do not oblige the federal government to act. It can vote, protest, or elect sovereigntist governments, but it cannot itself move the legal boundary; individual exit would mean leaving the province.
narrative_ontology:constraint_stakeholder(secession_legitimacy_boundary__popular_sovereignty_reading, provincial_sovereigntist_majority, payer,
    organized, biographical, constrained, regional).

% Linguistic, ethnic, and immigrant communities that are a minority inside the province today and would be a smaller minority in a new state without the federal layer that currently protects them. They vote in the referendum but are outnumbered by the majority that decides it, and they have no independent seat in any negotiation the result would trigger. They can move, organize locally, or appeal to federal institutions.
narrative_ontology:constraint_stakeholder(secession_legitimacy_boundary__popular_sovereignty_reading, internal_minority_populations, beneficiary,
    powerless, biographical, constrained, regional).
narrative_ontology:stakeholder_secondary_role(secession_legitimacy_boundary__popular_sovereignty_reading, internal_minority_populations, payer).

% Hold treaty and title relationships with the Crown that predate both the province and the federation. They are not party to the referendum, are not represented by either government's claim, and their lands and jurisdictions would be affected by whatever boundary is drawn. Their relationship to territory is not transferable, and abandoning the claims would mean abandoning something bound to who they are.
narrative_ontology:constraint_stakeholder(secession_legitimacy_boundary__popular_sovereignty_reading, indigenous_nations, excluded,
    organized, generational, identity_locked, continental).

% Operate oil, gas, hydro, and mineral projects whose royalties underwrite the provincial budget. They gain from the common market, a single currency, and federal pipeline jurisdiction, and they bear federal carbon pricing and approval delay. They hedge across both sides, move capital quickly, and weigh relocating headquarters as separation risk rises.
narrative_ontology:constraint_stakeholder(secession_legitimacy_boundary__popular_sovereignty_reading, energy_and_mining_firms, beneficiary,
    powerful, biographical, mobile, global).
narrative_ontology:stakeholder_secondary_role(secession_legitimacy_boundary__popular_sovereignty_reading, energy_and_mining_firms, payer).

% Provinces whose equalization receipts draw on the resource-rich province's fiscal capacity. Their residents gain from the transfer and their governments oppose any change that would reduce it. They back the federal position, have no vote in the province's referendum, and would bear the fiscal consequence of a successful exit.
narrative_ontology:constraint_stakeholder(secession_legitimacy_boundary__popular_sovereignty_reading, net_recipient_provinces, beneficiary,
    organized, generational, mobile, national).

% Adjudicates what the constitutional text requires: whether a referendum binds, what question and majority would count, and whether negotiation is obligatory. Its reference opinion recognized a democratic principle alongside federalism, rule of law, and minority protection without ranking them. Its members are appointed through federal processes and cannot be removed by the province, yet its authority to speak for the boundary is exactly what the sovereigntist majority disputes.
narrative_ontology:constraint_stakeholder(secession_legitimacy_boundary__popular_sovereignty_reading, constitutional_tribunal, observer,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(secession_legitimacy_boundary__popular_sovereignty_reading, federal_government).
narrative_ontology:fixing_cost_class(secession_legitimacy_boundary__popular_sovereignty_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Coordinates a continental-scale economic union: a single currency and central bank, free movement of goods, labour and capital, pooled defence and diplomacy, redistribution across unequal resource endowments, and a forum for disputes between orders of government. It also coordinates dissolution itself, specifying how a union could end without defaulting on debt, abandoning minorities, or going to war.
% TRANSFER_FUNCTION: Moves fiscal capacity from the resource-rich province toward the federal centre and onward to equalization-receiving provinces; moves regulatory authority over pipelines, carbon, and resource projects from the province to federal institutions; and moves legitimacy in the other direction, from the provincial electorate's referendum mandate toward a federal government that is under no legal obligation to act on it.
% ABSENT_VOICES: Indigenous nations are absent from the referendum and from any negotiation it would trigger. Internal minorities inside the province are outvoted rather than unrepresented, but they hold no seat where their citizenship would be decided. Future residents and non-naturalized communities have no voice at all. The tribunal names a minority-protection principle in their place without enforcing it.
% DISAPPEARANCE_RATIONALE: If the boundary and its enforcement vanished overnight, everything resting on it would have to be rebuilt at once: the currency, the debt, the resource contracts, the transfer formula, the citizenship of internal minorities, and the treaty relationships. The union is a structure of agreements that would reorganize around whatever boundary replaced it, not a natural fact that would persist unenforced.
% FOUNDING_PROBLEM: The union was assembled from provinces that joined voluntarily and had to solve two problems at once: make the union durable enough to be worth joining (credible commitment against exit, shared currency, redistribution), and make it dissolvable without war (a legitimate route out, so that staying is consent rather than conquest). The secession-legitimacy boundary is the line drawn between those two requirements.
% FOUNDING_PROBLEM_CORROBORATION: The federal government attests the problem is still live, citing stability, debt continuity, and minority protection. The sovereigntist majority attests that the dissolubility half is dead in practice, since the referendum mandate binds no one in the federal capital. Outside the benefiting parties, the tribunal's reference opinion acknowledges both halves as constitutional principles without ranking them, and comparative records from Scotland (2014 agreement), Catalonia (2017 non-recognition), and negotiated dissolutions elsewhere show that exit through agreement is possible but slow and conditional while unilateral attempts are not recognized. No source outside the contest settles which half has priority.
narrative_ontology:disappearance_verdict(secession_legitimacy_boundary__popular_sovereignty_reading, world_rearranges).
narrative_ontology:founding_problem_status(secession_legitimacy_boundary__popular_sovereignty_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(secession_legitimacy_boundary__popular_sovereignty_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(secession_legitimacy_boundary__popular_sovereignty_reading, 'none', 1).
narrative_ontology:epsilon_provenance(secession_legitimacy_boundary__popular_sovereignty_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(secession_legitimacy_boundary__popular_sovereignty_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(secession_legitimacy_boundary__popular_sovereignty_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(secession_legitimacy_boundary__popular_sovereignty_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Base extractiveness is 0.62: from this reading's seat the arrangement combines a sustained net fiscal outflow with a veto over exit, and both have grown as resource regulation and transfer politics intensified. Suppression is 0.50, moderate because the boundary is maintained through law, fiscal leverage, and non-recognition rather than force. Theater is 0.36: referendum cycles, reference opinions, and negotiation rituals consume real resources while the legal boundary barely moves, though the union itself is genuinely administered. Accessibility collapse 0.55 and resistance 0.60 reflect that internal autonomy and electoral alternatives remain open while exit is effectively blocked, and that the majority actively contests the block. The claimed type is tangled rope because the federation does coordinate (currency, market, redistribution, defence) and does extract asymmetrically (exit control, resource regulation, net transfers) and requires active enforcement to hold. Measurement points share one grid (0,5,10,15,20,25,30); t=0 is the first referendum cycle, t=15 the reference opinion, t=30 the contemporary resource-politics moment.
 *
 * PERSPECTIVAL GAP:
 *   The same arrangement reads differently from each seat. From the federal seat it is coordination under law: a union that keeps its currency, its debt, and its minorities intact by refusing to make exit cheap. From the sovereigntist seat it is extraction dressed as coordination: a majority that pays and cannot leave. From the internal minority seat it is protection, and from the Indigenous seat it is a contest between two authorities neither of which sought its consent. The engine computes each seat's type from the structural data; the authored claim does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   The federal government sits nearest the beneficiary end: it administers the rule, holds the purse, and has room to maneuver. The sovereigntist majority sits nearest the target end: it pays, it is bound, and its exit is constrained. Internal minorities are beneficiaries of non-exit but powerless, which damps their position toward the middle. Energy firms are beneficiaries with mobile exit, pushing them toward the beneficiary end despite federal regulation. Net recipient provinces are beneficiaries at a remove. Indigenous nations sit in neither array and are the seat the derivation handles worst: they bear costs from both orders of government while collecting from neither.
 *
 * MANDATROPHY ANALYSIS:
 *   The two halves of the founding problem can each look obsolete depending on the seat. From the federal seat the dissolubility route is vestigial, a ritual kept for legitimacy while the union is stable. From the sovereigntist seat the durability half is what has atrophied: the union persists by veto rather than consent. The genealogy interview is recorded as contested rather than dead, so the dead-plus-world-rearranges mismatch does not fire; the disagreement itself is the datum, and mislabeling pure extraction (snare) where coordination is real, or pure coordination (rope) where the veto is real, is exactly what the tangled-rope claim refuses.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where exactly does the disagreement between the secession-legitimacy readings sit structurally, and is it axiom-level or merely rhetorical?',
    'Cross-reading comparison holding the referent fixed and varying only the axiomatic premise: a sibling that changes only the trigger should leave the beneficiary/victim structure intact, while one that changes the locus of sovereignty should invert it.',
    'If the readings differ only in framing they collapse into one constraint with a measurement parameter, which the invariance principle forbids. If they differ in axiom, each is a separate constraint and the corpus should carry all four.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Committer record: this constraint is one reading (popular_sovereignty_reading) of the secession_legitimacy_boundary kernel; the omega marks where the readings diverge.').

omega_variable(
    constraint_referent_framing,
    'Is the constraint under contest the federal order''s control over exit, or the provincial referendum mandate as an operative arrangement?',
    'Apply the invariance test to both framings: assess extraction under each and check whether the value changes when only the observable changes. If it does, the framings are two constraints to be decomposed and linked.',
    'Under the federal-control framing the victim is the provincial majority and the beneficiaries are the federal state, recipient provinces, and internal minorities. Under the mandate framing the victim set would include internal minorities and Indigenous nations, and the beneficiaries would be the provincial government and the majority. Classification and directionality differ substantially between them.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(constraint_referent_framing, conceptual, 'Referent choice between the federal boundary and the provincial mandate; this story authors the federal-control framing per the referent rule.').

omega_variable(
    perception_dependent_extraction,
    'Is what the province gives up an objective fiscal and regulatory quantity, or whatever the provincial majority perceives it to be?',
    'Compare the audited net fiscal balance and regulatory burden against the majority''s stated grievance. Where they agree, perception is a proxy for structure; where they diverge, the reading''s own criterion and the structural measure give different values.',
    'If extraction is perception-dependent, the metric is a political-attitude quantity that moves with campaigns and can be manufactured. If structural, it is measurable independently of the referendum. This reading''s distinctive move is to make it perception-dependent, which would make the measure endogenous to the contest it measures.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(perception_dependent_extraction, conceptual, 'Whether extraction claims are valid by perception or by structure.').

omega_variable(
    secession_reproduces_minority_problem,
    'If popular sovereignty is applied at the provincial boundary, does the new state reproduce the same sovereignty problem for its internal minorities and Indigenous nations at a smaller scale?',
    'Review the minority-rights record of comparable post-secession or post-devolution states and the constitutional design of any new state: does it include a federal layer, minority vetoes, treaty recognition?',
    'If the new state reproduces the structure, the reading relocates the constraint rather than dissolving it, and the internal minorities'' beneficiary position in the current arrangement is vindicated. If the new state is more accommodating, the reading''s claim gains.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(secession_reproduces_minority_problem, empirical, 'Whether exit resolves or merely relocates the sovereignty problem.').

omega_variable(
    treaty_consent_priority,
    'Is Indigenous treaty consent a precondition of any legitimate boundary change, and if so does that subordinate the provincial majority?',
    'Legal analysis of treaty continuity under state succession, plus negotiation records from cases where secession was attempted with Indigenous nations present (Quebec 1995, Scotland 2014).',
    'If treaty holders must consent, the self-legitimating claim fails at the boundary that matters most. If the majority can proceed without them, the treaty-primacy reading is relegated to a post-secession obligation.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(treaty_consent_priority, conceptual, 'Whether prior treaty holders can veto a majority referendum.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(secession_legitimacy_boundary__popular_sovereignty_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(sece_tr_t0, secession_legitimacy_boundary__popular_sovereignty_reading, theater_ratio, 0, 0.14).
narrative_ontology:measurement(sece_tr_t5, secession_legitimacy_boundary__popular_sovereignty_reading, theater_ratio, 5, 0.18).
narrative_ontology:measurement(sece_tr_t10, secession_legitimacy_boundary__popular_sovereignty_reading, theater_ratio, 10, 0.22).
narrative_ontology:measurement(sece_tr_t15, secession_legitimacy_boundary__popular_sovereignty_reading, theater_ratio, 15, 0.26).
narrative_ontology:measurement(sece_tr_t20, secession_legitimacy_boundary__popular_sovereignty_reading, theater_ratio, 20, 0.29).
narrative_ontology:measurement(sece_tr_t25, secession_legitimacy_boundary__popular_sovereignty_reading, theater_ratio, 25, 0.33).
narrative_ontology:measurement(sece_tr_t30, secession_legitimacy_boundary__popular_sovereignty_reading, theater_ratio, 30, 0.36).

% Extraction over time
narrative_ontology:measurement(sece_be_t0, secession_legitimacy_boundary__popular_sovereignty_reading, base_extractiveness, 0, 0.46).
narrative_ontology:measurement(sece_be_t5, secession_legitimacy_boundary__popular_sovereignty_reading, base_extractiveness, 5, 0.48).
narrative_ontology:measurement(sece_be_t10, secession_legitimacy_boundary__popular_sovereignty_reading, base_extractiveness, 10, 0.5).
narrative_ontology:measurement(sece_be_t15, secession_legitimacy_boundary__popular_sovereignty_reading, base_extractiveness, 15, 0.51).
narrative_ontology:measurement(sece_be_t20, secession_legitimacy_boundary__popular_sovereignty_reading, base_extractiveness, 20, 0.55).
narrative_ontology:measurement(sece_be_t25, secession_legitimacy_boundary__popular_sovereignty_reading, base_extractiveness, 25, 0.59).
narrative_ontology:measurement(sece_be_t30, secession_legitimacy_boundary__popular_sovereignty_reading, base_extractiveness, 30, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(sece_su_t0, secession_legitimacy_boundary__popular_sovereignty_reading, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(sece_su_t5, secession_legitimacy_boundary__popular_sovereignty_reading, suppression_requirement, 5, 0.34).
narrative_ontology:measurement(sece_su_t10, secession_legitimacy_boundary__popular_sovereignty_reading, suppression_requirement, 10, 0.38).
narrative_ontology:measurement(sece_su_t15, secession_legitimacy_boundary__popular_sovereignty_reading, suppression_requirement, 15, 0.4).
narrative_ontology:measurement(sece_su_t20, secession_legitimacy_boundary__popular_sovereignty_reading, suppression_requirement, 20, 0.44).
narrative_ontology:measurement(sece_su_t25, secession_legitimacy_boundary__popular_sovereignty_reading, suppression_requirement, 25, 0.47).
narrative_ontology:measurement(sece_su_t30, secession_legitimacy_boundary__popular_sovereignty_reading, suppression_requirement, 30, 0.5).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(secession_legitimacy_boundary__popular_sovereignty_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(secession_legitimacy_boundary__popular_sovereignty_reading, secession_legitimacy_boundary__constitutional_impossibility_reading).
narrative_ontology:affects_constraint(secession_legitimacy_boundary__popular_sovereignty_reading, secession_legitimacy_boundary__grievance_threshold_reading).
narrative_ontology:affects_constraint(secession_legitimacy_boundary__popular_sovereignty_reading, secession_legitimacy_boundary__treaty_primacy_reading).

% DUAL FORMULATION NOTE:
% This constraint is one reading of the secession_legitimacy_boundary kernel: a single persisting commitment (a union's terms of dissolution) that different parties read differently, each reading instantiating a distinct constraint with its own extraction estimate, beneficiary/victim structure, and type. Popular sovereignty locates ultimate authority in the provincial democratic majority and treats the referendum as self-legitimating; constitutional impossibility locates it in the constitutional text; grievance threshold in measured injustice; treaty primacy in prior Indigenous title. The readings are linked so that contamination in one propagates: a referendum recognized under one reading changes the legitimacy environment of all.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
