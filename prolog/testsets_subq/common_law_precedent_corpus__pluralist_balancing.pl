% ============================================================================
% CONSTRAINT STORY: common_law_precedent_corpus__pluralist_balancing
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-25
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_common_law_precedent_corpus__pluralist_balancing, []).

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
 *   constraint_id: common_law_precedent_corpus__pluralist_balancing
 *   human_readable: Pluralist Balancing of Common-Law Precedent Weight
 *   domain: legal/jurisprudence/constitutional
 *
 * SUMMARY:
 *   The common-law precedent corpus is the standing arrangement by which
 *   earlier judicial decisions carry authority in later ones. This constraint
 *   is the pluralist-balancing reading: precedent weight is not fixed but
 *   varies by domain and context, with courts balancing stability against
 *   adaptation case by case. The metrics describe that arrangement's actual
 *   operation: moderate but real extraction from litigants who bear the cost
 *   of unpredictable weight, active enforcement of a multi-tier hierarchy, a
 *   genuine coordination function in settling what the law is, and a
 *   substantial performative component as courts cite doctrine while
 *   selecting outcomes. The claim is tangled_rope because the arrangement
 *   both coordinates and extracts through the same structure.
 *
 * KEY AGENTS:
 *   - appellate_courts: agenda setter (institutional/constrained) â authors and revises precedent weight
 *   - trial_courts: dual seat (institutional/constrained) with payer exposure â enforces the corpus and bears its uncertainty
 *   - appellate_specialists_bar: primary beneficiary (organized/mobile) â navigates and prices the variance
 *   - repeat_players_corporate_litigants: beneficiary and arbitrageur (powerful/arbitrage) with real cost exposure
 *   - one_shot_individual_litigants: primary target (powerless/constrained) â bears unpredictable domain-switching costs
 *   - unrepresented_litigants: excluded voice (powerless/trapped)
 *   - critical_and_comparative_legal_scholars: analytical observer (analytical/analytical)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(common_law_precedent_corpus__pluralist_balancing, 0.58).
domain_priors:suppression_score(common_law_precedent_corpus__pluralist_balancing, 0.45).
domain_priors:theater_ratio(common_law_precedent_corpus__pluralist_balancing, 0.38).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(common_law_precedent_corpus__pluralist_balancing, extractiveness, 0.58).
narrative_ontology:constraint_metric(common_law_precedent_corpus__pluralist_balancing, suppression_requirement, 0.45).
narrative_ontology:constraint_metric(common_law_precedent_corpus__pluralist_balancing, theater_ratio, 0.38).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(common_law_precedent_corpus__pluralist_balancing, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(common_law_precedent_corpus__pluralist_balancing, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(common_law_precedent_corpus__pluralist_balancing, tangled_rope).
narrative_ontology:human_readable(common_law_precedent_corpus__pluralist_balancing, "Pluralist Balancing of Common-Law Precedent Weight").
narrative_ontology:topic_domain(common_law_precedent_corpus__pluralist_balancing, "legal/jurisprudence/constitutional").

domain_priors:requires_active_enforcement(common_law_precedent_corpus__pluralist_balancing).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(common_law_precedent_corpus__pluralist_balancing, 'a9e10e82-93e5-41b0-b6ff-b4cc69422a1e').
narrative_ontology:cs_kernel_codification('a9e10e82-93e5-41b0-b6ff-b4cc69422a1e', distributed).
narrative_ontology:cs_authority_grounding('a9e10e82-93e5-41b0-b6ff-b4cc69422a1e', practice).
narrative_ontology:cs_interpretation_layer_present('a9e10e82-93e5-41b0-b6ff-b4cc69422a1e').
narrative_ontology:cs_reading_relation('a9e10e82-93e5-41b0-b6ff-b4cc69422a1e', common_law_precedent_corpus__strict_stare_decisis, influences).
narrative_ontology:cs_reading_relation('a9e10e82-93e5-41b0-b6ff-b4cc69422a1e', common_law_precedent_corpus__evolutionary_framework, coexists_with).
narrative_ontology:cs_axiom('a9e10e82-93e5-41b0-b6ff-b4cc69422a1e', foundational, precedent_weight_is_context_dependent).
narrative_ontology:cs_axiom_status(precedent_weight_is_context_dependent, holdable).
narrative_ontology:cs_axiom_grounding('a9e10e82-93e5-41b0-b6ff-b4cc69422a1e', precedent_weight_is_context_dependent, instrumental).
narrative_ontology:cs_axiom('a9e10e82-93e5-41b0-b6ff-b4cc69422a1e', foundational, stability_and_adaptation_are_jointly_required).
narrative_ontology:cs_axiom_status(stability_and_adaptation_are_jointly_required, holdable).
narrative_ontology:cs_axiom_grounding('a9e10e82-93e5-41b0-b6ff-b4cc69422a1e', stability_and_adaptation_are_jointly_required, conventional).
narrative_ontology:cs_reference_frame('a9e10e82-93e5-41b0-b6ff-b4cc69422a1e', context_sensitive_precedent_hierarchy).
narrative_ontology:cs_drift_state('a9e10e82-93e5-41b0-b6ff-b4cc69422a1e', contemporary_appellate_practice, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('a9e10e82-93e5-41b0-b6ff-b4cc69422a1e', '').
narrative_ontology:cs_kernel_id(common_law_precedent_corpus__pluralist_balancing, common_law_precedent_corpus).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(common_law_precedent_corpus__pluralist_balancing, appellate_specialists_bar).
narrative_ontology:constraint_beneficiary(common_law_precedent_corpus__pluralist_balancing, repeat_players_corporate_litigants).
narrative_ontology:constraint_victim(common_law_precedent_corpus__pluralist_balancing, one_shot_individual_litigants).
narrative_ontology:constraint_victim(common_law_precedent_corpus__pluralist_balancing, trial_courts).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(common_law_precedent_corpus__pluralist_balancing, repeat_players_corporate_litigants).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Author and revise the precedent corpus. Under pluralist balancing they decide, domain by domain, how much weight a prior holding carries, and their own legitimacy depends on the corpus remaining coherent to later courts. They cannot exit the system they administer; their discretion is bounded by the need for their decisions to be treated as authoritative rather than arbitrary.
narrative_ontology:constraint_stakeholder(common_law_precedent_corpus__pluralist_balancing, appellate_courts, agenda_setter,
    institutional, generational, constrained, national).

% Apply precedent to live disputes and guess how much a prior holding binds in the domain at hand. They bear reversal risk, docket pressure, and the cost of unpredictable domain switching: a reading that is treated as binding in one subject area may be treated as merely persuasive in another. They enforce the corpus and also pay for its uncertainty.
narrative_ontology:constraint_stakeholder(common_law_precedent_corpus__pluralist_balancing, trial_courts, payer,
    institutional, biographical, constrained, regional).
narrative_ontology:stakeholder_secondary_role(common_law_precedent_corpus__pluralist_balancing, trial_courts, agenda_setter).

% Advise clients on which precedents matter and how much, argue departure or adherence, and move between forums where the same question carries different weight. Demand for their expertise rises with the variability of precedent weight; they collect fees from the uncertainty they help navigate.
narrative_ontology:constraint_stakeholder(common_law_precedent_corpus__pluralist_balancing, appellate_specialists_bar, beneficiary,
    organized, biographical, mobile, national).

% Face many disputes and can choose forums, settle strategically, and fund test cases. They pay litigation costs like everyone else but can convert precedent uncertainty into advantage because they can wait for favorable domains and litigate to shape the rule. Their exposure is real; their capacity to arbitrage the variance is what other litigants lack.
narrative_ontology:constraint_stakeholder(common_law_precedent_corpus__pluralist_balancing, repeat_players_corporate_litigants, beneficiary,
    powerful, generational, arbitrage, national).
narrative_ontology:stakeholder_secondary_role(common_law_precedent_corpus__pluralist_balancing, repeat_players_corporate_litigants, payer).

% Enter the system once, usually over a housing, employment, or family matter, and must bear the cost of guessing how much precedent will weigh in a domain they do not know. They cannot select the forum or wait out the variability. The same uncertainty that specialists navigate as expertise arrives to them as delay, expense, and outcome risk.
narrative_ontology:constraint_stakeholder(common_law_precedent_corpus__pluralist_balancing, one_shot_individual_litigants, payer,
    powerless, biographical, constrained, local).

% Would have the most to say about how domain variance lands on people without counsel, but they are not in the conversations where precedent weight is set. They navigate filings and hearings without the specialists who price the uncertainty, and their cases rarely generate the appellate opinions that define it.
narrative_ontology:constraint_stakeholder(common_law_precedent_corpus__pluralist_balancing, unrepresented_litigants, excluded,
    powerless, biographical, trapped, local).

% Study the corpus from outside any single case. They document how domain labels, panel composition, and doctrinal framing change the weight a holding receives, and compare the arrangement with civil-law and mixed systems. They neither set precedent nor bear its costs directly.
narrative_ontology:constraint_stakeholder(common_law_precedent_corpus__pluralist_balancing, critical_and_comparative_legal_scholars, observer,
    analytical, generational, analytical, global).

narrative_ontology:fixing_cost_class(common_law_precedent_corpus__pluralist_balancing, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Coordinates what counts as settled law so that disputes can be resolved without relitigating every question from scratch, while preserving the capacity to adapt doctrine when the context of a case differs materially from the context of the precedent.
% TRANSFER_FUNCTION: Moves litigation cost, time, and outcome risk from the public interest in dispute resolution onto the parties; within the parties it moves advantage from one-shot litigants to repeat players and specialists, and moves agenda-setting power from trial courts to appellate courts.
% ABSENT_VOICES: Unrepresented and indigent litigants, non-English-speaking parties, future generations whose disputes will be governed by rules made now, and legislators who could codify but are not in the courtroom. Unrepresented litigants are the most directly absent from the conversations where precedent weight is set.
% DISAPPEARANCE_RATIONALE: If precedent and its authority vanished overnight, every dispute would be decided afresh, contract and property expectations would destabilize, settlement rates would fall as prediction became impossible, and legislatures would be forced into extensive codification. The legal system would reorganize around statutory text and case-by-case adjudication without authoritative guidance.
% FOUNDING_PROBLEM: How to resolve disputes consistently enough to support reliance and predict ability while still allowing legal rules to change when circumstances, values, or factual understanding change.
% FOUNDING_PROBLEM_CORROBORATION: Legal historians and comparative-law scholars attest the settlement-and-adaptation problem from outside the appellate bench; litigant cost studies and legislative testimony attest that both halves remain live. The appellate courts are the only seat that attests the current balancing practice is principled, which is why their account is not sufficient corroboration by itself.
narrative_ontology:disappearance_verdict(common_law_precedent_corpus__pluralist_balancing, world_rearranges).
narrative_ontology:founding_problem_status(common_law_precedent_corpus__pluralist_balancing, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(common_law_precedent_corpus__pluralist_balancing, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(common_law_precedent_corpus__pluralist_balancing, 'none', 1).
narrative_ontology:epsilon_provenance(common_law_precedent_corpus__pluralist_balancing, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(common_law_precedent_corpus__pluralist_balancing_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(common_law_precedent_corpus__pluralist_balancing, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(common_law_precedent_corpus__pluralist_balancing_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.58 rather than higher because the coordination function is real: litigants do receive authoritative resolution they could not produce privately. It is not lower because the cost of domain variance falls unevenly: a party who cannot select a forum or wait out a doctrinal cycle pays for a system whose flexibility is priced by specialists. Suppression is 0.45: departure is permitted, so the constraint is less coercive than a strict-binding regime, but hierarchy and reversal risk still close off most exits. Theater is 0.38 and rising: appellate opinions routinely recite binding precedent before distinguishing it, and the share of citation work that defends outcomes rather than constrains them has grown. Accessibility collapse is 0.50 because alternatives such as statutory codification, arbitration, and competing doctrinal readings remain live. Resistance is 0.55 because litigants, legislatures, and dissenting judges contest the arrangement. All three temporal series are authored on one shared six-point grid so no metric is sampled at a time where another is missing.
 *
 * PERSPECTIVAL GAP:
 *   From the appellate seat the arrangement looks like a principled hierarchy that allocates weight according to domain-specific reasons. From the trial-court seat it looks like a stream of ambiguous directives enforced by reversal. From the one-shot litigant seat it looks like an unpredictable toll on a single attempt at justice. From the specialist and repeat-player seats it looks like an opportunity structure whose variability is the asset. The engine computes these divergences from the declared power and exit positions; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   The appellate courts and the specialists sit nearest the beneficiary end: the courts collect doctrinal authority, and the bar collects fees from the variance. Repeat players are beneficiaries with lower directionality than the specialists because they also pay full litigation costs, but their arbitrage-grade exit lets them convert uncertainty into advantage. One-shot individual litigants and trial courts are the targets: one-shot litigants cannot choose a forum or wait out a cycle, and trial courts cannot exit the reversal hierarchy. Unrepresented litigants are excluded rather than coordinated; their position is nearest the full-target end because they lack even the specialist mediation that other payers can buy.
 *
 * MANDATROPHY ANALYSIS:
 *   The arrangement is not pure extraction: a snare reading would require that the coordination story be mere cover and that persistence depend wholly on coercion. Here the settlement function is genuine and litigants voluntarily use the system. Nor is it pure coordination: the variance is not costlessly shared, and the multi-tier hierarchy concentrates its costs on parties who cannot arbitrage it. Tangled rope captures the joint structure. The piton risk is real in the theatrical component: if domain variance became purely outcome-driven, the balancing justification would be an atrophied mandate maintained by citation ritual. The omega on principled-versus-arbitrary variance is exactly the question that would decide whether the arrangement drifts toward that state.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_pluralist_balancing,
    'Which reading of the common-law precedent kernel is this constraint instantiating, and where does its structure diverge from the sibling readings?',
    'Compare the compiled structural outputs of this constraint with those of strict_stare_decisis and evolutionary_framework.',
    'If the readings do not produce structurally distinct constraints, the kernel decomposition collapses and the corpus should be re-authored as a single constraint with a stable epsilon.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_pluralist_balancing, conceptual, 'Committer-frame provenance: this is the pluralist_balancing reading of common_law_precedent_corpus.').

omega_variable(
    domain_variance_principled_or_arbitrary,
    'Is the context-dependent variance in precedent weight principled, in that domains differ for reasons courts can articulate, or is it an artifact of panel composition, case selection, and doctrinal framing?',
    'Empirical study of citation and departure rates across domains, controlling for case characteristics, panel composition, and party resources.',
    'If the variance is arbitrary rather than principled, the balancing function is largely performative and the effective type moves toward extraction; if principled, the coordination function is genuine and the tangled structure is confirmed.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(domain_variance_principled_or_arbitrary, empirical, 'Whether context-dependent precedent weight reflects reasons or noise.').

omega_variable(
    extraction_incidence_across_litigant_classes,
    'Does the multi-tier precedent hierarchy extract more from one-shot litigants than it coordinates for them, relative to repeat players?',
    'Outcome and cost data disaggregated by litigant type, comparing repeat versus one-shot and represented versus unrepresented parties.',
    'If the incidence is strongly asymmetric, directionality for powerless litigants sits nearer the full-target end; if roughly symmetric, the extraction is closer to a shared cost of coordination.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(extraction_incidence_across_litigant_classes, empirical, 'How the costs of precedent uncertainty are distributed across litigant classes.').

omega_variable(
    balancing_discretion_and_suppression,
    'Does the flexibility of pluralist balancing reduce suppression relative to a strict-binding reading, or does it relocate suppression into unpredictable domain-switching costs?',
    'Comparative measurement of litigant cost, delay, and outcome variance under jurisdictions or periods operating under the sibling readings.',
    'If suppression is relocated rather than reduced, the moderate suppression scalar understates the constraint''s coercive force on trapped litigants.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(balancing_discretion_and_suppression, conceptual, 'Whether flexible precedent weight lowers coercion or merely changes its form.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(common_law_precedent_corpus__pluralist_balancing, 0, 40).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(comm_tr_t0, common_law_precedent_corpus__pluralist_balancing, theater_ratio, 0, 0.18).
narrative_ontology:measurement(comm_tr_t8, common_law_precedent_corpus__pluralist_balancing, theater_ratio, 8, 0.22).
narrative_ontology:measurement(comm_tr_t16, common_law_precedent_corpus__pluralist_balancing, theater_ratio, 16, 0.26).
narrative_ontology:measurement(comm_tr_t24, common_law_precedent_corpus__pluralist_balancing, theater_ratio, 24, 0.31).
narrative_ontology:measurement(comm_tr_t32, common_law_precedent_corpus__pluralist_balancing, theater_ratio, 32, 0.35).
narrative_ontology:measurement(comm_tr_t40, common_law_precedent_corpus__pluralist_balancing, theater_ratio, 40, 0.38).

% Extraction over time
narrative_ontology:measurement(comm_be_t0, common_law_precedent_corpus__pluralist_balancing, base_extractiveness, 0, 0.4).
narrative_ontology:measurement(comm_be_t8, common_law_precedent_corpus__pluralist_balancing, base_extractiveness, 8, 0.44).
narrative_ontology:measurement(comm_be_t16, common_law_precedent_corpus__pluralist_balancing, base_extractiveness, 16, 0.48).
narrative_ontology:measurement(comm_be_t24, common_law_precedent_corpus__pluralist_balancing, base_extractiveness, 24, 0.52).
narrative_ontology:measurement(comm_be_t32, common_law_precedent_corpus__pluralist_balancing, base_extractiveness, 32, 0.55).
narrative_ontology:measurement(comm_be_t40, common_law_precedent_corpus__pluralist_balancing, base_extractiveness, 40, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(comm_su_t0, common_law_precedent_corpus__pluralist_balancing, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(comm_su_t8, common_law_precedent_corpus__pluralist_balancing, suppression_requirement, 8, 0.33).
narrative_ontology:measurement(comm_su_t16, common_law_precedent_corpus__pluralist_balancing, suppression_requirement, 16, 0.36).
narrative_ontology:measurement(comm_su_t24, common_law_precedent_corpus__pluralist_balancing, suppression_requirement, 24, 0.4).
narrative_ontology:measurement(comm_su_t32, common_law_precedent_corpus__pluralist_balancing, suppression_requirement, 32, 0.43).
narrative_ontology:measurement(comm_su_t40, common_law_precedent_corpus__pluralist_balancing, suppression_requirement, 40, 0.45).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(common_law_precedent_corpus__pluralist_balancing, information_standard).
narrative_ontology:affects_constraint(common_law_precedent_corpus__pluralist_balancing, common_law_precedent_corpus__strict_stare_decisis).
narrative_ontology:affects_constraint(common_law_precedent_corpus__pluralist_balancing, common_law_precedent_corpus__evolutionary_framework).

% DUAL FORMULATION NOTE:
% Constraint family decomposition of the common-law precedent kernel. This story is the pluralist_balancing reading; the sibling stories are strict_stare_decisis and evolutionary_framework. The readings share the same corpus but differ in the default weight a prior holding receives and in how much adaptation is licensed before extraordinary justification is required.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
