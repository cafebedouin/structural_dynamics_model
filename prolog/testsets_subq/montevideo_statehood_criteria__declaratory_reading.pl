% ============================================================================
% CONSTRAINT STORY: montevideo_statehood_criteria__declaratory_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_montevideo_statehood_criteria__declaratory_reading, []).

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
 *   constraint_id: montevideo_statehood_criteria__declaratory_reading
 *   human_readable: Montevideo Statehood Criteria (Declaratory Reading)
 *   domain: international_law/political_philosophy/state_theory
 *
 * SUMMARY:
 *   The Montevideo Convention's four criteria (permanent population, defined
 *   territory, government, capacity to enter relations) are the kernel of a
 *   standing contest over what makes a state. This file is the declaratory
 *   reading: meeting the criteria establishes statehood as a legal fact, and
 *   recognition is evidence rather than a creator. Measured against the
 *   standing arrangement the reading describes, the criteria are recited
 *   while admission, recognition, and the practical incidents of statehood
 *   remain gated by existing states and by the parties that contest the
 *   entity's territory. The authored claim is tangled rope (real coordination
 *   plus asymmetric transfer enforced by the gate); the metrics describe a
 *   substantially transfer-heavy, actively enforced arrangement. Claim and
 *   metrics are independent: the engine decides.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(montevideo_statehood_criteria__declaratory_reading, 0.65).
domain_priors:suppression_score(montevideo_statehood_criteria__declaratory_reading, 0.7).
domain_priors:theater_ratio(montevideo_statehood_criteria__declaratory_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(montevideo_statehood_criteria__declaratory_reading, extractiveness, 0.65).
narrative_ontology:constraint_metric(montevideo_statehood_criteria__declaratory_reading, suppression_requirement, 0.7).
narrative_ontology:constraint_metric(montevideo_statehood_criteria__declaratory_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(montevideo_statehood_criteria__declaratory_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(montevideo_statehood_criteria__declaratory_reading, resistance, 0.52).

% --- Constraint claim ---
narrative_ontology:constraint_claim(montevideo_statehood_criteria__declaratory_reading, tangled_rope).
narrative_ontology:human_readable(montevideo_statehood_criteria__declaratory_reading, "Montevideo Statehood Criteria (Declaratory Reading)").
narrative_ontology:topic_domain(montevideo_statehood_criteria__declaratory_reading, "international_law/political_philosophy/state_theory").

domain_priors:requires_active_enforcement(montevideo_statehood_criteria__declaratory_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(montevideo_statehood_criteria__declaratory_reading, 'f1670efb-15ac-4060-9304-ac9cccb4683b').
narrative_ontology:cs_kernel_codification('f1670efb-15ac-4060-9304-ac9cccb4683b', fixed_text).
narrative_ontology:cs_authority_grounding('f1670efb-15ac-4060-9304-ac9cccb4683b', distributed).
narrative_ontology:cs_reading_relation('f1670efb-15ac-4060-9304-ac9cccb4683b', montevideo_statehood_criteria__constitutive_reading, forecloses).
narrative_ontology:cs_reading_relation('f1670efb-15ac-4060-9304-ac9cccb4683b', montevideo_statehood_criteria__hybrid_reading, influences).
narrative_ontology:cs_axiom('f1670efb-15ac-4060-9304-ac9cccb4683b', foundational, objective_criteria_constitute_statehood).
narrative_ontology:cs_axiom_status(objective_criteria_constitute_statehood, holdable).
narrative_ontology:cs_axiom_grounding('f1670efb-15ac-4060-9304-ac9cccb4683b', objective_criteria_constitute_statehood, conventional).
narrative_ontology:cs_axiom('f1670efb-15ac-4060-9304-ac9cccb4683b', foundational, peoples_self_determination_precedes_recognition).
narrative_ontology:cs_axiom_status(peoples_self_determination_precedes_recognition, holdable).
narrative_ontology:cs_axiom_grounding('f1670efb-15ac-4060-9304-ac9cccb4683b', peoples_self_determination_precedes_recognition, deontological).
narrative_ontology:cs_axiom('f1670efb-15ac-4060-9304-ac9cccb4683b', secondary, recognition_is_evidentiary_only).
narrative_ontology:cs_axiom_status(recognition_is_evidentiary_only, holdable).
narrative_ontology:cs_axiom_grounding('f1670efb-15ac-4060-9304-ac9cccb4683b', recognition_is_evidentiary_only, conventional).
narrative_ontology:cs_reference_frame('f1670efb-15ac-4060-9304-ac9cccb4683b', criteria_sufficiency_framework).
narrative_ontology:cs_drift_state('f1670efb-15ac-4060-9304-ac9cccb4683b', contemporary_recognition_practice, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('f1670efb-15ac-4060-9304-ac9cccb4683b', '').
narrative_ontology:cs_kernel_id(montevideo_statehood_criteria__declaratory_reading, montevideo_statehood_criteria).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(montevideo_statehood_criteria__declaratory_reading, established_recognition_powers).
narrative_ontology:constraint_beneficiary(montevideo_statehood_criteria__declaratory_reading, parent_states_claiming_sovereignty).
narrative_ontology:constraint_beneficiary(montevideo_statehood_criteria__declaratory_reading, recognition_trading_states).
narrative_ontology:constraint_victim(montevideo_statehood_criteria__declaratory_reading, de_facto_authorities).
narrative_ontology:constraint_victim(montevideo_statehood_criteria__declaratory_reading, populations_of_unrecognized_entities).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(montevideo_statehood_criteria__declaratory_reading, populations_of_recognized_states).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Already inside the club and deciding who else is admitted. They extend, withhold, or trade recognition as ordinary statecraft. The criteria's inconsistent application costs them almost nothing, and a closed membership means their own identity is never adjudicated.
narrative_ontology:constraint_stakeholder(montevideo_statehood_criteria__declaratory_reading, established_recognition_powers, agenda_setter,
    institutional, generational, arbitrage, global).

% Hold a claim to the entire territory and rely on non-recognition to keep it. Every withheld recognition preserves their sovereignty claim, keeps the de facto authority out of treaties and international courts, and lets them describe internal administration as illegality. Abandoning the claim carries domestic political cost; maintaining it is cheap.
narrative_ontology:constraint_stakeholder(montevideo_statehood_criteria__declaratory_reading, parent_states_claiming_sovereignty, beneficiary,
    powerful, generational, constrained, regional).

% Small or aid-dependent states for which recognition is a currency: they extend or withhold it in exchange for development assistance, security guarantees, or diplomatic attention. They collect the transfer value of the gate without bearing the costs of either the recognized or the denied.
narrative_ontology:constraint_stakeholder(montevideo_statehood_criteria__declaratory_reading, recognition_trading_states, beneficiary,
    moderate, biographical, mobile, global).

% Govern territory, populations, courts, borders, and often armed forces, meeting the four criteria in fact, yet are barred from UN membership, multilateral treaties, and most bilateral relations because recognition is withheld. Exit is blocked: renouncing statehood dissolves the political project that justifies their existence, and no procedural route to recognition bypasses the parties that contest them.
narrative_ontology:constraint_stakeholder(montevideo_statehood_criteria__declaratory_reading, de_facto_authorities, payer,
    organized, generational, trapped, regional).

% Live under authorities that function as governments but carry passports and legal identities that much of the world refuses. They face travel restrictions, banking exclusions, gaps in aid coordination, and legal limbo in third countries. They did not choose the dispute and cannot leave it except by migrating away from home.
narrative_ontology:constraint_stakeholder(montevideo_statehood_criteria__declaratory_reading, populations_of_unrecognized_entities, payer,
    powerless, biographical, trapped, local).

% Carry uncontested passports, treaty protection, and legal personality that most of the world recognizes without question. The coordination benefit of the statehood standard reaches them silently: their status is never adjudicated, and the costs of the standard fall on people elsewhere.
narrative_ontology:constraint_stakeholder(montevideo_statehood_criteria__declaratory_reading, populations_of_recognized_states, beneficiary,
    organized, biographical, mobile, global).

% Would argue that the criteria already establish them as peoples entitled to statehood or to negotiate it, but they have no standing in the admission process, and their parent states are the ones setting recognition policy. They appear in the conversation mainly as the threat that justifies the gate.
narrative_ontology:constraint_stakeholder(montevideo_statehood_criteria__declaratory_reading, secessionist_movements_within_recognized_states, excluded,
    moderate, generational, constrained, national).

% Interpret and apply the criteria in scholarship, arbitral commissions, and advisory opinions. They can name the inconsistency between doctrine and practice but cannot compel admission or recognition. Their authority is persuasive: states cite them when convenient and ignore them when not.
narrative_ontology:constraint_stakeholder(montevideo_statehood_criteria__declaratory_reading, international_law_scholars, observer,
    analytical, civilizational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(montevideo_statehood_criteria__declaratory_reading, parent_states_claiming_sovereignty).
narrative_ontology:fixing_cost_class(montevideo_statehood_criteria__declaratory_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared, third-party-assessable standard for international legal personality so that treaties, responsibility, diplomatic relations, and dispute settlement attach to identifiable entities without bilateral renegotiation; the criteria let courts and counterparties answer 'who is the state?' by reference to facts rather than to the preferences of the deciding club.
% TRANSFER_FUNCTION: Moves legal status, international voice, and the practical incidents of sovereignty (treaty capacity, immunity, membership) away from de facto governing authorities and the populations they govern, toward already-recognized states and especially parent states claiming the same territory; recognition decisions, not criteria compliance, determine who receives the transfer.
% ABSENT_VOICES: De facto authorities, the populations of unrecognized entities, and secessionist movements inside recognized states would argue that the criteria are met and that the gate is a bargaining chip; they are absent from the Security Council and General Assembly admission process and from most bilateral recognition decisions. International law scholars speak for them only persuasively.
% DISAPPEARANCE_RATIONALE: If the recognition gate vanished overnight and criteria compliance were self-executing, several entities now outside would immediately hold treaty capacity, UN membership, and immunity; parent states' territorial claims would become boundary disputes between recognized states rather than internal matters; the number of states would jump and the distribution of international voice would shift sharply. The world would not remain the same.
% FOUNDING_PROBLEM: After imperial and dynastic collapse, international society needed a shared rule for when a polity counts as a state, so that treaties, responsibility, and diplomacy had determinate addressees instead of competing claims and legal voids.
% FOUNDING_PROBLEM_CORROBORATION: The Montevideo Convention's drafters and subsequent doctrinal authorities (ICJ advisory opinions, the Badinter Commission's reasoning, International Law Commission work) attest that the problem was real and that the criteria partially answer it. De facto authorities and their advocates, outside the beneficiary set, attest that the legal problem is solved and that the persistence of the gate is political. Recognition powers attest the problem remains live where effective government has failed. There is no consensus among these seats.
narrative_ontology:disappearance_verdict(montevideo_statehood_criteria__declaratory_reading, world_rearranges).
narrative_ontology:founding_problem_status(montevideo_statehood_criteria__declaratory_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(montevideo_statehood_criteria__declaratory_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(montevideo_statehood_criteria__declaratory_reading, 'none', 1).
narrative_ontology:epsilon_provenance(montevideo_statehood_criteria__declaratory_reading, 0.65, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(montevideo_statehood_criteria__declaratory_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(montevideo_statehood_criteria__declaratory_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(montevideo_statehood_criteria__declaratory_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness 0.65: denial of statehood costs an entity treaty capacity, UN voice, immunity, banking access, and often aid coordination, concentrated on polities that meet the criteria in fact. Suppression 0.70: exits are institutionally blocked (Security Council recommendation, General Assembly vote, bilateral recognition), although unilateral recognition and the declaratory doctrine remain available. Theater 0.45: the criteria are applied genuinely in uncontested cases but are recited as the public justification in cases where territorial politics decides. Accessibility collapse 0.45: the alternative legal theory and unilateral recognition prevent complete foreclosure. Resistance 0.52: de facto authorities, advocacy communities, and some states actively contest. The temporal series runs on one shared grid (0, 6, 12, 18, 24, 30) so every metric is authored at every point; the suppression dip at t=6 models expanded admission during decolonization, and the later rise models the hardening of contested-secession politics and Security Council veto practice.
 *
 * PERSPECTIVAL GAP:
 *   From the agenda-setter seat the arrangement looks like neutral coordination: the club's own statehood is never adjudicated, and recognition decisions appear as prudent responses to unsettled facts. From the payer seats the same structure is an enforced denial: the criteria are conceded in fact but the conclusion withheld, and the cost falls on people who never chose the dispute. Populations of recognized states experience the constraint as invisible infrastructure. The engine computes these per-seat classifications from the authored power, exit, and role data; the commentary does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries land near the beneficiary end: established_recognition_powers (institutional, arbitrage exit) sit lowest; recognition_trading_states (moderate, mobile) collect the gate's transfer value; parent_states_claiming_sovereignty benefit most directly but are constrained by their own territorial claim, so their d sits slightly higher than the other two. Victims land near the target end: de_facto_authorities (organized, trapped) are strongly targeted, and populations_of_unrecognized_entities (powerless, trapped) are the most fully targeted because they bear the costs with no capacity to change the arrangement. Populations of recognized states sit near symmetric-to-beneficiary: they receive coordination benefits without paying the gate's costs. Secessionist movements are declared as excluded voices and do not feed directionality.
 *
 * MANDATROPHY ANALYSIS:
 *   Without the declaratory reading's structural data, the recognition gate would read as pure coordination (rope) because states describe it as the application of objective criteria. Declaring beneficiaries and victims forces the asymmetric transfer into view. Conversely, keeping the claim at tangled rope preserves the genuine coordination function instead of collapsing to a snare; the omega coordination_extraction_boundary holds that question open rather than settling it by assertion. The R5 fields are authored as contested plus world_rearranges, which avoids the dead-plus-world_rearranges zombie-capture flag: the founding problem is disputed, not declared obsolete. The fixing_cost is prohibitive because the seats that could remove the gate (established recognition powers and parent states) would surrender leverage over territory and membership, while the seats that would gain cannot act.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_multiplicity,
    'This constraint is one reading of the montevideo_statehood_criteria kernel: where exactly do the declaratory, constitutive, and hybrid readings diverge structurally?',
    'Cross-reading comparison of the three sibling constraints'' beneficiary and victim sets, exit profiles, and epsilon values, plus doctrinal review of ICJ and Badinter reasoning to see which premise each decision presupposes.',
    'If the constitutive reading is the better account of practice, the extraction measured here is attributed to the membership rules of the existing-state club rather than to a misapplied declaratory rule; the victim set (de facto authorities) would shrink and the beneficiary set (recognized states) would grow.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_multiplicity, conceptual, 'Kernel-reading location: recognition as evidence versus necessary condition versus legitimacy filter.').

omega_variable(
    criteria_determinacy,
    'Are the four criteria determinate enough to establish statehood without a recognition judgment being smuggled in as an assessment of ''effective government'' or ''capacity to enter relations''?',
    'Case-by-case coding of statehood opinions (ICJ, Badinter, EU and US recognition guidelines, UN admission practice) for how often each criterion is applied against an entity that later proved effective versus how often political objection precedes the finding.',
    'If the criteria are indeterminate in practice, the declaratory reading collapses into the constitutive one operationally, and the measured extraction belongs to the indeterminacy rather than to recognition politics as such.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(criteria_determinacy, empirical, 'Whether the objective criteria are operationally separable from recognition.').

omega_variable(
    recognition_denial_causes,
    'For entities that clearly meet the criteria and remain unrecognized, is denial driven by rival territorial claims (parent-state veto), by Security Council politics, or by independent judgment that the criteria are unmet?',
    'Comparative case studies of Kosovo, Taiwan, Western Sahara, Somaliland, Palestine, and Northern Cyprus, coding stated and actual grounds for non-recognition against the criteria record.',
    'If parent-state or P5 veto dominates, the extraction is a recognition-rents story and the declaratory reading''s victim set is confirmed; if criteria failure dominates, the arrangement is closer to genuine coordination and the claimed type should move toward rope.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(recognition_denial_causes, empirical, 'Causal attribution of non-recognition.').

omega_variable(
    coordination_extraction_boundary,
    'Is the recognition arrangement genuine coordination with extraction layered on it, or extraction with a coordination story as cover?',
    'Natural experiments from recognition waves and admissions (post-1990 Yugoslavia, post-2008 Kosovo, East Timor, South Sudan), checking whether treaty practice and dispute settlement actually require the recognition decision or could run on criteria compliance alone.',
    'If coordination is separable from the gate, the structure is a tangled rope with removable extraction; if not, part of the measured extraction is the price of coordination itself; if the gate is dispensable entirely, the arrangement may be a snare.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(coordination_extraction_boundary, conceptual, 'Separability of the coordination function from the recognition gate.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(montevideo_statehood_criteria__declaratory_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(mont_tr_t0, montevideo_statehood_criteria__declaratory_reading, theater_ratio, 0, 0.22).
narrative_ontology:measurement(mont_tr_t6, montevideo_statehood_criteria__declaratory_reading, theater_ratio, 6, 0.28).
narrative_ontology:measurement(mont_tr_t12, montevideo_statehood_criteria__declaratory_reading, theater_ratio, 12, 0.34).
narrative_ontology:measurement(mont_tr_t18, montevideo_statehood_criteria__declaratory_reading, theater_ratio, 18, 0.39).
narrative_ontology:measurement(mont_tr_t24, montevideo_statehood_criteria__declaratory_reading, theater_ratio, 24, 0.42).
narrative_ontology:measurement(mont_tr_t30, montevideo_statehood_criteria__declaratory_reading, theater_ratio, 30, 0.45).

% Extraction over time
narrative_ontology:measurement(mont_be_t0, montevideo_statehood_criteria__declaratory_reading, base_extractiveness, 0, 0.42).
narrative_ontology:measurement(mont_be_t6, montevideo_statehood_criteria__declaratory_reading, base_extractiveness, 6, 0.5).
narrative_ontology:measurement(mont_be_t12, montevideo_statehood_criteria__declaratory_reading, base_extractiveness, 12, 0.56).
narrative_ontology:measurement(mont_be_t18, montevideo_statehood_criteria__declaratory_reading, base_extractiveness, 18, 0.6).
narrative_ontology:measurement(mont_be_t24, montevideo_statehood_criteria__declaratory_reading, base_extractiveness, 24, 0.63).
narrative_ontology:measurement(mont_be_t30, montevideo_statehood_criteria__declaratory_reading, base_extractiveness, 30, 0.65).

% Suppression requirement over time
narrative_ontology:measurement(mont_su_t0, montevideo_statehood_criteria__declaratory_reading, suppression_requirement, 0, 0.62).
narrative_ontology:measurement(mont_su_t6, montevideo_statehood_criteria__declaratory_reading, suppression_requirement, 6, 0.55).
narrative_ontology:measurement(mont_su_t12, montevideo_statehood_criteria__declaratory_reading, suppression_requirement, 12, 0.6).
narrative_ontology:measurement(mont_su_t18, montevideo_statehood_criteria__declaratory_reading, suppression_requirement, 18, 0.66).
narrative_ontology:measurement(mont_su_t24, montevideo_statehood_criteria__declaratory_reading, suppression_requirement, 24, 0.68).
narrative_ontology:measurement(mont_su_t30, montevideo_statehood_criteria__declaratory_reading, suppression_requirement, 30, 0.7).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(montevideo_statehood_criteria__declaratory_reading, identity_coordination).
narrative_ontology:affects_constraint(montevideo_statehood_criteria__declaratory_reading, montevideo_statehood_criteria__constitutive_reading).
narrative_ontology:affects_constraint(montevideo_statehood_criteria__declaratory_reading, montevideo_statehood_criteria__hybrid_reading).

% DUAL FORMULATION NOTE:
% The Montevideo statehood criteria is a kernel with three readings. This file is the declaratory reading (criteria suffice; recognition is evidence). The constitutive reading treats recognition by existing states as the necessary condition; the hybrid reading adds normative legitimacy conditions. The readings share the kernel text but instantiate different constraints with different victim sets and different epsilon: under the declaratory reading, denial of recognition extracts from de facto authorities who already meet the criteria; under the constitutive reading, the same denial is the correct application of the rule.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
