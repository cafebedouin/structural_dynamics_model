% ============================================================================
% CONSTRAINT STORY: dharmasastra_corpus__orthodox_literalist
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_dharmasastra_corpus__orthodox_literalist, []).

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
    narrative_ontology:cs_interpretation_layer_present/1,
    narrative_ontology:cs_kernel_id/2,
    narrative_ontology:cs_reading_relation/3,
    narrative_ontology:cs_axiom/3,
    narrative_ontology:cs_axiom_status/2,
    narrative_ontology:cs_axiom_grounding/3,
    narrative_ontology:cs_created_at/2,
    narrative_ontology:epsilon_provenance/5,
    narrative_ontology:human_readable/2,
    narrative_ontology:topic_domain/2.

/* ==========================================================================
   1. NARRATIVE CONTEXT
   ========================================================================== */

/**
 * CONSTRAINT IDENTIFICATION
 *   constraint_id: dharmasastra_corpus__orthodox_literalist
 *   human_readable: Orthodox Literalist Dharmasastra Authority
 *   domain: religious law / textual interpretation / normative authority
 *
 * SUMMARY:
 *   This story is the orthodox_literalist reading of the dharmasastra_corpus
 *   kernel: the prescriptions, especially varna/jati hierarchy, are eternal
 *   revealed truth requiring literal observance. The sibling readings are
 *   reformist_contextual (ethical core separable from time-bound caste
 *   prescriptions) and abolitionist_rejection (the corpus and caste order
 *   have no remaining legitimate authority). This reading is generated as a
 *   clean e-invariant constraint; the kernel contest is routed to omegas and
 *   cs_structure rather than folded into the metrics. The claimed type is
 *   tangled_rope: the corpus coordinates ritual and legal order, but the
 *   hierarchy also extracts from Dalit, Shudra, and women's positions under
 *   active enforcement.
 *
 * KEY AGENTS:
 *   - orthodox_brahmin_scholars: agenda setter and beneficiary (organized/identity_locked) - interpret and enforce the corpus
 *   - upper_caste_landholders: beneficiary (powerful/mobile) - collect status and surplus
 *   - dalit_outcastes: payer (powerless/trapped) - bear pollution and coercion
 *   - shudra_laborers: payer (powerless/constrained) - bear service labor and exclusion
 *   - women_excluded_from_ritual: payer (powerless/constrained) - bear ritual exclusion and household restrictions
 *   - caste_reform_movements: excluded (organized/mobile) - challenge the reading from outside
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(dharmasastra_corpus__orthodox_literalist, 0.86).
domain_priors:suppression_score(dharmasastra_corpus__orthodox_literalist, 0.88).
domain_priors:theater_ratio(dharmasastra_corpus__orthodox_literalist, 0.32).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(dharmasastra_corpus__orthodox_literalist, extractiveness, 0.86).
narrative_ontology:constraint_metric(dharmasastra_corpus__orthodox_literalist, suppression_requirement, 0.88).
narrative_ontology:constraint_metric(dharmasastra_corpus__orthodox_literalist, theater_ratio, 0.32).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(dharmasastra_corpus__orthodox_literalist, accessibility_collapse, 0.68).
narrative_ontology:constraint_metric(dharmasastra_corpus__orthodox_literalist, resistance, 0.58).

% --- Constraint claim ---
narrative_ontology:constraint_claim(dharmasastra_corpus__orthodox_literalist, tangled_rope).
narrative_ontology:human_readable(dharmasastra_corpus__orthodox_literalist, "Orthodox Literalist Dharmasastra Authority").
narrative_ontology:topic_domain(dharmasastra_corpus__orthodox_literalist, "religious law / textual interpretation / normative authority").

domain_priors:requires_active_enforcement(dharmasastra_corpus__orthodox_literalist).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(dharmasastra_corpus__orthodox_literalist, '3e54e522-eb56-4f90-b3b6-8c1aab23b201').
narrative_ontology:cs_kernel_codification('3e54e522-eb56-4f90-b3b6-8c1aab23b201', fixed_text).
narrative_ontology:cs_authority_grounding('3e54e522-eb56-4f90-b3b6-8c1aab23b201', lineage).
narrative_ontology:cs_interpretation_layer_present('3e54e522-eb56-4f90-b3b6-8c1aab23b201').
narrative_ontology:cs_reading_relation('3e54e522-eb56-4f90-b3b6-8c1aab23b201', dharmasastra_corpus__reformist_contextual, forecloses).
narrative_ontology:cs_reading_relation('3e54e522-eb56-4f90-b3b6-8c1aab23b201', dharmasastra_corpus__abolitionist_rejection, forecloses).
narrative_ontology:cs_axiom('3e54e522-eb56-4f90-b3b6-8c1aab23b201', foundational, dharmasastra_eternal_revealed_authority).
narrative_ontology:cs_axiom_status(dharmasastra_eternal_revealed_authority, holdable).
narrative_ontology:cs_axiom_grounding('3e54e522-eb56-4f90-b3b6-8c1aab23b201', dharmasastra_eternal_revealed_authority, theological).
narrative_ontology:cs_axiom('3e54e522-eb56-4f90-b3b6-8c1aab23b201', foundational, literal_varna_ashrama_observance).
narrative_ontology:cs_axiom_status(literal_varna_ashrama_observance, holdable).
narrative_ontology:cs_axiom_grounding('3e54e522-eb56-4f90-b3b6-8c1aab23b201', literal_varna_ashrama_observance, deontological).
narrative_ontology:cs_created_at('3e54e522-eb56-4f90-b3b6-8c1aab23b201', '').
narrative_ontology:cs_kernel_id(dharmasastra_corpus__orthodox_literalist, dharmasastra_corpus).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(dharmasastra_corpus__orthodox_literalist, orthodox_brahmin_scholars).
narrative_ontology:constraint_beneficiary(dharmasastra_corpus__orthodox_literalist, upper_caste_landholders).
narrative_ontology:constraint_victim(dharmasastra_corpus__orthodox_literalist, dalit_outcastes).
narrative_ontology:constraint_victim(dharmasastra_corpus__orthodox_literalist, shudra_laborers).
narrative_ontology:constraint_victim(dharmasastra_corpus__orthodox_literalist, women_excluded_from_ritual).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Interpret and transmit the Dharmasastra corpus, adjudicate ritual status, and defend literal observance. They receive deference, ritual authority, and material support from the hierarchy; their professional and religious identity is fused with the corpus, making exit from the interpretive role costly.
narrative_ontology:constraint_stakeholder(dharmasastra_corpus__orthodox_literalist, orthodox_brahmin_scholars, agenda_setter,
    organized, generational, identity_locked, national).
narrative_ontology:stakeholder_secondary_role(dharmasastra_corpus__orthodox_literalist, orthodox_brahmin_scholars, beneficiary).

% Hold land, labor claims, and marriage alliances privileged by caste order. The arrangement secures deference and surplus from lower-caste households; they can move among localities but remain invested in the status order.
narrative_ontology:constraint_stakeholder(dharmasastra_corpus__orthodox_literalist, upper_caste_landholders, beneficiary,
    powerful, generational, mobile, regional).

% Are assigned polluted status, excluded from temples, wells, and many occupations, and bear coercive labor and untouchability. Exit is blocked by the local enforcement of caste and by limited access to land and education.
narrative_ontology:constraint_stakeholder(dharmasastra_corpus__orthodox_literalist, dalit_outcastes, payer,
    powerless, biographical, trapped, local).

% Perform agricultural and service labor for upper-caste households and are denied access to Vedic learning and ritual authority. Some economic mobility exists, but caste status constrains where they can live, marry, and worship.
narrative_ontology:constraint_stakeholder(dharmasastra_corpus__orthodox_literalist, shudra_laborers, payer,
    powerless, biographical, constrained, local).

% Are denied full ritual agency and Vedic study under the orthodox reading, and their status is mediated through household and caste roles. They bear restrictions on mobility, marriage, and property while the arrangement assigns them the burden of maintaining purity.
narrative_ontology:constraint_stakeholder(dharmasastra_corpus__orthodox_literalist, women_excluded_from_ritual, payer,
    powerless, biographical, constrained, local).

% Challenge literal caste observance from outside orthodox interpretive authority, offering reformist, anti-caste, and feminist readings. They can organize publics and litigation but cannot alter the orthodox reading's own textual authority.
narrative_ontology:constraint_stakeholder(dharmasastra_corpus__orthodox_literalist, caste_reform_movements, excluded,
    organized, generational, mobile, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(dharmasastra_corpus__orthodox_literalist, upper_caste_landholders).
narrative_ontology:fixing_cost_class(dharmasastra_corpus__orthodox_literalist, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Coordinates ritual purity, life-cycle rites, inheritance, dispute resolution, and social roles in a decentralized society by giving a shared normative framework for dharma and status.
% TRANSFER_FUNCTION: Moves labor, ritual services, deference, land and household surplus, and reproductive labor from Dalit, Shudra, and women's positions toward upper-caste households and Brahmin ritual authorities, while transmitting status and merit upward within the hierarchy.
% ABSENT_VOICES: Dalit, Shudra, and women critics, along with anti-caste reform movements, would object that the reading sanctifies hierarchy. They are present in society but excluded from the orthodox interpretive authority that defines the constraint.
% DISAPPEARANCE_RATIONALE: Caste-marked marriage, inheritance, temple access, labor relations, and ritual status would reorganize if the orthodox reading lost enforcement; the social order is materially dependent on it, even though some elements would persist through other institutions.
% FOUNDING_PROBLEM: How to order ritual purity, life-cycle duties, inheritance, and social roles in a decentralized society without a single centralized state.
% FOUNDING_PROBLEM_CORROBORATION: Orthodox Brahmin scholars attest that the founding problem is still live and requires literal authority. Constitutional and legal authorities, Dalit movements, feminist critics, and independent historians attest that the problem has been transformed or superseded. No single outside source settles the dispute.
narrative_ontology:disappearance_verdict(dharmasastra_corpus__orthodox_literalist, world_rearranges).
narrative_ontology:founding_problem_status(dharmasastra_corpus__orthodox_literalist, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(dharmasastra_corpus__orthodox_literalist, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(dharmasastra_corpus__orthodox_literalist, 'none', 1).
narrative_ontology:epsilon_provenance(dharmasastra_corpus__orthodox_literalist, 0.86, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(dharmasastra_corpus__orthodox_literalist_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(dharmasastra_corpus__orthodox_literalist, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(dharmasastra_corpus__orthodox_literalist_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is high (0.86) because the hierarchy transfers labor, status, and ritual access asymmetrically; suppression is higher (0.88) because caste and gender penalties enforce compliance. Theater is moderate (0.32): much ritual and legal work is real coordination, but a share defends status distinctions rather than carrying out the corpus's adjudicative functions. Accessibility collapse (0.68) reflects that alternatives exist but are costly; resistance (0.58) reflects anti-caste and feminist challenge. The measurement series share one time grid so every metric is authored at every examined point.
 *
 * PERSPECTIVAL GAP:
 *   From the Brahmin scholar's seat the arrangement is legitimate transmitted authority; from upper-caste landholders it secures status and surplus; from Dalit, Shudra, and women's seats the same structure is enforced subordination. The engine computes these seat differences from power, exit, and beneficiary/victim declarations rather than from the reading's self-description.
 *
 * DIRECTIONALITY LOGIC:
 *   The declared beneficiaries are the seats that collect authority and surplus: orthodox Brahmin scholars and upper-caste landholders. The declared victims are the seats that bear the costs: Dalit outcastes, Shudra laborers, and women excluded from ritual. Victim seats are authored with payer roles and constrained or trapped exits; beneficiary seats have lower directionality toward the constraint.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification prevents the orthodox reading's self-description as pure coordination from erasing the extraction. Because victims and active enforcement are declared, the arrangement cannot be certified as a simple rope. The founding problem is marked contested rather than dead, since the parties dispute whether the coordination problem remains live; that avoids converting an unresolved normative dispute into a capture verdict by fiat.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This constraint is one reading (orthodox_literalist) of the dharmasastra_corpus kernel; where does it diverge structurally from reformist_contextual and abolitionist_rejection?',
    'Compare the readings'' axioms and victim sets: reformist_contextual separates the ethical core from time-bound caste prescriptions; abolitionist_rejection denies that any legitimate authority remains.',
    'If the divergence is at the authority premise, the readings are mutually exclusive within one framework; if at application, they can coexist across institutions.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Kernel reading location and sibling structural delta.').

omega_variable(
    varna_jati_scope,
    'Do the prescriptions govern varna (idealized categories) or jati (local endogamous groups), and how expansive is the victim set?',
    'Historical and ethnographic analysis of Dharmasastra commentary alongside local caste practice.',
    'If jati is the operative referent, the victim set and extraction are broader than a varna-only reading would show.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(varna_jati_scope, empirical, 'Varna versus jati scope.').

omega_variable(
    coordination_capture_boundary,
    'Is the hierarchy''s coordination function (ritual order, dispute resolution) separable from upper-caste capture?',
    'Compare coordination outcomes under non-hierarchical interpretive readings and in communities that have adopted them.',
    'If separable, much measured extraction is capture; if not, some extraction is the cost of coordination.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(coordination_capture_boundary, conceptual, 'Coordination versus capture in the hierarchy.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(dharmasastra_corpus__orthodox_literalist, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(dhar_tr_t0, dharmasastra_corpus__orthodox_literalist, theater_ratio, 0, 0.1).
narrative_ontology:measurement(dhar_tr_t6, dharmasastra_corpus__orthodox_literalist, theater_ratio, 6, 0.15).
narrative_ontology:measurement(dhar_tr_t12, dharmasastra_corpus__orthodox_literalist, theater_ratio, 12, 0.2).
narrative_ontology:measurement(dhar_tr_t18, dharmasastra_corpus__orthodox_literalist, theater_ratio, 18, 0.24).
narrative_ontology:measurement(dhar_tr_t24, dharmasastra_corpus__orthodox_literalist, theater_ratio, 24, 0.28).
narrative_ontology:measurement(dhar_tr_t30, dharmasastra_corpus__orthodox_literalist, theater_ratio, 30, 0.32).

% Extraction over time
narrative_ontology:measurement(dhar_be_t0, dharmasastra_corpus__orthodox_literalist, base_extractiveness, 0, 0.62).
narrative_ontology:measurement(dhar_be_t6, dharmasastra_corpus__orthodox_literalist, base_extractiveness, 6, 0.7).
narrative_ontology:measurement(dhar_be_t12, dharmasastra_corpus__orthodox_literalist, base_extractiveness, 12, 0.76).
narrative_ontology:measurement(dhar_be_t18, dharmasastra_corpus__orthodox_literalist, base_extractiveness, 18, 0.81).
narrative_ontology:measurement(dhar_be_t24, dharmasastra_corpus__orthodox_literalist, base_extractiveness, 24, 0.84).
narrative_ontology:measurement(dhar_be_t30, dharmasastra_corpus__orthodox_literalist, base_extractiveness, 30, 0.86).

% Suppression requirement over time
narrative_ontology:measurement(dhar_su_t0, dharmasastra_corpus__orthodox_literalist, suppression_requirement, 0, 0.66).
narrative_ontology:measurement(dhar_su_t6, dharmasastra_corpus__orthodox_literalist, suppression_requirement, 6, 0.72).
narrative_ontology:measurement(dhar_su_t12, dharmasastra_corpus__orthodox_literalist, suppression_requirement, 12, 0.78).
narrative_ontology:measurement(dhar_su_t18, dharmasastra_corpus__orthodox_literalist, suppression_requirement, 18, 0.82).
narrative_ontology:measurement(dhar_su_t24, dharmasastra_corpus__orthodox_literalist, suppression_requirement, 24, 0.85).
narrative_ontology:measurement(dhar_su_t30, dharmasastra_corpus__orthodox_literalist, suppression_requirement, 30, 0.88).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(dharmasastra_corpus__orthodox_literalist, identity_coordination).
narrative_ontology:affects_constraint(dharmasastra_corpus__orthodox_literalist, dharmasastra_corpus__reformist_contextual).
narrative_ontology:affects_constraint(dharmasastra_corpus__orthodox_literalist, dharmasastra_corpus__abolitionist_rejection).

% DUAL FORMULATION NOTE:
% The dharmasastra_corpus kernel decomposes into three readings: orthodox_literalist, reformist_contextual, and abolitionist_rejection. They share the corpus but differ in authority, victim set, and extractiveness; linking edges record that the orthodox reading shapes the legitimacy environment of its siblings.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
