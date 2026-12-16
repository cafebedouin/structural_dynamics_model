% ============================================================================
% CONSTRAINT STORY: legal_personhood_boundary__functional_capacity_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_legal_personhood_boundary__functional_capacity_reading, []).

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
 *   constraint_id: legal_personhood_boundary__functional_capacity_reading
 *   human_readable: Personhood by Demonstrable Cognitive Capacity
 *   domain: legal_philosophy/constitutional_law/rights_theory
 *
 * SUMMARY:
 *   The legal personhood boundary is a kernel: one persisting commitment
 *   about who counts as a rights-holder, read differently by different
 *   traditions. This story instantiates the functional-capacity reading:
 *   legal personhood should track demonstrable cognitive capacity (sentience,
 *   self-awareness, rationality) regardless of species. The standing
 *   arrangement under contest is the current boundary, which grants
 *   personhood to every born human and to corporations while denying it to
 *   non-human animals whose capacities overlap with or exceed those of
 *   marginal humans, and which holds sentient animals as property. Assessed
 *   by this reading's lights, the arrangement is an enforced allocation
 *   rather than a natural fact: it coordinates a genuine problem (determining
 *   who can hold rights, sue, own, be represented) and simultaneously
 *   extracts from the capacity-bearers it excludes. The claimed type and the
 *   metrics are authored independently: the claim is tangled rope
 *   (coordination plus asymmetric extraction), while the metrics describe
 *   substantial extraction and suppression. Sibling readings of the same
 *   kernel (restrictive anthropocentric, developmental potentiality) are
 *   separate constraints linked through the family; the disagreement among
 *   them is located in the criterion of the boundary, not in its function.
 *
 * KEY AGENTS:
 *   - courts_and_tribunals: Boundary administrator (institutional/constrained) â applies the personhood criterion and controls standing
 *   - legislative_bodies: Boundary codifier (institutional/arbitrage) â defines legal personhood and animal status by statute
 *   - animal_use_industries: Primary beneficiary (powerful/mobile) â captures the value of animal property status
 *   - corporate_legal_persons: Beneficiary (powerful/arbitrage) â holds personhood without sentience
 *   - cognitively_sophisticated_animals: Primary target (powerless/constrained) â capacity-bearers denied standing
 *   - farmed_animals: Primary target (powerless/trapped) â bears the largest volume of costs
 *   - comparative_cognition_researchers: Analytical observer (analytical/analytical) â supplies the capacity evidence
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(legal_personhood_boundary__functional_capacity_reading, 0.74).
domain_priors:suppression_score(legal_personhood_boundary__functional_capacity_reading, 0.8).
domain_priors:theater_ratio(legal_personhood_boundary__functional_capacity_reading, 0.46).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(legal_personhood_boundary__functional_capacity_reading, extractiveness, 0.74).
narrative_ontology:constraint_metric(legal_personhood_boundary__functional_capacity_reading, suppression_requirement, 0.8).
narrative_ontology:constraint_metric(legal_personhood_boundary__functional_capacity_reading, theater_ratio, 0.46).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(legal_personhood_boundary__functional_capacity_reading, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(legal_personhood_boundary__functional_capacity_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(legal_personhood_boundary__functional_capacity_reading, tangled_rope).
narrative_ontology:human_readable(legal_personhood_boundary__functional_capacity_reading, "Personhood by Demonstrable Cognitive Capacity").
narrative_ontology:topic_domain(legal_personhood_boundary__functional_capacity_reading, "legal_philosophy/constitutional_law/rights_theory").

domain_priors:requires_active_enforcement(legal_personhood_boundary__functional_capacity_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(legal_personhood_boundary__functional_capacity_reading, 'b6d595ac-ad41-401a-bccf-1f4e2712b6c8').
narrative_ontology:cs_kernel_codification('b6d595ac-ad41-401a-bccf-1f4e2712b6c8', fixed_text).
narrative_ontology:cs_authority_grounding('b6d595ac-ad41-401a-bccf-1f4e2712b6c8', lineage).
narrative_ontology:cs_interpretation_layer_present('b6d595ac-ad41-401a-bccf-1f4e2712b6c8').
narrative_ontology:cs_reading_relation('b6d595ac-ad41-401a-bccf-1f4e2712b6c8', legal_personhood_boundary__restrictive_anthropocentric_reading, forecloses).
narrative_ontology:cs_reading_relation('b6d595ac-ad41-401a-bccf-1f4e2712b6c8', legal_personhood_boundary__developmental_potentiality_reading, influences).
narrative_ontology:cs_axiom('b6d595ac-ad41-401a-bccf-1f4e2712b6c8', foundational, capacity_sufficiency_across_species).
narrative_ontology:cs_axiom_status(capacity_sufficiency_across_species, holdable).
narrative_ontology:cs_axiom_grounding('b6d595ac-ad41-401a-bccf-1f4e2712b6c8', capacity_sufficiency_across_species, empirically_contingent).
narrative_ontology:cs_axiom('b6d595ac-ad41-401a-bccf-1f4e2712b6c8', foundational, species_membership_has_no_moral_weight).
narrative_ontology:cs_axiom_status(species_membership_has_no_moral_weight, holdable).
narrative_ontology:cs_axiom_grounding('b6d595ac-ad41-401a-bccf-1f4e2712b6c8', species_membership_has_no_moral_weight, deontological).
narrative_ontology:cs_reference_frame('b6d595ac-ad41-401a-bccf-1f4e2712b6c8', capacity_tracking_legal_personhood).
narrative_ontology:cs_drift_state('b6d595ac-ad41-401a-bccf-1f4e2712b6c8', contemporary_industrial_animal_use_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('b6d595ac-ad41-401a-bccf-1f4e2712b6c8', '').
narrative_ontology:cs_kernel_id(legal_personhood_boundary__functional_capacity_reading, legal_personhood_boundary).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(legal_personhood_boundary__functional_capacity_reading, animal_use_industries).
narrative_ontology:constraint_beneficiary(legal_personhood_boundary__functional_capacity_reading, corporate_legal_persons).
narrative_ontology:constraint_victim(legal_personhood_boundary__functional_capacity_reading, cognitively_sophisticated_animals).
narrative_ontology:constraint_victim(legal_personhood_boundary__functional_capacity_reading, farmed_animals).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Decide standing, habeas, and property questions that fix who can be a party. Courts have recognized animal sentience in welfare and custody contexts while refusing legal personhood; precedent, statutory text, and constitutional doctrine bound what they can do. They administer the boundary and could reinterpret it incrementally.
narrative_ontology:constraint_stakeholder(legal_personhood_boundary__functional_capacity_reading, courts_and_tribunals, agenda_setter,
    institutional, generational, constrained, national).

% Codify who counts as a legal person and what animals are (property, or a special statutory category). They enact welfare statutes that regulate treatment without changing property status, define standing for animal-related suits, and charter corporate persons. They can amend the boundary but face entrenched economic and constitutional constraints.
narrative_ontology:constraint_stakeholder(legal_personhood_boundary__functional_capacity_reading, legislative_bodies, agenda_setter,
    institutional, generational, arbitrage, national).

% Agriculture, research, and entertainment depend on animals remaining property, which lets them confine, use, and kill sentient animals as inputs. They capture the economic value of that allocation and defend it as a settled property regime. Their capital is mobile across jurisdictions, but their core activity depends on the boundary persisting somewhere.
narrative_ontology:constraint_stakeholder(legal_personhood_boundary__functional_capacity_reading, animal_use_industries, beneficiary,
    powerful, generational, mobile, global).

% Hold legal personhood without sentience: they can own property, contract, sue, and claim speech rights. They benefit from a boundary that is not actually tied to capacity, since a pure capacity criterion would force their standing to be re-described as an artificial-entity grant. They have counsel, charters, and forum-shopping options.
narrative_ontology:constraint_stakeholder(legal_personhood_boundary__functional_capacity_reading, corporate_legal_persons, beneficiary,
    powerful, generational, arbitrage, national).

% Meet or exceed cognitive benchmarks used for humans in many respects (self-recognition, planning, tool use, social memory) but cannot hold rights, own property, or bring claims; they are property or under wardship. Some are protected by welfare and endangered-species statutes, but none can be a plaintiff. Confinement, research, and habitat loss are the main costs they bear.
narrative_ontology:constraint_stakeholder(legal_personhood_boundary__functional_capacity_reading, cognitively_sophisticated_animals, payer,
    powerless, biographical, constrained, global).

% Bear the largest volume of the arrangement's costs: bred, confined, and killed by the billion as property, with welfare statutes regulating some methods but not the use itself. They have no standing, no counsel, and no exit; their cognition (pigs, chickens, fish) overlaps with capacity benchmarks applied to humans elsewhere.
narrative_ontology:constraint_stakeholder(legal_personhood_boundary__functional_capacity_reading, farmed_animals, payer,
    powerless, biographical, trapped, global).

% Study animal minds and occasionally testify about what capacities animals demonstrably have. They neither collect from the boundary nor bear its costs; their work supplies the evidence a capacity criterion would use, and their methods are contested by other researchers who question cross-species measurement.
narrative_ontology:constraint_stakeholder(legal_personhood_boundary__functional_capacity_reading, comparative_cognition_researchers, observer,
    analytical, biographical, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(legal_personhood_boundary__functional_capacity_reading, animal_use_industries).
narrative_ontology:fixing_cost_class(legal_personhood_boundary__functional_capacity_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides the legal system with a single determinate answer to who can hold rights and duties, sue and be sued, own property, be represented, and receive the law's protection, so that courts, legislatures, and transacting parties can coordinate without adjudicating each entity's capacities case by case.
% TRANSFER_FUNCTION: Moves legal protection by species: born humans and corporate entities receive rights-bearing status, while sentient non-humans carry the burdens of property status (confinement, use, killing) without standing; the economic gains of that allocation flow to the industries that use them and to their consumers.
% ABSENT_VOICES: Non-human animals cannot litigate, testify, or vote; future AI systems have no claimant; ecosystems are not represented as such in most jurisdictions. Their interests appear only through human proxies (advocates, researchers, welfare statutes), who do not bear their costs. Dissenting jurists and comparative-cognition researchers speak from inside human institutions but not from the affected seats.
% DISAPPEARANCE_RATIONALE: If the species-based boundary vanished overnight, property law, animal agriculture, biomedical research, and standing doctrine would all have to reorganize: billions of animals held as property would become rights-holders whose use would require a different justification, and courts would face a large docket of representation questions.
% FOUNDING_PROBLEM: Legal systems needed a determinate, administrable criterion for who can hold rights and duties and appear before the law; species membership supplied a cheap, stable proxy that avoided adjudicating cognition case by case.
% FOUNDING_PROBLEM_CORROBORATION: Courts and legislatures attest that the species criterion still solves an administration problem (determinacy, avoiding open-ended standing). Comparative-cognition researchers and animal-law scholars attest from outside the benefiting parties that the proxy no longer tracks the capacity facts (the 2012 Cambridge Declaration on Consciousness is a widely cited external attestation). Animal-use industries attest the property regime's economic necessity. No single source outside the benefiting parties settles the status.
narrative_ontology:disappearance_verdict(legal_personhood_boundary__functional_capacity_reading, world_rearranges).
narrative_ontology:founding_problem_status(legal_personhood_boundary__functional_capacity_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(legal_personhood_boundary__functional_capacity_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(legal_personhood_boundary__functional_capacity_reading, 'none', 1).
narrative_ontology:epsilon_provenance(legal_personhood_boundary__functional_capacity_reading, 0.74, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(legal_personhood_boundary__functional_capacity_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(legal_personhood_boundary__functional_capacity_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(legal_personhood_boundary__functional_capacity_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is high (0.74 at the end of the interval) because the boundary authorizes the confinement, use, and killing of sentient beings while denying them standing to contest it. Suppression is higher (0.80) because persistence depends on enforcement: property law, standing doctrine, and the absence of any forum in which the excluded can be a party. Theater is moderate-high and rising (0.46): welfare statutes perform protection while leaving property status intact, so an increasing share of activity is legitimating rather than protective. Accessibility collapse (0.60) is partial: alternatives exist (wardship, welfare regulation, rights-of-nature grants) but none reaches personhood. Resistance (0.45) is moderate: advocacy, habeas litigation, and comparative-cognition evidence contest the boundary without displacing it. All three measurement series share one six-point time grid (0, 6, 12, 18, 24, 30), so each metric is authored at every examined point; no metric is sampled on a different grid.
 *
 * PERSPECTIVAL GAP:
 *   From the courts' seat the boundary is an administrable, textually grounded rule that avoids open-ended standing; from the animals' seat it is an enforced exclusion with no voice; from the industries' seat it is the legal infrastructure of their business; from the researchers' seat it is an empirical question the law has not caught up with. The engine computes per-seat classifications from power and exit options, so these seats should diverge even though they share one constraint.
 *
 * DIRECTIONALITY LOGIC:
 *   Animal-use industries and corporate legal persons collect from the boundary as drawn: they are declared beneficiaries and should compute near the beneficiary end of directionality (low d). Cognitively sophisticated animals and farmed animals are declared victims: they bear the costs and have no exit, with farmed animals trapped (nearest the full-target end) and cognitively sophisticated animals constrained (some welfare and endangered-species protections exist, but no standing). Courts and legislatures are agenda setters: they administer the boundary without being declared beneficiaries or victims, so their directionality falls to the power-atom derivation. Comparative-cognition researchers sit as analytical observers: neither collecting nor paying.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem (a determinate criterion for rights-holding) is still live at the coordination layer, while the species proxy's epistemic warrant has been eroded by comparative-cognition evidence. Classifying the constraint as tangled rope keeps both halves visible: the coordination function is real, and the extraction is not merely the cost of coordination. If the species boundary were pure extraction, the coordination function would be a cover story; if it were pure coordination, the victims' costs would be an externality of administration. The reading's classification is the claim that both are true at once.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement among the readings of the legal_personhood_boundary kernel located, and what would a sibling reading change structurally?',
    'Compare the sibling constraints'' authored extractiveness, victim sets, and beneficiary sets: the restrictive anthropocentric reading confines the set to born humans with capacity; the developmental potentiality reading makes any human trajectory holder a rights-bearer.',
    'If the disagreement is at the criterion (species filter, potential, capacity), the readings'' extractiveness values should diverge mainly through the size of the excluded set; if it is at the function of personhood, they would converge.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Reading-relative location of the kernel disagreement: the criterion of personhood, not its function.').

omega_variable(
    marginal_case_human_status,
    'Does tying personhood to demonstrable capacity demote humans with profound cognitive impairment, and does this reading require a dignity floor that is not itself capacity-based?',
    'Specify the reading''s treatment of marginal cases (graded moral status, subject-of-a-life criterion, or a non-capacity dignity floor) and check it against constitutional dignity jurisprudence.',
    'If no floor is specified, the victim set expands to marginal-case humans and the reading''s extraction profile changes; if a floor is specified, the criterion is not purely capacity-based and the species boundary returns partly.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(marginal_case_human_status, conceptual, 'Marginal-case humans under a capacity criterion.').

omega_variable(
    capacity_measurement_species_bias,
    'Are the capacity tests (self-recognition, planning, language, theory of mind) species-neutral measurements of mind, or human-relative benchmarks that smuggle the species criterion back in through test design?',
    'Comparative-cognition methodology review: convergent-validity studies across sensory and motor modalities, and adjudication of contested claims (mirror self-recognition in cetaceans, corvid planning).',
    'If the tests are human-relative, the functional criterion reproduces the anthropocentric reading''s results under a different name, and the measured extraction is not reduced by adopting it.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(capacity_measurement_species_bias, empirical, 'Whether capacity measurement is species-neutral.').

omega_variable(
    holistic_entity_exclusion,
    'Does a capacity criterion exclude non-sentient wholes (rivers, ecosystems, species) that some legal systems have made persons, and is that exclusion a feature or a cost?',
    'Comparative law of rights-of-nature grants (Whanganui River, Atrato River) and normative analysis of whether standing should track sentience or relational interests.',
    'If holistic personhood is defensible, the functional-capacity reading''s victim set is smaller than a rights-of-nature reading''s, and its universality claim is partial.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(holistic_entity_exclusion, conceptual, 'Ecosystems and other wholes under a capacity criterion.').

omega_variable(
    future_ai_claimant,
    'If an artificial system demonstrated the functional capacities this reading requires, would it be a person, and what test would be non-gameable?',
    'Specification of operationalized capacity tests (self-model, planning, valence) and adversarial evaluation of systems trained to pass them.',
    'If AI systems can satisfy the criterion, the reading''s victim set is prospective and open-ended, and the boundary''s administration becomes a live technical problem rather than a species question.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(future_ai_claimant, empirical, 'Future AI systems under the capacity criterion.').

omega_variable(
    welfare_regulation_function,
    'Do welfare statutes reduce the costs borne by animals, or do they stabilize the property regime by making its continuation appear regulated and legitimate?',
    'Measure welfare outcomes (morbidity, behavioral needs, mortality) before and after statutory regimes, compare jurisdictions with and without them, and examine whether the statutes expand standing.',
    'If welfare statutes are mainly legitimating, theater is higher than authored and the coordination function is weaker; if they genuinely reduce harm, part of the measured extraction is being corrected from within.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(welfare_regulation_function, empirical, 'Function of the welfare-regulatory layer.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(legal_personhood_boundary__functional_capacity_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(lega_tr_t0, legal_personhood_boundary__functional_capacity_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement(lega_tr_t6, legal_personhood_boundary__functional_capacity_reading, theater_ratio, 6, 0.24).
narrative_ontology:measurement(lega_tr_t12, legal_personhood_boundary__functional_capacity_reading, theater_ratio, 12, 0.3).
narrative_ontology:measurement(lega_tr_t18, legal_personhood_boundary__functional_capacity_reading, theater_ratio, 18, 0.36).
narrative_ontology:measurement(lega_tr_t24, legal_personhood_boundary__functional_capacity_reading, theater_ratio, 24, 0.41).
narrative_ontology:measurement(lega_tr_t30, legal_personhood_boundary__functional_capacity_reading, theater_ratio, 30, 0.46).

% Extraction over time
narrative_ontology:measurement(lega_be_t0, legal_personhood_boundary__functional_capacity_reading, base_extractiveness, 0, 0.56).
narrative_ontology:measurement(lega_be_t6, legal_personhood_boundary__functional_capacity_reading, base_extractiveness, 6, 0.62).
narrative_ontology:measurement(lega_be_t12, legal_personhood_boundary__functional_capacity_reading, base_extractiveness, 12, 0.66).
narrative_ontology:measurement(lega_be_t18, legal_personhood_boundary__functional_capacity_reading, base_extractiveness, 18, 0.7).
narrative_ontology:measurement(lega_be_t24, legal_personhood_boundary__functional_capacity_reading, base_extractiveness, 24, 0.72).
narrative_ontology:measurement(lega_be_t30, legal_personhood_boundary__functional_capacity_reading, base_extractiveness, 30, 0.74).

% Suppression requirement over time
narrative_ontology:measurement(lega_su_t0, legal_personhood_boundary__functional_capacity_reading, suppression_requirement, 0, 0.58).
narrative_ontology:measurement(lega_su_t6, legal_personhood_boundary__functional_capacity_reading, suppression_requirement, 6, 0.63).
narrative_ontology:measurement(lega_su_t12, legal_personhood_boundary__functional_capacity_reading, suppression_requirement, 12, 0.68).
narrative_ontology:measurement(lega_su_t18, legal_personhood_boundary__functional_capacity_reading, suppression_requirement, 18, 0.73).
narrative_ontology:measurement(lega_su_t24, legal_personhood_boundary__functional_capacity_reading, suppression_requirement, 24, 0.77).
narrative_ontology:measurement(lega_su_t30, legal_personhood_boundary__functional_capacity_reading, suppression_requirement, 30, 0.8).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(legal_personhood_boundary__functional_capacity_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(legal_personhood_boundary__functional_capacity_reading, legal_personhood_boundary__restrictive_anthropocentric_reading).
narrative_ontology:affects_constraint(legal_personhood_boundary__functional_capacity_reading, legal_personhood_boundary__developmental_potentiality_reading).

% DUAL FORMULATION NOTE:
% Constraint family: legal_personhood_boundary. One kernel (who counts as a legal person), three readings (restrictive anthropocentric, functional capacity, developmental potentiality). Each is a separate extractiveness-invariant constraint: they share the referent (the standing personhood boundary) but differ on the criterion, so their extractiveness, beneficiary/victim sets, and seat classifications diverge. This story models the capacity criterion; the anthropocentric reading keeps the species filter, the developmental reading replaces capacity with potential.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
