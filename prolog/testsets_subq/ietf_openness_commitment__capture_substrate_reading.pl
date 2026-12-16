% ============================================================================
% CONSTRAINT STORY: ietf_openness_commitment__capture_substrate_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_ietf_openness_commitment__capture_substrate_reading, []).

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
 *   constraint_id: ietf_openness_commitment__capture_substrate_reading
 *   human_readable: IETF Openness Commitment as Capture Substrate
 *   domain: technology_governance/internet_standards/institutional_economics
 *
 * SUMMARY:
 *   The IETF's openness commitment is conventionally described as a neutral
 *   coordination substrate: anyone may join mailing lists, working groups
 *   seek rough consensus, and running code disciplines proposals. This
 *   reading treats that substrate as the mechanism through which resource
 *   advantage becomes encoded gatekeeping. Firms with full-time standards
 *   staff, implementation capacity, and operational scale can shape charters,
 *   author drafts, and supply the reference implementations that define what
 *   counts as running code. The resulting specifications are formally open,
 *   but optional extensions, compliance profiles, and operational assumptions
 *   can favor the architectures of large platforms. Small implementers and
 *   end users bear the compatibility and lock-in costs. The constraint is
 *   claimed as tangled rope because the same process performs real
 *   interoperability coordination while distributing its gains
 *   asymmetrically.
 *
 * KEY AGENTS:
 *   - large_platform_operators: beneficiary and agenda-setter (institutional/mobile) â collects protocol authority and reduced compliance costs
 *   - small_implementers: primary payer (moderate/constrained) â bears implementation and compatibility costs
 *   - end_users: diffuse payer (powerless/constrained) â bears lock-in and incompatibility
 *   - ietf_process_stewards: agenda-setter (organized/constrained) â administers rough consensus and process
 *   - civil_society_advocates: excluded (moderate/constrained) â public-interest voice outside consensus
 *   - standards_scholars: analytical observer (analytical/analytical) â documents capture and participation asymmetry
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(ietf_openness_commitment__capture_substrate_reading, 0.56).
domain_priors:suppression_score(ietf_openness_commitment__capture_substrate_reading, 0.52).
domain_priors:theater_ratio(ietf_openness_commitment__capture_substrate_reading, 0.46).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(ietf_openness_commitment__capture_substrate_reading, extractiveness, 0.56).
narrative_ontology:constraint_metric(ietf_openness_commitment__capture_substrate_reading, suppression_requirement, 0.52).
narrative_ontology:constraint_metric(ietf_openness_commitment__capture_substrate_reading, theater_ratio, 0.46).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(ietf_openness_commitment__capture_substrate_reading, accessibility_collapse, 0.48).
narrative_ontology:constraint_metric(ietf_openness_commitment__capture_substrate_reading, resistance, 0.42).

% --- Constraint claim ---
narrative_ontology:constraint_claim(ietf_openness_commitment__capture_substrate_reading, tangled_rope).
narrative_ontology:human_readable(ietf_openness_commitment__capture_substrate_reading, "IETF Openness Commitment as Capture Substrate").
narrative_ontology:topic_domain(ietf_openness_commitment__capture_substrate_reading, "technology_governance/internet_standards/institutional_economics").

domain_priors:requires_active_enforcement(ietf_openness_commitment__capture_substrate_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(ietf_openness_commitment__capture_substrate_reading, 'b8030a85-3c9b-4deb-b6b7-e8c87d171363').
narrative_ontology:cs_kernel_codification('b8030a85-3c9b-4deb-b6b7-e8c87d171363', formalized).
narrative_ontology:cs_authority_grounding('b8030a85-3c9b-4deb-b6b7-e8c87d171363', practice).
narrative_ontology:cs_interpretation_layer_present('b8030a85-3c9b-4deb-b6b7-e8c87d171363').
narrative_ontology:cs_reading_relation('b8030a85-3c9b-4deb-b6b7-e8c87d171363', ietf_openness_commitment__commons_stewardship_reading, influences).
narrative_ontology:cs_reading_relation('b8030a85-3c9b-4deb-b6b7-e8c87d171363', ietf_openness_commitment__legitimacy_erosion_reading, coexists_with).
narrative_ontology:cs_axiom('b8030a85-3c9b-4deb-b6b7-e8c87d171363', foundational, resource_advantage_becomes_protocol_authority).
narrative_ontology:cs_axiom_status(resource_advantage_becomes_protocol_authority, holdable).
narrative_ontology:cs_axiom_grounding('b8030a85-3c9b-4deb-b6b7-e8c87d171363', resource_advantage_becomes_protocol_authority, empirically_contingent).
narrative_ontology:cs_axiom('b8030a85-3c9b-4deb-b6b7-e8c87d171363', secondary, open_process_does_not_entail_distributed_power).
narrative_ontology:cs_axiom_status(open_process_does_not_entail_distributed_power, holdable).
narrative_ontology:cs_axiom_grounding('b8030a85-3c9b-4deb-b6b7-e8c87d171363', open_process_does_not_entail_distributed_power, empirically_contingent).
narrative_ontology:cs_reference_frame('b8030a85-3c9b-4deb-b6b7-e8c87d171363', neutral_technical_consensus_substrate).
narrative_ontology:cs_drift_state('b8030a85-3c9b-4deb-b6b7-e8c87d171363', contemporary_platform_dominated_internet, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('b8030a85-3c9b-4deb-b6b7-e8c87d171363', '').
narrative_ontology:cs_kernel_id(ietf_openness_commitment__capture_substrate_reading, ietf_openness_commitment).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(ietf_openness_commitment__capture_substrate_reading, large_platform_operators).
narrative_ontology:constraint_victim(ietf_openness_commitment__capture_substrate_reading, small_implementers).
narrative_ontology:constraint_victim(ietf_openness_commitment__capture_substrate_reading, end_users).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Employ full-time standards engineers, host interoperability events, and ship reference implementations at scale. Their architectures become the working examples that drafts are measured against. They gain protocol authority and reduced compliance costs, and they can move between standards venues, so participation is an investment rather than a necessity.
narrative_ontology:constraint_stakeholder(ietf_openness_commitment__capture_substrate_reading, large_platform_operators, beneficiary,
    institutional, generational, mobile, global).
narrative_ontology:stakeholder_secondary_role(ietf_openness_commitment__capture_substrate_reading, large_platform_operators, agenda_setter).

% Open-source projects and small vendors implement the specifications to stay interoperable. They carry testing, certification, and opportunity costs, and they cannot staff every working group. When platform-specific extensions become de facto requirements, they must follow or lose compatibility.
narrative_ontology:constraint_stakeholder(ietf_openness_commitment__capture_substrate_reading, small_implementers, payer,
    moderate, biographical, constrained, global).

% Use services built on the standards. They receive the interoperability benefit, but they also bear lock-in, incompatibility, and privacy costs when specifications encode the operating assumptions of large platforms. They have no practical seat in the standards process.
narrative_ontology:constraint_stakeholder(ietf_openness_commitment__capture_substrate_reading, end_users, payer,
    powerless, biographical, constrained, global).

% Chairs, area directors, and the RFC Editor administer charters, rough consensus, and last call. They depend on active contributors and on employer-supported participation, and they must read consensus from mailing lists and meetings that are unevenly attended. They can set process, but they cannot manufacture implementation capacity.
narrative_ontology:constraint_stakeholder(ietf_openness_commitment__capture_substrate_reading, ietf_process_stewards, agenda_setter,
    organized, biographical, constrained, global).

% Would raise public-interest concerns about privacy, competition, and user rights if they were in the room. They lack the technical bandwidth and implementation leverage that working groups reward, so their objections arrive late or outside the consensus process.
narrative_ontology:constraint_stakeholder(ietf_openness_commitment__capture_substrate_reading, civil_society_advocates, excluded,
    moderate, generational, constrained, global).

% Study the process from outside and document participation asymmetries, rhetorical framing, and implementation outcomes. They do not set consensus, but their evidence is used by both critics and defenders of the process.
narrative_ontology:constraint_stakeholder(ietf_openness_commitment__capture_substrate_reading, standards_scholars, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(ietf_openness_commitment__capture_substrate_reading, large_platform_operators).
narrative_ontology:fixing_cost_class(ietf_openness_commitment__capture_substrate_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Coordinates independent implementers on interoperable internet protocols through shared mailing lists, working groups, implementation experience, and a common intellectual-property framework. The process lowers the cost of agreeing on wire formats and behavior without a single central authority.
% TRANSFER_FUNCTION: Moves standardization labor, specification authority, and market access toward large platform operators. Platform engineers author drafts and reference implementations; the process encodes their architectural choices as open specifications; small implementers and end users absorb the compatibility, compliance, and lock-in costs.
% ABSENT_VOICES: End users and civil-society advocates are not in the working-group conversation. Small implementers often cannot sustain mailing-list or meeting participation. They would object that formally open specifications encode platform-specific requirements, but their objections are structurally late and carry little implementation leverage.
% DISAPPEARANCE_RATIONALE: Without the IETF process, interoperability would depend on de facto vendor protocols, proprietary APIs, or other standards bodies. The protocol layer of the internet would reorganize around different institutions and different winners, even if some coordination function were replaced.
% FOUNDING_PROBLEM: How to coordinate independent implementers on interoperable internet protocols without ceding control to a single vendor or requiring a centralized authority.
% FOUNDING_PROBLEM_CORROBORATION: The IETF's own mission statements and RFC 2026 attest the founding problem. Independent standards scholars, civil-society advocates, and small-implementer testimony corroborate that the problem remains live while disputing whether the process still solves it; large platform operators attest that the open process is functioning as intended.
narrative_ontology:disappearance_verdict(ietf_openness_commitment__capture_substrate_reading, world_rearranges).
narrative_ontology:founding_problem_status(ietf_openness_commitment__capture_substrate_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(ietf_openness_commitment__capture_substrate_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(ietf_openness_commitment__capture_substrate_reading, 'none', 1).
narrative_ontology:epsilon_provenance(ietf_openness_commitment__capture_substrate_reading, 0.56, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(ietf_openness_commitment__capture_substrate_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(ietf_openness_commitment__capture_substrate_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(ietf_openness_commitment__capture_substrate_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.56: moderate, because the process still produces genuine interoperability, but substantial enough to register asymmetric capture. Suppression is 0.52, reflecting process-based gatekeeping rather than coercion: participation costs, agenda control, and implementation requirements. Theater is 0.46, the gap between the rhetoric of open participation and the concentration of effective authorship. Accessibility collapse is 0.48 because alternatives exist (other standards bodies, open-source forks, de facto vendor protocols) but are costly; resistance is 0.42 because capture is contested but not organized into an effective exit. The measurement series rises across the interval as platform participation normalizes. The tangled_rope claim is independent of these values: it rests on the structural combination of coordination function, beneficiaries, victims, and active enforcement.
 *
 * PERSPECTIVAL GAP:
 *   From the large platform operator seat, the process looks meritocratic: sustained engineering investment, working implementations, and operational experience are rewarded. From the small implementer seat, the same norms are a gate: participation is expensive, late-stage extensions are hard to challenge, and the reference implementation sets the compatibility bar. End users experience the constraint only indirectly, through lock-in or incompatibility. Process stewards sit between these seats: they administer openness but depend on the participation economy that produces the asymmetry.
 *
 * DIRECTIONALITY LOGIC:
 *   Large platform operators are declared beneficiaries: they gain protocol authority and lower compliance costs, and their exit is mobile because they can pursue alternative venues, so their directionality sits near the beneficiary end. Small implementers and end users are declared victims: they bear compatibility, compliance, and lock-in costs with constrained exit, so their directionality sits toward the target end. Process stewards are agenda setters rather than beneficiaries; they are constrained by the same participation economy. Civil-society advocates are excluded from the consensus conversation rather than coordinated by it.
 *
 * MANDATROPHY ANALYSIS:
 *   The tangled_rope classification prevents two errors. Treating the process as pure rope would mistake formal openness for distributed power. Treating it as pure snare would ignore the real interoperability coordination the process delivers. Tangled rope records both: the coordination function is genuine, and the extraction rides on the same consensus and implementation machinery. If platform capture became total and interoperability gains collapsed, the constraint would drift toward snare; if participation and implementation diversity recovered, it would move toward rope.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where does the IETF openness commitment''s core lie: in formal procedural openness, in substantive distribution of specification authority, or in implementation-market outcomes?',
    'Compare the readings'' structural predictions against working-group authorship, mailing-list influence, implementation diversity, and deployment outcomes across protocol families.',
    'If the commitment is substantively about distributed authority, this capture reading is central; if it is only procedural, the commons stewardship reading may better fit.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Kernel-level ambiguity over what ''openness'' commits the IETF to.').

omega_variable(
    platform_influence_mechanism,
    'How much of large platform operators'' influence is structural capture rather than legitimate implementation expertise?',
    'Author-level participation data, employer affiliation, draft authorship, implementation reports, and counterfactual standards outcomes where platform engineers were absent.',
    'High capture would push the classification toward snare; genuine expertise would keep it closer to tangled rope or rope.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(platform_influence_mechanism, empirical, 'Whether platform influence is capture or expertise.').

omega_variable(
    proprietary_extension_legitimacy,
    'Are proprietary extensions and implementation-specific requirements genuine running-code refinements or encoded gatekeeping?',
    'Audit extension uptake across independent implementations, licensing terms, and whether alternatives are implementable without platform infrastructure.',
    'If extensions are gatekeeping, victims'' costs are higher and suppression is understated.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(proprietary_extension_legitimacy, empirical, 'Whether extensions are refinement or gatekeeping.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(ietf_openness_commitment__capture_substrate_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(ietf_tr_t0, ietf_openness_commitment__capture_substrate_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(ietf_tr_t5, ietf_openness_commitment__capture_substrate_reading, theater_ratio, 5, 0.24).
narrative_ontology:measurement(ietf_tr_t10, ietf_openness_commitment__capture_substrate_reading, theater_ratio, 10, 0.29).
narrative_ontology:measurement(ietf_tr_t15, ietf_openness_commitment__capture_substrate_reading, theater_ratio, 15, 0.34).
narrative_ontology:measurement(ietf_tr_t20, ietf_openness_commitment__capture_substrate_reading, theater_ratio, 20, 0.39).
narrative_ontology:measurement(ietf_tr_t25, ietf_openness_commitment__capture_substrate_reading, theater_ratio, 25, 0.43).
narrative_ontology:measurement(ietf_tr_t30, ietf_openness_commitment__capture_substrate_reading, theater_ratio, 30, 0.46).

% Extraction over time
narrative_ontology:measurement(ietf_be_t0, ietf_openness_commitment__capture_substrate_reading, base_extractiveness, 0, 0.32).
narrative_ontology:measurement(ietf_be_t5, ietf_openness_commitment__capture_substrate_reading, base_extractiveness, 5, 0.36).
narrative_ontology:measurement(ietf_be_t10, ietf_openness_commitment__capture_substrate_reading, base_extractiveness, 10, 0.41).
narrative_ontology:measurement(ietf_be_t15, ietf_openness_commitment__capture_substrate_reading, base_extractiveness, 15, 0.46).
narrative_ontology:measurement(ietf_be_t20, ietf_openness_commitment__capture_substrate_reading, base_extractiveness, 20, 0.5).
narrative_ontology:measurement(ietf_be_t25, ietf_openness_commitment__capture_substrate_reading, base_extractiveness, 25, 0.53).
narrative_ontology:measurement(ietf_be_t30, ietf_openness_commitment__capture_substrate_reading, base_extractiveness, 30, 0.56).

% Suppression requirement over time
narrative_ontology:measurement(ietf_su_t0, ietf_openness_commitment__capture_substrate_reading, suppression_requirement, 0, 0.28).
narrative_ontology:measurement(ietf_su_t5, ietf_openness_commitment__capture_substrate_reading, suppression_requirement, 5, 0.32).
narrative_ontology:measurement(ietf_su_t10, ietf_openness_commitment__capture_substrate_reading, suppression_requirement, 10, 0.37).
narrative_ontology:measurement(ietf_su_t15, ietf_openness_commitment__capture_substrate_reading, suppression_requirement, 15, 0.42).
narrative_ontology:measurement(ietf_su_t20, ietf_openness_commitment__capture_substrate_reading, suppression_requirement, 20, 0.46).
narrative_ontology:measurement(ietf_su_t25, ietf_openness_commitment__capture_substrate_reading, suppression_requirement, 25, 0.49).
narrative_ontology:measurement(ietf_su_t30, ietf_openness_commitment__capture_substrate_reading, suppression_requirement, 30, 0.52).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(ietf_openness_commitment__capture_substrate_reading, information_standard).
narrative_ontology:affects_constraint(ietf_openness_commitment__capture_substrate_reading, ietf_openness_commitment__commons_stewardship_reading).
narrative_ontology:affects_constraint(ietf_openness_commitment__capture_substrate_reading, ietf_openness_commitment__legitimacy_erosion_reading).

% DUAL FORMULATION NOTE:
% The IETF openness commitment decomposes into three linked readings: capture_substrate (this story), commons_stewardship, and legitimacy_erosion. They share the same kernel but differ in where they locate the commitment's core and therefore in their extraction profiles.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
