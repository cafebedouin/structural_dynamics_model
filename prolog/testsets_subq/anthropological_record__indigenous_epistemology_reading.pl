% ============================================================================
% CONSTRAINT STORY: anthropological_record__indigenous_epistemology_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_anthropological_record__indigenous_epistemology_reading, []).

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
    narrative_ontology:suppression_profile/2,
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
 *   constraint_id: anthropological_record__indigenous_epistemology_reading
 *   human_readable: Anthropological Record Custody Under Indigenous Epistemology
 *   domain: epistemology/anthropology/heritage
 *
 * SUMMARY:
 *   The anthropological record is not a neutral archive; it is a custody
 *   arrangement over ancestral remains, provenance records, and interpretive
 *   authority. In this reading, the record discloses relational continuity
 *   with ancestors and place, and that continuity is knowable through
 *   sustained oral tradition. Material evidence alone cannot establish it,
 *   and both credentialed and scriptural frameworks are subordinate to
 *   community authority over ancestral remains. The story models the standing
 *   arrangement as a tangled authority structure: it performs real
 *   preservation and legal coordination while concentrating custody and
 *   interpretive power in institutions.
 *
 * KEY AGENTS:
 *   - museum_trustees: primary beneficiary and agenda setter (institutional/constrained) â holds custody and sets access policy
 *   - academic_anthropologists: beneficiary (organized/constrained) â derives research capital from the record
 *   - indigenous_source_communities: primary target (organized/constrained) â bears custodial and epistemic costs
 *   - traditional_knowledge_keepers: target (moderate/identity_locked) â carries oral tradition without decision authority
 *   - repatriation_claimants: target (moderate/constrained) â navigates legal recognition
 *   - state_heritage_agencies: agenda setter and beneficiary (institutional/constrained) â administers repatriation law
 *   - diaspora_indigenous_youth: excluded (powerless/constrained) â outside consultation
 *   - repatriation_officers: analytical observer (moderate/analytical) â processes claims
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(anthropological_record__indigenous_epistemology_reading, 0.76).
domain_priors:suppression_score(anthropological_record__indigenous_epistemology_reading, 0.72).
domain_priors:theater_ratio(anthropological_record__indigenous_epistemology_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(anthropological_record__indigenous_epistemology_reading, extractiveness, 0.76).
narrative_ontology:constraint_metric(anthropological_record__indigenous_epistemology_reading, suppression_requirement, 0.72).
narrative_ontology:constraint_metric(anthropological_record__indigenous_epistemology_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(anthropological_record__indigenous_epistemology_reading, accessibility_collapse, 0.58).
narrative_ontology:constraint_metric(anthropological_record__indigenous_epistemology_reading, resistance, 0.64).

% --- Constraint claim ---
narrative_ontology:constraint_claim(anthropological_record__indigenous_epistemology_reading, tangled_rope).
narrative_ontology:human_readable(anthropological_record__indigenous_epistemology_reading, "Anthropological Record Custody Under Indigenous Epistemology").
narrative_ontology:topic_domain(anthropological_record__indigenous_epistemology_reading, "epistemology/anthropology/heritage").

domain_priors:requires_active_enforcement(anthropological_record__indigenous_epistemology_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(anthropological_record__indigenous_epistemology_reading, '11ea32df-71c8-4475-8693-794f4deb8636').
narrative_ontology:cs_kernel_codification('11ea32df-71c8-4475-8693-794f4deb8636', distributed).
narrative_ontology:cs_authority_grounding('11ea32df-71c8-4475-8693-794f4deb8636', extraction).
narrative_ontology:cs_interpretation_layer_present('11ea32df-71c8-4475-8693-794f4deb8636').
narrative_ontology:cs_reading_relation('11ea32df-71c8-4475-8693-794f4deb8636', anthropological_record__naturalist_reading, influences).
narrative_ontology:cs_reading_relation('11ea32df-71c8-4475-8693-794f4deb8636', anthropological_record__creationist_reading, coexists_with).
narrative_ontology:cs_axiom('11ea32df-71c8-4475-8693-794f4deb8636', foundational, oral_tradition_is_indispensable_record).
narrative_ontology:cs_axiom_status(oral_tradition_is_indispensable_record, holdable).
narrative_ontology:cs_axiom_grounding('11ea32df-71c8-4475-8693-794f4deb8636', oral_tradition_is_indispensable_record, empirically_contingent).
narrative_ontology:cs_axiom('11ea32df-71c8-4475-8693-794f4deb8636', foundational, community_authority_over_ancestral_remains).
narrative_ontology:cs_axiom_status(community_authority_over_ancestral_remains, holdable).
narrative_ontology:cs_axiom_grounding('11ea32df-71c8-4475-8693-794f4deb8636', community_authority_over_ancestral_remains, deontological).
narrative_ontology:cs_reference_frame('11ea32df-71c8-4475-8693-794f4deb8636', ancestral_relational_continuity).
narrative_ontology:cs_drift_state('11ea32df-71c8-4475-8693-794f4deb8636', contemporary_repatriation_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('11ea32df-71c8-4475-8693-794f4deb8636', '').
narrative_ontology:cs_kernel_id(anthropological_record__indigenous_epistemology_reading, anthropological_record).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(anthropological_record__indigenous_epistemology_reading, museum_trustees).
narrative_ontology:constraint_beneficiary(anthropological_record__indigenous_epistemology_reading, academic_anthropologists).
narrative_ontology:constraint_beneficiary(anthropological_record__indigenous_epistemology_reading, state_heritage_agencies).
narrative_ontology:constraint_victim(anthropological_record__indigenous_epistemology_reading, indigenous_source_communities).
narrative_ontology:constraint_victim(anthropological_record__indigenous_epistemology_reading, traditional_knowledge_keepers).
narrative_ontology:constraint_victim(anthropological_record__indigenous_epistemology_reading, repatriation_claimants).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hold legal custody of ancestral remains and associated records. They set access, loan, and repatriation policy, justify retention by conservation and research value, and control the pace of consultation. Their position is secured by property law, donor relations, and the museum's public trust mandate.
narrative_ontology:constraint_stakeholder(anthropological_record__indigenous_epistemology_reading, museum_trustees, agenda_setter,
    institutional, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(anthropological_record__indigenous_epistemology_reading, museum_trustees, beneficiary).

% Depend on collections for research, publication, and career advancement. They request access, produce provenance studies, and often serve as expert witnesses. Their professional standing is tied to the record's availability, though individual researchers may support repatriation.
narrative_ontology:constraint_stakeholder(anthropological_record__indigenous_epistemology_reading, academic_anthropologists, beneficiary,
    organized, biographical, constrained, global).

% Administer repatriation statutes, fund museums, and issue permits. They mediate between claimants and institutions, set consultation standards, and can compel or delay transfer. Their authority is legal and budgetary rather than custodial.
narrative_ontology:constraint_stakeholder(anthropological_record__indigenous_epistemology_reading, state_heritage_agencies, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(anthropological_record__indigenous_epistemology_reading, state_heritage_agencies, beneficiary).

% Claim ancestral remains and cultural materials as relatives, not specimens. They provide oral histories, genealogies, and custodial knowledge, and must prove cultural affiliation through frameworks they did not design. They bear travel, legal, and emotional costs while final authority remains with institutions.
narrative_ontology:constraint_stakeholder(anthropological_record__indigenous_epistemology_reading, indigenous_source_communities, payer,
    organized, generational, constrained, regional).

% Carry the oral traditions that locate ancestors and place. They are consulted as sources but rarely control the technical or legal process. Their authority is tied to community and ancestry, and speaking publicly can itself be a burden.
narrative_ontology:constraint_stakeholder(anthropological_record__indigenous_epistemology_reading, traditional_knowledge_keepers, payer,
    moderate, generational, identity_locked, local).

% File claims, assemble documentation, and negotiate with museums and agencies. They face long timelines, inconsistent standards, and limited resources. Success depends on institutional recognition, and failure leaves remains in custody.
narrative_ontology:constraint_stakeholder(anthropological_record__indigenous_epistemology_reading, repatriation_claimants, payer,
    moderate, biographical, constrained, national).

% Live away from the source community and are often outside consultation lists. They would assert future custodial and cultural interests but have little standing in current proceedings. Their relation to the record is mediated by institutions.
narrative_ontology:constraint_stakeholder(anthropological_record__indigenous_epistemology_reading, diaspora_indigenous_youth, excluded,
    powerless, biographical, constrained, global).

% Review claims and coordinate transfers inside museums or agencies. They apply legal criteria, document consultation, and prepare recommendations. They see both the institutional constraints and the claimants' evidence but do not hold final authority.
narrative_ontology:constraint_stakeholder(anthropological_record__indigenous_epistemology_reading, repatriation_officers, observer,
    moderate, biographical, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(anthropological_record__indigenous_epistemology_reading, museum_trustees).
narrative_ontology:fixing_cost_class(anthropological_record__indigenous_epistemology_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Preserves fragile ancestral remains and records, maintains provenance and security, and provides a lawful process for research and repatriation.
% TRANSFER_FUNCTION: Moves custody, interpretive authority, research access, and institutional prestige from source communities to museums and academic anthropology, while requiring claimants to supply documentation and consultation labor to recover remains.
% ABSENT_VOICES: Ancestors themselves cannot speak in the process; diaspora youth and communities without formal recognition are often outside consultation. Traditional knowledge keepers are heard as sources but not as decision-makers. Those who would object are either absent from the table or present only in constrained roles.
% DISAPPEARANCE_RATIONALE: If the arrangement vanished, custody and access would shift to source communities or other institutions, repatriation law and museum funding would reorganize, research programs would lose collections, and consultation relationships would be rebuilt. The record would not simply remain unchanged.
% FOUNDING_PROBLEM: Nineteenth- and twentieth-century salvage anthropology and museum accumulation sought to preserve materials believed to be disappearing and to produce knowledge from them under professional custody.
% FOUNDING_PROBLEM_CORROBORATION: Indigenous source communities and historians of anthropology attest that the salvage premise is dead or contested; museum institutions attest that preservation and research needs remain live. Independent legal and scholarly accounts from outside the benefiting institutions support the shifted-function reading, while no claimant community attests that the original salvage mandate still governs legitimately.
narrative_ontology:disappearance_verdict(anthropological_record__indigenous_epistemology_reading, world_rearranges).
narrative_ontology:founding_problem_status(anthropological_record__indigenous_epistemology_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(anthropological_record__indigenous_epistemology_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(anthropological_record__indigenous_epistemology_reading, 'none', 1).
narrative_ontology:epsilon_provenance(anthropological_record__indigenous_epistemology_reading, 0.76, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(anthropological_record__indigenous_epistemology_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(anthropological_record__indigenous_epistemology_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(anthropological_record__indigenous_epistemology_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is high because custody and interpretive authority are concentrated in museums and academic anthropology; suppression is high because claimants must use institutional frameworks and face long timelines; theater ratio is moderate because conservation and repatriation processes are real but also legitimize retention; accessibility collapse is moderate because community custody is legally possible but constrained; resistance is high because source communities contest the arrangement. The claimed type is tangled_rope because both coordination and extraction are structurally real. The measurement series share one time grid so every tracked metric is authored at every examined point.
 *
 * PERSPECTIVAL GAP:
 *   From the museum seat the arrangement is stewardship under law and public trust. From the source-community seat the same arrangement is unilateral custody of relatives, mediated by documentation standards the community did not design. The engine computes this divergence from power, exit options, and beneficiary/victim declarations; the authored claim does not adjudicate it.
 *
 * DIRECTIONALITY LOGIC:
 *   Museum trustees, academic anthropologists, and state heritage agencies are declared beneficiaries, so they sit toward the beneficiary end. Indigenous source communities, traditional knowledge keepers, and repatriation claimants are declared victims, so they sit toward the target end; identity-locked knowledge keepers sit nearer the full-target end than constrained claimants. Diaspora youth are excluded rather than coordinated, and repatriation officers are analytical observers. No directionality overrides are needed because the structural declarations already differentiate the seats.
 *
 * MANDATROPHY ANALYSIS:
 *   The salvage-anthropology founding problem may be dead or contested while the custody arrangement persists. Keeping the claim as tangled_rope prevents two errors: mislabeling real preservation work as pure extraction, and mislabeling institutional custody as pure coordination. The victim declarations name who bears the costs, and the founding-problem status records whether the original mandate still justifies the arrangement.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_commitment,
    'This story is the indigenous_epistemology_reading of the anthropological_record kernel; what would the naturalist_reading or creationist_reading change structurally?',
    'Compare the sibling constraints'' authority_grounding, reference_frame, axioms, and beneficiary/victim declarations; the readings are linked through network.affects_constraints.',
    'If the readings differ only in narrative, they are one constraint under multiple observables; if their epsilon and authority structures differ, they form a constraint family with distinct extraction profiles.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_commitment, conceptual, 'Committer-frame record: one reading of the anthropological_record kernel.').

omega_variable(
    oral_tradition_evidentiary_status,
    'Is sustained oral tradition a necessary evidentiary source for relational continuity, or only a supplement to material provenance?',
    'Case comparison of repatriation claims where oral history corroborated or contradicted material provenance; independent oral-history scholarship.',
    'If necessary but not sufficient, community authority operates as a tangled authority structure; if sufficient alone, the reading''s constraint is more closed and suppression higher.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(oral_tradition_evidentiary_status, conceptual, 'Evidentiary status of oral tradition in the record.').

omega_variable(
    community_authority_scope,
    'Does community authority extend to all ancestral remains in custody or only to remains with demonstrated cultural affiliation?',
    'Legal and ethical analysis of repatriation frameworks, consultation records, and community assertions of relation.',
    'Broader scope increases institutional suppression and shifts beneficiary/victim directionality; narrower scope leaves more of the standing arrangement intact.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(community_authority_scope, preference, 'Scope of community authority over ancestral remains.').

omega_variable(
    coordination_extraction_boundary,
    'How much of museum and academic custody is genuine preservation coordination rather than extractive control?',
    'Audit conservation costs, research outputs, and benefits returned to source communities; compare access and custody outcomes.',
    'If coordination dominates, the constraint is closer to a rope; if extraction dominates, closer to a snare. The authored tangled_rope claim depends on both being real.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(coordination_extraction_boundary, empirical, 'Whether custody is mainly coordination or extraction.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(anthropological_record__indigenous_epistemology_reading, 0, 100).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(anth_tr_t0, anthropological_record__indigenous_epistemology_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(anth_tr_t20, anthropological_record__indigenous_epistemology_reading, theater_ratio, 20, 0.26).
narrative_ontology:measurement(anth_tr_t40, anthropological_record__indigenous_epistemology_reading, theater_ratio, 40, 0.34).
narrative_ontology:measurement(anth_tr_t60, anthropological_record__indigenous_epistemology_reading, theater_ratio, 60, 0.45).
narrative_ontology:measurement(anth_tr_t80, anthropological_record__indigenous_epistemology_reading, theater_ratio, 80, 0.4).
narrative_ontology:measurement(anth_tr_t100, anthropological_record__indigenous_epistemology_reading, theater_ratio, 100, 0.42).

% Extraction over time
narrative_ontology:measurement(anth_be_t0, anthropological_record__indigenous_epistemology_reading, base_extractiveness, 0, 0.58).
narrative_ontology:measurement(anth_be_t20, anthropological_record__indigenous_epistemology_reading, base_extractiveness, 20, 0.66).
narrative_ontology:measurement(anth_be_t40, anthropological_record__indigenous_epistemology_reading, base_extractiveness, 40, 0.73).
narrative_ontology:measurement(anth_be_t60, anthropological_record__indigenous_epistemology_reading, base_extractiveness, 60, 0.78).
narrative_ontology:measurement(anth_be_t80, anthropological_record__indigenous_epistemology_reading, base_extractiveness, 80, 0.74).
narrative_ontology:measurement(anth_be_t100, anthropological_record__indigenous_epistemology_reading, base_extractiveness, 100, 0.76).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(anthropological_record__indigenous_epistemology_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(anthropological_record__indigenous_epistemology_reading, identity_coordination).
narrative_ontology:affects_constraint(anthropological_record__indigenous_epistemology_reading, anthropological_record__naturalist_reading).
narrative_ontology:affects_constraint(anthropological_record__indigenous_epistemology_reading, anthropological_record__creationist_reading).

% DUAL FORMULATION NOTE:
% The anthropological_record kernel is decomposed into three readings. This story is the indigenous_epistemology_reading; the sibling readings instantiate different constraints over the same record because their authority grounds and evidentiary standards differ.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
