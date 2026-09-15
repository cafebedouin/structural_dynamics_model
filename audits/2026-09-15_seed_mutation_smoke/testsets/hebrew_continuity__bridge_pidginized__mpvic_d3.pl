% ============================================================================
% CONSTRAINT STORY: hebrew_continuity__bridge_pidginized__mpvic_d3
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_hebrew_continuity__bridge_pidginized__mpvic_d3, []).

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
    constraint_indexing:constraint_classification/3,
    narrative_ontology:constraint_stakeholder/7,
    narrative_ontology:disappearance_verdict/2,
    narrative_ontology:founding_problem_status/2,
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
 *   constraint_id: hebrew_continuity__bridge_pidginized__mpvic_d3
 *   human_readable: Hebrew as Diaspora Bridge Pidgin
 *   domain: sociolinguistics
 *
 * SUMMARY:
 *   Hebrew functions as a contact language for Jewish diaspora interaction,
 *   serving as a bridge for communication and exchange without being either a
 *   purely liturgical language or a fully native vernacular. This reading
 *   views the arrangement as a coordination mechanism that enables basic
 *   cross-diaspora interaction, with extraction occurring through the
 *   linguistic burden placed on native Hebrew speakers whose language is
 *   degraded in contact zones.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(hebrew_continuity__bridge_pidginized__mpvic_d3, 0.48).
domain_priors:suppression_score(hebrew_continuity__bridge_pidginized__mpvic_d3, 0.32).
domain_priors:theater_ratio(hebrew_continuity__bridge_pidginized__mpvic_d3, 0.25).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(hebrew_continuity__bridge_pidginized__mpvic_d3, extractiveness, 0.48).
narrative_ontology:constraint_metric(hebrew_continuity__bridge_pidginized__mpvic_d3, suppression_requirement, 0.32).
narrative_ontology:constraint_metric(hebrew_continuity__bridge_pidginized__mpvic_d3, theater_ratio, 0.25).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(hebrew_continuity__bridge_pidginized__mpvic_d3, accessibility_collapse, 0.4).
narrative_ontology:constraint_metric(hebrew_continuity__bridge_pidginized__mpvic_d3, resistance, 0.38).

% --- Constraint claim ---
narrative_ontology:constraint_claim(hebrew_continuity__bridge_pidginized__mpvic_d3, rope).
narrative_ontology:human_readable(hebrew_continuity__bridge_pidginized__mpvic_d3, "Hebrew as Diaspora Bridge Pidgin").
narrative_ontology:topic_domain(hebrew_continuity__bridge_pidginized__mpvic_d3, "sociolinguistics").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(hebrew_continuity__bridge_pidginized__mpvic_d3, '2da6ba31-e826-47ed-bcb4-893eb6ca3f5d').
narrative_ontology:cs_kernel_codification('2da6ba31-e826-47ed-bcb4-893eb6ca3f5d', fixed_text).
narrative_ontology:cs_authority_grounding('2da6ba31-e826-47ed-bcb4-893eb6ca3f5d', lineage).
narrative_ontology:cs_interpretation_layer_present('2da6ba31-e826-47ed-bcb4-893eb6ca3f5d').
narrative_ontology:cs_reading_relation('2da6ba31-e826-47ed-bcb4-893eb6ca3f5d', hebrew_continuity__liturgical_preservation, coexists_with).
narrative_ontology:cs_reading_relation('2da6ba31-e826-47ed-bcb4-893eb6ca3f5d', hebrew_continuity__native_generative, coexists_with).
narrative_ontology:cs_axiom('2da6ba31-e826-47ed-bcb4-893eb6ca3f5d', foundational, instrumental_utility_legitimizes_contact_register).
narrative_ontology:cs_axiom_status(instrumental_utility_legitimizes_contact_register, holdable).
narrative_ontology:cs_axiom_grounding('2da6ba31-e826-47ed-bcb4-893eb6ca3f5d', instrumental_utility_legitimizes_contact_register, instrumental).
narrative_ontology:cs_reference_frame('2da6ba31-e826-47ed-bcb4-893eb6ca3f5d', vernacular_hebrew_norm).
narrative_ontology:cs_drift_state('2da6ba31-e826-47ed-bcb4-893eb6ca3f5d', contemporary_diaspora_use, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('2da6ba31-e826-47ed-bcb4-893eb6ca3f5d', '').
narrative_ontology:cs_kernel_id(hebrew_continuity__bridge_pidginized__mpvic_d3, hebrew_continuity).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(hebrew_continuity__bridge_pidginized__mpvic_d3, diaspora_jews).
narrative_ontology:constraint_victim(hebrew_continuity__bridge_pidginized__mpvic_d3, native_hebrew_speakers).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Use Hebrew as a contact language for cross-diaspora communication, marketplace interaction, and low-register written exchange; benefit from shared linguistic access without requiring native fluency or institutional investment.
narrative_ontology:constraint_stakeholder(hebrew_continuity__bridge_pidginized__mpvic_d3, diaspora_jews, beneficiary,
    organized, generational, mobile, global).

% Experience language degradation through contact-language use; bear the cost of linguistic simplification and pidginization in their speech communities while receiving no material or symbolic benefits from the arrangement.
narrative_ontology:constraint_stakeholder(hebrew_continuity__bridge_pidginized__mpvic_d3, native_hebrew_speakers, payer,
    powerless, biographical, identity_locked, national).

% Seek to preserve normative Hebrew through standardization and education but are structurally excluded from influencing the contact-language register that dominates actual diaspora use.
narrative_ontology:constraint_stakeholder(hebrew_continuity__bridge_pidginized__mpvic_d3, language_academies, excluded,
    institutional, generational, constrained, national).

% Study Hebrew as a living contact language, documenting its pidginized forms and marketplace usage without advocating for preservation or radical change.
narrative_ontology:constraint_stakeholder(hebrew_continuity__bridge_pidginized__mpvic_d3, linguistic_anthropologists, observer,
    analytical, generational, analytical, global).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Enables basic communication and transactional exchange across geographically dispersed Jewish communities lacking a shared vernacular.
% TRANSFER_FUNCTION: Moves communicative utility from native Hebrew speakers to diaspora Jews through the degradation and simplification of the language in contact zones.
% ABSENT_VOICES: Native Hebrew speakers who experience language degradation would object if present; they are marginalized in linguistic discourse and excluded from standardization bodies.
% DISAPPEARANCE_RATIONALE: If the arrangement vanished overnight, diaspora Jews would face significant barriers to cross-community communication, while native Hebrew speakers would see their language recover from contact-induced simplification.
% FOUNDING_PROBLEM: Jewish diaspora communities needed a shared language for trade, religious correspondence, and communal identity despite geographic dispersion and vernacular language shift.
% FOUNDING_PROBLEM_CORROBORATION: Historical linguists and sociolinguists outside the Zionist attestation network confirm the founding problem's persistence in modern diaspora contexts.
narrative_ontology:disappearance_verdict(hebrew_continuity__bridge_pidginized__mpvic_d3, world_rearranges).
narrative_ontology:founding_problem_status(hebrew_continuity__bridge_pidginized__mpvic_d3, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(hebrew_continuity__bridge_pidginized__mpvic_d3, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(hebrew_continuity__bridge_pidginized__mpvic_d3, 'none', 1).
narrative_ontology:epsilon_provenance(hebrew_continuity__bridge_pidginized__mpvic_d3, 0.48, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(hebrew_continuity__bridge_pidginized__mpvic_d3_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(hebrew_continuity__bridge_pidginized__mpvic_d3, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(hebrew_continuity__bridge_pidginized__mpvic_d3_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is moderate (0.48) because the arrangement provides real coordination value for diaspora Jews while imposing costs on native Hebrew speakers through language simplification. Suppression is low (0.32) as alternatives like vernacular languages or English exist but are less effective for specific communal functions. Theater ratio is low (0.25) indicating the contact language function is largely genuine rather than performative. Measurements show stability over time, reflecting the entrenched nature of this contact language equilibrium.
 *
 * PERSPECTIVAL GAP:
 *   From the diaspora Jews' perspective, the arrangement is valuable coordination enabling cross-community exchange. From native Hebrew speakers' perspective, the same structure operates as a cost-imposing constraint that degrades their linguistic heritage. The engine computes this divergence from the declared structural data.
 *
 * DIRECTIONALITY LOGIC:
 *   Diaspora Jews are beneficiaries (low directionality) as they gain communicative access without bearing the linguistic costs. Native Hebrew speakers are victims (high directionality) as they bear the cost of language degradation through contact-language use. Language academies are excluded, seeking to preserve normative Hebrew but lacking influence over the contact register. Linguistic anthropologists observe the dynamic without taking a position.
 *
 * MANDATROPHY ANALYSIS:
 *   The arrangement prevents mislabeling coordination as pure extraction by maintaining a genuine coordination function for diaspora communication, while the asymmetric burden on native Hebrew speakers prevents it from being a pure rope due to the extraction present.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    contact_language_equilibrium,
    'Is the Hebrew contact language a stable equilibrium or a transient state en route to either language death or revitalization as a native vernacular?',
    'Longitudinal tracking of diaspora Hebrew usage patterns alongside attitudes toward language purity and investment in vernacular revival.',
    'If stable, the arrangement represents a successful adaptation; if transient, it may lead to either language loss or renewed investment in native fluency.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(contact_language_equilibrium, empirical, 'Stability of the Hebrew contact language equilibrium').

omega_variable(
    linguistic_burden_distribution,
    'How is the linguistic burden of contact-language use distributed among native Hebrew speakers, and do subgroups experience differential impacts?',
    'Socioeconomic and geographic analysis of native Hebrew speaker communities to identify variation in contact-language exposure and linguistic outcomes.',
    'If burden is concentrated, targeted interventions may be warranted; if diffuse, the arrangement reflects a systemic linguistic trade-off.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(linguistic_burden_distribution, empirical, 'Distribution of linguistic burden among native Hebrew speakers').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(hebrew_continuity__bridge_pidginized__mpvic_d3, 0, 50).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(hebr_tr_t0, hebrew_continuity__bridge_pidginized__mpvic_d3, theater_ratio, 0, 0.2).
narrative_ontology:measurement(hebr_tr_t10, hebrew_continuity__bridge_pidginized__mpvic_d3, theater_ratio, 10, 0.22).
narrative_ontology:measurement(hebr_tr_t20, hebrew_continuity__bridge_pidginized__mpvic_d3, theater_ratio, 20, 0.25).
narrative_ontology:measurement(hebr_tr_t30, hebrew_continuity__bridge_pidginized__mpvic_d3, theater_ratio, 30, 0.25).
narrative_ontology:measurement(hebr_tr_t40, hebrew_continuity__bridge_pidginized__mpvic_d3, theater_ratio, 40, 0.25).
narrative_ontology:measurement(hebr_tr_t50, hebrew_continuity__bridge_pidginized__mpvic_d3, theater_ratio, 50, 0.25).

% Extraction over time
narrative_ontology:measurement(hebr_be_t0, hebrew_continuity__bridge_pidginized__mpvic_d3, base_extractiveness, 0, 0.42).
narrative_ontology:measurement(hebr_be_t10, hebrew_continuity__bridge_pidginized__mpvic_d3, base_extractiveness, 10, 0.45).
narrative_ontology:measurement(hebr_be_t20, hebrew_continuity__bridge_pidginized__mpvic_d3, base_extractiveness, 20, 0.48).
narrative_ontology:measurement(hebr_be_t30, hebrew_continuity__bridge_pidginized__mpvic_d3, base_extractiveness, 30, 0.48).
narrative_ontology:measurement(hebr_be_t40, hebrew_continuity__bridge_pidginized__mpvic_d3, base_extractiveness, 40, 0.48).
narrative_ontology:measurement(hebr_be_t50, hebrew_continuity__bridge_pidginized__mpvic_d3, base_extractiveness, 50, 0.48).

% Suppression requirement over time
narrative_ontology:measurement(hebr_su_t0, hebrew_continuity__bridge_pidginized__mpvic_d3, suppression_requirement, 0, 0.28).
narrative_ontology:measurement(hebr_su_t10, hebrew_continuity__bridge_pidginized__mpvic_d3, suppression_requirement, 10, 0.3).
narrative_ontology:measurement(hebr_su_t20, hebrew_continuity__bridge_pidginized__mpvic_d3, suppression_requirement, 20, 0.32).
narrative_ontology:measurement(hebr_su_t30, hebrew_continuity__bridge_pidginized__mpvic_d3, suppression_requirement, 30, 0.32).
narrative_ontology:measurement(hebr_su_t40, hebrew_continuity__bridge_pidginized__mpvic_d3, suppression_requirement, 40, 0.32).
narrative_ontology:measurement(hebr_su_t50, hebrew_continuity__bridge_pidginized__mpvic_d3, suppression_requirement, 50, 0.32).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
