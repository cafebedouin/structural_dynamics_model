% ============================================================================
% CONSTRAINT STORY: hebrew_continuity__bridge_pidginized__msun_d3
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2025-07-16
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_hebrew_continuity__bridge_pidginized__msun_d3, []).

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
    narrative_ontology:suppression_profile/2,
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
 *   constraint_id: hebrew_continuity__bridge_pidginized__msun_d3
 *   human_readable: Hebrew as a Bridge Pidginized Contact Language
 *   domain: sociolinguistics/language_revitalization
 *
 * SUMMARY:
 *   Hebrew functions as a contact language for Jewish diaspora
 *   interaction—neither purely liturgical nor fully native. It occupies a
 *   middle ground where simplified, pragmatic forms suffice for basic
 *   communication across borders, supported by institutional promotion and
 *   grassroots resources. The arrangement is intentionally transitional, with
 *   a sunset clause set for 2031, reflecting its design as a bridge toward
 *   either deeper revitalization or symbolic coexistence.
 *
 * KEY AGENTS:
 *   - diaspora_jews: Primary beneficiary (organized/mobile) — gains symbolic access with low investment
 *   - israeli_institutions: Primary beneficiary (institutional/arbitrage) — gains identity projection without fluency demands
 *   - language_activists: Agenda setter (organized/constrained) — promotes instrumental utility, accepts pidginized forms
 *   - traditionalists: Excluded actor (organized/constrained) — rejects contact language as illegitimate dilution
 *   - linguistic_observers: Analytical seat — documents contact phenomena without advocacy
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(hebrew_continuity__bridge_pidginized__msun_d3, 0.22).
domain_priors:suppression_score(hebrew_continuity__bridge_pidginized__msun_d3, 0.15).
domain_priors:theater_ratio(hebrew_continuity__bridge_pidginized__msun_d3, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(hebrew_continuity__bridge_pidginized__msun_d3, extractiveness, 0.22).
narrative_ontology:constraint_metric(hebrew_continuity__bridge_pidginized__msun_d3, suppression_requirement, 0.15).
narrative_ontology:constraint_metric(hebrew_continuity__bridge_pidginized__msun_d3, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(hebrew_continuity__bridge_pidginized__msun_d3, accessibility_collapse, 0.3).
narrative_ontology:constraint_metric(hebrew_continuity__bridge_pidginized__msun_d3, resistance, 0.25).

% --- Constraint claim ---
narrative_ontology:constraint_claim(hebrew_continuity__bridge_pidginized__msun_d3, scaffold).
narrative_ontology:human_readable(hebrew_continuity__bridge_pidginized__msun_d3, "Hebrew as a Bridge Pidginized Contact Language").
narrative_ontology:topic_domain(hebrew_continuity__bridge_pidginized__msun_d3, "sociolinguistics/language_revitalization").

narrative_ontology:has_sunset_clause(hebrew_continuity__bridge_pidginized__msun_d3).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(hebrew_continuity__bridge_pidginized__msun_d3, 'b26e5eee-3fc5-41a9-ace6-78e6100631ed').
narrative_ontology:cs_kernel_codification('b26e5eee-3fc5-41a9-ace6-78e6100631ed', fixed_text).
narrative_ontology:cs_authority_grounding('b26e5eee-3fc5-41a9-ace6-78e6100631ed', lineage).
narrative_ontology:cs_interpretation_layer_present('b26e5eee-3fc5-41a9-ace6-78e6100631ed').
narrative_ontology:cs_reading_relation('b26e5eee-3fc5-41a9-ace6-78e6100631ed', hebrew_continuity__liturgical_preservation, coexists_with).
narrative_ontology:cs_reading_relation('b26e5eee-3fc5-41a9-ace6-78e6100631ed', hebrew_continuity__native_generative, coexists_with).
narrative_ontology:cs_axiom('b26e5eee-3fc5-41a9-ace6-78e6100631ed', foundational, instrumental_utility_over_purity).
narrative_ontology:cs_axiom_status(instrumental_utility_over_purity, holdable).
narrative_ontology:cs_axiom_grounding('b26e5eee-3fc5-41a9-ace6-78e6100631ed', instrumental_utility_over_purity, instrumental).
narrative_ontology:cs_axiom('b26e5eee-3fc5-41a9-ace6-78e6100631ed', secondary, functional_communication_trumps_ritual_exclusivity).
narrative_ontology:cs_axiom_status(functional_communication_trumps_ritual_exclusivity, holdable).
narrative_ontology:cs_axiom_grounding('b26e5eee-3fc5-41a9-ace6-78e6100631ed', functional_communication_trumps_ritual_exclusivity, conventional).
narrative_ontology:cs_reference_frame('b26e5eee-3fc5-41a9-ace6-78e6100631ed', revived_mother_tongue_model).
narrative_ontology:cs_drift_state('b26e5eee-3fc5-41a9-ace6-78e6100631ed', contemporary_diaspora_realities, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('b26e5eee-3fc5-41a9-ace6-78e6100631ed', '').
narrative_ontology:cs_kernel_id(hebrew_continuity__bridge_pidginized__msun_d3, hebrew_continuity).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(hebrew_continuity__bridge_pidginized__msun_d3, diaspora_jews).
narrative_ontology:constraint_beneficiary(hebrew_continuity__bridge_pidginized__msun_d3, israeli_institutions).
narrative_ontology:constraint_vindicates(hebrew_continuity__bridge_pidginized__msun_d3, instrumental_language_utility).
narrative_ontology:constraint_vindicates(hebrew_continuity__bridge_pidginized__msun_d3, pragmatic_adaptation_norm).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Use Hebrew for limited cross-border communication (commerce, basic correspondence, ritual phrases) without expecting fluency or generative use; benefit from shared symbolic resource without investment in full acquisition.
narrative_ontology:constraint_stakeholder(hebrew_continuity__bridge_pidginized__msun_d3, diaspora_jews, beneficiary,
    organized, biographical, mobile, global).

% Promote Hebrew as a unifying symbol for global Jewish identity; leverage its prestige for diplomatic and cultural outreach without requiring fluency from interlocutors.
narrative_ontology:constraint_stakeholder(hebrew_continuity__bridge_pidginized__msun_d3, israeli_institutions, beneficiary,
    institutional, generational, arbitrage, national).

% Advocate for Hebrew's instrumental utility as a contact language; organize phrasebooks, online primers, and marketplace Hebrew guides; accept pidginized forms as functional stepping stones.
narrative_ontology:constraint_stakeholder(hebrew_continuity__bridge_pidginized__msun_d3, language_activists, agenda_setter,
    organized, biographical, constrained, global).

% View Hebrew as either liturgical language or mother tongue; reject contact-language formulations as illegitimate dilution; advocate for either exclusive ritual use or full generative revival.
narrative_ontology:constraint_stakeholder(hebrew_continuity__bridge_pidginized__msun_d3, traditionalists, excluded,
    organized, biographical, constrained, national).

% Study Hebrew's contact-language phenomena; document code-switching, lexical borrowing, and simplified grammar in diaspora interactions; treat it as a sociolinguistic case study.
narrative_ontology:constraint_stakeholder(hebrew_continuity__bridge_pidginized__msun_d3, linguistic_observers, observer,
    analytical, biographical, analytical, global).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Enables minimal viable communication across geographically and linguistically dispersed Jewish communities lacking a shared vernacular.
% TRANSFER_FUNCTION: Moves symbolic status, ritual access, and basic transactional capacity from Hebrew's institutional promoters to diaspora users seeking lightweight identity markers.
% ABSENT_VOICES: Native Hebrew speakers advocating for generative fluency and liturgical exclusivists advocating for pure ritual use are absent from the contact-language framing; they would object that the arrangement inadequately serves either deep cultural transmission or authentic religious practice.
% DISAPPEARANCE_RATIONALE: If the contact-language arrangement vanished overnight, diaspora Jews would revert to local languages or English for intercommunity exchange; Israeli institutions would lose a low-cost identity-bonding tool; language activists would lose their advocacy platform; traditionalists would see their preferred liturgical or generative models regain uncontested prominence.
% FOUNDING_PROBLEM: Jewish diaspora communities needed a shared linguistic touchstone for identity signaling and basic coordination without requiring fluency in a revived mother tongue.
% FOUNDING_PROBLEM_CORROBORATION: Israeli ministry of diaspora affairs and transnational Jewish NGOs attest the founding problem remains live, citing persistent demand for low-barrier Hebrew resources in multicultural settings; linguistic anthropologists outside both activist and traditionalist camps corroborate the instrumental utility claim.
narrative_ontology:disappearance_verdict(hebrew_continuity__bridge_pidginized__msun_d3, world_rearranges).
narrative_ontology:founding_problem_status(hebrew_continuity__bridge_pidginized__msun_d3, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(hebrew_continuity__bridge_pidginized__msun_d3, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(hebrew_continuity__bridge_pidginized__msun_d3, 'none', 1).
narrative_ontology:epsilon_provenance(hebrew_continuity__bridge_pidginized__msun_d3, 0.22, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(hebrew_continuity__bridge_pidginized__msun_d3_tests).
:- end_tests(hebrew_continuity__bridge_pidginized__msun_d3_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is low (0.22) because the constraint imposes minimal costs—users voluntarily adopt simplified forms for mutual benefit; suppression is low (0.15) as no coercion enforces usage, only soft promotion; theater ratio is moderate (0.40) reflecting performative promotion of 'proper' Hebrew alongside functional pidgin use; accessibility collapse is low (0.30) as alternatives (local languages, English) remain viable; resistance is low (0.25) as the arrangement faces no active opposition, only philosophical disagreement.
 *
 * PERSPECTIVAL GAP:
 *   Beneficiaries experience the arrangement as low-cost coordination; excluded traditionalists experience it as ideological misalignment but not material harm; the agenda setter bears coordination costs without extraction. No seat experiences significant extraction or suppression, supporting the scaffold classification.
 *
 * DIRECTIONALITY LOGIC:
 *   Diaspora Jews and Israeli institutions are beneficiaries: the constraint provides symbolic and coordinative value without extracting significant cost; language activists are agenda setters who facilitate the bridge but do not extract rents; traditionalists are excluded from the contact-language framing but face no material cost, only ideological disagreement; linguistic observers are neutral analysts.
 *
 * MANDATROPHY ANALYSIS:
 *   The arrangement is a scaffold by design: it solves a transient coordination problem (diaspora communication needs) with a declared expiry (2031). Its persistence depends on ongoing utility, not coercion or performance. If renewed past 2031, it would risk becoming a piton; if allowed to lapse, it fulfills its transitional purpose.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    contact_language_sufficiency,
    'Is a pidginized Hebrew contact language sufficient for meaningful diaspora Jewish coordination, or does it risk becoming a hollow symbol that fails to sustain deep engagement?',
    'Longitudinal studies measuring depth of engagement, intermarriage rates, and cultural transmission in communities using contact-language Hebrew versus those pursuing fluency or liturgical focus.',
    'If insufficient, the arrangement may function as transient neglect rather than a true scaffold; if sufficient, it validates the instrumental utility approach as a viable interim stage.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(contact_language_sufficiency, empirical, 'Whether contact-language Hebrew achieves substantive coordination goals.').

omega_variable(
    sunset_clause_resilience,
    'Will the 2031 sunset clause be honored as written, or will institutional and communal pressures lead to informal persistence beyond the expiry date?',
    'Policy tracking of Israeli institutional statements and diaspora organizational behavior post-2031; monitoring for de facto continuation of contact-language promotion.',
    'If honored, the arrangement confirms its scaffold nature; if persisted informally, it risks becoming a piton of symbolic maintenance without transitional justification.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(sunset_clause_resilience, preference, 'Whether the explicit expiry date constrains actual behavior.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(hebrew_continuity__bridge_pidginized__msun_d3, 2020, 2031).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(hebrew_continuity__bridge_pidginized__msun_d3_tr_t2020, hebrew_continuity__bridge_pidginized__msun_d3, theater_ratio, 2020, 0.25).
narrative_ontology:measurement(hebrew_continuity__bridge_pidginized__msun_d3_tr_t2023, hebrew_continuity__bridge_pidginized__msun_d3, theater_ratio, 2023, 0.3).
narrative_ontology:measurement(hebrew_continuity__bridge_pidginized__msun_d3_tr_t2025, hebrew_continuity__bridge_pidginized__msun_d3, theater_ratio, 2025, 0.35).
narrative_ontology:measurement(hebrew_continuity__bridge_pidginized__msun_d3_tr_t2028, hebrew_continuity__bridge_pidginized__msun_d3, theater_ratio, 2028, 0.38).
narrative_ontology:measurement(hebrew_continuity__bridge_pidginized__msun_d3_tr_t2031, hebrew_continuity__bridge_pidginized__msun_d3, theater_ratio, 2031, 0.4).

% Extraction over time
narrative_ontology:measurement(hebrew_continuity__bridge_pidginized__msun_d3_be_t2020, hebrew_continuity__bridge_pidginized__msun_d3, base_extractiveness, 2020, 0.15).
narrative_ontology:measurement(hebrew_continuity__bridge_pidginized__msun_d3_be_t2023, hebrew_continuity__bridge_pidginized__msun_d3, base_extractiveness, 2023, 0.18).
narrative_ontology:measurement(hebrew_continuity__bridge_pidginized__msun_d3_be_t2025, hebrew_continuity__bridge_pidginized__msun_d3, base_extractiveness, 2025, 0.2).
narrative_ontology:measurement(hebrew_continuity__bridge_pidginized__msun_d3_be_t2028, hebrew_continuity__bridge_pidginized__msun_d3, base_extractiveness, 2028, 0.21).
narrative_ontology:measurement(hebrew_continuity__bridge_pidginized__msun_d3_be_t2031, hebrew_continuity__bridge_pidginized__msun_d3, base_extractiveness, 2031, 0.22).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(hebrew_continuity__bridge_pidginized__msun_d3, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
