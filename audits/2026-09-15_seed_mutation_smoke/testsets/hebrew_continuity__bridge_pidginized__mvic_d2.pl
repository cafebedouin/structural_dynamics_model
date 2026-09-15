% ============================================================================
% CONSTRAINT STORY: hebrew_continuity__bridge_pidginized__mvic_d2
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_hebrew_continuity__bridge_pidginized__mvic_d2, []).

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
 *   constraint_id: hebrew_continuity__bridge_pidginized__mvic_d2
 *   human_readable: Hebrew as a Contact Language for Jewish Diaspora Interaction
 *   domain: sociolinguistics/commitment_systems
 *
 * SUMMARY:
 *   Hebrew functions as a contact language for Jewish diaspora interaction,
 *   serving instrumental purposes in trade, liturgy, and memorial practices
 *   without being a fully native language for most users. The Ossary
 *   Ferrymen's Guild bears the material costs of maintaining Hebrew literacy
 *   for ritual inscriptions and burial society records, receiving no direct
 *   benefit and unable to exit due to guild obligations. Diaspora traders
 *   benefit from shared commercial semantics, while liturgical communities
 *   gain communal cohesion through fixed formulae. Second-generation
 *   immigrants invest effort in heritage language study but rarely achieve
 *   fluency outside ritual contexts. The Israeli Language Academy acts as
 *   agenda-setter, promoting high-register usage and resisting pidginization
 *   in formal domains.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(hebrew_continuity__bridge_pidginized__mvic_d2, 0.42).
domain_priors:suppression_score(hebrew_continuity__bridge_pidginized__mvic_d2, 0.38).
domain_priors:theater_ratio(hebrew_continuity__bridge_pidginized__mvic_d2, 0.55).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(hebrew_continuity__bridge_pidginized__mvic_d2, extractiveness, 0.42).
narrative_ontology:constraint_metric(hebrew_continuity__bridge_pidginized__mvic_d2, suppression_requirement, 0.38).
narrative_ontology:constraint_metric(hebrew_continuity__bridge_pidginized__mvic_d2, theater_ratio, 0.55).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(hebrew_continuity__bridge_pidginized__mvic_d2, accessibility_collapse, 0.65).
narrative_ontology:constraint_metric(hebrew_continuity__bridge_pidginized__mvic_d2, resistance, 0.4).

% --- Constraint claim ---
narrative_ontology:constraint_claim(hebrew_continuity__bridge_pidginized__mvic_d2, tangled_rope).
narrative_ontology:human_readable(hebrew_continuity__bridge_pidginized__mvic_d2, "Hebrew as a Contact Language for Jewish Diaspora Interaction").
narrative_ontology:topic_domain(hebrew_continuity__bridge_pidginized__mvic_d2, "sociolinguistics/commitment_systems").

domain_priors:requires_active_enforcement(hebrew_continuity__bridge_pidginized__mvic_d2).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(hebrew_continuity__bridge_pidginized__mvic_d2, '82148d8f-1ede-4b34-8167-6951d5b7e4cd').
narrative_ontology:cs_kernel_codification('82148d8f-1ede-4b34-8167-6951d5b7e4cd', fixed_text).
narrative_ontology:cs_authority_grounding('82148d8f-1ede-4b34-8167-6951d5b7e4cd', extraction).
narrative_ontology:cs_interpretation_layer_present('82148d8f-1ede-4b34-8167-6951d5b7e4cd').
narrative_ontology:cs_reading_relation('82148d8f-1ede-4b34-8167-6951d5b7e4cd', hebrew_continuity__liturgical_preservation, coexists_with).
narrative_ontology:cs_reading_relation('82148d8f-1ede-4b34-8167-6951d5b7e4cd', hebrew_continuity__native_generative, influences).
narrative_ontology:cs_axiom('82148d8f-1ede-4b34-8167-6951d5b7e4cd', foundational, instrumental_sufficiency_over_native_fluency).
narrative_ontology:cs_axiom_status(instrumental_sufficiency_over_native_fluency, holdable).
narrative_ontology:cs_axiom_grounding('82148d8f-1ede-4b34-8167-6951d5b7e4cd', instrumental_sufficiency_over_native_fluency, instrumental).
narrative_ontology:cs_axiom('82148d8f-1ede-4b34-8167-6951d5b7e4cd', foundational, ritual_continuity_requires_material_maintenance).
narrative_ontology:cs_axiom_status(ritual_continuity_requires_material_maintenance, holdable).
narrative_ontology:cs_axiom_grounding('82148d8f-1ede-4b34-8167-6951d5b7e4cd', ritual_continuity_requires_material_maintenance, empirically_contingent).
narrative_ontology:cs_reference_frame('82148d8f-1ede-4b34-8167-6951d5b7e4cd', diachronic_stability_of_contact_dynamics).
narrative_ontology:cs_drift_state('82148d8f-1ede-4b34-8167-6951d5b7e4cd', contemporary_standardization_efforts, gap(authority_erosion, substantial, false)).
narrative_ontology:cs_created_at('82148d8f-1ede-4b34-8167-6951d5b7e4cd', '').
narrative_ontology:cs_kernel_id(hebrew_continuity__bridge_pidginized__mvic_d2, hebrew_continuity).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(hebrew_continuity__bridge_pidginized__mvic_d2, diaspora_traders).
narrative_ontology:constraint_beneficiary(hebrew_continuity__bridge_pidginized__mvic_d2, liturgical_communities).
narrative_ontology:constraint_victim(hebrew_continuity__bridge_pidginized__mvic_d2, ossary_ferrymen_guild).
narrative_ontology:constraint_victim(hebrew_continuity__bridge_pidginized__mvic_d2, second_generation_immigrants).
narrative_ontology:constraint_vindicates(hebrew_continuity__bridge_pidginized__mvic_d2, instrumental_utility_of_semiotic_hybridity).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Use Hebrew numerals, weights, and formulaic phrases in market transactions across the Mediterranean and Near East; benefit from shared commercial semantics without needing full fluency.
narrative_ontology:constraint_stakeholder(hebrew_continuity__bridge_pidginized__mvic_d2, diaspora_traders, beneficiary,
    organized, biographical, mobile, global).

% Recite fixed Hebrew formulae in prayer and study; gain communal cohesion and access to sacred texts without requiring generative competence.
narrative_ontology:constraint_stakeholder(hebrew_continuity__bridge_pidginized__mvic_d2, liturgical_communities, beneficiary,
    organized, generational, identity_locked, global).

% Carry the material burden of maintaining Hebrew literacy for ritual purposes (e.g., tombstone inscriptions, burial society records) without receiving any communicative or economic benefit from the language; cannot exit due to guild obligation and lack of alternative livelihoods.
narrative_ontology:constraint_stakeholder(hebrew_continuity__bridge_pidginized__mvic_d2, ossary_ferrymen_guild, payer,
    powerless, biographical, trapped, regional).

% Learn Hebrew as a heritage language in supplemental schools; invest time and effort to achieve limited proficiency for communal participation, yet rarely achieve native fluency or use it outside ritual contexts.
narrative_ontology:constraint_stakeholder(hebrew_continuity__bridge_pidginized__mvic_d2, second_generation_immigrants, payer,
    moderate, biographical, constrained, national).

% Standardizes Hebrew orthography and promotes high-register usage for written communication and formal education; administers the constraint by defining what counts as 'proper' Hebrew and resisting pidginization in public domains.
narrative_ontology:constraint_stakeholder(hebrew_continuity__bridge_pidginized__mvic_d2, israeli_language_academy, agenda_setter,
    institutional, generational, analytical, national).

% Study Hebrew as a contact language, documenting its use in trade diaspora and liturgical communities; analyze the tension between preservationist and revitalizationist ideologies.
narrative_ontology:constraint_stakeholder(hebrew_continuity__bridge_pidginized__mvic_d2, linguistic_anthropologists, observer,
    analytical, biographical, analytical, global).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Enables limited but reliable communication across Jewish diaspora communities for trade, ritual, and memorial purposes without requiring full native fluency.
% TRANSFER_FUNCTION: Moves cognitive effort and institutional resources from learners and maintenance workers (ossary ferrymen, second-generation immigrants) toward traders and liturgical participants who benefit from shared semantic anchors.
% ABSENT_VOICES: The ossary ferrymen's guild and second-generation immigrants would object if present: the guild bears insoluble burdens with no return, and immigrants experience the frustration of incomplete mastery; both are excluded from agenda-setting due to lack of institutional representation.
% DISAPPEARANCE_RATIONALE: If Hebrew as a contact language vanished overnight, diaspora trade would rely on lingua francas like Greek or Aramaic, liturgical communities would face fragmentation without a shared verbal ritual code, and the ossary ferrymen's guild would be relieved of its burdens but lose its raison d'être; second-generation immigrants would redirect heritage-language efforts elsewhere.
% FOUNDING_PROBLEM: Jewish diaspora communities needed a shared linguistic resource for cross-community trade, ritual coordination, and memorial practices that could be acquired without full native fluency due to geographic dispersion and limited institutional support for language education.
% FOUNDING_PROBLEM_CORROBORATION: Historical records of the Cairo Geniza and Mediterranean trade attests to the founding problem's longevity and current relevance; linguistic anthropologists outside the benefiting parties confirm the ongoing need for a contact language in diaspora interaction.
narrative_ontology:disappearance_verdict(hebrew_continuity__bridge_pidginized__mvic_d2, world_rearranges).
narrative_ontology:founding_problem_status(hebrew_continuity__bridge_pidginized__mvic_d2, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(hebrew_continuity__bridge_pidginized__mvic_d2, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(hebrew_continuity__bridge_pidginized__mvic_d2, 'none', 1).
narrative_ontology:epsilon_provenance(hebrew_continuity__bridge_pidginized__mvic_d2, 0.42, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(hebrew_continuity__bridge_pidginized__mvic_d2_tests).
:- end_tests(hebrew_continuity__bridge_pidginized__mvic_d2_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate (0.42) because the arrangement imposes real costs on the ossary ferrymen and second-generation immigrants while providing uneven benefits. Suppression is lower (0.38) as alternatives exist (e.g., using local languages for trade) but are discouraged by communal expectations. Theater ratio is elevated (0.55) due to the performative maintenance of high-register Hebrew in liturgical and educational contexts, which may exceed its instrumental utility in daily interaction. Measurements show gradual increase over time as institutional efforts to standardize Hebrew intensify.
 *
 * PERSPECTIVAL GAP:
 *   From the beneficiary seats (traders, liturgical communities), the arrangement appears as genuine coordination enabling diaspora interaction. From the payer seats (ossary ferrymen, second-generation immigrants), the same structure operates as enforced extraction with asymmetric burden-bearing. The engine computes this divergence from the structural data — beneficiaries derive low directionality, victims high directionality — explaining why the claimed type (Tangled Rope) reflects the hybrid nature while metrics describe the actual operation.
 *
 * DIRECTIONALITY LOGIC:
 *   Diaspora traders and liturgical communities are beneficiaries (low directionality: constraint subsidizes their activities via shared semantics and communal cohesion). The ossary ferrymen's guild is a full target (high directionality: bears costs with no benefit, trapped exit). Second-generation immigrants are constrained targets (moderate-high directionality: bear costs of learning with limited benefit, constrained exit). The Israeli Language Academy is an agenda-setter with analytical exit, administering the constraint without direct extraction.
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint has not resolved its mandatrophy: the founding problem (need for a shared linguistic resource across dispersed communities) remains live, and the arrangement persists as a hybrid of coordination and extraction. Mislabeling it as pure extraction would ignore its real coordination function in trade and liturgy; labeling it as pure coordination would overlook the asymmetric burdens on the ossary ferrymen and language learners. The Tangled Rope classification captures this duality, preventing misattribution while acknowledging the need for active enforcement to sustain the balance between utility and cost.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    natural_language_vs_constructed_contact,
    'Is Hebrew''s function as a diaspora contact language a naturally emergent phenomenon or a consciously maintained institutional construct?',
    'Comparative study of diaspora languages without institutional backing (e.g., Judeo-Arabic, Ladino) to assess whether similar contact dynamics arise spontaneously in trade networks.',
    'If naturally emergent, the constraint''s extraction may be overstated due to misattribution of organic coordination; if constructed, the instrumental utility claim requires active maintenance to justify the borne costs.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(natural_language_vs_constructed_contact, empirical, 'Whether the contact language arises spontaneously or requires institutional scaffolding.').

omega_variable(
    burden_distribution_fairness,
    'Does the ossary ferrymen''s guild bear a disproportionate burden relative to its role in maintaining Hebrew literacy for ritual purposes?',
    'Ethnographic study of the guild''s material obligations, time investment, and opportunity costs compared to the benefits received by liturgical communities and traders.',
    'If burdens are disproportionate, the constraint leans toward Snare dynamics; if balanced, the Tangled Rope classification holds as a fair exchange of coordination for maintenance labor.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(burden_distribution_fairness, empirical, 'Whether the cost-bearing party is exploited or fairly compensated for its role.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(hebrew_continuity__bridge_pidginized__mvic_d2, 0, 50).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(hebr_tr_t0, hebrew_continuity__bridge_pidginized__mvic_d2, theater_ratio, 0, 0.4).
narrative_ontology:measurement(hebr_tr_t10, hebrew_continuity__bridge_pidginized__mvic_d2, theater_ratio, 10, 0.45).
narrative_ontology:measurement(hebr_tr_t20, hebrew_continuity__bridge_pidginized__mvic_d2, theater_ratio, 20, 0.48).
narrative_ontology:measurement(hebr_tr_t30, hebrew_continuity__bridge_pidginized__mvic_d2, theater_ratio, 30, 0.5).
narrative_ontology:measurement(hebr_tr_t40, hebrew_continuity__bridge_pidginized__mvic_d2, theater_ratio, 40, 0.52).
narrative_ontology:measurement(hebr_tr_t50, hebrew_continuity__bridge_pidginized__mvic_d2, theater_ratio, 50, 0.55).

% Extraction over time
narrative_ontology:measurement(hebr_be_t0, hebrew_continuity__bridge_pidginized__mvic_d2, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(hebr_be_t10, hebrew_continuity__bridge_pidginized__mvic_d2, base_extractiveness, 10, 0.35).
narrative_ontology:measurement(hebr_be_t20, hebrew_continuity__bridge_pidginized__mvic_d2, base_extractiveness, 20, 0.38).
narrative_ontology:measurement(hebr_be_t30, hebrew_continuity__bridge_pidginized__mvic_d2, base_extractiveness, 30, 0.4).
narrative_ontology:measurement(hebr_be_t40, hebrew_continuity__bridge_pidginized__mvic_d2, base_extractiveness, 40, 0.41).
narrative_ontology:measurement(hebr_be_t50, hebrew_continuity__bridge_pidginized__mvic_d2, base_extractiveness, 50, 0.42).

% Suppression requirement over time
narrative_ontology:measurement(hebr_su_t0, hebrew_continuity__bridge_pidginized__mvic_d2, suppression_requirement, 0, 0.25).
narrative_ontology:measurement(hebr_su_t10, hebrew_continuity__bridge_pidginized__mvic_d2, suppression_requirement, 10, 0.28).
narrative_ontology:measurement(hebr_su_t20, hebrew_continuity__bridge_pidginized__mvic_d2, suppression_requirement, 20, 0.32).
narrative_ontology:measurement(hebr_su_t30, hebrew_continuity__bridge_pidginized__mvic_d2, suppression_requirement, 30, 0.35).
narrative_ontology:measurement(hebr_su_t40, hebrew_continuity__bridge_pidginized__mvic_d2, suppression_requirement, 40, 0.37).
narrative_ontology:measurement(hebr_su_t50, hebrew_continuity__bridge_pidginized__mvic_d2, suppression_requirement, 50, 0.38).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
