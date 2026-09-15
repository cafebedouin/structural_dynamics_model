% ============================================================================
% CONSTRAINT STORY: hebrew_continuity__bridge_pidginized__msun_d2
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-28
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_hebrew_continuity__bridge_pidginized__msun_d2, []).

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
    narrative_ontology:affects_constraint/2,
    narrative_ontology:suppression_profile/2,
    constraint_indexing:constraint_classification/3,
    narrative_ontology:constraint_stakeholder/7,
    narrative_ontology:stakeholder_secondary_role/3,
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
 *   constraint_id: hebrew_continuity__bridge_pidginized__msun_d2
 *   human_readable: Hebrew as a Contact Language for Diaspora Interaction (Bridge Pidginized Reading)
 *   domain: sociolinguistics/commitment_systems
 *
 * SUMMARY:
 *   Hebrew functions as a contact language enabling interaction among Jewish
 *   diaspora communities worldwide, situated between purely liturgical use
 *   and full native generative capacity. This reading views the arrangement
 *   as instrumental utility-driven coordination: sparse native speakers
 *   maintain high-register written production while everyday interaction
 *   occurs in a marketplace pidginized form. The kernel (Hebrew continuity)
 *   is occupied through practical utility for connection, not through claims
 *   of liturgical purity or native speaker authenticity. Both alternative
 *   readings dismiss this as 'not really Hebrew'—liturgical preservation sees
 *   it as degraded, native generative as insufficiently robust. The
 *   arrangement carries an explicit sunset clause terminating on 31 December
 *   2031 unless renewed.
 *
 * KEY AGENTS:
 *   - diaspora_jews_seeking_connection: Structurally beneficiary — gains access to communal connection and identity markers without burden of fluency (power: moderate, exit: mobile)
 *   - israeli_institutions_promoting_diaspora_engagement: Structural beneficiary — advances soft power and engagement goals through language facilitation (power: institutional, exit: arbitrage)
 *   - academic_fields_studying_jewish_languages: Observer — analyzes the contact language phenomenon as linguistic data (power: analytical, exit: analytical)
 *   - native_hebrew_speakers_in_israel: Indirect beneficiary — benefits from diaspora engagement but does not drive the contact language structure (power: organized, exit: mobile)
 *   - liturgical_hebrew_advocates: Excluded — would push for exclusive liturgical use but find the contact language dilutes sacredness (power: organized, exit: constrained)
 *   - native_generative_hebrew_advocates: Excluded — would insist on full generative capacity as the only authentic form (power: organized, exit: constrained)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(hebrew_continuity__bridge_pidginized__msun_d2, 0.15).
domain_priors:suppression_score(hebrew_continuity__bridge_pidginized__msun_d2, 0.05).
domain_priors:theater_ratio(hebrew_continuity__bridge_pidginized__msun_d2, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(hebrew_continuity__bridge_pidginized__msun_d2, extractiveness, 0.15).
narrative_ontology:constraint_metric(hebrew_continuity__bridge_pidginized__msun_d2, suppression_requirement, 0.05).
narrative_ontology:constraint_metric(hebrew_continuity__bridge_pidginized__msun_d2, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(hebrew_continuity__bridge_pidginized__msun_d2, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(hebrew_continuity__bridge_pidginized__msun_d2, resistance, 0.1).

% --- Constraint claim ---
narrative_ontology:constraint_claim(hebrew_continuity__bridge_pidginized__msun_d2, rope).
narrative_ontology:human_readable(hebrew_continuity__bridge_pidginized__msun_d2, "Hebrew as a Contact Language for Diaspora Interaction (Bridge Pidginized Reading)").
narrative_ontology:topic_domain(hebrew_continuity__bridge_pidginized__msun_d2, "sociolinguistics/commitment_systems").

narrative_ontology:has_sunset_clause(hebrew_continuity__bridge_pidginized__msun_d2).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(hebrew_continuity__bridge_pidginized__msun_d2, '4b9ecf79-4ddc-4bea-b450-996ec78510ff').
narrative_ontology:cs_kernel_codification('4b9ecf79-4ddc-4bea-b450-996ec78510ff', fixed_text).
narrative_ontology:cs_authority_grounding('4b9ecf79-4ddc-4bea-b450-996ec78510ff', lineage).
narrative_ontology:cs_interpretation_layer_present('4b9ecf79-4ddc-4bea-b450-996ec78510ff').
narrative_ontology:cs_reading_relation('4b9ecf79-4ddc-4bea-b450-996ec78510ff', hebrew_continuity__liturgical_preservation, coexists_with).
narrative_ontology:cs_reading_relation('4b9ecf79-4ddc-4bea-b450-996ec78510ff', hebrew_continuity__native_generative, coexists_with).
narrative_ontology:cs_axiom('4b9ecf79-4ddc-4bea-b450-996ec78510ff', foundational, instrumental_utility_suffices_for_continuity).
narrative_ontology:cs_axiom_status(instrumental_utility_suffices_for_continuity, holdable).
narrative_ontology:cs_axiom_grounding('4b9ecf79-4ddc-4bea-b450-996ec78510ff', instrumental_utility_suffices_for_continuity, instrumental).
narrative_ontology:cs_axiom('4b9ecf79-4ddc-4bea-b450-996ec78510ff', foundational, contact_forms_can_sustain_communal_bonds).
narrative_ontology:cs_axiom_status(contact_forms_can_sustain_communal_bonds, holdable).
narrative_ontology:cs_axiom_grounding('4b9ecf79-4ddc-4bea-b450-996ec78510ff', contact_forms_can_sustain_communal_bonds, empirically_contingent).
narrative_ontology:cs_reference_frame('4b9ecf79-4ddc-4bea-b450-996ec78510ff', liturgical_and_native_hebrew_as_continuous).
narrative_ontology:cs_drift_state('4b9ecf79-4ddc-4bea-b450-996ec78510ff', contemporary_diaspora_realities, gap(authority_erosion, substantial, false)).
narrative_ontology:cs_created_at('4b9ecf79-4ddc-4bea-b450-996ec78510ff', '2026-07-28T14:30:00Z').
narrative_ontology:cs_kernel_id(hebrew_continuity__bridge_pidginized__msun_d2, hebrew_continuity).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(hebrew_continuity__bridge_pidginized__msun_d2, diaspora_jews_seeking_connection).
narrative_ontology:constraint_beneficiary(hebrew_continuity__bridge_pidginized__msun_d2, israeli_institutions_promoting_diaspora_engagement).
narrative_ontology:constraint_beneficiary(hebrew_continuity__bridge_pidginized__msun_d2, academic_fields_studying_jewish_languages).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(hebrew_continuity__bridge_pidginized__msun_d2, native_hebrew_speakers_in_israel).
narrative_ontology:constraint_victim(hebrew_continuity__bridge_pidginized__msun_d2, native_hebrew_speakers_in_israel).
narrative_ontology:constraint_vindicates(hebrew_continuity__bridge_pidginized__msun_d2, instrumental_utility_of_language_maintains_communal_bonds).
narrative_ontology:constraint_vindicates(hebrew_continuity__bridge_pidginized__msun_d2, pidginized_forms_can_sustain_cultural_continuity).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Use Hebrew as a contact language to maintain communal connection and identity markers across national boundaries, accepting a pidginized or learner's form in exchange for accessibility. They benefit from being able to participate in Jewish cultural exchange without the burden of fluency.
narrative_ontology:constraint_stakeholder(hebrew_continuity__bridge_pidginized__msun_d2, diaspora_jews_seeking_connection, beneficiary,
    moderate, biographical, mobile, global).

% Facilitate diaspora connection through Hebrew language programs, resources, and incentives, advancing soft power and engagement goals without requiring recipients to achieve native fluency. They benefit from increased diaspora ties and positive engagement metrics.
narrative_ontology:constraint_stakeholder(hebrew_continuity__bridge_pidginized__msun_d2, israeli_institutions_promoting_diaspora_engagement, beneficiary,
    institutional, generational, arbitrage, global).

% Analyze the contact language phenomenon as linguistic data—tracking its structure, use patterns, and role in diaspora interaction. They neither benefit from nor bear costs of the arrangement as a linguistic system.
narrative_ontology:constraint_stakeholder(hebrew_continuity__bridge_pidginized__msun_d2, academic_fields_studying_jewish_languages, observer,
    analytical, generational, analytical, global).

% Benefit indirectly from strengthened diaspora engagement and cultural affinity but do not administrate or drive the contact language structure. They may experience minor costs when accommodating diaspora Hebrew variations in international contexts.
narrative_ontology:constraint_stakeholder(hebrew_continuity__bridge_pidginized__msun_d2, native_hebrew_speakers_in_israel, beneficiary,
    organized, biographical, mobile, national).
narrative_ontology:stakeholder_secondary_role(hebrew_continuity__bridge_pidginized__msun_d2, native_hebrew_speakers_in_israel, payer).

% Advocate for exclusive liturgical use of Hebrew as the only authentic form, viewing contact language or vernacular forms as degrading sacredness. They would push for liturgical standardization but face no penalty for holding this view or using Hebrew liturgically.
narrative_ontology:constraint_stakeholder(hebrew_continuity__bridge_pidginized__msun_d2, liturgical_hebrew_advocates, excluded,
    organized, biographical, constrained, global).

% Insist that only native speaker intuition and daily generative use constitute authentic Hebrew, dismissing contact language forms as inadequate or inauthentic. They would promote fluency-based standards but face no barrier to advocating or using generative Hebrew.
narrative_ontology:constraint_stakeholder(hebrew_continuity__bridge_pidginized__msun_d2, native_generative_hebrew_advocates, excluded,
    organized, biographical, constrained, global).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Enables interaction and connection among geographically dispersed Jewish communities by providing a shared linguistic medium that balances accessibility with cultural resonance.
% TRANSFER_FUNCTION: Moves communicative effort and cultural exchange from isolated local communities to transnational diaspora networks, using Hebrew as the mediating language.
% ABSENT_VOICES: Arguments for exclusive liturgical use or strict native generative standards are present in the discourse but represent excluded positions—they would object if empowered to set the agenda but currently advocate from outside the coordination structure.
% DISAPPEARANCE_RATIONALE: If the contact language arrangement vanished overnight, diaspora Jews would shift to English, local vernaculars, or liturgical Hebrew for interaction; transnational Jewish cultural exchange would fragment or retreat to institutional channels; Israeli institutions would lose a low-cost engagement tool; academic study of contact language forms would lose its primary subject.
% FOUNDING_PROBLEM: Early postwar Jewish diaspora faced fragmentation and loss of shared vernacular: migration, acculturation, and language shift threatened to sever transnational communal bonds.
% FOUNDING_PROBLEM_CORROBORATION: Diaspora community leaders and social scientists outside the benefiting parties (e.g., researchers studying Jewish communal resilience in multicultural societies) attest that the problem of maintaining transnational connection remains live, though solutions are contested. Israeli engagement agencies confirm the ongoing utility of language-mediated connection, while scholars of diaspora identity note that no single solution has achieved consensus.
narrative_ontology:disappearance_verdict(hebrew_continuity__bridge_pidginized__msun_d2, world_rearranges).
narrative_ontology:founding_problem_status(hebrew_continuity__bridge_pidginized__msun_d2, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(hebrew_continuity__bridge_pidginized__msun_d2, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(hebrew_continuity__bridge_pidginized__msun_d2, 'none', 1).
narrative_ontology:epsilon_provenance(hebrew_continuity__bridge_pidginized__msun_d2, 0.15, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(hebrew_continuity__bridge_pidginized__msun_d2_tests).
:- end_tests(hebrew_continuity__bridge_pidginized__msun_d2_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is kept low (0.15) because the arrangement imposes minimal coercion—participants adopt the contact language voluntarily for connection, and exit options remain open (diaspora Jews can disengage, use English, or pursue liturgical/native paths). Suppression is negligible (0.05) as no barriers prevent alternative language use or expressions of Jewish identity. Theater ratio is moderate (0.40) reflecting that while the contact language serves real coordination, some performance occurs in claiming it as 'authentic Hebrew' amid debates with liturgical and native generative factions. Accessibility collapse (0.60) indicates that once understood, the contact language significantly reduces reliance on alternative communication methods for diaspora interaction, though not completely. Resistance is low (0.10) because the arrangement faces little active opposition—it is dismissed as inauthentic rather than actively resisted.
 *
 * PERSPECTIVAL GAP:
 *   From the beneficiary seats (diaspora Jews, Israeli institutions), the arrangement reads as enabling coordination—it solves the problem of cross-community Jewish interaction. From the excluded seats (liturgical advocates, native generative advocates), the same structure reads as inauthentic or diluted—a failure to meet their ideal of Hebrew. The engine computes this divergence from the structural data: beneficiaries experience low effective extraction (subsidy-like), excluded agents experience near-zero extraction but frame the constraint as culturally inadequate. The claimed type (rope) reflects the structural coordination function; the metrics describe low-extraction, low-suppression operation.
 *
 * DIRECTIONALITY LOGIC:
 *   Diaspora Jews seeking connection are structural beneficiaries: they gain communal belonging and identity expression with low effort (d ~0.15). Israeli institutions promoting diaspora engagement also benefit: they achieve outreach goals without bearing fluency costs (d ~0.20). Native Hebrew speakers in Israel gain indirectly through strengthened diaspora ties but do not administrate the contact language (d ~0.30). Liturgical and native generative advocates are excluded rather than coerced: they object to the arrangement's authenticity claims but face no penalty for dissent or alternative practices (d ~0.40–0.45, near symmetric). The academic observer role holds analytical exit (d ~0.50). No party bears significant costs; the structure coordinates voluntary participation.
 *
 * MANDATROPHY ANALYSIS:
 *   The arrangement does not suffer from mandatrophy—it remains functionally useful for its coordination purpose (diaspora connection) and shows no signs of degraded performance or inertial persistence. The sunset clause (expiry 2026-12-31 unless renewed) provides a clear transition mechanism, preventing atrophy. Theater ratio (0.40) indicates some performative debate but not theatrical maintenance of a defunct function. The coordination function (facilitating diaspora interaction) remains live, and beneficiaries continue to derive net benefits.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    contact_language_vs_degraded_liturgy,
    'Is the diaspora contact language a stable, functional coordination tool or a degraded form of liturgical Hebrew that fails to serve either sacred or vernacular needs?',
    'Longitudinal tracking of diaspora Jewish communities: if contact language use sustains cross-community interaction and identity engagement over generations without shifting toward liturgical or native forms, it supports the coordination reading; if use declines or shifts exclusively to liturgical contexts, it supports the degradation claim.',
    'If stable and functional, the arrangement is a genuine rope coordinating diaspora engagement; if degraded, it may function as a snare where participants invest effort in a form that delivers neither spiritual nor communicative returns.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(contact_language_vs_degraded_liturgy, empirical, 'Whether the contact language represents functional coordination or degraded liturgy.').

omega_variable(
    authenticity_debates_as_performance,
    'To what extent do debates over the ''authenticity'' of contact language Hebrew constitute performative theater that sustains engagement rather than indicating functional failure?',
    'Discourse analysis of diaspora Hebrew forums: if authenticity debates correlate with increased participation and connection-seeking behavior (rather than disengagement), they serve as engagement mechanisms; if debates lead to abandonment of Hebrew interaction, they indicate functional inadequacy.',
    'If debates are performative and engagement-sustaining, theater ratio may overstate inert performance; if debates signal functional failure, the arrangement risks becoming a snare where authenticity conflicts extract effort without yielding returns.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(authenticity_debates_as_performance, conceptual, 'Whether authenticity debates function as engagement theater or signal inadequacy.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(hebrew_continuity__bridge_pidginized__msun_d2, 2020, 2031).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(hebrew_continuity__bridge_pidginized__msun_d2_tr_t2020, hebrew_continuity__bridge_pidginized__msun_d2, theater_ratio, 2020, 0.35).
narrative_ontology:measurement(hebrew_continuity__bridge_pidginized__msun_d2_tr_t2023, hebrew_continuity__bridge_pidginized__msun_d2, theater_ratio, 2023, 0.38).
narrative_ontology:measurement(hebrew_continuity__bridge_pidginized__msun_d2_tr_t2026, hebrew_continuity__bridge_pidginized__msun_d2, theater_ratio, 2026, 0.4).
narrative_ontology:measurement(hebrew_continuity__bridge_pidginized__msun_d2_tr_t2029, hebrew_continuity__bridge_pidginized__msun_d2, theater_ratio, 2029, 0.42).
narrative_ontology:measurement(hebrew_continuity__bridge_pidginized__msun_d2_tr_t2031, hebrew_continuity__bridge_pidginized__msun_d2, theater_ratio, 2031, 0.45).

% Extraction over time
narrative_ontology:measurement(hebrew_continuity__bridge_pidginized__msun_d2_be_t2020, hebrew_continuity__bridge_pidginized__msun_d2, base_extractiveness, 2020, 0.12).
narrative_ontology:measurement(hebrew_continuity__bridge_pidginized__msun_d2_be_t2023, hebrew_continuity__bridge_pidginized__msun_d2, base_extractiveness, 2023, 0.13).
narrative_ontology:measurement(hebrew_continuity__bridge_pidginized__msun_d2_be_t2026, hebrew_continuity__bridge_pidginized__msun_d2, base_extractiveness, 2026, 0.15).
narrative_ontology:measurement(hebrew_continuity__bridge_pidginized__msun_d2_be_t2029, hebrew_continuity__bridge_pidginized__msun_d2, base_extractiveness, 2029, 0.16).
narrative_ontology:measurement(hebrew_continuity__bridge_pidginized__msun_d2_be_t2031, hebrew_continuity__bridge_pidginized__msun_d2, base_extractiveness, 2031, 0.15).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(hebrew_continuity__bridge_pidginized__msun_d2, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:affects_constraint(hebrew_continuity__bridge_pidginized__msun_d2, hebrew_continuity__liturgical_preservation).
narrative_ontology:affects_constraint(hebrew_continuity__bridge_pidginized__msun_d2, hebrew_continuity__native_generative).

% DUAL FORMULATION NOTE:
% The hebrew_continuity kernel decomposes into three structurally distinct readings: liturgical_preservation (Mountain, near-zero extraction), native_generative (Rope/Tangled Rope pending speaker base), and bridge_pidginized (Rope, instrumental utility-driven contact language). These are not alternative measurements of one constraint but distinct arrangements with different beneficiary/victim structures, extinction risks, and coordination functions. The bridge_pidginized reading influences the others by demonstrating an viable alternative path for diaspora engagement that neither requires liturgical exclusivity nor native fluency.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
