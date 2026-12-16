% ============================================================================
% CONSTRAINT STORY: legitimacy_of_imposed_practice__exogenous_override_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_legitimacy_of_imposed_practice__exogenous_override_reading, []).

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
 *   constraint_id: legitimacy_of_imposed_practice__exogenous_override_reading
 *   human_readable: State Decree as Legitimacy for Imposed Practice (Exogenous Override Reading)
 *   domain: political/historical
 *
 * SUMMARY:
 *   Early Republican Turkey (1923-1943) legally abolished the Hijri and Rumi
 *   calendars in favor of the Gregorian calendar (1926), made Sunday the
 *   weekly rest day (1935), and enforced new public dress norms (the 1925 Hat
 *   Law and the discouragement of veiling). The state's claim, and this
 *   reading's core premise, is that a valid legal mandate is sufficient to
 *   displace prior practice: compliance follows from decree, and
 *   internalization is neither a condition nor a measure of success. Rural
 *   households continued to reckon planting, festivals, and Ramadan by the
 *   old calendars and wore the new dress chiefly when officials were present;
 *   the ulema lost their jurisdiction over time and dress; urban
 *   professionals and merchants gained standardized administrative and
 *   commercial time. The constraint is claimed as tangled_rope: a real
 *   coordination function (unified administration) and real asymmetric
 *   extraction (adjustment costs imposed without consultation).
 *
 * KEY AGENTS:
 *   - republican_modernizing_state: Agenda setter and structural beneficiary (institutional/arbitrage) - issues and enforces the decrees, collects compliance and legitimacy
 *   - diyanet_religious_administration: Secondary agenda setter (institutional/constrained) - administers religion under state control and disseminates the official order
 *   - urban_secular_professional_class: Primary beneficiary (organized/mobile) - staffs the new institutions, gains status and standardized time
 *   - provincial_merchant_network: Secondary beneficiary (moderate/mobile) - gains from Gregorian commercial alignment
 *   - rural_peasantry: Primary target (powerless/trapped) - bears adjustment costs without consultation
 *   - ottoman_ulema_network: Displaced target (organized/constrained) - loses jurisdiction over time, law, and dress
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(legitimacy_of_imposed_practice__exogenous_override_reading, 0.52).
domain_priors:suppression_score(legitimacy_of_imposed_practice__exogenous_override_reading, 0.68).
domain_priors:theater_ratio(legitimacy_of_imposed_practice__exogenous_override_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(legitimacy_of_imposed_practice__exogenous_override_reading, extractiveness, 0.52).
narrative_ontology:constraint_metric(legitimacy_of_imposed_practice__exogenous_override_reading, suppression_requirement, 0.68).
narrative_ontology:constraint_metric(legitimacy_of_imposed_practice__exogenous_override_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(legitimacy_of_imposed_practice__exogenous_override_reading, accessibility_collapse, 0.58).
narrative_ontology:constraint_metric(legitimacy_of_imposed_practice__exogenous_override_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(legitimacy_of_imposed_practice__exogenous_override_reading, tangled_rope).
narrative_ontology:human_readable(legitimacy_of_imposed_practice__exogenous_override_reading, "State Decree as Legitimacy for Imposed Practice (Exogenous Override Reading)").
narrative_ontology:topic_domain(legitimacy_of_imposed_practice__exogenous_override_reading, "political/historical").

domain_priors:requires_active_enforcement(legitimacy_of_imposed_practice__exogenous_override_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(legitimacy_of_imposed_practice__exogenous_override_reading, '04fdc855-930b-4eab-bd82-f8fdd591e6e3').
narrative_ontology:cs_kernel_codification('04fdc855-930b-4eab-bd82-f8fdd591e6e3', formalized).
narrative_ontology:cs_authority_grounding('04fdc855-930b-4eab-bd82-f8fdd591e6e3', extraction).
narrative_ontology:cs_interpretation_layer_present('04fdc855-930b-4eab-bd82-f8fdd591e6e3').
narrative_ontology:cs_reading_relation('04fdc855-930b-4eab-bd82-f8fdd591e6e3', legitimacy_of_imposed_practice__endogenous_climb_reading, forecloses).
narrative_ontology:cs_reading_relation('04fdc855-930b-4eab-bd82-f8fdd591e6e3', legitimacy_of_imposed_practice__hybrid_scaffolding_reading, influences).
narrative_ontology:cs_axiom('04fdc855-930b-4eab-bd82-f8fdd591e6e3', foundational, decree_establishes_valid_practice).
narrative_ontology:cs_axiom_status(decree_establishes_valid_practice, holdable).
narrative_ontology:cs_axiom_grounding('04fdc855-930b-4eab-bd82-f8fdd591e6e3', decree_establishes_valid_practice, conventional).
narrative_ontology:cs_axiom('04fdc855-930b-4eab-bd82-f8fdd591e6e3', secondary, internalization_not_required_for_compliance).
narrative_ontology:cs_axiom_status(internalization_not_required_for_compliance, holdable).
narrative_ontology:cs_axiom_grounding('04fdc855-930b-4eab-bd82-f8fdd591e6e3', internalization_not_required_for_compliance, empirically_contingent).
narrative_ontology:cs_reference_frame('04fdc855-930b-4eab-bd82-f8fdd591e6e3', sovereign_decree_sufficiency).
narrative_ontology:cs_drift_state('04fdc855-930b-4eab-bd82-f8fdd591e6e3', post_revolutionary_consolidation, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('04fdc855-930b-4eab-bd82-f8fdd591e6e3', '').
narrative_ontology:cs_kernel_id(legitimacy_of_imposed_practice__exogenous_override_reading, legitimacy_of_imposed_practice).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(legitimacy_of_imposed_practice__exogenous_override_reading, republican_modernizing_state).
narrative_ontology:constraint_beneficiary(legitimacy_of_imposed_practice__exogenous_override_reading, urban_secular_professional_class).
narrative_ontology:constraint_beneficiary(legitimacy_of_imposed_practice__exogenous_override_reading, provincial_merchant_network).
narrative_ontology:constraint_victim(legitimacy_of_imposed_practice__exogenous_override_reading, rural_peasantry).
narrative_ontology:constraint_victim(legitimacy_of_imposed_practice__exogenous_override_reading, ottoman_ulema_network).
narrative_ontology:constraint_vindicates(legitimacy_of_imposed_practice__exogenous_override_reading, secular_modernization_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Issues and enforces the calendar and dress decrees through the Grand National Assembly, courts, gendarmerie, schools, and the Diyanet. It collects compliance, administrative uniformity, and legitimacy from the arrangement; because it writes the rules it can revise them at will, yet its legitimacy is fused with the reform program, so reversal would be regime-threatening.
narrative_ontology:constraint_stakeholder(legitimacy_of_imposed_practice__exogenous_override_reading, republican_modernizing_state, agenda_setter,
    institutional, generational, arbitrage, national).
narrative_ontology:stakeholder_secondary_role(legitimacy_of_imposed_practice__exogenous_override_reading, republican_modernizing_state, beneficiary).

% Created in 1924 to administer Sunni religious affairs under state control after the abolition of the caliphate and the ulema's institutions. It disseminates the official calendar and interprets the reforms for believers; its authority depends on the state that created it, and it cannot oppose the decrees without dissolving its own mandate.
narrative_ontology:constraint_stakeholder(legitimacy_of_imposed_practice__exogenous_override_reading, diyanet_religious_administration, agenda_setter,
    institutional, generational, constrained, national).

% Lawyers, teachers, physicians, journalists, and civil servants who staff the new institutions. Their careers, status, and social world run on the Gregorian calendar and secular public norms; they can move between state and private sectors and align with European professional time, so the reforms subsidize their position.
narrative_ontology:constraint_stakeholder(legitimacy_of_imposed_practice__exogenous_override_reading, urban_secular_professional_class, beneficiary,
    organized, biographical, mobile, national).

% Traders whose dealings with European markets are simplified by Gregorian alignment and Sunday schedules. They gain transaction-cost reductions and legal certainty, but remain exposed to rural demand and local religious sensibilities, so their benefit is real yet bounded.
narrative_ontology:constraint_stakeholder(legitimacy_of_imposed_practice__exogenous_override_reading, provincial_merchant_network, beneficiary,
    moderate, biographical, mobile, regional).

% Agricultural households whose planting, festivals, tax days, and religious observances were organized around the older calendars. They must use the new calendar for official business and adopt the new dress in public, while bearing the adjustment costs; they were not consulted and have no representative voice. Exit would mean abandoning land and community.
narrative_ontology:constraint_stakeholder(legitimacy_of_imposed_practice__exogenous_override_reading, rural_peasantry, payer,
    powerless, biographical, trapped, local).

% Religious scholars and madrasa teachers whose jurisdiction over time, law, and dress was displaced. Their institutions were abolished in 1924 and their public roles restricted; some accommodate into the Diyanet, others withdraw or resist. They bear the loss of authority and office, and their network retains moral authority that the state treats as a threat.
narrative_ontology:constraint_stakeholder(legitimacy_of_imposed_practice__exogenous_override_reading, ottoman_ulema_network, payer,
    organized, generational, constrained, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(legitimacy_of_imposed_practice__exogenous_override_reading, republican_modernizing_state).
narrative_ontology:fixing_cost_class(legitimacy_of_imposed_practice__exogenous_override_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Unifies time reckoning, legal administration, schooling, taxation, and public dress norms under one state calendar and one public order, replacing a plurality of religiously administered calendars and confessional dress codes that fragmented administration and commerce.
% TRANSFER_FUNCTION: Moves compliance, legitimacy, and administrative control to the republican state apparatus and its professional beneficiaries; moves adjustment costs (loss of familiar time reckoning, dress restrictions, abolished religious offices) onto rural populations and religious functionaries.
% ABSENT_VOICES: Rural peasant households, women subject to dress campaigns, and the ulema were not consulted and had no representative in the Grand National Assembly. Their objections surfaced through uprisings (Sheikh Said, 1925; Menemen, 1930), which were suppressed, and through private non-compliance and workarounds; they would object to the costs and to the absence of any opt-out.
% DISAPPEARANCE_RATIONALE: If the reform decrees vanished overnight, state administration, schooling, and foreign commerce would still run on the Gregorian calendar, but rural households and religious communities would reinstate religious time and dress; plurality would return and the republican state's legitimacy claim would be shaken. Arrangements clearly depend on the constraint.
% FOUNDING_PROBLEM: The late Ottoman polity ran on multiple calendars (Hijri, Rumi fiscal, Julian), religiously administered time, and confessional dress codes that marked status and community. Modernizers argued this fragmented taxation, education, commerce, and legal administration, and that a modern state required a unified secular public order.
% FOUNDING_PROBLEM_CORROBORATION: The republican state and urban professional beneficiaries attest the administrative-coordination problem; rural households and religious communities attest that the problem was the state's, not theirs, and that the arrangement solves it by imposing costs on them. Independent historians of the late Ottoman and early republican period document both the administrative gains and the coercive costs from outside the beneficiary set; no party outside the beneficiaries attests that decree alone legitimates the displacement.
narrative_ontology:disappearance_verdict(legitimacy_of_imposed_practice__exogenous_override_reading, world_rearranges).
narrative_ontology:founding_problem_status(legitimacy_of_imposed_practice__exogenous_override_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(legitimacy_of_imposed_practice__exogenous_override_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(legitimacy_of_imposed_practice__exogenous_override_reading, 'none', 1).
narrative_ontology:epsilon_provenance(legitimacy_of_imposed_practice__exogenous_override_reading, 0.52, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(legitimacy_of_imposed_practice__exogenous_override_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(legitimacy_of_imposed_practice__exogenous_override_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(legitimacy_of_imposed_practice__exogenous_override_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is moderate (0.52) because the imposed practices redistribute adjustment costs and administrative benefits without transferring a large material surplus; the state also delivers genuine coordination. Suppression is high (0.68): enforcement runs through courts, gendarmerie, dismissals, and the 1924 abolition of the ulema's institutions, and the Sheikh Said (1925) and Menemen (1930) episodes show both resistance and its repression. Theater is moderate (0.42): public compliance is often performative, with older practices maintained privately, and the ratio rises over the interval as overt coercion declines and normalized display replaces it. Accessibility collapse (0.58) is high for anyone dealing with the state, while private religious time survives. Resistance (0.55) is real but uncoordinated. The measurement series run on a single shared grid so every metric is authored at every time point.
 *
 * PERSPECTIVAL GAP:
 *   From the state seat the constraint is legitimate coordination: a valid decree unifying a fragmented polity. From the rural and ulema seats the same structure is extraction: costs imposed by a distant authority with no consultation and no exit. The urban professional seat experiences it as mobility and modernization. The engine computes these divergences from the structural data rather than from the authored claim.
 *
 * DIRECTIONALITY LOGIC:
 *   The state is a beneficiary with arbitrage exit (it writes the rules), so its d sits near the beneficiary end. Urban professionals and merchants are beneficiaries with mobile exit, also low d. Rural peasantry is a victim with trapped exit at local scope, so its d sits near the full-target end. The ulema are victims with constrained exit, high d but below the peasantry. No overrides are needed: the beneficiary/victim declarations plus exit options already differentiate the seats.
 *
 * MANDATROPHY ANALYSIS:
 *   The administrative coordination problem that founded the reforms is substantially solved, yet the enforcement apparatus persists and extends into dress, language, and religion. The mandatrophy question is whether the mandate has outlived its function. The exogenous reading says no: legitimate state authority continues to define public practice regardless of internalization. The endogenous reading says the persistent enforcement is evidence the mandate was never internalized. The authored founding_problem_status is contested because the parties dispute whether the original problem is solved or merely displaced.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This story is the exogenous_override_reading of the legitimacy_of_imposed_practice kernel. Which structural element distinguishes it from the endogenous_climb and hybrid_scaffolding readings, and would adopting either sibling change the classification?',
    'Compare the three readings'' constraint stories: same kernel, same historical material, different claim about whether internalization is a condition of durable displacement. The comparison is conceptual, not empirical.',
    'If the endogenous reading is correct, the exogenous reading''s core premise fails and its apparent coordination is really extraction sustained by suppression; if the exogenous reading is correct, the same metrics describe legitimate coordination with unavoidable adjustment costs.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Kernel-reading location: exogenous override vs endogenous climb vs hybrid scaffolding.').

omega_variable(
    internalization_vs_compliance_persistence,
    'Does compliance with the imposed calendar and dress persist when coercive enforcement relaxes, or does practice revert to the prior order?',
    'Observe rural and provincial compliance after gendarmerie pressure declines and across generations: whether the new practices are transmitted without legal threat, or only performed in front of officials.',
    'Reversion without enforcement would show that legal mandate alone is insufficient and support the endogenous reading; durable transmission would support the exogenous reading''s claim that decree can displace practice regardless of prior internalization.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(internalization_vs_compliance_persistence, empirical, 'Whether decree-only compliance persists without internalization.').

omega_variable(
    calendar_dress_epsilon_split,
    'Do calendar imposition and dress imposition constitute one constraint or two, given that the calendar shows near-total official displacement with practical workarounds while dress shows partial displacement under coercive enforcement?',
    'Author separate constraint stories for each observable if their epsilon diverges materially; this story anchors the calendar case and records the dress case as a linked imposition in the same reform program.',
    'If epsilon differs materially, this composite story averages two constraints and should be decomposed; the kernel reading would then be assessed per observable.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(calendar_dress_epsilon_split, conceptual, 'Epsilon-invariance check across the calendar and dress observables.').

omega_variable(
    beneficiary_incidence,
    'Who captures the gains of imposed practice: the state apparatus, the urban professional class, commercial networks, or a diffuse modernization benefit?',
    'Trace receipts: administrative capacity and legitimacy accrue to the state apparatus; status and professional opportunity to the urban professional class; transaction-cost reductions to merchants; adjustment costs to rural and religious populations.',
    'If the gains are diffuse rather than captured, gain_flow should be ''diffuse'' and the constraint is closer to a coordination rope; if the state elite captures them, the tangled-rope reading with a named beneficiary is correct.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(beneficiary_incidence, conceptual, 'Who captures the gains from imposed practice.').

omega_variable(
    suppression_mechanism_ambiguity,
    'Is the suppression measured here structural (gendarmerie, courts, dismissal) or internalized (deference, shame, self-policing) in the rural population?',
    'Post-enforcement observation: if public compliance persists after coercive capacity is withdrawn, the suppression is partly internalized; if it collapses, it was structural.',
    'If internalized, effective suppression is higher than the structural measure and the exogenous reading''s ''compliance without internalization'' claim is partly false; if structural, the arrangement depends on continuous enforcement.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_ambiguity, empirical, 'Structural vs internalized suppression mechanism.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(legitimacy_of_imposed_practice__exogenous_override_reading, 0, 20).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(legi_tr_t0, legitimacy_of_imposed_practice__exogenous_override_reading, theater_ratio, 0, 0.1).
narrative_ontology:measurement(legi_tr_t4, legitimacy_of_imposed_practice__exogenous_override_reading, theater_ratio, 4, 0.2).
narrative_ontology:measurement(legi_tr_t8, legitimacy_of_imposed_practice__exogenous_override_reading, theater_ratio, 8, 0.3).
narrative_ontology:measurement(legi_tr_t12, legitimacy_of_imposed_practice__exogenous_override_reading, theater_ratio, 12, 0.37).
narrative_ontology:measurement(legi_tr_t16, legitimacy_of_imposed_practice__exogenous_override_reading, theater_ratio, 16, 0.4).
narrative_ontology:measurement(legi_tr_t20, legitimacy_of_imposed_practice__exogenous_override_reading, theater_ratio, 20, 0.42).

% Extraction over time
narrative_ontology:measurement(legi_be_t0, legitimacy_of_imposed_practice__exogenous_override_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(legi_be_t4, legitimacy_of_imposed_practice__exogenous_override_reading, base_extractiveness, 4, 0.42).
narrative_ontology:measurement(legi_be_t8, legitimacy_of_imposed_practice__exogenous_override_reading, base_extractiveness, 8, 0.5).
narrative_ontology:measurement(legi_be_t12, legitimacy_of_imposed_practice__exogenous_override_reading, base_extractiveness, 12, 0.53).
narrative_ontology:measurement(legi_be_t16, legitimacy_of_imposed_practice__exogenous_override_reading, base_extractiveness, 16, 0.52).
narrative_ontology:measurement(legi_be_t20, legitimacy_of_imposed_practice__exogenous_override_reading, base_extractiveness, 20, 0.52).

% Suppression requirement over time
narrative_ontology:measurement(legi_su_t0, legitimacy_of_imposed_practice__exogenous_override_reading, suppression_requirement, 0, 0.25).
narrative_ontology:measurement(legi_su_t4, legitimacy_of_imposed_practice__exogenous_override_reading, suppression_requirement, 4, 0.52).
narrative_ontology:measurement(legi_su_t8, legitimacy_of_imposed_practice__exogenous_override_reading, suppression_requirement, 8, 0.65).
narrative_ontology:measurement(legi_su_t12, legitimacy_of_imposed_practice__exogenous_override_reading, suppression_requirement, 12, 0.7).
narrative_ontology:measurement(legi_su_t16, legitimacy_of_imposed_practice__exogenous_override_reading, suppression_requirement, 16, 0.69).
narrative_ontology:measurement(legi_su_t20, legitimacy_of_imposed_practice__exogenous_override_reading, suppression_requirement, 20, 0.68).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(legitimacy_of_imposed_practice__exogenous_override_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(legitimacy_of_imposed_practice__exogenous_override_reading, legitimacy_of_imposed_practice__endogenous_climb_reading).
narrative_ontology:affects_constraint(legitimacy_of_imposed_practice__exogenous_override_reading, legitimacy_of_imposed_practice__hybrid_scaffolding_reading).

% DUAL FORMULATION NOTE:
% The legitimacy_of_imposed_practice kernel is read three ways: exogenous override (decree suffices), endogenous climb (internalization required), and hybrid scaffolding (mandate plus quasi-endogenous pull). This story is the exogenous reading; it shares the kernel's historical material but not its epsilon, and the readings should be compared as separate constraints rather than averaged.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
