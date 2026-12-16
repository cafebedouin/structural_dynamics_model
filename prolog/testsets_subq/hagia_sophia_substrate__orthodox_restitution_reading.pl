% ============================================================================
% CONSTRAINT STORY: hagia_sophia_substrate__orthodox_restitution_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_hagia_sophia_substrate__orthodox_restitution_reading, []).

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
    constraint_indexing:directionality_override/3,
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
 *   constraint_id: hagia_sophia_substrate__orthodox_restitution_reading
 *   human_readable: Orthodox Restitution Claim over Hagia Sophia
 *   domain: cultural heritage/sovereignty/religious authority
 *
 * SUMMARY:
 *   One reading of the Hagia Sophia kernel: the claim that the site's
 *   legitimacy derives from its foundation as a Christian cathedral and that
 *   it should return to Orthodox ecclesiastical control or, failing that,
 *   remain neutral. The claim has no enforcement pathway. Turkey holds and
 *   administers the site, which has functioned as a mosque since 2020, and no
 *   court or body hears the Orthodox title. Its extractiveness is therefore
 *   low in material terms while its symbolic productivity is high: it
 *   sustains diaspora identity, Patriarchate standing and a standing
 *   diplomatic grievance between Greece and Turkey. This story models the
 *   claim as an operative normative-diplomatic constraint, with the Orthodox
 *   diaspora and the Greek state as beneficiaries and Turkish sovereignty and
 *   Islamic worship continuity as payers. Metrics are authored independently
 *   of the claimed type.
 *
 * KEY AGENTS:
 *   - ecumenical_patriarchate: claimant and institutional recipient (organized/constrained) â carries the canonical claim at legal risk inside Turkey
 *   - greek_state: beneficiary (institutional/mobile) â converts the claim into diplomatic and domestic political capital
 *   - eastern_orthodox_diaspora: beneficiary (moderate/constrained) â collects identity continuity it cannot act on
 *   - turkish_state: payer and custodian of the site (institutional/constrained) â sovereignty contested by the claim
 *   - diyanet: administrator of Islamic worship (institutional/mobile) â operates the standing arrangement
 *   - muslim_worshippers: payer (moderate/constrained) â worship continuity delegitimized by the claim
 *   - turkish_secular_public: excluded (moderate/constrained) â preferred the museum settlement, represented by neither religious reading
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(hagia_sophia_substrate__orthodox_restitution_reading, 0.3).
domain_priors:suppression_score(hagia_sophia_substrate__orthodox_restitution_reading, 0.18).
domain_priors:theater_ratio(hagia_sophia_substrate__orthodox_restitution_reading, 0.58).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(hagia_sophia_substrate__orthodox_restitution_reading, extractiveness, 0.3).
narrative_ontology:constraint_metric(hagia_sophia_substrate__orthodox_restitution_reading, suppression_requirement, 0.18).
narrative_ontology:constraint_metric(hagia_sophia_substrate__orthodox_restitution_reading, theater_ratio, 0.58).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(hagia_sophia_substrate__orthodox_restitution_reading, accessibility_collapse, 0.25).
narrative_ontology:constraint_metric(hagia_sophia_substrate__orthodox_restitution_reading, resistance, 0.62).

% --- Constraint claim ---
narrative_ontology:constraint_claim(hagia_sophia_substrate__orthodox_restitution_reading, piton).
narrative_ontology:human_readable(hagia_sophia_substrate__orthodox_restitution_reading, "Orthodox Restitution Claim over Hagia Sophia").
narrative_ontology:topic_domain(hagia_sophia_substrate__orthodox_restitution_reading, "cultural heritage/sovereignty/religious authority").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(hagia_sophia_substrate__orthodox_restitution_reading, '1917188b-9c28-41b2-aeb0-b779e1fc8757').
narrative_ontology:cs_kernel_codification('1917188b-9c28-41b2-aeb0-b779e1fc8757', distributed).
narrative_ontology:cs_authority_grounding('1917188b-9c28-41b2-aeb0-b779e1fc8757', lineage).
narrative_ontology:cs_interpretation_layer_present('1917188b-9c28-41b2-aeb0-b779e1fc8757').
narrative_ontology:cs_reading_relation('1917188b-9c28-41b2-aeb0-b779e1fc8757', hagia_sophia_substrate__islamic_sovereignty_reading, coexists_with).
narrative_ontology:cs_reading_relation('1917188b-9c28-41b2-aeb0-b779e1fc8757', hagia_sophia_substrate__universal_heritage_reading, influences).
narrative_ontology:cs_axiom('1917188b-9c28-41b2-aeb0-b779e1fc8757', foundational, consecration_survives_foreign_sovereignty).
narrative_ontology:cs_axiom_status(consecration_survives_foreign_sovereignty, holdable).
narrative_ontology:cs_axiom_grounding('1917188b-9c28-41b2-aeb0-b779e1fc8757', consecration_survives_foreign_sovereignty, deontological).
narrative_ontology:cs_axiom('1917188b-9c28-41b2-aeb0-b779e1fc8757', secondary, neutrality_is_an_acceptable_remedy).
narrative_ontology:cs_axiom_status(neutrality_is_an_acceptable_remedy, holdable).
narrative_ontology:cs_axiom_grounding('1917188b-9c28-41b2-aeb0-b779e1fc8757', neutrality_is_an_acceptable_remedy, conventional).
narrative_ontology:cs_reference_frame('1917188b-9c28-41b2-aeb0-b779e1fc8757', cathedral_foundation_continuity).
narrative_ontology:cs_drift_state('1917188b-9c28-41b2-aeb0-b779e1fc8757', post_2020_reconversion, gap(repudiation_pressure, substantial, false)).
narrative_ontology:cs_created_at('1917188b-9c28-41b2-aeb0-b779e1fc8757', '').
narrative_ontology:cs_kernel_id(hagia_sophia_substrate__orthodox_restitution_reading, hagia_sophia_substrate).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(hagia_sophia_substrate__orthodox_restitution_reading, eastern_orthodox_diaspora).
narrative_ontology:constraint_beneficiary(hagia_sophia_substrate__orthodox_restitution_reading, greek_state).
narrative_ontology:constraint_victim(hagia_sophia_substrate__orthodox_restitution_reading, turkish_state).
narrative_ontology:constraint_victim(hagia_sophia_substrate__orthodox_restitution_reading, muslim_worshippers).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% The See of Constantinople holds the canonical claim to the site's Christian identity and would be the ecclesiastical recipient of any restitution, but it sits inside Turkey, where its clergy, property and seminary prospects depend on Turkish law. It advances the claim mainly through liturgy elsewhere, letters and quiet diplomacy, and gains moral standing from it while carrying the reprisal risk. It cannot abandon the claim without ceasing to be what it is, and cannot press it without endangering itself.
narrative_ontology:constraint_stakeholder(hagia_sophia_substrate__orthodox_restitution_reading, ecumenical_patriarchate, agenda_setter,
    organized, generational, constrained, global).

% Raises the claim in bilateral relations, in multilateral settings and in diaspora politics. It collects a diplomatic talking point and domestic political capital without administering the claim or bearing its costs, and it can raise or lower the issue's profile at will. No material flow reaches it from the site's status.
narrative_ontology:constraint_stakeholder(hagia_sophia_substrate__orthodox_restitution_reading, greek_state, beneficiary,
    institutional, generational, mobile, regional).
narrative_ontology:stakeholder_secondary_role(hagia_sophia_substrate__orthodox_restitution_reading, greek_state, agenda_setter).

% Communities across Greece, the Balkans, North America and Australia for whom the site anchors an unbroken Christian presence. They collect identity continuity from the claim and bear it as an attachment that cannot be acted on; most have never visited and none can affect the site's administration.
narrative_ontology:constraint_stakeholder(hagia_sophia_substrate__orthodox_restitution_reading, eastern_orthodox_diaspora, beneficiary,
    moderate, biographical, constrained, global).

% Sovereign custodian of the site, administered through the endowment successor and the religious-affairs presidency. The claim treats its title as provisional and its sovereignty as contestable, so it pays in legitimacy; it can neither concede the point cheaply nor escape the history. It controls the site's use and can open or close it to non-Muslim ceremony, but it cannot make the claim disappear by policy.
narrative_ontology:constraint_stakeholder(hagia_sophia_substrate__orthodox_restitution_reading, turkish_state, payer,
    institutional, generational, constrained, national).

% Administers and staffs Islamic worship at the site, operating the standing arrangement day to day. It holds the operational role that restitution would remove, but it is an administrative body whose remit could be reorganized by the state, so its stake is institutional rather than personal.
narrative_ontology:constraint_stakeholder(hagia_sophia_substrate__orthodox_restitution_reading, diyanet, agenda_setter,
    institutional, generational, mobile, national).

% Pray at the site and experience its mosque status as continuous with five centuries of use. The claim casts that worship as an interruption of the building's true purpose, so they bear delegitimation without bearing material costs. Other mosques are available, but the site's specific standing is not substitutable for them.
narrative_ontology:constraint_stakeholder(hagia_sophia_substrate__orthodox_restitution_reading, muslim_worshippers, payer,
    moderate, biographical, constrained, national).

% Citizens who preferred the museum settlement and are represented by neither the restitution claim nor the mosque administration. They would object to both religious claims on the building, but no party treats them as an interlocutor, and the 2020 change was contested inside Turkey as well as outside it.
narrative_ontology:constraint_stakeholder(hagia_sophia_substrate__orthodox_restitution_reading, turkish_secular_public, excluded,
    moderate, biographical, constrained, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(hagia_sophia_substrate__orthodox_restitution_reading, diffuse).
narrative_ontology:fixing_cost_class(hagia_sophia_substrate__orthodox_restitution_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a normative frame for the stewardship of a consecrated site: it coordinates Orthodox identity across jurisdictions, preserves a canonical record of continuity, and supports the general norm that sacred sites are not unilaterally converted by conquest.
% TRANSFER_FUNCTION: Moves symbolic legitimacy rather than material goods: it withdraws legitimacy from the site's current use and deposits moral standing with Orthodox institutions and diplomatic capital with the Greek state. No property, revenue or access changes hands.
% ABSENT_VOICES: The Turkish secular public that preferred the museum settlement is represented by neither religious reading and has no seat in this one. Also absent are voices inside the Patriarchate that oppose pressing the claim because reprisals would fall on the institution: they sit within the beneficiary community but bear the cost. Muslim worshippers and the Turkish state appear as payers but are not treated as interlocutors by the claim.
% DISAPPEARANCE_RATIONALE: Nothing material would change: the site would remain a mosque under Turkish administration. What would rearrange is the institutional and identity layer resting on the claim: diaspora commemoration, Patriarchate standing, Greek diplomatic talking points and a durable source of bilateral friction would lose their anchor. The rearrangement is symbolic-institutional rather than material, which is why the parties would dispute its significance.
% FOUNDING_PROBLEM: A living church lost its principal cathedral to conquest and needed a structure that could carry memory, identity and a canonical claim with no worldly power to act on it.
% FOUNDING_PROBLEM_CORROBORATION: The Turkish state attests that the matter was settled by the 1453 conquest and again by the 2020 reconversion, and treats the claim as a diplomatic grievance rather than an open problem. Heritage and conservation bodies attest the building's Byzantine significance without attesting the Orthodox title. No party outside the beneficiary set attests the founding problem as practically live; the Patriarchate's own testimony is the primary account, and it is a claimant.
narrative_ontology:disappearance_verdict(hagia_sophia_substrate__orthodox_restitution_reading, world_rearranges).
narrative_ontology:founding_problem_status(hagia_sophia_substrate__orthodox_restitution_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(hagia_sophia_substrate__orthodox_restitution_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(hagia_sophia_substrate__orthodox_restitution_reading, 'none', 1).
narrative_ontology:epsilon_provenance(hagia_sophia_substrate__orthodox_restitution_reading, 0.3, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(hagia_sophia_substrate__orthodox_restitution_reading_tests).
:- end_tests(hagia_sophia_substrate__orthodox_restitution_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored low (0.30 at the interval end) because the claim moves legitimacy, not property, and no mechanism converts it into material transfer. Suppression is very low (0.18) because the claim commands no coercive apparatus and cannot close exits for anyone. Theater is moderate-high (0.58) because the claim's activity is largely declarative and commemorative relative to any functional path to the site. Accessibility collapse is low (0.25) because alternative framings of the site remain fully available to every party. Resistance is high (0.62) because the Turkish state and the congregation actively contest the claim. The measurement series run on a single shared grid (1934, 1950, 1980, 2006, 2020, 2024) so no metric is silently backfilled at a point where it was not authored; the 2020 reconversion is the inflection where both series rise.
 *
 * PERSPECTIVAL GAP:
 *   From the Patriarchate's seat the claim is a duty of continuity carried at institutional risk. From the Greek state's seat it is cheap diplomatic capital that can be raised or lowered. From the diaspora's seat it is identity maintenance with no action attached. From the Turkish state's seat it is an external contestation of sovereignty over a national monument, and from the congregation's seat it is a delegitimation of continuous worship. The engine computes these per-seat classifications from power, exit and role; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   The Orthodox diaspora and the Greek state are declared beneficiaries: they collect identity and diplomatic goods without administering the claim, so they sit toward the beneficiary end. The Turkish state and the Muslim congregation are declared payers: the claim's operation withdraws legitimacy from their position, so they sit toward the target end. The Patriarchate is the author of the claim yet appears in neither declaration, so an override places the organized seat at d=0.6: its institutional survival inside Turkey depends on not pressing the claim, which puts it closer to a target than the beneficiary end that its role as agenda setter would suggest.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate question is whether the claim still serves its founding problem or has outlived it. The founding problem (loss of the cathedral, and the need to carry identity without power) is live: Orthodox liturgy is still not permitted at the site. But the claim's practical function has atrophied into symbolic maintenance, which is why it is claimed as inertial rather than as coordination or as pure extraction. If a venue for adjudication ever opened, the same structure would become an actively enforced hybrid or, from the Turkish seat, an extraction plain and simple; the classification is sensitive to enforcement capacity, not to the sincerity of the claimants.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_contest_location,
    'Where is the disagreement between the readings of the Hagia Sophia kernel actually located?',
    'Compare the readings'' declared legitimacy sources and their beneficiary/victim sets. This reading grounds legitimacy in the cathedral founding and assigns symbolic benefit to the Orthodox diaspora and the Greek state, with Turkish sovereignty and Islamic worship as payers; sibling readings ground legitimacy elsewhere and therefore invert the seats.',
    'If the disagreement is only about who benefits, the kernel is a distributional contest; if it is about what the site is, the readings are incompatible framings and the contest is constitutive.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_contest_location, conceptual, 'This constraint is one reading of the hagia_sophia_substrate kernel; the readings differ on the legitimacy source, not on the facts of the building.').

omega_variable(
    material_versus_symbolic_extraction,
    'Does the restitution claim extract anything real, or is its extractiveness entirely symbolic?',
    'Track whether the claim ever converts into material outcomes (property, access, revenue, legal status) or remains a source of identity and diplomatic capital only.',
    'If only symbolic, the constraint is inertial and theatrical. If it converts into sovereignty costs for Turkey or identity mobilization for Greece, it is extractive in a stronger sense and the classification shifts away from inertia.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(material_versus_symbolic_extraction, empirical, 'Whether symbolic extraction counts as extraction for classification.').

omega_variable(
    enforcement_absence,
    'Is the absence of any enforcement pathway a permanent feature of the claim or a temporary condition?',
    'Watch for any institutional venue (international court, heritage mechanism, bilateral agreement) that could hear the claim; none currently has jurisdiction.',
    'If permanent, the claim is a durable inertial structure. If a venue opens, active enforcement becomes possible and the constraint moves toward an enforced hybrid or extraction.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(enforcement_absence, empirical, 'Whether the claim can ever acquire an enforcement mechanism.').

omega_variable(
    patriarchate_position_tradeoff,
    'Does pressing the restitution claim strengthen or weaken the Ecumenical Patriarchate''s position inside Turkey?',
    'Observe whether Turkish administrative measures affecting the Patriarchate (property, clergy, citizenship, legal status) correlate with the claim''s prominence.',
    'If reprisals follow, beneficiaries and payers overlap: the primary claimant bears the extraction, which would move the directionality of that seat further toward the target end.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(patriarchate_position_tradeoff, empirical, 'Whether the claim costs its own claimant.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(hagia_sophia_substrate__orthodox_restitution_reading, 1934, 2024).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(hagi_tr_t1934, hagia_sophia_substrate__orthodox_restitution_reading, theater_ratio, 1934, 0.35).
narrative_ontology:measurement(hagi_tr_t1950, hagia_sophia_substrate__orthodox_restitution_reading, theater_ratio, 1950, 0.38).
narrative_ontology:measurement(hagi_tr_t1980, hagia_sophia_substrate__orthodox_restitution_reading, theater_ratio, 1980, 0.45).
narrative_ontology:measurement(hagi_tr_t2006, hagia_sophia_substrate__orthodox_restitution_reading, theater_ratio, 2006, 0.52).
narrative_ontology:measurement(hagi_tr_t2020, hagia_sophia_substrate__orthodox_restitution_reading, theater_ratio, 2020, 0.62).
narrative_ontology:measurement(hagi_tr_t2024, hagia_sophia_substrate__orthodox_restitution_reading, theater_ratio, 2024, 0.58).

% Extraction over time
narrative_ontology:measurement(hagi_be_t1934, hagia_sophia_substrate__orthodox_restitution_reading, base_extractiveness, 1934, 0.2).
narrative_ontology:measurement(hagi_be_t1950, hagia_sophia_substrate__orthodox_restitution_reading, base_extractiveness, 1950, 0.22).
narrative_ontology:measurement(hagi_be_t1980, hagia_sophia_substrate__orthodox_restitution_reading, base_extractiveness, 1980, 0.25).
narrative_ontology:measurement(hagi_be_t2006, hagia_sophia_substrate__orthodox_restitution_reading, base_extractiveness, 2006, 0.28).
narrative_ontology:measurement(hagi_be_t2020, hagia_sophia_substrate__orthodox_restitution_reading, base_extractiveness, 2020, 0.33).
narrative_ontology:measurement(hagi_be_t2024, hagia_sophia_substrate__orthodox_restitution_reading, base_extractiveness, 2024, 0.3).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(hagia_sophia_substrate__orthodox_restitution_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(hagia_sophia_substrate__orthodox_restitution_reading, identity_coordination).
narrative_ontology:affects_constraint(hagia_sophia_substrate__orthodox_restitution_reading, hagia_sophia_substrate__islamic_sovereignty_reading).
narrative_ontology:affects_constraint(hagia_sophia_substrate__orthodox_restitution_reading, hagia_sophia_substrate__universal_heritage_reading).

% DUAL FORMULATION NOTE:
% Constraint family decomposed from the single colloquial claim 'the status of Hagia Sophia'. Each reading instantiates a distinct constraint with its own epsilon, beneficiary/victim set and stakeholders; family members are linked, never averaged. This member carries the Orthodox restitution reading.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(hagia_sophia_substrate__orthodox_restitution_reading, organized, 0.6).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
