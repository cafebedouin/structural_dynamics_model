% ============================================================================
% CONSTRAINT STORY: hoa_covenant_scope__behavioral_control_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-25
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_hoa_covenant_scope__behavioral_control_reading, []).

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
 *   constraint_id: hoa_covenant_scope__behavioral_control_reading
 *   human_readable: HOA Covenant Behavioral-Conformity Enforcement
 *   domain: property_law/collective_governance/urban_planning
 *
 * SUMMARY:
 *   A homeowners association enforces a recorded covenant governing exterior
 *   appearance and resident behavior. The covenant's stated purpose is to
 *   preserve property values by keeping the neighborhood visually uniform and
 *   behaviorally quiet; in operation, board enforcement reaches paint colors,
 *   landscaping, visible equipment, yard signs, flags, lifestyle patterns,
 *   and neighbor disputes. This constraint story treats the covenant as a
 *   behavioral-control regime whose extraction falls on residents who are
 *   nonconforming or aesthetically marginal, while the conformist majority
 *   and board-aligned homeowners receive the amenity and value expectation
 *   the regime produces.
 *
 * KEY AGENTS:
 *   - hoa_board: administrative and enforcement seat (institutional power, arbitrage exit)
 *   - conformist_majority: primary beneficiary (organized power, mobile exit)
 *   - board_aligned_homeowners: beneficiary faction (moderate power, mobile exit)
 *   - nonconformist_residents: primary target (powerless, constrained exit)
 *   - marginal_aesthetic_residents: target of subjective review (powerless, constrained exit)
 *   - prospective_homebuyers: excluded at purchase (moderate power, constrained exit)
 *   - civil_liberties_advocates: excluded external challenger (organized power, analytical exit)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(hoa_covenant_scope__behavioral_control_reading, 0.43).
domain_priors:suppression_score(hoa_covenant_scope__behavioral_control_reading, 0.62).
domain_priors:theater_ratio(hoa_covenant_scope__behavioral_control_reading, 0.35).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(hoa_covenant_scope__behavioral_control_reading, extractiveness, 0.43).
narrative_ontology:constraint_metric(hoa_covenant_scope__behavioral_control_reading, suppression_requirement, 0.62).
narrative_ontology:constraint_metric(hoa_covenant_scope__behavioral_control_reading, theater_ratio, 0.35).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(hoa_covenant_scope__behavioral_control_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(hoa_covenant_scope__behavioral_control_reading, resistance, 0.42).

% --- Constraint claim ---
narrative_ontology:constraint_claim(hoa_covenant_scope__behavioral_control_reading, snare).
narrative_ontology:human_readable(hoa_covenant_scope__behavioral_control_reading, "HOA Covenant Behavioral-Conformity Enforcement").
narrative_ontology:topic_domain(hoa_covenant_scope__behavioral_control_reading, "property_law/collective_governance/urban_planning").

domain_priors:requires_active_enforcement(hoa_covenant_scope__behavioral_control_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(hoa_covenant_scope__behavioral_control_reading, 'b60d1f69-c38b-4d5b-aab9-27db0ab431a4').
narrative_ontology:cs_kernel_codification('b60d1f69-c38b-4d5b-aab9-27db0ab431a4', fixed_text).
narrative_ontology:cs_authority_grounding('b60d1f69-c38b-4d5b-aab9-27db0ab431a4', lineage).
narrative_ontology:cs_interpretation_layer_present('b60d1f69-c38b-4d5b-aab9-27db0ab431a4').
narrative_ontology:cs_reading_relation('b60d1f69-c38b-4d5b-aab9-27db0ab431a4', hoa_covenant_scope__coordination_reading, coexists_with).
narrative_ontology:cs_reading_relation('b60d1f69-c38b-4d5b-aab9-27db0ab431a4', hoa_covenant_scope__extraction_reading, influences).
narrative_ontology:cs_axiom('b60d1f69-c38b-4d5b-aab9-27db0ab431a4', foundational, aesthetic_uniformity_preserves_property_value).
narrative_ontology:cs_axiom_status(aesthetic_uniformity_preserves_property_value, holdable).
narrative_ontology:cs_axiom_grounding('b60d1f69-c38b-4d5b-aab9-27db0ab431a4', aesthetic_uniformity_preserves_property_value, instrumental).
narrative_ontology:cs_axiom('b60d1f69-c38b-4d5b-aab9-27db0ab431a4', foundational, behavioral_conformity_is_a_covenant_interest).
narrative_ontology:cs_axiom_status(behavioral_conformity_is_a_covenant_interest, holdable).
narrative_ontology:cs_axiom_grounding('b60d1f69-c38b-4d5b-aab9-27db0ab431a4', behavioral_conformity_is_a_covenant_interest, conventional).
narrative_ontology:cs_reference_frame('b60d1f69-c38b-4d5b-aab9-27db0ab431a4', conformity_as_property_value_preservation).
narrative_ontology:cs_drift_state('b60d1f69-c38b-4d5b-aab9-27db0ab431a4', contemporary_expansive_enforcement, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('b60d1f69-c38b-4d5b-aab9-27db0ab431a4', '').
narrative_ontology:cs_kernel_id(hoa_covenant_scope__behavioral_control_reading, hoa_covenant_scope).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(hoa_covenant_scope__behavioral_control_reading, conformist_majority).
narrative_ontology:constraint_beneficiary(hoa_covenant_scope__behavioral_control_reading, board_aligned_homeowners).
narrative_ontology:constraint_victim(hoa_covenant_scope__behavioral_control_reading, nonconformist_residents).
narrative_ontology:constraint_victim(hoa_covenant_scope__behavioral_control_reading, marginal_aesthetic_residents).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Interprets and enforces the recorded covenants: issues violation letters, runs the architectural review committee, levies fines and assessments, and can place liens. Its authority is delegated from the recorded declaration and sustained by homeowner elections. Board members are themselves owners inside the same regime, so they hold both administrative discretion over the rules and personal exposure to them.
narrative_ontology:constraint_stakeholder(hoa_covenant_scope__behavioral_control_reading, hoa_board, agenda_setter,
    institutional, generational, arbitrage, local).

% Residents who share the board's aesthetic preferences, vote for board slates, and serve on committees. They receive a uniform streetscape, predictable resale conditions, and informal discretion over variances and citation timing that non-aligned residents do not get. Compliance is cheap for them because the standard already matches their practice, and they can move without bearing the enforcement machinery.
narrative_ontology:constraint_stakeholder(hoa_covenant_scope__behavioral_control_reading, board_aligned_homeowners, beneficiary,
    moderate, biographical, mobile, local).

% The numerical majority of owners who follow the appearance rules at low personal cost. They receive the amenity of a uniform environment and the value expectation the covenant promises, and they back enforcement at elections. They pay assessments but rarely pay fines; the burden of enforcement falls on their neighbors. They can sell and leave with the covenant's value premium intact.
narrative_ontology:constraint_stakeholder(hoa_covenant_scope__behavioral_control_reading, conformist_majority, beneficiary,
    organized, biographical, mobile, local).

% Residents cited for visible departures from the covenant: unpainted fences, alternative landscaping, work vehicles, visible equipment, or lifestyle patterns the board deems inconsistent with the neighborhood. They receive violation letters, fines, and liens, and their appeals go to the same board that cited them. Exit means conforming, paying, or selling; selling is possible but costly and often requires curing the violation first.
narrative_ontology:constraint_stakeholder(hoa_covenant_scope__behavioral_control_reading, nonconformist_residents, payer,
    powerless, biographical, constrained, local).

% Residents whose aesthetic practices are culturally marginal rather than plainly rule-breaking: vernacular landscaping, religious or ethnic displays, multigenerational use of yards, and nonstandard home-based practices. They are exposed to subjective review because no written standard explains why their practice is a violation while a neighboring practice is not. They bear the cost of proving their expression is reasonable within a standard they did not write.
narrative_ontology:constraint_stakeholder(hoa_covenant_scope__behavioral_control_reading, marginal_aesthetic_residents, payer,
    powerless, biographical, constrained, local).

% People looking to buy in the region. They receive the covenant as a take-it-or-leave-it condition of purchase and are bound by rules whose enforcement style they cannot observe before closing. In many submarkets non-HOA housing is scarce, so their choice is between accepting the covenant and leaving the region. They have no vote in the association until after purchase.
narrative_ontology:constraint_stakeholder(hoa_covenant_scope__behavioral_control_reading, prospective_homebuyers, excluded,
    moderate, biographical, constrained, regional).

% Legal and advocacy organizations that contest the covenant's reach over yard signs, flags, religious displays, and lifestyle restrictions. They are not in the association's governance conversation; they act through litigation, state legislation, and public testimony. Their interventions can change the scope of enforcement without changing the covenant text.
narrative_ontology:constraint_stakeholder(hoa_covenant_scope__behavioral_control_reading, civil_liberties_advocates, excluded,
    organized, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(hoa_covenant_scope__behavioral_control_reading, conformist_majority).
narrative_ontology:fixing_cost_class(hoa_covenant_scope__behavioral_control_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains shared expectations about exterior appearance, common-area upkeep, parking, and neighbor behavior so residents can predict what their surroundings will look like and can settle disputes without ad hoc confrontation. It also operates a pooled assessment mechanism for common areas.
% TRANSFER_FUNCTION: Moves aesthetic freedom, lifestyle latitude, and compliance labor from nonconformist and culturally marginal residents to the association, and moves the resulting amenity and value expectation to the conformist majority; fines and assessments move money from cited owners into the association budget administered by the board.
% ABSENT_VOICES: Residents who want to display signs, flags, or nonstandard landscaping; renters who are bound by the rules but cannot vote; prospective buyers who must accept the covenant before they can observe its enforcement; and civil-liberties advocates who would challenge the reach of aesthetic and speech restrictions. They are absent because the covenant is accepted at closing, amendment requires a supermajority, and the board controls the hearing process.
% DISAPPEARANCE_RATIONALE: If the covenant and its enforcement vanished overnight, the board, committees, management contracts, and assessment machinery would lose their function; residents who bought for uniformity would face unpriced aesthetic change; and the value expectations tied to the covenant would be repriced. Shared maintenance would still need some coordination, but the specific conformity regime and its beneficiaries would reorganize.
% FOUNDING_PROBLEM: Subdivisions built by a single developer needed a mechanism to maintain common areas and preserve the residential character promised to buyers after the developer exited. The covenant was the instrument for binding successors to those expectations.
% FOUNDING_PROBLEM_CORROBORATION: The board and conformist majority attest that maintenance and resale stability remain live concerns. Outside that beneficiary set, state legislators and civil-liberties advocates attest that enforcement scope has outgrown the founding problem, and cited residents attest that the covenant now regulates lifestyle and expression rather than shared infrastructure. Independent property-value research is mixed about how much of any premium comes from enforcement rather than location and market conditions.
narrative_ontology:disappearance_verdict(hoa_covenant_scope__behavioral_control_reading, world_rearranges).
narrative_ontology:founding_problem_status(hoa_covenant_scope__behavioral_control_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(hoa_covenant_scope__behavioral_control_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(hoa_covenant_scope__behavioral_control_reading, 'none', 1).
narrative_ontology:epsilon_provenance(hoa_covenant_scope__behavioral_control_reading, 0.43, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(hoa_covenant_scope__behavioral_control_reading_tests).
:- end_tests(hoa_covenant_scope__behavioral_control_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The claimed type is snare and the metrics are authored independently of that claim. Extractiveness 0.43 reflects moderate but real extraction through fines, compliance labor, restricted expression, and sale friction. Suppression 0.62 reflects the association's coercive instruments: fines, liens, foreclosure authority, and control of the hearing process. Theater ratio 0.35 reflects that maintenance functions are real but a growing share of enforcement activity is aesthetic review and selective citation. Accessibility collapse 0.45 reflects that alternatives remain: conform, appeal, sell, litigate, or seek legislative relief. Resistance 0.42 reflects pushback from cited owners, advocacy groups, and some legislatures. The measurement series runs on one shared grid [0, 5, 10, 15, 20, 25, 30] so every metric is authored at every time point; extraction and suppression rise as enforcement scope expands from architectural upkeep to behavior and speech.
 *
 * PERSPECTIVAL GAP:
 *   From the board and conformist-majority seat the covenant is a value-preserving coordination institution: rules are uniform, accepted at purchase, and democratically administered. From the cited-resident seat the same rules are an unappealable extraction: the standard is subjective, the hearing is controlled by the enforcer, and the cost of exit is a forced sale or a costly cure. The engine computes per-seat classifications from the structural data; this story does not adjudicate the gap.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries (conformist majority, board-aligned homeowners) receive the amenity and value expectation and face low compliance cost, so they sit near the beneficiary end. Victims (nonconformist residents, marginal aesthetic residents) bear fines, liens, compliance labor, and constrained exit, so they sit near the target end. The board administers the regime with discretionary power and is not on either list; its directionality is left to the engine's structural derivation.
 *
 * MANDATROPHY ANALYSIS:
 *   The covenant's founding mandate was to maintain common areas and preserve the developer's promised residential character. The behavioral-control reading identifies a mandate that may have outlived its infrastructure function: enforcement now covers signs, flags, lifestyle, and subjective aesthetics, which are not common-area maintenance. Whether the mandate is dead or still live is contested and carried in the R5 fields; the story does not resolve it by metric tuning. Classification as snare rather than rope rests on asymmetric extraction under an actively enforced subjective standard, not on the mere existence of coordination.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_underdetermination,
    'Which reading of the covenant-scope kernel correctly describes the constraint: behavioral control, coordination, or extraction?',
    'Comparative analysis of enforcement records, budget allocation, board behavior, and independent property-value studies across associations. The sibling readings are separate constraints with their own metrics, so resolution requires comparing their computed classifications rather than re-reading one story.',
    'Adopting a sibling reading would change the beneficiary set, the victim set, the extractiveness, and the classification. This story authors the behavioral-control reading only.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_underdetermination, conceptual, 'Kernel-level underdetermination among the covenant''s declared readings.').

omega_variable(
    property_value_premium_evidence,
    'Does covenant enforcement actually produce the property-value premium that justifies its scope?',
    'Hedonic pricing studies comparing HOA and non-HOA properties with controls for location, school quality, and housing stock; natural experiments from associations that dissolved or reduced enforcement.',
    'If the premium is small or driven by selection rather than enforcement, the behavioral-control justification loses its instrumental warrant and the extraction is harder to distinguish from pure aesthetic preference. If the premium is large, part of the extraction is a priced benefit that buyers accept.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(property_value_premium_evidence, empirical, 'Whether enforcement delivers the value it claims to protect.').

omega_variable(
    aesthetic_subjectivity_boundary,
    'Where does objective maintenance review end and subjective aesthetic judgment begin?',
    'Blind coding of violation notices against written standards; comparison of citation rates for comparable conditions across residents; review of variance decisions.',
    'If most citations track written, objective standards, the constraint is closer to coordination. If citations concentrate on culturally marginal practices and discretionary judgments, the suppression component is higher than the formal rule text suggests.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(aesthetic_subjectivity_boundary, empirical, 'The boundary between maintenance standards and aesthetic discretion.').

omega_variable(
    expressive_speech_scope,
    'Are restrictions on yard signs, flags, and displays a legitimate covenant interest or an illegitimate suppression of expression?',
    'Legal analysis under state and federal speech doctrines and HOA statutes; comparison of associations with narrow versus broad display rules.',
    'If displays are outside legitimate covenant scope, the suppression metric is understated and the victim set should include all residents whose expression is chilled, not only those cited. If displays are legitimately regulable, part of the measured suppression is the price of a voluntary private agreement.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(expressive_speech_scope, preference, 'Whether expressive displays fall within legitimate covenant scope.').

omega_variable(
    majority_support_level,
    'Does a majority of owners actually support expansive enforcement, or does a minority use the board to impose its preferences?',
    'Board election turnout and results, surveys of owner preferences, and analysis of who initiates citations.',
    'If support is a vocal minority rather than a majority, the beneficiary structure shifts from conformist_majority to board_aligned_homeowners and the constraint looks more like factional capture than a majoritarian norm.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(majority_support_level, empirical, 'Whether enforcement reflects majority preference or a minority faction.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(hoa_covenant_scope__behavioral_control_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(hoa__tr_t0, hoa_covenant_scope__behavioral_control_reading, theater_ratio, 0, 0.16).
narrative_ontology:measurement(hoa__tr_t5, hoa_covenant_scope__behavioral_control_reading, theater_ratio, 5, 0.19).
narrative_ontology:measurement(hoa__tr_t10, hoa_covenant_scope__behavioral_control_reading, theater_ratio, 10, 0.22).
narrative_ontology:measurement(hoa__tr_t15, hoa_covenant_scope__behavioral_control_reading, theater_ratio, 15, 0.26).
narrative_ontology:measurement(hoa__tr_t20, hoa_covenant_scope__behavioral_control_reading, theater_ratio, 20, 0.29).
narrative_ontology:measurement(hoa__tr_t25, hoa_covenant_scope__behavioral_control_reading, theater_ratio, 25, 0.32).
narrative_ontology:measurement(hoa__tr_t30, hoa_covenant_scope__behavioral_control_reading, theater_ratio, 30, 0.35).

% Extraction over time
narrative_ontology:measurement(hoa__be_t0, hoa_covenant_scope__behavioral_control_reading, base_extractiveness, 0, 0.29).
narrative_ontology:measurement(hoa__be_t5, hoa_covenant_scope__behavioral_control_reading, base_extractiveness, 5, 0.32).
narrative_ontology:measurement(hoa__be_t10, hoa_covenant_scope__behavioral_control_reading, base_extractiveness, 10, 0.35).
narrative_ontology:measurement(hoa__be_t15, hoa_covenant_scope__behavioral_control_reading, base_extractiveness, 15, 0.38).
narrative_ontology:measurement(hoa__be_t20, hoa_covenant_scope__behavioral_control_reading, base_extractiveness, 20, 0.4).
narrative_ontology:measurement(hoa__be_t25, hoa_covenant_scope__behavioral_control_reading, base_extractiveness, 25, 0.42).
narrative_ontology:measurement(hoa__be_t30, hoa_covenant_scope__behavioral_control_reading, base_extractiveness, 30, 0.43).

% Suppression requirement over time
narrative_ontology:measurement(hoa__su_t0, hoa_covenant_scope__behavioral_control_reading, suppression_requirement, 0, 0.44).
narrative_ontology:measurement(hoa__su_t5, hoa_covenant_scope__behavioral_control_reading, suppression_requirement, 5, 0.48).
narrative_ontology:measurement(hoa__su_t10, hoa_covenant_scope__behavioral_control_reading, suppression_requirement, 10, 0.51).
narrative_ontology:measurement(hoa__su_t15, hoa_covenant_scope__behavioral_control_reading, suppression_requirement, 15, 0.55).
narrative_ontology:measurement(hoa__su_t20, hoa_covenant_scope__behavioral_control_reading, suppression_requirement, 20, 0.58).
narrative_ontology:measurement(hoa__su_t25, hoa_covenant_scope__behavioral_control_reading, suppression_requirement, 25, 0.6).
narrative_ontology:measurement(hoa__su_t30, hoa_covenant_scope__behavioral_control_reading, suppression_requirement, 30, 0.62).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(hoa_covenant_scope__behavioral_control_reading, identity_coordination).
narrative_ontology:affects_constraint(hoa_covenant_scope__behavioral_control_reading, hoa_covenant_scope__coordination_reading).
narrative_ontology:affects_constraint(hoa_covenant_scope__behavioral_control_reading, hoa_covenant_scope__extraction_reading).

% DUAL FORMULATION NOTE:
% The hoa_covenant_scope kernel is decomposed into separate constraint stories per the epsilon-invariance principle: each reading carries its own extractiveness, beneficiary and victim structure, and classification. This story is the behavioral_control_reading.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
