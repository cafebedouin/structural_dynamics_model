% ============================================================================
% CONSTRAINT STORY: separation_of_powers_text__unitary_executive_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_separation_of_powers_text__unitary_executive_reading, []).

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
 *   constraint_id: separation_of_powers_text__unitary_executive_reading
 *   human_readable: Independent Agency Removal Insulation (Unitary Executive Reading)
 *   domain: constitutional-law/administrative-law
 *
 * SUMMARY:
 *   This is one reading of the separation-of-powers kernel: the unitary
 *   executive reading of Article II. The standing arrangement under contest
 *   is the independent-agency settlement â multi-member commissions with
 *   for-cause removal protection, independent litigating authority, and
 *   adjudicative power, created by statute and upheld by Humphrey's Executor
 *   (1935) and its progeny. This reading holds that because the executive
 *   power is vested in the President alone, Congress cannot lodge executive
 *   power in officers the President cannot remove at will, so independent
 *   agencies are unconstitutional. The story is authored as one reading only:
 *   the sibling formalist and functionalist readings are separate constraints
 *   linked by network edges, not folded into this file. The referent for
 *   extractiveness is the standing arrangement assessed by this reading's
 *   lights, never the reading's preferred alternative (presidential control).
 *
 * KEY AGENTS:
 *   - - president_of_the_united_states: Primary target (institutional/constrained) â bears the arrangement's extraction
 *   - - independent_agency_commissioners: Primary beneficiary (institutional/constrained) â collect the arrangement's rents
 *   - - independent_agencies: Payer (institutional/constrained) â the FTC, NLRB, SEC, and Fed as institutions bear the arrangement's costs
 *   - - congressional_committees: Agenda setter and secondary beneficiary (organized/mobile)
 *   - - federal_courts: Agenda setter (institutional/analytical) â set the constitutional boundary
 *   - - the_electorate: Secondary target (organized/constrained) â bears the severed accountability
 *   - - organized_interest_groups: Beneficiary (organized/mobile)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(separation_of_powers_text__unitary_executive_reading, 0.72).
domain_priors:suppression_score(separation_of_powers_text__unitary_executive_reading, 0.7).
domain_priors:theater_ratio(separation_of_powers_text__unitary_executive_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(separation_of_powers_text__unitary_executive_reading, extractiveness, 0.72).
narrative_ontology:constraint_metric(separation_of_powers_text__unitary_executive_reading, suppression_requirement, 0.7).
narrative_ontology:constraint_metric(separation_of_powers_text__unitary_executive_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(separation_of_powers_text__unitary_executive_reading, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(separation_of_powers_text__unitary_executive_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(separation_of_powers_text__unitary_executive_reading, tangled_rope).
narrative_ontology:human_readable(separation_of_powers_text__unitary_executive_reading, "Independent Agency Removal Insulation (Unitary Executive Reading)").
narrative_ontology:topic_domain(separation_of_powers_text__unitary_executive_reading, "constitutional-law/administrative-law").

domain_priors:requires_active_enforcement(separation_of_powers_text__unitary_executive_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(separation_of_powers_text__unitary_executive_reading, 'df4f043e-a2cf-4ca1-907d-e4d2a872e256').
narrative_ontology:cs_kernel_codification('df4f043e-a2cf-4ca1-907d-e4d2a872e256', fixed_text).
narrative_ontology:cs_authority_grounding('df4f043e-a2cf-4ca1-907d-e4d2a872e256', lineage).
narrative_ontology:cs_interpretation_layer_present('df4f043e-a2cf-4ca1-907d-e4d2a872e256').
narrative_ontology:cs_reading_relation('df4f043e-a2cf-4ca1-907d-e4d2a872e256', separation_of_powers_text__formalist_reading, influences).
narrative_ontology:cs_reading_relation('df4f043e-a2cf-4ca1-907d-e4d2a872e256', separation_of_powers_text__functionalist_reading, forecloses).
narrative_ontology:cs_axiom('df4f043e-a2cf-4ca1-907d-e4d2a872e256', foundational, article_ii_vests_the_whole_executive_power_in_one_officer).
narrative_ontology:cs_axiom_status(article_ii_vests_the_whole_executive_power_in_one_officer, holdable).
narrative_ontology:cs_axiom_grounding('df4f043e-a2cf-4ca1-907d-e4d2a872e256', article_ii_vests_the_whole_executive_power_in_one_officer, conventional).
narrative_ontology:cs_axiom('df4f043e-a2cf-4ca1-907d-e4d2a872e256', foundational, insulated_agency_decisionmaking_breaks_electoral_accountability).
narrative_ontology:cs_axiom_status(insulated_agency_decisionmaking_breaks_electoral_accountability, holdable).
narrative_ontology:cs_axiom_grounding('df4f043e-a2cf-4ca1-907d-e4d2a872e256', insulated_agency_decisionmaking_breaks_electoral_accountability, instrumental).
narrative_ontology:cs_axiom('df4f043e-a2cf-4ca1-907d-e4d2a872e256', secondary, olc_accepted_humphreys_executor_binding).
narrative_ontology:cs_axiom_status(olc_accepted_humphreys_executor_binding, overridden).
narrative_ontology:cs_axiom_grounding('df4f043e-a2cf-4ca1-907d-e4d2a872e256', olc_accepted_humphreys_executor_binding, conventional).
narrative_ontology:cs_reference_frame('df4f043e-a2cf-4ca1-907d-e4d2a872e256', unitary_executive_framework).
narrative_ontology:cs_drift_state('df4f043e-a2cf-4ca1-907d-e4d2a872e256', contemporary_administrative_state, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('df4f043e-a2cf-4ca1-907d-e4d2a872e256', '').
narrative_ontology:cs_kernel_id(separation_of_powers_text__unitary_executive_reading, separation_of_powers_text).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(separation_of_powers_text__unitary_executive_reading, independent_agency_commissioners).
narrative_ontology:constraint_beneficiary(separation_of_powers_text__unitary_executive_reading, congressional_committees).
narrative_ontology:constraint_beneficiary(separation_of_powers_text__unitary_executive_reading, organized_interest_groups).
narrative_ontology:constraint_victim(separation_of_powers_text__unitary_executive_reading, president_of_the_united_states).
narrative_ontology:constraint_victim(separation_of_powers_text__unitary_executive_reading, the_electorate).
narrative_ontology:constraint_victim(separation_of_powers_text__unitary_executive_reading, independent_agencies).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Holds the whole executive power under the reading's own Article II premise, but in the standing arrangement can neither direct the independent commissions' policy nor remove their members for disagreement. Appoints chairs and, after recent decisions, some heads; remains politically answerable for agency decisions he cannot control. Exit would mean achieving removability or persuading Congress to restructure the agencies: a legal path exists but is narrow and slow.
narrative_ontology:constraint_stakeholder(separation_of_powers_text__unitary_executive_reading, president_of_the_united_states, payer,
    institutional, biographical, constrained, national).

% Hold staggered terms with for-cause removal protection and exercise delegated legislative, executive, and adjudicative power over whole industries. Their independence is the contested prize: insulated from the President's policy direction but not from Congress's appropriations, oversight, and jurisdiction-shaping, nor from the courts. Exit from the arrangement would mean accepting at-will status.
narrative_ontology:constraint_stakeholder(separation_of_powers_text__unitary_executive_reading, independent_agency_commissioners, beneficiary,
    institutional, biographical, constrained, national).

% The agencies as organizations (FTC, NLRB, SEC, Federal Reserve): their jurisdiction, budgets, and heads are contested by the President, the committees, and litigants. Independence has bought them insulation from the President without insulation from Congress, and their legitimacy is perpetually questioned because they belong to no branch. They bear the arrangement's costs: removal fights, riders, litigation over their adjudications, and the stigma of being called a headless fourth branch.
narrative_ontology:constraint_stakeholder(separation_of_powers_text__unitary_executive_reading, independent_agencies, payer,
    institutional, generational, constrained, national).

% Write the statutes that create and protect the agencies, set their jurisdictions and budgets, and summon their heads for oversight. They delegate broad authority while retaining leverage over its exercise and are not answerable for the agencies' day-to-day decisions. Exit is easy: they can narrow or expand the delegation at will.
narrative_ontology:constraint_stakeholder(separation_of_powers_text__unitary_executive_reading, congressional_committees, agenda_setter,
    organized, generational, mobile, national).
narrative_ontology:stakeholder_secondary_role(separation_of_powers_text__unitary_executive_reading, congressional_committees, beneficiary).

% Set the constitutional boundary: upheld removal protections in 1935, carved exceptions in 2020 and after, and now weigh whether the remaining protections survive. Their decisions determine whether the arrangement persists. They neither collect the agencies' rents nor bear them directly; they adjudicate the boundary.
narrative_ontology:constraint_stakeholder(separation_of_powers_text__unitary_executive_reading, federal_courts, agenda_setter,
    institutional, generational, analytical, national).

% Votes for the President and Congress but cannot attribute agency policy to either. Bears the costs of decisions made by officials it did not select and cannot dismiss. Exit through elections is real but blunt: the ballot does not reach the commissioners.
narrative_ontology:constraint_stakeholder(separation_of_powers_text__unitary_executive_reading, the_electorate, payer,
    organized, biographical, constrained, national).

% Participate in rulemaking, litigation, and the revolving door. Insulated agencies are more responsive to sustained organized participation than to electoral swings, so these groups collect policy influence without having to win national elections. Exit is easy: they can shift resources among agencies and forums.
narrative_ontology:constraint_stakeholder(separation_of_powers_text__unitary_executive_reading, organized_interest_groups, beneficiary,
    organized, biographical, mobile, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(separation_of_powers_text__unitary_executive_reading, independent_agency_commissioners).
narrative_ontology:fixing_cost_class(separation_of_powers_text__unitary_executive_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Solves a credible-commitment and expertise problem: monetary policy, antitrust enforcement, labor adjudication, and financial supervision are decisions whose correct horizon exceeds the electoral cycle, and multi-member commissions with staggered terms and professional staff make policy commitments that survive elections. Congress coordinates on a single delegated structure rather than re-legislating each decision.
% TRANSFER_FUNCTION: Moves policy authority over whole industries from the President and the electoral coalition to statutory commissioners, committee chairs, and organized participants in agency process; it also moves the political cost of unpopular decisions away from elected officials and onto officials nobody can dismiss.
% ABSENT_VOICES: The unorganized public, those subject to agency adjudication without counsel, and future generations affected by monetary policy never enter the appointment, comment, or litigation processes in their own voice. A dismissed commissioner has no political remedy. Organized groups speak, but diffuse interests are structurally underrepresented; the excluded seats are exactly those that would object if they could be present.
% DISAPPEARANCE_RATIONALE: If removal protections vanished overnight, monetary policy would become presidential, antitrust and labor adjudication would swing with elections, financial supervision would be reorganized under the executive, and market expectations would reprice around a new political-risk premium; the administrative state would be restructured within a decade. Arrangements depend on this constraint, so the world rearranges rather than staying the same.
% FOUNDING_PROBLEM: How to house technical administration in a state that had just repudiated patronage, and how to make credible policy commitments (monetary, financial, labor) that survive the electoral cycle.
% FOUNDING_PROBLEM_CORROBORATION: The courts and the original statutes attest the founding problem; independent macroeconomists attest that its monetary-policy core is live. No source fully outside the benefiting parties attests that the arrangement's current scope still matches the founding problem: the unitary reading's proponents attest the problem is now solved by other means and the arrangement preserves rent, while the commissioners' own account is the only full defense of the present scope.
narrative_ontology:disappearance_verdict(separation_of_powers_text__unitary_executive_reading, world_rearranges).
narrative_ontology:founding_problem_status(separation_of_powers_text__unitary_executive_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(separation_of_powers_text__unitary_executive_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(separation_of_powers_text__unitary_executive_reading, 'none', 1).
narrative_ontology:epsilon_provenance(separation_of_powers_text__unitary_executive_reading, 0.72, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(separation_of_powers_text__unitary_executive_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(separation_of_powers_text__unitary_executive_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(separation_of_powers_text__unitary_executive_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.72) is high because a large domain of executive power is exercised without presidential direction, but not maximal: the President retains appointment, chair designation, and, after recent decisions, some removal. Suppression (0.70) is the statutory for-cause protections plus precedent, the independence norm, and the appropriations and oversight machinery; the measurement series shows the machinery building to a peak and then eroding, which is why the final point sits at 0.70 rather than at its historical maximum. Theater (0.45) is moderate: independence is real but partial, since chairs are partisan, Congress dominates budgets and jurisdiction, and capture is documented. Accessibility collapse (0.60) and resistance (0.55) are mid-range because legal exits exist but are narrow and the arrangement is actively contested. The claimed type (tangled rope) is authored independently of these metrics: the arrangement genuinely coordinates credible commitment and expertise and genuinely extracts unaccountable authority under active enforcement. All three tracked metrics share one six-point grid so no metric is sampled at a point where another was not authored. No leveled coercion grid is authored; the story's coercion picture is not level-differentiated enough to justify one, so the gradient track is honestly left open.
 *
 * PERSPECTIVAL GAP:
 *   The same structure appears differently from each seat: from the commissioners' position it is a legitimate delegation of expert authority with a defensible insulation from politics; from the President's position it is a deprivation of constitutional power he is nonetheless answerable for; from the electorate's position it is an accountability gap that no ballot reaches; from Congress's position it is an instrument of leverage; from the agencies' position it is a shield that has bought them protection from the President but not from anyone else. The engine computes per-seat classifications from the structural data; the authored claim does not adjudicate among these views.
 *
 * DIRECTIONALITY LOGIC:
 *   The President is listed as a victim and has constrained exit, so the structural derivation places him near the target end (high d). The electorate is likewise a target, with only blunt electoral exit. The commissioners and organized interest groups are beneficiaries with real insulation, placing them near the beneficiary end (low d). Congress appears as both agenda setter and beneficiary: it designed the arrangement and retains leverage without bearing its political costs. The courts are analytical: they set the boundary without collecting or paying. The agencies are the genuinely dual case: they hold real independence benefits while bearing removal fights, riders, jurisdiction stripping, and a permanent legitimacy deficit, and they are listed as payers because the costs are the ones that have demonstrably landed on the institutions.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether this is coordination wearing the clothes of extraction or extraction wearing the clothes of coordination. Calling it pure coordination would ignore the severed accountability and documented capture; calling it pure extraction would ignore the credible-commitment function that monetary policy in particular demonstrates. Tangled rope records both and requires active enforcement, which is exactly what the removal-protection doctrine is. The mandate question is split rather than resolved: the founding problem is plausibly live for central banking and plausibly dead for adjudicative functions that were insulated for patronage reasons that no longer exist, which is why the founding-problem status is authored as contested rather than as live or dead.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location_unitary_executive,
    'Where is the disagreement with the formalist and functionalist readings of the separation-of-powers kernel actually located?',
    'Compare the three readings'' structural outputs on the same kernel: the formalist reading locates the violation in Congress''s delegation of legislative power, the functionalist reading denies that overlapping authority is a violation at all, and this reading locates it in Article II''s vesting and removal structure.',
    'If the readings differ only in remedy while sharing the same analysis of the standing arrangement, they are one constraint with three remedies; if they locate the contest in different structural elements (delegation vs. removal vs. accommodation), they are structurally distinct constraints and the family decomposition is correct.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location_unitary_executive, conceptual, 'Kernel structure: this is the unitary executive reading; the disagreement with siblings sits in the Article II vesting/removal structure rather than in the delegation doctrine.').

omega_variable(
    central_bank_independence_causal_benefit,
    'Does insulating monetary policy from presidential removal actually produce better inflation outcomes, or is the independence story a legitimating cover for institutional rent?',
    'Compare inflation and output across periods and countries with varying degrees of political control over monetary policy (the 1970s versus the post-1980s Fed; cross-country central bank independence indices), controlling for shocks.',
    'If independence has a causal stabilization benefit, the coordination function is real and the arrangement is at least a tangled rope on this reading''s own account; if not, the coordination story is cover and the classification moves toward snare.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(central_bank_independence_causal_benefit, empirical, 'Whether the credible-commitment function of independence is causal or is a cover story.').

omega_variable(
    independent_agencies_victim_or_beneficiary,
    'Are the independent agencies themselves payers of the arrangement or its primary beneficiaries?',
    'Trace who captures the returns: commissioners'' post-tenure careers, congressional oversight influence, and interest-group participation versus the agencies'' demonstrated losses (budget riders, removal fights, jurisdiction stripping, litigation over their adjudications).',
    'If the agencies are beneficiaries, the victim set shrinks to the President and the electorate and the arrangement reads closer to a snare on the reading''s own account; if they are payers, the tangled structure holds and the expected structural delta (agencies in the victim set) is corroborated.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(independent_agencies_victim_or_beneficiary, conceptual, 'Structural ambiguity over whether the agencies bear the arrangement''s costs or collect its rents.').

omega_variable(
    textual_compulsion_of_unitary_principle,
    'Does Article II''s vesting clause compel unitariness, or is it compatible with Congress''s power to structure offices with removal limits?',
    'Historical practice from the First Congress forward (the 1789 multi-member departments, the 1830s removal debates, Myers, Humphrey''s Executor, Seila Law) and the text''s available readings (vesting as a grant of the whole executive power versus as a floor).',
    'If the text compels unitariness, this reading is a discovery of the kernel''s meaning and the constraint is mountain-shaped from its own seat; if the text is compatible with both, the reading is a contestable construction, which is how the metrics are authored.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(textual_compulsion_of_unitary_principle, conceptual, 'Whether the unitary executive reading is compelled by the text or is one construction among several.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(separation_of_powers_text__unitary_executive_reading, 0, 90).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(sepa_tr_t0, separation_of_powers_text__unitary_executive_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(sepa_tr_t18, separation_of_powers_text__unitary_executive_reading, theater_ratio, 18, 0.26).
narrative_ontology:measurement(sepa_tr_t36, separation_of_powers_text__unitary_executive_reading, theater_ratio, 36, 0.32).
narrative_ontology:measurement(sepa_tr_t54, separation_of_powers_text__unitary_executive_reading, theater_ratio, 54, 0.38).
narrative_ontology:measurement(sepa_tr_t72, separation_of_powers_text__unitary_executive_reading, theater_ratio, 72, 0.42).
narrative_ontology:measurement(sepa_tr_t90, separation_of_powers_text__unitary_executive_reading, theater_ratio, 90, 0.45).

% Extraction over time
narrative_ontology:measurement(sepa_be_t0, separation_of_powers_text__unitary_executive_reading, base_extractiveness, 0, 0.35).
narrative_ontology:measurement(sepa_be_t18, separation_of_powers_text__unitary_executive_reading, base_extractiveness, 18, 0.44).
narrative_ontology:measurement(sepa_be_t36, separation_of_powers_text__unitary_executive_reading, base_extractiveness, 36, 0.55).
narrative_ontology:measurement(sepa_be_t54, separation_of_powers_text__unitary_executive_reading, base_extractiveness, 54, 0.63).
narrative_ontology:measurement(sepa_be_t72, separation_of_powers_text__unitary_executive_reading, base_extractiveness, 72, 0.69).
narrative_ontology:measurement(sepa_be_t90, separation_of_powers_text__unitary_executive_reading, base_extractiveness, 90, 0.72).

% Suppression requirement over time
narrative_ontology:measurement(sepa_su_t0, separation_of_powers_text__unitary_executive_reading, suppression_requirement, 0, 0.62).
narrative_ontology:measurement(sepa_su_t18, separation_of_powers_text__unitary_executive_reading, suppression_requirement, 18, 0.74).
narrative_ontology:measurement(sepa_su_t36, separation_of_powers_text__unitary_executive_reading, suppression_requirement, 36, 0.82).
narrative_ontology:measurement(sepa_su_t54, separation_of_powers_text__unitary_executive_reading, suppression_requirement, 54, 0.84).
narrative_ontology:measurement(sepa_su_t72, separation_of_powers_text__unitary_executive_reading, suppression_requirement, 72, 0.8).
narrative_ontology:measurement(sepa_su_t90, separation_of_powers_text__unitary_executive_reading, suppression_requirement, 90, 0.7).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(separation_of_powers_text__unitary_executive_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(separation_of_powers_text__unitary_executive_reading, separation_of_powers_text__formalist_reading).
narrative_ontology:affects_constraint(separation_of_powers_text__unitary_executive_reading, separation_of_powers_text__functionalist_reading).

% DUAL FORMULATION NOTE:
% The separation-of-powers kernel decomposes into three readings: formalist (nondelegation, strict boundaries), functionalist (flexible overlap, intelligible principle), and unitary executive (Article II vesting and removal). They share the kernel but differ in extraction: the formalist reading's falls mainly on Congress's delegation, the functionalist's on the President's practical control, and the unitary reading's on the removal structure of independent agencies. This file is the unitary reading; the sibling files are separate constraints.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
