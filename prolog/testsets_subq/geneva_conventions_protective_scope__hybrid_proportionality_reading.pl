% ============================================================================
% CONSTRAINT STORY: geneva_conventions_protective_scope__hybrid_proportionality_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_geneva_conventions_protective_scope__hybrid_proportionality_reading, []).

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
 *   constraint_id: geneva_conventions_protective_scope__hybrid_proportionality_reading
 *   human_readable: Geneva Protective Scope Graded by Conflict Classification, Applied Through Proportionality
 *   domain: international_humanitarian_law/legal_theory/armed_conflict
 *
 * SUMMARY:
 *   The Geneva protective-scope kernel is the standing commitment that legal
 *   protection in armed conflict attaches to persons by category, and that
 *   the categories are keyed to the type of conflict. This story is the
 *   hybrid proportionality reading of that kernel: protection scales with
 *   classification (Additional Protocol I in international armed conflict;
 *   Additional Protocol II and Common Article 3 in non-international armed
 *   conflict), and within each tier the operative test for a concrete act is
 *   proportionality. The reading is 'hybrid' because it refuses to choose
 *   between the protective-hierarchy account and the balancing account: the
 *   hierarchy fixes the baseline of rules, and balancing determines what the
 *   baseline means in application. The claim/metric gap is deliberate. The
 *   constraint is CLAIMED as tangled rope -- it coordinates a real problem
 *   (determinate obligations, reciprocal restraint, a humane floor) while
 *   extracting through the same structure (the classification that decides
 *   who is protected is made by the party that benefits from the thinner
 *   tier, and the military-advantage term is supplied by that party's own
 *   commanders). The authored metrics describe substantially extractive,
 *   actively enforced operation with a thickening performative layer; the
 *   engine computes per-seat types from the structural data and the
 *   divergence between claim and metric is the measurement, not an error to
 *   reconcile.
 *
 * KEY AGENTS:
 *   - militarily_superior_state_parties: Primary beneficiary and classification authority (powerful/arbitrage) -- controls the characterization and supplies the military-advantage estimate
 *   - military_commanders: Operational applier of the proportionality test (organized/constrained) -- their judgment supplies the standard's operative content
 *   - non_state_armed_groups_members: Target of the classification gate (powerless/trapped) -- bear the thinnest protection and no status
 *   - civilians_in_non_international_conflicts: Target of the thinner proportionality regime (powerless/constrained) -- bear the incidental-harm estimate
 *   - detainees_without_status_clarity: Target of the status gap (powerless/trapped) -- detention regime determined by the classification
 *   - icrc_interpretive_authority: Interpretive agenda setter without coercive power (institutional/analytical)
 *   - human_rights_monitoring_bodies: Excluded from classification and proportionality review (organized/constrained)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(geneva_conventions_protective_scope__hybrid_proportionality_reading, 0.62).
domain_priors:suppression_score(geneva_conventions_protective_scope__hybrid_proportionality_reading, 0.66).
domain_priors:theater_ratio(geneva_conventions_protective_scope__hybrid_proportionality_reading, 0.44).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(geneva_conventions_protective_scope__hybrid_proportionality_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(geneva_conventions_protective_scope__hybrid_proportionality_reading, suppression_requirement, 0.66).
narrative_ontology:constraint_metric(geneva_conventions_protective_scope__hybrid_proportionality_reading, theater_ratio, 0.44).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(geneva_conventions_protective_scope__hybrid_proportionality_reading, accessibility_collapse, 0.52).
narrative_ontology:constraint_metric(geneva_conventions_protective_scope__hybrid_proportionality_reading, resistance, 0.48).

% --- Constraint claim ---
narrative_ontology:constraint_claim(geneva_conventions_protective_scope__hybrid_proportionality_reading, tangled_rope).
narrative_ontology:human_readable(geneva_conventions_protective_scope__hybrid_proportionality_reading, "Geneva Protective Scope Graded by Conflict Classification, Applied Through Proportionality").
narrative_ontology:topic_domain(geneva_conventions_protective_scope__hybrid_proportionality_reading, "international_humanitarian_law/legal_theory/armed_conflict").

domain_priors:requires_active_enforcement(geneva_conventions_protective_scope__hybrid_proportionality_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(geneva_conventions_protective_scope__hybrid_proportionality_reading, '88ecd10a-97fa-4c49-bf87-411a4f290bef').
narrative_ontology:cs_kernel_codification('88ecd10a-97fa-4c49-bf87-411a4f290bef', fixed_text).
narrative_ontology:cs_authority_grounding('88ecd10a-97fa-4c49-bf87-411a4f290bef', practice).
narrative_ontology:cs_interpretation_layer_present('88ecd10a-97fa-4c49-bf87-411a4f290bef').
narrative_ontology:cs_reading_relation('88ecd10a-97fa-4c49-bf87-411a4f290bef', geneva_conventions_protective_scope__state_centric_reading, coexists_with).
narrative_ontology:cs_reading_relation('88ecd10a-97fa-4c49-bf87-411a4f290bef', geneva_conventions_protective_scope__universal_rights_reading, influences).
narrative_ontology:cs_axiom('88ecd10a-97fa-4c49-bf87-411a4f290bef', foundational, differentiated_protective_regime_follows_conflict_classification).
narrative_ontology:cs_axiom_status(differentiated_protective_regime_follows_conflict_classification, holdable).
narrative_ontology:cs_axiom_grounding('88ecd10a-97fa-4c49-bf87-411a4f290bef', differentiated_protective_regime_follows_conflict_classification, conventional).
narrative_ontology:cs_axiom('88ecd10a-97fa-4c49-bf87-411a4f290bef', foundational, proportionality_balances_military_advantage_against_protected_harm).
narrative_ontology:cs_axiom_status(proportionality_balances_military_advantage_against_protected_harm, holdable).
narrative_ontology:cs_axiom_grounding('88ecd10a-97fa-4c49-bf87-411a4f290bef', proportionality_balances_military_advantage_against_protected_harm, instrumental).
narrative_ontology:cs_axiom('88ecd10a-97fa-4c49-bf87-411a4f290bef', secondary, non_international_conflict_outside_international_law).
narrative_ontology:cs_axiom_status(non_international_conflict_outside_international_law, overridden).
narrative_ontology:cs_axiom_grounding('88ecd10a-97fa-4c49-bf87-411a4f290bef', non_international_conflict_outside_international_law, conventional).
narrative_ontology:cs_reference_frame('88ecd10a-97fa-4c49-bf87-411a4f290bef', graded_protection_by_conflict_classification).
narrative_ontology:cs_drift_state('88ecd10a-97fa-4c49-bf87-411a4f290bef', contemporary_asymmetric_conflict, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('88ecd10a-97fa-4c49-bf87-411a4f290bef', '').
narrative_ontology:cs_kernel_id(geneva_conventions_protective_scope__hybrid_proportionality_reading, geneva_conventions_protective_scope).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(geneva_conventions_protective_scope__hybrid_proportionality_reading, militarily_superior_state_parties).
narrative_ontology:constraint_victim(geneva_conventions_protective_scope__hybrid_proportionality_reading, non_state_armed_groups_members).
narrative_ontology:constraint_victim(geneva_conventions_protective_scope__hybrid_proportionality_reading, civilians_in_non_international_conflicts).
narrative_ontology:constraint_victim(geneva_conventions_protective_scope__hybrid_proportionality_reading, detainees_without_status_clarity).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Classifies each armed engagement as international or non-international, staffs the legal offices that draft the proportionality estimate, and supplies the military-advantage half of the balancing test through its own command assessment. It can avail itself of prisoner-of-war machinery when reciprocity serves it and of the thinner non-international regime when detention without prisoner-of-war status serves it. Exit is not physical: it is interpretive, exercised by selecting the characterization that fits.
narrative_ontology:constraint_stakeholder(geneva_conventions_protective_scope__hybrid_proportionality_reading, militarily_superior_state_parties, agenda_setter,
    powerful, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(geneva_conventions_protective_scope__hybrid_proportionality_reading, militarily_superior_state_parties, beneficiary).

% Makes the concrete proportionality determination before each operation: estimates the anticipated incidental harm to civilians, weighs it against the anticipated military advantage, and is later reviewed by tribunals that grant wide deference to estimates made in the field. Bears professional and criminal exposure if the estimate is judged unreasonable, while also being the person whose judgment supplies the standard's operative content.
narrative_ontology:constraint_stakeholder(geneva_conventions_protective_scope__hybrid_proportionality_reading, military_commanders, agenda_setter,
    organized, immediate, constrained, regional).

% Receive at most the Common Article 3 floor: no combatant privilege, no prisoner-of-war status, detention governed by whatever domestic framework the detaining state asserts, and liability to prosecution for mere participation. Their protected status is the residual of a classification made by the party they fight, and no one speaking from their seat sits at the classification table.
narrative_ontology:constraint_stakeholder(geneva_conventions_protective_scope__hybrid_proportionality_reading, non_state_armed_groups_members, payer,
    powerless, immediate, trapped, regional).

% Bear the incidental-harm side of the proportionality calculus under Additional Protocol II rather than Protocol I: fewer express presumptions, no equivalent textual precautionary requirements, and a harm estimate produced by one of the warring parties. Flight may remove them from one front but exposes them to displacement, siege, and loss of documentation.
narrative_ontology:constraint_stakeholder(geneva_conventions_protective_scope__hybrid_proportionality_reading, civilians_in_non_international_conflicts, payer,
    powerless, immediate, constrained, regional).

% Held in a category the treaties do not name: not prisoners of war, not clearly protected civilians, not ordinary criminal convicts with procedural rights. Whether the article 5 presumption of prisoner-of-war status applies depends on how the conflict they were captured in was classified, and that classification is asserted by the capturing power and rarely adjudicated during the detention itself.
narrative_ontology:constraint_stakeholder(geneva_conventions_protective_scope__hybrid_proportionality_reading, detainees_without_status_clarity, payer,
    powerless, biographical, trapped, local).

% Reads and publishes the operative meaning of the classification thresholds and of the proportionality standard, conducts confidential detention visits, and articulates the protection gap in its commentaries and compliance process. It holds no coercive power: its determinations become operative only when states and tribunals adopt them, and states frequently do not.
narrative_ontology:constraint_stakeholder(geneva_conventions_protective_scope__hybrid_proportionality_reading, icrc_interpretive_authority, agenda_setter,
    institutional, generational, analytical, global).

% Document the consequences of the classification gate and argue that human rights law supplies a floor independent of conflict type, but hold no standing to determine an IHL classification or to sit in the proportionality review. Their findings enter the record after the harm has occurred, and the states they address treat the classification as a matter outside third-party review.
narrative_ontology:constraint_stakeholder(geneva_conventions_protective_scope__hybrid_proportionality_reading, human_rights_monitoring_bodies, excluded,
    organized, generational, constrained, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(geneva_conventions_protective_scope__hybrid_proportionality_reading, militarily_superior_state_parties).
narrative_ontology:fixing_cost_class(geneva_conventions_protective_scope__hybrid_proportionality_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Distributes legal protection across armed conflict by category so that parties know in advance what is required of them: reciprocal prisoner-of-war exchange in interstate war, a minimum humane floor where no reciprocity structure exists, and a shared proportionality test for weighing military advantage against civilian harm. The classification is what makes the obligations determinate enough to be taught, obeyed, and judged.
% TRANSFER_FUNCTION: Moves legal protection, detention status, and criminal exposure from the weaker party to the stronger: the party that controls the classification also controls which body of protections applies to its opponent's fighters and to the civilians in the zone, and the party whose command assessment supplies the military-advantage term also controls the range within which the proportionality balance can come out permissive.
% ABSENT_VOICES: The people whose protection is fixed by the classification rather than argued for: non-state armed group members, detainees held without a status determination, and civilians in non-international conflicts. They have no seat at the classification table; human rights monitoring bodies speak for them but are excluded from IHL classification and proportionality review, and the ICRC speaks without power to compel.
% DISAPPEARANCE_RATIONALE: If the protective-scope regime vanished overnight, prisoner-of-war status, military detention law, the prohibition on targeting civilians, commander liability, and the whole professional apparatus of IHL would lose their organizing categories. Detaining states would immediately assert unconstrained discretion, and the legal status of millions of people held in armed conflict would have to be re-founded from domestic law alone.
% FOUNDING_PROBLEM: Industrial interstate warfare produced unlimited violence: no distinction between soldier and civilian, no limit on the treatment of captives, no restraint on reprisal. The Geneva regime was built to impose reciprocal legal limits by making protection depend on a person's legal category, and later to extend a minimum floor to conflicts inside states where no reciprocity could be expected.
% FOUNDING_PROBLEM_CORROBORATION: The ICRC and the state parties attest that the problem remains live, citing contemporary detention gaps and compliance failures in non-international conflict. Human rights monitoring bodies, humanitarian lawyers working from the victims' seats, and non-state armed group representatives attest that the classification-gated architecture now reproduces the harm it was built to limit by making protection depend on a categorization chosen by the stronger party. No beneficiary-independent consensus exists; the state parties themselves corroborate the gap by consistently selecting the characterization that minimizes their obligations.
narrative_ontology:disappearance_verdict(geneva_conventions_protective_scope__hybrid_proportionality_reading, world_rearranges).
narrative_ontology:founding_problem_status(geneva_conventions_protective_scope__hybrid_proportionality_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(geneva_conventions_protective_scope__hybrid_proportionality_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(geneva_conventions_protective_scope__hybrid_proportionality_reading, 'none', 1).
narrative_ontology:epsilon_provenance(geneva_conventions_protective_scope__hybrid_proportionality_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(geneva_conventions_protective_scope__hybrid_proportionality_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(geneva_conventions_protective_scope__hybrid_proportionality_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(geneva_conventions_protective_scope__hybrid_proportionality_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metric rationale, authored independently of the claimed type. Extractiveness (0.62 at interval end) is substantial rather than maximal because the regime genuinely delivers protection: prisoner-of-war machinery, the civilian-immunity principle, and the proportionality test constrain real conduct. It is not low because the classification gate routes enormous protection-value to the party making the classification, and because the proportionality balance is administered in the first instance by the party it constrains. Suppression (0.66) exceeds extraction because persistence runs through coercion, not preference: detention, prosecution for participation, and targeting are the mechanisms that hold the arrangement in place. Theater ratio (0.44) is moderate and rising: the legal process is not a sham -- tribunals do adjudicate, the ICRC does visit detainees -- but an increasing share of the activity defends characterizations rather than persons. Accessibility collapse (0.52) is middling because alternatives survive: domestic law, human rights law, diplomatic protection, and refusal all remain partially available to some seats. Resistance (0.48) is real but dispersed among excluded bodies rather than mounted by any party with standing. The measurement series (T=0 to T=76, roughly the adoption of the 1949 Conventions through the contemporary period) run on a single shared six-point grid so every metric is authored at every examined point; all three rise monotonically, tracking the shift of armed conflict toward the non-international form for which the protective tiers are thinnest, and the hardening of the classification machinery as the stakes of classification rose.
 *
 * PERSPECTIVAL GAP:
 *   The seats should compute differently and the structural data explains why. From the state party's position the arrangement is coordination it built and maintains: classification makes obligations determinate, proportionality prevents needless harm, and the alternative is unlimited violence. From the non-state fighter's or the statusless detainee's position the same structure is enforced extraction: the rules that protect are keyed to a category their adversary assigns, and the balancing that decides whether their capture or their neighborhood is lawful is performed by that adversary's officers with wide subsequent deference. From the civilian's position it is mixed: the proportionality test is a genuine shield that would not exist without the regime, and it is also a permission structure whose permissive term is estimated by the party doing the harm. The engine computes this divergence from the declared roles, exits, and beneficiary/victim structure -- the authored claim does not adjudicate it.
 *
 * DIRECTIONALITY LOGIC:
 *   militarily_superior_state_parties sits near the full-beneficiary end: it makes the classification, shapes the proportionality standard through its manuals, and captures the protection differential. The three payer seats sit near the full-target end: non-state armed group members and detainees without status clarity are trapped and receive the residual of a categorization made by their adversary; civilians in non-international conflicts are constrained rather than trapped, since flight is possible but transfers exposure rather than removing it. military_commanders and the ICRC occupy the middle: commanders administer the standard and are also bound by it (symmetric: they bear discipline and criminal exposure for the estimate they make), and the ICRC accrues interpretive authority while bearing political cost and holding no enforcement power. Human rights monitoring bodies are excluded from the operative seats entirely -- they neither collect nor are directly governed, but their findings are not admitted where the classification is made.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification architecture was built for interstate war: its most protective tier, reciprocal prisoner-of-war exchange, and the combatant/civilian distinction all presume two responsible-command state parties. Contemporary armed conflict is predominantly non-international, so the arrangement increasingly operates outside the conditions that justified its design. This does not resolve cleanly into mandatrophy: the minimum floor does real work even in the conflicts it was extended to second, which is why the mandate is not declared dead. But the extraction concentrates exactly where the mandate has thinned -- the classification power lets the stronger party occupy the tier that serves it, and the proportionality calculus converts a protective standard into a deference regime. The classification that decides whether the mandate applies is made by the party whose obligations the decision determines; that is the structural reason the arrangement persists in a form whose protective function is unevenly distributed rather than resolved.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This is one reading of the Geneva protective-scope kernel: is the determinant of protection genuinely conflict classification plus proportionality, or does the classification merely ratify the stronger party''s preferred characterization?',
    'Compare classification outcomes across symmetric conflicts: where two parties assert different characterizations of the same hostilities, test whether any neutral body can resolve the difference or whether the asserting party''s characterization governs.',
    'If classification is effectively unilateral, this reading''s protection is derivative of power and the constraint sits nearer snare than tangled rope. If neutral adjudication operates, the coordination component is substantial.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Where the kernel''s protection determinant actually sits in this reading.').

omega_variable(
    proportionality_deference,
    'How much deference does the commander''s military-advantage estimate receive in review, and does that deference absorb the protection the proportionality test promises?',
    'Code post-hoc tribunal and investigative reviews of proportionality determinations for outcome and deference language, and compare ex ante command estimates against independently reconstructed harm.',
    'High deference would make the proportionality term self-administered by the party it constrains, raising effective extraction substantially; low deference would support the coordination reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(proportionality_deference, empirical, 'Whether proportionality review is independent or self-administered.').

omega_variable(
    victim_set_variation_by_classification,
    'Does the victim set vary because the treaty rules genuinely differ between international and non-international conflict, or because the classification is selected to produce the thinner victim-protecting regime?',
    'Compare detainee outcomes and civilian harm rates in conflicts whose characterization was contested against those whose characterization was uncontested, holding the intensity of hostilities roughly constant.',
    'If outcomes track the characterization rather than the hostilities, the extraction is in the classification power rather than in the rules, and the extraction term should be attributed to the classifying seat.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(victim_set_variation_by_classification, empirical, 'Whether the classification drives the victim set or merely labels it.').

omega_variable(
    sibling_reading_structural_delta,
    'What would the sibling readings change structurally? The state-centric reading relocates protection to article 4 combatant status and narrows the protected set to privileged combatants; the universal rights reading removes the classification gate and expands protection to all persons affected by armed conflict.',
    'Authoring the sibling readings as separate constraints with their own metrics and comparing the computed seat classifications across the family.',
    'The three readings would produce different extractiveness values and different per-seat types from the same kernel text; that comparison is what establishes which reading''s structure is descriptively true rather than merely rhetorically available.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(sibling_reading_structural_delta, conceptual, 'Committer structure: how the sibling readings would relocate the determinant.').

omega_variable(
    mandate_survival_after_classification_shift,
    'The architecture was built for interstate war while most contemporary armed conflict is non-international: has the founding mandate outlived its function, or does the classification still do protective work?',
    'Historical comparison of protection outcomes in the conflict types for which the regime was designed against the conflict types in which it is now applied.',
    'If the mandate has atrophied while the architecture persists, the constraint trends toward piton for the seats it no longer protects; if the floor still functions, the tangled-rope reading holds.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(mandate_survival_after_classification_shift, conceptual, 'Whether the classification architecture has outlived its protective function.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(geneva_conventions_protective_scope__hybrid_proportionality_reading, 0, 76).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(geneva_protective_scope_hybrid_tr_t0, geneva_conventions_protective_scope__hybrid_proportionality_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement(geneva_protective_scope_hybrid_tr_t15, geneva_conventions_protective_scope__hybrid_proportionality_reading, theater_ratio, 15, 0.24).
narrative_ontology:measurement(geneva_protective_scope_hybrid_tr_t30, geneva_conventions_protective_scope__hybrid_proportionality_reading, theater_ratio, 30, 0.3).
narrative_ontology:measurement(geneva_protective_scope_hybrid_tr_t45, geneva_conventions_protective_scope__hybrid_proportionality_reading, theater_ratio, 45, 0.35).
narrative_ontology:measurement(geneva_protective_scope_hybrid_tr_t60, geneva_conventions_protective_scope__hybrid_proportionality_reading, theater_ratio, 60, 0.4).
narrative_ontology:measurement(geneva_protective_scope_hybrid_tr_t76, geneva_conventions_protective_scope__hybrid_proportionality_reading, theater_ratio, 76, 0.44).

% Extraction over time
narrative_ontology:measurement(geneva_protective_scope_hybrid_be_t0, geneva_conventions_protective_scope__hybrid_proportionality_reading, base_extractiveness, 0, 0.38).
narrative_ontology:measurement(geneva_protective_scope_hybrid_be_t15, geneva_conventions_protective_scope__hybrid_proportionality_reading, base_extractiveness, 15, 0.44).
narrative_ontology:measurement(geneva_protective_scope_hybrid_be_t30, geneva_conventions_protective_scope__hybrid_proportionality_reading, base_extractiveness, 30, 0.5).
narrative_ontology:measurement(geneva_protective_scope_hybrid_be_t45, geneva_conventions_protective_scope__hybrid_proportionality_reading, base_extractiveness, 45, 0.55).
narrative_ontology:measurement(geneva_protective_scope_hybrid_be_t60, geneva_conventions_protective_scope__hybrid_proportionality_reading, base_extractiveness, 60, 0.59).
narrative_ontology:measurement(geneva_protective_scope_hybrid_be_t76, geneva_conventions_protective_scope__hybrid_proportionality_reading, base_extractiveness, 76, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(geneva_protective_scope_hybrid_su_t0, geneva_conventions_protective_scope__hybrid_proportionality_reading, suppression_requirement, 0, 0.52).
narrative_ontology:measurement(geneva_protective_scope_hybrid_su_t15, geneva_conventions_protective_scope__hybrid_proportionality_reading, suppression_requirement, 15, 0.56).
narrative_ontology:measurement(geneva_protective_scope_hybrid_su_t30, geneva_conventions_protective_scope__hybrid_proportionality_reading, suppression_requirement, 30, 0.58).
narrative_ontology:measurement(geneva_protective_scope_hybrid_su_t45, geneva_conventions_protective_scope__hybrid_proportionality_reading, suppression_requirement, 45, 0.61).
narrative_ontology:measurement(geneva_protective_scope_hybrid_su_t60, geneva_conventions_protective_scope__hybrid_proportionality_reading, suppression_requirement, 60, 0.64).
narrative_ontology:measurement(geneva_protective_scope_hybrid_su_t76, geneva_conventions_protective_scope__hybrid_proportionality_reading, suppression_requirement, 76, 0.66).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(geneva_conventions_protective_scope__hybrid_proportionality_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(geneva_conventions_protective_scope__hybrid_proportionality_reading, geneva_conventions_protective_scope__state_centric_reading).
narrative_ontology:affects_constraint(geneva_conventions_protective_scope__hybrid_proportionality_reading, geneva_conventions_protective_scope__universal_rights_reading).

% DUAL FORMULATION NOTE:
% Constraint family decomposing the Geneva protective-scope kernel into three readings. This reading locates the protection determinant in conflict classification plus proportionality; the state-centric reading relocates it to article 4 combatant status under responsible command; the universal rights reading relocates it to personhood independent of status or conflict type. Each reading carries its own extractiveness, its own victim set, and its own per-seat structure; they share the kernel text, not the constraint.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
