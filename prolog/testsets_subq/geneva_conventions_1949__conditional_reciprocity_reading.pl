% ============================================================================
% CONSTRAINT STORY: geneva_conventions_1949__conditional_reciprocity_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_geneva_conventions_1949__conditional_reciprocity_reading, []).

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
    narrative_ontology:cs_kernel_id/2,
    narrative_ontology:cs_reading_relation/3,
    narrative_ontology:cs_axiom/3,
    narrative_ontology:cs_axiom_status/2,
    narrative_ontology:cs_axiom_grounding/3,
    narrative_ontology:cs_created_at/2,
    narrative_ontology:epsilon_provenance/5,
    narrative_ontology:human_readable/2,
    narrative_ontology:topic_domain/2.

/* ==========================================================================
   1. NARRATIVE CONTEXT
   ========================================================================== */

/**
 * CONSTRAINT IDENTIFICATION
 *   constraint_id: geneva_conventions_1949__conditional_reciprocity_reading
 *   human_readable: Geneva Conventions as Conditional Reciprocal Restraint (reciprocity reading)
 *   domain: international humanitarian law / law of armed conflict / political philosophy
 *
 * SUMMARY:
 *   The Geneva Conventions of 1949 are one commitment read three ways. This
 *   story is the conditional-reciprocity reading: protection applies in full
 *   against a complying adversary and degrades proportionally against a
 *   non-complying one, with Article 4 eligibility deciding who receives
 *   prisoner-of-war status and who is held as an unlawful combatant. The
 *   reading is not cynical. Reciprocity is the enforcement engine a
 *   decentralized legal order actually has, and the prisoner-of-war regime
 *   genuinely works between states that recognize each other's armies. The
 *   extraction it licenses is real as well: the eligibility criteria were
 *   drafted for state militaries, so irregular forces fail them structurally,
 *   and the detainees those forces lose are held outside the prisoner-of-war
 *   regime while civilians nearby absorb a narrowed proportionality calculus.
 *   Per the epsilon-invariance principle this is one reading of one kernel
 *   with one stable epsilon; the other readings assign different extraction
 *   values to the same standing arrangement and are therefore separate linked
 *   constraints, not a measurement parameter on this one.
 *
 * KEY AGENTS:
 *   - detaining_powers: agenda setter (institutional/mobile) - administers Article 5 classification and holds the detainees
 *   - regular_armed_forces_states: primary beneficiary (powerful/mobile) - collects reciprocal protection for its own captured personnel
 *   - article4_eligible_prisoners_of_war: beneficiary (powerless/trapped) - receives the prisoner-of-war regime in full
 *   - detained_irregular_fighters: primary target (powerless/trapped) - held outside the prisoner-of-war regime on the strength of their group's non-compliance
 *   - civilians_in_asymmetric_conflict_zones: secondary target (powerless/trapped) - immunity narrowed by proportionality
 *   - non_article4_armed_groups: target (moderate/constrained) - the trigger condition, structurally unable to satisfy Article 4 in many theatres
 *   - icrc: analytical observer (organized/constrained) - documents without adjudicating; holds the unconditional-minimum reading
 *   - humanitarian_law_tribunals: adjudicative observer (institutional/analytical) - can declare a practice unlawful without ending it
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(geneva_conventions_1949__conditional_reciprocity_reading, 0.48).
domain_priors:suppression_score(geneva_conventions_1949__conditional_reciprocity_reading, 0.57).
domain_priors:theater_ratio(geneva_conventions_1949__conditional_reciprocity_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(geneva_conventions_1949__conditional_reciprocity_reading, extractiveness, 0.48).
narrative_ontology:constraint_metric(geneva_conventions_1949__conditional_reciprocity_reading, suppression_requirement, 0.57).
narrative_ontology:constraint_metric(geneva_conventions_1949__conditional_reciprocity_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(geneva_conventions_1949__conditional_reciprocity_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(geneva_conventions_1949__conditional_reciprocity_reading, resistance, 0.62).

% --- Constraint claim ---
narrative_ontology:constraint_claim(geneva_conventions_1949__conditional_reciprocity_reading, tangled_rope).
narrative_ontology:human_readable(geneva_conventions_1949__conditional_reciprocity_reading, "Geneva Conventions as Conditional Reciprocal Restraint (reciprocity reading)").
narrative_ontology:topic_domain(geneva_conventions_1949__conditional_reciprocity_reading, "international humanitarian law / law of armed conflict / political philosophy").

domain_priors:requires_active_enforcement(geneva_conventions_1949__conditional_reciprocity_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(geneva_conventions_1949__conditional_reciprocity_reading, '87bb1406-8d78-4d5a-b172-b5172d233b95').
narrative_ontology:cs_kernel_codification('87bb1406-8d78-4d5a-b172-b5172d233b95', fixed_text).
narrative_ontology:cs_authority_grounding('87bb1406-8d78-4d5a-b172-b5172d233b95', distributed).
narrative_ontology:cs_reading_relation('87bb1406-8d78-4d5a-b172-b5172d233b95', geneva_conventions_1949__humanitarian_ceiling_reading, coexists_with).
narrative_ontology:cs_reading_relation('87bb1406-8d78-4d5a-b172-b5172d233b95', geneva_conventions_1949__security_maximization_reading, influences).
narrative_ontology:cs_axiom('87bb1406-8d78-4d5a-b172-b5172d233b95', foundational, protection_conditioned_on_adversary_compliance).
narrative_ontology:cs_axiom_status(protection_conditioned_on_adversary_compliance, holdable).
narrative_ontology:cs_axiom_grounding('87bb1406-8d78-4d5a-b172-b5172d233b95', protection_conditioned_on_adversary_compliance, instrumental).
narrative_ontology:cs_axiom('87bb1406-8d78-4d5a-b172-b5172d233b95', foundational, article4_eligibility_defines_protected_status).
narrative_ontology:cs_axiom_status(article4_eligibility_defines_protected_status, holdable).
narrative_ontology:cs_axiom_grounding('87bb1406-8d78-4d5a-b172-b5172d233b95', article4_eligibility_defines_protected_status, conventional).
narrative_ontology:cs_axiom('87bb1406-8d78-4d5a-b172-b5172d233b95', secondary, belligerent_reprisal_against_protected_persons).
narrative_ontology:cs_axiom_status(belligerent_reprisal_against_protected_persons, overridden).
narrative_ontology:cs_axiom_grounding('87bb1406-8d78-4d5a-b172-b5172d233b95', belligerent_reprisal_against_protected_persons, conventional).
narrative_ontology:cs_created_at('87bb1406-8d78-4d5a-b172-b5172d233b95', '').
narrative_ontology:cs_kernel_id(geneva_conventions_1949__conditional_reciprocity_reading, geneva_conventions_1949).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(geneva_conventions_1949__conditional_reciprocity_reading, regular_armed_forces_states).
narrative_ontology:constraint_beneficiary(geneva_conventions_1949__conditional_reciprocity_reading, article4_eligible_prisoners_of_war).
narrative_ontology:constraint_victim(geneva_conventions_1949__conditional_reciprocity_reading, detained_irregular_fighters).
narrative_ontology:constraint_victim(geneva_conventions_1949__conditional_reciprocity_reading, civilians_in_asymmetric_conflict_zones).
narrative_ontology:constraint_victim(geneva_conventions_1949__conditional_reciprocity_reading, non_article4_armed_groups).
narrative_ontology:constraint_vindicates(geneva_conventions_1949__conditional_reciprocity_reading, reciprocity_conditionality_doctrine).
narrative_ontology:constraint_vindicates(geneva_conventions_1949__conditional_reciprocity_reading, article4_eligibility_standard).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Convenes the Article 5 tribunals that decide who is a prisoner of war, holds detainees while status is contested, and chooses which legal regime to apply to each one. The classification decision is administrative and its evidentiary basis is frequently held in closed channels, so the power's discretion is wide even where its formal obligations are clear. It invokes the adversary's failure to meet Article 4 as the reason to hold people outside the prisoner-of-war regime, and it bears reciprocal risk because its own personnel are held by the other side.
narrative_ontology:constraint_stakeholder(geneva_conventions_1949__conditional_reciprocity_reading, detaining_powers, agenda_setter,
    institutional, generational, mobile, global).

% Their captured personnel are the intended recipients of the prisoner-of-war regime, and the assurance that the other side will treat them that way is what makes extending the same treatment rational. They are the parties for whom the reciprocal insurance actually pays out, and they also supply the military-legal staff that drafts and interprets the classification rules, so the collecting seat and the rule-drafting seat overlap heavily.
narrative_ontology:constraint_stakeholder(geneva_conventions_1949__conditional_reciprocity_reading, regular_armed_forces_states, beneficiary,
    powerful, generational, mobile, global).

% Held as prisoners of war because they were captured as members of an organized force with a chain of command, a fixed distinctive sign, and open carrying of arms. They receive camp standards, visiting-power access, correspondence rights, and repatriation at the close of hostilities. Their protection is substantial but their exit is set by the conflict's end rather than by their own choice, and their status can be reopened at review if their force's compliance is later disputed.
narrative_ontology:constraint_stakeholder(geneva_conventions_1949__conditional_reciprocity_reading, article4_eligible_prisoners_of_war, beneficiary,
    powerless, biographical, trapped, national).

% Captured while fighting without the Article 4 indicia, or while their group lacked a recognizable command structure. They are held under the detaining power's domestic authorization, often for the duration of an open-ended conflict, and are classified as unlawful combatants rather than prisoners of war. They receive humane-treatment guarantees in principle but not the prisoner-of-war regime's procedural protections. Their protection depends on the conduct of a group they individually do not control, and they have no effective standing to contest the characterization that fixes it.
narrative_ontology:constraint_stakeholder(geneva_conventions_1949__conditional_reciprocity_reading, detained_irregular_fighters, payer,
    powerless, biographical, trapped, global).
narrative_ontology:stakeholder_secondary_role(geneva_conventions_1949__conditional_reciprocity_reading, detained_irregular_fighters, excluded).

% Live among the fighters whose non-compliance degrades the protection regime. Their immunity survives in form but is narrowed by proportionality calculations that weigh their presence near fighters against the anticipated military advantage. They sit at no classification table and cannot influence whether their adversary or the fighters living beside them comply, yet the protection level applied to them is a function of both.
narrative_ontology:constraint_stakeholder(geneva_conventions_1949__conditional_reciprocity_reading, civilians_in_asymmetric_conflict_zones, payer,
    powerless, generational, trapped, regional).

% Fight without the indicia Article 4 requires, whether because they cannot organize along state lines, because fixed insignia would invite elimination, or by choice. Their non-compliance is the trigger condition for degradation. Their captured fighters are held without prisoner-of-war status and the communities they operate among carry the proportionality burden. The eligibility criteria were written for state armies, so their failure to meet them is partly structural rather than willful.
narrative_ontology:constraint_stakeholder(geneva_conventions_1949__conditional_reciprocity_reading, non_article4_armed_groups, payer,
    moderate, biographical, constrained, regional).

% Has a treaty mandate to visit detainees and receives confidential access in many places. It documents classification and treatment but does not disclose findings in the proceedings that decide status, and its access depends on the detaining power's goodwill. Its own doctrinal position is that protection is an unconditional minimum, so its reports and commentaries are structurally at odds with the operative reading even where it works inside it.
narrative_ontology:constraint_stakeholder(geneva_conventions_1949__conditional_reciprocity_reading, icrc, observer,
    organized, generational, constrained, global).

% Adjudicate individual criminal responsibility and, in human-rights fora, the legality of detention. They read the Conventions alongside human-rights instruments and have repeatedly treated the common minimum as unconditional. Their reach depends on state consent and complementarity, so they can declare a detention practice unlawful without being able to end it.
narrative_ontology:constraint_stakeholder(geneva_conventions_1949__conditional_reciprocity_reading, humanitarian_law_tribunals, observer,
    institutional, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(geneva_conventions_1949__conditional_reciprocity_reading, detaining_powers).
narrative_ontology:fixing_cost_class(geneva_conventions_1949__conditional_reciprocity_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Coordinates mutual restraint between belligerents: each side's expectation that its own captured personnel will be protected is the reason to extend protection to the other side's, and shared Article 4 criteria make status predictable across armies so that exchange and visiting can be planned rather than improvised.
% TRANSFER_FUNCTION: Moves protection and risk. Protection flows to Article 4-eligible combatants and to the states whose soldiers they are; the risk it displaces lands on detainees classified outside Article 4 and on the civilians in the theatres where those detainees were captured. Detaining powers receive freedom of action over the unclassified detainees as the counterpart of the protections they extend to the eligible ones.
% ABSENT_VOICES: Detained irregular fighters have no effective standing to contest the legal characterization that fixes their protection: the tribunal is administrative, the evidentiary basis is often classified, and the ICRC's confidential findings are not disclosed into the record. Civilians in the affected theatres are not represented at all in a status decision that alters the proportionality calculus later applied to them. Both would argue that the reciprocity condition is being measured against conduct they do not control.
% DISAPPEARANCE_RATIONALE: If the reciprocity structure vanished overnight, prisoner exchange and visiting-power machinery, the Article 5 classification process, detention law, and the military-legal doctrine that trains officers to track adversary compliance would all have to be rebuilt on a different foundation. Detaining powers would keep the detainees but lose the reciprocal insurance for their own personnel, and the detainees would gain or lose protection depending entirely on what replaced it, which is why the parties dispute the verdict rather than agreeing the world would be unchanged.
% FOUNDING_PROBLEM: Industrial interstate war produced mass capture: hundreds of thousands of soldiers held for years in camps across multiple states, with no common status, no reliable notification to their families, and no visiting-power machinery. The 1949 Conventions were built to regularize that situation around one status definition, a protecting power, and enforceable camp standards.
% FOUNDING_PROBLEM_CORROBORATION: The ICRC attests the founding problem from outside the beneficiary set, and its own position is that the problem was answered by the unconditional minimum rather than by reciprocity. Drafting-history scholarship corroborates that reciprocity and protecting powers were the enforcement machinery the 1949 delegates actually had in mind. State military-legal services attest that mass capture is still live in asymmetric conflict and that reciprocity remains the operative compliance engine. No party attests the problem is dead.
narrative_ontology:disappearance_verdict(geneva_conventions_1949__conditional_reciprocity_reading, world_rearranges).
narrative_ontology:founding_problem_status(geneva_conventions_1949__conditional_reciprocity_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(geneva_conventions_1949__conditional_reciprocity_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(geneva_conventions_1949__conditional_reciprocity_reading, 'none', 1).
narrative_ontology:epsilon_provenance(geneva_conventions_1949__conditional_reciprocity_reading, 0.48, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(geneva_conventions_1949__conditional_reciprocity_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(geneva_conventions_1949__conditional_reciprocity_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(geneva_conventions_1949__conditional_reciprocity_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness lands at 0.48 at the end of the interval: the arrangement does coordinate restraint, which is the coordination half, while concentrating its withheld protection on seats that cannot satisfy the eligibility criteria, which is the extraction half. The claim and the metrics are authored independently: I claim tangled_rope because both halves are structurally present, and I let the metrics fall where the record puts them. Suppression (0.57) is procedural rather than physical - closed evidentiary bases, administrative review, open-ended detention authorization. Theater (0.42) rises after the 2001 inflection because the compliance language and the classification practice diverge further: the same states report full Convention compliance while holding detainees outside the prisoner-of-war regime. The measurement series share a single time grid (0, 15, 30, 45, 52, 60, 67, 75 years from 1949), so no metric is silently backfilled at a point it never authored; the post-2001 points carry the sharpest movement, and the partial suppression decline after 2008 tracks domestic-court reversals rather than any change in classification doctrine.
 *
 * PERSPECTIVAL GAP:
 *   From the detaining power's seat the arrangement is a coordination problem honestly solved: the adversary will not meet Article 4, so extending the prisoner-of-war regime would reward non-compliance and endanger its own soldiers. From the detainee's seat the same structure is a classification machine: the criterion that decides protection is a property of the group rather than of the person, and the person cannot alter it. The engine computes these as different per-seat types from the same structural data. The gap is not a disagreement about facts; it is a disagreement about whose conduct is the unit of account.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are declared where protection actually lands: regular armed forces states (reciprocal insurance) and Article 4-eligible prisoners of war (the protections themselves). Victims are declared where the withheld protection lands: detained irregular fighters, civilians in the theatres, and the non-Article 4 groups whose structural non-compliance triggers degradation. The detaining powers are an agenda setter rather than a declared beneficiary: they capture the freedom of action, which is why gain_flow names them, but their seat also carries legal exposure and reciprocal risk to their own personnel, so listing them as a pure beneficiary would overstate the asymmetry. The observers neither collect nor pay in the same currency.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate question is not whether the Conventions are obsolete but whether the reciprocity function has outlived its object. Between regular armies it has not: exchange, visiting, and camp standards operate. In asymmetric conflict, where one party cannot meet Article 4 by structure rather than by choice, the reciprocity condition stops describing a relationship between comparable parties and starts functioning as a unilateral classification right. That is the shape of a hybrid drifting toward extraction without becoming pure extraction: the coordination function is real, but the withholding no longer requires the coordination story to be true. I have not declared the mandate resolved, because the founding-problem status is genuinely contested rather than dead.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Is the contested commitment in the Geneva kernel located in an applicability CONDITION (protections bind in full only against a complying adversary) or in a FLOOR (minimum protections bind regardless of adversary conduct)?',
    'Doctrinal analysis of Common Article 1 (''in all circumstances''), Common Article 3 as a minimum without reciprocity conditionality, and the grave-breaches regime, cross-read against state practice and the ICRC''s interpretive commentaries.',
    'If the kernel''s commitment is a floor, this reading describes a departure from the kernel rather than the arrangement, and its extraction value measures the deviation; if the commitment is conditional, the ceiling reading is the departure and the extraction value measures the arrangement itself.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Where the reciprocity-versus-floor disagreement is structurally located.').

omega_variable(
    sibling_structural_delta,
    'What would change structurally under the sibling readings, and is the difference one of degree or of kind?',
    'Side-by-side comparison of the three readings'' victim sets and gates: the ceiling reading removes the Article 4 eligibility gate entirely, while the security-maximization reading removes the civilian proportionality constraint as well.',
    'If the siblings differ only in degree, the three constraints are points on one scale and the kernel decomposition is over-engineered; if they differ in kind, they are genuinely separate constraints with separate extraction values.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(sibling_structural_delta, conceptual, 'Whether the three readings are structurally distinct constraints or one scale.').

omega_variable(
    article4_criteria_calibration,
    'Are the Article 4 criteria (organized command, fixed distinctive sign, open carrying of arms) calibrated to state militaries such that non-compliance by irregular forces is materially forced rather than willful?',
    'Empirical study of irregular-force organization, insignia practice, and the historical record of which groups have been able to satisfy the criteria under occupation or asymmetric conditions.',
    'If non-compliance is materially forced, the degradation trigger is a structural asymmetry rather than a reciprocal relationship, and the extraction value is a floor rather than a fair response; if it is mostly chosen, the reciprocity reading''s account holds better.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(article4_criteria_calibration, empirical, 'Whether Article 4 eligibility measures compliance or capacity.').

omega_variable(
    reciprocity_compliance_effect,
    'Does conditional reciprocity actually increase adversary compliance, or does it primarily supply a justification for withholding protection?',
    'Comparative study of restraint under reciprocal and non-reciprocal regimes, prisoner treatment records across conflicts, and the historical correlation between adversary compliance and detaining-power treatment standards.',
    'If reciprocity is a real compliance engine, the coordination half is genuine and the arrangement is a hybrid; if it is not, the coordination story is cover and the arrangement is extraction wearing a reciprocity rationale.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(reciprocity_compliance_effect, empirical, 'Whether reciprocity produces restraint or merely licenses its withdrawal.').

omega_variable(
    gain_accrual_seat,
    'Do the gains of the arrangement accrue to detaining powers specifically, or diffusely across all parties to a conflict?',
    'Trace of who actually exercises the freedom of action created by classification decisions, in symmetric and asymmetric conflicts separately.',
    'If the gains are diffuse, the receipt surface should read ''diffuse'' and the arrangement looks more like institutional negligence than capture; if they concentrate in the detaining power, the receipt surface names that seat and the arrangement looks captured in its asymmetric application.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(gain_accrual_seat, conceptual, 'Whether the extraction''s gains concentrate in one seat or diffuse.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(geneva_conventions_1949__conditional_reciprocity_reading, 0, 75).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(gene_tr_t0, geneva_conventions_1949__conditional_reciprocity_reading, theater_ratio, 0, 0.1).
narrative_ontology:measurement(gene_tr_t15, geneva_conventions_1949__conditional_reciprocity_reading, theater_ratio, 15, 0.12).
narrative_ontology:measurement(gene_tr_t30, geneva_conventions_1949__conditional_reciprocity_reading, theater_ratio, 30, 0.16).
narrative_ontology:measurement(gene_tr_t45, geneva_conventions_1949__conditional_reciprocity_reading, theater_ratio, 45, 0.2).
narrative_ontology:measurement(gene_tr_t52, geneva_conventions_1949__conditional_reciprocity_reading, theater_ratio, 52, 0.27).
narrative_ontology:measurement(gene_tr_t60, geneva_conventions_1949__conditional_reciprocity_reading, theater_ratio, 60, 0.34).
narrative_ontology:measurement(gene_tr_t67, geneva_conventions_1949__conditional_reciprocity_reading, theater_ratio, 67, 0.38).
narrative_ontology:measurement(gene_tr_t75, geneva_conventions_1949__conditional_reciprocity_reading, theater_ratio, 75, 0.42).

% Extraction over time
narrative_ontology:measurement(gene_be_t0, geneva_conventions_1949__conditional_reciprocity_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(gene_be_t15, geneva_conventions_1949__conditional_reciprocity_reading, base_extractiveness, 15, 0.31).
narrative_ontology:measurement(gene_be_t30, geneva_conventions_1949__conditional_reciprocity_reading, base_extractiveness, 30, 0.34).
narrative_ontology:measurement(gene_be_t45, geneva_conventions_1949__conditional_reciprocity_reading, base_extractiveness, 45, 0.36).
narrative_ontology:measurement(gene_be_t52, geneva_conventions_1949__conditional_reciprocity_reading, base_extractiveness, 52, 0.43).
narrative_ontology:measurement(gene_be_t60, geneva_conventions_1949__conditional_reciprocity_reading, base_extractiveness, 60, 0.46).
narrative_ontology:measurement(gene_be_t67, geneva_conventions_1949__conditional_reciprocity_reading, base_extractiveness, 67, 0.47).
narrative_ontology:measurement(gene_be_t75, geneva_conventions_1949__conditional_reciprocity_reading, base_extractiveness, 75, 0.48).

% Suppression requirement over time
narrative_ontology:measurement(gene_su_t0, geneva_conventions_1949__conditional_reciprocity_reading, suppression_requirement, 0, 0.34).
narrative_ontology:measurement(gene_su_t15, geneva_conventions_1949__conditional_reciprocity_reading, suppression_requirement, 15, 0.38).
narrative_ontology:measurement(gene_su_t30, geneva_conventions_1949__conditional_reciprocity_reading, suppression_requirement, 30, 0.43).
narrative_ontology:measurement(gene_su_t45, geneva_conventions_1949__conditional_reciprocity_reading, suppression_requirement, 45, 0.46).
narrative_ontology:measurement(gene_su_t52, geneva_conventions_1949__conditional_reciprocity_reading, suppression_requirement, 52, 0.62).
narrative_ontology:measurement(gene_su_t60, geneva_conventions_1949__conditional_reciprocity_reading, suppression_requirement, 60, 0.58).
narrative_ontology:measurement(gene_su_t67, geneva_conventions_1949__conditional_reciprocity_reading, suppression_requirement, 67, 0.55).
narrative_ontology:measurement(gene_su_t75, geneva_conventions_1949__conditional_reciprocity_reading, suppression_requirement, 75, 0.57).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(geneva_conventions_1949__conditional_reciprocity_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(geneva_conventions_1949__conditional_reciprocity_reading, geneva_conventions_1949__humanitarian_ceiling_reading).
narrative_ontology:affects_constraint(geneva_conventions_1949__conditional_reciprocity_reading, geneva_conventions_1949__security_maximization_reading).

% DUAL FORMULATION NOTE:
% One kernel, three readings, three constraints. The Geneva Conventions are a single fixed text, but 'how much does this arrangement extract' has a different answer under each reading. That is the epsilon-invariance test for decomposition: the reciprocity, ceiling, and security-maximization readings assign different extraction values to the same standing arrangement and therefore cannot be one story with a measurement parameter. They are linked rather than merged.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
