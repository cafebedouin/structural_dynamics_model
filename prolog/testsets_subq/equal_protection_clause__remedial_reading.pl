% ============================================================================
% CONSTRAINT STORY: equal_protection_clause__remedial_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_equal_protection_clause__remedial_reading, []).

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
    narrative_ontology:stakeholder_non_agent/2,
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
 *   constraint_id: equal_protection_clause__remedial_reading
 *   human_readable: Equal Protection as Remedial Mandate (Substantive Equality Reading)
 *   domain: legal/constitutional/education
 *
 * SUMMARY:
 *   The remedial reading of the equal protection guarantee holds that the
 *   clause's command runs to group position rather than individual treatment:
 *   where historical subordination has produced durable group disadvantage,
 *   the guarantee requires race-conscious remediation until substantive
 *   equality is achieved. The constraint modeled here is the operative
 *   arrangement that reading authorizes and requires: courts, agencies, and
 *   compliance offices that classify applicants by race, allocate access
 *   accordingly, and administer a mandate whose declared terminus is the
 *   achievement of equality. Its beneficiaries are the designated groups;
 *   those who bear its costs are members of non-designated groups competing
 *   for the same finite seats, together with the institutions that must
 *   comply. The arrangement is transitional by its own terms and persistent
 *   in its operation, because no operational criterion for completion exists.
 *   The referent for extractiveness is this standing remedial arrangement,
 *   not the status quo it is meant to correct.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(equal_protection_clause__remedial_reading, 0.68).
domain_priors:suppression_score(equal_protection_clause__remedial_reading, 0.65).
domain_priors:theater_ratio(equal_protection_clause__remedial_reading, 0.55).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(equal_protection_clause__remedial_reading, extractiveness, 0.68).
narrative_ontology:constraint_metric(equal_protection_clause__remedial_reading, suppression_requirement, 0.65).
narrative_ontology:constraint_metric(equal_protection_clause__remedial_reading, theater_ratio, 0.55).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(equal_protection_clause__remedial_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(equal_protection_clause__remedial_reading, resistance, 0.72).

% --- Constraint claim ---
narrative_ontology:constraint_claim(equal_protection_clause__remedial_reading, scaffold).
narrative_ontology:human_readable(equal_protection_clause__remedial_reading, "Equal Protection as Remedial Mandate (Substantive Equality Reading)").
narrative_ontology:topic_domain(equal_protection_clause__remedial_reading, "legal/constitutional/education").

domain_priors:requires_active_enforcement(equal_protection_clause__remedial_reading).
narrative_ontology:has_sunset_clause(equal_protection_clause__remedial_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(equal_protection_clause__remedial_reading, '6ecd4660-339b-4602-b367-b4dcb4488b6c').
narrative_ontology:cs_kernel_codification('6ecd4660-339b-4602-b367-b4dcb4488b6c', fixed_text).
narrative_ontology:cs_authority_grounding('6ecd4660-339b-4602-b367-b4dcb4488b6c', distributed).
narrative_ontology:cs_reading_relation('6ecd4660-339b-4602-b367-b4dcb4488b6c', equal_protection_clause__colorblind_reading, coexists_with).
narrative_ontology:cs_reading_relation('6ecd4660-339b-4602-b367-b4dcb4488b6c', equal_protection_clause__diversity_reading, influences).
narrative_ontology:cs_axiom('6ecd4660-339b-4602-b367-b4dcb4488b6c', foundational, group_position_is_the_equal_protection_baseline).
narrative_ontology:cs_axiom_status(group_position_is_the_equal_protection_baseline, holdable).
narrative_ontology:cs_axiom_grounding('6ecd4660-339b-4602-b367-b4dcb4488b6c', group_position_is_the_equal_protection_baseline, deontological).
narrative_ontology:cs_axiom('6ecd4660-339b-4602-b367-b4dcb4488b6c', secondary, remediation_terminates_on_group_condition_convergence).
narrative_ontology:cs_axiom_status(remediation_terminates_on_group_condition_convergence, holdable).
narrative_ontology:cs_axiom_grounding('6ecd4660-339b-4602-b367-b4dcb4488b6c', remediation_terminates_on_group_condition_convergence, empirically_contingent).
narrative_ontology:cs_axiom('6ecd4660-339b-4602-b367-b4dcb4488b6c', secondary, fixed_racial_quotas_are_the_permissible_means).
narrative_ontology:cs_axiom_status(fixed_racial_quotas_are_the_permissible_means, overridden).
narrative_ontology:cs_axiom_grounding('6ecd4660-339b-4602-b367-b4dcb4488b6c', fixed_racial_quotas_are_the_permissible_means, instrumental).
narrative_ontology:cs_reference_frame('6ecd4660-339b-4602-b367-b4dcb4488b6c', anti_subordination_equality_mandate).
narrative_ontology:cs_drift_state('6ecd4660-339b-4602-b367-b4dcb4488b6c', post_race_conscious_admissions_jurisprudence, gap(repudiation_pressure, substantial, false)).
narrative_ontology:cs_created_at('6ecd4660-339b-4602-b367-b4dcb4488b6c', '').
narrative_ontology:cs_kernel_id(equal_protection_clause__remedial_reading, equal_protection_clause).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(equal_protection_clause__remedial_reading, historically_subordinated_communities).
narrative_ontology:constraint_victim(equal_protection_clause__remedial_reading, non_remedial_group_applicants).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(equal_protection_clause__remedial_reading, compliance_institutions).
narrative_ontology:constraint_vindicates(equal_protection_clause__remedial_reading, substantive_equality_principle).
narrative_ontology:constraint_vindicates(equal_protection_clause__remedial_reading, anti_subordination_principle).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Courts, civil-rights agencies, and institutional compliance offices define who counts as a beneficiary, set targets, and certify compliance. Their jurisdiction and staffing depend on the mandate continuing; they cannot renounce it without renouncing their own authority, and they are exposed to reversal by higher courts.
narrative_ontology:constraint_stakeholder(equal_protection_clause__remedial_reading, remedial_mandate_administrators, agenda_setter,
    institutional, generational, constrained, national).

% Universities, school districts, and contractors carry the operational and legal cost of compliance: they classify applicants, defend programs in litigation, and absorb political risk. They also gain legitimacy, federal resources, and administrative capacity from the mandate, and their compliance apparatus has interests distinct from the people it serves.
narrative_ontology:constraint_stakeholder(equal_protection_clause__remedial_reading, compliance_institutions, agenda_setter,
    institutional, generational, constrained, regional).
narrative_ontology:stakeholder_secondary_role(equal_protection_clause__remedial_reading, compliance_institutions, payer).

% Receive access, contracts, and institutional representation through the mandate. Benefit depends on being counted inside the designated classification, which carries stigma and cannot be exited individually. The benefit is unevenly distributed within the group and depends on administrators' decisions about eligibility.
narrative_ontology:constraint_stakeholder(equal_protection_clause__remedial_reading, historically_subordinated_communities, beneficiary,
    organized, generational, constrained, national).

% Bear the exclusion costs where race-conscious allocation binds: seats and contracts are finite, and their share is reduced by the mandate. Many are not personally advantaged by the subordination being remediated. They cannot exit the competition; the only exit is litigation, which is slow, expensive, and partial.
narrative_ontology:constraint_stakeholder(equal_protection_clause__remedial_reading, non_remedial_group_applicants, payer,
    moderate, biographical, constrained, national).

% Poor people whose disadvantage is not captured by the group classifications: they fall outside both the designated beneficiary groups and the remedial framework's theory of harm. They would have something to say about what remediation is for, but the classification system provides no seat for them.
narrative_ontology:constraint_stakeholder(equal_protection_clause__remedial_reading, unclassified_disadvantaged, excluded,
    powerless, biographical, trapped, local).

% Analyze the mandate's doctrinal coherence and empirical effects from outside the allocation. They neither receive nor bear the extraction, but their analysis shapes the legitimacy conditions under which the administrators operate.
narrative_ontology:constraint_stakeholder(equal_protection_clause__remedial_reading, constitutional_scholars, observer,
    analytical, generational, analytical, national).

% The constitutional text whose meaning the arrangement claims to carry out. It is not an actor: it collects nothing and bears nothing. It is listed because the arrangement's authority is drawn from it, and the drawing-down is the stake of the whole structure.
narrative_ontology:constraint_stakeholder(equal_protection_clause__remedial_reading, equal_protection_guarantee, observer,
    analytical, civilizational, analytical, universal).
narrative_ontology:stakeholder_non_agent(equal_protection_clause__remedial_reading, equal_protection_guarantee).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(equal_protection_clause__remedial_reading, historically_subordinated_communities).
narrative_ontology:fixing_cost_class(equal_protection_clause__remedial_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Solves a collective-action failure in institutional integration: individual institutions competing for status have no unilateral incentive to absorb the cost of reaching excluded groups, so a coercive mandate coordinates them into doing what none would do alone, and it pools the classification work that no single institution can standardize.
% TRANSFER_FUNCTION: Moves access to selective institutions, contracts, and resources from non-designated applicants to designated-group recipients, and moves administrative discretion plus legitimacy to the remedial apparatus that defines eligibility.
% ABSENT_VOICES: The unclassified poor, whose disadvantage is not captured by group membership and who have no seat in the classification system; dissenters inside the designated groups, who object to the stigma or to the distribution of the benefit but are spoken for by the class; and future generations, who inherit a mandate whose terminus is undefined and who cannot appear in the proceedings that set it.
% DISAPPEARANCE_RATIONALE: Institutions that built compliance offices, eligibility classifications, and legal defenses around the mandate would reorganize; designated groups' access to selective institutions would shift sharply; and the constitutional meaning of equal protection would move to a different baseline. The rearrangement would be immediate and visible in admissions, contracting, and litigation dockets.
% FOUNDING_PROBLEM: De jure exclusion ended without structural integration: legal caste produced generational deficits in wealth, schooling, and access that race-neutral rules left reproducing, and no individual institution had an incentive to absorb the cost of integration alone.
% FOUNDING_PROBLEM_CORROBORATION: From outside the benefiting parties: federal courts have found both continuing need (desegregation orders, voting-rights enforcement) and completed remediation (recent strict-scrutiny rulings); constitutional challengers concede the historical subordination while disputing its continuing causal force; independent mobility data show persistent group gaps alongside large within-group variation. No single outside source resolves whether the founding problem is still live.
narrative_ontology:disappearance_verdict(equal_protection_clause__remedial_reading, world_rearranges).
narrative_ontology:founding_problem_status(equal_protection_clause__remedial_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(equal_protection_clause__remedial_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(equal_protection_clause__remedial_reading, 'none', 1).
narrative_ontology:epsilon_provenance(equal_protection_clause__remedial_reading, 0.68, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(equal_protection_clause__remedial_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(equal_protection_clause__remedial_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(equal_protection_clause__remedial_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored high (0.68) because the mandate allocates scarce positions by group membership under legal coercion rather than voluntary participation; the extraction is real even where the underlying coordination function is genuine. Suppression is high (0.65) because within the remedial framework race-neutral alternatives are legally and administratively foreclosed: an institution under the mandate cannot choose a colorblind policy without risking sanction. Theater is substantial (0.55) because the compliance apparatus produces classification statements, training, and reporting whose relation to actual integration is contested, and because the sunset has no operational trigger, so the transitional justification is renewed without evidence of transition. Resistance is high (0.72) because the mandate is litigated and contested continuously. Accessibility collapse is moderate (0.50): alternatives are foreclosed inside covered institutions but substantial doctrinal and political exits remain open. The claimed type (scaffold) and the metrics are authored independently: the reading is transitional by construction and carries a declared sunset, while the metrics describe an arrangement whose transition cannot be observed and whose extraction is sustained. The measurement series runs on one shared time grid (0, 10, 20, 30, 40, 50, 60) so every metric is authored at every examined point; the final suppression point falls because enforcement capacity was cut back at the end of the interval.
 *
 * PERSPECTIVAL GAP:
 *   From the administrators' seat the arrangement is a coordination device: classification is the mechanism of redress and compliance is the production of equality. From the non-designated applicants' seat the same structure is extraction: their position is reduced by an ascriptive criterion they cannot change, and the justification addresses a subordination they did not commit. From the designated groups' seat it is a partial, stigmatizing benefit that arrives through the same classification that produced the subordination. The engine computes these divergences from the declared structure; the claimed type does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Historically subordinated communities are declared beneficiaries because the allocation flows to them. Non-remedial group applicants are declared victims because the allocation is zero-sum at the margin and they bear the loss with constrained exit. The administrators sit structurally near the beneficiary end because their institutional standing is sustained by the mandate even though they carry enforcement costs; compliance institutions sit nearer the symmetric middle because they both pay and gain. The unclassified disadvantaged fall outside the derivation: the classification system has no entry for them, so no directionality is assigned.
 *
 * MANDATROPHY ANALYSIS:
 *   Mandatrophy here is not the claim that the mandate is pointless but that its mandate may have outlived its justification without that justification being refuted: the founding problem's status is contested, and the arrangement cannot terminate because it never defined completion. The scaffold classification prevents two errors: reading the arrangement as pure extraction (the coordination function was real and produced measurable integration) or as pure coordination (the extraction is sustained after the function attenuated). Whether the residual coordination justifies the current extraction is exactly what the omegas leave open rather than what the classification settles.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the equal-protection contest located structurally: in the baseline against which equality is measured (group position versus individual treatment), or in the permissibility of race-conscious means?',
    'Compare this reading''s axiom set against the sibling readings'' axiom sets: if they differ on the baseline premise but share the means premise, the disagreement is baseline-located; if they share the baseline and differ on means, it is remedy-located.',
    'If baseline-located, the readings contradict one another at the level of constitutional premise; if means-located, they can coexist as bounded exceptions inside one doctrinal framework.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'This constraint is one reading (remedial_reading) of the equal_protection_clause kernel; sibling readings (colorblind_reading, diversity_reading) would change the baseline and the permissible-means set.').

omega_variable(
    remediation_completion_criterion,
    'What operational test determines that remediation is complete and the mandate''s sunset fires?',
    'Either an identified, measurable convergence criterion for group outcomes, or an explicit doctrinal declaration that the criterion is unmeasurable and the mandate therefore has no terminus.',
    'If no operational criterion exists, the declared sunset is nominal and the arrangement is structurally permanent, which converts a transitional support into a persistent allocative regime.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(remediation_completion_criterion, conceptual, 'The sunset''s trigger condition is undefined, so the mandate cannot end by its own terms.').

omega_variable(
    beneficiary_incidence_within_group,
    'Does the remedial transfer reach the subordinated class as a whole, or is it captured by the already-advantaged within the designated groups?',
    'Within-group distribution data on remediation recipients by income, wealth, and prior advantage, compared against the group-wide distribution.',
    'If captured by the within-group advantaged, the beneficiary declaration is partly false and the extraction falls on the class without delivering group-level remediation.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(beneficiary_incidence_within_group, empirical, 'Whether remedial benefits accrue to those most disadvantaged by the historical subordination.').

omega_variable(
    cost_bearing_distribution,
    'Are the costs of race-conscious remediation concentrated on non-remedial-group individuals, or diffused across the public through institutional composition effects?',
    'Admission and contract data on excluded individuals'' counterfactual outcomes, plus measures of institutional quality and composition effects.',
    'Concentrated costs support a reading where coordination and extraction are fused; diffuse costs support a coordination-dominant reading.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(cost_bearing_distribution, empirical, 'Where the costs of the remedial mandate actually land.').

omega_variable(
    remedial_effectiveness,
    'Does the race-conscious mandate produce measurable convergence in group outcomes beyond what race-neutral policy achieves?',
    'Comparison of outcomes in jurisdictions with and without remedial mandates, controlling for the selection of jurisdictions that adopt them.',
    'If effectiveness is nil, the coordination function is a cover story and extraction dominates; if substantial, the mandate is a genuine transitional support.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(remedial_effectiveness, empirical, 'Whether the remedial mandate achieves its stated coordination function.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(equal_protection_clause__remedial_reading, 0, 60).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(equa_tr_t0, equal_protection_clause__remedial_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(equa_tr_t10, equal_protection_clause__remedial_reading, theater_ratio, 10, 0.28).
narrative_ontology:measurement(equa_tr_t20, equal_protection_clause__remedial_reading, theater_ratio, 20, 0.36).
narrative_ontology:measurement(equa_tr_t30, equal_protection_clause__remedial_reading, theater_ratio, 30, 0.44).
narrative_ontology:measurement(equa_tr_t40, equal_protection_clause__remedial_reading, theater_ratio, 40, 0.5).
narrative_ontology:measurement(equa_tr_t50, equal_protection_clause__remedial_reading, theater_ratio, 50, 0.54).
narrative_ontology:measurement(equa_tr_t60, equal_protection_clause__remedial_reading, theater_ratio, 60, 0.55).

% Extraction over time
narrative_ontology:measurement(equa_be_t0, equal_protection_clause__remedial_reading, base_extractiveness, 0, 0.45).
narrative_ontology:measurement(equa_be_t10, equal_protection_clause__remedial_reading, base_extractiveness, 10, 0.52).
narrative_ontology:measurement(equa_be_t20, equal_protection_clause__remedial_reading, base_extractiveness, 20, 0.58).
narrative_ontology:measurement(equa_be_t30, equal_protection_clause__remedial_reading, base_extractiveness, 30, 0.63).
narrative_ontology:measurement(equa_be_t40, equal_protection_clause__remedial_reading, base_extractiveness, 40, 0.66).
narrative_ontology:measurement(equa_be_t50, equal_protection_clause__remedial_reading, base_extractiveness, 50, 0.68).
narrative_ontology:measurement(equa_be_t60, equal_protection_clause__remedial_reading, base_extractiveness, 60, 0.68).

% Suppression requirement over time
narrative_ontology:measurement(equa_su_t0, equal_protection_clause__remedial_reading, suppression_requirement, 0, 0.4).
narrative_ontology:measurement(equa_su_t10, equal_protection_clause__remedial_reading, suppression_requirement, 10, 0.5).
narrative_ontology:measurement(equa_su_t20, equal_protection_clause__remedial_reading, suppression_requirement, 20, 0.58).
narrative_ontology:measurement(equa_su_t30, equal_protection_clause__remedial_reading, suppression_requirement, 30, 0.64).
narrative_ontology:measurement(equa_su_t40, equal_protection_clause__remedial_reading, suppression_requirement, 40, 0.68).
narrative_ontology:measurement(equa_su_t50, equal_protection_clause__remedial_reading, suppression_requirement, 50, 0.7).
narrative_ontology:measurement(equa_su_t60, equal_protection_clause__remedial_reading, suppression_requirement, 60, 0.65).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(equal_protection_clause__remedial_reading, resource_allocation).
narrative_ontology:affects_constraint(equal_protection_clause__remedial_reading, equal_protection_clause__colorblind_reading).
narrative_ontology:affects_constraint(equal_protection_clause__remedial_reading, equal_protection_clause__diversity_reading).

% DUAL FORMULATION NOTE:
% Kernel family: this is one of three readings of equal_protection_clause. The remedial reading supplies the group-status baseline and the transitional-sunset structure; the diversity reading shares the race-conscious means but grounds them in pluralism rather than redress; the colorblind reading denies the baseline entirely. Each reading has a different beneficiary and victim structure, so each is a separate constraint with its own extractiveness.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
