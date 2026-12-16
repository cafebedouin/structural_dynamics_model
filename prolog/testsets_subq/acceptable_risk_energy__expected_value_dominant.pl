% ============================================================================
% CONSTRAINT STORY: acceptable_risk_energy__expected_value_dominant
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_acceptable_risk_energy__expected_value_dominant, []).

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
    narrative_ontology:cs_created_at/2,
    narrative_ontology:epsilon_provenance/5,
    narrative_ontology:human_readable/2,
    narrative_ontology:topic_domain/2.

/* ==========================================================================
   1. NARRATIVE CONTEXT
   ========================================================================== */

/**
 * CONSTRAINT IDENTIFICATION
 *   constraint_id: acceptable_risk_energy__expected_value_dominant
 *   human_readable: Mortality-per-TWh Expected-Value Acceptable-Risk Standard
 *   domain: risk_assessment/energy_policy/decision_theory
 *
 * SUMMARY:
 *   This constraint is the expected-value reading of the acceptable-risk
 *   kernel: a hazard is acceptable when the aggregate expected harm it
 *   produces, computed as mortality per terawatt-hour across every energy
 *   pathway, is minimized. It is the incumbent regulatory default and the
 *   only reading with an operational table behind it. Its coordination work
 *   is real: without a common scale, energy-safety decisions track the
 *   salience of a hazard (a reactor accident is memorable; particulate
 *   emissions are not) rather than its magnitude. Its extractive work is also
 *   real and is distributed asymmetrically: chronic fossil mortality is
 *   entered at full weight, which is the strongest argument in the table for
 *   retiring coal, while a reactor accident is entered at its
 *   probability-weighted value, which is the weakest argument in the table
 *   against nuclear. The same arithmetic that protects the downwind
 *   population suppresses the coal workforce and discounts the nuclear host
 *   community's worst case. The claimed type is tangled_rope because both
 *   functions are genuine and both are enforced; the metrics are authored
 *   independently of that claim.
 *
 * KEY AGENTS:
 *   - energy_regulatory_bodies: agenda setter (institutional/constrained) - administers the acceptable-risk thresholds and cannot easily abandon the metric once codified
 *   - risk_assessment_community: agenda setter and beneficiary (analytical/analytical) - builds the mortality conversion tables and draws authority from their use
 *   - nuclear_power_operators: beneficiary (organized/constrained) - receives the legitimacy transfer produced by probability-discounting its worst outcomes
 *   - air_pollution_exposed_population: beneficiary (powerless/constrained) - has its chronic mortality weighted at full value without a seat at the table
 *   - coal_generating_utilities: payer (powerful/constrained) - bears the regulatory consequence of scoring worst on the table
 *   - coal_mining_workforce: payer (moderate/trapped) - occupational deaths are both the harm and the argument for ending the industry that employs them
 *   - coal_dependent_communities: payer (powerless/trapped) - bears the pollution and the closure, controls neither
 *   - nuclear_host_communities: payer (moderate/constrained) - bears a tail that the expectation renders small
 *   - catastrophic_tail_advocates: excluded (analytical/analytical) - would object that distributional shape is not a number in the column
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(acceptable_risk_energy__expected_value_dominant, 0.58).
domain_priors:suppression_score(acceptable_risk_energy__expected_value_dominant, 0.69).
domain_priors:theater_ratio(acceptable_risk_energy__expected_value_dominant, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(acceptable_risk_energy__expected_value_dominant, extractiveness, 0.58).
narrative_ontology:constraint_metric(acceptable_risk_energy__expected_value_dominant, suppression_requirement, 0.69).
narrative_ontology:constraint_metric(acceptable_risk_energy__expected_value_dominant, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(acceptable_risk_energy__expected_value_dominant, accessibility_collapse, 0.42).
narrative_ontology:constraint_metric(acceptable_risk_energy__expected_value_dominant, resistance, 0.61).

% --- Constraint claim ---
narrative_ontology:constraint_claim(acceptable_risk_energy__expected_value_dominant, tangled_rope).
narrative_ontology:human_readable(acceptable_risk_energy__expected_value_dominant, "Mortality-per-TWh Expected-Value Acceptable-Risk Standard").
narrative_ontology:topic_domain(acceptable_risk_energy__expected_value_dominant, "risk_assessment/energy_policy/decision_theory").

domain_priors:requires_active_enforcement(acceptable_risk_energy__expected_value_dominant).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(acceptable_risk_energy__expected_value_dominant, '134922d9-ce19-456f-91d3-20f1e6598248').
narrative_ontology:cs_kernel_codification('134922d9-ce19-456f-91d3-20f1e6598248', formalized).
narrative_ontology:cs_authority_grounding('134922d9-ce19-456f-91d3-20f1e6598248', expertise).
narrative_ontology:cs_interpretation_layer_present('134922d9-ce19-456f-91d3-20f1e6598248').
narrative_ontology:cs_reading_relation('134922d9-ce19-456f-91d3-20f1e6598248', acceptable_risk_energy__catastrophic_tail_dominant, coexists_with).
narrative_ontology:cs_reading_relation('134922d9-ce19-456f-91d3-20f1e6598248', acceptable_risk_energy__option_value_preserving, influences).
narrative_ontology:cs_axiom('134922d9-ce19-456f-91d3-20f1e6598248', foundational, aggregate_expected_harm_is_the_acceptability_criterion).
narrative_ontology:cs_axiom_status(aggregate_expected_harm_is_the_acceptability_criterion, holdable).
narrative_ontology:cs_axiom_grounding('134922d9-ce19-456f-91d3-20f1e6598248', aggregate_expected_harm_is_the_acceptability_criterion, instrumental).
narrative_ontology:cs_axiom('134922d9-ce19-456f-91d3-20f1e6598248', foundational, mortality_per_twh_is_a_sufficient_common_scale).
narrative_ontology:cs_axiom_status(mortality_per_twh_is_a_sufficient_common_scale, holdable).
narrative_ontology:cs_axiom_grounding('134922d9-ce19-456f-91d3-20f1e6598248', mortality_per_twh_is_a_sufficient_common_scale, empirically_contingent).
narrative_ontology:cs_created_at('134922d9-ce19-456f-91d3-20f1e6598248', '').
narrative_ontology:cs_kernel_id(acceptable_risk_energy__expected_value_dominant, acceptable_risk_energy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(acceptable_risk_energy__expected_value_dominant, nuclear_power_operators).
narrative_ontology:constraint_beneficiary(acceptable_risk_energy__expected_value_dominant, air_pollution_exposed_population).
narrative_ontology:constraint_beneficiary(acceptable_risk_energy__expected_value_dominant, risk_assessment_community).
narrative_ontology:constraint_victim(acceptable_risk_energy__expected_value_dominant, coal_generating_utilities).
narrative_ontology:constraint_victim(acceptable_risk_energy__expected_value_dominant, coal_mining_workforce).
narrative_ontology:constraint_victim(acceptable_risk_energy__expected_value_dominant, coal_dependent_communities).
narrative_ontology:constraint_victim(acceptable_risk_energy__expected_value_dominant, nuclear_host_communities).
narrative_ontology:constraint_vindicates(acceptable_risk_energy__expected_value_dominant, mortality_per_twh_commensurability).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Adopt acceptable-risk thresholds and must defend them in rulemaking. They use mortality-per-TWh tables to compare reactor license renewals, coal emission limits, and renewable subsidy eligibility on one scale. Their exposure is procedural: a threshold that cannot survive a court challenge or a competing framing is withdrawn, so they need the metric to be simultaneously technically credible and publicly legible, and they cannot easily abandon it once it is embedded in code.
narrative_ontology:constraint_stakeholder(acceptable_risk_energy__expected_value_dominant, energy_regulatory_bodies, agenda_setter,
    institutional, generational, constrained, national).

% Builds the dose-response models, accident-frequency estimates, and mortality conversion tables the comparison runs on. Professional standing, grant funding, and advisory access depend on the commensurability premise holding: if hazards across pathways were not comparable on one scale, the tables would be a technical exercise without a client. They can critique the numbers from inside without leaving the framework.
narrative_ontology:constraint_stakeholder(acceptable_risk_energy__expected_value_dominant, risk_assessment_community, agenda_setter,
    analytical, biographical, analytical, global).
narrative_ontology:stakeholder_secondary_role(acceptable_risk_energy__expected_value_dominant, risk_assessment_community, beneficiary).

% Their worst outcomes are rare and enter the comparison at their probability-weighted value, which is small. The same tables that make coal look expensive make them look cheap, so they receive legitimacy and license-renewal advantage without having to argue that their tail is acceptable on its own terms. They remain bound by the same yardstick and cannot decline to be measured by it.
narrative_ontology:constraint_stakeholder(acceptable_risk_energy__expected_value_dominant, nuclear_power_operators, beneficiary,
    organized, generational, constrained, national).

% Lives downwind of combustion sources and carries chronic respiratory and cardiovascular harm. Under this comparison their mortality is counted at full weight, which is the strongest argument in the table for retiring coal. They do not sit at the table: the weighting is done on their behalf, and it would be done differently under a different aggregation rule.
narrative_ontology:constraint_stakeholder(acceptable_risk_energy__expected_value_dominant, air_pollution_exposed_population, beneficiary,
    powerless, biographical, constrained, regional).

% Bear the regulatory consequence of being the highest-mortality pathway on the table. Compliance costs, retirement schedules, and license to operate all track the published numbers. They contest the exposure estimates and can litigate, but they cannot exit the comparison: their plants are the reference case against which the other pathways are measured as safe.
narrative_ontology:constraint_stakeholder(acceptable_risk_energy__expected_value_dominant, coal_generating_utilities, payer,
    powerful, generational, constrained, national).

% Their occupational deaths and injuries are one of the inputs that make their own industry score badly. Retirement of the plants removes both the hazard and the job, and the compensation is decided elsewhere. Their exposure and their livelihood point in opposite directions, and they have little say in which one the metric is used to address.
narrative_ontology:constraint_stakeholder(acceptable_risk_energy__expected_value_dominant, coal_mining_workforce, payer,
    moderate, biographical, trapped, regional).

% Their tax base, employment, and local services are tied to the plants and mines the comparison marks for retirement. They also breathe the particulate matter the comparison counts, so the same number that justifies closure measures harm to them. They bear both sides and control neither.
narrative_ontology:constraint_stakeholder(acceptable_risk_energy__expected_value_dominant, coal_dependent_communities, payer,
    powerless, generational, trapped, regional).

% Accept an evacuated-radius hazard that the comparison prices at its probability. Their exposure is a low-probability, high-consequence event whose expected value is small, so under this rule their concern appears as a small number in a column. They receive employment and tax revenue from the plant and could not easily relocate the community that grew around it.
narrative_ontology:constraint_stakeholder(acceptable_risk_energy__expected_value_dominant, nuclear_host_communities, payer,
    moderate, generational, constrained, local).

% Would argue that a low-probability, high-magnitude event is not adequately represented by its expectation, and that a comparison ranking pathways by mean mortality can prefer a pathway whose worst case is unbounded. They are not seated in the rulemaking: the metric's construction admits probabilities and magnitudes but not distributional shape, so their objection appears as a request to change the units rather than as a number within them.
narrative_ontology:constraint_stakeholder(acceptable_risk_energy__expected_value_dominant, catastrophic_tail_advocates, excluded,
    analytical, civilizational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(acceptable_risk_energy__expected_value_dominant, nuclear_power_operators).
narrative_ontology:fixing_cost_class(acceptable_risk_energy__expected_value_dominant, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a single commensurable scale (mortality per terawatt-hour) so that regulators, grid planners, and insurers can compare heterogeneous energy hazards on one axis instead of case by case, which is otherwise impossible because chronic air pollution, mining accidents, and reactor accidents have entirely different signatures.
% TRANSFER_FUNCTION: Moves legitimacy and capital allocation away from high-mortality-per-TWh pathways (coal, and to a lesser degree oil and gas) toward low-mortality pathways (nuclear, wind, solar) by converting each pathway's harm into one comparable number; the same conversion transfers the burden of proof onto the suppressed pathway's workers and towns while discounting the tail borne by nuclear host communities.
% ABSENT_VOICES: Catastrophic-tail advocates and nuclear host communities would object that expected-value aggregation prices a low-probability, high-magnitude accident at its expectation and thereby erases the disutility of distributional shape; they are excluded because the metric admits probabilities and magnitudes but not shape. Coal-dependent communities would object that the harm measured in them is also the justification for closing their employer, but they appear in the proceeding only as exposure statistics.
% DISAPPEARANCE_RATIONALE: If the mortality-per-TWh comparison vanished overnight, regulators would lose cross-pathway comparability: coal retirement justifications, reactor license renewals, insurance underwriting, and subsidy eligibility would all have to be re-argued on incommensurable grounds. Allocation would shift toward whichever pathway holds the strongest political seat rather than the lowest expected mortality, and the downwind population would lose its only quantified argument.
% FOUNDING_PROBLEM: Energy-safety decisions had no defensible way to compare wildly different hazard profiles across pathways (chronic air pollution, mining accidents, rare reactor accidents), so requirements and portfolio choices were driven by the salience of a hazard rather than its magnitude.
% FOUNDING_PROBLEM_CORROBORATION: The risk-assessment community and the regulatory bodies attest the problem is still live, citing continued salience-driven allocation. Catastrophic-tail advocates and nuclear host communities attest the salience problem has merely been inverted: rare catastrophic hazards are now under-weighted rather than over-weighted. Independent decision-theory literature on expectation versus tail aversion corroborates that the dispute is structural rather than rhetorical; no party outside the beneficiary set attests that the current weighting is neutral.
narrative_ontology:disappearance_verdict(acceptable_risk_energy__expected_value_dominant, world_rearranges).
narrative_ontology:founding_problem_status(acceptable_risk_energy__expected_value_dominant, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(acceptable_risk_energy__expected_value_dominant, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(acceptable_risk_energy__expected_value_dominant, 'none', 1).
narrative_ontology:epsilon_provenance(acceptable_risk_energy__expected_value_dominant, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(acceptable_risk_energy__expected_value_dominant_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(acceptable_risk_energy__expected_value_dominant, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(acceptable_risk_energy__expected_value_dominant_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness 0.58: a substantial share of what the constraint does is transfer rather than measurement - it moves legitimacy between pathways on the strength of a conversion table whose attribution conventions (occupational versus public exposure, chronic versus accident, discounting of latent mortality) are choices. Suppression 0.69: the fossil pathway is not merely ranked low, it is scheduled for retirement, and the schedule is enforced through emission limits, licensing, and subsidy eligibility, so the constraint requires active enforcement rather than eliciting compliance. Theater 0.30: the dose-response models and mortality tables do real work, but a portion of the activity maintains the appearance of one unified scale across quantities measured quite differently. Accessibility collapse 0.42: the sibling readings remain thinkable and are held by real parties - what collapses is their institutional traction, not their conceivability. Resistance 0.61: litigation from the fossil seats plus objection from host communities and tail advocates. All three temporal series are authored on one shared grid (0, 6, 12, 18, 24, 30) so that no metric is backfilled from its end state at an earlier time point. The claim (tangled_rope) and the metrics are independent authored facts; the engine computes per-seat types from the structural data.
 *
 * PERSPECTIVAL GAP:
 *   From the regulatory and analytical seat the comparison looks like coordination: a common scale that lets heterogeneous hazards be ranked, which nobody could do case by case. From the coal-community seats the same scale looks like an externally administered verdict - the number that measures harm to them is also the number that closes their employer, and neither side of that is under their control. From the nuclear-host seat it looks like a discount applied to a catastrophe they would actually experience rather than expect. From the downwind seat it looks like the first time their harm has been counted at all. The engine computes these divergent per-seat results from power and exit data; the authored claim does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are declared where the metric's operation lowers the cost the agent bears: nuclear operators (tail priced at its probability), the downwind population (chronic mortality counted at full weight), and the assessment community (whose tables become the decision surface). Victims are declared where the metric's operation raises the cost the agent bears: coal utilities and their workforce and towns (the pathway is suppressed) and nuclear host communities (their tail is discounted). Exit options modulate within each group: the mining workforce and coal-dependent towns are trapped, so they sit nearer the target end than the utilities, which can litigate and are mobile in capital terms even though they cannot exit the comparison. No directionality overrides are authored: the beneficiary/victim declarations plus exit options already produce the correct ordering, and an override keyed to a power atom would smear across agents with genuinely different positions.
 *
 * MANDATROPHY ANALYSIS:
 *   Calling this a rope would accept the commensurability story and ignore that the suppression of one pathway is organized and enforced rather than incidental. Calling it a snare would ignore that the comparison solves a real problem nobody else solves: without it, hazard salience rather than hazard magnitude drives the portfolio, and the exposed downwind population has no quantified argument at all. The mandate is not atrophied - the founding problem (salience-driven risk regulation) is still live, which is why this is not a piton despite a theater ratio of 0.30 - but it is contested, because the same operator that fixes salience for chronic harm under-weights shape for catastrophic harm. The tangled_rope classification keeps both facts in view: a genuine coordination function and an asymmetric extraction running through the same structure.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_committer_structure,
    'This constraint is one reading of the acceptable_risk_energy kernel. Where exactly do the sibling readings diverge structurally from this one, and what would change if a sibling were adopted?',
    'Adjudicate the aggregation operator directly: present the same pathway-level harm distributions to all three readings and compare the resulting accept/reject decisions. The divergence is located in the mapping from a harm distribution to a scalar acceptability index - expectation here, a lexicographic catastrophic floor for tail-dominant, a diversification premium for option-preserving.',
    'Under tail-dominant, nuclear_power_operators would lose most of their legitimacy transfer and nuclear_host_communities would move to the center of the victim set; under option-preserving, cost would be spread across all pathways as an insurance premium and fossil suppression would be attenuated rather than eliminated. The tangled_rope classification could read as snare under the tail-dominant reading''s assessment of it.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_committer_structure, conceptual, 'Committer structure: this reading versus its siblings, and where the divergence sits.').

omega_variable(
    mortality_estimate_robustness,
    'Are the mortality-per-TWh figures for each pathway robust to estimation method - cohort epidemiology versus atmospheric modeling, occupational versus public exposure, accident attribution, discounting of latent chronic exposure?',
    'Multi-model comparison of pathway mortality estimates with pre-registered sensitivity analysis over attribution conventions, and replication of the pathway ranking under each convention.',
    'If the ranking is not robust, the metric''s apparent objectivity encodes the estimator''s assumptions, and the suppression of the fossil pathway would rest on an artifact rather than on measured harm.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(mortality_estimate_robustness, empirical, 'Whether the pathway ranking survives estimation-method variation.').

omega_variable(
    tail_discount_value_legitimacy,
    'Does probability-weighting a catastrophic accident correctly aggregate identical statistical lives, or does it erase a disutility that no expectation can capture - the difference between a diffuse chronic toll and a concentrated catastrophe?',
    'Test whether tail aversion is a stable preference under reflection (structured elicitation, cross-domain consistency), and compare regulatory domains that already use catastrophic floors rather than pure expectation (dam safety, aviation certification).',
    'If tail aversion is a genuine value rather than a cognitive error, this reading shifts from a coordinating analytic standard toward an extractive one with respect to nuclear host communities, and the tail-dominant sibling gains standing.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(tail_discount_value_legitimacy, preference, 'Whether the expectation operator aggregates or erases.').

omega_variable(
    fossil_suppression_justification,
    'Is the high suppression of the fossil pathway an extraction from coal-dependent communities, or the correct internalization of a harm previously externalized onto the downwind population?',
    'Full-cost accounting of both transfers: compare the transition support actually delivered to the coal workforce and dependent communities against the mortality reduction realized in exposed populations.',
    'If internalization dominates, the fossil-side agents are payers of a correct cost rather than victims of an administrative verdict and the constraint moves toward rope; if extraction dominates, it moves toward snare.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(fossil_suppression_justification, empirical, 'Whether fossil suppression is internalization or extraction.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(acceptable_risk_energy__expected_value_dominant, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(acce_tr_t0, acceptable_risk_energy__expected_value_dominant, theater_ratio, 0, 0.18).
narrative_ontology:measurement(acce_tr_t6, acceptable_risk_energy__expected_value_dominant, theater_ratio, 6, 0.2).
narrative_ontology:measurement(acce_tr_t12, acceptable_risk_energy__expected_value_dominant, theater_ratio, 12, 0.23).
narrative_ontology:measurement(acce_tr_t18, acceptable_risk_energy__expected_value_dominant, theater_ratio, 18, 0.25).
narrative_ontology:measurement(acce_tr_t24, acceptable_risk_energy__expected_value_dominant, theater_ratio, 24, 0.28).
narrative_ontology:measurement(acce_tr_t30, acceptable_risk_energy__expected_value_dominant, theater_ratio, 30, 0.3).

% Extraction over time
narrative_ontology:measurement(acce_be_t0, acceptable_risk_energy__expected_value_dominant, base_extractiveness, 0, 0.36).
narrative_ontology:measurement(acce_be_t6, acceptable_risk_energy__expected_value_dominant, base_extractiveness, 6, 0.41).
narrative_ontology:measurement(acce_be_t12, acceptable_risk_energy__expected_value_dominant, base_extractiveness, 12, 0.46).
narrative_ontology:measurement(acce_be_t18, acceptable_risk_energy__expected_value_dominant, base_extractiveness, 18, 0.5).
narrative_ontology:measurement(acce_be_t24, acceptable_risk_energy__expected_value_dominant, base_extractiveness, 24, 0.55).
narrative_ontology:measurement(acce_be_t30, acceptable_risk_energy__expected_value_dominant, base_extractiveness, 30, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(acce_su_t0, acceptable_risk_energy__expected_value_dominant, suppression_requirement, 0, 0.44).
narrative_ontology:measurement(acce_su_t6, acceptable_risk_energy__expected_value_dominant, suppression_requirement, 6, 0.51).
narrative_ontology:measurement(acce_su_t12, acceptable_risk_energy__expected_value_dominant, suppression_requirement, 12, 0.57).
narrative_ontology:measurement(acce_su_t18, acceptable_risk_energy__expected_value_dominant, suppression_requirement, 18, 0.62).
narrative_ontology:measurement(acce_su_t24, acceptable_risk_energy__expected_value_dominant, suppression_requirement, 24, 0.66).
narrative_ontology:measurement(acce_su_t30, acceptable_risk_energy__expected_value_dominant, suppression_requirement, 30, 0.69).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(acceptable_risk_energy__expected_value_dominant, information_standard).
narrative_ontology:affects_constraint(acceptable_risk_energy__expected_value_dominant, acceptable_risk_energy__catastrophic_tail_dominant).
narrative_ontology:affects_constraint(acceptable_risk_energy__expected_value_dominant, acceptable_risk_energy__option_value_preserving).

% DUAL FORMULATION NOTE:
% Kernel family decomposition of the acceptable-risk concept. This reading is the incumbent default and is upstream of its siblings in the sense that the tail-dominant and option-preserving readings are defined against it: both must argue within or against the expectation operator this reading installs. The three stories share a referent (the standing energy-safety arrangement) and differ on the aggregation operator, which changes the victim set and the beneficiary set rather than the existence of harm.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
