% ============================================================================
% CONSTRAINT STORY: commerce_clause_scope__intermediate_channels
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-29
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_commerce_clause_scope__intermediate_channels, []).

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
 *   constraint_id: commerce_clause_scope__intermediate_channels
 *   human_readable: Commerce Clause Scope (Intermediate Channels Reading)
 *   domain: constitutional_law/federalism/commerce_power
 *
 * SUMMARY:
 *   The Commerce Clause grants one power and every era of the Supreme Court
 *   has drawn its boundary differently. This constraint is the intermediate
 *   reading: federal authority reaches channels of interstate commerce,
 *   instrumentalities and persons or things in interstate commerce, and
 *   activities substantially affecting commerce, but the third prong is
 *   bounded by categorical limits. Non-economic local activity needs a
 *   jurisdictional element; aggregation is available only for economic
 *   activity; and no regulation may rest on a causal chain so attenuated that
 *   the commerce link becomes a rationalization. The reading is not a neutral
 *   midpoint. It keeps the New Deal aggregation machinery inside the economic
 *   sphere while preserving judicially enforceable exclusions outside it, and
 *   it assigns to courts the task of maintaining a distinction ('economic')
 *   that the regulated parties can neither control nor predict. Two
 *   structural facts drive everything below: the coordination function is
 *   genuine (a national market with one rulebook), and the extraction is
 *   asymmetric (authority and compliance costs move toward the federal
 *   government, and the check on that movement is administered by the same
 *   institution that gains from its expansion).
 *
 * KEY AGENTS:
 *   - federal_congress: agenda setter (institutional/constrained) - chooses the statutory characterization
 *   - supreme_court: agenda setter (institutional/constrained) - administers the categorical limits
 *   - regulated_economic_actors: payer (organized/constrained) - aggregated into a national market effect
 *   - state_governments: beneficiary and payer (institutional/constrained) - retains police power only outside the reach
 *   - intrastate_non_economic_individuals: beneficiary (powerless/constrained) - protected only while the characterization holds
 *   - interstate_market_participants: beneficiary (organized/constrained) - collects the uniform-rulebook benefit
 *   - civil_rights_remedy_claimants: payer and excluded (powerless/trapped) - denied a federal remedy under the limits
 *   - constitutional_law_scholars: observer (analytical/analytical) - records the coherence cost
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(commerce_clause_scope__intermediate_channels, 0.55).
domain_priors:suppression_score(commerce_clause_scope__intermediate_channels, 0.7).
domain_priors:theater_ratio(commerce_clause_scope__intermediate_channels, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(commerce_clause_scope__intermediate_channels, extractiveness, 0.55).
narrative_ontology:constraint_metric(commerce_clause_scope__intermediate_channels, suppression_requirement, 0.7).
narrative_ontology:constraint_metric(commerce_clause_scope__intermediate_channels, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(commerce_clause_scope__intermediate_channels, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(commerce_clause_scope__intermediate_channels, resistance, 0.5).

% --- Constraint claim ---
narrative_ontology:constraint_claim(commerce_clause_scope__intermediate_channels, tangled_rope).
narrative_ontology:human_readable(commerce_clause_scope__intermediate_channels, "Commerce Clause Scope (Intermediate Channels Reading)").
narrative_ontology:topic_domain(commerce_clause_scope__intermediate_channels, "constitutional_law/federalism/commerce_power").

domain_priors:requires_active_enforcement(commerce_clause_scope__intermediate_channels).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(commerce_clause_scope__intermediate_channels, '057169f9-8fec-4db9-a1d8-e9b5a124abc4').
narrative_ontology:cs_kernel_codification('057169f9-8fec-4db9-a1d8-e9b5a124abc4', fixed_text).
narrative_ontology:cs_authority_grounding('057169f9-8fec-4db9-a1d8-e9b5a124abc4', lineage).
narrative_ontology:cs_interpretation_layer_present('057169f9-8fec-4db9-a1d8-e9b5a124abc4').
narrative_ontology:cs_reading_relation('057169f9-8fec-4db9-a1d8-e9b5a124abc4', commerce_clause_scope__narrow_originalist, coexists_with).
narrative_ontology:cs_reading_relation('057169f9-8fec-4db9-a1d8-e9b5a124abc4', commerce_clause_scope__broad_effects_test, influences).
narrative_ontology:cs_axiom('057169f9-8fec-4db9-a1d8-e9b5a124abc4', foundational, categorical_limits_are_judicially_enforceable).
narrative_ontology:cs_axiom_status(categorical_limits_are_judicially_enforceable, holdable).
narrative_ontology:cs_axiom_grounding('057169f9-8fec-4db9-a1d8-e9b5a124abc4', categorical_limits_are_judicially_enforceable, conventional).
narrative_ontology:cs_axiom('057169f9-8fec-4db9-a1d8-e9b5a124abc4', foundational, noneconomic_local_conduct_exceeds_commerce_power).
narrative_ontology:cs_axiom_status(noneconomic_local_conduct_exceeds_commerce_power, holdable).
narrative_ontology:cs_axiom_grounding('057169f9-8fec-4db9-a1d8-e9b5a124abc4', noneconomic_local_conduct_exceeds_commerce_power, empirically_contingent).
narrative_ontology:cs_axiom('057169f9-8fec-4db9-a1d8-e9b5a124abc4', secondary, aggregation_confined_to_economic_classes).
narrative_ontology:cs_axiom_status(aggregation_confined_to_economic_classes, holdable).
narrative_ontology:cs_axiom_grounding('057169f9-8fec-4db9-a1d8-e9b5a124abc4', aggregation_confined_to_economic_classes, instrumental).
narrative_ontology:cs_reference_frame('057169f9-8fec-4db9-a1d8-e9b5a124abc4', bounded_economic_substantial_effects).
narrative_ontology:cs_drift_state('057169f9-8fec-4db9-a1d8-e9b5a124abc4', post_raich_nfib, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('057169f9-8fec-4db9-a1d8-e9b5a124abc4', '').
narrative_ontology:cs_kernel_id(commerce_clause_scope__intermediate_channels, commerce_clause_scope).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(commerce_clause_scope__intermediate_channels, interstate_market_participants).
narrative_ontology:constraint_beneficiary(commerce_clause_scope__intermediate_channels, state_governments).
narrative_ontology:constraint_beneficiary(commerce_clause_scope__intermediate_channels, intrastate_non_economic_individuals).
narrative_ontology:constraint_victim(commerce_clause_scope__intermediate_channels, regulated_economic_actors).
narrative_ontology:constraint_victim(commerce_clause_scope__intermediate_channels, civil_rights_remedy_claimants).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(commerce_clause_scope__intermediate_channels, state_governments).
narrative_ontology:constraint_vindicates(commerce_clause_scope__intermediate_channels, national_market_uniformity).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Enacts statutes that must be located inside one of the three prongs. It chooses the findings, the jurisdictional element, and the aggregation class, and each choice is a bid to have the regulated conduct characterized as economic or as a channel. It cannot exit the enumeration; it can only frame.
narrative_ontology:constraint_stakeholder(commerce_clause_scope__intermediate_channels, federal_congress, agenda_setter,
    institutional, generational, constrained, national).

% Administers the categorical limits: decides whether a regulated class is economic, whether aggregation is available, whether the causal chain is too attenuated. Its legitimacy rests on the appearance that these are principled distinctions rather than post-hoc characterizations, and it cannot abandon the review function without conceding the limits are nonjusticiable.
narrative_ontology:constraint_stakeholder(commerce_clause_scope__intermediate_channels, supreme_court, agenda_setter,
    institutional, generational, constrained, national).

% Farms, firms, and households whose wholly local activity is aggregated into a national market effect and thereby regulated. They bear compliance costs, criminal exposure, and the cost of litigating a characterization they do not control. Exit from the regulated market is unavailable; the realistic options are compliance, restructuring, or litigation over whether the activity is economic.
narrative_ontology:constraint_stakeholder(commerce_clause_scope__intermediate_channels, regulated_economic_actors, payer,
    organized, biographical, constrained, national).

% Keep general police power over family law, criminal law, and education where the federal power does not reach, and lose it to preemption wherever the subject is labeled economic or a channel of commerce. Their autonomy is real but is decided by characterization in federal court rather than by their own choice.
narrative_ontology:constraint_stakeholder(commerce_clause_scope__intermediate_channels, state_governments, beneficiary,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(commerce_clause_scope__intermediate_channels, state_governments, payer).

% Possess a firearm near a school, grow medicine at home, or otherwise act locally in ways a court may call non-economic. The exclusion protects them only if they can afford to be the test case, and it disappears the moment the conduct is characterized as economic or attached to a jurisdictional element.
narrative_ontology:constraint_stakeholder(commerce_clause_scope__intermediate_channels, intrastate_non_economic_individuals, beneficiary,
    powerless, biographical, constrained, local).

% Firms that sell across state lines and rely on one uniform rulebook rather than fifty. They collect the coordination benefit: no state can set a conflicting standard, and one compliance regime travels with the goods. They are also within reach of the power they benefit from, so benefit and exposure come from the same clause.
narrative_ontology:constraint_stakeholder(commerce_clause_scope__intermediate_channels, interstate_market_participants, beneficiary,
    organized, biographical, constrained, national).

% Sought a federal civil remedy grounded in the commerce power for conduct a state court would not remedy, and were told the regulated conduct was non-economic and local. They would argue the substantial-effects prong covers the class; they are not seated in the doctrinal conversation that fixes where the line falls.
narrative_ontology:constraint_stakeholder(commerce_clause_scope__intermediate_channels, civil_rights_remedy_claimants, payer,
    powerless, biographical, trapped, national).
narrative_ontology:stakeholder_secondary_role(commerce_clause_scope__intermediate_channels, civil_rights_remedy_claimants, excluded).

% Document that the categorical distinctions do not predict outcomes, and that the 'economic' label is doing the work of a policy judgment. They neither collect from nor pay the constraint, but they are the record of its coherence cost.
narrative_ontology:constraint_stakeholder(commerce_clause_scope__intermediate_channels, constitutional_law_scholars, observer,
    analytical, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(commerce_clause_scope__intermediate_channels, federal_congress).
narrative_ontology:fixing_cost_class(commerce_clause_scope__intermediate_channels, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a single national market by allocating authority over transactions that cross jurisdictions: it prevents state protectionism and races to the bottom, supplies uniform rules for interstate exchange, and lets one regulatory decision replace fifty conflicting ones.
% TRANSFER_FUNCTION: Moves regulatory authority upward from states and individuals to the federal government, and within that move redistributes compliance burdens across a class by aggregating individually trivial conduct into a national market effect.
% ABSENT_VOICES: Two. The broad-effects claimants whose injuries were held beyond the commerce power (civil rights remedy seekers; medical cannabis users under a different characterization) would argue the substantial-effects prong already covers them, and are excluded from the conversation entirely. The narrow originalists would argue the power reaches only trade crossing state lines and that the 'economic' label is a license rather than a limit; they are in the conversation but never commanding.
% DISAPPEARANCE_RATIONALE: Federal statutes built on the commerce power cover labor, environmental, drug, securities, civil rights, and health law. If the power and its limits vanished overnight, the federal code would lose its principal jurisdictional foundation, states would resume authority they have not exercised in decades, and regulated parties would face fifty regimes instead of one. The limits' disappearance alone would rearrange outcomes: Morrison and Lopez defendants would be reached by federal law.
% FOUNDING_PROBLEM: Under the Articles of Confederation the states set conflicting commercial rules, taxed each other's goods, and competed for advantage, producing a fragmented market and a collective-action trap no state could exit alone.
% FOUNDING_PROBLEM_CORROBORATION: Federal authority attests the problem is live for national economic questions and that uniform regulation remains necessary. State governments and regulated parties attest the problem is long solved for most subjects and that current reach is a characterization exercise rather than market repair. No party outside the benefiting set attests that the non-economic extension is required by the founding problem; the Court's own inconsistent applications (gun possession excluded, home-grown cannabis included) are the outside evidence.
narrative_ontology:disappearance_verdict(commerce_clause_scope__intermediate_channels, world_rearranges).
narrative_ontology:founding_problem_status(commerce_clause_scope__intermediate_channels, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(commerce_clause_scope__intermediate_channels, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(commerce_clause_scope__intermediate_channels, 'none', 1).
narrative_ontology:epsilon_provenance(commerce_clause_scope__intermediate_channels, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(commerce_clause_scope__intermediate_channels_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(commerce_clause_scope__intermediate_channels, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(commerce_clause_scope__intermediate_channels_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.55. Under this reading almost all economic activity is reachable through aggregation (Raich reaches home-grown cannabis by calling it economic), while purely local non-economic conduct is excluded (Lopez, Morrison). A real limit and a broad power at once puts epsilon above the rope range and below the snare range. Suppression is 0.70: the power is federal and supreme, state law is preempted, and resistance is answered by federal courts rather than by exit. Theater is 0.45: the categorical tests characterize outcomes the statute's political salience largely predicts - the five-factor analysis did not save the VAWA remedy and did not condemn the cannabis garden. Accessibility collapse is 0.55: doctrinal alternatives stay live (both siblings are held by sitting coalitions) while practical exit from the regulated market does not exist. Resistance is 0.50: states, litigants, and dissenting justices press the line in both directions. The measurement grid is one shared grid of six points from 1937 to 2012: New Deal settlement (0), Wickard (6), the civil rights expansion (12), Lopez and Morrison (18), Raich (24), NFIB (30). Every tracked metric carries a value at every point. base_extractiveness traces expansion, contraction, and re-expansion. theater_ratio is highest in the Lopez era because the formal test was most explicit exactly where it most visibly failed to constrain. suppression_requirement tracks federal enforcement capacity rather than doctrine alone, which is why it does not dip as sharply as extractiveness at the Lopez points.
 *
 * PERSPECTIVAL GAP:
 *   From the federal seat the arrangement is a coordination success: one market, one rulebook, and a judicial check that keeps the power honest. From the state seat the same structure is a ratchet - expansions are absorbed and contractions are temporary, because the 'economic' label is elastic. From the regulated actor's seat the doctrine is a lottery over characterization: identical conduct can be local and non-economic or economic and aggregated depending on how the class and the findings are drafted. From the excluded claimant's seat the limits are the injury, not the protection. The engine computes these seats from the same structural data; the divergence is the measurement, not an error.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are the seats that collect: interstate market participants (uniform rules), state governments (retained police power over family law, criminal law, education), and intrastate non-economic individuals (the exclusion itself). Victims are the seats that bear the cost: regulated economic actors, whose local conduct is aggregated and regulated, and civil rights remedy claimants, denied a federal remedy precisely because the limits held. Congress and the Court are agenda setters, not beneficiaries: they administer the structure and draw authority from its stability rather than collecting from its extraction. No directionality overrides are authored, because overrides are keyed to power atoms and every institutional seat here (Congress, the Court, the states) shares the same atom while occupying opposed positions; an override would misassign at least two of them.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether this is coordination with extraction (tangled rope) or extraction wearing a coordination story (snare). The answer is not tuned; it follows from the structural data. The coordination function is real and has an outside corroborator: the founding-era market fragmentation no state could solve alone. The extraction is also real and asymmetric: authority and compliance costs flow one direction, and the limits meant to check the flow are administered by the body that benefits from its expansion. The intermediate reading is specifically the position that both claims are true at once, which is the tangled-rope structure. If the economic/non-economic distinction were shown to be nonjusticiable (see the omega), the coordination story would become cover and the classification would move toward snare; if the limits were shown stable and predictable, extraction would be bounded enough to move toward rope. The measurements do not resolve it: theater_ratio is 0.45, neither 0.15 nor 0.8.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_identity,
    'This constraint is one reading of kernel commerce_clause_scope. Which structural element do the sibling readings differ on, and what would change if a sibling were adopted?',
    'Compare this constraint against commerce_clause_scope__narrow_originalist and commerce_clause_scope__broad_effects_test on the same referent: the reach of the enumerated power over intrastate activity.',
    'Adopting narrow_originalist would collapse the substantial-effects prong and with it most of the federal regulatory code: extractiveness would fall sharply and federal suppression with it. Adopting broad_effects_test would delete the justiciable limits: extractiveness and suppression would rise while theater_ratio would fall, because the doctrine would stop pretending to constrain.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_identity, conceptual, 'Kernel committer structure: this is the intermediate_channels reading of commerce_clause_scope; siblings narrow_originalist and broad_effects_test differ at the justiciability of the categorical limits.').

omega_variable(
    economic_category_stability,
    'Can courts reliably distinguish economic from non-economic activity, or does the distinction collapse into post-hoc characterization of the outcome?',
    'Code every commerce-power holding by regulated subject, stated characterization, and outcome. If outcome is predicted by subject-matter salience rather than by the stated category, the distinction is not doing the work the reading assigns it.',
    'If unstable, the limiting principles are performative and extraction is bounded only by judicial discretion: the coordination story becomes cover and the classification moves toward snare.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(economic_category_stability, empirical, 'Whether the economic/non-economic line is judicially administrable.').

omega_variable(
    aggregation_scope,
    'Does aggregation over a class convert non-economic conduct into economic activity by definition, and if so is any limit on aggregation left?',
    'Test cases non-economic in isolation but aggregated: home-grown medicine, personal firearm possession, intimate violence. Raich answered ''economic'' for the first; Lopez and Morrison answered ''non-economic'' for the second and third.',
    'If aggregation is available whenever the class as a whole has a market effect, the non-economic exclusion survives only where no market exists at all, and this reading converges on broad_effects_test.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(aggregation_scope, conceptual, 'Whether the aggregation rule can be cabined to economic classes.').

omega_variable(
    channel_prong_as_limit,
    'Are the channels and instrumentalities prongs limits on the substantial-effects power, or independent authorizations that bypass the limiting principles?',
    'Statutory drafting analysis: if Congress can always attach a jurisdictional element placing conduct in a channel, the non-economic exclusion is optional rather than categorical.',
    'If the channel prong is an independent authorization, the categorical limits constrain only statutes drafted without a jurisdictional element, and the reading''s protection is a drafting convention rather than a constitutional limit.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(channel_prong_as_limit, conceptual, 'Whether the first two prongs absorb the third.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(commerce_clause_scope__intermediate_channels, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(comm_tr_t0, commerce_clause_scope__intermediate_channels, theater_ratio, 0, 0.18).
narrative_ontology:measurement(comm_tr_t6, commerce_clause_scope__intermediate_channels, theater_ratio, 6, 0.22).
narrative_ontology:measurement(comm_tr_t12, commerce_clause_scope__intermediate_channels, theater_ratio, 12, 0.28).
narrative_ontology:measurement(comm_tr_t18, commerce_clause_scope__intermediate_channels, theater_ratio, 18, 0.55).
narrative_ontology:measurement(comm_tr_t24, commerce_clause_scope__intermediate_channels, theater_ratio, 24, 0.5).
narrative_ontology:measurement(comm_tr_t30, commerce_clause_scope__intermediate_channels, theater_ratio, 30, 0.45).

% Extraction over time
narrative_ontology:measurement(comm_be_t0, commerce_clause_scope__intermediate_channels, base_extractiveness, 0, 0.32).
narrative_ontology:measurement(comm_be_t6, commerce_clause_scope__intermediate_channels, base_extractiveness, 6, 0.52).
narrative_ontology:measurement(comm_be_t12, commerce_clause_scope__intermediate_channels, base_extractiveness, 12, 0.68).
narrative_ontology:measurement(comm_be_t18, commerce_clause_scope__intermediate_channels, base_extractiveness, 18, 0.44).
narrative_ontology:measurement(comm_be_t24, commerce_clause_scope__intermediate_channels, base_extractiveness, 24, 0.52).
narrative_ontology:measurement(comm_be_t30, commerce_clause_scope__intermediate_channels, base_extractiveness, 30, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(comm_su_t0, commerce_clause_scope__intermediate_channels, suppression_requirement, 0, 0.45).
narrative_ontology:measurement(comm_su_t6, commerce_clause_scope__intermediate_channels, suppression_requirement, 6, 0.62).
narrative_ontology:measurement(comm_su_t12, commerce_clause_scope__intermediate_channels, suppression_requirement, 12, 0.78).
narrative_ontology:measurement(comm_su_t18, commerce_clause_scope__intermediate_channels, suppression_requirement, 18, 0.72).
narrative_ontology:measurement(comm_su_t24, commerce_clause_scope__intermediate_channels, suppression_requirement, 24, 0.71).
narrative_ontology:measurement(comm_su_t30, commerce_clause_scope__intermediate_channels, suppression_requirement, 30, 0.7).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(commerce_clause_scope__intermediate_channels, enforcement_mechanism).
narrative_ontology:affects_constraint(commerce_clause_scope__intermediate_channels, commerce_clause_scope__narrow_originalist).
narrative_ontology:affects_constraint(commerce_clause_scope__intermediate_channels, commerce_clause_scope__broad_effects_test).

% DUAL FORMULATION NOTE:
% The commerce_clause_scope kernel emits three constraints from one text. This reading shares the substantial-effects prong with broad_effects_test and shares a commitment to enforceable limits with narrow_originalist, so its epsilon sits between them: it reaches most economic activity while excluding non-economic local conduct. The three stories are a family; none is a measurement parameter of another.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
