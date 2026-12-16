% ============================================================================
% CONSTRAINT STORY: federation_membership_treaty__subsidiarity_balance
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_federation_membership_treaty__subsidiarity_balance, []).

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
 *   constraint_id: federation_membership_treaty__subsidiarity_balance
 *   human_readable: Proportionality-Bounded Free Movement within a Federation
 *   domain: political_economy/federalism/migration_policy
 *
 * SUMMARY:
 *   A federation of states guarantees free movement of citizens across
 *   internal borders, but the guarantee is bounded: restrictions are
 *   permitted for public policy, public security, public health and, in
 *   judicial practice, for the protection of welfare systems and the
 *   requirement that a person have sufficient resources. The arrangement
 *   coordinates a real problem (labor matching, portability of social
 *   insurance, family life across borders) while allocating its costs
 *   unevenly: the mobile person carries the burden of documentation and of
 *   proving they are not a charge, while receiving-state employers and
 *   welfare administrations collect the contributions and control access. The
 *   constraint is claimed as tangled_rope and the metrics are authored
 *   independently of that claim.
 *
 * KEY AGENTS:
 *   - member_state_authorities: agenda setter (institutional/constrained) â administer residence, verify resources, order removals
 *   - court_of_justice: agenda setter (institutional/analytical) â sets the proportionality standard binding both states and individuals
 *   - host_state_employers: beneficiary (organized/arbitrage) â draw on the federation labor pool without permit costs
 *   - national_welfare_administrations: beneficiary (institutional/constrained) â collect contributions while applying resource and residence tests
 *   - mobile_union_workers: payer (moderate/constrained) â carry documentation, tax and partial portability
 *   - economically_inactive_migrants: payer (powerless/trapped) â non-workers facing resource and insurance tests
 *   - frontier_commuters: payer (moderate/constrained) â split between two jurisdictions' entitlement rules
 *   - third_country_nationals: excluded (powerless/trapped) â inside the space, outside the mobility regime
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(federation_membership_treaty__subsidiarity_balance, 0.52).
domain_priors:suppression_score(federation_membership_treaty__subsidiarity_balance, 0.55).
domain_priors:theater_ratio(federation_membership_treaty__subsidiarity_balance, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(federation_membership_treaty__subsidiarity_balance, extractiveness, 0.52).
narrative_ontology:constraint_metric(federation_membership_treaty__subsidiarity_balance, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(federation_membership_treaty__subsidiarity_balance, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(federation_membership_treaty__subsidiarity_balance, accessibility_collapse, 0.42).
narrative_ontology:constraint_metric(federation_membership_treaty__subsidiarity_balance, resistance, 0.48).

% --- Constraint claim ---
narrative_ontology:constraint_claim(federation_membership_treaty__subsidiarity_balance, tangled_rope).
narrative_ontology:human_readable(federation_membership_treaty__subsidiarity_balance, "Proportionality-Bounded Free Movement within a Federation").
narrative_ontology:topic_domain(federation_membership_treaty__subsidiarity_balance, "political_economy/federalism/migration_policy").

domain_priors:requires_active_enforcement(federation_membership_treaty__subsidiarity_balance).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(federation_membership_treaty__subsidiarity_balance, '55d40ece-3517-4cf3-8372-5e7e743b5bb0').
narrative_ontology:cs_kernel_codification('55d40ece-3517-4cf3-8372-5e7e743b5bb0', fixed_text).
narrative_ontology:cs_authority_grounding('55d40ece-3517-4cf3-8372-5e7e743b5bb0', distributed).
narrative_ontology:cs_reading_relation('55d40ece-3517-4cf3-8372-5e7e743b5bb0', federation_membership_treaty__integration_primary, coexists_with).
narrative_ontology:cs_reading_relation('55d40ece-3517-4cf3-8372-5e7e743b5bb0', federation_membership_treaty__sovereignty_primary, influences).
narrative_ontology:cs_axiom('55d40ece-3517-4cf3-8372-5e7e743b5bb0', foundational, proportionality_conditions_all_mobility_restriction).
narrative_ontology:cs_axiom_status(proportionality_conditions_all_mobility_restriction, holdable).
narrative_ontology:cs_axiom_grounding('55d40ece-3517-4cf3-8372-5e7e743b5bb0', proportionality_conditions_all_mobility_restriction, conventional).
narrative_ontology:cs_axiom('55d40ece-3517-4cf3-8372-5e7e743b5bb0', foundational, legitimate_national_interest_is_a_valid_limiting_ground).
narrative_ontology:cs_axiom_status(legitimate_national_interest_is_a_valid_limiting_ground, holdable).
narrative_ontology:cs_axiom_grounding('55d40ece-3517-4cf3-8372-5e7e743b5bb0', legitimate_national_interest_is_a_valid_limiting_ground, deontological).
narrative_ontology:cs_reference_frame('55d40ece-3517-4cf3-8372-5e7e743b5bb0', proportionality_bounded_mobility_right).
narrative_ontology:cs_drift_state('55d40ece-3517-4cf3-8372-5e7e743b5bb0', post_enlargement_conditionality_era, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('55d40ece-3517-4cf3-8372-5e7e743b5bb0', '').
narrative_ontology:cs_kernel_id(federation_membership_treaty__subsidiarity_balance, federation_membership_treaty).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(federation_membership_treaty__subsidiarity_balance, host_state_employers).
narrative_ontology:constraint_beneficiary(federation_membership_treaty__subsidiarity_balance, national_welfare_administrations).
narrative_ontology:constraint_victim(federation_membership_treaty__subsidiarity_balance, mobile_union_workers).
narrative_ontology:constraint_victim(federation_membership_treaty__subsidiarity_balance, economically_inactive_migrants).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(federation_membership_treaty__subsidiarity_balance, frontier_commuters).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Home-affairs and labor ministries administer the residence regime: they register arrivals, verify employment or sufficient resources, issue or refuse residence documents, and can order removal on public-policy or public-security grounds. They are bound by the treaty and by court rulings, but they keep discretion over how much proof to demand and how to treat borderline cases. Their horizon is generational: they are managing welfare systems and labor markets that outlast any individual arrival.
narrative_ontology:constraint_stakeholder(federation_membership_treaty__subsidiarity_balance, member_state_authorities, agenda_setter,
    institutional, generational, constrained, national).

% Reviews national measures against the treaty standard and decides what counts as proportionate. It has built the operative doctrines: the sufficient-resources test, the habitual-residence reasoning for benefits, and the line between workers and economically inactive citizens. Its rulings bind both the member states and the individuals who litigate, though it decides only the cases that reach it.
narrative_ontology:constraint_stakeholder(federation_membership_treaty__subsidiarity_balance, court_of_justice, agenda_setter,
    institutional, generational, analytical, continental).

% Recruit from the whole federation labor pool without work-permit costs or sponsorship duties. They gain a ready supply of workers and can shift hiring across borders as demand changes, while the registration and residence paperwork falls on the workers themselves. They do not administer the regime and are rarely party to removal decisions.
narrative_ontology:constraint_stakeholder(federation_membership_treaty__subsidiarity_balance, host_state_employers, beneficiary,
    organized, biographical, arbitrage, continental).

% Protect social-insurance, housing and benefit budgets. They collect contributions from mobile workers while applying the resource and habitual-residence tests that decide who may stay and who may claim. They have an interest in keeping contributors and limiting claims, and they hold the practical power to grant or withhold access.
narrative_ontology:constraint_stakeholder(federation_membership_treaty__subsidiarity_balance, national_welfare_administrations, beneficiary,
    institutional, generational, constrained, national).

% Cross borders for employment, then must register, document employment or resources, and preserve residence status through job loss, illness or family change. They pay taxes and social insurance in the host state and often find benefits and pension rights only partly portable. Return is possible but costly: lost wages, lost seniority, and children uprooted from school.
narrative_ontology:constraint_stakeholder(federation_membership_treaty__subsidiarity_balance, mobile_union_workers, payer,
    moderate, biographical, constrained, continental).

% Students, family carers, people with disabilities, jobseekers, and those who lost work: they must show comprehensive sickness insurance and sufficient resources or face removal. Their family life and self-conception may be located in the host state with no practical return. They depend on the same administration that can terminate their stay.
narrative_ontology:constraint_stakeholder(federation_membership_treaty__subsidiarity_balance, economically_inactive_migrants, payer,
    powerless, biographical, trapped, national).

% Live in one member state and work in another; taxes, family allowances and social benefits are split between two jurisdictions with different rules. They are formally mobile but practically bound to the border they cross, and frequently fall between the entitlement rules of both states.
narrative_ontology:constraint_stakeholder(federation_membership_treaty__subsidiarity_balance, frontier_commuters, payer,
    moderate, biographical, constrained, regional).

% Live inside the federation space under national immigration law rather than the mobility regime, though their status is often tied to a union-citizen family member. They would argue for portable, person-based rights, but they have no seat in the treaty's proportionality settlement; their position depends on how member states read family rights.
narrative_ontology:constraint_stakeholder(federation_membership_treaty__subsidiarity_balance, third_country_nationals, excluded,
    powerless, biographical, trapped, local).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(federation_membership_treaty__subsidiarity_balance, diffuse).
narrative_ontology:fixing_cost_class(federation_membership_treaty__subsidiarity_balance, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Establishes a shared legal space in which labor, services and people can cross member-state borders without losing rights: mutual recognition of qualifications, portability of social insurance, and one common set of residence conditions replace twenty-seven separate permit systems.
% TRANSFER_FUNCTION: Moves labor, tax and social-insurance contributions from mobile workers and their home regions toward host-state employers and welfare systems, and moves administrative burden, documentary risk and legal uncertainty onto the people who exercise mobility.
% ABSENT_VOICES: Third-country nationals and irregular residents who live inside the same space but outside the mobility regime, and the non-mobile residents of sending regions who bear the costs of labor outflow. They would press for broader portability and for a floor of rights that does not depend on economic activity, but they hold no seat in the proportionality dialogue.
% DISAPPEARANCE_RATIONALE: Without the free-movement framework, work authorization would revert to bilateral deals or national permits; receiving-state labor markets would tighten, sending regions would lose remittance flows, social security would cease to be portable, and millions of citizens living outside their state of nationality would face regularization or return. The administrative apparatus of registration, verification and removal would not vanish but reconfigure around national borders.
% FOUNDING_PROBLEM: Post-war European reconstruction needed mobile labor, and peace required a durable settlement among states whose borders had repeatedly been fought over; the single market required factor mobility across them.
% FOUNDING_PROBLEM_CORROBORATION: Commission and Court materials from inside the institutional apparatus attest the mobility problem is live, citing labor shortages and demographic aging. Independent legal scholars, sending-region trade unions and migrant advocacy groups attest that the balance has shifted from mobility toward conditionality, pointing to resource tests and welfare-access restrictions. Member-state governments attest the opposite. No single outside seat resolves this; the disagreement is itself the finding.
narrative_ontology:disappearance_verdict(federation_membership_treaty__subsidiarity_balance, world_rearranges).
narrative_ontology:founding_problem_status(federation_membership_treaty__subsidiarity_balance, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(federation_membership_treaty__subsidiarity_balance, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(federation_membership_treaty__subsidiarity_balance, 'none', 1).
narrative_ontology:epsilon_provenance(federation_membership_treaty__subsidiarity_balance, 0.52, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(federation_membership_treaty__subsidiarity_balance_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(federation_membership_treaty__subsidiarity_balance, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(federation_membership_treaty__subsidiarity_balance_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate (0.52 at interval end) and rising: the mobility right is real, but the conditions attached to it have tightened, and the burden of satisfying them falls on the individual. Suppression is somewhat higher (0.55) because the arrangement does not require coercion against mobility in general; it works through conditionality, documentary requirements and the threat of removal, which narrow conduct without shutting it down. Accessibility collapse is comparatively low (0.42): alternatives (return, national permits, family-based routes, irregularity) persist, which is why the constraint is not a pure extraction. Resistance (0.48) is moderate, since both the restriction side and the mobility side litigate continuously, and neither prevails. Theater is low-to-moderate (0.30): the portability machinery is functional, but some verification activity is symbolic, checking paperwork that has little to do with actual burden on the public purse. The measurement series share one time grid so no metric is carried forward from a different interval.
 *
 * PERSPECTIVAL GAP:
 *   From the member-state administration's seat the same regime is a welfare safeguard and a legitimate exercise of national competence; from the employer's seat it is a labor supply channel; from the inactive migrant's seat it is a removal threat contingent on paperwork. These are not different opinions about an identical object but different positions in one structure, and the engine computes them separately rather than averaging. The court's seat diverges again: it sees the full doctrinal structure and can be both the author of the resource test and the source of its limits.
 *
 * DIRECTIONALITY LOGIC:
 *   Host-state employers and welfare administrations are declared beneficiaries because they collect labor, contributions and the power to select, and bear little of the administrative risk. Mobile workers and economically inactive migrants are declared victims because their residence is conditional on evidence they must produce and on decisions they cannot control, and they pay in labor and contributions while receiving partial portability. Member-state authorities and the court sit outside the beneficiary/victim arrays: they set and enforce the rules rather than collect from them, so their directionality comes from the canonical fallback rather than from declaration. Frontier commuters and third-country nationals are named as seats without entering the declared arrays; the former are constrained payers, the latter excluded entirely. The derivation therefore produces a spread rather than a binary split, which matches the graduated structure of this reading.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding mandate (mobile labor and post-war settlement) is not dead; labor shortages and demographic aging keep the mobility half live. But the welfare-protection half has expanded well beyond the original problem, and parts of the machinery now run to defend budgets rather than to coordinate movement. Classifying the constraint as tangled rope rather than rope keeps the coordination function visible; classifying it as tangled rope rather than snare keeps the genuine portability and family rights visible. The mandatrophy question is therefore genuinely contested rather than resolved by metric: the arrangement is neither pure function nor pure extraction, and the proportionality standard is what keeps it from settling into either.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    proportionality_standard_indeterminacy,
    'Is proportionality a genuine limiting constraint on member-state restrictions, or a standard elastic enough to ratify whatever restriction the reviewing body prefers?',
    'Compare outcomes across domains: whether similarly situated people receive similar scrutiny under resource tests, public-policy removals and welfare-access decisions; track reversal rates and the divergence between national courts and the federation court.',
    'If elastic, this reading collapses toward whichever sibling its reviewer favors and the middle position is rhetorical; if genuine, it is a stable structural position with its own Îµ.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(proportionality_standard_indeterminacy, conceptual, 'Whether proportionality binds or merely describes the balance between mobility and national interest.').

omega_variable(
    mobility_subject_worker_vs_person,
    'Is the right-bearing subject the economically active worker or the citizen as such?',
    'Examine who in fact retains residence when not working (students, carers, disabled people, jobseekers) through case outcomes and administrative statistics.',
    'If the worker is the real subject, the beneficiary/victim split tracks labor-market position and the inactive seats are near the full-target end; if the person is the subject, the resource tests are a broader extractive class.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(mobility_subject_worker_vs_person, conceptual, 'Whether the mobility right attaches to economic activity or to citizenship status.').

omega_variable(
    fiscal_impact_direction,
    'Do mobile citizens net contribute to host welfare systems or net draw from them?',
    'Administrative tax and benefit microdata disaggregated by age, employment status and duration of stay; existing studies disagree partly because they use different comparison groups.',
    'If net contribution, welfare-access restrictions are extraction from payers; if net draw, they are closer to protection of a coordination cost, and suppression moves toward the beneficiary end.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(fiscal_impact_direction, empirical, 'Direction of the fiscal transfer between mobile citizens and host welfare systems.').

omega_variable(
    kernel_reading_position,
    'This constraint is one reading (subsidiarity_balance) of the federation_membership_treaty kernel; how much of the authored structure is reading-dependent rather than kernel-fixed?',
    'Compare against the sibling readings generated from the same kernel (integration_primary, sovereignty_primary): they share the treaty referent but differ in where the burden of justification is placed and in who is counted as beneficiary or victim.',
    'The Îµ and the beneficiary/victim sets here are indexed to the subsidiarity reading. Under integration_primary the extractiveness and suppression of restrictions would read higher; under sovereignty_primary the extractiveness of unrestricted mobility for host communities would read higher. Agreement across readings on any element would mark it as kernel-level rather than reading-level.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_position, conceptual, 'Reading-relative structure of the federation membership kernel.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(federation_membership_treaty__subsidiarity_balance, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(fede_tr_t0, federation_membership_treaty__subsidiarity_balance, theater_ratio, 0, 0.16).
narrative_ontology:measurement(fede_tr_t6, federation_membership_treaty__subsidiarity_balance, theater_ratio, 6, 0.19).
narrative_ontology:measurement(fede_tr_t12, federation_membership_treaty__subsidiarity_balance, theater_ratio, 12, 0.22).
narrative_ontology:measurement(fede_tr_t18, federation_membership_treaty__subsidiarity_balance, theater_ratio, 18, 0.25).
narrative_ontology:measurement(fede_tr_t24, federation_membership_treaty__subsidiarity_balance, theater_ratio, 24, 0.28).
narrative_ontology:measurement(fede_tr_t30, federation_membership_treaty__subsidiarity_balance, theater_ratio, 30, 0.3).

% Extraction over time
narrative_ontology:measurement(fede_be_t0, federation_membership_treaty__subsidiarity_balance, base_extractiveness, 0, 0.34).
narrative_ontology:measurement(fede_be_t6, federation_membership_treaty__subsidiarity_balance, base_extractiveness, 6, 0.38).
narrative_ontology:measurement(fede_be_t12, federation_membership_treaty__subsidiarity_balance, base_extractiveness, 12, 0.43).
narrative_ontology:measurement(fede_be_t18, federation_membership_treaty__subsidiarity_balance, base_extractiveness, 18, 0.47).
narrative_ontology:measurement(fede_be_t24, federation_membership_treaty__subsidiarity_balance, base_extractiveness, 24, 0.5).
narrative_ontology:measurement(fede_be_t30, federation_membership_treaty__subsidiarity_balance, base_extractiveness, 30, 0.52).

% Suppression requirement over time
narrative_ontology:measurement(fede_su_t0, federation_membership_treaty__subsidiarity_balance, suppression_requirement, 0, 0.38).
narrative_ontology:measurement(fede_su_t6, federation_membership_treaty__subsidiarity_balance, suppression_requirement, 6, 0.42).
narrative_ontology:measurement(fede_su_t12, federation_membership_treaty__subsidiarity_balance, suppression_requirement, 12, 0.46).
narrative_ontology:measurement(fede_su_t18, federation_membership_treaty__subsidiarity_balance, suppression_requirement, 18, 0.49).
narrative_ontology:measurement(fede_su_t24, federation_membership_treaty__subsidiarity_balance, suppression_requirement, 24, 0.52).
narrative_ontology:measurement(fede_su_t30, federation_membership_treaty__subsidiarity_balance, suppression_requirement, 30, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(federation_membership_treaty__subsidiarity_balance, resource_allocation).
narrative_ontology:affects_constraint(federation_membership_treaty__subsidiarity_balance, federation_membership_treaty__integration_primary).
narrative_ontology:affects_constraint(federation_membership_treaty__subsidiarity_balance, federation_membership_treaty__sovereignty_primary).

% DUAL FORMULATION NOTE:
% Readings of the federation_membership_treaty kernel, decomposed per the epsilon-invariance principle: each reading is a separate constraint with its own Îµ, its own beneficiary/victim structure and its own stakeholders. The edges record family membership only.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
