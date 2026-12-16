% ============================================================================
% CONSTRAINT STORY: equal_protection_kernel__remedial_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-05
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_equal_protection_kernel__remedial_reading, []).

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
 *   constraint_id: equal_protection_kernel__remedial_reading
 *   human_readable: Narrowly Tailored Race-Conscious State Action (Remedial Reading of Equal Protection)
 *   domain: legal/political/educational
 *
 * SUMMARY:
 *   The Equal Protection Clause is a single persisting commitment that
 *   different parties read differently. This story is one reading: the clause
 *   permits race-conscious state action when it is narrowly tailored to a
 *   documented remedial purpose or to a compelling diversity interest. Within
 *   the reading, universities may weigh race as one factor among many, the
 *   state carries an affirmative obligation to build the record that
 *   justifies the measure, historically excluded groups collect the access,
 *   and rejected applicants who would have been admitted under a race-blind
 *   process bear the cost. The other readings of the same clause are separate
 *   constraints linked through the network, not folded in here: one reading,
 *   one epsilon.
 *
 * KEY AGENTS:
 *   - university_admissions_offices: agenda setter (institutional/constrained) - administers the plus factor and composes the class
 *   - state_remedial_documentation_authority: agenda setter (institutional/constrained) - owns the evidentiary record and the rebuttal of race-neutral alternatives
 *   - historically_excluded_applicant_groups: beneficiary (powerless/constrained) - collect access they do not administer
 *   - rejected_race_blind_qualified_applicants: payer (powerless/constrained) - bear the opportunity cost of the transfer
 *   - legacy_and_donor_preference_holders: beneficiary (powerful/arbitrage) - keep a preference the tailoring test does not reach
 *   - federal_narrow_tailoring_courts: analytical observer (institutional/analytical) - set the standard that decides survival
 *   - socioeconomically_disadvantaged_applicants_outside_racial_categories: excluded (powerless/constrained) - party to neither coalition
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(equal_protection_kernel__remedial_reading, 0.38).
domain_priors:suppression_score(equal_protection_kernel__remedial_reading, 0.55).
domain_priors:theater_ratio(equal_protection_kernel__remedial_reading, 0.44).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(equal_protection_kernel__remedial_reading, extractiveness, 0.38).
narrative_ontology:constraint_metric(equal_protection_kernel__remedial_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(equal_protection_kernel__remedial_reading, theater_ratio, 0.44).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(equal_protection_kernel__remedial_reading, accessibility_collapse, 0.42).
narrative_ontology:constraint_metric(equal_protection_kernel__remedial_reading, resistance, 0.66).

% --- Constraint claim ---
narrative_ontology:constraint_claim(equal_protection_kernel__remedial_reading, tangled_rope).
narrative_ontology:human_readable(equal_protection_kernel__remedial_reading, "Narrowly Tailored Race-Conscious State Action (Remedial Reading of Equal Protection)").
narrative_ontology:topic_domain(equal_protection_kernel__remedial_reading, "legal/political/educational").

domain_priors:requires_active_enforcement(equal_protection_kernel__remedial_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(equal_protection_kernel__remedial_reading, '0b1372e1-366b-41f3-b664-46dcfa1e17c6').
narrative_ontology:cs_kernel_codification('0b1372e1-366b-41f3-b664-46dcfa1e17c6', fixed_text).
narrative_ontology:cs_authority_grounding('0b1372e1-366b-41f3-b664-46dcfa1e17c6', lineage).
narrative_ontology:cs_interpretation_layer_present('0b1372e1-366b-41f3-b664-46dcfa1e17c6').
narrative_ontology:cs_reading_relation('0b1372e1-366b-41f3-b664-46dcfa1e17c6', equal_protection_kernel__colorblind_reading, forecloses).
narrative_ontology:cs_reading_relation('0b1372e1-366b-41f3-b664-46dcfa1e17c6', equal_protection_kernel__antisubordination_reading, influences).
narrative_ontology:cs_axiom('0b1372e1-366b-41f3-b664-46dcfa1e17c6', foundational, race_conscious_state_action_permissible_when_narrowly_tailored).
narrative_ontology:cs_axiom_status(race_conscious_state_action_permissible_when_narrowly_tailored, holdable).
narrative_ontology:cs_axiom_grounding('0b1372e1-366b-41f3-b664-46dcfa1e17c6', race_conscious_state_action_permissible_when_narrowly_tailored, deontological).
narrative_ontology:cs_axiom('0b1372e1-366b-41f3-b664-46dcfa1e17c6', foundational, documented_remedial_purpose_is_a_compelling_interest).
narrative_ontology:cs_axiom_status(documented_remedial_purpose_is_a_compelling_interest, holdable).
narrative_ontology:cs_axiom_grounding('0b1372e1-366b-41f3-b664-46dcfa1e17c6', documented_remedial_purpose_is_a_compelling_interest, conventional).
narrative_ontology:cs_reference_frame('0b1372e1-366b-41f3-b664-46dcfa1e17c6', substantive_remedial_equality).
narrative_ontology:cs_drift_state('0b1372e1-366b-41f3-b664-46dcfa1e17c6', post_sffa_2023, gap(authority_erosion, substantial, true)).
narrative_ontology:cs_created_at('0b1372e1-366b-41f3-b664-46dcfa1e17c6', '').
narrative_ontology:cs_kernel_id(equal_protection_kernel__remedial_reading, equal_protection_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(equal_protection_kernel__remedial_reading, historically_excluded_applicant_groups).
narrative_ontology:constraint_beneficiary(equal_protection_kernel__remedial_reading, legacy_and_donor_preference_holders).
narrative_ontology:constraint_victim(equal_protection_kernel__remedial_reading, rejected_race_blind_qualified_applicants).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Composes each entering class and decides which applicant attributes to weigh. Under this reading it may treat race as one factor among many, but only after documenting the interest and showing that workable race-neutral alternatives fall short. It receives discretionary authority over class composition and over the legitimacy of its selection criteria; it gives up process freedom, exposes its files to discovery, and carries litigation risk. Exit looks like adopting a fully race-neutral process, which it can do at any time but at the cost of the class it says it wants.
narrative_ontology:constraint_stakeholder(equal_protection_kernel__remedial_reading, university_admissions_offices, agenda_setter,
    institutional, generational, constrained, national).

% Owns the evidentiary record. It must show documented historical exclusion or a compelling diversity interest, demonstrate that the measure is narrow rather than open-ended, and rebut proposed race-neutral alternatives. The obligation is affirmative and unfunded: nothing in the arrangement supplies the record for it, and a thin record converts a permission into a liability. Its scope is the whole state system and its horizon is longer than any single admissions cycle.
narrative_ontology:constraint_stakeholder(equal_protection_kernel__remedial_reading, state_remedial_documentation_authority, agenda_setter,
    institutional, generational, constrained, national).

% Collect access to selective institutions that excluded their groups within living memory. They do not administer the plus factor and cannot compel any institution to use it; their benefit depends on other seats' choices and on courts accepting the record. Exit is not meaningful in the ordinary sense: applying without the factor is available, and the enrollment data describe what that produces. Their horizon is one admissions cycle at a time, though the groups persist across generations.
narrative_ontology:constraint_stakeholder(equal_protection_kernel__remedial_reading, historically_excluded_applicant_groups, beneficiary,
    powerless, biographical, constrained, national).

% Would have been admitted under a process that did not weigh race, and were not. They bear the opportunity cost of the transfer: a seat and the lifetime returns attached to it go to someone else. Most are never told that race was decisive, which limits their ability to contest the specific decision; their remedies are applying elsewhere, waiting a cycle, or joining a litigation coalition. They do not set the terms of the process that allocates the cost.
narrative_ontology:constraint_stakeholder(equal_protection_kernel__remedial_reading, rejected_race_blind_qualified_applicants, payer,
    powerless, biographical, constrained, national).

% Receive admissions consideration for family affiliation and giving. Their advantage is not subjected to the same record requirement, so the outcome of the race-conscious question does not change their position: they keep the preference whether the plus factor survives or falls. Their exit options are the widest in the story because they can also compete without the preference.
narrative_ontology:constraint_stakeholder(equal_protection_kernel__remedial_reading, legacy_and_donor_preference_holders, beneficiary,
    powerful, generational, arbitrage, national).

% Reviews the record and decides whether the interest is compelling and the means narrow. It neither collects nor pays; it decides. Its position is structural: the standard it applies determines which of the other seats' arrangements survive, and it has changed that standard repeatedly across the interval, most sharply when it held that a diversity interest cannot justify racial classification in admissions.
narrative_ontology:constraint_stakeholder(equal_protection_kernel__remedial_reading, federal_narrow_tailoring_courts, observer,
    institutional, generational, analytical, national).

% Would have something to say about why the classification axis is racial rather than economic, but is a party to neither side of the litigation and is represented by neither coalition. They carry the same class of opportunity cost as rejected applicants without being counted in the victim set, and they receive no benefit from the plus factor without being counted in the beneficiary set. Applying, litigating, or organizing are all available to them; being heard in the framing of the question is not.
narrative_ontology:constraint_stakeholder(equal_protection_kernel__remedial_reading, socioeconomically_disadvantaged_applicants_outside_racial_categories, excluded,
    powerless, biographical, constrained, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(equal_protection_kernel__remedial_reading, diffuse).
narrative_ontology:fixing_cost_class(equal_protection_kernel__remedial_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Supplies a shared, articulable standard for resolving conflicts between the state's use of racial classification and the equality guarantee: a compelling interest must be shown and the means must be narrow. It makes the dispute arguable on a common record rather than a raw political contest.
% TRANSFER_FUNCTION: Moves access to selective education, and the status and lifetime income attached to it, toward members of groups the record identifies as historically excluded; moves the corresponding opportunity cost onto rejected applicants who would have been admitted under a race-blind process; and moves discretionary authority to admitting institutions plus an evidentiary burden onto the state.
% ABSENT_VOICES: Applicants disadvantaged by class rather than race, who would ask why the classification axis is racial rather than economic; they are party to neither side of the litigation. Also absent from the conversation: rejected applicants who never learn that a plus factor affected them, and the holders of non-racial preferences whose advantage is never put in issue.
% DISAPPEARANCE_RATIONALE: If the permission vanished overnight, admissions offices would have to abandon plus factors immediately, the documentation apparatus would become dead paper, the beneficiary and victim cohorts would reshuffle within a single cycle, and the litigation that currently runs through this reading would relocate to the sibling readings. The arrangement is not a natural fact: institutions have already had to rebuild their processes when the reading was curtailed, which shows how much of the process was built around it.
% FOUNDING_PROBLEM: Formal racial exclusion was lawful for generations; after it was held unconstitutional, selective institutions remained effectively closed to the excluded groups, and the state needed an account of when corrective race-conscious measures were legitimate rather than a continuation of the same racial sorting the clause forbids.
% FOUNDING_PROBLEM_CORROBORATION: Desegregation enforcement records and independent enrollment data attest that the founding problem was real. Whether it remains live is attested differently from different seats: the institutions that use plus factors say yes and cite their own records; outside researchers and the rejected applicants' litigation coalitions say the problem is substantially remedied and that the arrangement now serves institutional composition interests. No corroborator outside the benefiting parties attests that the diversity interest requires racial classification specifically.
narrative_ontology:disappearance_verdict(equal_protection_kernel__remedial_reading, world_rearranges).
narrative_ontology:founding_problem_status(equal_protection_kernel__remedial_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(equal_protection_kernel__remedial_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(equal_protection_kernel__remedial_reading, 'none', 1).
narrative_ontology:epsilon_provenance(equal_protection_kernel__remedial_reading, 0.38, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(equal_protection_kernel__remedial_reading_tests).
:- end_tests(equal_protection_kernel__remedial_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate rather than low (0.38 at the interval end) because the permission moves real, scarce goods, selective admission and its lifetime returns, between applicant cohorts, and the state's documentation burden is a real cost. It is not high because the transfer is bounded by tailoring review and the arrangement also produces a genuine coordination good: an articulable standard under which the dispute can be argued. Suppression is 0.55: the doctrine binds institutions, forecloses some policies outright, and requires conformity in process, but it does not silence the competing readings, which remain litigable and politically live. Theater is 0.44: the narrow-tailoring record is substantially a genre of document production, and the same institutions that produce it do not subject legacy or donor preferences to comparable review. Accessibility collapse is 0.42: alternatives persist (race-neutral proxies, percentage plans, class-based measures), which is exactly why the tailoring test can demand that they be tried. Resistance is 0.66: one of the most organized and successful litigation campaigns in constitutional law has run against this reading throughout the interval. All three tracked metrics share a single time grid, so no metric is silently carried forward from an end state into an earlier point.
 *
 * PERSPECTIVAL GAP:
 *   The seats are structurally asymmetric, not merely opinion-different. From the admissions office, the reading is a permission plus a procedural obligation. From the documentation authority, it is an unfunded evidentiary burden that converts a thin record into liability. From the beneficiary groups, it is access they do not administer and cannot guarantee, because it depends on institutions choosing to use it. From the rejected applicants, the same structure is a coerced transfer with no disclosed reason. The engine computes these as different seats from the same structural data; the authored claim does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   historically_excluded_applicant_groups and legacy_and_donor_preference_holders are declared beneficiaries: the first collects access from the plus factor, the second collects the continuation of a preference that narrow-tailoring review does not reach. rejected_race_blind_qualified_applicants are declared victims: they bear the opportunity cost of the transfer. The two applicant groups sit at the same power atom with similar exit options, so the derivation differentiates them by declared position rather than by power, which is the case the structural declaration exists to handle. The institutional seats are agenda setters rather than beneficiaries: the university administers the classification and the state carries the record burden, and both are constrained by the same doctrinal test they apply. Courts sit at the analytical seat.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether this is a rope with a strong coordination story or a tangled rope with a real coordination function and asymmetric incidence. The test that separates them is not how sincere the remedial purpose is but whether the arrangement's costs fall on parties who do not set its terms. They do: the victims do not administer the plus factor, usually do not know it applied to them, and cannot exit the classification by choice. What keeps it from being a snare is that the coordination function is real and not substitutable in the short run: the competing readings converge on the same institutions and need some shared standard to adjudicate. What keeps it from being a rope is the asymmetric incidence plus the selective application of the tailoring requirement, which is why the theater ratio is authored at 0.44 rather than near zero. If the selective scrutiny were corrected, the same arrangement would classify closer to rope; if the record requirement were dropped while the plus factor remained, it would classify closer to snare.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    reading_location_in_kernel,
    'Where exactly does this reading diverge from its siblings: in the permissibility of the classification, in the interest that justifies it, or in the tailoring test?',
    'Compare the three readings'' beneficiary and victim sets and their epsilon values on identical fact patterns: a plus factor justified by diversity, by documented exclusion, and by de-segregation effects.',
    'If the divergence is located in the justifying interest, this reading''s beneficiary set is unstable across case types and it is really a family of constraints. If it is located in the tailoring test, the readings differ only in evidentiary burden and the epsilon gap between them would be small.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(reading_location_in_kernel, conceptual, 'Whether this reading is one constraint or a bundle of case-type variants of equal_protection_kernel.').

omega_variable(
    selective_strict_scrutiny,
    'Is narrow tailoring applied with equal rigor to race-conscious preferences and to non-racial preferences such as legacy, donor, and athletic consideration at the same institutions?',
    'Comparative review of the evidentiary record demanded in each class of challenge, plus audit of admissions files under both kinds of preference.',
    'If scrutiny is selective, the measured extraction is not the price of the classification but the price of the selectivity, and the beneficiary set including untouched preferences is doing the real work.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(selective_strict_scrutiny, empirical, 'Whether the tailoring requirement is applied symmetrically across preference types.').

omega_variable(
    remedial_vs_diversity_interest,
    'Is the compelling interest the remedial one (documented exclusion) or the diversity one (educational benefit)?',
    'Case-level coding of which interest the record establishes, and whether the beneficiary and victim sets differ between them.',
    'A remedial justification implies an eventual sunset once exclusion is remedied and puts the burden on the state; a diversity justification is open-ended and shifts the beneficiary toward the institution''s educational mission. Measured separately the two would not classify the same.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(remedial_vs_diversity_interest, conceptual, 'The reading bundles two justifications with different sunset implications and different beneficiary sets.').

omega_variable(
    sunset_and_scaffold,
    'Does the reading carry an implicit sunset, such as the expectation that race-conscious admissions would end within a generation, that would make it transitional rather than permanent?',
    'Whether the doctrine''s own terms specify termination conditions and whether any institution has exited voluntarily while the permission remained available.',
    'A declared sunset would move the classification toward scaffold; an indefinite permission moves it toward tangled rope.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(sunset_and_scaffold, preference, 'Whether the arrangement is transitional by its own terms.').

omega_variable(
    beneficiary_experience_ambiguity,
    'Do the beneficiary groups experience the arrangement as a net subsidy, or do mismatch effects, stigma, and the burden of being classified offset the access they gain?',
    'Outcome data on graduation rates, field of study, and self-reported experience for plus-factor admits compared with similarly prepared race-blind admits.',
    'If the offset is large, the beneficiary seat''s directionality is closer to symmetric than to beneficiary, which would weaken the coordination story that keeps this from being a pure extraction.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(beneficiary_experience_ambiguity, empirical, 'Whether the beneficiary seat is a net beneficiary.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(equal_protection_kernel__remedial_reading, 1978, 2026).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(equa_tr_t1978, equal_protection_kernel__remedial_reading, theater_ratio, 1978, 0.18).
narrative_ontology:measurement(equa_tr_t1990, equal_protection_kernel__remedial_reading, theater_ratio, 1990, 0.24).
narrative_ontology:measurement(equa_tr_t1996, equal_protection_kernel__remedial_reading, theater_ratio, 1996, 0.29).
narrative_ontology:measurement(equa_tr_t2003, equal_protection_kernel__remedial_reading, theater_ratio, 2003, 0.34).
narrative_ontology:measurement(equa_tr_t2013, equal_protection_kernel__remedial_reading, theater_ratio, 2013, 0.39).
narrative_ontology:measurement(equa_tr_t2023, equal_protection_kernel__remedial_reading, theater_ratio, 2023, 0.42).
narrative_ontology:measurement(equa_tr_t2026, equal_protection_kernel__remedial_reading, theater_ratio, 2026, 0.44).

% Extraction over time
narrative_ontology:measurement(equa_be_t1978, equal_protection_kernel__remedial_reading, base_extractiveness, 1978, 0.24).
narrative_ontology:measurement(equa_be_t1990, equal_protection_kernel__remedial_reading, base_extractiveness, 1990, 0.27).
narrative_ontology:measurement(equa_be_t1996, equal_protection_kernel__remedial_reading, base_extractiveness, 1996, 0.3).
narrative_ontology:measurement(equa_be_t2003, equal_protection_kernel__remedial_reading, base_extractiveness, 2003, 0.32).
narrative_ontology:measurement(equa_be_t2013, equal_protection_kernel__remedial_reading, base_extractiveness, 2013, 0.34).
narrative_ontology:measurement(equa_be_t2023, equal_protection_kernel__remedial_reading, base_extractiveness, 2023, 0.36).
narrative_ontology:measurement(equa_be_t2026, equal_protection_kernel__remedial_reading, base_extractiveness, 2026, 0.38).

% Suppression requirement over time
narrative_ontology:measurement(equa_su_t1978, equal_protection_kernel__remedial_reading, suppression_requirement, 1978, 0.2).
narrative_ontology:measurement(equa_su_t1990, equal_protection_kernel__remedial_reading, suppression_requirement, 1990, 0.28).
narrative_ontology:measurement(equa_su_t1996, equal_protection_kernel__remedial_reading, suppression_requirement, 1996, 0.36).
narrative_ontology:measurement(equa_su_t2003, equal_protection_kernel__remedial_reading, suppression_requirement, 2003, 0.42).
narrative_ontology:measurement(equa_su_t2013, equal_protection_kernel__remedial_reading, suppression_requirement, 2013, 0.48).
narrative_ontology:measurement(equa_su_t2023, equal_protection_kernel__remedial_reading, suppression_requirement, 2023, 0.55).
narrative_ontology:measurement(equa_su_t2026, equal_protection_kernel__remedial_reading, suppression_requirement, 2026, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(equal_protection_kernel__remedial_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(equal_protection_kernel__remedial_reading, equal_protection_kernel__colorblind_reading).
narrative_ontology:affects_constraint(equal_protection_kernel__remedial_reading, equal_protection_kernel__antisubordination_reading).

% DUAL FORMULATION NOTE:
% equal_protection_kernel decomposes into three readings that share a referent but not a structure: colorblind_reading (the classification itself is the injury), antisubordination_reading (hierarchy and its effects are the referent), remedial_reading (narrowly tailored race-conscious action is permitted for documented exclusion or compelling diversity). They are not one constraint viewed from three angles: each has a different victim set, a different beneficiary set, and a different epsilon, so each is authored as its own story and linked here.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
