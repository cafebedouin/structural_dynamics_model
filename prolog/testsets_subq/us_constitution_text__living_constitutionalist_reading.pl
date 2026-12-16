% ============================================================================
% CONSTRAINT STORY: us_constitution_text__living_constitutionalist_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_us_constitution_text__living_constitutionalist_reading, []).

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
 *   constraint_id: us_constitution_text__living_constitutionalist_reading
 *   human_readable: Living Constitutionalist Interpretation of the United States Constitutional Text
 *   domain: legal/constitutional
 *
 * SUMMARY:
 *   This constraint is the living-constitutionalist reading of the United
 *   States constitutional text: the position that constitutional meaning
 *   evolves with society and that interpretation must adapt the text's
 *   principles to contemporary circumstances. It is the reading in which
 *   post-ratification practice, social change, and contemporary moral
 *   understanding are authoritative inputs to what a clause means, with
 *   courts as the institution that says what those inputs yield. The
 *   arrangement it describes does real coordination work (a short text
 *   governing a vastly changed society without perpetual formal amendment)
 *   while concentrating interpretive authority in an unelected judiciary and
 *   redistributing substantive outcomes toward claimants whose claims were
 *   unstateable at ratification. The claimed type and the metrics are
 *   authored independently: the claim is a hybrid of coordination and
 *   asymmetric authority transfer, and the metrics are what the reading's
 *   actual operation looks like at the interval's end.
 *
 * KEY AGENTS:
 *   - - rights_claimants_in_changed_contexts: Primary beneficiary (powerless/constrained) â gain recognition only because the text is read against contemporary circumstances
 *   - - fixed_meaning_democratic_constraint_claimants: Primary target (organized/constrained) â bear the authority transfer; their amendment and democratic-check routes are preempted
 *   - - state_legislatures_asserting_democratic_authority: Secondary target (organized/constrained) â their enactments are displaced by constitutional interpretation
 *   - - constitutional_court_justices: Agenda setter (institutional/constrained) â hold final interpretive authority; the arrangement is their institutional function
 *   - - supermajority_amendment_coalitions: Excluded (moderate/constrained) â the Article V route is bypassed whenever a court decides first
 *   - - comparative_constitutional_courts: Analytical observer (institutional/analytical) â read US outcomes as evidence about adaptive capacity and legitimacy
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(us_constitution_text__living_constitutionalist_reading, 0.42).
domain_priors:suppression_score(us_constitution_text__living_constitutionalist_reading, 0.26).
domain_priors:theater_ratio(us_constitution_text__living_constitutionalist_reading, 0.34).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(us_constitution_text__living_constitutionalist_reading, extractiveness, 0.42).
narrative_ontology:constraint_metric(us_constitution_text__living_constitutionalist_reading, suppression_requirement, 0.26).
narrative_ontology:constraint_metric(us_constitution_text__living_constitutionalist_reading, theater_ratio, 0.34).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(us_constitution_text__living_constitutionalist_reading, accessibility_collapse, 0.48).
narrative_ontology:constraint_metric(us_constitution_text__living_constitutionalist_reading, resistance, 0.58).

% --- Constraint claim ---
narrative_ontology:constraint_claim(us_constitution_text__living_constitutionalist_reading, tangled_rope).
narrative_ontology:human_readable(us_constitution_text__living_constitutionalist_reading, "Living Constitutionalist Interpretation of the United States Constitutional Text").
narrative_ontology:topic_domain(us_constitution_text__living_constitutionalist_reading, "legal/constitutional").

domain_priors:requires_active_enforcement(us_constitution_text__living_constitutionalist_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(us_constitution_text__living_constitutionalist_reading, 'd94137e1-9866-462c-b19c-3d8c690a4750').
narrative_ontology:cs_kernel_codification('d94137e1-9866-462c-b19c-3d8c690a4750', fixed_text).
narrative_ontology:cs_authority_grounding('d94137e1-9866-462c-b19c-3d8c690a4750', practice).
narrative_ontology:cs_interpretation_layer_present('d94137e1-9866-462c-b19c-3d8c690a4750').
narrative_ontology:cs_reading_relation('d94137e1-9866-462c-b19c-3d8c690a4750', us_constitution_text__originalist_reading, coexists_with).
narrative_ontology:cs_reading_relation('d94137e1-9866-462c-b19c-3d8c690a4750', us_constitution_text__positivist_reading, influences).
narrative_ontology:cs_axiom('d94137e1-9866-462c-b19c-3d8c690a4750', foundational, constitutional_meaning_tracks_contemporary_understanding).
narrative_ontology:cs_axiom_status(constitutional_meaning_tracks_contemporary_understanding, holdable).
narrative_ontology:cs_axiom_grounding('d94137e1-9866-462c-b19c-3d8c690a4750', constitutional_meaning_tracks_contemporary_understanding, instrumental).
narrative_ontology:cs_axiom('d94137e1-9866-462c-b19c-3d8c690a4750', secondary, post_ratification_practice_is_authoritative).
narrative_ontology:cs_axiom_status(post_ratification_practice_is_authoritative, holdable).
narrative_ontology:cs_axiom_grounding('d94137e1-9866-462c-b19c-3d8c690a4750', post_ratification_practice_is_authoritative, conventional).
narrative_ontology:cs_reference_frame('d94137e1-9866-462c-b19c-3d8c690a4750', ongoing_sovereign_self_interpretation).
narrative_ontology:cs_drift_state('d94137e1-9866-462c-b19c-3d8c690a4750', contemporary_originalist_resurgence, gap(repudiation_pressure, substantial, true)).
narrative_ontology:cs_created_at('d94137e1-9866-462c-b19c-3d8c690a4750', '').
narrative_ontology:cs_kernel_id(us_constitution_text__living_constitutionalist_reading, us_constitution_text).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(us_constitution_text__living_constitutionalist_reading, rights_claimants_in_changed_contexts).
narrative_ontology:constraint_victim(us_constitution_text__living_constitutionalist_reading, fixed_meaning_democratic_constraint_claimants).
narrative_ontology:constraint_victim(us_constitution_text__living_constitutionalist_reading, state_legislatures_asserting_democratic_authority).
narrative_ontology:constraint_vindicates(us_constitution_text__living_constitutionalist_reading, anti_dead_hand_principle).
narrative_ontology:constraint_vindicates(us_constitution_text__living_constitutionalist_reading, evolving_standards_of_decency_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hold the final word on what the constitutional text requires. They read open-textured clauses (due process, equal protection, cruel and unusual punishment) against present conditions, decide which changed circumstances count, and choose the level of generality at which a precedent is stated. Their authority in practice rests on the other branches and the public accepting their rulings, so they write opinions addressed to that audience. Leaving the role means retiring from the bench, not escaping the framework.
narrative_ontology:constraint_stakeholder(us_constitution_text__living_constitutionalist_reading, constitutional_court_justices, agenda_setter,
    institutional, generational, constrained, national).

% Bring claims that had no vocabulary at ratification: reproductive access, same-sex marriage, digital privacy, medical decision-making at the end of life. They can win recognition only if the text's meaning is allowed to move with circumstances, so their prospects rise and fall with how much adaptive room the courts claim. They cannot amend the text themselves and have no other forum that binds the states.
narrative_ontology:constraint_stakeholder(us_constitution_text__living_constitutionalist_reading, rights_claimants_in_changed_contexts, beneficiary,
    powerless, biographical, constrained, national).

% Hold that a settled text is what keeps judges from simply governing, and that a majority's ability to change policy through ordinary politics depends on the text meaning what it was adopted to mean. They lose policy outcomes to judicial decree, are told an amendment campaign is futile because the court has already spoken, and are criticized as anti-modern when they press the claim. Their reading's fortunes depend on appointments they influence only indirectly.
narrative_ontology:constraint_stakeholder(us_constitution_text__living_constitutionalist_reading, fixed_meaning_democratic_constraint_claimants, payer,
    organized, generational, constrained, national).

% Enact health, family, education, and criminal policy that constitutional interpretation can displace. They can litigate and can propose amendments, but when a court adopts a contemporary reading their enactments are voided on grounds they could not have anticipated in the text, and their practical remedy is to wait for a different bench.
narrative_ontology:constraint_stakeholder(us_constitution_text__living_constitutionalist_reading, state_legislatures_asserting_democratic_authority, payer,
    organized, generational, constrained, national).

% Assemble the two-thirds and three-quarters majorities an Article V amendment requires. Their route is slow and expensive and is often mooted by a court decision that settles the question first, so they are rarely in the room where meaning is actually set. They would object that the amendment procedure is the text's own mechanism for change and should not be preempted.
narrative_ontology:constraint_stakeholder(us_constitution_text__living_constitutionalist_reading, supermajority_amendment_coalitions, excluded,
    moderate, generational, constrained, national).

% Watch the same problem from other constitutional orders, some of which interpret openly in a living idiom and others of which are more text-bound. They neither pay nor collect; they read US outcomes as evidence about how much judicial adaptation a constitutional order can sustain before legitimacy erodes.
narrative_ontology:constraint_stakeholder(us_constitution_text__living_constitutionalist_reading, comparative_constitutional_courts, observer,
    institutional, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(us_constitution_text__living_constitutionalist_reading, constitutional_court_justices).
narrative_ontology:fixing_cost_class(us_constitution_text__living_constitutionalist_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared method for resolving constitutional disputes under a short eighteenth-century text whose drafters could not anticipate modern conditions: the text fixes institutions and states principles, while each generation's courts supply the application, so one political community can keep governing itself under one document without requiring a formal amendment for every changed circumstance.
% TRANSFER_FUNCTION: Moves final authority over constitutional meaning from the amendment supermajority and the ratification-era understanding toward the courts' contemporary judgment, and through them toward litigants who can reach the courts. Substantive gains land on rights claimants in changed social contexts; costs land on those who hold the text's fixed meaning as a check on exactly that transfer, and on legislatures whose enactments are displaced.
% ABSENT_VOICES: The ratifying publics and state conventions cannot speak for their own understanding, and the supermajority amendment coalitions are structurally sidelined whenever a court resolves a question first. Those who would object are mostly present but outvoted (fixed-meaning claimants, dissenting legislators) rather than absent; the genuinely absent are the defeated amendment coalitions and the future generations who will inherit whatever the courts settle.
% DISAPPEARANCE_RATIONALE: If the living reading vanished overnight, a large body of decided rights cases resting on it (privacy, marriage, equal protection expansions, Eighth Amendment doctrine) would lose their stated rationale; claimants would have to route through Article V or state law; courts would re-argue original understanding case by case. The constitutional order would not collapse, but the distribution of rights, the court's docket, and the relative power of legislatures would reorganize substantially.
% FOUNDING_PROBLEM: A short, hard-to-amend text written for an agrarian, slaveholding, coastal republic must govern an industrial, plural, technologically transformed one. The framers themselves supplied open-textured clauses (due process, equal protection, cruel and unusual punishment) that presuppose judgment in application, and they built no mechanism capable of keeping the text current at the speed of social change.
% FOUNDING_PROBLEM_CORROBORATION: The founding generation's own open-textured drafting and the Jeffersonian/Madisonian argument over generational authority attest the problem from inside the origin; outside the benefiting parties, legal historians and the originalist sibling reading attest that the text is underdetermined for modern cases while disputing the remedy. The Court's own repeated overruling of settled constitutional precedent corroborates that the problem persists; the dispute is whether adaptation should be judicial or political.
narrative_ontology:disappearance_verdict(us_constitution_text__living_constitutionalist_reading, world_rearranges).
narrative_ontology:founding_problem_status(us_constitution_text__living_constitutionalist_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(us_constitution_text__living_constitutionalist_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(us_constitution_text__living_constitutionalist_reading, 'none', 1).
narrative_ontology:epsilon_provenance(us_constitution_text__living_constitutionalist_reading, 0.42, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(us_constitution_text__living_constitutionalist_reading_tests).
:- end_tests(us_constitution_text__living_constitutionalist_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate (0.42): the reading does solve a real problem, but it also transfers agenda power over constitutional meaning to courts and, through them, to whichever litigants can reach them. Suppression is low (0.26) because adaptive interpretation is not enforced by silencing the alternative; originalism is a live, funded, well-represented position, and resistance is correspondingly high (0.58). Theater is moderate (0.34): the reasoning in opinions is functional, but the 'neutral principles' and 'evolving standards' formulations do part of the work of legitimating results reached on other grounds. Accessibility collapse is middling (0.48): alternatives exist (originalism, positivism, formal amendment, state law) but collapse sharply once a case is decided. The measurement series runs on a single shared grid so every tracked metric is authored at every examined time point; the interval traces the reading from a latent practice to consolidated judicial supremacy, with extractiveness rising as the set of questions courts decide grows.
 *
 * PERSPECTIVAL GAP:
 *   From the court's seat this looks like ordinary legal reasoning under a text whose open clauses demand judgment; from the fixed-meaning claimant's seat the same decisions look like policy made by unaccountable officials and then immunized from politics. The engine computes this divergence from the structural data; the authored claim does not adjudicate it.
 *
 * DIRECTIONALITY LOGIC:
 *   Rights claimants sit near the beneficiary end: the reading subsidizes their claims with an interpretive method built for exactly their situation. Fixed-meaning claimants and state legislatures sit near the target end: they pay in lost policy outcomes and in preempted democratic routes. Justices are the agenda setters, structurally positioned where the authority accrues rather than where it is paid. Amendment coalitions are excluded rather than coordinated: their mechanism is bypassed, not bargained with.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem (an archaic text must govern a transformed society) is plainly still live, so this is not a mandate that has outlived its function. The contest is about who holds the mandate: the reading's own history shows the amendment mechanism being displaced by judicial interpretation, which is a transfer of mandate rather than its exhaustion. Comparing the dead-mandate signature (a dead founding problem kept alive by inertia and theater) against this story: the problem is live, the theater ratio is moderate rather than dominant, and the payers are organized and vocal rather than diffuse.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_disagreement_location,
    'Where exactly is the disagreement between this reading and its siblings located: in what the text means, or in who is authorized to say what it means?',
    'Compare this file''s structural data with the sibling reading files: if all three share kernel_codification (fixed_text) and differ mainly in authority_grounding and reference_frame, the dispute is jurisdictional rather than textual.',
    'If the disagreement is about authority rather than content, all three readings may compute similar extractiveness while distributing it to different seats, and the kernel contest is better modeled as a dispute over interpretive jurisdiction.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_disagreement_location, conceptual, 'Whether the kernel contest concerns textual content or interpretive authority.').

omega_variable(
    sibling_reading_structural_delta,
    'What would the originalist reading change structurally if it were instantiated in place of this reading?',
    'Generate the originalist reading and diff its beneficiary/victim declarations, exit options, and drift_state against this file.',
    'Under the originalist reading the beneficiary/victim structure inverts for unenumerated rights claims: fixed-meaning claimants become beneficiaries and rights claimants become payers, and the court''s agenda-setting power is nominally reduced in favor of ratification-era understanding as the authority.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(sibling_reading_structural_delta, conceptual, 'Structural delta between this reading and its originalist sibling.').

omega_variable(
    countermajoritarian_extraction_boundary,
    'How much of the measured extraction is judicial review as such, versus the living-constitutionalist method in particular?',
    'Compare jurisdictions with strong judicial review and different interpretive methods, and compare extraction measured under this reading with extraction measured under the originalist sibling on the same disputes.',
    'If most extraction belongs to judicial review itself, method-specific extraction is below the authored Îµ; if the method materially enlarges the set of questions courts decide, the extra extraction is method-specific.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(countermajoritarian_extraction_boundary, empirical, 'Attribution of extraction between judicial review and the living method.').

omega_variable(
    amendment_route_displacement,
    'Does adaptive interpretation actually displace Article V amendment, or does it complement and sometimes provoke it?',
    'Count amendment activity and near-miss amendment campaigns before and after expansions of judicial supremacy, and examine whether amendment attempts follow or precede judicial decisions.',
    'If interpretation complements amendment, the victim-side claim that the democratic route is preempted is weaker and the victim declaration overstates the transfer.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(amendment_route_displacement, empirical, 'Whether living interpretation displaces or complements formal amendment.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(us_constitution_text__living_constitutionalist_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(us_c_tr_t0, us_constitution_text__living_constitutionalist_reading, theater_ratio, 0, 0.12).
narrative_ontology:measurement(us_c_tr_t6, us_constitution_text__living_constitutionalist_reading, theater_ratio, 6, 0.16).
narrative_ontology:measurement(us_c_tr_t12, us_constitution_text__living_constitutionalist_reading, theater_ratio, 12, 0.21).
narrative_ontology:measurement(us_c_tr_t18, us_constitution_text__living_constitutionalist_reading, theater_ratio, 18, 0.25).
narrative_ontology:measurement(us_c_tr_t24, us_constitution_text__living_constitutionalist_reading, theater_ratio, 24, 0.3).
narrative_ontology:measurement(us_c_tr_t30, us_constitution_text__living_constitutionalist_reading, theater_ratio, 30, 0.34).

% Extraction over time
narrative_ontology:measurement(us_c_be_t0, us_constitution_text__living_constitutionalist_reading, base_extractiveness, 0, 0.24).
narrative_ontology:measurement(us_c_be_t6, us_constitution_text__living_constitutionalist_reading, base_extractiveness, 6, 0.29).
narrative_ontology:measurement(us_c_be_t12, us_constitution_text__living_constitutionalist_reading, base_extractiveness, 12, 0.33).
narrative_ontology:measurement(us_c_be_t18, us_constitution_text__living_constitutionalist_reading, base_extractiveness, 18, 0.37).
narrative_ontology:measurement(us_c_be_t24, us_constitution_text__living_constitutionalist_reading, base_extractiveness, 24, 0.4).
narrative_ontology:measurement(us_c_be_t30, us_constitution_text__living_constitutionalist_reading, base_extractiveness, 30, 0.42).

% Suppression requirement over time
narrative_ontology:measurement(us_c_su_t0, us_constitution_text__living_constitutionalist_reading, suppression_requirement, 0, 0.1).
narrative_ontology:measurement(us_c_su_t6, us_constitution_text__living_constitutionalist_reading, suppression_requirement, 6, 0.14).
narrative_ontology:measurement(us_c_su_t12, us_constitution_text__living_constitutionalist_reading, suppression_requirement, 12, 0.17).
narrative_ontology:measurement(us_c_su_t18, us_constitution_text__living_constitutionalist_reading, suppression_requirement, 18, 0.2).
narrative_ontology:measurement(us_c_su_t24, us_constitution_text__living_constitutionalist_reading, suppression_requirement, 24, 0.23).
narrative_ontology:measurement(us_c_su_t30, us_constitution_text__living_constitutionalist_reading, suppression_requirement, 30, 0.26).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(us_constitution_text__living_constitutionalist_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(us_constitution_text__living_constitutionalist_reading, us_constitution_text__originalist_reading).
narrative_ontology:affects_constraint(us_constitution_text__living_constitutionalist_reading, us_constitution_text__positivist_reading).

% DUAL FORMULATION NOTE:
% The kernel us_constitution_text decomposes into three readings with distinct Îµ values and distinct beneficiary/victim structures: living_constitutionalist (meaning tracks contemporary understanding), originalist (meaning fixed at ratification), positivist (validity from enactment procedure). Each is a separate constraint; the edges record that interpretive authority exercised under one reading changes the legitimacy conditions of the others.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
