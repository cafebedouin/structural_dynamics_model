% ============================================================================
% CONSTRAINT STORY: speech_protection_boundary__absolutist_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-26
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_speech_protection_boundary__absolutist_reading, []).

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
    narrative_ontology:suppression_profile/2,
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
 *   constraint_id: speech_protection_boundary__absolutist_reading
 *   human_readable: Near-Absolute Speech Protection with Incitement-Only Exception (Absolutist Reading)
 *   domain: constitutional_law/political_philosophy/speech_regulation
 *
 * SUMMARY:
 *   A constitutional regime in which the protected set of expression is
 *   maximal and the only content-based exception is incitement to imminent
 *   lawless action. Courts administer the rule by invalidating content-based
 *   restrictions; speakers of every kind collect the protection; platforms
 *   distribute the resulting speech; communities targeted by that speech
 *   absorb the aggregate harm the doctrine declines to count. This story is
 *   the absolutist reading of the speech_protection_boundary kernel. The same
 *   text supports a harm-limited reading (protection conditional on absence
 *   of significant dignity, equality, and harassment harms) and a balancing
 *   reading (case-by-case weighing); those are separate constraints with
 *   their own epsilon, beneficiaries, and victims, linked through the
 *   constraint family, not variants folded into this one. The claimed type
 *   (tangled rope) and the metrics are authored independently: the reading's
 *   own advocates would claim pure coordination, and the metric profile
 *   records both a real coordination function and a real asymmetric
 *   externality.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(speech_protection_boundary__absolutist_reading, 0.5).
domain_priors:suppression_score(speech_protection_boundary__absolutist_reading, 0.35).
domain_priors:theater_ratio(speech_protection_boundary__absolutist_reading, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(speech_protection_boundary__absolutist_reading, extractiveness, 0.5).
narrative_ontology:constraint_metric(speech_protection_boundary__absolutist_reading, suppression_requirement, 0.35).
narrative_ontology:constraint_metric(speech_protection_boundary__absolutist_reading, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(speech_protection_boundary__absolutist_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(speech_protection_boundary__absolutist_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(speech_protection_boundary__absolutist_reading, tangled_rope).
narrative_ontology:human_readable(speech_protection_boundary__absolutist_reading, "Near-Absolute Speech Protection with Incitement-Only Exception (Absolutist Reading)").
narrative_ontology:topic_domain(speech_protection_boundary__absolutist_reading, "constitutional_law/political_philosophy/speech_regulation").

domain_priors:requires_active_enforcement(speech_protection_boundary__absolutist_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(speech_protection_boundary__absolutist_reading, '0f0a1da3-1ca8-4bba-9866-c2397328a562').
narrative_ontology:cs_kernel_codification('0f0a1da3-1ca8-4bba-9866-c2397328a562', fixed_text).
narrative_ontology:cs_authority_grounding('0f0a1da3-1ca8-4bba-9866-c2397328a562', lineage).
narrative_ontology:cs_interpretation_layer_present('0f0a1da3-1ca8-4bba-9866-c2397328a562').
narrative_ontology:cs_reading_relation('0f0a1da3-1ca8-4bba-9866-c2397328a562', speech_protection_boundary__harm_limited_reading, forecloses).
narrative_ontology:cs_reading_relation('0f0a1da3-1ca8-4bba-9866-c2397328a562', speech_protection_boundary__balancing_reading, coexists_with).
narrative_ontology:cs_axiom('0f0a1da3-1ca8-4bba-9866-c2397328a562', foundational, incitement_is_the_only_content_exception).
narrative_ontology:cs_axiom_status(incitement_is_the_only_content_exception, holdable).
narrative_ontology:cs_axiom_grounding('0f0a1da3-1ca8-4bba-9866-c2397328a562', incitement_is_the_only_content_exception, deontological).
narrative_ontology:cs_axiom('0f0a1da3-1ca8-4bba-9866-c2397328a562', secondary, counterspeech_suffices_as_harm_remedy).
narrative_ontology:cs_axiom_status(counterspeech_suffices_as_harm_remedy, holdable).
narrative_ontology:cs_axiom_grounding('0f0a1da3-1ca8-4bba-9866-c2397328a562', counterspeech_suffices_as_harm_remedy, empirically_contingent).
narrative_ontology:cs_reference_frame('0f0a1da3-1ca8-4bba-9866-c2397328a562', brandenburg_imminent_lawless_action_bright_line).
narrative_ontology:cs_drift_state('0f0a1da3-1ca8-4bba-9866-c2397328a562', contemporary_doctrinal_moment, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('0f0a1da3-1ca8-4bba-9866-c2397328a562', '').
narrative_ontology:cs_kernel_id(speech_protection_boundary__absolutist_reading, speech_protection_boundary).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(speech_protection_boundary__absolutist_reading, well_resourced_speakers).
narrative_ontology:constraint_beneficiary(speech_protection_boundary__absolutist_reading, platform_intermediaries).
narrative_ontology:constraint_beneficiary(speech_protection_boundary__absolutist_reading, dissident_speakers).
narrative_ontology:constraint_victim(speech_protection_boundary__absolutist_reading, minoritized_communities).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Interpret and enforce the near-absolute rule, invalidating content-based restrictions and defining the narrow incitement exception. They hold the authority to move the boundary and are the seat where the doctrine is administered; their legitimacy depends on the appearance of applying a text rather than a preference, which makes every expansion of the unprotected set costly to them.
narrative_ontology:constraint_stakeholder(speech_protection_boundary__absolutist_reading, first_amendment_courts, agenda_setter,
    institutional, generational, constrained, national).

% Media organizations, political majorities, and wealthy individuals whose expression reaches mass audiences. They collect the protection without bearing its costs: when their expression targets a group, the target absorbs the harm while the speaker keeps the liberty. They can fund litigation, so they are the seats that actually shape doctrine over time.
narrative_ontology:constraint_stakeholder(speech_protection_boundary__absolutist_reading, well_resourced_speakers, beneficiary,
    powerful, biographical, mobile, national).

% Distribute the speech the rule protects while carrying limited liability for it. Their moderation choices are private rather than state action, so the maximal protected set leaves them free to amplify whatever engages attention, including the speech that imposes the aggregate harm, and they can shift operations across jurisdictions.
narrative_ontology:constraint_stakeholder(speech_protection_boundary__absolutist_reading, platform_intermediaries, beneficiary,
    institutional, generational, arbitrage, global).

% Political dissenters, religious minorities, protesters, and journalists whose speech would be the first suppressed under a narrower rule. They are the intended beneficiary and the reading's justifying case. They gain protection without the resources to shape it, and the same protection covers the speech directed at them.
narrative_ontology:constraint_stakeholder(speech_protection_boundary__absolutist_reading, dissident_speakers, beneficiary,
    powerless, biographical, constrained, national).

% Communities targeted by protected hate speech and coordinated harassment. They cannot exit the public sphere in which the targeting happens, and the incitement exception almost never reaches the speech that harms them. They organize and advocate for wider remedies, which the doctrine treats as requests to suppress content.
narrative_ontology:constraint_stakeholder(speech_protection_boundary__absolutist_reading, minoritized_communities, payer,
    powerless, biographical, trapped, national).

% Would create dignity, equality, or harassment remedies. The doctrine excludes their enactments as content-based; they are not in the interpretive conversation except as defendants. Their constituents' testimony reaches courts mainly as a reason to invalidate the law.
narrative_ontology:constraint_stakeholder(speech_protection_boundary__absolutist_reading, hate_speech_regulation_legislators, excluded,
    organized, biographical, constrained, national).

% Study this regime against jurisdictions with harm-based or balancing rules. They document that the same constitutional kernel is read otherwise elsewhere and that outcomes for targeted groups differ, but they hold no seat that could change the doctrine.
narrative_ontology:constraint_stakeholder(speech_protection_boundary__absolutist_reading, comparative_constitutional_scholars, observer,
    analytical, civilizational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(speech_protection_boundary__absolutist_reading, well_resourced_speakers).
narrative_ontology:fixing_cost_class(speech_protection_boundary__absolutist_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Binds the state and political majorities with a publicly knowable bright line, so that criticism, worship, protest, art, and reporting are produced without each speaker having to guess what the current majority will tolerate. The collective-action problem is real: without a categorical rule, every faction that gains power can silence its opponents, and the equilibrium is underproduction of dissent and information.
% TRANSFER_FUNCTION: Moves regulatory authority away from the state, moves protective certainty toward speakers of every kind, and moves the cost of others' expression onto those who must endure it. Amplification decides who converts the protected liberty into audience and legal advantage, so the benefit concentrates with well-resourced speakers and platforms while the aggregate harm concentrates in targeted communities.
% ABSENT_VOICES: Those harmed by the protected expression: hate-speech targets, harassment victims, defamation subjects, and the communities that organize for dignity and equality remedies. Legislators who would represent them are excluded by the doctrine itself, and comparative courts admitting harm-based rules are not parties. They would argue that the protected set now includes coordinated assault rather than mere opinion, and that the listener's interest in equal participation is a constitutional value the rule declines to weigh.
% DISAPPEARANCE_RATIONALE: If the rule vanished overnight, the state and current majorities would immediately reassert content-based control: sedition, blasphemy, and obscenity enforcement would resume within days, criticism of incumbents would become legally hazardous, and the press, academic, religious, and advocacy sectors would reorganize around the new legal risk. The arrangement is load-bearing. What would not change overnight is the aggregate harm to targeted communities, which is produced by private speakers and amplification rather than by the state rule: removing the constraint removes the shield, not the harm.
% FOUNDING_PROBLEM: State and majority suppression of dissenting speech: sedition prosecutions, prior restraint of the press, blasphemy and obscenity enforcement, and the silencing of political and religious minorities.
% FOUNDING_PROBLEM_CORROBORATION: Courts and civil-liberties litigators outside the beneficiary set attest the suppression problem continuously, since content-based statutes are invalidated every term, and historians of sedition and obscenity prosecutions corroborate the founding harm. Whether it remains live is attested by the absolutist reading's advocates and by the judiciary, and contested by comparative scholars, excluded legislators, and the targeted communities, who attest that the dominant source of harm has shifted from the state to private speakers and amplified mobs and that the protected set now shields coordinated assault. No corroboration of the 'still live' status comes from the communities bearing the harm.
narrative_ontology:disappearance_verdict(speech_protection_boundary__absolutist_reading, world_rearranges).
narrative_ontology:founding_problem_status(speech_protection_boundary__absolutist_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(speech_protection_boundary__absolutist_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(speech_protection_boundary__absolutist_reading, 'none', 1).
narrative_ontology:epsilon_provenance(speech_protection_boundary__absolutist_reading, 0.5, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(speech_protection_boundary__absolutist_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(speech_protection_boundary__absolutist_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(speech_protection_boundary__absolutist_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The interval spans 1969-2026 (0 = Brandenburg v. Ohio, 57 = present), and every tracked metric is authored at all seven shared time points. Extractiveness is 0.50: the rule is a genuine public good for most governed agents while a subset absorbs concentrated, inescapable harm. Suppression is 0.35: the constraint removes coercion rather than applying it, but it forecloses an entire class of alternative remedies (dignity, equality, harassment) and leaves the harmed without recourse. Theater is 0.30: the enforcement function is real, since statutes are invalidated, while a growing share of doctrinal activity is rhetorical maintenance of the marketplace-of-ideas rationale against evidence that the market is unequally amplified. Accessibility collapse is 0.55: once the rule is understood, regulatory alternatives are doctrinally foreclosed yet practically continue in adjacent compartments (time, place, manner; true threats; commercial speech). Resistance is 0.60: legislators, targeted communities, and part of the judiciary press actively for a narrower protected set. The series records slowly rising extractiveness as the protected set expanded while amplification concentrated: protection grew more categorical exactly as harm grew more concentrated.
 *
 * PERSPECTIVAL GAP:
 *   From the courts' and the absolutist's seat, the arrangement is a coordination success: a bright line that keeps every faction from silencing the others. From the well-resourced speakers' seat it is better still: the coordination is real and they collect the surplus. From the dissident's seat the same rule is a rope with an exposed edge: the protection is genuine and the shield is shared with those who target them. From the targeted communities' seat, the rule is experienced as enforced extraction: the state declines to act and the harm is characterized as the price of someone else's liberty. The same person can occupy the dissident and target seats at once, which is why the seat structure, not the identity of the agent, is what classification turns on.
 *
 * DIRECTIONALITY LOGIC:
 *   Well-resourced speakers are beneficiaries: the protection subsidizes them, since they can impose costs without bearing them, and they have the litigation capacity to shape doctrine, so their d sits near the beneficiary end. Platform intermediaries are beneficiaries with arbitrage-grade exit across jurisdictions, also near the beneficiary end. Dissident speakers are beneficiaries too, but with constrained exit and no capacity to shape the rule; their d sits nearer the middle because the same protection that shields them shields the speech targeting them. Minoritized communities are the target seat: they bear the cost, cannot exit the public sphere, and their remedy requests are treated as content-based suppression, so their d sits near the full-target end. Legislators are excluded rather than positioned: the doctrine denies them a role, which is a different structural relation from paying.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem was state suppression of dissent. Whether the mandate has outlived its function is exactly what the readings contest: the absolutist says the problem is live and the rule is the proof; the harm-limited and balancing readings say the state-suppression problem is substantially solved and the arrangement now persists partly to protect the speech that imposes aggregate harm. Classification prevents mislabeling in both directions: the real coordination function blocks a snare verdict, and the concentrated, inescapable harm blocks a pure rope verdict. Tangled rope is the honest classification, with the mandate's status contested rather than resolved.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_identity,
    'This constraint is one reading (absolutist) of the speech_protection_boundary kernel. Which structural element would a sibling reading change?',
    'Compare against the sibling readings generated as separate constraints (harm_limited_reading, balancing_reading): the disagreement is located in the boundary of the protected set, and therefore in the victim set and in epsilon.',
    'Under the harm-limited reading the unprotected set widens to dignity, equality, and harassment, and minoritized communities move from payer-externality toward beneficiary while epsilon rises for speakers; under the balancing reading the boundary moves case by case. This story''s classification is valid only under the absolutist reading.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_identity, conceptual, 'Kernel-reading identity: the absolutist reading fixes a maximal protected set.').

omega_variable(
    aggregate_harm_attribution,
    'Is the aggregate harm borne by targeted communities a cost of this constraint, or a cost of private speakers that the constraint merely declines to stop?',
    'Compare jurisdictions with harm-based rules on outcomes for targeted groups, holding constant the private speech environment; and analyze whether the denial of remedy is itself a state allocation of the cost.',
    'If the cost is attributable to the constraint, extractiveness near the midpoint and the tangled-rope claim are correct; if it is purely private, epsilon falls toward rope territory and the victim seat is mis-described.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(aggregate_harm_attribution, conceptual, 'Whether the harm externality is the constraint''s cost or the speakers''.').

omega_variable(
    incitement_exception_operationality,
    'How much of the intended unprotected set does the imminent-lawless-action exception actually reach in operation?',
    'Prosecution and conviction data for incitement charges, and analysis of cases dismissed at the boundary between advocacy and incitement.',
    'If the exception is nearly inoperable, the effective constraint is more absolutist than the doctrine''s text and the payer seat bears more of the harm; if it operates as intended, the arrangement is closer to its own description.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(incitement_exception_operationality, empirical, 'Operational reach of the incitement exception.').

omega_variable(
    counterspeech_efficacy,
    'Does counterspeech remedy the harm the exception leaves unprotected?',
    'Empirical studies of counterspeech interventions and of the persistence of coordinated harassment campaigns.',
    'This is the load-bearing empirical axiom of the absolutist reading. If counterspeech is inadequate, the reading''s deontological core survives but its secondary justification fails, and the case for a wider unprotected set strengthens.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(counterspeech_efficacy, empirical, 'Whether counterspeech suffices as the harm remedy.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(speech_protection_boundary__absolutist_reading, 0, 57).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(spee_tr_t0, speech_protection_boundary__absolutist_reading, theater_ratio, 0, 0.1).
narrative_ontology:measurement(spee_tr_t10, speech_protection_boundary__absolutist_reading, theater_ratio, 10, 0.12).
narrative_ontology:measurement(spee_tr_t20, speech_protection_boundary__absolutist_reading, theater_ratio, 20, 0.15).
narrative_ontology:measurement(spee_tr_t30, speech_protection_boundary__absolutist_reading, theater_ratio, 30, 0.18).
narrative_ontology:measurement(spee_tr_t40, speech_protection_boundary__absolutist_reading, theater_ratio, 40, 0.22).
narrative_ontology:measurement(spee_tr_t50, speech_protection_boundary__absolutist_reading, theater_ratio, 50, 0.27).
narrative_ontology:measurement(spee_tr_t57, speech_protection_boundary__absolutist_reading, theater_ratio, 57, 0.3).

% Extraction over time
narrative_ontology:measurement(spee_be_t0, speech_protection_boundary__absolutist_reading, base_extractiveness, 0, 0.35).
narrative_ontology:measurement(spee_be_t10, speech_protection_boundary__absolutist_reading, base_extractiveness, 10, 0.38).
narrative_ontology:measurement(spee_be_t20, speech_protection_boundary__absolutist_reading, base_extractiveness, 20, 0.4).
narrative_ontology:measurement(spee_be_t30, speech_protection_boundary__absolutist_reading, base_extractiveness, 30, 0.42).
narrative_ontology:measurement(spee_be_t40, speech_protection_boundary__absolutist_reading, base_extractiveness, 40, 0.45).
narrative_ontology:measurement(spee_be_t50, speech_protection_boundary__absolutist_reading, base_extractiveness, 50, 0.48).
narrative_ontology:measurement(spee_be_t57, speech_protection_boundary__absolutist_reading, base_extractiveness, 57, 0.5).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(speech_protection_boundary__absolutist_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(speech_protection_boundary__absolutist_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(speech_protection_boundary__absolutist_reading, speech_protection_boundary__harm_limited_reading).
narrative_ontology:affects_constraint(speech_protection_boundary__absolutist_reading, speech_protection_boundary__balancing_reading).

% DUAL FORMULATION NOTE:
% Constraint family: the speech_protection_boundary kernel decomposes into three readings. This story is the absolutist reading; the siblings relocate the boundary (harm-limited: dignity and equality exceptions; balancing: case-by-case weighing). Each has its own epsilon, beneficiary set, and victim set, and they are linked rather than averaged into one story.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
