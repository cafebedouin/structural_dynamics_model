% ============================================================================
% CONSTRAINT STORY: war_powers_allocation__congressional_primacy_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_war_powers_allocation__congressional_primacy_reading, []).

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
 *   constraint_id: war_powers_allocation__congressional_primacy_reading
 *   human_readable: Congressional Authorization Requirement for Military Force (Congressional Primacy Reading)
 *   domain: constitutional_law/separation_of_powers/war_powers
 *
 * SUMMARY:
 *   The United States Constitution divides the war power: Congress declares
 *   war, raises and supports armies, and funds hostilities; the president is
 *   commander in chief. This story is the congressional primacy reading of
 *   that allocation: military force beyond immediate defense requires
 *   explicit congressional authorization as a constitutional necessity, so an
 *   executive that initiates sustained hostilities without it extracts the
 *   legislature's war power rather than exercising a parallel one. Over the
 *   fifty years since the War Powers Resolution the formal authorization
 *   machinery has become increasingly performative while extraction from the
 *   congressional power accumulated, and the readings of the same kernel
 *   disagree about whether that is capture or legitimate adaptation. The
 *   claimed type and the metrics are authored independently: the claim is
 *   what this reading holds structurally true, the metrics are what the
 *   arrangement's operation looks like from this seat.
 *
 * KEY AGENTS:
 *   - executive_branch: agenda setter and beneficiary (institutional/arbitrage) â initiates hostilities and interprets the defense exception
 *   - congress: target of the allocation (institutional/constrained) â holds the war power and is bypassed
 *   - service_members: cost bearer (powerless/constrained) â deploys under the resulting orders
 *   - american_public: cost bearer (moderate/constrained) â supplies blood and treasure without a direct deliberative seat
 *   - defense_contractors: beneficiary (organized/mobile) â revenue follows continued operations
 *   - federal_courts: analytical observer (institutional/analytical) â declines adjudication
 *   - affected_foreign_civilians: excluded (powerless/trapped) â bears the consequences without a seat
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(war_powers_allocation__congressional_primacy_reading, 0.66).
domain_priors:suppression_score(war_powers_allocation__congressional_primacy_reading, 0.72).
domain_priors:theater_ratio(war_powers_allocation__congressional_primacy_reading, 0.55).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(war_powers_allocation__congressional_primacy_reading, extractiveness, 0.66).
narrative_ontology:constraint_metric(war_powers_allocation__congressional_primacy_reading, suppression_requirement, 0.72).
narrative_ontology:constraint_metric(war_powers_allocation__congressional_primacy_reading, theater_ratio, 0.55).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(war_powers_allocation__congressional_primacy_reading, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(war_powers_allocation__congressional_primacy_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(war_powers_allocation__congressional_primacy_reading, tangled_rope).
narrative_ontology:human_readable(war_powers_allocation__congressional_primacy_reading, "Congressional Authorization Requirement for Military Force (Congressional Primacy Reading)").
narrative_ontology:topic_domain(war_powers_allocation__congressional_primacy_reading, "constitutional_law/separation_of_powers/war_powers").

domain_priors:requires_active_enforcement(war_powers_allocation__congressional_primacy_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(war_powers_allocation__congressional_primacy_reading, '8af65b0f-278a-4afa-be67-88da1516caeb').
narrative_ontology:cs_kernel_codification('8af65b0f-278a-4afa-be67-88da1516caeb', fixed_text).
narrative_ontology:cs_authority_grounding('8af65b0f-278a-4afa-be67-88da1516caeb', lineage).
narrative_ontology:cs_interpretation_layer_present('8af65b0f-278a-4afa-be67-88da1516caeb').
narrative_ontology:cs_reading_relation('8af65b0f-278a-4afa-be67-88da1516caeb', war_powers_allocation__inherent_executive_reading, coexists_with).
narrative_ontology:cs_reading_relation('8af65b0f-278a-4afa-be67-88da1516caeb', war_powers_allocation__functional_accommodation_reading, influences).
narrative_ontology:cs_axiom('8af65b0f-278a-4afa-be67-88da1516caeb', foundational, congressional_authorization_is_constitutional_necessity).
narrative_ontology:cs_axiom_status(congressional_authorization_is_constitutional_necessity, holdable).
narrative_ontology:cs_axiom_grounding('8af65b0f-278a-4afa-be67-88da1516caeb', congressional_authorization_is_constitutional_necessity, conventional).
narrative_ontology:cs_axiom('8af65b0f-278a-4afa-be67-88da1516caeb', secondary, immediate_defense_exception_is_narrow_self_defense).
narrative_ontology:cs_axiom_status(immediate_defense_exception_is_narrow_self_defense, holdable).
narrative_ontology:cs_axiom_grounding('8af65b0f-278a-4afa-be67-88da1516caeb', immediate_defense_exception_is_narrow_self_defense, conventional).
narrative_ontology:cs_reference_frame('8af65b0f-278a-4afa-be67-88da1516caeb', article_one_war_power_primacy).
narrative_ontology:cs_drift_state('8af65b0f-278a-4afa-be67-88da1516caeb', post_2001_authorization_consolidation, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('8af65b0f-278a-4afa-be67-88da1516caeb', '').
narrative_ontology:cs_kernel_id(war_powers_allocation__congressional_primacy_reading, war_powers_allocation).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(war_powers_allocation__congressional_primacy_reading, executive_branch).
narrative_ontology:constraint_beneficiary(war_powers_allocation__congressional_primacy_reading, defense_contractors).
narrative_ontology:constraint_victim(war_powers_allocation__congressional_primacy_reading, congress).
narrative_ontology:constraint_victim(war_powers_allocation__congressional_primacy_reading, service_members).
narrative_ontology:constraint_victim(war_powers_allocation__congressional_primacy_reading, american_public).
narrative_ontology:constraint_vindicates(war_powers_allocation__congressional_primacy_reading, article_one_war_power_primacy).
narrative_ontology:constraint_vindicates(war_powers_allocation__congressional_primacy_reading, war_powers_resolution_consultation_norm).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Initiates and sustains hostilities, interprets 'immediate defense' case by case, and reports to Congress after the fact under the War Powers Resolution. It reads Article II as independent authority and treats congressional authorization as available but not prerequisite. Its exit from the constraint is interpretive: it can act first and leave Congress the choice between ratifying, defunding troops in contact, or appearing to undercut them.
narrative_ontology:constraint_stakeholder(war_powers_allocation__congressional_primacy_reading, executive_branch, agenda_setter,
    institutional, biographical, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(war_powers_allocation__congressional_primacy_reading, executive_branch, beneficiary).

% Holds the constitutional war power: to declare war, grant letters of marque and reprisal, raise and support armies, and provide for the common defense. In practice it is presented with operations already underway and must choose between authorizing them after the fact, cutting funds mid-conflict, or accepting the transfer of its power. Its members bear electoral costs in either direction, which is the mechanism that keeps the choice deferred.
narrative_ontology:constraint_stakeholder(war_powers_allocation__congressional_primacy_reading, congress, payer,
    institutional, generational, constrained, national).

% Deploy under orders whose legal grounding varies with the authorization pathway. They carry the physical and legal risk of hostilities begun without explicit congressional approval; exit is constrained by contract, career, and community. Both branches invoke their service as a reason not to cut funding, which makes them the argument that closes Congress's exit.
narrative_ontology:constraint_stakeholder(war_powers_allocation__congressional_primacy_reading, service_members, payer,
    powerless, biographical, constrained, global).

% Supplies the blood and treasure for wars and inherits their debt and strategic consequences. It is represented in the war decision only through Congress, so when Congress is bypassed its deliberative seat is bypassed with it. Elections are its exit, but they operate on a horizon longer than most operations.
narrative_ontology:constraint_stakeholder(war_powers_allocation__congressional_primacy_reading, american_public, payer,
    moderate, generational, constrained, national).

% Sustains procurement and logistics for operations regardless of the authorization pathway. Revenue follows continued operations, and they lobby for sustained commitments. They are largely indifferent to which branch initiates, though executive initiation lowers the political friction against continuation.
narrative_ontology:constraint_stakeholder(war_powers_allocation__congressional_primacy_reading, defense_contractors, beneficiary,
    organized, generational, mobile, national).

% Hear war powers challenges and generally invoke the political question doctrine or standing limits to decline them. They observe the allocation without adjudicating it, leaving the constitutional question to the branches that operate it.
narrative_ontology:constraint_stakeholder(war_powers_allocation__congressional_primacy_reading, federal_courts, observer,
    institutional, generational, analytical, national).

% Bear the direct consequences of hostilities initiated without their participation. They have no seat in the authorization decision in either branch of the initiating state, and their objections reach the process only through diplomacy, litigation elsewhere, or the news.
narrative_ontology:constraint_stakeholder(war_powers_allocation__congressional_primacy_reading, affected_foreign_civilians, excluded,
    powerless, biographical, trapped, regional).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(war_powers_allocation__congressional_primacy_reading, executive_branch).
narrative_ontology:fixing_cost_class(war_powers_allocation__congressional_primacy_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Allocates the war decision between deliberation and command: Congress supplies representation, deliberation, and the power of the purse; the president supplies speed, secrecy, and unity of command. It addresses a real collective problem: a state must respond instantly to attack yet must not let one actor commit the nation to sustained war.
% TRANSFER_FUNCTION: Moves discretion over the initiation and scope of hostilities from the legislature, which stands for the people, to the executive; and pushes the costs of war onto service members, taxpayers, and the populations under fire. When authorization comes, it ratifies a transfer that has already happened.
% ABSENT_VOICES: Foreign civilian populations and future taxpayers bear war's costs without a seat; federal courts decline the seat they were offered; junior legislators and enlisted service members would object but are structurally excluded from the negotiation between the executive and senior congressional leadership. Only the two branches' leadership speaks in the room.
% DISAPPEARANCE_RATIONALE: If the authorization requirement vanished overnight, presidents would initiate hostilities at discretion, Congress would lose its principal structural leverage over war apart from appropriations, allies and adversaries would recalibrate expectations, and service members would deploy under a different legal justification. The branches, the military establishment, and the alliance system would reorganize around executive initiative.
% FOUNDING_PROBLEM: How can a republic commit to war without either a single person dragging it into war or a legislature being too slow to defend it? The constitutional answer split the war decision: Congress declares war and raises armies; the president commands them.
% FOUNDING_PROBLEM_CORROBORATION: Attested from outside the benefiting parties by the Article I text itself, Federalist 69 and 74, the War Powers Resolution's findings, cross-administration congressional testimony, and independent constitutional scholarship. The executive branch attests a different founding problem (speed and flexibility in a changed threat environment) and treats the original as superseded; no court has resolved which genealogy governs.
narrative_ontology:disappearance_verdict(war_powers_allocation__congressional_primacy_reading, world_rearranges).
narrative_ontology:founding_problem_status(war_powers_allocation__congressional_primacy_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(war_powers_allocation__congressional_primacy_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(war_powers_allocation__congressional_primacy_reading, 'none', 1).
narrative_ontology:epsilon_provenance(war_powers_allocation__congressional_primacy_reading, 0.66, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(war_powers_allocation__congressional_primacy_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(war_powers_allocation__congressional_primacy_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(war_powers_allocation__congressional_primacy_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored independently of the claimed type. Extractiveness (0.66 at the end of the interval) is substantial because the arrangement transfers war-initiating discretion out of the branch that constitutionally holds it, and the costs fall on people who did not decide. Suppression (0.72) is higher than extraction because the alternative of prior authorization collapses once forces are committed: refusing authorization then means defunding troops in contact. Theater (0.55) is moderate-high: the War Powers reporting requirement and the sixty-day clock are formally maintained and rarely enforced, so a growing share of the machinery's activity is procedural display. Accessibility collapse (0.6) records that the constitutional alternative is understood but hard to reach; resistance (0.45) records real but intermittent opposition from Congress, courts, and public opinion. The measurement series run on one shared grid (1973, 1983, 1993, 2003, 2013, 2023): extraction accumulates with each campaign initiated without fresh authorization, suppression rises as the accomplished-fact mechanism hardens, and theater rises as the reporting framework is maintained without being enforced.
 *
 * PERSPECTIVAL GAP:
 *   From the executive seat the arrangement is a working allocation: the president acts, Congress is consulted, funds are appropriated, and the country is defended. From Congress's seat the same events read as a transfer of its constitutional power by accomplished fact. From service members and the public the constitutional question is remote from the costs they actually bear. The engine computes these seat classifications from power and exit, not from this prose.
 *
 * DIRECTIONALITY LOGIC:
 *   The executive branch is the structural beneficiary: it holds the agenda, gains discretion, and has arbitrage-grade exit through interpretive first-move. Defense contractors are secondary beneficiaries with mobile exit. Congress, service members, and the public are targets: they bear the costs and have constrained exit. Courts sit analytical; foreign civilians are excluded and trapped. No directionality overrides are authored: the beneficiary/victim declarations plus exit options already produce the right ordering, and an override keyed to the institutional power atom would wrongly apply to Congress and the courts as well as to the executive.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether the authorization requirement is still coordination, has become extraction, or has atrophied into performance. Claiming tangled rope keeps both components in view: the war decision still needs a legitimate procedure (coordination), and the procedure still transfers power and cost asymmetrically (extraction). If the War Powers clock is fully ignored and Congress stops even ratifying, the theater ratio and the extraction trend would justify a snare or piton reading; if Congress reasserts prior authorization, extraction falls toward rope. This reading holds the mandate is live but defeated, not obsolete.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This constraint is one reading of the war_powers_allocation kernel: the congressional primacy reading. Where do the sibling readings (inherent_executive_reading, functional_accommodation_reading) locate their disagreement with it?',
    'Compare the readings'' stories on the same kernel: each declares its own authorization threshold, beneficiary/victim structure, and exit conditions. The disagreement is located at the threshold for unilateral force (immediate defense vs. imminent threat vs. national interest) and at who bears the burden of justification.',
    'If the disagreement is located in empirical threat conditions, the functional_accommodation reading could absorb this one; if it is located in the text''s assignment of the war power, the readings are structurally distinct constraints with different extractiveness.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Where this reading disagrees with its siblings on the war_powers_allocation kernel.').

omega_variable(
    authorization_threshold_uncertainty,
    'What counts as ''immediate defense''? Is the boundary self-defense of forces, imminent attack, or national interest?',
    'Case-by-case examination of operations initiated without prior authorization, comparing the stated legal justification against the documented threat timeline.',
    'A broad boundary makes the authorization requirement nearly vacuous; a narrow one makes most post-1945 operations unauthorized. The measured suppression depends on which boundary the arrangement actually enforces.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(authorization_threshold_uncertainty, empirical, 'The boundary of the immediate-defense exception.').

omega_variable(
    inherent_authority_scope,
    'Where does Article II authority end and Article I authority begin for limited, non-imminent uses of force?',
    'Judicial resolution (unlikely given the political question doctrine) or a binding congressional-executive framework statute with enforceable consultation and reporting.',
    'If Article II covers a substantial zone of unilateral action, the extraction measured here is the price of a genuine constitutional allocation rather than a capture of it.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(inherent_authority_scope, conceptual, 'The unresolved boundary between executive and legislative war authority.').

omega_variable(
    extraction_incidence,
    'Does the extraction accrue to the executive as an institution, to incumbent presidents politically, or to the defense establishment materially?',
    'Follow discretion and money across authorized and unauthorized operations: executive-branch legal memoranda, appropriations, and contract awards.',
    'If the gains accrue mainly to the defense establishment, gain_flow should name defense_contractors rather than executive_branch, and the capture reading strengthens.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(extraction_incidence, empirical, 'Who actually receives what the arrangement extracts.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(war_powers_allocation__congressional_primacy_reading, 1973, 2023).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(war__tr_t1973, war_powers_allocation__congressional_primacy_reading, theater_ratio, 1973, 0.2).
narrative_ontology:measurement(war__tr_t1983, war_powers_allocation__congressional_primacy_reading, theater_ratio, 1983, 0.3).
narrative_ontology:measurement(war__tr_t1993, war_powers_allocation__congressional_primacy_reading, theater_ratio, 1993, 0.38).
narrative_ontology:measurement(war__tr_t2003, war_powers_allocation__congressional_primacy_reading, theater_ratio, 2003, 0.45).
narrative_ontology:measurement(war__tr_t2013, war_powers_allocation__congressional_primacy_reading, theater_ratio, 2013, 0.5).
narrative_ontology:measurement(war__tr_t2023, war_powers_allocation__congressional_primacy_reading, theater_ratio, 2023, 0.55).

% Extraction over time
narrative_ontology:measurement(war__be_t1973, war_powers_allocation__congressional_primacy_reading, base_extractiveness, 1973, 0.42).
narrative_ontology:measurement(war__be_t1983, war_powers_allocation__congressional_primacy_reading, base_extractiveness, 1983, 0.48).
narrative_ontology:measurement(war__be_t1993, war_powers_allocation__congressional_primacy_reading, base_extractiveness, 1993, 0.52).
narrative_ontology:measurement(war__be_t2003, war_powers_allocation__congressional_primacy_reading, base_extractiveness, 2003, 0.58).
narrative_ontology:measurement(war__be_t2013, war_powers_allocation__congressional_primacy_reading, base_extractiveness, 2013, 0.62).
narrative_ontology:measurement(war__be_t2023, war_powers_allocation__congressional_primacy_reading, base_extractiveness, 2023, 0.66).

% Suppression requirement over time
narrative_ontology:measurement(war__su_t1973, war_powers_allocation__congressional_primacy_reading, suppression_requirement, 1973, 0.4).
narrative_ontology:measurement(war__su_t1983, war_powers_allocation__congressional_primacy_reading, suppression_requirement, 1983, 0.48).
narrative_ontology:measurement(war__su_t1993, war_powers_allocation__congressional_primacy_reading, suppression_requirement, 1993, 0.55).
narrative_ontology:measurement(war__su_t2003, war_powers_allocation__congressional_primacy_reading, suppression_requirement, 2003, 0.62).
narrative_ontology:measurement(war__su_t2013, war_powers_allocation__congressional_primacy_reading, suppression_requirement, 2013, 0.68).
narrative_ontology:measurement(war__su_t2023, war_powers_allocation__congressional_primacy_reading, suppression_requirement, 2023, 0.72).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(war_powers_allocation__congressional_primacy_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(war_powers_allocation__congressional_primacy_reading, war_powers_allocation__inherent_executive_reading).
narrative_ontology:affects_constraint(war_powers_allocation__congressional_primacy_reading, war_powers_allocation__functional_accommodation_reading).

% DUAL FORMULATION NOTE:
% The war_powers_allocation kernel is held in common by three readings that disagree on the authorization threshold. This story is the congressional primacy reading. Siblings: inherent_executive_reading (Article II supplies independent authority) and functional_accommodation_reading (context-varying allocation). They share the kernel but instantiate different constraints with different beneficiary/victim structures and different extractiveness.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
