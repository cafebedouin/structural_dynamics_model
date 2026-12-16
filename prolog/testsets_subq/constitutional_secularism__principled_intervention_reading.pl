% ============================================================================
% CONSTRAINT STORY: constitutional_secularism__principled_intervention_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_constitutional_secularism__principled_intervention_reading, []).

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
    narrative_ontology:measurement_basis/2,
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
 *   constraint_id: constitutional_secularism__principled_intervention_reading
 *   human_readable: State Reform Jurisdiction over Religious Affairs
 *   domain: constitutional/political/religious-governance
 *
 * SUMMARY:
 *   A constitutional order grants the state jurisdiction to enter religious
 *   institutions when reform or the protection of weaker sections requires
 *   it, leaving a presumption of autonomy where it does not. The jurisdiction
 *   is administered by legislatures that select targets and by courts that
 *   decide which practices count as religion at all. Its defining feature is
 *   that it is differential by design: the same power that opens a temple to
 *   formerly excluded worshippers can leave a personal-law regime untouched,
 *   and both choices are justified with the same reform vocabulary. This
 *   story authors the arrangement as one reading of a contested kernel,
 *   describing only that reading's own structure: the state is neither walled
 *   off from religion nor subordinate to it, but authorized to act on a
 *   showing of reform, with the showing adjudicated by the same institutions
 *   that act. The metrics describe what the arrangement does rather than what
 *   it claims; they are authored independently of the claimed type, and the
 *   engine's computed classification is the measurement taken from them.
 *
 * KEY AGENTS:
 *   - - state_legislature_and_executive: Agenda setter and the seat where transferred authority accumulates (institutional/arbitrage) â selects which communities' institutions are opened.
 *   - - constitutional_courts: Agenda setter and doctrinal gatekeeper (institutional/arbitrage) â decides what counts as protected religion.
 *   - - women_within_regulated_communities: Named beneficiary and partial payer (powerless/constrained) â relieved where the state acts, bound where it does not, rarely a party.
 *   - - devout_practitioners_of_regulated_communities: Primary target of the authority transfer (powerless/identity_locked) â lose self-governance whether or not the reform helps them.
 *   - - religious_community_leadership: Organized target (organized/constrained) â loses jurisdiction with each intervention.
 *   - - minority_religious_institutions: Unevenly treated target (organized/constrained) â experiences the doctrine's selectivity as the main fact about it.
 *   - - reformist_movements_within_communities: Beneficiary and lever-puller (moderate/mobile) â converts an internal argument into a constitutional claim.
 *   - - majoritarian_political_mobilizers: Beneficiary of the discretion rather than the reform (organized/mobile) â directs jurisdiction asymmetrically.
 *   - - non_believers_and_secular_critics: Excluded voice (moderate/mobile) â would dissolve the question rather than answer it.
 *   - - constitutional_law_scholars: Analytical observer (analytical/analytical) â holds no share of the transfer and bears none of it.
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(constitutional_secularism__principled_intervention_reading, 0.55).
domain_priors:suppression_score(constitutional_secularism__principled_intervention_reading, 0.6).
domain_priors:theater_ratio(constitutional_secularism__principled_intervention_reading, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(constitutional_secularism__principled_intervention_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(constitutional_secularism__principled_intervention_reading, suppression_requirement, 0.6).
narrative_ontology:constraint_metric(constitutional_secularism__principled_intervention_reading, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(constitutional_secularism__principled_intervention_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(constitutional_secularism__principled_intervention_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(constitutional_secularism__principled_intervention_reading, tangled_rope).
narrative_ontology:human_readable(constitutional_secularism__principled_intervention_reading, "State Reform Jurisdiction over Religious Affairs").
narrative_ontology:topic_domain(constitutional_secularism__principled_intervention_reading, "constitutional/political/religious-governance").

domain_priors:requires_active_enforcement(constitutional_secularism__principled_intervention_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(constitutional_secularism__principled_intervention_reading, '2ec0c59a-c5eb-45b4-9fa8-f7874305d6ca').
narrative_ontology:cs_kernel_codification('2ec0c59a-c5eb-45b4-9fa8-f7874305d6ca', fixed_text).
narrative_ontology:cs_authority_grounding('2ec0c59a-c5eb-45b4-9fa8-f7874305d6ca', lineage).
narrative_ontology:cs_interpretation_layer_present('2ec0c59a-c5eb-45b4-9fa8-f7874305d6ca').
narrative_ontology:cs_reading_relation('2ec0c59a-c5eb-45b4-9fa8-f7874305d6ca', constitutional_secularism__strict_neutrality_reading, coexists_with).
narrative_ontology:cs_reading_relation('2ec0c59a-c5eb-45b4-9fa8-f7874305d6ca', constitutional_secularism__reformist_reading, influences).
narrative_ontology:cs_axiom('2ec0c59a-c5eb-45b4-9fa8-f7874305d6ca', foundational, reform_objective_legitimates_differential_intervention).
narrative_ontology:cs_axiom_status(reform_objective_legitimates_differential_intervention, holdable).
narrative_ontology:cs_axiom_grounding('2ec0c59a-c5eb-45b4-9fa8-f7874305d6ca', reform_objective_legitimates_differential_intervention, conventional).
narrative_ontology:cs_axiom('2ec0c59a-c5eb-45b4-9fa8-f7874305d6ca', foundational, religious_autonomy_bounded_by_members_rights).
narrative_ontology:cs_axiom_status(religious_autonomy_bounded_by_members_rights, holdable).
narrative_ontology:cs_axiom_grounding('2ec0c59a-c5eb-45b4-9fa8-f7874305d6ca', religious_autonomy_bounded_by_members_rights, deontological).
narrative_ontology:cs_created_at('2ec0c59a-c5eb-45b4-9fa8-f7874305d6ca', '').
narrative_ontology:cs_kernel_id(constitutional_secularism__principled_intervention_reading, constitutional_secularism).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(constitutional_secularism__principled_intervention_reading, women_within_regulated_communities).
narrative_ontology:constraint_beneficiary(constitutional_secularism__principled_intervention_reading, reformist_movements_within_communities).
narrative_ontology:constraint_beneficiary(constitutional_secularism__principled_intervention_reading, majoritarian_political_mobilizers).
narrative_ontology:constraint_victim(constitutional_secularism__principled_intervention_reading, devout_practitioners_of_regulated_communities).
narrative_ontology:constraint_victim(constitutional_secularism__principled_intervention_reading, religious_community_leadership).
narrative_ontology:constraint_victim(constitutional_secularism__principled_intervention_reading, minority_religious_institutions).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(constitutional_secularism__principled_intervention_reading, women_within_regulated_communities).
narrative_ontology:constraint_vindicates(constitutional_secularism__principled_intervention_reading, constitutional_reform_mandate).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Holds the constitutional jurisdiction to enter religious institutions for reform and decides when to use it. Its discretion is the arrangement's central moving part: it can open one community's institutions and leave another's untouched while using the same justifying vocabulary for both. Authority over a domain that community bodies previously governed accumulates here, and the electoral coalition that staffs the seat rewards or punishes how it is spent.
narrative_ontology:constraint_stakeholder(constitutional_secularism__principled_intervention_reading, state_legislature_and_executive, agenda_setter,
    institutional, generational, arbitrage, national).

% Interprets what counts as religion shielded from the state and what counts as a practice open to reform. The inquiry into which practices are essential hands it the power to decide what is protected, and its doctrine has moved substantially across the interval without any legislative act. It can revise the standard on its own, so its discretion is itself part of what the arrangement distributes.
narrative_ontology:constraint_stakeholder(constitutional_secularism__principled_intervention_reading, constitutional_courts, agenda_setter,
    institutional, generational, arbitrage, national).

% Gain when the state opens an institution or invalidates a practice that bound them, and pay when it declines to act on the community whose rules govern them or acts in ways that override their own account of their religious life. They are rarely parties to the proceedings that decide which of these happens: the state, the courts, and community leadership each speak about them, and their own testimony enters only if someone admits it.
narrative_ontology:constraint_stakeholder(constitutional_secularism__principled_intervention_reading, women_within_regulated_communities, beneficiary,
    powerless, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(constitutional_secularism__principled_intervention_reading, women_within_regulated_communities, payer).

% Hold the regulated practice as constitutive of who they are. A judgment that a practice is not essential does not change their attachment to it; it changes only whether the state may override them. Leaving the practice would mean leaving their community and, on their own account, themselves, so the cost of the authority transfer falls on them whether or not the reform benefits anyone else.
narrative_ontology:constraint_stakeholder(constitutional_secularism__principled_intervention_reading, devout_practitioners_of_regulated_communities, payer,
    powerless, biographical, identity_locked, national).

% Administers the trusts, temples, mosques, and personal-law bodies the state can enter. They lose jurisdiction with each intervention and retain it where the state chooses not to act. Their position differs sharply by community: the bodies reformed earliest have least left to lose, while those whose autonomy was protected longest are most exposed when the doctrine shifts.
narrative_ontology:constraint_stakeholder(constitutional_secularism__principled_intervention_reading, religious_community_leadership, payer,
    organized, generational, constrained, national).

% Read the reform jurisdiction as applied unevenly. Constitutional protections for minorities have shielded them at some moments and left them exposed at others, and they observe that what counts as 'reform' has tracked the coalition in office. They have no exit from the state's jurisdiction except continued litigation, and litigation itself is decided by the same courts that define what their religion is.
narrative_ontology:constraint_stakeholder(constitutional_secularism__principled_intervention_reading, minority_religious_institutions, payer,
    organized, generational, constrained, national).

% Pursue changes that internal governance blocks. The jurisdiction gives them an external lever: an argument they cannot win inside can be converted into a constitutional claim outside. They benefit from the arrangement without controlling it, and where their agenda and the state's diverge the state's version is the one that gets adjudicated.
narrative_ontology:constraint_stakeholder(constitutional_secularism__principled_intervention_reading, reformist_movements_within_communities, beneficiary,
    moderate, biographical, mobile, national).

% Gain from the discretion the arrangement grants rather than from the reforms it delivers. They can direct the reform jurisdiction at one community's institutions while defending another's, and the reform vocabulary legitimates the asymmetry. Their position depends on holding the state seat, not on any particular doctrine, so they can change targets without changing arguments.
narrative_ontology:constraint_stakeholder(constitutional_secularism__principled_intervention_reading, majoritarian_political_mobilizers, beneficiary,
    organized, generational, mobile, national).

% Object that the framework grants religion a protected domain at all and that 'reform' names the state choosing which theology to enforce. They are not parties to the essential-practices inquiry; their position would dissolve the question the courts are asking rather than answer it. Their objections surface in scholarship and dissenting opinions, not in dispositions.
narrative_ontology:constraint_stakeholder(constitutional_secularism__principled_intervention_reading, non_believers_and_secular_critics, excluded,
    moderate, biographical, mobile, national).

% Map the doctrine's movement across jurisdictions and argue whether principled distance is a coherent position or a name for unprincipled discretion. They take no share of the authority transfer and bear none of it; their readings enter the courts' reasoning indirectly and at a delay.
narrative_ontology:constraint_stakeholder(constitutional_secularism__principled_intervention_reading, constitutional_law_scholars, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(constitutional_secularism__principled_intervention_reading, state_legislature_and_executive).
narrative_ontology:fixing_cost_class(constitutional_secularism__principled_intervention_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Solves a collective-action problem that community governance cannot solve internally: a member bound by a practice cannot change it when the body that administers the practice is also the body that adjudicates challenges to it, and individual exit is too costly to function as a remedy. The state supplies an external decision procedure and an enforcement mechanism, which is what makes reform possible rather than merely desirable.
% TRANSFER_FUNCTION: Moves authority over religious practice, property, and membership from community institutions to legislatures and courts, and moves the relief that authority can produce to the members it shields (access to worship, maintenance, divorce terms) plus the political credit for delivering it to whichever coalition directs the state seat.
% ABSENT_VOICES: The members the doctrine names as weaker sections are mostly absent as parties: they appear as the object of someone else's characterization rather than as litigants with their own account. Practitioners who hold a regulated practice as central to their identity appear only as respondents, never as authors of the question. Non-believers are absent because the framework's premise, that religion is a protected domain to be reformed, excludes their objection before the inquiry begins.
% DISAPPEARANCE_RATIONALE: Overnight loss of the reform jurisdiction would return temple entry, maintenance, divorce, and succession to community adjudication, changing the legal position of every person governed by religious personal law; the litigation economy around essential practices would end; and the state seat would lose the authority that currently accumulates to it. Something would rearrange for nearly every named seat, which is what distinguishes this arrangement from a natural fact.
% FOUNDING_PROBLEM: The constitutional founding faced a specific institutional fact: religious bodies administered much of the social structure of inequality in the new state, including exclusion from worship and personal law governing marriage and inheritance, and internal reform was blocked precisely because the body that would have to reform was the body that benefited from the arrangement. The reform jurisdiction was written to give the state a limited external lever, with autonomy as the residual rule.
% FOUNDING_PROBLEM_CORROBORATION: The state and the courts attest the problem is live, citing ongoing exclusion and pending personal-law questions, but they are the arrangement's administrators and their testimony is not independent of it. Outside the beneficiary set, legal historians document that the intervention power was applied unevenly across communities from the outset; feminist and Dalit movements corroborate the problem while disputing the state's selection of targets and its habit of speaking for the protected; community leadership corroborates that the problem existed while denying that the state is the right solver. No single outside source attests the problem in the state's own terms.
narrative_ontology:disappearance_verdict(constitutional_secularism__principled_intervention_reading, world_rearranges).
narrative_ontology:founding_problem_status(constitutional_secularism__principled_intervention_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(constitutional_secularism__principled_intervention_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(constitutional_secularism__principled_intervention_reading, 'none', 1).
narrative_ontology:epsilon_provenance(constitutional_secularism__principled_intervention_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(constitutional_secularism__principled_intervention_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(constitutional_secularism__principled_intervention_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(constitutional_secularism__principled_intervention_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Base extractiveness is 0.55: substantial, because the arrangement transfers authority over religious life to the state and applies unevenly across communities, but not overwhelming, because the reforms it has delivered are real for the people they reached. Suppression is 0.60 because persistence depends on active enforcement through courts, temple administration, and criminal law rather than on the participants' preference. Theater is 0.40: the essential-practices inquiry is genuinely indeterminate and a nontrivial share of judicial activity consists of characterizing practices rather than protecting or reforming anyone. Accessibility collapse is 0.45 because internal exit and internal reform remain available alternatives, and resistance is 0.55 because the regulated communities actively contest each intervention. The measurement series runs on one shared eight-point grid so every tracked metric is authored at every examined time point; the peaks at the majoritarian consolidation period reflect the shift from reform-driven to coalition-driven use of the same jurisdiction, and the dip afterward reflects the doctrine's partial liberalization.
 *
 * PERSPECTIVAL GAP:
 *   From the state and court seats the arrangement is a legitimate, hard-won jurisdiction that answers a real institutional failure and must be exercised carefully. From the community-leadership and practitioner seats the same structure is an external authority deciding what their religion is, applied unevenly and justified by vocabulary that cannot be contested from inside. From the women's seats it is both: the only lever that has ever moved the governing institutions, and a lever held by people who do not consult them. The engine computes these divergences from the declared structural data; the authored claim does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   The state and the courts sit at the beneficiary end: they gain authority, hold discretion over its use, and can change stance at low cost. Devout practitioners and community leadership sit at the target end: the transfer costs them self-governance and their exit is either identity-constituting or too expensive to exercise. Women within regulated communities sit nearer the middle than either list alone suggests: they are the named beneficiaries of the jurisdiction and the people most exposed when it is withdrawn, which is why they carry a secondary payer role. Reformist movements are beneficiaries with real alternatives, so their directionality stays well short of target. Majoritarian mobilizers are beneficiaries of the discretion itself, not of the reform, and non-believers are excluded rather than coordinated, since the framework's premise excludes their objection before it is heard.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether this is coordination with overhead or extraction with a coordination story. Pure coordination would erase the differential application across communities and the fact that the state captures the transferred authority. Pure extraction would erase the temple-entry, maintenance, and divorce outcomes that community governance did not produce on its own. The declared structural data carry both: beneficiaries, victims, and active enforcement, which is why the arrangement is claimed as a hybrid rather than either pole. The piton question is separate and live: the essential-practices doctrine has thinned into characterization work whose results are hard to predict from its stated test, and the theater ratio of 0.40 records that without yet making the constraint mostly performance. The R5 mismatch check is the diagnostic that matters here: the founding problem is contested, and the disappearance verdict is that the world rearranges, so the genealogy is not the zombie pattern of a dead problem propping up a live institution, but it is also not a clean case of a live problem well served.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_contest,
    'This story is one reading of the constitutional_secularism kernel: can a reform objective legitimate differential state treatment of religions, or does equal distance forbid the entry altogether? The sibling readings answer differently and the answer changes the beneficiary set.',
    'Comparative analysis of the readings over the same kernel text: author each reading''s epsilon and per-seat directionality and compare where the structural elements diverge. The disagreement is located specifically on whether the reform showing legitimates the differential, which determines whether religious communities are beneficiaries of a shield or targets of an authorized intrusion.',
    'If the strict neutrality reading is correct, this arrangement''s extractiveness is much higher, the state seat moves from beneficiary toward target, and the community seats move toward beneficiary. If the reformist reading is correct, extractiveness is lower for the protected members and higher for the community seats. This reading''s classification is stable only under its own premises.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_contest, conceptual, 'Reading-relative assessment of the constitutional secularism kernel.').

omega_variable(
    differential_application_capture,
    'Does the reform justification get captured by majoritarian projects, so that the state enters one community''s institutions and protects another''s using identical vocabulary?',
    'Cross-community comparison across the interval: legislative action on personal law, the communities whose practices were judicially examined, and the petitions admitted versus declined. Capture is indicated if intervention frequency tracks the electoral coalition rather than internal demand for reform.',
    'If capture is systematic, the arrangement is closer to extraction than to coordination and the weaker-sections justification functions as cover; if the differential is explained by differing internal demand, the coordination function is genuine and the extraction measure is mostly the ordinary cost of adjudication.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(differential_application_capture, empirical, 'Whether reform jurisdiction tracks reform or tracks the coalition in office.').

omega_variable(
    who_defines_weaker_sections,
    'Is ''weaker sections'' defined by the state, by the courts, by community institutions, or by the affected members themselves? Each definition yields a different beneficiary set.',
    'Comparison of the parties'' own accounts in litigation with the courts'' framing of the protected interest, and review of whether members seeking relief are represented by their own counsel or spoken for by state or community representatives.',
    'If the category is defined by the state, women within regulated communities are beneficiaries in the state''s account but payers in their own, and their directionality shifts substantially toward target; the beneficiary list itself would need revision.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(who_defines_weaker_sections, conceptual, 'The indeterminacy of the protected-section category.').

omega_variable(
    essential_practices_determinacy,
    'What is the constitutional status of the essential-practices inquiry: a doctrinal test with real content, or an open-ended discretion that itself distributes authority?',
    'Analysis of the doctrine''s reversals and of whether practice classifications are stable across benches with comparable facts; comparison with jurisdictions that protect practices by text rather than by judicial characterization.',
    'If the inquiry is discretionary, a large share of the measured extraction is judicial authority rather than state reform jurisdiction, the theater ratio is higher than authored, and the coordination function is weaker than the claim supposes.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(essential_practices_determinacy, empirical, 'Whether the essential-practices test constrains or merely authorizes.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(constitutional_secularism__principled_intervention_reading, 0, 70).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(cons_tr_t0, constitutional_secularism__principled_intervention_reading, theater_ratio, 0, 0.22).
narrative_ontology:measurement_basis(cons_tr_t0, observed).
narrative_ontology:measurement(cons_tr_t10, constitutional_secularism__principled_intervention_reading, theater_ratio, 10, 0.26).
narrative_ontology:measurement_basis(cons_tr_t10, observed).
narrative_ontology:measurement(cons_tr_t20, constitutional_secularism__principled_intervention_reading, theater_ratio, 20, 0.31).
narrative_ontology:measurement_basis(cons_tr_t20, observed).
narrative_ontology:measurement(cons_tr_t30, constitutional_secularism__principled_intervention_reading, theater_ratio, 30, 0.38).
narrative_ontology:measurement_basis(cons_tr_t30, observed).
narrative_ontology:measurement(cons_tr_t40, constitutional_secularism__principled_intervention_reading, theater_ratio, 40, 0.44).
narrative_ontology:measurement_basis(cons_tr_t40, observed).
narrative_ontology:measurement(cons_tr_t50, constitutional_secularism__principled_intervention_reading, theater_ratio, 50, 0.38).
narrative_ontology:measurement_basis(cons_tr_t50, observed).
narrative_ontology:measurement(cons_tr_t60, constitutional_secularism__principled_intervention_reading, theater_ratio, 60, 0.4).
narrative_ontology:measurement_basis(cons_tr_t60, observed).
narrative_ontology:measurement(cons_tr_t70, constitutional_secularism__principled_intervention_reading, theater_ratio, 70, 0.4).
narrative_ontology:measurement_basis(cons_tr_t70, observed).

% Extraction over time
narrative_ontology:measurement(cons_be_t0, constitutional_secularism__principled_intervention_reading, base_extractiveness, 0, 0.4).
narrative_ontology:measurement_basis(cons_be_t0, observed).
narrative_ontology:measurement(cons_be_t10, constitutional_secularism__principled_intervention_reading, base_extractiveness, 10, 0.44).
narrative_ontology:measurement_basis(cons_be_t10, observed).
narrative_ontology:measurement(cons_be_t20, constitutional_secularism__principled_intervention_reading, base_extractiveness, 20, 0.48).
narrative_ontology:measurement_basis(cons_be_t20, observed).
narrative_ontology:measurement(cons_be_t30, constitutional_secularism__principled_intervention_reading, base_extractiveness, 30, 0.5).
narrative_ontology:measurement_basis(cons_be_t30, observed).
narrative_ontology:measurement(cons_be_t40, constitutional_secularism__principled_intervention_reading, base_extractiveness, 40, 0.56).
narrative_ontology:measurement_basis(cons_be_t40, observed).
narrative_ontology:measurement(cons_be_t50, constitutional_secularism__principled_intervention_reading, base_extractiveness, 50, 0.54).
narrative_ontology:measurement_basis(cons_be_t50, observed).
narrative_ontology:measurement(cons_be_t60, constitutional_secularism__principled_intervention_reading, base_extractiveness, 60, 0.54).
narrative_ontology:measurement_basis(cons_be_t60, observed).
narrative_ontology:measurement(cons_be_t70, constitutional_secularism__principled_intervention_reading, base_extractiveness, 70, 0.55).
narrative_ontology:measurement_basis(cons_be_t70, observed).

% Suppression requirement over time
narrative_ontology:measurement(cons_su_t0, constitutional_secularism__principled_intervention_reading, suppression_requirement, 0, 0.34).
narrative_ontology:measurement_basis(cons_su_t0, observed).
narrative_ontology:measurement(cons_su_t10, constitutional_secularism__principled_intervention_reading, suppression_requirement, 10, 0.38).
narrative_ontology:measurement_basis(cons_su_t10, observed).
narrative_ontology:measurement(cons_su_t20, constitutional_secularism__principled_intervention_reading, suppression_requirement, 20, 0.44).
narrative_ontology:measurement_basis(cons_su_t20, observed).
narrative_ontology:measurement(cons_su_t30, constitutional_secularism__principled_intervention_reading, suppression_requirement, 30, 0.5).
narrative_ontology:measurement_basis(cons_su_t30, observed).
narrative_ontology:measurement(cons_su_t40, constitutional_secularism__principled_intervention_reading, suppression_requirement, 40, 0.56).
narrative_ontology:measurement_basis(cons_su_t40, observed).
narrative_ontology:measurement(cons_su_t50, constitutional_secularism__principled_intervention_reading, suppression_requirement, 50, 0.5).
narrative_ontology:measurement_basis(cons_su_t50, observed).
narrative_ontology:measurement(cons_su_t60, constitutional_secularism__principled_intervention_reading, suppression_requirement, 60, 0.55).
narrative_ontology:measurement_basis(cons_su_t60, observed).
narrative_ontology:measurement(cons_su_t70, constitutional_secularism__principled_intervention_reading, suppression_requirement, 70, 0.6).
narrative_ontology:measurement_basis(cons_su_t70, observed).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(constitutional_secularism__principled_intervention_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(constitutional_secularism__principled_intervention_reading, constitutional_secularism__strict_neutrality_reading).
narrative_ontology:affects_constraint(constitutional_secularism__principled_intervention_reading, constitutional_secularism__reformist_reading).

% DUAL FORMULATION NOTE:
% One of three readings of the constitutional_secularism kernel, decomposed under the epsilon-invariance principle: the label 'secularism' covers structurally distinct claims about the state's relation to religion, each with its own beneficiary set and its own extraction profile. This reading holds that the state may enter religious affairs on a showing of reform or protection of weaker sections; the strict neutrality reading holds that it may not enter at all; the reformist reading holds that it must enter where oppression is shown. The readings share the kernel text and differ on the state seat's directionality and on the size of the protected domain, which is why they are separate constraints rather than one constraint with a measurement parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
