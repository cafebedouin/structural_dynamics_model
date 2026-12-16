% ============================================================================
% CONSTRAINT STORY: basic_law_interpretive_boundary__balanced_contestation_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_basic_law_interpretive_boundary__balanced_contestation_reading, []).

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
 *   constraint_id: basic_law_interpretive_boundary__balanced_contestation_reading
 *   human_readable: Basic Law Interpretive Boundary (Balanced Contestation Reading)
 *   domain: legal/constitutional
 *
 * SUMMARY:
 *   This constraint is the interpretive boundary created when a written
 *   constitution's foundational laws empower a court to review legislation
 *   while the elected legislature retains ultimate sovereign authority. The
 *   court interprets within its jurisdictional domain; the legislature can
 *   respond by amendment, jurisdiction regulation, or ordinary legislation;
 *   the executive enforces judgments and mediates appointments. The boundary
 *   is neither judicial supremacy nor unrestrained parliamentary sovereignty:
 *   each institution's authority is legitimate but bounded, and the resulting
 *   dialogue is the mechanism through which constitutional meaning is
 *   produced. The constraint's extraction is moderate and distributed: it
 *   coordinates a legal order, but it also transfers authority to both
 *   institutions and imposes uncertainty, delay, and compliance costs on
 *   litigants and political minorities.
 *
 * KEY AGENTS:
 *   - constitutional_court: Primary interpreter (institutional/constrained) â exercises bounded review
 *   - knesset_legislature: Sovereign agenda-setter (institutional/mobile) â retains ultimate authority
 *   - executive_government: Enforcement intermediary (institutional/constrained)
 *   - individual_petitioners: Primary target (powerless/trapped) â bears uncertainty and cost
 *   - opposition_minorities: Secondary target (organized/constrained)
 *   - non_citizen_residents: Excluded voice (powerless/constrained)
 *   - international_treaty_bodies: Normative observer (institutional/analytical)
 *   - comparative_constitutional_scholars: Analytical observer (analytical/analytical)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(basic_law_interpretive_boundary__balanced_contestation_reading, 0.46).
domain_priors:suppression_score(basic_law_interpretive_boundary__balanced_contestation_reading, 0.38).
domain_priors:theater_ratio(basic_law_interpretive_boundary__balanced_contestation_reading, 0.32).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(basic_law_interpretive_boundary__balanced_contestation_reading, extractiveness, 0.46).
narrative_ontology:constraint_metric(basic_law_interpretive_boundary__balanced_contestation_reading, suppression_requirement, 0.38).
narrative_ontology:constraint_metric(basic_law_interpretive_boundary__balanced_contestation_reading, theater_ratio, 0.32).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(basic_law_interpretive_boundary__balanced_contestation_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(basic_law_interpretive_boundary__balanced_contestation_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(basic_law_interpretive_boundary__balanced_contestation_reading, tangled_rope).
narrative_ontology:human_readable(basic_law_interpretive_boundary__balanced_contestation_reading, "Basic Law Interpretive Boundary (Balanced Contestation Reading)").
narrative_ontology:topic_domain(basic_law_interpretive_boundary__balanced_contestation_reading, "legal/constitutional").

domain_priors:requires_active_enforcement(basic_law_interpretive_boundary__balanced_contestation_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(basic_law_interpretive_boundary__balanced_contestation_reading, 'aed48988-c04f-492b-8393-b6a08aa5a600').
narrative_ontology:cs_kernel_codification('aed48988-c04f-492b-8393-b6a08aa5a600', formalized).
narrative_ontology:cs_authority_grounding('aed48988-c04f-492b-8393-b6a08aa5a600', distributed).
narrative_ontology:cs_reading_relation('aed48988-c04f-492b-8393-b6a08aa5a600', basic_law_interpretive_boundary__judicial_supremacy_reading, forecloses).
narrative_ontology:cs_reading_relation('aed48988-c04f-492b-8393-b6a08aa5a600', basic_law_interpretive_boundary__parliamentary_sovereignty_reading, influences).
narrative_ontology:cs_axiom('aed48988-c04f-492b-8393-b6a08aa5a600', foundational, interpretive_finality_is_shared_not_vested).
narrative_ontology:cs_axiom_status(interpretive_finality_is_shared_not_vested, holdable).
narrative_ontology:cs_axiom_grounding('aed48988-c04f-492b-8393-b6a08aa5a600', interpretive_finality_is_shared_not_vested, conventional).
narrative_ontology:cs_axiom('aed48988-c04f-492b-8393-b6a08aa5a600', secondary, international_obligations_bind_sovereign_interpretation).
narrative_ontology:cs_axiom_status(international_obligations_bind_sovereign_interpretation, holdable).
narrative_ontology:cs_axiom_grounding('aed48988-c04f-492b-8393-b6a08aa5a600', international_obligations_bind_sovereign_interpretation, deontological).
narrative_ontology:cs_reference_frame('aed48988-c04f-492b-8393-b6a08aa5a600', bounded_dual_authority_framework).
narrative_ontology:cs_drift_state('aed48988-c04f-492b-8393-b6a08aa5a600', contemporary_executive_pressure, gap(authority_erosion, substantial, false)).
narrative_ontology:cs_created_at('aed48988-c04f-492b-8393-b6a08aa5a600', '').
narrative_ontology:cs_kernel_id(basic_law_interpretive_boundary__balanced_contestation_reading, basic_law_interpretive_boundary).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(basic_law_interpretive_boundary__balanced_contestation_reading, constitutional_court).
narrative_ontology:constraint_beneficiary(basic_law_interpretive_boundary__balanced_contestation_reading, knesset_legislature).
narrative_ontology:constraint_victim(basic_law_interpretive_boundary__balanced_contestation_reading, individual_petitioners).
narrative_ontology:constraint_victim(basic_law_interpretive_boundary__balanced_contestation_reading, opposition_minorities).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(basic_law_interpretive_boundary__balanced_contestation_reading, individual_petitioners).
narrative_ontology:constraint_beneficiary(basic_law_interpretive_boundary__balanced_contestation_reading, opposition_minorities).
narrative_ontology:constraint_vindicates(basic_law_interpretive_boundary__balanced_contestation_reading, judicial_independence_norm).
narrative_ontology:constraint_vindicates(basic_law_interpretive_boundary__balanced_contestation_reading, legislative_sovereignty_norm).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Interprets the Basic Laws and reviews legislation within its jurisdictional domain. Its rulings bind until the legislature responds, and its authority depends on executive compliance, appointment politics, and public legitimacy. It cannot exit the constitutional order; it can only adjust its deference and reasoning.
narrative_ontology:constraint_stakeholder(basic_law_interpretive_boundary__balanced_contestation_reading, constitutional_court, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(basic_law_interpretive_boundary__balanced_contestation_reading, constitutional_court, beneficiary).

% Enacts and amends Basic Laws, regulates jurisdiction, and can respond to judgments through legislation or constitutional amendment. It retains ultimate sovereign authority but is constrained by international obligations, judicial-independence norms, and the political cost of defiance. Its mobility is the ability to move the boundary through law.
narrative_ontology:constraint_stakeholder(basic_law_interpretive_boundary__balanced_contestation_reading, knesset_legislature, agenda_setter,
    institutional, generational, mobile, national).
narrative_ontology:stakeholder_secondary_role(basic_law_interpretive_boundary__balanced_contestation_reading, knesset_legislature, beneficiary).

% Enforces judgments, appoints judges, controls budgets, and mediates between court and legislature. It bears compliance costs and political risk; it can comply, delay, or attack the court, but cannot leave the constitutional order.
narrative_ontology:constraint_stakeholder(basic_law_interpretive_boundary__balanced_contestation_reading, executive_government, agenda_setter,
    institutional, biographical, constrained, national).

% Bring claims that test the boundary. They bear legal costs, delay, uncertainty, and the risk that the court defers or the legislature responds against them. They benefit when review protects their rights, but they cannot opt out of the legal order and rarely shape the boundary itself.
narrative_ontology:constraint_stakeholder(basic_law_interpretive_boundary__balanced_contestation_reading, individual_petitioners, payer,
    powerless, biographical, trapped, national).
narrative_ontology:stakeholder_secondary_role(basic_law_interpretive_boundary__balanced_contestation_reading, individual_petitioners, beneficiary).

% Rely on judicial review against governing majorities but also pay when courts defer or when the legislature retaliates. They are organized enough to voice the tradeoff but cannot exit the electoral and constitutional structures that set it.
narrative_ontology:constraint_stakeholder(basic_law_interpretive_boundary__balanced_contestation_reading, opposition_minorities, payer,
    organized, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(basic_law_interpretive_boundary__balanced_contestation_reading, opposition_minorities, beneficiary).

% Live under the constitutional order but lack political representation and often face standing barriers. They would object that the boundary is negotiated between institutions that do not speak for them, but they are not in the conversation.
narrative_ontology:constraint_stakeholder(basic_law_interpretive_boundary__balanced_contestation_reading, non_citizen_residents, excluded,
    powerless, biographical, constrained, national).

% Monitor compliance with international obligations, issue findings and recommendations, and supply normative benchmarks. They have no direct enforcement over the boundary; their influence runs through legitimacy and the legislature's reputational constraints.
narrative_ontology:constraint_stakeholder(basic_law_interpretive_boundary__balanced_contestation_reading, international_treaty_bodies, observer,
    institutional, generational, analytical, global).

% Describe and evaluate the institutional dialogue, classify the boundary, and supply the vocabulary both institutions use to justify their positions. They have no material stake in particular outcomes but shape the legitimacy narratives that constrain the parties.
narrative_ontology:constraint_stakeholder(basic_law_interpretive_boundary__balanced_contestation_reading, comparative_constitutional_scholars, observer,
    analytical, generational, analytical, global).

narrative_ontology:fixing_cost_class(basic_law_interpretive_boundary__balanced_contestation_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared framework for settling constitutional meaning: a court interprets and a legislature can respond, so the legal order answers the question 'who decides?' without either branch claiming absolute finality. The arrangement coordinates the allocation of authority across court, legislature, and executive and produces reasons that both branches can use.
% TRANSFER_FUNCTION: Moves decision authority and legitimacy among the three branches: the court transfers interpretive constraint onto legislation, the legislature transfers sovereign authority into statutory settlement, and the executive transfers judgments into compliance or delay. Litigants transfer time, money, and uncertainty into the system; international bodies transfer normative pressure onto the legislature.
% ABSENT_VOICES: Non-citizen residents, future generations, and those without legal representation are bound by the boundary but do not sit at the table; advocates of pure judicial supremacy and pure parliamentary sovereignty are also excluded from the middle position this reading stabilizes. The excluded would object that the dialogue is between institutions, not between the governed.
% DISAPPEARANCE_RATIONALE: If the boundary vanished overnight, one branch would have to claim finality: the court would assert supremacy or the legislature would assume unrestrained sovereignty. The losing institution's constituencies would contest the settlement, appointments and compliance would become immediate battlegrounds, and litigants' strategies and international obligations would reorganize around the new authority structure.
% FOUNDING_PROBLEM: A constitutional order needs a way to settle disputes about the meaning of its foundational text without making either the interpreter or the lawmaker absolute. The founding problem is the allocation of final interpretive authority between an elected legislature and an independent court.
% FOUNDING_PROBLEM_CORROBORATION: Both institutions attest the problem is live, but their accounts are self-serving. Corroboration comes from comparative constitutional scholars and international treaty bodies, who document repeated crises over judicial independence and legislative override across constitutional systems; no party outside the institutions claims the problem is settled.
narrative_ontology:disappearance_verdict(basic_law_interpretive_boundary__balanced_contestation_reading, world_rearranges).
narrative_ontology:founding_problem_status(basic_law_interpretive_boundary__balanced_contestation_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(basic_law_interpretive_boundary__balanced_contestation_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(basic_law_interpretive_boundary__balanced_contestation_reading, 'none', 1).
narrative_ontology:epsilon_provenance(basic_law_interpretive_boundary__balanced_contestation_reading, 0.46, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(basic_law_interpretive_boundary__balanced_contestation_reading_tests).
:- end_tests(basic_law_interpretive_boundary__balanced_contestation_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate (0.46) because the boundary does real coordination work while also transferring authority to both institutions and imposing costs on those who litigate or are governed by the resulting settlements. Suppression (0.38) is moderate: judgments are enforced through the executive and compliance is largely norm-governed rather than coercive, but the legislature can retaliate through appointments, budgets, and jurisdiction. Theater (0.32) is nonzero because part of the dialogue is performative, especially where rulings are declaratory or legislative responses are symbolic. Accessibility collapse (0.5) reflects that alternatives such as amendment, override, and non-compliance remain available but costly. Resistance (0.45) is substantial from both political actors opposed to judicial review and rights claimants opposed to deference. The measurement series traces the boundary's institutionalization: early settlement had low extraction because the boundary was not yet heavily litigated; successive confrontations layered authority and cost, with suppression rising as enforcement dependencies became visible. The final values match the base properties.
 *
 * PERSPECTIVAL GAP:
 *   From the court's seat, the constraint is a mandate to interpret and a duty to respect legislative prerogative; from the legislature's seat, it is a legitimate constraint on sovereignty only when courts stay in their domain; from the petitioner's seat, it is a gate that may protect or exhaust them; from the opposition's seat, it is a shield against majorities that can also be turned against them when courts defer. The same structure produces different classifications because exit options and benefit/cost positions differ: the institutions have voice and agenda access, while petitioners and minorities bear the costs of uncertainty.
 *
 * DIRECTIONALITY LOGIC:
 *   The court and legislature are declared beneficiaries because both collect authority and legitimacy from the boundary: the court collects interpretive authority, the legislature collects sovereign finality. Their constrained and mobile exits place their derived directionality near the beneficiary end. Petitioners and opposition minorities are declared victims because they bear the costs: legal expenses, delay, uncertainty, and decisions made without their participation. Their trapped and constrained exits place their derived directionality toward the target end. The executive is an agenda setter but not a declared beneficiary: it enforces and mediates, bearing compliance costs and political risk. International bodies and scholars are observers with analytical exit; they influence legitimacy without material collection.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem is live: the allocation of final interpretive authority remains contested and the boundary continues to be negotiated. Theater is moderate and rising, which could indicate mandatrophy if the dialogue becomes purely performative, but real consequences (judgments enforced, legislation amended, rights affected) keep the arrangement functional. The classification prevents mislabeling: reading this as pure coordination would hide the extraction borne by petitioners and minorities; reading it as pure extraction would hide the genuine legal-order coordination. The tangled-rope classification is the correct hybrid, with the omega court_legislature_contention tracking whether the hybrid decays toward piton. Fixing cost is prohibitive because displacing the arrangement would require reconstructing the constitutional order, not adjusting a policy.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_committer_structure,
    'This constraint is the balanced_contestation_reading of the basic_law_interpretive_boundary kernel; what would the sibling readings change structurally, and where is the disagreement located?',
    'Compare the three readings'' structural declarations: this reading keeps finality distributed (no single branch final), while judicial_supremacy_reading vests finality in the court and parliamentary_sovereignty_reading vests it in the Knesset. The disagreement is located in the finality clause, not in whether review exists.',
    'If finality is the sole locus of disagreement, extraction is stable across the readings'' shared domains; if the readings also disagree about the scope of rights review, extraction would vary by domain.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_committer_structure, conceptual, 'Committer-frame location of the kernel disagreement across readings.').

omega_variable(
    epsilon_domain_variance,
    'Does extraction vary by policy domain (security, religion, civil rights) as the expected structural delta suggests?',
    'Domain-stratified comparison of invalidation rates, legislative response, and compliance.',
    'Strong domain variance would mean a single scalar misrepresents the constraint; the story may need decomposition into domain-specific constraints.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(epsilon_domain_variance, empirical, 'Whether extraction is domain-dependent.').

omega_variable(
    norm_bindingness_vs_rhetoric,
    'Are international obligations and judicial-independence norms binding constraints on the legislature, or rhetorical cover for sovereign discretion?',
    'Observe whether the legislature complies with judgments it could ignore and whether international findings alter behavior.',
    'If rhetorical, suppression is higher and the reading tilts toward parliamentary sovereignty; if binding, the balanced reading is structurally accurate.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(norm_bindingness_vs_rhetoric, empirical, 'Bindingness of the norms that bound the legislature.').

omega_variable(
    court_legislature_contention,
    'Is the court-legislature relation genuine contention or a stabilized division of labor?',
    'Trace whether public disputes alter outcomes or merely perform disagreement.',
    'If stabilized division of labor, theater rises and the constraint drifts toward piton; if genuine contention, the tangled-rope structure holds.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(court_legislature_contention, empirical, 'Whether contestation is functional or performative.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(basic_law_interpretive_boundary__balanced_contestation_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(basi_tr_t0, basic_law_interpretive_boundary__balanced_contestation_reading, theater_ratio, 0, 0.12).
narrative_ontology:measurement(basi_tr_t6, basic_law_interpretive_boundary__balanced_contestation_reading, theater_ratio, 6, 0.16).
narrative_ontology:measurement(basi_tr_t12, basic_law_interpretive_boundary__balanced_contestation_reading, theater_ratio, 12, 0.21).
narrative_ontology:measurement(basi_tr_t18, basic_law_interpretive_boundary__balanced_contestation_reading, theater_ratio, 18, 0.26).
narrative_ontology:measurement(basi_tr_t24, basic_law_interpretive_boundary__balanced_contestation_reading, theater_ratio, 24, 0.3).
narrative_ontology:measurement(basi_tr_t30, basic_law_interpretive_boundary__balanced_contestation_reading, theater_ratio, 30, 0.32).

% Extraction over time
narrative_ontology:measurement(basi_be_t0, basic_law_interpretive_boundary__balanced_contestation_reading, base_extractiveness, 0, 0.28).
narrative_ontology:measurement(basi_be_t6, basic_law_interpretive_boundary__balanced_contestation_reading, base_extractiveness, 6, 0.33).
narrative_ontology:measurement(basi_be_t12, basic_law_interpretive_boundary__balanced_contestation_reading, base_extractiveness, 12, 0.4).
narrative_ontology:measurement(basi_be_t18, basic_law_interpretive_boundary__balanced_contestation_reading, base_extractiveness, 18, 0.44).
narrative_ontology:measurement(basi_be_t24, basic_law_interpretive_boundary__balanced_contestation_reading, base_extractiveness, 24, 0.45).
narrative_ontology:measurement(basi_be_t30, basic_law_interpretive_boundary__balanced_contestation_reading, base_extractiveness, 30, 0.46).

% Suppression requirement over time
narrative_ontology:measurement(basi_su_t0, basic_law_interpretive_boundary__balanced_contestation_reading, suppression_requirement, 0, 0.18).
narrative_ontology:measurement(basi_su_t6, basic_law_interpretive_boundary__balanced_contestation_reading, suppression_requirement, 6, 0.24).
narrative_ontology:measurement(basi_su_t12, basic_law_interpretive_boundary__balanced_contestation_reading, suppression_requirement, 12, 0.27).
narrative_ontology:measurement(basi_su_t18, basic_law_interpretive_boundary__balanced_contestation_reading, suppression_requirement, 18, 0.33).
narrative_ontology:measurement(basi_su_t24, basic_law_interpretive_boundary__balanced_contestation_reading, suppression_requirement, 24, 0.36).
narrative_ontology:measurement(basi_su_t30, basic_law_interpretive_boundary__balanced_contestation_reading, suppression_requirement, 30, 0.38).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(basic_law_interpretive_boundary__balanced_contestation_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(basic_law_interpretive_boundary__balanced_contestation_reading, basic_law_interpretive_boundary__judicial_supremacy_reading).
narrative_ontology:affects_constraint(basic_law_interpretive_boundary__balanced_contestation_reading, basic_law_interpretive_boundary__parliamentary_sovereignty_reading).

% DUAL FORMULATION NOTE:
% The basic_law_interpretive_boundary kernel decomposes into three readings of the same foundational commitment: judicial supremacy, parliamentary sovereignty, and balanced contestation. This story is the balanced reading. Each sibling stabilizes a different answer to the finality question; because extraction is intrinsic to each reading's arrangement, the family members are linked rather than merged.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
