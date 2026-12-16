% ============================================================================
% CONSTRAINT STORY: state_killing_authority__retributive_desert
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-15
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_state_killing_authority__retributive_desert, []).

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
 *   constraint_id: state_killing_authority__retributive_desert
 *   human_readable: Capital Punishment Justified by Retributive Desert
 *   domain: legal/political/moral
 *
 * SUMMARY:
 *   Capital punishment justified by retributive desert: the claim that a
 *   murderer forfeits the right to life and that proportionate punishment
 *   requires death for death. This is the retributive reading of the
 *   state_killing_authority kernel (siblings: deterrence_instrument,
 *   categorical_abolition), generated as a clean epsilon-invariant
 *   constraint: the contest among readings is routed to omegas and to the
 *   sibling network, not folded into this story's metrics. The constraint is
 *   modeled over a fifty-year modern interval of a retentionist
 *   constitutional system in which the retributive norm coexists with
 *   narrowing constitutional doctrine and a steeply declining execution
 *   count. Structurally it is a tangled rope: it coordinates a real problem
 *   (public resolution of homicide, vindication of the victim's claim, a
 *   monopoly on punishment that displaced private vengeance) while extracting
 *   the life of a small, powerless class through the same structure, and it
 *   persists only under active enforcement.
 *
 * KEY AGENTS:
 *   - executing_state_apparatus: agenda setter and beneficiary (institutional power / constrained exit) - administers the practice and collects legitimacy from it
 *   - condemned_capital_defendants: primary target (powerless / trapped) - bears the terminal transfer
 *   - wrongly_convicted_condemned: target (powerless / trapped) - bears irreversible error cost
 *   - victim_kin_survivors: beneficiary (moderate / constrained) - collects recognition unevenly and does not control the machinery
 *   - homicide_victims_posthumous: posthumous beneficiary, non-agent - the moral claim the proportionality norm is defined against
 *   - reviewing_courts_and_clemency_authorities: institutional gatekeeper (institutional / constrained) - administers limits while keeping the apparatus legally viable
 *   - execution_team_and_prison_staff: secondary target (moderate / constrained) - bears moral injury in exchange for employment
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(state_killing_authority__retributive_desert, 0.66).
domain_priors:suppression_score(state_killing_authority__retributive_desert, 0.78).
domain_priors:theater_ratio(state_killing_authority__retributive_desert, 0.34).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(state_killing_authority__retributive_desert, extractiveness, 0.66).
narrative_ontology:constraint_metric(state_killing_authority__retributive_desert, suppression_requirement, 0.78).
narrative_ontology:constraint_metric(state_killing_authority__retributive_desert, theater_ratio, 0.34).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(state_killing_authority__retributive_desert, accessibility_collapse, 0.62).
narrative_ontology:constraint_metric(state_killing_authority__retributive_desert, resistance, 0.58).

% --- Constraint claim ---
narrative_ontology:constraint_claim(state_killing_authority__retributive_desert, tangled_rope).
narrative_ontology:human_readable(state_killing_authority__retributive_desert, "Capital Punishment Justified by Retributive Desert").
narrative_ontology:topic_domain(state_killing_authority__retributive_desert, "legal/political/moral").

domain_priors:requires_active_enforcement(state_killing_authority__retributive_desert).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(state_killing_authority__retributive_desert, 'df4397bb-4cdd-4a9f-b831-735536c4f2b4').
narrative_ontology:cs_kernel_codification('df4397bb-4cdd-4a9f-b831-735536c4f2b4', formalized).
narrative_ontology:cs_authority_grounding('df4397bb-4cdd-4a9f-b831-735536c4f2b4', lineage).
narrative_ontology:cs_interpretation_layer_present('df4397bb-4cdd-4a9f-b831-735536c4f2b4').
narrative_ontology:cs_reading_relation('df4397bb-4cdd-4a9f-b831-735536c4f2b4', state_killing_authority__categorical_abolition, coexists_with).
narrative_ontology:cs_reading_relation('df4397bb-4cdd-4a9f-b831-735536c4f2b4', state_killing_authority__deterrence_instrument, influences).
narrative_ontology:cs_axiom('df4397bb-4cdd-4a9f-b831-735536c4f2b4', foundational, murder_forfeits_right_to_life).
narrative_ontology:cs_axiom_status(murder_forfeits_right_to_life, holdable).
narrative_ontology:cs_axiom_grounding('df4397bb-4cdd-4a9f-b831-735536c4f2b4', murder_forfeits_right_to_life, deontological).
narrative_ontology:cs_axiom('df4397bb-4cdd-4a9f-b831-735536c4f2b4', foundational, punishment_must_equal_desert_not_consequence).
narrative_ontology:cs_axiom_status(punishment_must_equal_desert_not_consequence, holdable).
narrative_ontology:cs_axiom_grounding('df4397bb-4cdd-4a9f-b831-735536c4f2b4', punishment_must_equal_desert_not_consequence, deontological).
narrative_ontology:cs_axiom('df4397bb-4cdd-4a9f-b831-735536c4f2b4', secondary, capital_sentence_requires_individualized_culpability_finding).
narrative_ontology:cs_axiom_status(capital_sentence_requires_individualized_culpability_finding, holdable).
narrative_ontology:cs_axiom_grounding('df4397bb-4cdd-4a9f-b831-735536c4f2b4', capital_sentence_requires_individualized_culpability_finding, conventional).
narrative_ontology:cs_reference_frame('df4397bb-4cdd-4a9f-b831-735536c4f2b4', retributive_proportionality_norm).
narrative_ontology:cs_drift_state('df4397bb-4cdd-4a9f-b831-735536c4f2b4', contemporary_eighth_amendment_jurisprudence, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('df4397bb-4cdd-4a9f-b831-735536c4f2b4', '').
narrative_ontology:cs_kernel_id(state_killing_authority__retributive_desert, state_killing_authority).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(state_killing_authority__retributive_desert, executing_state_apparatus).
narrative_ontology:constraint_beneficiary(state_killing_authority__retributive_desert, victim_kin_survivors).
narrative_ontology:constraint_beneficiary(state_killing_authority__retributive_desert, homicide_victims_posthumous).
narrative_ontology:constraint_victim(state_killing_authority__retributive_desert, condemned_capital_defendants).
narrative_ontology:constraint_victim(state_killing_authority__retributive_desert, wrongly_convicted_condemned).
narrative_ontology:constraint_victim(state_killing_authority__retributive_desert, execution_team_and_prison_staff).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(state_killing_authority__retributive_desert, execution_team_and_prison_staff).
narrative_ontology:constraint_vindicates(state_killing_authority__retributive_desert, victim_moral_claim_vindication).
narrative_ontology:constraint_vindicates(state_killing_authority__retributive_desert, proportional_desert_norm).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers capital punishment end to end: prosecutors decide who is charged capitally, courts impose, wardens and execution teams carry out, executives and clemency boards gate. It collects legitimacy, budget, and political credit from performing the retributive mandate, and it pays in institutional cost when executions are botched, stayed, or shown to be wrongful. It could change the practice, but it is bound by constitutional review and electoral accountability.
narrative_ontology:constraint_stakeholder(state_killing_authority__retributive_desert, executing_state_apparatus, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(state_killing_authority__retributive_desert, executing_state_apparatus, beneficiary).

% Hold death sentences and spend years or decades in high-security confinement, often in solitary or near-solitary conditions, waiting for an execution date that may or may not arrive. Appeals and clemency are their only routes out, and both are narrow. The forfeiture premise locates their life already outside their own ownership.
narrative_ontology:constraint_stakeholder(state_killing_authority__retributive_desert, condemned_capital_defendants, payer,
    powerless, immediate, trapped, national).

% Are sentenced to death for crimes they did not commit. Their exits are exoneration, which is slow, evidence-dependent, and rare, or execution. Because the penalty is irreversible, their cost is borne before the error is established, and the apparatus has no mechanism to give back what it took.
narrative_ontology:constraint_stakeholder(state_killing_authority__retributive_desert, wrongly_convicted_condemned, payer,
    powerless, immediate, trapped, national).

% Families of people who were murdered. The apparatus invokes them as the voice of the victim and offers them recognition and a promised answer. Some experience the execution as closure; others experience the decades of process and the execution itself as renewed trauma and want it stopped. They do not run the machinery, and what they actually receive is not something they control.
narrative_ontology:constraint_stakeholder(state_killing_authority__retributive_desert, victim_kin_survivors, beneficiary,
    moderate, biographical, constrained, local).

% The murdered person, represented after death. Retributive theory treats the execution as vindicating their moral claim, but nothing accrues to a dead person that the living can observe; the good is symbolic and is received by whoever speaks in their name. The seat is listed because the proportionality norm is defined relative to them, not because they are a present actor.
narrative_ontology:constraint_stakeholder(state_killing_authority__retributive_desert, homicide_victims_posthumous, beneficiary,
    powerless, generational, trapped, local).
narrative_ontology:stakeholder_non_agent(state_killing_authority__retributive_desert, homicide_victims_posthumous).

% Set the constitutional limits on who may be executed and for what, review convictions and sentences on appeal, and gate execution dates; clemency boards advise executives. They administer the constraint while being constrained by the retributive norm they interpret, and their doctrine determines how much of the apparatus actually operates. They see the structure of error and delay more fully than any other seat.
narrative_ontology:constraint_stakeholder(state_killing_authority__retributive_desert, reviewing_courts_and_clemency_authorities, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(state_killing_authority__retributive_desert, reviewing_courts_and_clemency_authorities, observer).

% Carry out executions: correctional officers, technicians, and sometimes medical personnel whose professions often forbid their participation. They bear moral injury, anonymity rules, and career consequences, and they are paid for the work. They are assigned the physical act while the justification is located elsewhere in the institution.
narrative_ontology:constraint_stakeholder(state_killing_authority__retributive_desert, execution_team_and_prison_staff, payer,
    moderate, biographical, constrained, local).
narrative_ontology:stakeholder_secondary_role(state_killing_authority__retributive_desert, execution_team_and_prison_staff, beneficiary).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(state_killing_authority__retributive_desert, executing_state_apparatus).
narrative_ontology:fixing_cost_class(state_killing_authority__retributive_desert, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Resolves homicide publicly: it establishes a proportional answer to murder, gives the victim's moral claim a determinate hearing, asserts a state monopoly on punishment over private vengeance, and settles by law who may punish and how much.
% TRANSFER_FUNCTION: Moves the condemned person's remaining life and liberty, plus decades of family and institutional labor, to the state's sovereignty and to the expressive vindication of the victim's claim; transfers political legitimacy and budget to the executing apparatus.
% ABSENT_VOICES: The dead cannot speak: neither the murdered person, whose claim the state claims to answer, nor the executed, who are beyond appeal. Condemned people speak only through counsel; families of victims who oppose execution are rarely credited as the victim's voice; people executed for crimes they did not commit are discovered, if at all, after the fact.
% DISAPPEARANCE_RATIONALE: Without capital punishment, murder sentencing would consolidate around life without parole, the death-row apparatus and its appellate bar would close, and the retributive claim would persist in a less terminal form. The rearrangement is real but moderate: the desert norm survives; the machinery and the coalition around it do not.
% FOUNDING_PROBLEM: How should a polity answer murder? The arrangement was built to end blood feud and private vengeance, assert a public monopoly on punishment, and give the victim's claim a determinate, proportional resolution.
% FOUNDING_PROBLEM_CORROBORATION: Outside the beneficiary set: constitutional courts attest that the proportionality question is live; criminological and exoneration research attests the irreversibility and error costs; victim-kin organizations on both sides attest the vindication question; the abolitionist coalition attests that the founding problem is now served by non-lethal means. The executing apparatus's own attestation that death is required is a beneficiary's claim and cannot corroborate itself.
narrative_ontology:disappearance_verdict(state_killing_authority__retributive_desert, world_rearranges).
narrative_ontology:founding_problem_status(state_killing_authority__retributive_desert, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(state_killing_authority__retributive_desert, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(state_killing_authority__retributive_desert, 'none', 1).
narrative_ontology:epsilon_provenance(state_killing_authority__retributive_desert, 0.66, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(state_killing_authority__retributive_desert_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(state_killing_authority__retributive_desert, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(state_killing_authority__retributive_desert_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction (0.66) is high because the transfer is terminal and irreversible for the condemned, and because per-person extraction rose across the interval as appeals lengthened and death-row confinement hardened, even while the number of executions fell. Suppression (0.78) is higher: persistence depends on confinement, restricted habeas review, protocol secrecy, and the near-impossibility of exit, not on participant consent. Theater (0.34) is moderate: executions are now rare enough that the apparatus increasingly performs retribution symbolically, but real killings still occur and the expressive function is not merely decorative. Accessibility collapse (0.62) reflects a split: alternatives have collapsed completely for the condemned, while the polity still uses life without parole for most murders and abolition remains live in many jurisdictions. Resistance (0.58) is substantial: appeals, prisoner litigation, abolitionist movements, victims' families who oppose execution, and international human-rights pressure. Coordination type is enforcement_mechanism because the primary function is coordinating legal punishment, not information or resource allocation. The claimed type and the metrics are authored independently; the engine computes the seat types.
 *
 * PERSPECTIVAL GAP:
 *   From the executing state's seat the arrangement reads as coordination it maintains: it answers murder publicly, protects the community, and honors victims. From the condemned person's seat the same structure is an irreversible transfer of remaining life under total control. Victim kin split, some experiencing recognition and others renewed trauma. Reviewing courts experience themselves as constraining the apparatus while in fact keeping it legally viable. The engine computes each seat's type from power and exit options; this story does not adjudicate the divergence by asserting one view as correct.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries sit toward the beneficiary end (low d): the executing state apparatus collects legitimacy and sovereignty, victim kin collect recognition, and the posthumous victim's claim is vindicated only symbolically. Targets sit toward the target end (high d): condemned defendants, the wrongly condemned, and execution staff bearing moral injury; condemned people are trapped rather than mobile, which pushes d toward 1.0. Courts are neither declared beneficiary nor victim, so their d falls back to the institutional default. No overrides are needed because the beneficiary and victim declarations already separate the seats that share a power atom.
 *
 * MANDATROPHY ANALYSIS:
 *   The retributive mandate is not obviously dead: desert is still what capital juries are told to weigh, and no alternative has replaced the expressive function of a proportional answer to murder. But its operative scope has shrunk while its symbolic work has grown, which is the piton-ward trajectory. The classification prevents two mislabels. Against pure snare: the coordination function (public monopoly on punishment, victim vindication, ending private vengeance) is genuine and historically real, so the coordination story is not mere cover. Against rope: the transfer is terminal, asymmetric, and borne by a powerless class, and it is sustained by confinement and appellate restriction. The R5 mismatch check is the diagnostic: if the founding problem is later judged dead while stakeholders still depend on the arrangement, this is capture rather than service.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    naturalness_of_retributive_desert,
    'Is retributive desert an irreducible moral fact, an evolved coordination norm, or an institutional cover for state power?',
    'Cross-cultural and legal-historical comparison of desert norms; whether retributive responses persist where no state apparatus exists; whether the norm''s content shifts with institutional interests.',
    'If irreducible moral fact, the constraint sits nearer a natural norm and extraction is partly the price of moral order. If an institutional cover, it moves toward snare and the beneficiary structure does the explanatory work.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(naturalness_of_retributive_desert, conceptual, 'Naturalness of the retributive norm.').

omega_variable(
    posthumous_vindication_receipt,
    'Who actually receives the retributive benefit when the murdered person is dead?',
    'Longitudinal study of victims'' families'' outcomes comparing capital and non-capital cases, with interviews about whether closure is reported.',
    'If no living receipt exists, the coordination function is purely expressive and the beneficiary seat is weaker than the retributive account claims.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(posthumous_vindication_receipt, empirical, 'Whether posthumous vindication has a living recipient.').

omega_variable(
    wrongful_execution_rate,
    'What fraction of people executed were innocent?',
    'Post-conviction exoneration data, DNA evidence, and statistical estimates of false conviction rates in capital cases.',
    'A material rate converts irreversibility into a distinct victim class and strengthens the snare reading; a near-zero rate removes one extraction channel.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(wrongful_execution_rate, empirical, 'Innocence error rate under an irreversible penalty.').

omega_variable(
    fixing_cost_assessment,
    'Is abolition''s cost prohibitive or payable relative to its benefit?',
    'Comparative evidence from jurisdictions that abolished; political-cost analysis for the actors who could change it.',
    'If prohibitive, the constraint is stable under capture and the piton cell applies. If payable, its persistence is better explained by active maintenance than by inertia.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(fixing_cost_assessment, preference, 'Cost class of fixing relative to benefit.').

omega_variable(
    symbolic_retention_vs_function,
    'Are executions now primarily expressive and ritualized rather than an operative penal mechanism?',
    'Compare death sentences, executions, and plea-bargaining leverage over time; check whether capital exposure drives charging and trial outcomes.',
    'If purely symbolic, theater_ratio and the piton diagnosis rise; if operative, the tangled-rope reading holds.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(symbolic_retention_vs_function, empirical, 'Theater versus operative function in the modern apparatus.').

omega_variable(
    kernel_reading_location,
    'Where is the disagreement among readings of the state_killing_authority kernel located?',
    'Compare this reading''s epsilon and structural data with the sibling readings'' stories over the same standing arrangement.',
    'If the disagreement is only about consequences, retribution and deterrence are not structurally distinct. If it is about inalienability, the abolition reading forecloses rather than coexists.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Committer structure for a kernel reading.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(state_killing_authority__retributive_desert, 0, 50).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(stat_tr_t0, state_killing_authority__retributive_desert, theater_ratio, 0, 0.12).
narrative_ontology:measurement(stat_tr_t10, state_killing_authority__retributive_desert, theater_ratio, 10, 0.18).
narrative_ontology:measurement(stat_tr_t20, state_killing_authority__retributive_desert, theater_ratio, 20, 0.22).
narrative_ontology:measurement(stat_tr_t30, state_killing_authority__retributive_desert, theater_ratio, 30, 0.28).
narrative_ontology:measurement(stat_tr_t40, state_killing_authority__retributive_desert, theater_ratio, 40, 0.32).
narrative_ontology:measurement(stat_tr_t50, state_killing_authority__retributive_desert, theater_ratio, 50, 0.34).

% Extraction over time
narrative_ontology:measurement(stat_be_t0, state_killing_authority__retributive_desert, base_extractiveness, 0, 0.5).
narrative_ontology:measurement(stat_be_t10, state_killing_authority__retributive_desert, base_extractiveness, 10, 0.55).
narrative_ontology:measurement(stat_be_t20, state_killing_authority__retributive_desert, base_extractiveness, 20, 0.61).
narrative_ontology:measurement(stat_be_t30, state_killing_authority__retributive_desert, base_extractiveness, 30, 0.64).
narrative_ontology:measurement(stat_be_t40, state_killing_authority__retributive_desert, base_extractiveness, 40, 0.65).
narrative_ontology:measurement(stat_be_t50, state_killing_authority__retributive_desert, base_extractiveness, 50, 0.66).

% Suppression requirement over time
narrative_ontology:measurement(stat_su_t0, state_killing_authority__retributive_desert, suppression_requirement, 0, 0.6).
narrative_ontology:measurement(stat_su_t10, state_killing_authority__retributive_desert, suppression_requirement, 10, 0.66).
narrative_ontology:measurement(stat_su_t20, state_killing_authority__retributive_desert, suppression_requirement, 20, 0.72).
narrative_ontology:measurement(stat_su_t30, state_killing_authority__retributive_desert, suppression_requirement, 30, 0.75).
narrative_ontology:measurement(stat_su_t40, state_killing_authority__retributive_desert, suppression_requirement, 40, 0.77).
narrative_ontology:measurement(stat_su_t50, state_killing_authority__retributive_desert, suppression_requirement, 50, 0.78).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(state_killing_authority__retributive_desert, enforcement_mechanism).
narrative_ontology:affects_constraint(state_killing_authority__retributive_desert, state_killing_authority__categorical_abolition).
narrative_ontology:affects_constraint(state_killing_authority__retributive_desert, state_killing_authority__deterrence_instrument).

% DUAL FORMULATION NOTE:
% The state_killing_authority kernel decomposes into three readings: retributive_desert, deterrence_instrument, categorical_abolition. They describe the same standing arrangement but differ in epsilon. This reading authors substantial extraction with a genuine coordination function (tangled rope). The deterrence reading would author extraction where the practice fails to deter at acceptable cost. The abolition reading authors the arrangement as pure extraction with no coordination entitlement, since it denies that the state may kill at all.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
