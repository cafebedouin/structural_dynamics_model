% ============================================================================
% CONSTRAINT STORY: state_execution_authority__abolition_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_state_execution_authority__abolition_reading, []).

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
 *   constraint_id: state_execution_authority__abolition_reading
 *   human_readable: State Execution Authority (Abolition Reading: Categorical Impermissibility)
 *   domain: criminal_justice/political_philosophy/constitutional_law
 *
 * SUMMARY:
 *   The state execution authority is the standing arrangement by which a
 *   polity sentences people to death and kills them, administered through
 *   courts, corrections systems, and execution protocols. This story is one
 *   reading of the contested kernel state_execution_authority: the
 *   abolition_reading, which holds the act categorically impermissible
 *   regardless of crime severity or procedural safeguards. The kernel
 *   decomposes into three linked reading-stories, each a separate constraint
 *   with its own epsilon. This reading's epsilon is the highest of the three
 *   because it refuses both conversions the siblings offer: retribution turns
 *   the killing from extraction into desert, deterrence turns it into
 *   prevention. Under this reading neither conversion changes what is
 *   transferred (a life, taken irreversibly) or to whom it accrues (the
 *   retentionist coalition and the capital bureaucracy). Its evidentiary
 *   spine is the wrongful execution: a state that has killed people it later
 *   concedes it had no right to punish has shown the procedure cannot certify
 *   its own decisions, and irreversibility means no correction is possible.
 *
 * KEY AGENTS:
 *   - state_execution_authority: agenda setter (institutional/mobile) - administers the apparatus
 *   - retentionist_political_coalition: beneficiary (powerful/mobile) - collects legitimacy and offices
 *   - capital_punishment_bureaucracy: beneficiary (organized/mobile) - collects budgets and careers
 *   - executed_persons: primary target (powerless/trapped) - bears the killing, guilty or innocent
 *   - death_row_incarcerated: target (powerless/trapped) - held under sentence
 *   - exonerated_survivors: target (powerless/constrained) - survived but not restored
 *   - execution_team_personnel: target (moderate/constrained) - perform the killing
 *   - families_of_condemned: target (powerless/trapped) - bear the anticipation and aftermath
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(state_execution_authority__abolition_reading, 0.92).
domain_priors:suppression_score(state_execution_authority__abolition_reading, 0.9).
domain_priors:theater_ratio(state_execution_authority__abolition_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(state_execution_authority__abolition_reading, extractiveness, 0.92).
narrative_ontology:constraint_metric(state_execution_authority__abolition_reading, suppression_requirement, 0.9).
narrative_ontology:constraint_metric(state_execution_authority__abolition_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(state_execution_authority__abolition_reading, accessibility_collapse, 0.62).
narrative_ontology:constraint_metric(state_execution_authority__abolition_reading, resistance, 0.7).

% --- Constraint claim ---
narrative_ontology:constraint_claim(state_execution_authority__abolition_reading, snare).
narrative_ontology:human_readable(state_execution_authority__abolition_reading, "State Execution Authority (Abolition Reading: Categorical Impermissibility)").
narrative_ontology:topic_domain(state_execution_authority__abolition_reading, "criminal_justice/political_philosophy/constitutional_law").

domain_priors:requires_active_enforcement(state_execution_authority__abolition_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(state_execution_authority__abolition_reading, '3fa993c4-3e7a-4fe3-837f-4687b28d16ab').
narrative_ontology:cs_kernel_codification('3fa993c4-3e7a-4fe3-837f-4687b28d16ab', formalized).
narrative_ontology:cs_authority_grounding('3fa993c4-3e7a-4fe3-837f-4687b28d16ab', extraction).
narrative_ontology:cs_interpretation_layer_present('3fa993c4-3e7a-4fe3-837f-4687b28d16ab').
narrative_ontology:cs_reading_relation('3fa993c4-3e7a-4fe3-837f-4687b28d16ab', state_execution_authority__retributive_reading, forecloses).
narrative_ontology:cs_reading_relation('3fa993c4-3e7a-4fe3-837f-4687b28d16ab', state_execution_authority__deterrence_reading, influences).
narrative_ontology:cs_axiom('3fa993c4-3e7a-4fe3-837f-4687b28d16ab', foundational, categorical_impermissibility_regardless_of_severity).
narrative_ontology:cs_axiom_status(categorical_impermissibility_regardless_of_severity, holdable).
narrative_ontology:cs_axiom_grounding('3fa993c4-3e7a-4fe3-837f-4687b28d16ab', categorical_impermissibility_regardless_of_severity, deontological).
narrative_ontology:cs_axiom('3fa993c4-3e7a-4fe3-837f-4687b28d16ab', secondary, irreversibility_defeats_any_procedural_justification).
narrative_ontology:cs_axiom_status(irreversibility_defeats_any_procedural_justification, holdable).
narrative_ontology:cs_axiom_grounding('3fa993c4-3e7a-4fe3-837f-4687b28d16ab', irreversibility_defeats_any_procedural_justification, empirically_contingent).
narrative_ontology:cs_reference_frame('3fa993c4-3e7a-4fe3-837f-4687b28d16ab', categorical_dignity_prohibition).
narrative_ontology:cs_drift_state('3fa993c4-3e7a-4fe3-837f-4687b28d16ab', contemporary_retentionist_jurisprudence, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('3fa993c4-3e7a-4fe3-837f-4687b28d16ab', '').
narrative_ontology:cs_kernel_id(state_execution_authority__abolition_reading, state_execution_authority).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(state_execution_authority__abolition_reading, retentionist_political_coalition).
narrative_ontology:constraint_beneficiary(state_execution_authority__abolition_reading, capital_punishment_bureaucracy).
narrative_ontology:constraint_victim(state_execution_authority__abolition_reading, executed_persons).
narrative_ontology:constraint_victim(state_execution_authority__abolition_reading, death_row_incarcerated).
narrative_ontology:constraint_victim(state_execution_authority__abolition_reading, exonerated_survivors).
narrative_ontology:constraint_victim(state_execution_authority__abolition_reading, execution_team_personnel).
narrative_ontology:constraint_victim(state_execution_authority__abolition_reading, families_of_condemned).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Holds the statutory and constitutional power to sentence and kill. Sets execution protocols, certifies drugs and methods, schedules dates, and defends the practice in courts. Its exit is structural rather than personal: it could stop by legislative or judicial act at any time, as jurisdictions have, but is held in place by the coalition that sustains it and by institutional investment in the apparatus.
narrative_ontology:constraint_stakeholder(state_execution_authority__abolition_reading, state_execution_authority, agenda_setter,
    institutional, generational, mobile, national).

% Elected prosecutors, governors, legislators and advocacy groups who convert the practice into electoral legitimacy and policy influence. They bear none of the killing's costs; they collect the political capital generated by every execution and by the mere retention of the authority. They could pivot to other issues at low cost.
narrative_ontology:constraint_stakeholder(state_execution_authority__abolition_reading, retentionist_political_coalition, beneficiary,
    powerful, generational, mobile, national).

% Capital prosecutors, appointed defense counsel, wardens, and corrections administrators whose budgets, promotions and standing are tied to the machinery. Each execution requires a large staff and a long legal apparatus; the bureaucracy grows with the procedure even as the number of executions falls.
narrative_ontology:constraint_stakeholder(state_execution_authority__abolition_reading, capital_punishment_bureaucracy, beneficiary,
    organized, biographical, mobile, national).

% Those killed by the state. This reading places every executed person here, guilty or innocent: at the moment of killing, guilt does not change that a life is taken irreparably with no say from the person. For the innocent among them, the state has killed someone it had no right to punish at all.
narrative_ontology:constraint_stakeholder(state_execution_authority__abolition_reading, executed_persons, payer,
    powerless, immediate, trapped, local).

% Those under sentence of death awaiting a date that may or may not arrive: years of isolation, restricted contact, and a legal process that consumes the time it takes. Some are exonerated; most are not. Movement, association, and remedies are cut to the minimum courts allow.
narrative_ontology:constraint_stakeholder(state_execution_authority__abolition_reading, death_row_incarcerated, payer,
    powerless, biographical, trapped, national).

% People released from death row after their convictions collapsed. They survived the apparatus but carry years taken, trauma, and often no compensation. Their existence is this reading's central evidentiary point: the machinery that killed also convicted them.
narrative_ontology:constraint_stakeholder(state_execution_authority__abolition_reading, exonerated_survivors, payer,
    powerless, biographical, constrained, national).

% The officers who restrain, the medical staff recruited to certify death, and the employees who witness. They are harmed by doing the act, and their employment binds them to it. They do not author the policy, but they carry out the killing.
narrative_ontology:constraint_stakeholder(state_execution_authority__abolition_reading, execution_team_personnel, payer,
    moderate, biographical, constrained, local).

% Parents, children, and partners of the condemned. They bear the wait for the killing, restricted visitation, stigma, and the aftermath. They are neither victims of the original crime nor beneficiaries of the execution, and their losses enter no ledger of closure.
narrative_ontology:constraint_stakeholder(state_execution_authority__abolition_reading, families_of_condemned, payer,
    powerless, biographical, trapped, local).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: The real coordination work is to settle what a polity does with people it judges too dangerous for release: it provides a final legally regulated sanction, monopolizes punishment that would otherwise be private vengeance or lynching, and runs the most severe act a state can perform through a single accountable procedure. Stated without evaluation: secure incapacitation and lawful closure of homicide cases are genuine problems; execution is one proposed solution to them.
% TRANSFER_FUNCTION: The state takes life from condemned persons and moves legitimacy to retentionist coalitions and resources to the capital bureaucracy; it also moves trauma to the personnel who kill and to the families of the condemned. In the retentionist account murder victims' families receive recognition; this reading holds that the killing transfers no good to them.
% ABSENT_VOICES: The executed dead cannot speak. The people on death row are physically absent from legislatures and speak mostly through lawyers. Murder victims' families who oppose execution are displaced in public argument by those claiming to speak for victims. Execution personnel are bound by employment and silence. Exonerated people are heard only after years of litigation, if at all.
% DISAPPEARANCE_RATIONALE: If the execution authority vanished overnight, thousands under sentence would be resentenced and would live; capital prosecution units, death rows, execution teams, and drug suppliers would be dismantled or reassigned; retribution and prevention would be pursued by other means (life without parole, secure prisons); the political capital of retentionist coalitions would evaporate; and families awaiting a killing would face a different future. Abolitionist jurisdictions show the order reorganizing around an alternative sanction.
% FOUNDING_PROBLEM: How does a polity impose a final sanction for the worst homicides without descending into private vengeance, and how does it hold offenders judged beyond release? Early capital regimes were built to answer that question.
% FOUNDING_PROBLEM_CORROBORATION: Abolitionists corroborate the dead status from outside the benefiting parties: comparative evidence from the many states and peer democracies that ended executions while murder rates moved with other factors, plus research on life without parole showing incapacitation is achieved without execution. Retentionist coalitions attest the problem is still live, citing murder and desert. Exonerated survivors and innocence research attest that the arrangement cannot reliably identify whom it punishes.
narrative_ontology:disappearance_verdict(state_execution_authority__abolition_reading, world_rearranges).
narrative_ontology:founding_problem_status(state_execution_authority__abolition_reading, dead).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(state_execution_authority__abolition_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(state_execution_authority__abolition_reading, 'none', 1).
narrative_ontology:epsilon_provenance(state_execution_authority__abolition_reading, 0.92, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(state_execution_authority__abolition_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(state_execution_authority__abolition_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(state_execution_authority__abolition_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.92 because the transfer is maximal and irreversible: a life, decades of confinement under threat, and permanent foreclosure of remedy. Suppression is 0.90 because persistence rests on coercion rather than consent: physical control on death row, sealed protocols, procedural default and habeas limits that close off challenges, and the enforcement act itself. Theater is 0.45: executions are rare relative to the apparatus, lethal injection presents a killing as a clinical procedure, and appellate and clemency ritual performs deliberation that rarely alters outcomes - yet the function is not purely performative, since people are actually killed. Accessibility collapse is 0.62: for the condemned, alternatives collapse almost entirely (exit is execution or a commutation only the state can grant); for the polity abolition is a demonstrated alternative, which keeps the scalar below the mountain range. Resistance is 0.70 from organized abolition, innocence litigation, dissenting victims' families, and the condemned. The claimed type is snare: the coordination problem is real, but the extraction is the function, exits are suppressed, and identifiable victims bear the cost.
 *
 * PERSPECTIVAL GAP:
 *   The seats diverge sharply. From the agenda-setter and beneficiary seats the arrangement is sovereign authority exercised through accountable procedure, or at least a settled constitutional power - the state sees process, the coalition sees justice delivered and political reward. From the condemned seat the same structure is a machine that holds a person for years and then kills them, with no exit they control. From the executioner's seat it is a job that requires killing. From the exoneree's seat it is a system that proved itself wrong and cannot give back the years. The engine computes these per-seat classifications; this story does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   The retentionist coalition and the capital bureaucracy are declared beneficiaries because they collect from the arrangement's operation - legitimacy, offices, budgets, careers - while contributing none of its costs. The executed, the condemned, the exonerees, the execution personnel, and the families of the condemned are declared victims because they bear its costs; in this framework victim is a structural fact about who pays, not a verdict about who is innocent. This reading's distinct claim is that legal guilt does not remove the executed from that set: desert may justify a cost but does not stop it from being one, and the wrongful execution shows the state cannot reliably separate the guilty from the innocent anyway.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is snare versus tangled_rope versus piton. Tangled_rope requires a genuine coordination function alongside the extraction; this reading holds that whatever coordination execution once supplied is now supplied by secure imprisonment, so the killing adds no coordination. Piton would require atrophied performance with no beneficiary profiting enough to maintain it - not this story, since the coalition and the bureaucracy do profit and executions continue. What remains is snare: a real problem attached to an apparatus whose persistence depends on coercion and on closed exits. The moderate theater ratio is what separates a functioning snare from a piton's decay: the ritual is not empty, it is doing the work of making a killing look like a procedure. Fixing cost is authored cheap because jurisdictions abolish routinely and administrably - persistence is capture, not the price of the fix.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_committer_structure,
    'This story is the abolition_reading of the kernel state_execution_authority. Which structural elements would the sibling readings change, and where exactly is the disagreement located?',
    'Place the three reading-stories side by side. The retributive reading moves executed persons from the victim set into a deserved-punishment set and seats the polity as a legitimate beneficiary of restored moral balance. The deterrence reading makes extractiveness conditional on measured preventive effect, so its epsilon falls if execution demonstrably prevents murders. The abolition reading rejects both by making the act impermissible independent of severity and consequence.',
    'If the sibling readings'' structure is right, this reading''s high epsilon is reading-relative; if the categorical claim holds, the sibling epsilons are mis-specified because they price an impermissible act as a cost or a good.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_committer_structure, conceptual, 'Committer structure: the three readings disagree over the moral status of the executed and over whether consequences can price the act.').

omega_variable(
    victim_status_of_the_guilty,
    'Does legal guilt remove an executed person from the victim set?',
    'Test victim-set membership against other extraction cases: is a person lawfully convicted of a heinous crime still an agent from whom the arrangement takes? Compare with the retributive reading, where guilt changes the sign of the transfer from extraction to desert.',
    'If guilt removes the executed from the victim set, epsilon falls sharply and the arrangement resembles a rope; if not, every execution is extraction regardless of desert and epsilon stays high.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(victim_status_of_the_guilty, conceptual, 'Whether desert neutralizes the extraction or only changes its justification.').

omega_variable(
    irreducibility_of_wrongful_execution,
    'Is the wrongful-execution rate structurally irreducible given adversarial trial plus capital habeas, or is it a remediable procedural defect?',
    'Compare capital error-reversal rates, DNA exonerations, and estimated false-conviction rates across procedural regimes; test whether added safeguards reduce the rate or only its visibility.',
    'If irreducible, the ''systemic illegitimacy'' claim is grounded in the mechanism itself; if remediable, the procedural-safeguard position gains support and the abolition epsilon falls.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(irreducibility_of_wrongful_execution, empirical, 'Whether the error is in the machinery''s design or in its current operation.').

omega_variable(
    coordination_residual_of_incapacitation,
    'Is secure incapacitation the genuine coordination function, with execution as surplus extraction above an already solved problem?',
    'Recidivism and institutional-violence data for life-without-parole cohorts and for death-row conditions; comparison of prison security outcomes between abolition and retention jurisdictions.',
    'If execution adds no incapacitation, the coordination story is cover and the arrangement is a pure snare; if it does, part of the measured extraction is a coordination cost.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(coordination_residual_of_incapacitation, empirical, 'Whether any genuine coordination function remains once imprisonment provides incapacitation.').

omega_variable(
    benefit_legitimacy_of_retentionist_gains,
    'Do the retentionist coalition and the capital bureaucracy collect a genuine good - justice, closure, deterrence - or only political and institutional rents?',
    'Trace what the beneficiaries actually receive: budgets, offices, electoral advantage, psychological satisfaction; and test whether murder victims'' families'' outcomes improve with execution.',
    'If only rents, the arrangement is a snare sustained by capture and the beneficiary seats are illegitimate; if genuine goods, it is a tangled rope with a real coordination function.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(benefit_legitimacy_of_retentionist_gains, preference, 'Whether the collected benefits are real goods or captured rents.').

omega_variable(
    suppression_mechanism_death_row,
    'Is the measured suppression primarily physical (execution and isolation) or legal-discursive (procedural default, habeas limits, sealed protocols that foreclose challenge)?',
    'Compare the suppression experienced by condemned persons across jurisdictions with different habeas regimes and different protocol transparency.',
    'If legal-discursive, suppression persists after physical confinement ends - exonerees remain constrained - and the arrangement''s coercive core is the foreclosure of remedy.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_death_row, empirical, 'Structural versus legal-discursive suppression mechanism.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(state_execution_authority__abolition_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(stat_tr_t0, state_execution_authority__abolition_reading, theater_ratio, 0, 0.3).
narrative_ontology:measurement(stat_tr_t6, state_execution_authority__abolition_reading, theater_ratio, 6, 0.33).
narrative_ontology:measurement(stat_tr_t12, state_execution_authority__abolition_reading, theater_ratio, 12, 0.37).
narrative_ontology:measurement(stat_tr_t18, state_execution_authority__abolition_reading, theater_ratio, 18, 0.4).
narrative_ontology:measurement(stat_tr_t24, state_execution_authority__abolition_reading, theater_ratio, 24, 0.43).
narrative_ontology:measurement(stat_tr_t30, state_execution_authority__abolition_reading, theater_ratio, 30, 0.45).

% Extraction over time
narrative_ontology:measurement(stat_be_t0, state_execution_authority__abolition_reading, base_extractiveness, 0, 0.84).
narrative_ontology:measurement(stat_be_t6, state_execution_authority__abolition_reading, base_extractiveness, 6, 0.86).
narrative_ontology:measurement(stat_be_t12, state_execution_authority__abolition_reading, base_extractiveness, 12, 0.88).
narrative_ontology:measurement(stat_be_t18, state_execution_authority__abolition_reading, base_extractiveness, 18, 0.9).
narrative_ontology:measurement(stat_be_t24, state_execution_authority__abolition_reading, base_extractiveness, 24, 0.91).
narrative_ontology:measurement(stat_be_t30, state_execution_authority__abolition_reading, base_extractiveness, 30, 0.92).

% Suppression requirement over time
narrative_ontology:measurement(stat_su_t0, state_execution_authority__abolition_reading, suppression_requirement, 0, 0.74).
narrative_ontology:measurement(stat_su_t6, state_execution_authority__abolition_reading, suppression_requirement, 6, 0.78).
narrative_ontology:measurement(stat_su_t12, state_execution_authority__abolition_reading, suppression_requirement, 12, 0.82).
narrative_ontology:measurement(stat_su_t18, state_execution_authority__abolition_reading, suppression_requirement, 18, 0.85).
narrative_ontology:measurement(stat_su_t24, state_execution_authority__abolition_reading, suppression_requirement, 24, 0.88).
narrative_ontology:measurement(stat_su_t30, state_execution_authority__abolition_reading, suppression_requirement, 30, 0.9).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(state_execution_authority__abolition_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(state_execution_authority__abolition_reading, state_execution_authority__retributive_reading).
narrative_ontology:affects_constraint(state_execution_authority__abolition_reading, state_execution_authority__deterrence_reading).

% DUAL FORMULATION NOTE:
% state_execution_authority is a kernel with three readings: abolition, retributive, deterrence. Each is a separate constraint with its own epsilon, victim/beneficiary structure, and classification. The abolition reading's epsilon is the highest because it treats the act as categorically impermissible; the deterrence reading's epsilon is conditional on preventive effect; the retributive reading's epsilon depends on whether desert neutralizes extraction.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
