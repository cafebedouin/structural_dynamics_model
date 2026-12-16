% ============================================================================
% CONSTRAINT STORY: state_killing_authority__deterrence_instrument
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-15
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_state_killing_authority__deterrence_instrument, []).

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
 *   constraint_id: state_killing_authority__deterrence_instrument
 *   human_readable: Capital Punishment as Deterrence Instrument
 *   domain: criminal_justice/political_philosophy/constitutional_law
 *
 * SUMMARY:
 *   The deterrence reading of state killing authority holds that capital
 *   punishment is justified if and only if it prevents future murders at
 *   acceptable cost. Structurally the reading places future potential victims
 *   in the beneficiary seat and the condemned person in the instrumental-cost
 *   seat: the state kills some people in order that others not be murdered.
 *   This story models the arrangement as it has actually operated in the
 *   United States across the post-Furman interval (1972-2024): executions are
 *   rare and delayed, death sentences have fallen sharply from their 1990s
 *   peak, death-row terms have lengthened, and the claim that execution
 *   deters more than life imprisonment remains unresolved. The claimed type
 *   is tangled rope: the arrangement performs a genuine coordination function
 *   (public adjudication of murder, incapacitation, norm expression, and the
 *   claimed deterrent effect) through asymmetric, actively enforced
 *   extraction from the condemned. The metrics are authored independently of
 *   that claim.
 *
 * KEY AGENTS:
 *   - future_potential_victims: Primary beneficiary (powerless/constrained) â the claimed beneficiaries of murder prevention, whose benefit is counterfactual
 *   - condemned_persons: Primary target (powerless/trapped) â bears the terminal extraction
 *   - retentionist_state: Agenda setter (institutional/constrained) â authorizes and carries out executions, bears fiscal and legitimacy costs
 *   - capital_prosecutors: Agenda setter and secondary beneficiary (organized/arbitrage) â charging discretion, plea leverage, electoral capital
 *   - condemned_families: Payer (powerless/constrained) â grief, cost, and uncertainty outside the balance sheet
 *   - homicide_victims_families: Beneficiary and secondary payer (moderate/constrained) â symbolic affirmation and a reopened loss
 *   - witherspoon_excluded_jurors: Excluded (powerless/constrained) â death-qualification removes opponents from the deciding jury
 *   - deterrence_researchers: Analytical observer (moderate/analytical) â the empirical estimates on which the criterion turns
 *   - constitutional_courts: Institutional observer (institutional/analytical) â adjudicate limits and can impose remedies
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(state_killing_authority__deterrence_instrument, 0.76).
domain_priors:suppression_score(state_killing_authority__deterrence_instrument, 0.84).
domain_priors:theater_ratio(state_killing_authority__deterrence_instrument, 0.55).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(state_killing_authority__deterrence_instrument, extractiveness, 0.76).
narrative_ontology:constraint_metric(state_killing_authority__deterrence_instrument, suppression_requirement, 0.84).
narrative_ontology:constraint_metric(state_killing_authority__deterrence_instrument, theater_ratio, 0.55).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(state_killing_authority__deterrence_instrument, accessibility_collapse, 0.72).
narrative_ontology:constraint_metric(state_killing_authority__deterrence_instrument, resistance, 0.62).

% --- Constraint claim ---
narrative_ontology:constraint_claim(state_killing_authority__deterrence_instrument, tangled_rope).
narrative_ontology:human_readable(state_killing_authority__deterrence_instrument, "Capital Punishment as Deterrence Instrument").
narrative_ontology:topic_domain(state_killing_authority__deterrence_instrument, "criminal_justice/political_philosophy/constitutional_law").

domain_priors:requires_active_enforcement(state_killing_authority__deterrence_instrument).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(state_killing_authority__deterrence_instrument, '43c7dc26-d6a7-4fb8-a60f-6649949c7101').
narrative_ontology:cs_kernel_codification('43c7dc26-d6a7-4fb8-a60f-6649949c7101', formalized).
narrative_ontology:cs_authority_grounding('43c7dc26-d6a7-4fb8-a60f-6649949c7101', practice).
narrative_ontology:cs_interpretation_layer_present('43c7dc26-d6a7-4fb8-a60f-6649949c7101').
narrative_ontology:cs_reading_relation('43c7dc26-d6a7-4fb8-a60f-6649949c7101', state_killing_authority__categorical_abolition, influences).
narrative_ontology:cs_reading_relation('43c7dc26-d6a7-4fb8-a60f-6649949c7101', state_killing_authority__retributive_desert, coexists_with).
narrative_ontology:cs_axiom('43c7dc26-d6a7-4fb8-a60f-6649949c7101', foundational, net_murder_prevention_is_the_justifying_criterion).
narrative_ontology:cs_axiom_status(net_murder_prevention_is_the_justifying_criterion, holdable).
narrative_ontology:cs_axiom_grounding('43c7dc26-d6a7-4fb8-a60f-6649949c7101', net_murder_prevention_is_the_justifying_criterion, empirically_contingent).
narrative_ontology:cs_axiom('43c7dc26-d6a7-4fb8-a60f-6649949c7101', secondary, condemned_person_is_instrumental_cost).
narrative_ontology:cs_axiom_status(condemned_person_is_instrumental_cost, holdable).
narrative_ontology:cs_axiom_grounding('43c7dc26-d6a7-4fb8-a60f-6649949c7101', condemned_person_is_instrumental_cost, instrumental).
narrative_ontology:cs_reference_frame('43c7dc26-d6a7-4fb8-a60f-6649949c7101', empirical_efficacy_standard).
narrative_ontology:cs_drift_state('43c7dc26-d6a7-4fb8-a60f-6649949c7101', post_evidence_review, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('43c7dc26-d6a7-4fb8-a60f-6649949c7101', '').
narrative_ontology:cs_kernel_id(state_killing_authority__deterrence_instrument, state_killing_authority).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(state_killing_authority__deterrence_instrument, future_potential_victims).
narrative_ontology:constraint_beneficiary(state_killing_authority__deterrence_instrument, homicide_victims_families).
narrative_ontology:constraint_victim(state_killing_authority__deterrence_instrument, condemned_persons).
narrative_ontology:constraint_victim(state_killing_authority__deterrence_instrument, condemned_families).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(state_killing_authority__deterrence_instrument, capital_prosecutors).
narrative_ontology:constraint_victim(state_killing_authority__deterrence_instrument, homicide_victims_families).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Authorizes, funds, and carries out executions through its courts, prosecutors, death rows, and execution teams. Claims the authority on the deterrence criterion (and, in practice, also on retribution). Bears the fiscal cost of capital trials, decades of death-row confinement, and the legitimacy cost of botched executions and exonerations. Could abolish by statute or judicial ruling, but is locked into the machinery by retentionist coalitions, federalism, and the institutions it has built.
narrative_ontology:constraint_stakeholder(state_killing_authority__deterrence_instrument, retentionist_state, agenda_setter,
    institutional, generational, constrained, national).

% Decide whether to seek death, in which counties, and against whom. The death threat converts into plea leverage (defendants plead to life sentences to avoid execution) and into electoral and professional capital, and a small number of offices drive most death sentences. Can decline to seek death case by case or office-wide; face little formal constraint on seeking it.
narrative_ontology:constraint_stakeholder(state_killing_authority__deterrence_instrument, capital_prosecutors, agenda_setter,
    organized, biographical, arbitrage, regional).
narrative_ontology:stakeholder_secondary_role(state_killing_authority__deterrence_instrument, capital_prosecutors, beneficiary).

% Bear the constraint's terminal cost: years in high-security confinement on death row followed, in a minority of cases, by execution. Mostly indigent, disproportionately poorly represented at trial and overrepresented among racial minorities. Legal exits (appeal, clemency) succeed rarely and clemency is near-zero. Their death is the extraction the arrangement performs.
narrative_ontology:constraint_stakeholder(state_killing_authority__deterrence_instrument, condemned_persons, payer,
    powerless, biographical, trapped, national).

% Bear years of uncertainty, the costs of visits and legal support, and the grief of the execution; often depended on the condemned for income. Their suffering does not enter the deterrence balance sheet and they hold no seat in the process.
narrative_ontology:constraint_stakeholder(state_killing_authority__deterrence_instrument, condemned_families, payer,
    powerless, biographical, constrained, national).

% The reading's intended beneficiaries: people who would be murdered absent deterrence. They hold no seat at the table and cannot choose whether the death penalty is maintained on their behalf. Their benefit is entirely counterfactual: it exists only if the marginal deterrent effect is real, and none of them can observe whether it is.
narrative_ontology:constraint_stakeholder(state_killing_authority__deterrence_instrument, future_potential_victims, beneficiary,
    powerless, biographical, constrained, national).

% Receive expressive affirmation that their loss is taken seriously, and are invoked as the human face of the justification. Many also bear a decades-long process in which executions, stays, and appeals reopen the loss; many oppose the execution and are not consulted. What flows to them is symbolic rather than material.
narrative_ontology:constraint_stakeholder(state_killing_authority__deterrence_instrument, homicide_victims_families, beneficiary,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(state_killing_authority__deterrence_instrument, homicide_victims_families, payer).

% Citizens who oppose the death penalty are removable from capital juries for cause (death qualification), so the jury that decides life and death is composed of people more favorable to execution than the public. They would contest the sentence at its source but are kept out of the room; their exclusion shapes the outcome more than any argument they could make.
narrative_ontology:constraint_stakeholder(state_killing_authority__deterrence_instrument, witherspoon_excluded_jurors, excluded,
    powerless, biographical, constrained, local).

% Econometricians and criminologists who estimate whether executions reduce homicides. Their estimates range from substantial deterrence to none or a small increase, depending on model and period. They have no authority over the arrangement; their findings are cited by both sides. The data are thin because executions are rare and correlated with other harsh policies.
narrative_ontology:constraint_stakeholder(state_killing_authority__deterrence_instrument, deterrence_researchers, observer,
    moderate, biographical, analytical, national).

% Adjudicate whether execution complies with constitutional limits; have halted executions for years at a time (1972), narrowed who may be executed, and upheld the practice on deterrence-and-retribution grounds. Can impose remedies that would end or reshape the arrangement, but defer to legislatures and to procedural posture. Their legitimacy is itself a stake in the arrangement.
narrative_ontology:constraint_stakeholder(state_killing_authority__deterrence_instrument, constitutional_courts, observer,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(state_killing_authority__deterrence_instrument, capital_prosecutors).
narrative_ontology:fixing_cost_class(state_killing_authority__deterrence_instrument, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: The real coordination problem is homicide and the private vengeance that follows it. The arrangement concentrates the response to murder in a public process, incapacitates the most dangerous offenders, provides a determinate answer to what a murder deserves, and (on this reading's claim) raises the expected cost of murder so that fewer are committed. It also coordinates courthouse, death row, and execution chamber into a single authoritative procedure.
% TRANSFER_FUNCTION: Moves the life of the condemned from the condemned to the state (execution); moves years of liberty and psychological welfare from the condemned and their families into the machinery; moves fear of death toward would-be murderers (claimed); moves expressive affirmation and closure toward victims' families and the public (symbolic); moves plea leverage and electoral capital toward prosecutors; and moves large sums from taxpayers to courts, defense counsel, prisons, and execution apparatus.
% ABSENT_VOICES: The condemned's own account of the arrangement is mediated by counsel and rarely heard; those executed despite plausible innocence cannot speak; murder defendants who pled to life sentences under the threat of death never got a trial at which the deterrence question was tested; victim family members who oppose execution are commonly not consulted; and citizens opposed to death are excluded from capital juries, so the deliberative body that imposes it has already filtered out dissent.
% DISAPPEARANCE_RATIONALE: Institutions depend on it: death rows, execution chambers, capital defense offices, victim-family services, and prosecutorial bargaining postures would all reorganize, and murder defendants would plead against a different threat. Whether the homicide rate would change is the contested question: most evidence suggests little or no marginal effect over life without parole, in which case the rearrangement would be institutional without a public-safety cost; if deterrence is real, some murders would follow. The institutional rearrangement is certain; the murder-rate consequence is what the parties dispute.
% FOUNDING_PROBLEM: Murder, and the disorder that follows it: a society needed a public, authoritative response to the most serious crime, one that would both restrain dangerous offenders and deter others, instead of private vengeance or uncoordinated punishment.
% FOUNDING_PROBLEM_CORROBORATION: The retentionist state attests the problem is live (murder continues; deterrence is claimed). Corroboration from outside the benefiting parties cuts both ways: criminological panels have found the deterrence evidence inconclusive or insufficient to carry policy weight (the National Research Council's 2012 review), and abolitionist jurisdictions using life without parole report no murder-rate penalty for abolition. Neither side's corroboration is decisive: the empirical record is genuinely disputed, and the retributive rationale that in practice sustains the arrangement is not the founding problem at all.
narrative_ontology:disappearance_verdict(state_killing_authority__deterrence_instrument, world_rearranges).
narrative_ontology:founding_problem_status(state_killing_authority__deterrence_instrument, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(state_killing_authority__deterrence_instrument, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(state_killing_authority__deterrence_instrument, 'none', 1).
narrative_ontology:epsilon_provenance(state_killing_authority__deterrence_instrument, 0.76, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(state_killing_authority__deterrence_instrument_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(state_killing_authority__deterrence_instrument, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(state_killing_authority__deterrence_instrument_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is high (0.76 at the end of the interval) because the constraint's terminal cost is the condemned person's life, preceded by years of high-security confinement; extraction per person has risen as death-row duration has lengthened even while executions have fallen. Suppression is higher still (0.84) because the condemned cannot exit: clemency is near-zero, appeals almost always fail, and the jury that imposed the sentence was filtered against those who would refuse to impose it. Theater is moderate and rising (0.25 in 1972 to 0.55 in 2024): the ratio of death sentences to executions has widened to the point where most of the machinery's activity is expressive rather than killing, and the deterrence claim that justifies it has not been demonstrated. Accessibility collapse (0.72) is high for the condemned but incomplete for the polity: life without parole and abolition remain live alternatives. Resistance (0.62) is substantial: abolition movements, litigation, moratoria, declining public support, and international pressure. The claimed type and the metrics are independent authored facts: a reader who takes the deterrence evidence at face value would compute a more benign profile; a reader who takes the empirical reviews seriously would compute a more extractive one. The engine measures the divergence.
 *
 * PERSPECTIVAL GAP:
 *   From the retentionist state's seat the arrangement is a legitimate public-safety instrument with a difficult empirical question attached. From the condemned person's seat it is an irreversible imposition that no exercise of their agency can alter. From the prosecutor's seat it is a bargaining asset and a career resource. From the future potential victim's seat it is a protection that may or may not exist and over which they have no say. The engine computes these seat differences from power and exit; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   The beneficiary declarations (future potential victims, homicide victims' families) push those seats toward the beneficiary end (low d); the victim declarations (condemned persons, condemned families) push theirs toward the target end (high d), amplified by the condemned's trapped exit and powerless position. Prosecutors hold agenda-setting power with arbitrage-grade discretion, so their seat sits near the beneficiary end even though they are not in the declared beneficiary set. The state sits between: it administers the constraint and bears its fiscal and legitimacy costs. The derived directionality reflects these structural positions, not the merits of the deterrence claim.
 *
 * MANDATROPHY ANALYSIS:
 *   The deterrence mandate is a clear case of contested mandatrophy. If the founding problem (murder) has been substantially addressed by other means (life without parole, improved policing, demographic change), then the deterrence rationale is a dead mandate kept alive by retributive substitution and institutional inertia: a snare or piton wearing a tangled-rope justification. If the deterrent effect is real, the same structure is a genuine tangled rope whose extraction is justified. The classification refuses to settle this by fiat: founding_problem_status is contested, the corroboration names outside attestors on both sides, and the marginal-deterrence omega records the decisive open question. Note that the reading's own criterion would abolish the practice if that omega resolved against deterrence, which is why the retentionist coalition in practice relies on retribution rather than on the criterion it claims.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    marginal_deterrence_over_life_imprisonment,
    'Does capital punishment deter homicides beyond the deterrence already supplied by life imprisonment without parole?',
    'Credible causal estimates from comparative state panels, abolition and moratorium natural experiments, and time-series around highly publicized executions, net of incapacitation and of selection in charging. The decisive comparison is execution versus life without parole, not execution versus nothing.',
    'If the marginal effect is zero or negative, the reading''s own criterion fails and the arrangement becomes extraction without justification (snare-like); if the effect is substantial, the reading''s justification holds and the extraction is a genuine tangled rope. This single unresolved question flips the classification.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(marginal_deterrence_over_life_imprisonment, empirical, 'The decisive empirical question for the deterrence reading.').

omega_variable(
    acceptable_cost_threshold,
    'What counts as acceptable cost: erroneous executions, racial disparity in who is sentenced, decades of solitary confinement, fiscal cost, or the suffering of the condemned''s families?',
    'Normative specification rather than empirical discovery: the reading must state a cost function before the evidence can decide anything. Comparative jurisprudence from abolitionist states and foreign constitutional courts shows different specifications.',
    'A narrow cost function (homicides only) makes the reading easier to satisfy; a broad one (error, disparity, confinement) may make the criterion fail even if deterrence is real.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(acceptable_cost_threshold, preference, 'The acceptable-cost clause is under-specified and value-laden.').

omega_variable(
    deterrence_incapacitation_identification,
    'How much of any observed murder reduction is deterrence rather than incapacitation of the executed or selection of the worst offenders?',
    'Decomposition designs that separate the executed person''s future dangerousness from the general deterrent signal, plus comparative studies of death-row release and recidivism rates.',
    'If the effect is mostly incapacitation, life without parole captures it and the death penalty adds only extraction; if the effect is genuinely deterrent, the reading''s beneficiary set (future potential victims) is real.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(deterrence_incapacitation_identification, empirical, 'Identifying what mechanism, if any, produces the effect.').

omega_variable(
    kernel_reading_identity,
    'This story instantiates the deterrence_instrument reading of the state_killing_authority kernel; what would the sibling readings (categorical_abolition, retributive_desert) change structurally?',
    'Compare the sibling constraints compiled from the same kernel: the beneficiary set, the grounding of authority, and the role assigned to the condemned person.',
    'The readings disagree about where justification lives: in consequences (this reading), in categorical duty (abolition), or in proportionality (desert). The disagreement is located in the beneficiary structure and the authority grounding, not in the description of the condemned person''s cost, which all three readings can agree on.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_identity, conceptual, 'Committer-axis record: one reading of a contested kernel.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(state_killing_authority__deterrence_instrument, 1972, 2024).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(stat_tr_t1972, state_killing_authority__deterrence_instrument, theater_ratio, 1972, 0.25).
narrative_ontology:measurement(stat_tr_t1980, state_killing_authority__deterrence_instrument, theater_ratio, 1980, 0.3).
narrative_ontology:measurement(stat_tr_t1990, state_killing_authority__deterrence_instrument, theater_ratio, 1990, 0.38).
narrative_ontology:measurement(stat_tr_t2000, state_killing_authority__deterrence_instrument, theater_ratio, 2000, 0.42).
narrative_ontology:measurement(stat_tr_t2010, state_killing_authority__deterrence_instrument, theater_ratio, 2010, 0.48).
narrative_ontology:measurement(stat_tr_t2020, state_killing_authority__deterrence_instrument, theater_ratio, 2020, 0.52).
narrative_ontology:measurement(stat_tr_t2024, state_killing_authority__deterrence_instrument, theater_ratio, 2024, 0.55).

% Extraction over time
narrative_ontology:measurement(stat_be_t1972, state_killing_authority__deterrence_instrument, base_extractiveness, 1972, 0.55).
narrative_ontology:measurement(stat_be_t1980, state_killing_authority__deterrence_instrument, base_extractiveness, 1980, 0.62).
narrative_ontology:measurement(stat_be_t1990, state_killing_authority__deterrence_instrument, base_extractiveness, 1990, 0.68).
narrative_ontology:measurement(stat_be_t2000, state_killing_authority__deterrence_instrument, base_extractiveness, 2000, 0.73).
narrative_ontology:measurement(stat_be_t2010, state_killing_authority__deterrence_instrument, base_extractiveness, 2010, 0.74).
narrative_ontology:measurement(stat_be_t2020, state_killing_authority__deterrence_instrument, base_extractiveness, 2020, 0.75).
narrative_ontology:measurement(stat_be_t2024, state_killing_authority__deterrence_instrument, base_extractiveness, 2024, 0.76).

% Suppression requirement over time
narrative_ontology:measurement(stat_su_t1972, state_killing_authority__deterrence_instrument, suppression_requirement, 1972, 0.5).
narrative_ontology:measurement(stat_su_t1980, state_killing_authority__deterrence_instrument, suppression_requirement, 1980, 0.62).
narrative_ontology:measurement(stat_su_t1990, state_killing_authority__deterrence_instrument, suppression_requirement, 1990, 0.72).
narrative_ontology:measurement(stat_su_t2000, state_killing_authority__deterrence_instrument, suppression_requirement, 2000, 0.78).
narrative_ontology:measurement(stat_su_t2010, state_killing_authority__deterrence_instrument, suppression_requirement, 2010, 0.81).
narrative_ontology:measurement(stat_su_t2020, state_killing_authority__deterrence_instrument, suppression_requirement, 2020, 0.83).
narrative_ontology:measurement(stat_su_t2024, state_killing_authority__deterrence_instrument, suppression_requirement, 2024, 0.84).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(state_killing_authority__deterrence_instrument, enforcement_mechanism).
narrative_ontology:affects_constraint(state_killing_authority__deterrence_instrument, state_killing_authority__retributive_desert).
narrative_ontology:affects_constraint(state_killing_authority__deterrence_instrument, state_killing_authority__categorical_abolition).

% DUAL FORMULATION NOTE:
% The state_killing_authority kernel decomposes into three readings of one persisting commitment. This story is the deterrence reading; it coexists with the desert reading in hybrid sentencing frameworks and structurally influences the abolition reading by making its case empirically contingent.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
