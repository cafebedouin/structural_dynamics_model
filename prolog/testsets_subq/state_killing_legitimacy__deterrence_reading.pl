% ============================================================================
% CONSTRAINT STORY: state_killing_legitimacy__deterrence_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_state_killing_legitimacy__deterrence_reading, []).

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
 *   constraint_id: state_killing_legitimacy__deterrence_reading
 *   human_readable: Capital Punishment Justified as Deterrent Signal
 *   domain: criminal_justice/political_philosophy/legal_theory
 *
 * SUMMARY:
 *   Capital punishment justified as a rational signal: the state executes a
 *   convicted murderer so that prospective murderers will not kill, treating
 *   the offender's life as a means to the social end of fewer homicides. This
 *   story is one reading of the contested state_killing_legitimacy kernel.
 *   The retributive reading justifies the same practice by desert, and the
 *   abolition reading rejects it categorically on human-dignity grounds; the
 *   deterrence reading is distinguished by its forward-looking empirical
 *   premise and its instrumental structure. The extractiveness value is
 *   authored for the standing arrangement under contest, capital punishment
 *   as operated, assessed from this reading's own seat: moderate, because the
 *   extraction from the condemned is severe and years-long while the claimed
 *   deterrent benefit is contested and the practice's reach is narrow. The
 *   sibling readings do not share this value: an abolitionist reading authors
 *   the same referent much higher, a retributive reading assesses it through
 *   desert rather than utility. No reading's value is averaged into
 *   another's.
 *
 * KEY AGENTS:
 *   - state_execution_apparatus: agenda setter and institutional beneficiary (institutional / arbitrage) - administers and enforces the killing, accrues legitimacy and political capital
 *   - death_row_condemned: primary cost-bearer (powerless / trapped) - waits under sentence, loses life and liberty
 *   - condemned_families: secondary cost-bearer (powerless / constrained) - bears years of process and the execution
 *   - potential_homicide_victims: intended beneficiary (powerless / constrained) - the claimed recipients of the deterrent signal
 *   - murder_victims_families: symbolic beneficiary and secondary bearer (organized / constrained) - given a speaking role and closure claims
 *   - abolitionist_movement: excluded (organized / constrained) - the suppressed exit argument
 *   - deterrence_researchers: analytical observer (moderate / analytical) - produces the contested evidence
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(state_killing_legitimacy__deterrence_reading, 0.55).
domain_priors:suppression_score(state_killing_legitimacy__deterrence_reading, 0.85).
domain_priors:theater_ratio(state_killing_legitimacy__deterrence_reading, 0.5).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(state_killing_legitimacy__deterrence_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(state_killing_legitimacy__deterrence_reading, suppression_requirement, 0.85).
narrative_ontology:constraint_metric(state_killing_legitimacy__deterrence_reading, theater_ratio, 0.5).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(state_killing_legitimacy__deterrence_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(state_killing_legitimacy__deterrence_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(state_killing_legitimacy__deterrence_reading, tangled_rope).
narrative_ontology:human_readable(state_killing_legitimacy__deterrence_reading, "Capital Punishment Justified as Deterrent Signal").
narrative_ontology:topic_domain(state_killing_legitimacy__deterrence_reading, "criminal_justice/political_philosophy/legal_theory").

domain_priors:requires_active_enforcement(state_killing_legitimacy__deterrence_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(state_killing_legitimacy__deterrence_reading, '72041b0a-3ab3-4c63-8ab7-a0ef1f128409').
narrative_ontology:cs_kernel_codification('72041b0a-3ab3-4c63-8ab7-a0ef1f128409', formalized).
narrative_ontology:cs_authority_grounding('72041b0a-3ab3-4c63-8ab7-a0ef1f128409', practice).
narrative_ontology:cs_interpretation_layer_present('72041b0a-3ab3-4c63-8ab7-a0ef1f128409').
narrative_ontology:cs_reading_relation('72041b0a-3ab3-4c63-8ab7-a0ef1f128409', state_killing_legitimacy__retributive_reading, coexists_with).
narrative_ontology:cs_reading_relation('72041b0a-3ab3-4c63-8ab7-a0ef1f128409', state_killing_legitimacy__abolition_reading, influences).
narrative_ontology:cs_axiom('72041b0a-3ab3-4c63-8ab7-a0ef1f128409', foundational, execution_deters_by_credible_signal).
narrative_ontology:cs_axiom_status(execution_deters_by_credible_signal, holdable).
narrative_ontology:cs_axiom_grounding('72041b0a-3ab3-4c63-8ab7-a0ef1f128409', execution_deters_by_credible_signal, empirically_contingent).
narrative_ontology:cs_axiom('72041b0a-3ab3-4c63-8ab7-a0ef1f128409', secondary, offender_instrumentalization_permissible_for_public_safety).
narrative_ontology:cs_axiom_status(offender_instrumentalization_permissible_for_public_safety, holdable).
narrative_ontology:cs_axiom_grounding('72041b0a-3ab3-4c63-8ab7-a0ef1f128409', offender_instrumentalization_permissible_for_public_safety, instrumental).
narrative_ontology:cs_reference_frame('72041b0a-3ab3-4c63-8ab7-a0ef1f128409', credible_deterrent_sanction).
narrative_ontology:cs_drift_state('72041b0a-3ab3-4c63-8ab7-a0ef1f128409', contemporary_empirical_era, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('72041b0a-3ab3-4c63-8ab7-a0ef1f128409', '').
narrative_ontology:cs_kernel_id(state_killing_legitimacy__deterrence_reading, state_killing_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(state_killing_legitimacy__deterrence_reading, potential_homicide_victims).
narrative_ontology:constraint_beneficiary(state_killing_legitimacy__deterrence_reading, state_execution_apparatus).
narrative_ontology:constraint_victim(state_killing_legitimacy__deterrence_reading, death_row_condemned).
narrative_ontology:constraint_victim(state_killing_legitimacy__deterrence_reading, condemned_families).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(state_killing_legitimacy__deterrence_reading, murder_victims_families).
narrative_ontology:constraint_victim(state_killing_legitimacy__deterrence_reading, murder_victims_families).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Prosecutes capital cases, seeks death sentences, carries out executions, and defends the practice in court and in legislative findings. It invokes the deterrent signal as its public justification while collecting legitimacy and political capital from performing the ultimate sovereign act. It spends heavily on trial, appeals, and confinement, and it can reshape or end the practice at will.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__deterrence_reading, state_execution_apparatus, agenda_setter,
    institutional, generational, arbitrage, national).

% Waits years or decades under sentence of death, usually in restrictive confinement, while appeals and clemency petitions proceed. Life and liberty flow one way: the state takes them and delivers a claimed deterrent signal to others. Leaving the arrangement happens only by execution or by legal reversal; many condemned people are poor, and a documented number have been exonerated.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__deterrence_reading, death_row_condemned, payer,
    powerless, biographical, trapped, national).

% Bear years of uncertainty, the costs and logistics of visits and legal support, and the execution itself. Nothing material flows to them from the arrangement; their exposure is bounded by the condemned person's legal fate. They can distance themselves, but the state's process binds them as next of kin.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__deterrence_reading, condemned_families, payer,
    powerless, biographical, constrained, national).

% The diffuse class whose lives the deterrence reading claims to protect. They neither administer nor pay for the arrangement; they are said to receive safety from the credible threat of execution. They have no organized voice, cannot verify the benefit, and cannot opt out of being potential victims.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__deterrence_reading, potential_homicide_victims, beneficiary,
    powerless, biographical, constrained, national).

% Given a formal speaking role in the process and told that an execution delivers closure. They receive symbolic goods from the state's performance of the killing, while the decades-long process can prolong grief rather than end it. They are organized in victims' rights groups but do not set the agenda.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__deterrence_reading, murder_victims_families, beneficiary,
    organized, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(state_killing_legitimacy__deterrence_reading, murder_victims_families, payer).

% Human-rights and religious organizations, defense networks, and exonerees who argue the state should not kill. In retentionist jurisdictions they can litigate and protest but are shut out of the killing apparatus. Their structural objection is the exit argument the arrangement must keep suppressed.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__deterrence_reading, abolitionist_movement, excluded,
    organized, generational, constrained, global).

% Criminologists and economists who estimate whether executions deter. They produce the contested evidence the reading rests on, without administering the killing or bearing it. They can study the arrangement at a distance, though funding and data access are shaped by the state.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__deterrence_reading, deterrence_researchers, observer,
    moderate, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(state_killing_legitimacy__deterrence_reading, state_execution_apparatus).
narrative_ontology:fixing_cost_class(state_killing_legitimacy__deterrence_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Solves the assurance problem of lethal violence: a credible maximal sanction raises the expected cost of murder, incapacitates those who would kill again, and expresses the norm that life-taking is answered. This reading claims deterrence as the operative mechanism.
% TRANSFER_FUNCTION: Moves the offender's life and liberty, and the family's years of exposure, to the state; the state returns a claimed deterrent signal and symbolic assurance to the public, and legitimacy to itself.
% ABSENT_VOICES: The condemned themselves, whose voice reaches the record only through counsel; the abolitionist movement in retentionist jurisdictions, which can litigate and protest but is excluded from the killing apparatus; and future homicide victims, who cannot speak for the protection the reading promises. Murder victims' families are given a speaking role in the ritual even though this reading's justification does not rest on them.
% DISAPPEARANCE_RATIONALE: If capital punishment vanished overnight, prosecutors would drop a bargaining chip, death rows would convert to life without parole, prison and court budgets would shift, a political coalition would lose its symbolic cause, and the families who expected an execution would face a different grief process. The homicide problem would remain, but the institutional arrangement around it would reorganize.
% FOUNDING_PROBLEM: How a polity answers the gravest private wrong without private vengeance: a maximal, legally bounded sanction that deters would-be killers, incapacitates the dangerous, and expresses the community's judgment that murder is intolerable.
% FOUNDING_PROBLEM_CORROBORATION: Retentionist legislators and prosecutors attest the problem is live and the sanction serves it. Deterrence researchers outside the benefiting parties attest the deterrent effect is unestablished; the National Research Council's 2012 review found no reliable evidence, and later econometric claims remain disputed. Abolitionist criminologists and exonerees attest that imprisonment addresses the problem and the sanction is obsolete. No party outside the benefiting set attests a demonstrated deterrent effect.
narrative_ontology:disappearance_verdict(state_killing_legitimacy__deterrence_reading, world_rearranges).
narrative_ontology:founding_problem_status(state_killing_legitimacy__deterrence_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(state_killing_legitimacy__deterrence_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(state_killing_legitimacy__deterrence_reading, 'none', 1).
narrative_ontology:epsilon_provenance(state_killing_legitimacy__deterrence_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(state_killing_legitimacy__deterrence_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(state_killing_legitimacy__deterrence_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(state_killing_legitimacy__deterrence_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness 0.55: the arrangement takes a life and decades of liberty from each condemned person, but executions are few, and the coordination functions (incapacitation, norm expression, possible marginal deterrence) are real, so the value is moderate rather than maximal. Suppression 0.85: carrying out an execution requires total physical control of the condemned and a legal machinery that exhausts appeals; the suppression is raw and structural, not scaled by anything. Theater 0.50: with the deterrent effect unestablished, a growing share of activity is legal ritual and symbolic performance around a rare killing. Accessibility collapse 0.50: abolition is a live and widely practiced alternative, yet for the condemned individual the alternatives are exhausted by appeals and clemency. Resistance 0.55: abolitionist litigation, moratoria, and international pressure are substantial, but retentionist coalitions hold. The receipt surface records where the gains land: the state apparatus, not the diffuse public, captures the extraction, and the political cost of abolition is high relative to what any single fixer would bear. All temporal series share one time grid, 0 through 50, with every metric authored at every point.
 *
 * PERSPECTIVAL GAP:
 *   From the state's seat the practice is coordination: a credible signal, a public good, and an institutional duty. From the condemned's seat it is the terminal taking: the state converts a person into a message. Potential victims see a promised benefit they cannot verify. Murder victims' families are given a speaking role and symbolic closure while the process prolongs their exposure. The engine computes these divergent seats from the same structural data; this commentary does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   The state apparatus is a declared beneficiary and the agenda setter: it administers the killing, accrues legitimacy, and retains arbitrage-grade discretion to abolish or expand the practice, so it sits near the subsidized end. Potential homicide victims are beneficiaries with no power and no exit from being potential victims; their directionality is low even though the subsidy is counterfactual. The condemned are the clearest cost-bearers: powerless, trapped, national scope, so they sit near the full-cost end, and the families, constrained rather than trapped, sit high but below them. The excluded abolitionist movement is outside the beneficiary and victim declarations; its seat marks the suppressed exit argument rather than a position inside the arrangement.
 *
 * MANDATROPHY ANALYSIS:
 *   The deterrence mandate is to prevent future murders. Whether that mandate is live or dead is exactly what the contested evidence leaves open. If marginal deterrence is nil, the coordination story is cover and the constraint's operation computes toward extraction, with retribution and state legitimacy as the operative motives; if a robust effect exists, the coordination half is genuine and a hybrid classification is honest. Classifying by structural data rather than by the announced justification prevents both errors: it neither accepts deterrence as a natural necessity nor dismisses the genuine incapacitation and norm functions as pure extraction.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    marginal_deterrence_effect,
    'Does capital punishment deter homicide more than long imprisonment?',
    'Credible quasi-experimental designs comparing retentionist and moratorium jurisdictions while controlling for policing, demographics, and imprisonment rates; the National Research Council''s 2012 review found existing estimates too fragile to support a deterrent conclusion, and later studies remain disputed.',
    'If there is no marginal deterrent effect, the reading''s foundational empirical premise fails, the coordination half collapses, and the constraint computes toward extraction with retribution and state legitimacy as the operative motives. If a robust effect exists, the coordination half is genuine and the moderate extractiveness is at least partly justified.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(marginal_deterrence_effect, empirical, 'Whether execution deters more than imprisonment.').

omega_variable(
    instrumentalization_permissibility,
    'May the state kill one person as a means to saving others, even if deterrence is established?',
    'Normative argument rather than data: compare the abolition reading''s dignity axiom and the retributive reading''s desert axiom; the dispute is philosophical, not empirical.',
    'If instrumental killing is impermissible regardless of effect, the deterrence reading fails even on proven deterrence and the kernel resolves toward abolition or retribution.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(instrumentalization_permissibility, preference, 'Whether deterrence can justify using a person as a means.').

omega_variable(
    kernel_reading_structure,
    'This story is the deterrence reading of the state_killing_legitimacy kernel; what would change structurally under the sibling readings?',
    'Generate and compare the sibling constraints state_killing_legitimacy__retributive_reading and state_killing_legitimacy__abolition_reading.',
    'The retributive reading replaces forward-looking utility with backward-looking desert and shifts the beneficiary structure toward the victim''s community; the abolition reading denies any coordination function, authors extractiveness near maximum, and centers the condemned as victim. The readings locate the disagreement differently: empirical effect here, desert there, dignity in the third.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_structure, conceptual, 'Kernel decomposition: deterrence versus retributive and abolition readings.').

omega_variable(
    wrongful_execution_error,
    'How many executed people were innocent, and does the error rate change the deterrence calculus?',
    'Exoneration and post-conviction DNA records; death-row exoneration counts from the National Registry of Exonerations.',
    'A non-trivial error rate means the claimed deterrent signal is bought with the killing of innocent people, raising the effective extraction and strengthening the abolition reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(wrongful_execution_error, empirical, 'Error rate of the capital machinery.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(state_killing_legitimacy__deterrence_reading, 0, 50).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(stat_tr_t0, state_killing_legitimacy__deterrence_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(stat_tr_t10, state_killing_legitimacy__deterrence_reading, theater_ratio, 10, 0.28).
narrative_ontology:measurement(stat_tr_t20, state_killing_legitimacy__deterrence_reading, theater_ratio, 20, 0.36).
narrative_ontology:measurement(stat_tr_t30, state_killing_legitimacy__deterrence_reading, theater_ratio, 30, 0.44).
narrative_ontology:measurement(stat_tr_t40, state_killing_legitimacy__deterrence_reading, theater_ratio, 40, 0.48).
narrative_ontology:measurement(stat_tr_t50, state_killing_legitimacy__deterrence_reading, theater_ratio, 50, 0.5).

% Extraction over time
narrative_ontology:measurement(stat_be_t0, state_killing_legitimacy__deterrence_reading, base_extractiveness, 0, 0.4).
narrative_ontology:measurement(stat_be_t10, state_killing_legitimacy__deterrence_reading, base_extractiveness, 10, 0.5).
narrative_ontology:measurement(stat_be_t20, state_killing_legitimacy__deterrence_reading, base_extractiveness, 20, 0.58).
narrative_ontology:measurement(stat_be_t30, state_killing_legitimacy__deterrence_reading, base_extractiveness, 30, 0.62).
narrative_ontology:measurement(stat_be_t40, state_killing_legitimacy__deterrence_reading, base_extractiveness, 40, 0.6).
narrative_ontology:measurement(stat_be_t50, state_killing_legitimacy__deterrence_reading, base_extractiveness, 50, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(stat_su_t0, state_killing_legitimacy__deterrence_reading, suppression_requirement, 0, 0.6).
narrative_ontology:measurement(stat_su_t10, state_killing_legitimacy__deterrence_reading, suppression_requirement, 10, 0.72).
narrative_ontology:measurement(stat_su_t20, state_killing_legitimacy__deterrence_reading, suppression_requirement, 20, 0.82).
narrative_ontology:measurement(stat_su_t30, state_killing_legitimacy__deterrence_reading, suppression_requirement, 30, 0.88).
narrative_ontology:measurement(stat_su_t40, state_killing_legitimacy__deterrence_reading, suppression_requirement, 40, 0.86).
narrative_ontology:measurement(stat_su_t50, state_killing_legitimacy__deterrence_reading, suppression_requirement, 50, 0.85).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(state_killing_legitimacy__deterrence_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(state_killing_legitimacy__deterrence_reading, state_killing_legitimacy__retributive_reading).
narrative_ontology:affects_constraint(state_killing_legitimacy__deterrence_reading, state_killing_legitimacy__abolition_reading).

% DUAL FORMULATION NOTE:
% The state_killing_legitimacy kernel decomposes into three linked readings: deterrence (this story), retributive, and abolition. They share a referent, capital punishment as operated, but not an extractiveness value: the deterrence reading assesses it by utility, the retributive by desert, the abolition by dignity. The sibling stories are separate constraints, not perspectives on this one.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
