% ============================================================================
% CONSTRAINT STORY: state_killing_legitimacy__abolition_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-30
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_state_killing_legitimacy__abolition_reading, []).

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
 *   constraint_id: state_killing_legitimacy__abolition_reading
 *   human_readable: Categorical Dignity Prohibition on State Killing (Abolition Reading)
 *   domain: criminal_justice/political_philosophy/legal_theory
 *
 * SUMMARY:
 *   This story instantiates the abolition reading of the
 *   state_killing_legitimacy kernel: state killing categorically violates
 *   human dignity regardless of desert or utility. The constraint authored
 *   here is the categorical prohibition as it operates through constitutional
 *   courts, treaty bodies and statutory abolition. Its declared beneficiary
 *   is the condemned person as rights-bearer; the party it governs and costs
 *   is the state killing power itself; the human rights tribunal administers
 *   it; execution personnel, homicide survivors and retentionist majorities
 *   bear adjacent costs. Per epsilon-invariance (DP-001) this is ONE reading:
 *   the retributive and deterrence readings are separate constraints linked
 *   in the network, not alternative measurements folded into this epsilon.
 *   The claim (tangled_rope) and the metrics are authored independently of
 *   each other.
 *
 * KEY AGENTS:
 *   - human_rights_tribunal: Agenda setter (institutional/arbitrage) - interprets the dignity prohibition and administers it without coercive power of its own
 *   - condemned_persons: Primary beneficiary (powerless/trapped) - protected by the prohibition but not freed by it
 *   - state_killing_power: Primary constrained party (institutional/constrained) - bears the prohibition's denial of the ultimate sanction
 *   - execution_personnel: Cost-bearer (moderate/constrained) - moral injury under retention, loss of function under abolition
 *   - homicide_survivors: Excluded cost-bearers (moderate/constrained) - retributive claims structurally denied, heterogeneously welcomed
 *   - retentionist_majorities: Overridden constituency (organized/constrained) - bear the override of their preference by courts and treaties
 *   - comparative_penal_scholar: Analytical observer (analytical/analytical) - studies substitution and convergence without authority
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(state_killing_legitimacy__abolition_reading, 0.78).
domain_priors:suppression_score(state_killing_legitimacy__abolition_reading, 0.52).
domain_priors:theater_ratio(state_killing_legitimacy__abolition_reading, 0.28).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(state_killing_legitimacy__abolition_reading, extractiveness, 0.78).
narrative_ontology:constraint_metric(state_killing_legitimacy__abolition_reading, suppression_requirement, 0.52).
narrative_ontology:constraint_metric(state_killing_legitimacy__abolition_reading, theater_ratio, 0.28).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(state_killing_legitimacy__abolition_reading, accessibility_collapse, 0.42).
narrative_ontology:constraint_metric(state_killing_legitimacy__abolition_reading, resistance, 0.61).

% --- Constraint claim ---
narrative_ontology:constraint_claim(state_killing_legitimacy__abolition_reading, tangled_rope).
narrative_ontology:human_readable(state_killing_legitimacy__abolition_reading, "Categorical Dignity Prohibition on State Killing (Abolition Reading)").
narrative_ontology:topic_domain(state_killing_legitimacy__abolition_reading, "criminal_justice/political_philosophy/legal_theory").

domain_priors:requires_active_enforcement(state_killing_legitimacy__abolition_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(state_killing_legitimacy__abolition_reading, 'b78a9e9c-4877-41bf-aea7-f627d08d2e01').
narrative_ontology:cs_kernel_codification('b78a9e9c-4877-41bf-aea7-f627d08d2e01', fixed_text).
narrative_ontology:cs_authority_grounding('b78a9e9c-4877-41bf-aea7-f627d08d2e01', lineage).
narrative_ontology:cs_interpretation_layer_present('b78a9e9c-4877-41bf-aea7-f627d08d2e01').
narrative_ontology:cs_reading_relation('b78a9e9c-4877-41bf-aea7-f627d08d2e01', state_killing_legitimacy__retributive_reading, coexists_with).
narrative_ontology:cs_reading_relation('b78a9e9c-4877-41bf-aea7-f627d08d2e01', state_killing_legitimacy__deterrence_reading, influences).
narrative_ontology:cs_axiom('b78a9e9c-4877-41bf-aea7-f627d08d2e01', foundational, dignity_non_forfeitable_by_desert).
narrative_ontology:cs_axiom_status(dignity_non_forfeitable_by_desert, holdable).
narrative_ontology:cs_axiom_grounding('b78a9e9c-4877-41bf-aea7-f627d08d2e01', dignity_non_forfeitable_by_desert, deontological).
narrative_ontology:cs_axiom('b78a9e9c-4877-41bf-aea7-f627d08d2e01', foundational, no_consequentialist_justification_for_state_killing).
narrative_ontology:cs_axiom_status(no_consequentialist_justification_for_state_killing, holdable).
narrative_ontology:cs_axiom_grounding('b78a9e9c-4877-41bf-aea7-f627d08d2e01', no_consequentialist_justification_for_state_killing, deontological).
narrative_ontology:cs_reference_frame('b78a9e9c-4877-41bf-aea7-f627d08d2e01', universal_dignity_prohibition).
narrative_ontology:cs_drift_state('b78a9e9c-4877-41bf-aea7-f627d08d2e01', contemporary_execution_practice, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('b78a9e9c-4877-41bf-aea7-f627d08d2e01', '').
narrative_ontology:cs_kernel_id(state_killing_legitimacy__abolition_reading, state_killing_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(state_killing_legitimacy__abolition_reading, condemned_persons).
narrative_ontology:constraint_victim(state_killing_legitimacy__abolition_reading, state_killing_power).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(state_killing_legitimacy__abolition_reading, execution_personnel).
narrative_ontology:constraint_victim(state_killing_legitimacy__abolition_reading, retentionist_majorities).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hears individual petitions and reviews death sentences against the dignity standard; issues general comments and interpretive rulings that national courts cite. It administers the norm but commands no police or prison: its authority depends on states' compliance, and it can shift interpretive strategy without controlling outcomes.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__abolition_reading, human_rights_tribunal, agenda_setter,
    institutional, generational, arbitrage, global).

% Live under sentence of death, often after long confinement and with inadequate counsel at trial. The prohibition is their shield against execution, but it does not release them: commutation typically leaves life imprisonment, conditions vary by jurisdiction, and the protection is uneven across borders. They have almost no power to set the terms of the debate that decides whether they live.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__abolition_reading, condemned_persons, beneficiary,
    powerless, biographical, trapped, national).

% The penal sovereignty that claims the ultimate sanction: prosecutors, attorneys general, governors, prison systems. The prohibition denies it the instrument, forces it into substitute sanctions, and turns each execution it carries out into a legitimacy loss before courts, treaty bodies and markets. It can shift to life imprisonment and other controls, so the prohibition limits it without stopping it, and it sometimes evades the norm by other means: deaths in custody, lethal neglect, police killing, and war.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__abolition_reading, state_killing_power, payer,
    institutional, generational, constrained, national).

% Wardens, medical staff, chaplains and guards who staff the execution. Professional ethics increasingly bar medical participation; under retention they carry moral injury and public scrutiny; under abolition their function disappears and their employment and identities with it. They are close to the machinery and far from the decision.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__abolition_reading, execution_personnel, payer,
    moderate, biographical, constrained, local).

% Family members of murder victims, whose grief the retentionist case invokes and the abolitionist case often claims to speak for. Their retributive claim is structurally denied by the prohibition, though many of them welcome it and some report that executions prolong their ordeal. They rarely set the terms of the legal debate, and their heterogeneity is flattened by both sides.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__abolition_reading, homicide_survivors, excluded,
    moderate, biographical, constrained, national).

% Popular majorities that, in many democracies, favor the death penalty for aggravated murder. They vote, organize, and sometimes win referenda to restore or expand executions; where courts or treaties have abolished, their preference is overridden. They are not powerless, but they are kept out of the interpretive process that governs the prohibition, and that exclusion feeds backlash.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__abolition_reading, retentionist_majorities, payer,
    organized, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(state_killing_legitimacy__abolition_reading, retentionist_majorities, excluded).

% Studies whether abolition lowers homicide, whether life imprisonment without parole absorbs the punitive demand, and whether abolitionist and retentionist systems converge in severity. Has access to data and cases across jurisdictions but no authority to decide any of it.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__abolition_reading, comparative_penal_scholar, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(state_killing_legitimacy__abolition_reading, diffuse).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Establishes a common limit on the most irreversible power a state holds over a person, so that legal orders can coordinate on a single standard of human inviolability instead of each calibrating who may be killed. It spares the judicial system from certifying deathworthiness irreversibly, and it gives states a shared exit from escalation of the ultimate sanction. It does not coordinate punishment itself: substitute sanctions remain.
% TRANSFER_FUNCTION: Moves protection to condemned persons and moves the cost of the ultimate sanction onto the state killing power, whose instrument is denied, and onto survivors and retentionist majorities, whose claimed remedy and preference are overridden. It also transfers interpretive authority to human rights tribunals and shifts the burden of punishment onto life imprisonment.
% ABSENT_VOICES: The homicide survivors who seek retribution are the most cited absent interest: overridden by the prohibition while the abolitionist case often claims to speak for them. Retentionist majorities in constitutionalized abolition orders are structurally overridden by courts and treaties. Condemned persons themselves are represented by counsel and tribunals but almost never seated as interpreters of the dignity standard. Execution personnel and the dead victims have no voice in the dignity conversation at all.
% DISAPPEARANCE_RATIONALE: If the prohibition vanished overnight, retentionist states would resume or expand executions, death rows would empty by execution rather than commutation, human rights tribunals would lose their most universal norm, and the coalitions built around abolition would reorganize. The world would rearrange: it is not a natural fact that states refrain from killing, as the retentionist record shows.
% FOUNDING_PROBLEM: Judicial killing was arbitrary, irreversible, and disproportionately applied: it could not be undone when the wrong person was convicted, and it was used against the poor, the racially subordinated, and the politically threatening. The abolition norm was built to make the ultimate penalty answerable to a universal standard and to remove an irreversible act from fallible institutions.
% FOUNDING_PROBLEM_CORROBORATION: Innocence research and exoneration reviews corroborate from outside the beneficiary set that the irreversibility problem is live wherever executions occur. Retentionist governments and some victims' organizations attest a different founding problem: protecting the public and doing justice for murder. The human rights tribunals that administer the prohibition attest it from inside the interpretive structure, which is why their testimony alone would be insufficient.
narrative_ontology:disappearance_verdict(state_killing_legitimacy__abolition_reading, world_rearranges).
narrative_ontology:founding_problem_status(state_killing_legitimacy__abolition_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(state_killing_legitimacy__abolition_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(state_killing_legitimacy__abolition_reading, 'none', 1).
narrative_ontology:epsilon_provenance(state_killing_legitimacy__abolition_reading, 0.78, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(state_killing_legitimacy__abolition_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(state_killing_legitimacy__abolition_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(state_killing_legitimacy__abolition_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is high (0.78) because the prohibition is categorical: it denies the state an instrument it claims, denies survivors a remedy many claim, and requires a substitute (life imprisonment) that does not restore what was taken. Suppression is moderate (0.52) because compliance is enforced by courts and treaties against a resistant political field, while the killing power keeps substitutes and evasion routes (deaths in custody, lethal neglect, war). Theater is 0.28: a real share of abolitionist activity is declaratory (moratoria announced and lifted, rights rhetoric that never reaches retentionist executions), but the core function is not merely performative. Accessibility collapse is 0.42 because alternatives to abolition (moratorium, retention, life-without-parole substitution) remain live. Resistance is 0.61 because majorities and governments push back. The measurement series is an interpretive reconstruction on a single shared grid (0, 6, 12, 18, 24, 30); every metric is authored at every point; no basis is declared because the points are authored judgments, not observed measurements.
 *
 * PERSPECTIVAL GAP:
 *   Seat divergence runs along the power axis, not the moral one. From the tribunal's seat the constraint is a universal coordination of legal orders, and it collects authority from the norm's reach. From the condemned person's seat it is a shield that leaves them caged: protection without liberty. From the killing power's seat it is an external denial of a sovereign prerogative, felt as loss though it retains substitute sanctions. From the survivors' seat it is a second injury or a mercy, depending on who is asked. Retentionist majorities experience it as a judicial override. The engine computes each seat's classification from the authored structural data; this narrative does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   condemned_persons are declared beneficiaries: the prohibition subsidizes them (d near the beneficiary end), though powerlessness and trapped exit keep the subsidy from translating into freedom. state_killing_power is declared victim and payer: the prohibition extracts from it (d near the target end), damped by its constrained rather than trapped exit, since it can shift to life imprisonment. The human rights tribunal benefits from the norm's universality but administers it, so it is seated as agenda_setter, not as a pure beneficiary. Survivors and retentionist majorities sit nearer the target end; the comparative scholar is analytical. No directionality overrides are authored: the derivation differentiates the two institutional seats through the beneficiary/victim declarations, while a power-atom override would set both to the same value.
 *
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    epsilon_referent_decomposition,
    'Is epsilon for this reading the prohibition''s demandingness on the parties it governs, or the severity of the contested practice as experienced by condemned persons, which would invert the beneficiary/victim polarity?',
    'Apply the epsilon-invariance test: if the two observables yield clearly different epsilon values, they are two constraints. Author the practice-severity observable as its own story in the same family and link it via affects_constraints rather than averaging the two into one value.',
    'Under the practice-severity framing the story would read as one-sided taking from condemned persons with the carceral state on the receiving end; under the authored framing it is a shared prohibition whose governed party is the killing power. Seat classifications, directionality and any piton refinement differ between the two.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(epsilon_referent_decomposition, conceptual, 'Framing under-determination of epsilon''s referent for the abolition reading.').

omega_variable(
    lwop_substitution,
    'Does abolition remove the punishment''s harshness or relocate it into life imprisonment without parole and death by incarceration?',
    'Comparative data on sentence length, time served, and mortality in custody in abolitionist versus retentionist jurisdictions, plus prisoner and survivor testimony.',
    'If the cost is merely relocated, the authored theater ratio understates declaratory abolition and the coordination function is partly symbolic; the constraint would drift toward a mostly performative state. If it is genuinely removed, the prohibition''s protective function is stronger than authored.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(lwop_substitution, empirical, 'Whether abolition substitutes or eliminates the punitive cost.').

omega_variable(
    deterrence_evidence,
    'Does capital punishment produce a marginal deterrent effect large enough to bear on the utility half of the kernel?',
    'Natural experiments from moratoria, abolition and reinstatement, panel studies, and discontinuities, ideally preregistered.',
    'Established marginal deterrence would strengthen the deterrence reading''s position and weaken the abolition reading''s secondary empirical claims; it would not overturn the abolition axiom, which is deontological and holds that no consequence can authorize the killing.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(deterrence_evidence, empirical, 'The contested marginal-deterrence question shared with the sibling reading.').

omega_variable(
    abolition_brittleness,
    'Is de facto abolition cheap to reverse, through a governor lifting a moratorium, an election, or a court reversal, or prohibitive to reverse because it is entrenched in constitutional and treaty law?',
    'Review historical reversals and resumptions, state-level reinstatement attempts, and the political cost of resumption against the retained benefit. The fixing_cost field is omitted rather than guessed because this is unresolved.',
    'Cheap reversal would support a reading in which the prohibition is mostly maintained theater with an atrophied function; prohibitive reversal would support active maintenance by beneficiaries. The answer changes whether the authored theater ratio is too low or too high.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(abolition_brittleness, empirical, 'Reversibility of abolition, which decides whether the constraint is actively maintained or inertially kept.').

omega_variable(
    tribunal_authority_capture,
    'Does the human rights tribunal''s accrued interpretive authority turn the prohibition''s coordination gains into institutional capture?',
    'Audit whether the tribunal''s jurisdiction and prestige grow independently of the protection it delivers, comparing rulings that defer to the killing power with rulings that protect condemned persons.',
    'If capture dominates, the receipt of gains would move from diffuse to the tribunal seat and the arrangement would read as partly one-sided rather than as coordination. If not, the tribunal remains a beneficiary of authority without being the capturer.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(tribunal_authority_capture, conceptual, 'Whether human rights authority captures the prohibition''s gains.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(state_killing_legitimacy__abolition_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(stat_tr_t0, state_killing_legitimacy__abolition_reading, theater_ratio, 0, 0.12).
narrative_ontology:measurement(stat_tr_t6, state_killing_legitimacy__abolition_reading, theater_ratio, 6, 0.15).
narrative_ontology:measurement(stat_tr_t12, state_killing_legitimacy__abolition_reading, theater_ratio, 12, 0.18).
narrative_ontology:measurement(stat_tr_t18, state_killing_legitimacy__abolition_reading, theater_ratio, 18, 0.22).
narrative_ontology:measurement(stat_tr_t24, state_killing_legitimacy__abolition_reading, theater_ratio, 24, 0.25).
narrative_ontology:measurement(stat_tr_t30, state_killing_legitimacy__abolition_reading, theater_ratio, 30, 0.28).

% Extraction over time
narrative_ontology:measurement(stat_be_t0, state_killing_legitimacy__abolition_reading, base_extractiveness, 0, 0.54).
narrative_ontology:measurement(stat_be_t6, state_killing_legitimacy__abolition_reading, base_extractiveness, 6, 0.59).
narrative_ontology:measurement(stat_be_t12, state_killing_legitimacy__abolition_reading, base_extractiveness, 12, 0.64).
narrative_ontology:measurement(stat_be_t18, state_killing_legitimacy__abolition_reading, base_extractiveness, 18, 0.69).
narrative_ontology:measurement(stat_be_t24, state_killing_legitimacy__abolition_reading, base_extractiveness, 24, 0.74).
narrative_ontology:measurement(stat_be_t30, state_killing_legitimacy__abolition_reading, base_extractiveness, 30, 0.78).

% Suppression requirement over time
narrative_ontology:measurement(stat_su_t0, state_killing_legitimacy__abolition_reading, suppression_requirement, 0, 0.34).
narrative_ontology:measurement(stat_su_t6, state_killing_legitimacy__abolition_reading, suppression_requirement, 6, 0.38).
narrative_ontology:measurement(stat_su_t12, state_killing_legitimacy__abolition_reading, suppression_requirement, 12, 0.42).
narrative_ontology:measurement(stat_su_t18, state_killing_legitimacy__abolition_reading, suppression_requirement, 18, 0.46).
narrative_ontology:measurement(stat_su_t24, state_killing_legitimacy__abolition_reading, suppression_requirement, 24, 0.49).
narrative_ontology:measurement(stat_su_t30, state_killing_legitimacy__abolition_reading, suppression_requirement, 30, 0.52).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(state_killing_legitimacy__abolition_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(state_killing_legitimacy__abolition_reading, state_killing_legitimacy__retributive_reading).
narrative_ontology:affects_constraint(state_killing_legitimacy__abolition_reading, state_killing_legitimacy__deterrence_reading).

% DUAL FORMULATION NOTE:
% The state_killing_legitimacy kernel decomposes into three linked readings (abolition, retributive, deterrence), each a separate constraint with its own epsilon over the same standing arrangement. They form a constraint family, not measurement variants of one constraint: the colloquial label 'capital punishment' conflates them, and epsilon-invariance requires the decomposition.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
