% ============================================================================
% CONSTRAINT STORY: state_execution_authority__deterrence_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_state_execution_authority__deterrence_reading, []).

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
 *   constraint_id: state_execution_authority__deterrence_reading
 *   human_readable: State Execution Authority as Marginal Deterrence
 *   domain: criminal_justice/constitutional_law/political_philosophy
 *
 * SUMMARY:
 *   State execution authority is the kernel; this file instantiates its
 *   deterrence reading: the state may execute a convicted murderer because
 *   the credible prospect of execution raises the cost of murder and so
 *   prevents killings that would otherwise happen. The reading's structure
 *   follows: future potential victims are the parties the sanction exists to
 *   protect, the executed offender is an instrumental cost rather than the
 *   point of the exercise, and the justification is hostage to an empirical
 *   premise, namely that execution prevents more murders than the strongest
 *   available substitute, life without parole. That premise gives the reading
 *   a moderate epsilon rather than a negligible one: the severity imposed is
 *   extreme and concentrated while the preventive yield is unestablished, so
 *   part of the cost may buy nothing. Wrongful execution enters the reading's
 *   own accounting as an aggregate loss to be minimized, not as a categorical
 *   wrong. The referent throughout is the standing capital-punishment
 *   arrangement as this reading sees it, not the arrangement the reading
 *   would prefer.
 *
 * KEY AGENTS:
 *   - condemned_capital_defendants: primary target (powerless/trapped) - bears the sanction's full coercive cost
 *   - wrongly_convicted_defendants: target (powerless/trapped) - bears the error cost the reading's calculus must minimize
 *   - future_potential_murder_victims: primary beneficiary (powerless/constrained) - intended recipients of the preventive benefit, unable to speak for themselves
 *   - general_public: diffuse beneficiary and cost-bearer (organized/mobile)
 *   - homicide_victims_families: expressive beneficiary and cost-bearer (moderate/constrained)
 *   - victims_families_opposing_execution: excluded voice (moderate/constrained) - same nominal category, opposite position
 *   - capital_prosecutors: agenda setter (powerful/mobile) - administer the sanction and collect from it
 *   - constitutional_courts: agenda setter and analytical seat (institutional/analytical)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(state_execution_authority__deterrence_reading, 0.52).
domain_priors:suppression_score(state_execution_authority__deterrence_reading, 0.85).
domain_priors:theater_ratio(state_execution_authority__deterrence_reading, 0.48).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(state_execution_authority__deterrence_reading, extractiveness, 0.52).
narrative_ontology:constraint_metric(state_execution_authority__deterrence_reading, suppression_requirement, 0.85).
narrative_ontology:constraint_metric(state_execution_authority__deterrence_reading, theater_ratio, 0.48).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(state_execution_authority__deterrence_reading, accessibility_collapse, 0.4).
narrative_ontology:constraint_metric(state_execution_authority__deterrence_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(state_execution_authority__deterrence_reading, tangled_rope).
narrative_ontology:human_readable(state_execution_authority__deterrence_reading, "State Execution Authority as Marginal Deterrence").
narrative_ontology:topic_domain(state_execution_authority__deterrence_reading, "criminal_justice/constitutional_law/political_philosophy").

domain_priors:requires_active_enforcement(state_execution_authority__deterrence_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(state_execution_authority__deterrence_reading, 'e8969bf9-43f1-47e6-bc53-22dd723e430a').
narrative_ontology:cs_kernel_codification('e8969bf9-43f1-47e6-bc53-22dd723e430a', formalized).
narrative_ontology:cs_authority_grounding('e8969bf9-43f1-47e6-bc53-22dd723e430a', lineage).
narrative_ontology:cs_interpretation_layer_present('e8969bf9-43f1-47e6-bc53-22dd723e430a').
narrative_ontology:cs_reading_relation('e8969bf9-43f1-47e6-bc53-22dd723e430a', state_execution_authority__retributive_reading, coexists_with).
narrative_ontology:cs_reading_relation('e8969bf9-43f1-47e6-bc53-22dd723e430a', state_execution_authority__abolition_reading, influences).
narrative_ontology:cs_axiom('e8969bf9-43f1-47e6-bc53-22dd723e430a', foundational, marginal_deterrence_justifies_capital_sanction).
narrative_ontology:cs_axiom_status(marginal_deterrence_justifies_capital_sanction, holdable).
narrative_ontology:cs_axiom_grounding('e8969bf9-43f1-47e6-bc53-22dd723e430a', marginal_deterrence_justifies_capital_sanction, empirically_contingent).
narrative_ontology:cs_axiom('e8969bf9-43f1-47e6-bc53-22dd723e430a', foundational, executed_offender_is_instrumental_cost).
narrative_ontology:cs_axiom_status(executed_offender_is_instrumental_cost, holdable).
narrative_ontology:cs_axiom_grounding('e8969bf9-43f1-47e6-bc53-22dd723e430a', executed_offender_is_instrumental_cost, instrumental).
narrative_ontology:cs_axiom('e8969bf9-43f1-47e6-bc53-22dd723e430a', secondary, deterrence_is_required_for_constitutional_validity).
narrative_ontology:cs_axiom_status(deterrence_is_required_for_constitutional_validity, overridden).
narrative_ontology:cs_axiom_grounding('e8969bf9-43f1-47e6-bc53-22dd723e430a', deterrence_is_required_for_constitutional_validity, conventional).
narrative_ontology:cs_reference_frame('e8969bf9-43f1-47e6-bc53-22dd723e430a', deterrence_calibrated_authority).
narrative_ontology:cs_drift_state('e8969bf9-43f1-47e6-bc53-22dd723e430a', contemporary_evidence_era, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('e8969bf9-43f1-47e6-bc53-22dd723e430a', '').
narrative_ontology:cs_kernel_id(state_execution_authority__deterrence_reading, state_execution_authority).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(state_execution_authority__deterrence_reading, future_potential_murder_victims).
narrative_ontology:constraint_beneficiary(state_execution_authority__deterrence_reading, general_public).
narrative_ontology:constraint_victim(state_execution_authority__deterrence_reading, condemned_capital_defendants).
narrative_ontology:constraint_victim(state_execution_authority__deterrence_reading, wrongly_convicted_defendants).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(state_execution_authority__deterrence_reading, homicide_victims_families).
narrative_ontology:constraint_victim(state_execution_authority__deterrence_reading, general_public).
narrative_ontology:constraint_victim(state_execution_authority__deterrence_reading, homicide_victims_families).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Persons under sentence of death. They lose their liberty and ultimately their life, spend years in high-security custody often in solitary confinement, and their only exits are clemency or appellate relief, both discretionary and rarely granted. They set none of the terms of the sanction and are the ones on whom any public-safety benefit is purchased.
narrative_ontology:constraint_stakeholder(state_execution_authority__deterrence_reading, condemned_capital_defendants, payer,
    powerless, biographical, trapped, national).

% Persons convicted of capital crimes they did not commit. They carry the same custody and execution risk, plus the burden of proving innocence from inside a system that finalizes cases faster than it reviews them. Their situation is the error cost the deterrence calculus must weigh; exit depends on post-conviction review that is slow, resource-limited, and often barred by procedural default.
narrative_ontology:constraint_stakeholder(state_execution_authority__deterrence_reading, wrongly_convicted_defendants, payer,
    powerless, biographical, trapped, national).

% Everyone who might be killed and does not know it. They receive whatever preventive benefit the sanction actually produces, a public good they cannot buy, monitor, or organize for, and they cannot testify about whether it worked. Their benefit is asserted on their behalf by prosecutors and legislators.
narrative_ontology:constraint_stakeholder(state_execution_authority__deterrence_reading, future_potential_murder_victims, beneficiary,
    powerless, biographical, constrained, national).

% The diffuse population that supports, tolerates, or opposes the death penalty and funds it through taxes. It receives whatever safety and expressive satisfaction the institution delivers and bears its fiscal and legitimacy costs. Individuals can move between retentionist and abolitionist jurisdictions, so the constraint's grip varies with residence.
narrative_ontology:constraint_stakeholder(state_execution_authority__deterrence_reading, general_public, beneficiary,
    organized, biographical, mobile, national).
narrative_ontology:stakeholder_secondary_role(state_execution_authority__deterrence_reading, general_public, payer).

% Relatives of murdered people. Victim-impact testimony, execution witness status, and political rhetoric position them as the parties for whom the penalty exists. They collect acknowledgment and expressive closure from the process and carry years of proceedings and public exposure. That closure is expressive rather than preventive, so the deterrence reading has to absorb it as an unsought benefit.
narrative_ontology:constraint_stakeholder(state_execution_authority__deterrence_reading, homicide_victims_families, beneficiary,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(state_execution_authority__deterrence_reading, homicide_victims_families, payer).

% Relatives of murdered people who oppose the death penalty, often through organized groups. They occupy the same nominal category as the previous seat but a different position: retentionist policy processes rarely invite them, their testimony is treated as exceptional, and an institution claiming to act in victims' names marginalizes those who reject it.
narrative_ontology:constraint_stakeholder(state_execution_authority__deterrence_reading, victims_families_opposing_execution, excluded,
    moderate, biographical, constrained, national).

% Elected or appointed district attorneys and their staff who decide whether to seek death, argue the public-safety justification in court, and defend sentences on appeal. They administer the sanction, gain reputational and political capital from it, and can substitute life without parole at will. Their mobility between jurisdictions and offices is high.
narrative_ontology:constraint_stakeholder(state_execution_authority__deterrence_reading, capital_prosecutors, agenda_setter,
    powerful, biographical, mobile, regional).

% Appellate and supreme courts that decide whether the sanction's procedures satisfy constitutional limits. They set the framework's boundaries, review individual sentences, and absorb the legitimacy cost of the institution's errors. They are not exposed to its coercive force; their relationship to it is interpretive.
narrative_ontology:constraint_stakeholder(state_execution_authority__deterrence_reading, constitutional_courts, agenda_setter,
    institutional, generational, analytical, national).

narrative_ontology:fixing_cost_class(state_execution_authority__deterrence_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: A community needs a centralized, rule-bound sanction against murder: one authority that investigates, adjudicates, and punishes without private retaliation, holds the most dangerous offenders, and announces a price for the crime. Execution authority is the severest tier of that sanction.
% TRANSFER_FUNCTION: Moves the life of the condemned, and the fiscal, emotional, and legitimacy costs of the machinery, out of the condemned and the public purse in exchange for a claimed reduction in homicides accruing diffusely to potential victims; secondarily moves expressive acknowledgment and political capital to victims' families and to the officials who administer it.
% ABSENT_VOICES: The dead cannot testify: neither the executed nor the murder victims behind any deterrent effect are in the conversation, and murders that did not happen have no one to speak for them. Death-row prisoners are heard only through counsel, exonerated former prisoners are heard mostly in abolitionist forums, and victims' families who reject the death penalty are structurally marginalized by an institution that claims to act in their name.
% DISAPPEARANCE_RATIONALE: If execution authority vanished overnight, retentionist jurisdictions would resentence to life without parole, prosecutorial charging incentives and political rhetoric would reorganize, victims' expectations and court dockets would shift, and abolitionist and retentionist coalitions would realign. Whether homicide rates would change is exactly what the parties contest; the arrangements plainly depend on the constraint.
% FOUNDING_PROBLEM: How a sovereign could punish murder credibly and without blood feud: a centralized, rule-bound penalty severe enough to deter private killing and hold dangerous offenders, while sparing the community retaliation and error.
% FOUNDING_PROBLEM_CORROBORATION: The state and retentionist prosecutors attest the problem is live and the death penalty necessary. Criminologists and the National Research Council's 2012 review attest the deterrent claim is unestablished and that life without parole may suffice. Abolitionist scholars attest the problem is served by other means. Exonerated former death-row prisoners attest the machinery produces error. No party outside the benefiting institutions defends the deterrence claim as established.
narrative_ontology:disappearance_verdict(state_execution_authority__deterrence_reading, world_rearranges).
narrative_ontology:founding_problem_status(state_execution_authority__deterrence_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(state_execution_authority__deterrence_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(state_execution_authority__deterrence_reading, 'none', 1).
narrative_ontology:epsilon_provenance(state_execution_authority__deterrence_reading, 0.52, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(state_execution_authority__deterrence_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(state_execution_authority__deterrence_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(state_execution_authority__deterrence_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored independently of the claimed type. Extractiveness 0.52: moderate, because the extraction is severe and concentrated on few people, but the reading's own test (marginal prevention over life without parole) could justify part of it and the evidence neither establishes nor refutes that part. Suppression 0.85: high and unscaled by directionality or context; the condemned are confined, often in solitary, and clemency is a discretionary, rarely granted exit. Accessibility collapse 0.40: for the state the substitute sanction is available and many jurisdictions have taken it; for the individual under sentence alternatives have collapsed almost entirely. Resistance 0.55: abolition litigation, clemency campaigns, and exonerations press against the machinery while popular and prosecutorial support sustains it. Theater 0.48: expressive and ritual activity - witnesses, victim-impact rhetoric, political staging - is close to half the institution's output, though real incapacitation remains. Claimed type is tangled_rope: a genuine public-safety coordination function and asymmetric extraction run through the same structure and both require active enforcement. The three tracked series share one grid (years from the 1972 Furman suspension at t=0 to t=50) so no metric is sampled at a time point another does not occupy; suppression requirement is tracked because the enforcement machinery hardened through the 1980s and 1990s and then decayed, which is a capacity story, not a flat one.
 *
 * PERSPECTIVAL GAP:
 *   From the condemned seat the constraint computes near the full-target end: an irreversible transfer of life under near-total confinement. From the potential-victim seat it computes near the full-beneficiary end: a non-excludable safety benefit received without effort or consent. Prosecutors and courts sit between: they administer the machinery, collect legitimacy and career goods, and are exposed only to reputational cost when it fails. The engine computes these seat classifications from the declared structure; the reading's own claim, that the extraction purchases coordination, is exactly what the divergence between seats measures.
 *
 * DIRECTIONALITY LOGIC:
 *   Declared beneficiaries are future_potential_murder_victims and general_public: both receive the preventive good if it exists, neither can be charged for it, and neither controls the constraint, so both derive toward the beneficiary end. Declared victims are condemned_capital_defendants and wrongly_convicted_defendants: both are held with effectively no exit and bear the sanction's full coercive weight, so both derive toward the full-target end, with the wrongly convicted strictly worse off than the condemned because their crime is not established. Prosecutors and courts are declared neither as beneficiaries nor as victims: they administer the arrangement, their exposure is occupational rather than coercive, and their directionality is left to the engine's canonical fallback. No overrides are authored, because the derivation from the declared arrays already separates the seats that matter and the remaining ambiguity is the political-capture question, which is carried as an omega rather than fixed by hand.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification problem is distinguishing a coordination mechanism whose extraction is the price of coordination from an extraction mechanism wearing a deterrence story. The deterrence reading states the test itself: if life without parole prevents the same murders, the marginal cost is pure extraction and the constraint resolves toward snare; if execution adds prevention, part of the cost is coordination. Keeping the claimed type (tangled_rope) independent of the metrics lets the engine report which reading the structural data supports instead of my adjudicating it in advance. No mandatrophy resolution is declared: the R5 genealogy fields carry that now, and the founding problem here is contested, not dead.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_position,
    'This story is the deterrence reading of the state_execution_authority kernel; where does the contest among the deterrence, retributive, and abolition readings sit structurally, and what changes if a sibling is instantiated instead?',
    'Compare this file against state_execution_authority__retributive_reading and state_execution_authority__abolition_reading on beneficiary set, victim set, epsilon, and the axioms each declares foundational.',
    'The beneficiary set is the hinge: deterrence puts future potential victims there and treats the condemned as instrumental cost; retribution centers the condemned as a deserving subject; abolition denies the state''s claim altogether. Only the deterrence reading can resolve toward snare if its marginal-prevention premise fails, because only it stakes its legitimacy on an empirical result.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_position, conceptual, 'Committer-frame provenance: one reading of the state_execution_authority kernel.').

omega_variable(
    marginal_deterrence_versus_lwop,
    'Does execution deter murder more than life without parole, or the next most severe available sanction?',
    'Panel-grade synthesis of abolition/retention state comparisons, moratoria and commutation natural experiments, and controlled tests of the brutalization hypothesis (homicides following executions). The National Research Council''s 2012 conclusion that the research is inadequate to establish any effect is the current best estimate.',
    'If the marginal effect is zero, this reading''s foundational axiom is refuted and the asymmetric extraction is no longer purchased by coordination, so the constraint computes toward snare. If positive, the tangled-rope claim is supported and epsilon falls.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(marginal_deterrence_versus_lwop, empirical, 'Whether execution adds preventive effect beyond the substitute sanction.').

omega_variable(
    wrongful_execution_error_rate,
    'What share of capital convictions are wrong, and how heavy is that loss in the reading''s own utilitarian balance?',
    'Exoneration and innocence-review data, sentencing-reliability audits, and DNA-based estimates of wrongful conviction in capital cases.',
    'This reading counts wrongful execution as an aggregate cost rather than a categorical wrong; a high error rate can erase the net preventive benefit even where deterrence exists, pushing epsilon upward and the type toward snare.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(wrongful_execution_error_rate, empirical, 'Error rate of capital conviction weighed in the deterrence calculus.').

omega_variable(
    institutional_capture_of_capital_authority,
    'Is the persistence of execution authority explained by its public-safety function or by the political and career benefits accruing to the actors who administer it?',
    'County-level charging and sentencing disparity analysis, prosecutor election-cycle data, and comparison of execution rates against public support across retention states.',
    'If administration benefits dominate, the effective beneficiary set shifts from potential victims to institutional actors and the constraint resolves toward snare; if not, the coordination reading holds.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(institutional_capture_of_capital_authority, empirical, 'Whether the institution persists for safety or for its administrators.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(state_execution_authority__deterrence_reading, 0, 50).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(stat_tr_t0, state_execution_authority__deterrence_reading, theater_ratio, 0, 0.28).
narrative_ontology:measurement(stat_tr_t10, state_execution_authority__deterrence_reading, theater_ratio, 10, 0.33).
narrative_ontology:measurement(stat_tr_t20, state_execution_authority__deterrence_reading, theater_ratio, 20, 0.38).
narrative_ontology:measurement(stat_tr_t30, state_execution_authority__deterrence_reading, theater_ratio, 30, 0.42).
narrative_ontology:measurement(stat_tr_t40, state_execution_authority__deterrence_reading, theater_ratio, 40, 0.46).
narrative_ontology:measurement(stat_tr_t50, state_execution_authority__deterrence_reading, theater_ratio, 50, 0.48).

% Extraction over time
narrative_ontology:measurement(stat_be_t0, state_execution_authority__deterrence_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(stat_be_t10, state_execution_authority__deterrence_reading, base_extractiveness, 10, 0.42).
narrative_ontology:measurement(stat_be_t20, state_execution_authority__deterrence_reading, base_extractiveness, 20, 0.5).
narrative_ontology:measurement(stat_be_t30, state_execution_authority__deterrence_reading, base_extractiveness, 30, 0.55).
narrative_ontology:measurement(stat_be_t40, state_execution_authority__deterrence_reading, base_extractiveness, 40, 0.55).
narrative_ontology:measurement(stat_be_t50, state_execution_authority__deterrence_reading, base_extractiveness, 50, 0.52).

% Suppression requirement over time
narrative_ontology:measurement(stat_su_t0, state_execution_authority__deterrence_reading, suppression_requirement, 0, 0.62).
narrative_ontology:measurement(stat_su_t10, state_execution_authority__deterrence_reading, suppression_requirement, 10, 0.72).
narrative_ontology:measurement(stat_su_t20, state_execution_authority__deterrence_reading, suppression_requirement, 20, 0.82).
narrative_ontology:measurement(stat_su_t30, state_execution_authority__deterrence_reading, suppression_requirement, 30, 0.88).
narrative_ontology:measurement(stat_su_t40, state_execution_authority__deterrence_reading, suppression_requirement, 40, 0.87).
narrative_ontology:measurement(stat_su_t50, state_execution_authority__deterrence_reading, suppression_requirement, 50, 0.85).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(state_execution_authority__deterrence_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(state_execution_authority__deterrence_reading, state_execution_authority__retributive_reading).
narrative_ontology:affects_constraint(state_execution_authority__deterrence_reading, state_execution_authority__abolition_reading).

% DUAL FORMULATION NOTE:
% State execution authority is one kernel with three declared readings (deterrence, retributive, abolition). They share a referent, the standing capital-punishment arrangement, and differ in the values each reading assigns: different epsilon, different beneficiary sets, different foundational axioms. Each is a separate story by epsilon-invariance; this file is the deterrence reading and links to its siblings rather than averaging over them.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
