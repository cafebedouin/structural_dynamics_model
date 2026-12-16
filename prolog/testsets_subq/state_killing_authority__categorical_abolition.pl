% ============================================================================
% CONSTRAINT STORY: state_killing_authority__categorical_abolition
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_state_killing_authority__categorical_abolition, []).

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
 *   constraint_id: state_killing_authority__categorical_abolition
 *   human_readable: State Killing Authority under Categorical Abolition (Inalienable Life)
 *   domain: criminal_justice/political_philosophy/constitutional_law
 *
 * SUMMARY:
 *   A state's authority to kill as punishment is the standing arrangement
 *   this constraint describes. Under the categorical abolition reading, life
 *   is inalienable: the condemned person does not forfeit rights-holder
 *   status, and a state that executes enters the set of possible rights
 *   violators. The arrangement operates through capital charging decisions,
 *   decades of death-row confinement, appellate review, and clemency gates,
 *   and the killing itself is carried out by employed personnel. The metrics
 *   describe that operation as observed: severe extraction on the condemned,
 *   high suppression through confinement and procedural dependency, moderate
 *   theatricality as the retributive and deterrent justifications are
 *   performed while executions become rarer, and real but bounded resistance.
 *   The claim (tangled_rope: a genuine coordination core around punishment of
 *   homicide plus asymmetric extraction) and the metrics are authored
 *   independently; the engine computes the seat types from the structural
 *   data.
 *
 * KEY AGENTS:
 *   - condemned_persons: primary target (powerless/trapped) - bears the killing and the confinement
 *   - prosecuting_authorities: agenda setter and beneficiary (powerful/mobile) - decides who is charged capitally, gains political capital
 *   - victim_family_members_seeking_execution: beneficiary (moderate/constrained) - receives retributive closure
 *   - victim_family_members_opposing_execution: excluded (moderate/constrained) - would object but is subordinated by prosecutors
 *   - execution_team_staff: payer (moderate/constrained) - carries out the killing, bears moral injury
 *   - condemned_family_members: payer (powerless/constrained) - collateral cost
 *   - clemency_authorities: agenda setter (institutional/arbitrage) - last discretionary gate
 *   - reviewing_courts: analytical observer (institutional/analytical) - reviews without being subject
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(state_killing_authority__categorical_abolition, 0.88).
domain_priors:suppression_score(state_killing_authority__categorical_abolition, 0.85).
domain_priors:theater_ratio(state_killing_authority__categorical_abolition, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(state_killing_authority__categorical_abolition, extractiveness, 0.88).
narrative_ontology:constraint_metric(state_killing_authority__categorical_abolition, suppression_requirement, 0.85).
narrative_ontology:constraint_metric(state_killing_authority__categorical_abolition, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(state_killing_authority__categorical_abolition, accessibility_collapse, 0.65).
narrative_ontology:constraint_metric(state_killing_authority__categorical_abolition, resistance, 0.58).

% --- Constraint claim ---
narrative_ontology:constraint_claim(state_killing_authority__categorical_abolition, tangled_rope).
narrative_ontology:human_readable(state_killing_authority__categorical_abolition, "State Killing Authority under Categorical Abolition (Inalienable Life)").
narrative_ontology:topic_domain(state_killing_authority__categorical_abolition, "criminal_justice/political_philosophy/constitutional_law").

domain_priors:requires_active_enforcement(state_killing_authority__categorical_abolition).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(state_killing_authority__categorical_abolition, 'd6f20b04-241a-40af-a019-5cff4ea7bdd1').
narrative_ontology:cs_kernel_codification('d6f20b04-241a-40af-a019-5cff4ea7bdd1', formalized).
narrative_ontology:cs_authority_grounding('d6f20b04-241a-40af-a019-5cff4ea7bdd1', lineage).
narrative_ontology:cs_interpretation_layer_present('d6f20b04-241a-40af-a019-5cff4ea7bdd1').
narrative_ontology:cs_reading_relation('d6f20b04-241a-40af-a019-5cff4ea7bdd1', state_killing_authority__retributive_desert, coexists_with).
narrative_ontology:cs_reading_relation('d6f20b04-241a-40af-a019-5cff4ea7bdd1', state_killing_authority__deterrence_instrument, coexists_with).
narrative_ontology:cs_axiom('d6f20b04-241a-40af-a019-5cff4ea7bdd1', foundational, inalienable_right_to_life).
narrative_ontology:cs_axiom_status(inalienable_right_to_life, holdable).
narrative_ontology:cs_axiom_grounding('d6f20b04-241a-40af-a019-5cff4ea7bdd1', inalienable_right_to_life, deontological).
narrative_ontology:cs_axiom('d6f20b04-241a-40af-a019-5cff4ea7bdd1', foundational, execution_categorically_impermissible).
narrative_ontology:cs_axiom_status(execution_categorically_impermissible, holdable).
narrative_ontology:cs_axiom_grounding('d6f20b04-241a-40af-a019-5cff4ea7bdd1', execution_categorically_impermissible, deontological).
narrative_ontology:cs_reference_frame('d6f20b04-241a-40af-a019-5cff4ea7bdd1', inalienable_life_framework).
narrative_ontology:cs_drift_state('d6f20b04-241a-40af-a019-5cff4ea7bdd1', contemporary_retentionist_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('d6f20b04-241a-40af-a019-5cff4ea7bdd1', '').
narrative_ontology:cs_kernel_id(state_killing_authority__categorical_abolition, state_killing_authority).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(state_killing_authority__categorical_abolition, prosecuting_authorities).
narrative_ontology:constraint_beneficiary(state_killing_authority__categorical_abolition, victim_family_members_seeking_execution).
narrative_ontology:constraint_victim(state_killing_authority__categorical_abolition, condemned_persons).
narrative_ontology:constraint_victim(state_killing_authority__categorical_abolition, condemned_family_members).
narrative_ontology:constraint_victim(state_killing_authority__categorical_abolition, execution_team_staff).
narrative_ontology:constraint_vindicates(state_killing_authority__categorical_abolition, capital_sovereignty_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Held on death row, often for decades, while the state litigates whether to kill them. The state controls their confinement, medical care, and ultimately their life. Every route out (clemency, appellate relief, commutation) is held by another actor's discretion, and the appeals process that is their only channel is also what prolongs their uncertainty. They are represented in proceedings that decide their fate but are not principals to them.
narrative_ontology:constraint_stakeholder(state_killing_authority__categorical_abolition, condemned_persons, payer,
    powerless, immediate, trapped, national).

% Bear years of anticipation, the cost and logistics of visits and legal support, and eventually the execution of a relative. They have no standing to stop it, little access to the decision-makers, and no way to detach from the process while they remain attached to the condemned person.
narrative_ontology:constraint_stakeholder(state_killing_authority__categorical_abolition, condemned_family_members, payer,
    powerless, biographical, constrained, national).

% Corrections officers, wardens, and medical personnel who carry out or facilitate executions. They are employed by the state that orders the killing, face professional and financial consequences for refusal, and carry documented psychological injury from participation. Their consent is structured by employment rather than freely given.
narrative_ontology:constraint_stakeholder(state_killing_authority__categorical_abolition, execution_team_staff, payer,
    moderate, biographical, constrained, regional).

% Elected or appointed prosecutors who decide whether to seek death, shape the jury pool, and speak for the victims in charging decisions. They hold the discretion that determines who enters death row, and a capital charge yields political credibility and public attention. They can decline a capital case at will, so who dies is substantially a product of their choices.
narrative_ontology:constraint_stakeholder(state_killing_authority__categorical_abolition, prosecuting_authorities, agenda_setter,
    powerful, biographical, mobile, regional).
narrative_ontology:stakeholder_secondary_role(state_killing_authority__categorical_abolition, prosecuting_authorities, beneficiary).

% Family members of homicide victims who want the execution to proceed, often understanding it as retribution or closure. They receive symbolic resolution from the state's killing, but they do not control it: prosecutors decide whether to pursue death, courts decide whether it stands, and the process can take decades. Their benefit is real but entirely dependent on others' discretion.
narrative_ontology:constraint_stakeholder(state_killing_authority__categorical_abolition, victim_family_members_seeking_execution, beneficiary,
    moderate, biographical, constrained, national).

% Family members of homicide victims who oppose the execution, often on the ground that more killing does not answer theirs. Prosecutors typically claim to speak for the family as a unit and may pursue death over their objection; their voice is structurally subordinated in the capital process. They would testify against execution if given standing, but the decision belongs to the state.
narrative_ontology:constraint_stakeholder(state_killing_authority__categorical_abolition, victim_family_members_opposing_execution, excluded,
    moderate, biographical, constrained, national).

% Governors and pardon boards who can commute a death sentence. They are the last discretionary gate, deciding without fixed standards and under political pressure; their power is real but rarely exercised, and its exercise varies enormously across jurisdictions.
narrative_ontology:constraint_stakeholder(state_killing_authority__categorical_abolition, clemency_authorities, agenda_setter,
    institutional, generational, arbitrage, national).

% Appellate and constitutional courts that review capital convictions and the constitutionality of the punishment itself. They have narrowed the death penalty's application (offender categories, mandatory statutes, sentencing procedures) without abolishing it. They see the structure of the arrangement from the record but are not subject to it; their interpretive choices determine how much of the machinery survives.
narrative_ontology:constraint_stakeholder(state_killing_authority__categorical_abolition, reviewing_courts, observer,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(state_killing_authority__categorical_abolition, prosecuting_authorities).
narrative_ontology:fixing_cost_class(state_killing_authority__categorical_abolition, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a single public process for responding to homicide: it fixes who may punish, by what procedure, and how severely; it incapacitates the most dangerous offenders; and it offers victims' families a recognized resolution instead of private vengeance.
% TRANSFER_FUNCTION: Moves the condemned person's life and remaining years from them to the state, together with the public resources consumed by decades of litigation and confinement; symbolic closure and political credibility flow to prosecutors and to the family members who seek execution, while labor and moral cost are borne by execution staff.
% ABSENT_VOICES: The condemned speak only through counsel and are not parties to the decisions that determine their killing; execution staff bear their costs under employment discipline and rarely testify publicly; and family members of victims who oppose execution are present in the process but structurally excluded, since prosecutors claim to speak for the family as a unit. All three would contest the arrangement's claim to deliver justice or closure.
% DISAPPEARANCE_RATIONALE: If the killing authority vanished overnight, death rows would convert to life sentences, execution teams and capital habeas apparatus would be disbanded, prosecutors would lose a charging option and a source of political credibility, and families seeking retribution would have to find other forms of resolution. The punishment of homicide would continue under life imprisonment; the specific arrangement would visibly rearrange.
% FOUNDING_PROBLEM: The state claimed a monopoly on the response to homicide: replace private vengeance and lynching with a lawful, public, proportionate process that punishes murder, protects the public, and gives victims' families a recognized resolution.
% FOUNDING_PROBLEM_CORROBORATION: The state and capital prosecutors attest that the problem is live, citing deterrence, retribution, and closure. Corroboration outside the benefiting parties is mixed at best: criminological research finds no reliable deterrent effect, victims' families are split (the families who oppose execution and the abolitionist legal movement attest that the capital-specific problem is already solved by life imprisonment), and reviewing courts have narrowed the practice without affirming its necessity. No one outside the benefiting parties attests that execution is required to solve the founding problem.
narrative_ontology:disappearance_verdict(state_killing_authority__categorical_abolition, world_rearranges).
narrative_ontology:founding_problem_status(state_killing_authority__categorical_abolition, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(state_killing_authority__categorical_abolition, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(state_killing_authority__categorical_abolition, 'none', 1).
narrative_ontology:epsilon_provenance(state_killing_authority__categorical_abolition, 0.88, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(state_killing_authority__categorical_abolition_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(state_killing_authority__categorical_abolition, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(state_killing_authority__categorical_abolition_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is high (0.88) because the arrangement's terminal act is the taking of life and its process consumes decades of the condemned person's remaining years; suppression (0.85) is high because every exit route is held by another actor's discretion and confinement is total. Theater (0.40) is moderate: retributive and deterrent justifications are performed in sentencing and political discourse while executions are rare relative to the machinery's cost, and most of the death-row population is never killed. Resistance (0.58) is real but bounded: appeals, abolitionist litigation, family opposition, and staff dissent. The temporal series runs on one shared grid (0, 10, 20, 30, 40, 50) so every tracked metric is authored at every examined point: extractiveness rises as the post-moratorium machinery is rebuilt and death-row durations lengthen; the theater ratio rises as executions become rarer relative to the apparatus; enforcement capacity climbs to a peak and then declines unevenly as jurisdictions abolish. Final values equal the base properties.
 *
 * PERSPECTIVAL GAP:
 *   From the prosecuting authority's seat the arrangement is coordination: a lawful process that answers homicide with a proportionate response and delivers closure. From the condemned person's seat it is extraction with no exit, where the process itself is part of the punishment. The family that seeks execution experiences a service; the family that opposes it experiences exclusion from a process that claims to speak for them. Execution staff experience the same arrangement as a paid obligation carrying moral injury. The engine computes these per-seat divergences from power, exit options, and declared roles; the prose does not classify them.
 *
 * DIRECTIONALITY LOGIC:
 *   condemned_persons are declared victims and are trapped, so their directionality sits near the full-target end. condemned_family_members and execution_team_staff are victims with constrained exit, so theirs is high but below the condemned's. prosecuting_authorities and victim_family_members_seeking_execution are declared beneficiaries: the prosecutors' mobile exit pulls their directionality toward the beneficiary end, while the family's constrained exit leaves theirs nearer the middle. No overrides are needed - the structural declarations already distinguish the seats.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem (a lawful response to homicide, public protection, family resolution) is not dead, but the capital-specific necessity claim is contested: life imprisonment achieves incapacitation, and closure is not uniquely delivered by execution. Claiming tangled_rope rather than snare keeps the genuine coordination component visible; claiming it rather than rope keeps the asymmetric extraction visible (death, decades of confinement, discretion over who dies). If the structural data dominate toward extraction, the engine's computed type will approach snare, and that divergence from the authored claim is the measurement the corpus exists to take.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    reading_disagreement_locus,
    'This constraint is the categorical_abolition reading of the state_killing_authority kernel. Where exactly does it structurally diverge from the sibling readings?',
    'Hold the standing arrangement fixed and compare foundational axioms across readings: abolition asserts inalienable life, retributive asserts forfeiture on murder, deterrence asserts contingent justification by prevention. The locus is the condemned person''s rights-holder status, from which the state''s status (potential violator versus authorized punisher) and the victims'' families'' standing follow.',
    'If inalienability holds, execution is a rights violation and the state joins the violator set; if forfeiture holds, the same act is the fulfillment of proportional desert. The computed classification of this constraint (extraction versus coordination) flips with that premise.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(reading_disagreement_locus, conceptual, 'Kernel committer: categorical_abolition reading of state_killing_authority; disagreement located at the condemned person''s rights-holder status.').

omega_variable(
    sibling_structural_delta,
    'What would the sibling readings change structurally if substituted for this one?',
    'Re-author the beneficiary and victim declarations under each reading: under retributive_desert the condemned person is a legitimate payer who forfeited standing, the prosecutor is a legitimate coordinator, and the execution-seeking family is a full beneficiary; under deterrence_instrument the condemned person''s status is contingent on empirical prevention estimates.',
    'Under retributive_desert the same arrangement would compute nearer a coordination structure with a narrow extractive band; under deterrence_instrument the extraction verdict would hinge on contested deterrence evidence. Under abolition the extraction is intrinsic and the coordination story is judged insufficient.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(sibling_structural_delta, conceptual, 'Structural delta if a sibling reading of the kernel were substituted for this one.').

omega_variable(
    victim_family_representation,
    'Who legitimately speaks for homicide victims'' families in capital proceedings, given that they are split?',
    'Compare prosecutor-attributed family testimony with survey evidence of family preferences and with the statements of families who oppose execution; measure how often prosecutors pursue death over a family''s objection.',
    'If prosecutors systematically pursue death over family objection, the closure coordination claim is partly a cover story and the extraction reading strengthens; if execution-seeking families are the dominant constituency, the coordination component is more real.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(victim_family_representation, empirical, 'The victims''-family seat is split; who counts as its voice is unresolved.').

omega_variable(
    state_killing_scope_boundary,
    'Does the inalienability premise extend to all state killing (war, policing, deadly force, negligent state action) or only to capital punishment?',
    'Examine whether the reading''s premise is applied consistently across state killing domains in constitutional doctrine and in abolitionist argument, or is confined to the carceral case.',
    'If confined to capital punishment, the constraint is narrower and the extraction measured here is bounded; if universal, every lethal state action is a rights violation and the constraint family extends to policing and war.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(state_killing_scope_boundary, conceptual, 'The scope of the inalienability premise across state killing domains.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(state_killing_authority__categorical_abolition, 0, 50).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(stat_tr_t0, state_killing_authority__categorical_abolition, theater_ratio, 0, 0.15).
narrative_ontology:measurement(stat_tr_t10, state_killing_authority__categorical_abolition, theater_ratio, 10, 0.22).
narrative_ontology:measurement(stat_tr_t20, state_killing_authority__categorical_abolition, theater_ratio, 20, 0.3).
narrative_ontology:measurement(stat_tr_t30, state_killing_authority__categorical_abolition, theater_ratio, 30, 0.36).
narrative_ontology:measurement(stat_tr_t40, state_killing_authority__categorical_abolition, theater_ratio, 40, 0.4).
narrative_ontology:measurement(stat_tr_t50, state_killing_authority__categorical_abolition, theater_ratio, 50, 0.4).

% Extraction over time
narrative_ontology:measurement(stat_be_t0, state_killing_authority__categorical_abolition, base_extractiveness, 0, 0.65).
narrative_ontology:measurement(stat_be_t10, state_killing_authority__categorical_abolition, base_extractiveness, 10, 0.75).
narrative_ontology:measurement(stat_be_t20, state_killing_authority__categorical_abolition, base_extractiveness, 20, 0.84).
narrative_ontology:measurement(stat_be_t30, state_killing_authority__categorical_abolition, base_extractiveness, 30, 0.87).
narrative_ontology:measurement(stat_be_t40, state_killing_authority__categorical_abolition, base_extractiveness, 40, 0.88).
narrative_ontology:measurement(stat_be_t50, state_killing_authority__categorical_abolition, base_extractiveness, 50, 0.88).

% Suppression requirement over time
narrative_ontology:measurement(stat_su_t0, state_killing_authority__categorical_abolition, suppression_requirement, 0, 0.55).
narrative_ontology:measurement(stat_su_t10, state_killing_authority__categorical_abolition, suppression_requirement, 10, 0.72).
narrative_ontology:measurement(stat_su_t20, state_killing_authority__categorical_abolition, suppression_requirement, 20, 0.86).
narrative_ontology:measurement(stat_su_t30, state_killing_authority__categorical_abolition, suppression_requirement, 30, 0.9).
narrative_ontology:measurement(stat_su_t40, state_killing_authority__categorical_abolition, suppression_requirement, 40, 0.87).
narrative_ontology:measurement(stat_su_t50, state_killing_authority__categorical_abolition, suppression_requirement, 50, 0.85).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(state_killing_authority__categorical_abolition, enforcement_mechanism).
narrative_ontology:affects_constraint(state_killing_authority__categorical_abolition, state_killing_authority__retributive_desert).
narrative_ontology:affects_constraint(state_killing_authority__categorical_abolition, state_killing_authority__deterrence_instrument).

% DUAL FORMULATION NOTE:
% state_killing_authority decomposes into three readings of one kernel, each a separate constraint with its own extraction value and beneficiary/victim structure: categorical_abolition (this story), retributive_desert, and deterrence_instrument. They share the referent (the standing killing authority) but not the reading; extractiveness differs across them because each reading assesses the same arrangement by different lights. The readings are linked for contamination propagation, not merged.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
