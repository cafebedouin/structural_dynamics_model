% ============================================================================
% CONSTRAINT STORY: state_killing_legitimacy__retributive_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_state_killing_legitimacy__retributive_reading, []).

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
 *   constraint_id: state_killing_legitimacy__retributive_reading
 *   human_readable: Capital Punishment as Proportional Desert (Retributive Reading of State-Killing Legitimacy)
 *   domain: legal/political/moral
 *
 * SUMMARY:
 *   Capital punishment for murder, read through the retributive
 *   justification: the offender forfeits the life-right by proportional
 *   desert, so the state's killing is legitimate (lex talionis). This
 *   constraint is ONE reading of the contested kernel
 *   state_killing_legitimacy; the deterrence and abolition readings are
 *   separate constraints linked by network edges, not folded into this one.
 *   The referent is the standing arrangement as it operates in the United
 *   States across five decades (post-Furman moratorium, reinstatement, the
 *   1990s execution peak, and the contemporary decline), assessed by the
 *   retributive reading's own lights: it treats desert as the ground of
 *   legitimacy and still registers the terminal, asymmetric cost the
 *   arrangement imposes. The claimed type is authored independently of the
 *   metrics; the engine computes each seat's type from the structural data.
 *
 * KEY AGENTS:
 *   - condemned_prisoners: primary bearer (powerless/trapped) â terminal cost, held by this reading to deserve it
 *   - indigent_and_racially_marginalized_defendants: secondary bearer (powerless/trapped) â unequal selection on top of the same exposure
 *   - execution_team_staff: bearer and instrument (moderate/constrained) â administers the killing, carries moral injury
 *   - homicide_victims_families: beneficiary (moderate/constrained) â receives the expressive confirmation, heterogeneously
 *   - vindicating_political_community: beneficiary (organized/mobile) â receives the public good of moral vindication at a distance from the cost
 *   - prosecutorial_judicial_apparatus: agenda setter (institutional/arbitrage) â decides who is charged and how desert is measured
 *   - condemned_families: excluded (powerless/trapped) â collateral bearers absent from the proportionality calculus
 *   - abolitionist_legal_movement: contestant and observer (organized/analytical) â organized resistance to the practice
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(state_killing_legitimacy__retributive_reading, 0.72).
domain_priors:suppression_score(state_killing_legitimacy__retributive_reading, 0.85).
domain_priors:theater_ratio(state_killing_legitimacy__retributive_reading, 0.48).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading, extractiveness, 0.72).
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading, suppression_requirement, 0.85).
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading, theater_ratio, 0.48).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading, accessibility_collapse, 0.7).
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(state_killing_legitimacy__retributive_reading, tangled_rope).
narrative_ontology:human_readable(state_killing_legitimacy__retributive_reading, "Capital Punishment as Proportional Desert (Retributive Reading of State-Killing Legitimacy)").
narrative_ontology:topic_domain(state_killing_legitimacy__retributive_reading, "legal/political/moral").

domain_priors:requires_active_enforcement(state_killing_legitimacy__retributive_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(state_killing_legitimacy__retributive_reading, '96d0e09a-780b-4192-8c69-69283865afd4').
narrative_ontology:cs_kernel_codification('96d0e09a-780b-4192-8c69-69283865afd4', fixed_text).
narrative_ontology:cs_authority_grounding('96d0e09a-780b-4192-8c69-69283865afd4', lineage).
narrative_ontology:cs_interpretation_layer_present('96d0e09a-780b-4192-8c69-69283865afd4').
narrative_ontology:cs_reading_relation('96d0e09a-780b-4192-8c69-69283865afd4', state_killing_legitimacy__abolition_reading, forecloses).
narrative_ontology:cs_reading_relation('96d0e09a-780b-4192-8c69-69283865afd4', state_killing_legitimacy__deterrence_reading, influences).
narrative_ontology:cs_axiom('96d0e09a-780b-4192-8c69-69283865afd4', foundational, proportional_desert_justifies_state_killing).
narrative_ontology:cs_axiom_status(proportional_desert_justifies_state_killing, holdable).
narrative_ontology:cs_axiom_grounding('96d0e09a-780b-4192-8c69-69283865afd4', proportional_desert_justifies_state_killing, deontological).
narrative_ontology:cs_axiom('96d0e09a-780b-4192-8c69-69283865afd4', secondary, wrongdoing_forfeits_life_right).
narrative_ontology:cs_axiom_status(wrongdoing_forfeits_life_right, holdable).
narrative_ontology:cs_axiom_grounding('96d0e09a-780b-4192-8c69-69283865afd4', wrongdoing_forfeits_life_right, deontological).
narrative_ontology:cs_reference_frame('96d0e09a-780b-4192-8c69-69283865afd4', proportional_desert_authority).
narrative_ontology:cs_drift_state('96d0e09a-780b-4192-8c69-69283865afd4', contemporary_proceduralized_execution, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('96d0e09a-780b-4192-8c69-69283865afd4', '').
narrative_ontology:cs_kernel_id(state_killing_legitimacy__retributive_reading, state_killing_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(state_killing_legitimacy__retributive_reading, vindicating_political_community).
narrative_ontology:constraint_beneficiary(state_killing_legitimacy__retributive_reading, homicide_victims_families).
narrative_ontology:constraint_victim(state_killing_legitimacy__retributive_reading, condemned_prisoners).
narrative_ontology:constraint_victim(state_killing_legitimacy__retributive_reading, indigent_and_racially_marginalized_defendants).
narrative_ontology:constraint_victim(state_killing_legitimacy__retributive_reading, execution_team_staff).
narrative_ontology:constraint_vindicates(state_killing_legitimacy__retributive_reading, proportional_desert_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Held on death row under sentence of death, in total custody. Under this reading their killing is held to be deserved because they took a life, so they bear the terminal cost as a matter of justified desert rather than of wronged innocence. The exits available to them are legal reversal, commutation, or time; each is decided by others and none is under their control.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading, condemned_prisoners, payer,
    powerless, immediate, trapped, national).

% Charged capitally with court-appointed lawyers, drawn disproportionately from poor communities and communities of color. Whether a defendant like them lives or dies depends heavily on the county of prosecution and the quality of appointed counsel, not only on the facts of the offense. They carry the same terminal exposure as other condemned people plus the burden of having been selected unequally.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading, indigent_and_racially_marginalized_defendants, payer,
    powerless, biographical, trapped, national).

% Wardens, medical personnel, chaplains, and officers who carry out or witness the killing inside the prison. They receive duty and secrecy rather than reward, and many report lasting psychological injury. Leaving is constrained by employment, professional obligation, and the expectation that they stay silent.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading, execution_team_staff, payer,
    moderate, biographical, constrained, regional).

% Have lost someone to murder. The practice offers them public confirmation that the wrong was grave and that the offender's life answers for it. Some find that confirmation meaningful, some are drawn into decades of proceedings they did not seek, and many oppose execution or feel nothing for it; their standing is invoked by others in the argument whether or not they agree.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading, homicide_victims_families, beneficiary,
    moderate, biographical, constrained, national).

% The public whose shared moral order is said to be repaired when murder receives a proportionate answer. It receives an expressive good at a distance from the cost: the wrong is publicly condemned without any member of the public bearing it. Members can move out of the practice's reach, though not out of the moral order it claims to maintain.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading, vindicating_political_community, beneficiary,
    organized, generational, mobile, national).

% Prosecutors, trial judges, and appellate courts decide who is charged capitally, who is sentenced, and how proportionally the system behaves. Their discretion is enormous and their institutional standing is tied to whether the practice can be defended as just. Individuals inside it can move between jurisdictions and between public and private work in ways the condemned cannot.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading, prosecutorial_judicial_apparatus, agenda_setter,
    institutional, generational, arbitrage, national).

% Parents, partners, and children of the condemned, who carry stigma, financial loss, and grief for a killing they know is scheduled. They have no formal part in the proportionality judgment that decides the sentence, and their burdens do not enter the legal calculus of desert.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading, condemned_families, excluded,
    powerless, biographical, trapped, national).

% Litigators, advocates, and human rights bodies who argue that the practice is unjust regardless of desert. They hold neither the expressive good nor the terminal cost; they are the organized resistance the arrangement meets, and their success or failure changes the practice's legitimacy.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading, abolitionist_legal_movement, observer,
    organized, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(state_killing_legitimacy__retributive_reading, diffuse).
narrative_ontology:fixing_cost_class(state_killing_legitimacy__retributive_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Adjudicates homicide: it decides who may respond to a killing, with what measure, and with what finality, replacing private vengeance with a public process that publishes a shared scale of proportional desert.
% TRANSFER_FUNCTION: Takes a life from the condemned and returns an expressive good to the political community and to some victims' families: public confirmation that the wrong was grave and proportionate. Material flows run alongside: capital litigation consumes public money, and the adjudicating apparatus gains authority by administering the scale.
% ABSENT_VOICES: The condemned's families, the communities defendants come from, and dissenting execution staff would object that desert is not measured reliably and that the costs fall on people with the least capacity to refuse. The condemned person speaks only in mitigation, and the murdered victim cannot speak at all.
% DISAPPEARANCE_RATIONALE: If execution vanished overnight, prosecutors would lose their most severe bargaining position, victims' families would lose one available expressive form (which not all would mourn), execution staff would be released from the killing, and the retributive scale would top out at life imprisonment. Adjudication of murder would continue, but the legal and moral accounting around it would reorganize quickly.
% FOUNDING_PROBLEM: Pre-modern responses to homicide were private and unbounded: feud and vengeance spirals, no common measure of proportion, and no authority to decide whether a killing was wrongful in the first place.
% FOUNDING_PROBLEM_CORROBORATION: Retributive philosophers and many courts attest that the need for a proportionate public answer is still live; abolitionist scholars and international human rights institutions attest that lawful homicide adjudication has solved it and that the sanction is now the problem rather than the answer. Prosecutors administer the practice and are not independent corroborators.
narrative_ontology:disappearance_verdict(state_killing_legitimacy__retributive_reading, world_rearranges).
narrative_ontology:founding_problem_status(state_killing_legitimacy__retributive_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(state_killing_legitimacy__retributive_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(state_killing_legitimacy__retributive_reading, 'none', 1).
narrative_ontology:epsilon_provenance(state_killing_legitimacy__retributive_reading, 0.72, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(state_killing_legitimacy__retributive_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(state_killing_legitimacy__retributive_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(state_killing_legitimacy__retributive_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Îµ is high (0.72) because the arrangement's cost is terminal and irreversible and falls asymmetrically on a powerless population; it is not near 1.0 because the reading locates a genuine proportional answer to a genuine wrong, and executions are now rare relative to death sentences. Suppression is 0.85: total custody leaves essentially no exit, and it is a raw structural property, unscaled by scope. Theater ratio is 0.48 and rises monotonically across the interval: death sentences and executions became rare while death-row warehousing, decades of ritualized litigation, and lethal-injection protocol maintenance persisted. Accessibility collapse is 0.70: for the condemned, alternatives collapse almost completely once the sentence is final, while the moral alternative (abolition) stays available to the polity. Resistance is 0.55: abolitionist litigation, dissenting jurists, international human rights institutions, and some victims' families actively contest the practice. Measurements share ONE time grid (0, 10, 20, 30, 40, 50) and every tracked metric is authored at every point. suppression_requirement tracks the active enforcement force, not the structural suppression borne by prisoners: it peaks (0.85) with the execution boom and falls (0.65) as executions thinned and protocols became hard to sustain, while the custody that gives base suppression its 0.85 never relaxed. The interval maps roughly onto 1972-2026.
 *
 * PERSPECTIVAL GAP:
 *   From the agenda-setter seat (prosecutors, judges) the arrangement looks like adjudication: desert is assessed case by case and the sentence is the output of a rule-bound process. From the condemned seat it looks like total power exercised once, on a schedule decided by others, with desert 'measured' at a distance. From the victims' families seat it looks like the only public answer to a wrong; from the excluded families seat it looks like private grief conscripted into someone else's account. The engine computes these divergences from power and exit, not from this prose.
 *
 * DIRECTIONALITY LOGIC:
 *   condemned_prisoners and indigent_and_racially_marginalized_defendants sit in the victim set: terminal cost, no exit, so d lands near the full-target end. homicide_victims_families and vindicating_political_community sit in the beneficiary set: they receive the expressive good at a distance from the cost, so d lands near the beneficiary end. execution_team_staff are in the victim set despite serving the arrangement: they bear moral and psychological cost with constrained exit, so d moves toward the target end. prosecutorial_judicial_apparatus is not a beneficiary in the base arrays: it administers the practice, its standing depends on its defensibility, and it holds mobility others lack. condemned_families are in neither array: their structural position is exclusion, so no declared relation feeds their d and their seat is read through power and exit (powerless, trapped).
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate is proportional desert; whether the administered practice still serves it is the open question. Classifying the arrangement as tangled_rope preserves BOTH facts that the simpler labels would erase: as rope, the genuine coordination function (public adjudication of homicide, a shared measure of proportion) that survives without executions; as snare, the terminal asymmetric cost and the discretionary selection that falls on the poor and racially marginalized. The rising theater series is the drift evidence: a performative share grows when a retributive institution is maintained by procedure rather than by execution. If desert cannot be reliably measured (omega desert_measurement_reliability), the same structure computes toward snare; if the coordination function is the only live part, toward piton. The classification does not decide between these; it keeps the evidence for both. The receipt surface (diffuse gain, prohibitive fix cost) records that no seat captures the gain and that removal is costly for any actor who could accomplish it, which is why inertia remains a live competitor to the justification.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_contest,
    'Which reading of state_killing_legitimacy does the standing arrangement instantiate: desert, deterrence, or dignity?',
    'Side-by-side classification of the sibling constraints (state_killing_legitimacy__deterrence_reading, state_killing_legitimacy__abolition_reading) against the same referent, plus the historical record of which justifications courts and legislatures actually acted on.',
    'The beneficiary/victim structure differs sharply by reading: under abolition the condemned enter the victim set with no desert-based beneficiary and Îµ rises; under deterrence the offender is instrumentalized for future crime reduction and the beneficiary is public safety. This story classifies only the retributive reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_contest, conceptual, 'The kernel is contested; this constraint instantiates the retributive reading only.').

omega_variable(
    desert_measurement_reliability,
    'Can proportional desert be measured consistently enough across defendants to determine who is executed?',
    'Comparative study of charging and sentencing among similarly situated homicide defendants, and audit of wrongful convictions on death row.',
    'If desert cannot be reliably measured, the reading''s justification does not attach to the administered practice: the terminal harm then falls without desert, and the structure computes toward snare rather than justified retribution.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(desert_measurement_reliability, empirical, 'Whether the desert scale is measurable in practice.').

omega_variable(
    administration_principle_separation,
    'Does the retributive justification attach to the principle of proportional desert or to the actual institution with its delays, racial concentration, and wrongful-conviction risk?',
    'Whether a narrowed, reliable execution regime is institutionally attainable, and whether the practice''s defenders accept its actual administration as the object of justification.',
    'If inseparable, the mismatch between desert and outcome converts a claimed justified retribution into a structure that takes without desert, shifting the type toward snare or piton.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(administration_principle_separation, conceptual, 'Whether principle and administration can be separated.').

omega_variable(
    beneficiary_identity,
    'Who actually receives the good executions produce: the moral order, victims'' families, or the political and carceral apparatus?',
    'Trace where legitimacy, budgets, political capital, and expressive satisfaction land across the named seats.',
    'If the apparatus is the true seat, the coordination story is partly cover for institutional self-maintenance, and the receipt surface changes from diffuse to a named capture.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(beneficiary_identity, empirical, 'Whether the expressive good is genuinely public or accrues to the administering institutions.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(state_killing_legitimacy__retributive_reading, 0, 50).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(skl_retributive_tr_t0, state_killing_legitimacy__retributive_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(skl_retributive_tr_t10, state_killing_legitimacy__retributive_reading, theater_ratio, 10, 0.26).
narrative_ontology:measurement(skl_retributive_tr_t20, state_killing_legitimacy__retributive_reading, theater_ratio, 20, 0.32).
narrative_ontology:measurement(skl_retributive_tr_t30, state_killing_legitimacy__retributive_reading, theater_ratio, 30, 0.4).
narrative_ontology:measurement(skl_retributive_tr_t40, state_killing_legitimacy__retributive_reading, theater_ratio, 40, 0.45).
narrative_ontology:measurement(skl_retributive_tr_t50, state_killing_legitimacy__retributive_reading, theater_ratio, 50, 0.48).

% Extraction over time
narrative_ontology:measurement(skl_retributive_be_t0, state_killing_legitimacy__retributive_reading, base_extractiveness, 0, 0.65).
narrative_ontology:measurement(skl_retributive_be_t10, state_killing_legitimacy__retributive_reading, base_extractiveness, 10, 0.69).
narrative_ontology:measurement(skl_retributive_be_t20, state_killing_legitimacy__retributive_reading, base_extractiveness, 20, 0.74).
narrative_ontology:measurement(skl_retributive_be_t30, state_killing_legitimacy__retributive_reading, base_extractiveness, 30, 0.77).
narrative_ontology:measurement(skl_retributive_be_t40, state_killing_legitimacy__retributive_reading, base_extractiveness, 40, 0.75).
narrative_ontology:measurement(skl_retributive_be_t50, state_killing_legitimacy__retributive_reading, base_extractiveness, 50, 0.72).

% Suppression requirement over time
narrative_ontology:measurement(skl_retributive_su_t0, state_killing_legitimacy__retributive_reading, suppression_requirement, 0, 0.6).
narrative_ontology:measurement(skl_retributive_su_t10, state_killing_legitimacy__retributive_reading, suppression_requirement, 10, 0.72).
narrative_ontology:measurement(skl_retributive_su_t20, state_killing_legitimacy__retributive_reading, suppression_requirement, 20, 0.85).
narrative_ontology:measurement(skl_retributive_su_t30, state_killing_legitimacy__retributive_reading, suppression_requirement, 30, 0.82).
narrative_ontology:measurement(skl_retributive_su_t40, state_killing_legitimacy__retributive_reading, suppression_requirement, 40, 0.72).
narrative_ontology:measurement(skl_retributive_su_t50, state_killing_legitimacy__retributive_reading, suppression_requirement, 50, 0.65).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(state_killing_legitimacy__retributive_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(state_killing_legitimacy__retributive_reading, state_killing_legitimacy__deterrence_reading).
narrative_ontology:affects_constraint(state_killing_legitimacy__retributive_reading, state_killing_legitimacy__abolition_reading).

% DUAL FORMULATION NOTE:
% The kernel state_killing_legitimacy decomposes into three readings authored as separate constraints. This retributive reading has high Îµ because the terminal cost is real and asymmetric even though the reading holds it just; the abolition reading shares the referent and authors its own Îµ with no desert-based beneficiary; the deterrence reading authors its own Îµ depending on whether the killing is claimed to prevent future killings. The readings are linked, not averaged: each carries its own Îµ over the same standing arrangement.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
