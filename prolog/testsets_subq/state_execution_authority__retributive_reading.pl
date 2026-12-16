% ============================================================================
% CONSTRAINT STORY: state_execution_authority__retributive_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-15
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_state_execution_authority__retributive_reading, []).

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
 *   constraint_id: state_execution_authority__retributive_reading
 *   human_readable: Retributive State Execution Authority
 *   domain: criminal_justice/political_philosophy/constitutional_law
 *
 * SUMMARY:
 *   This is the retributive reading of state execution authority: the claim
 *   that execution restores moral balance by imposing proportionate
 *   punishment for heinous crimes. The arrangement it describes is not mere
 *   ritual. It adjudicates desert for the gravest wrongs, expresses the
 *   community's condemnation in a public and non-arbitrary form, and offers
 *   survivors a socially recognized answer to their loss. It is also a total
 *   institution for those it condemns: years or decades of isolated
 *   confinement ending in a scheduled death, with stigma and debt spread to
 *   the condemned's family and irreversible loss for those condemned wrongly.
 *   The reading itself holds the offender's cost to be legitimate and the
 *   wrongful execution to be tragic error. The metrics below are authored
 *   independently of that holding, so the engine can measure what the
 *   practice structurally is rather than what the reading says it is.
 *
 * KEY AGENTS:
 *   - - state_execution_authority: agenda setter and institutional beneficiary (institutional/constrained) - administers and defends the practice, accrues legitimacy
 *   - - victims_families: primary beneficiary, secondary payer (moderate/constrained) - receives recognition, bears the process
 *   - - condemned_offenders: primary target (powerless/trapped) - bears the terminal cost
 *   - - condemned_families: collateral payer (powerless/constrained) - stigma and anticipated loss
 *   - - wrongfully_condemned_defendants: payer (powerless/trapped) - irreversible error cost
 *   - - capital_prosecutors: agenda setter (organized/mobile) - case selection and political standing
 *   - - victims_families_opposing_execution: excluded (moderate/constrained) - rejects the closure frame
 *   - - international_human_rights_bodies: analytical observer (institutional/analytical)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(state_execution_authority__retributive_reading, 0.85).
domain_priors:suppression_score(state_execution_authority__retributive_reading, 0.82).
domain_priors:theater_ratio(state_execution_authority__retributive_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(state_execution_authority__retributive_reading, extractiveness, 0.85).
narrative_ontology:constraint_metric(state_execution_authority__retributive_reading, suppression_requirement, 0.82).
narrative_ontology:constraint_metric(state_execution_authority__retributive_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(state_execution_authority__retributive_reading, accessibility_collapse, 0.4).
narrative_ontology:constraint_metric(state_execution_authority__retributive_reading, resistance, 0.7).

% --- Constraint claim ---
narrative_ontology:constraint_claim(state_execution_authority__retributive_reading, tangled_rope).
narrative_ontology:human_readable(state_execution_authority__retributive_reading, "Retributive State Execution Authority").
narrative_ontology:topic_domain(state_execution_authority__retributive_reading, "criminal_justice/political_philosophy/constitutional_law").

domain_priors:requires_active_enforcement(state_execution_authority__retributive_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(state_execution_authority__retributive_reading, 'ee006532-7f51-4814-8d7d-0bdff66369ea').
narrative_ontology:cs_kernel_codification('ee006532-7f51-4814-8d7d-0bdff66369ea', formalized).
narrative_ontology:cs_authority_grounding('ee006532-7f51-4814-8d7d-0bdff66369ea', lineage).
narrative_ontology:cs_interpretation_layer_present('ee006532-7f51-4814-8d7d-0bdff66369ea').
narrative_ontology:cs_reading_relation('ee006532-7f51-4814-8d7d-0bdff66369ea', state_execution_authority__deterrence_reading, coexists_with).
narrative_ontology:cs_reading_relation('ee006532-7f51-4814-8d7d-0bdff66369ea', state_execution_authority__abolition_reading, coexists_with).
narrative_ontology:cs_axiom('ee006532-7f51-4814-8d7d-0bdff66369ea', foundational, proportional_desert_requires_death).
narrative_ontology:cs_axiom_status(proportional_desert_requires_death, holdable).
narrative_ontology:cs_axiom_grounding('ee006532-7f51-4814-8d7d-0bdff66369ea', proportional_desert_requires_death, deontological).
narrative_ontology:cs_axiom('ee006532-7f51-4814-8d7d-0bdff66369ea', secondary, irreversibility_is_exceptional_not_structural).
narrative_ontology:cs_axiom_status(irreversibility_is_exceptional_not_structural, holdable).
narrative_ontology:cs_axiom_grounding('ee006532-7f51-4814-8d7d-0bdff66369ea', irreversibility_is_exceptional_not_structural, empirically_contingent).
narrative_ontology:cs_reference_frame('ee006532-7f51-4814-8d7d-0bdff66369ea', classical_retributive_justice).
narrative_ontology:cs_drift_state('ee006532-7f51-4814-8d7d-0bdff66369ea', contemporary_abolitionist_moment, gap(authority_erosion, substantial, false)).
narrative_ontology:cs_created_at('ee006532-7f51-4814-8d7d-0bdff66369ea', '').
narrative_ontology:cs_kernel_id(state_execution_authority__retributive_reading, state_execution_authority).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(state_execution_authority__retributive_reading, victims_families).
narrative_ontology:constraint_victim(state_execution_authority__retributive_reading, condemned_offenders).
narrative_ontology:constraint_victim(state_execution_authority__retributive_reading, condemned_families).
narrative_ontology:constraint_victim(state_execution_authority__retributive_reading, wrongfully_condemned_defendants).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(state_execution_authority__retributive_reading, state_execution_authority).
narrative_ontology:constraint_victim(state_execution_authority__retributive_reading, victims_families).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers capital prosecution, death row, clemency review, and the execution itself, and defends the practice in court. It converts public condemnation into institutional legitimacy and political authority, while carrying the litigation and credibility costs when an execution goes wrong. It can impose a moratorium by discretion, but constitutional structure, prosecutorial independence, and electoral pressure keep that choice constrained.
narrative_ontology:constraint_stakeholder(state_execution_authority__retributive_reading, state_execution_authority, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(state_execution_authority__retributive_reading, state_execution_authority, beneficiary).

% Recognized as the object of restoration: they speak at trial and at execution, receive victim services, and are told the punishment answers their loss. Some experience the socially promised closure; many are held for decades in a process conducted in their name and are expected to want the killing. They do not set the sentence, and their views are split.
narrative_ontology:constraint_stakeholder(state_execution_authority__retributive_reading, victims_families, beneficiary,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(state_execution_authority__retributive_reading, victims_families, payer).

% Held on death row for years or decades under isolation and scheduled dates. They bear the terminal cost of the practice: in this reading that cost is held to be deserved, and structurally they have no exit short of clemency or death.
narrative_ontology:constraint_stakeholder(state_execution_authority__retributive_reading, condemned_offenders, payer,
    powerless, biographical, trapped, national).

% Bear stigma, debt, visitation burden, and the anticipated loss of a relative. They are accused of nothing, but they absorb the institution's costs; their exit is limited to cutting ties with the condemned.
narrative_ontology:constraint_stakeholder(state_execution_authority__retributive_reading, condemned_families, payer,
    powerless, biographical, constrained, national).

% People convicted despite innocence, including long-serving exonerees and those executed before exoneration. Their claims are procedurally filtered and often barred, and the cost they bear cannot be returned. The framework treats their fate as tragic error rather than a reason to abandon the practice.
narrative_ontology:constraint_stakeholder(state_execution_authority__retributive_reading, wrongfully_condemned_defendants, payer,
    powerless, biographical, trapped, national).

% Elected or appointed officials who choose the cases in which to seek death. They gain political standing from the choice and can usually avoid it at low cost; wide local variation in seeking rates is the visible sign of that discretion.
narrative_ontology:constraint_stakeholder(state_execution_authority__retributive_reading, capital_prosecutors, agenda_setter,
    organized, biographical, mobile, regional).

% Survivors who reject the state's killing in their family member's name. They are heard in public debate but typically not seated in the official victims' advocacy that testifies for retention, and the closure framework assigns them a motive they do not hold.
narrative_ontology:constraint_stakeholder(state_execution_authority__retributive_reading, victims_families_opposing_execution, excluded,
    moderate, biographical, constrained, national).

% Monitor and adjudicate the practice against human-rights norms, issuing findings and condemnations. They neither run the system nor bear its direct cost, but their judgments shape the legitimacy of the executing state outside its borders.
narrative_ontology:constraint_stakeholder(state_execution_authority__retributive_reading, international_human_rights_bodies, observer,
    institutional, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(state_execution_authority__retributive_reading, state_execution_authority).
narrative_ontology:fixing_cost_class(state_execution_authority__retributive_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Adjudicates desert for the gravest wrongs: it fixes a public, non-arbitrary scale of proportionate response, expresses the community's condemnation, and gives a recognized terminus to the offender's standing and to survivors' claims.
% TRANSFER_FUNCTION: Moves the condemned person's remaining life and years of confinement from them; moves symbolic recognition and procedural participation to victims' families; moves legitimating authority to the state and to prosecutors; moves stigma, debt, and grief to the condemned's family.
% ABSENT_VOICES: The executed speak only through counsel at the point of decision; the murdered cannot speak; survivors who oppose execution are filtered through the closure frame; people with innocence claims that are procedurally barred are absent from the courtroom. They are dead, silenced, or not seated.
% DISAPPEARANCE_RATIONALE: If execution vanished overnight, death rows would empty into life imprisonment, prosecutors would shift charging, and victims' services would adapt; the retributive claim that something irreplaceable is lost would remain disputed. Nothing in the physical world would rearrange, but the institutional and moral arrangements would, so the parties contest which description governs.
% FOUNDING_PROBLEM: Public, proportionate, and final adjudication of the most serious wrongs without private vengeance: a response to murder that restores the moral standing of the community and of survivors.
% FOUNDING_PROBLEM_CORROBORATION: Victims' advocacy organizations and retentionist courts attest the problem is live. Human-rights bodies, innocence organizations, and comparative law (abolition across most democracies) attest that it is obsolete or that the practice no longer serves it. No source outside the benefiting parties attests that execution itself remains necessary to the problem.
narrative_ontology:disappearance_verdict(state_execution_authority__retributive_reading, contested).
narrative_ontology:founding_problem_status(state_execution_authority__retributive_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(state_execution_authority__retributive_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(state_execution_authority__retributive_reading, 'none', 1).
narrative_ontology:epsilon_provenance(state_execution_authority__retributive_reading, 0.85, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(state_execution_authority__retributive_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(state_execution_authority__retributive_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(state_execution_authority__retributive_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The claim and the metrics are independent. Structurally I read the constraint as tangled_rope: there is a genuine coordination function (public, proportionate adjudication of desert and a recognized terminus for survivors' claims) and there is asymmetric extraction enforced by the state (the condemned person's life and liberty; collateral costs on their families; irreversible error). The metrics describe that operation: extractiveness 0.85 because the penalty is an unsubstitutable terminal taking under the reading's own logic; suppression 0.82 because persistence rests on physical confinement and on legal foreclosure of exit rather than consent; resistance 0.70 because organized abolition and innocence claims contest it; accessibility collapse 0.40 because life imprisonment is a real, widely used alternative denied as equivalent only by the reading's premise; theater 0.45 because the justificatory rhetoric (closure, deterrence) outruns demonstrable effects while the adjudicative machinery remains functional. All temporal series share one grid (1972, 1976, 1982, 1994, 2008, 2022): extractiveness rises as death-row terms lengthened and executions concentrated in fewer jurisdictions; suppression requirement peaks in the 1990s when habeas review was narrowed and then declines with the execution decline; theater rises as executions became rare, ritualized events. No cyclical dynamics are modeled; the drift is monotone with a late turn. Suppression is a raw structural value here; it is extractiveness that the engine scales by directionality and scope.
 *
 * PERSPECTIVAL GAP:
 *   The seats should compute differently. From the state's institutional seat the practice is a legitimate public institution expressing condemnation and maintaining order. From the condemned seat it is total coercion ending in death. From the victims' families seat it is recognition and an imposed role at once. From the condemned's family seat it is stigma without standing. The structural data encodes these asymmetries through beneficiary/victim declarations and exit options; no single seat's experience is the constraint's type, and the engine reads each seat separately.
 *
 * DIRECTIONALITY LOGIC:
 *   Directionality is derived from the beneficiary/victim declarations and exit modulation. Victims' families sit near the beneficiary end (d low) because the practice is structurally organized to serve them; but they are also held in a decades-long process, so their position is not a pure subsidy, and the closure-evidence omega marks the uncertainty. Condemned offenders sit nearest the full-target end (d high): declared victims, trapped exit, powerless power, and the penalty's terminal character. Condemned families and wrongfully condemned defendants are likewise targeted, the former constrained rather than trapped, the latter trapped and additionally wronged. The state's institutional seat is mixed: it administers and enforces, so it is not a pure beneficiary, yet it accrues legitimacy from the practice, so it is not a pure target. I have not authored overrides because the beneficiary/victim declarations already carry these structural relations; an override would only be justified if the derivation ignored a real asymmetry.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate question is whether retribution still requires death or whether life imprisonment has absorbed it. The R5 mismatch consumer does not fire: I author the founding problem as contested rather than dead, and the disappearance verdict as contested, so no capture/zombie flag is generated. The classification still guards against mislabeling in both directions. A pure-rope reading would ignore that a life is taken from people with no exit. A pure-snare reading would ignore the genuine adjudicative coordination and the survivors who participate in good faith. Tangled_rope records both. The receipt surface records the gains as accruing to the state seat and the cost of fixing as prohibitive for the seat that could fix it: the state bears little of the practice's cost and much of its legitimacy, so removal is costly for the coalition that would have to do it, even though abolition elsewhere shows the technical fix is available.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_commitment,
    'Is this constraint the retributive reading of state_execution_authority, or does the kernel decompose differently?',
    'Cross-read structural comparison: compile this story alongside the deterrence and abolition readings of the same kernel and compare beneficiary sets, directionality, and computed per-seat types.',
    'If the kernel decomposes differently, the victims'' families'' beneficiary status, the executed offender''s placement as legitimate cost rather than victim, and the high extractiveness from non-substitutability all shift.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_commitment, conceptual, 'Committer-axis reading identity for a shared kernel.').

omega_variable(
    moral_restoration_substitutability,
    'Can imprisonment satisfy the retributive function, or does proportionate moral restoration require death?',
    'Comparative retributive theory plus empirical work on survivors'' outcomes under life without parole versus execution.',
    'If substitutable, the constraint''s extractiveness is discretionary rather than required by its own logic and should be read as policy-driven; if not, the extractiveness is intrinsic to the retributive claim.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(moral_restoration_substitutability, conceptual, 'Whether the moral-restoration requirement is structurally non-substitutable.').

omega_variable(
    closure_benefit_evidence,
    'Do victims'' families actually benefit from execution as opposed to life imprisonment?',
    'Longitudinal studies of survivors'' well-being, satisfaction, and participation across both outcomes.',
    'If no measurable benefit, the beneficiary declaration is symbolic and the seat''s directionality moves toward symmetric; if benefit is real, the coordination account gains structural support.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(closure_benefit_evidence, empirical, 'Empirical grounding of the victims'' families'' beneficiary seat.').

omega_variable(
    wrongful_execution_irreversibility,
    'What fraction of executions involve condemned persons who were innocent?',
    'Posthumous investigation, exoneration statistics, and survival-analysis estimates of the false-conviction rate on death row.',
    'A non-trivial rate makes irreversibility a structural cost rather than the exceptional tragic error this reading asserts; a near-zero rate supports the reading''s secondary axiom.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(wrongful_execution_irreversibility, empirical, 'Error rate governing whether irreversibility is structural or exceptional.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(state_execution_authority__retributive_reading, 1972, 2022).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(stat_tr_t1972, state_execution_authority__retributive_reading, theater_ratio, 1972, 0.2).
narrative_ontology:measurement(stat_tr_t1976, state_execution_authority__retributive_reading, theater_ratio, 1976, 0.24).
narrative_ontology:measurement(stat_tr_t1982, state_execution_authority__retributive_reading, theater_ratio, 1982, 0.3).
narrative_ontology:measurement(stat_tr_t1994, state_execution_authority__retributive_reading, theater_ratio, 1994, 0.36).
narrative_ontology:measurement(stat_tr_t2008, state_execution_authority__retributive_reading, theater_ratio, 2008, 0.41).
narrative_ontology:measurement(stat_tr_t2022, state_execution_authority__retributive_reading, theater_ratio, 2022, 0.45).

% Extraction over time
narrative_ontology:measurement(stat_be_t1972, state_execution_authority__retributive_reading, base_extractiveness, 1972, 0.62).
narrative_ontology:measurement(stat_be_t1976, state_execution_authority__retributive_reading, base_extractiveness, 1976, 0.7).
narrative_ontology:measurement(stat_be_t1982, state_execution_authority__retributive_reading, base_extractiveness, 1982, 0.76).
narrative_ontology:measurement(stat_be_t1994, state_execution_authority__retributive_reading, base_extractiveness, 1994, 0.83).
narrative_ontology:measurement(stat_be_t2008, state_execution_authority__retributive_reading, base_extractiveness, 2008, 0.86).
narrative_ontology:measurement(stat_be_t2022, state_execution_authority__retributive_reading, base_extractiveness, 2022, 0.85).

% Suppression requirement over time
narrative_ontology:measurement(stat_su_t1972, state_execution_authority__retributive_reading, suppression_requirement, 1972, 0.68).
narrative_ontology:measurement(stat_su_t1976, state_execution_authority__retributive_reading, suppression_requirement, 1976, 0.75).
narrative_ontology:measurement(stat_su_t1982, state_execution_authority__retributive_reading, suppression_requirement, 1982, 0.8).
narrative_ontology:measurement(stat_su_t1994, state_execution_authority__retributive_reading, suppression_requirement, 1994, 0.86).
narrative_ontology:measurement(stat_su_t2008, state_execution_authority__retributive_reading, suppression_requirement, 2008, 0.84).
narrative_ontology:measurement(stat_su_t2022, state_execution_authority__retributive_reading, suppression_requirement, 2022, 0.82).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(state_execution_authority__retributive_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(state_execution_authority__retributive_reading, state_execution_authority__deterrence_reading).
narrative_ontology:affects_constraint(state_execution_authority__retributive_reading, state_execution_authority__abolition_reading).

% DUAL FORMULATION NOTE:
% The state execution authority kernel decomposes into retributive, deterrence, and abolition readings; each is a structurally distinct constraint with its own extractiveness, beneficiary set, and directionality, linked here as a family. This reading shares the kernel but not the classification with its siblings.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
