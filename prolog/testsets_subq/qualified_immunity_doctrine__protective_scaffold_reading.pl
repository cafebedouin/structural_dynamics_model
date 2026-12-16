% ============================================================================
% CONSTRAINT STORY: qualified_immunity_doctrine__protective_scaffold_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_qualified_immunity_doctrine__protective_scaffold_reading, []).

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
 *   constraint_id: qualified_immunity_doctrine__protective_scaffold_reading
 *   human_readable: Qualified Immunity as Protective Liability Buffer for Officer Discretion
 *   domain: constitutional_law/civil_rights/law_enforcement
 *
 * SUMMARY:
 *   Qualified immunity is the judge-made doctrine that shields state and
 *   local officials from damages liability under 42 U.S.C. Â§1983 unless the
 *   plaintiff shows the official violated clearly established federal law
 *   that a reasonable official would have known. This reading treats the
 *   doctrine as protective: a liability buffer that lets officers exercise
 *   split-second discretion without hindsight litigation, with the objective
 *   'clearly established' standard preserving accountability where the law
 *   gives fair notice. The reading does not dissolve the cost side it
 *   acknowledges: where the law is not clearly established, survivors of
 *   constitutional violations receive no remedy, and the expense of
 *   litigating the question is carried by those survivors and by the
 *   contingency-fee lawyers who represent them, not by the officers or
 *   budgets the doctrine protects.
 *
 * KEY AGENTS:
 *   - police_officers: Primary beneficiary (moderate/constrained) - shielded from personal liability, usually indemnified
 *   - municipal_governments: Fiscal beneficiary (organized/constrained) - pay judgments and shape risk pools
 *   - constitutional_violation_survivors: Primary target (powerless/trapped) - bear the violation and are denied remedy
 *   - civil_rights_litigators: Secondary target (moderate/constrained) - advance costs and lose cases on immunity
 *   - federal_district_courts: Agenda setter (institutional/constrained) - apply the doctrine, may skip the constitutional question
 *   - congress: Excluded (institutional/constrained) - could abrogate by statute and has not
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(qualified_immunity_doctrine__protective_scaffold_reading, 0.56).
domain_priors:suppression_score(qualified_immunity_doctrine__protective_scaffold_reading, 0.5).
domain_priors:theater_ratio(qualified_immunity_doctrine__protective_scaffold_reading, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(qualified_immunity_doctrine__protective_scaffold_reading, extractiveness, 0.56).
narrative_ontology:constraint_metric(qualified_immunity_doctrine__protective_scaffold_reading, suppression_requirement, 0.5).
narrative_ontology:constraint_metric(qualified_immunity_doctrine__protective_scaffold_reading, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(qualified_immunity_doctrine__protective_scaffold_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(qualified_immunity_doctrine__protective_scaffold_reading, resistance, 0.5).

% --- Constraint claim ---
narrative_ontology:constraint_claim(qualified_immunity_doctrine__protective_scaffold_reading, tangled_rope).
narrative_ontology:human_readable(qualified_immunity_doctrine__protective_scaffold_reading, "Qualified Immunity as Protective Liability Buffer for Officer Discretion").
narrative_ontology:topic_domain(qualified_immunity_doctrine__protective_scaffold_reading, "constitutional_law/civil_rights/law_enforcement").

domain_priors:requires_active_enforcement(qualified_immunity_doctrine__protective_scaffold_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(qualified_immunity_doctrine__protective_scaffold_reading, 'cc3ce9fd-6b45-4912-a544-50d92026d385').
narrative_ontology:cs_kernel_codification('cc3ce9fd-6b45-4912-a544-50d92026d385', formalized).
narrative_ontology:cs_authority_grounding('cc3ce9fd-6b45-4912-a544-50d92026d385', lineage).
narrative_ontology:cs_interpretation_layer_present('cc3ce9fd-6b45-4912-a544-50d92026d385').
narrative_ontology:cs_reading_relation('cc3ce9fd-6b45-4912-a544-50d92026d385', qualified_immunity_doctrine__accountability_void_reading, coexists_with).
narrative_ontology:cs_reading_relation('cc3ce9fd-6b45-4912-a544-50d92026d385', qualified_immunity_doctrine__constitutional_fidelity_reading, influences).
narrative_ontology:cs_axiom('cc3ce9fd-6b45-4912-a544-50d92026d385', foundational, protective_immunity_serves_vigorous_lawful_enforcement).
narrative_ontology:cs_axiom_status(protective_immunity_serves_vigorous_lawful_enforcement, holdable).
narrative_ontology:cs_axiom_grounding('cc3ce9fd-6b45-4912-a544-50d92026d385', protective_immunity_serves_vigorous_lawful_enforcement, instrumental).
narrative_ontology:cs_axiom('cc3ce9fd-6b45-4912-a544-50d92026d385', secondary, objective_standard_still_permits_accountability).
narrative_ontology:cs_axiom_status(objective_standard_still_permits_accountability, holdable).
narrative_ontology:cs_axiom_grounding('cc3ce9fd-6b45-4912-a544-50d92026d385', objective_standard_still_permits_accountability, conventional).
narrative_ontology:cs_reference_frame('cc3ce9fd-6b45-4912-a544-50d92026d385', objective_notice_standard_protecting_good_faith_discretion).
narrative_ontology:cs_drift_state('cc3ce9fd-6b45-4912-a544-50d92026d385', contemporary_abolition_pressure, gap(authority_erosion, substantial, false)).
narrative_ontology:cs_created_at('cc3ce9fd-6b45-4912-a544-50d92026d385', '').
narrative_ontology:cs_kernel_id(qualified_immunity_doctrine__protective_scaffold_reading, qualified_immunity_doctrine).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(qualified_immunity_doctrine__protective_scaffold_reading, police_officers).
narrative_ontology:constraint_beneficiary(qualified_immunity_doctrine__protective_scaffold_reading, municipal_governments).
narrative_ontology:constraint_victim(qualified_immunity_doctrine__protective_scaffold_reading, constitutional_violation_survivors).
narrative_ontology:constraint_victim(qualified_immunity_doctrine__protective_scaffold_reading, civil_rights_litigators).
narrative_ontology:constraint_vindicates(qualified_immunity_doctrine__protective_scaffold_reading, no_liability_absent_clearly_established_law).
narrative_ontology:constraint_vindicates(qualified_immunity_doctrine__protective_scaffold_reading, objective_reasonableness_notice_standard).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Line officers making discretionary decisions under ambiguous circumstances. Qualified immunity shields them from personal damages liability, and their employers usually indemnify the judgments they do face, so the doctrine's protection is largely freedom from the litigation process itself rather than from financial loss. Changing departments does not change the doctrine; the protection follows the office, not the employer.
narrative_ontology:constraint_stakeholder(qualified_immunity_doctrine__protective_scaffold_reading, police_officers, beneficiary,
    moderate, biographical, constrained, local).

% Cities and counties that employ officers and pay judgments and settlements, typically indemnifying individual defendants. Qualified immunity caps their exposure and shapes their risk pools, insurance premiums and settlement behavior. They are not formally protected by the doctrine under Monell, but they are its fiscal beneficiary and its most consistent institutional defender.
narrative_ontology:constraint_stakeholder(qualified_immunity_doctrine__protective_scaffold_reading, municipal_governments, beneficiary,
    organized, generational, constrained, regional).

% People whose constitutional rights were violated by police, who must find counsel, file under Â§1983, and survive an immunity motion. They often receive nothing because the right was violated but was not 'clearly established'. There is no alternative federal damages remedy: injunctive relief is usually moot or barred by standing, and state tort claims are limited by immunities and damages caps.
narrative_ontology:constraint_stakeholder(qualified_immunity_doctrine__protective_scaffold_reading, constitutional_violation_survivors, payer,
    powerless, biographical, trapped, local).

% Contingency-fee civil rights attorneys who screen claims, advance costs, and lose years of work when a case is dismissed on immunity. Their willingness to take cases determines whether survivors reach court at all. They can decline difficult cases, which is precisely the exit the doctrine leaves them, and that exit is what shrinks the pipeline.
narrative_ontology:constraint_stakeholder(qualified_immunity_doctrine__protective_scaffold_reading, civil_rights_litigators, payer,
    moderate, biographical, constrained, national).

% Apply the immunity analysis, often before discovery. Since Pearson v. Callahan they may dismiss on immunity without deciding whether a constitutional violation occurred, which keeps the constitutional question unanswered and the docket moving. They are bound by Supreme Court precedent and by prior determinations of what counts as clearly established.
narrative_ontology:constraint_stakeholder(qualified_immunity_doctrine__protective_scaffold_reading, federal_district_courts, agenda_setter,
    institutional, generational, constrained, national).

% Could amend Â§1983 to abrogate the doctrine, has been asked to repeatedly, and has not done it. It sits outside the adjudication: the doctrine is judicially administered, and the legislative body most able to change it is not in the courtroom conversation, held back by police-aligned constituencies and fiscal exposure.
narrative_ontology:constraint_stakeholder(qualified_immunity_doctrine__protective_scaffold_reading, congress, excluded,
    institutional, generational, constrained, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(qualified_immunity_doctrine__protective_scaffold_reading, police_officers).
narrative_ontology:fixing_cost_class(qualified_immunity_doctrine__protective_scaffold_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Adjudicating damages claims against officials for discretionary conduct under uncertainty requires a liability rule that gives fair notice of the line between lawful and unlawful action and that keeps courts from judging split-second decisions with hindsight. Qualified immunity supplies that rule: an objective 'clearly established' standard, applicable before discovery, that resolves a large class of Â§1983 claims without trial.
% TRANSFER_FUNCTION: Moves the cost of constitutional violations from officers and municipal employers to the individuals whose rights were violated; moves litigation risk from police budgets and discretionary decision-making to injured people and to the contingency-fee lawyers who represent them.
% ABSENT_VOICES: Most survivors of constitutional violations never find a lawyer and never file; their absence is structural, not chosen, and the doctrine is formulated in cases where one plaintiff stands against one officer. Also absent from the conversation: the policed communities who bear the deterrent-erosion cost, and future victims of conduct the doctrine immunizes.
% DISAPPEARANCE_RATIONALE: If qualified immunity vanished overnight, every Â§1983 defendant would face the constitutional question on the merits; municipal indemnification and risk pools would reprice, police practices and insurance would reorganize, and a large volume of claims would proceed to discovery. Whether the resulting world is better is contested, but it would certainly rearrange.
% FOUNDING_PROBLEM: Officers exercising discretionary authority under ambiguous law face personal liability judged in hindsight, which chills decisive enforcement, and courts face a flood of damages litigation against public officials. Pierson v. Ray (1967) and Harlow v. Fitzgerald (1982) were built to answer it, replacing subjective good faith with an objective standard.
% FOUNDING_PROBLEM_CORROBORATION: The Supreme Court, police defense counsel, and municipal risk managers attest that the problem is live, citing chilling effects and litigation volume. Empirical scholars of indemnification and Â§1983 dockets, plaintiffs' counsel, and dissenting justices attest that the deterrence problem is largely absorbed elsewhere (municipal indemnification, Monell's limits, causation, and other Â§1983 doctrines), so the founding problem is substantially dead as to the doctrine's actual operation. State legislatures that abolished qualified immunity for state constitutional claims, Colorado in 2020 and New Mexico in 2021, attest from outside the beneficiary set that the problem does not require this remedy.
narrative_ontology:disappearance_verdict(qualified_immunity_doctrine__protective_scaffold_reading, world_rearranges).
narrative_ontology:founding_problem_status(qualified_immunity_doctrine__protective_scaffold_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(qualified_immunity_doctrine__protective_scaffold_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(qualified_immunity_doctrine__protective_scaffold_reading, 'none', 1).
narrative_ontology:epsilon_provenance(qualified_immunity_doctrine__protective_scaffold_reading, 0.56, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(qualified_immunity_doctrine__protective_scaffold_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(qualified_immunity_doctrine__protective_scaffold_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(qualified_immunity_doctrine__protective_scaffold_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction (0.56) is moderate: the immunity defeats a substantial share of Â§1983 damages claims, but it is an affirmative defense that plaintiffs overcome where precedent is clear, and many claims fail on other grounds. Suppression (0.50) reflects that the doctrine forecloses the main federal damages remedy rather than all remedies; injunctive relief, state tort claims, administrative review, and criminal prosecution of officers exist but are narrow. Theater (0.30) captures the gap between the deterrence rationale and the indemnification structure: officers rarely pay, so the 'fear of litigation' story is partly performed while municipalities carry the fiscal interest. Accessibility collapse (0.55) and resistance (0.50) describe a doctrine that is actively contested and structurally entrenched at the same time. The series runs on one shared grid: extraction and suppression rise as 'clearly established' tightens and the Court's discretionary sequence settles in, then plateau as per curiam reversals and state abolitions apply modest counter-pressure.
 *
 * PERSPECTIVAL GAP:
 *   From the officer's seat the doctrine is a shield against hindsight; from the survivor's seat, because Pearson allows a court to dismiss on immunity without deciding whether a violation occurred, it is the reason no court ever says what happened. Same structure, opposite experience: one seat is protected from process, the other receives process without a finding. Municipalities experience it as a budget line; litigators experience it as the reason their case inventory shrinks.
 *
 * DIRECTIONALITY LOGIC:
 *   Officers and municipal employers are beneficiaries: the officer receives immunity from personal liability and is usually indemnified, and the municipality's exposure is capped. Survivors are targets: powerless, effectively trapped because no alternative federal remedy exists, bearing the cost of the violation without remedy. Civil rights litigators sit between: not the rights-holder, but bearing the doctrine's cost with the constrained option of declining difficult cases. Courts administer the doctrine and are bound by it; Congress is outside the adjudication with the formal power to change it.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification is a hybrid, not pure coordination and not pure extraction. Calling it pure coordination would ignore that the benefit is distributed to officers and municipalities while the cost lands on people whose rights were violated. Calling it pure extraction would ignore a genuine function: an objective notice standard resolves cases and protects reasonable mistakes. The 'clearly established' indeterminacy is where the mandate question lives: if the standard has become a factual-identity requirement, the protective function has atrophied and what remains is closer to pure extraction, which the omegas record rather than resolve.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement between the protective_scaffold_reading and its sibling readings structurally located?',
    'Compare the per-reading beneficiary and victim assignments, extractiveness values, and claimed types across the kernel''s readings; the kernel decomposition records which structural element each reading changes.',
    'If the disagreement is primarily empirical (whether immunity deters or merely shields), it is resolvable by evidence; if it is primarily about the normative weight of unremedied violations, it is a preference and no evidence resolves it.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'One reading of the qualified_immunity_doctrine kernel; sibling readings reassign the victim set and assess the same standing arrangement more harshly.').

omega_variable(
    deterrence_vs_indemnification,
    'Does qualified immunity actually shape officer conduct, or does municipal indemnification absorb the liability risk so that the doctrine''s protective function is mostly fiscal?',
    'Natural experiments from jurisdictions that abolished the doctrine for state constitutional claims (Colorado 2020, New Mexico 2021), plus indemnification and payout data compared with the doctrine''s dismissal rates.',
    'If indemnification absorbs the risk and conduct is unaffected, the coordination function is largely cover and the constraint moves toward pure extraction; if conduct responds, the protective function is genuine and the hybrid structure is confirmed.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(deterrence_vs_indemnification, empirical, 'Whether the protective rationale operates on officers or only on public budgets.').

omega_variable(
    clearly_established_indeterminacy,
    'How much of the measured extraction is attributable to the doctrine itself rather than to judicial discretion in defining ''clearly established law''?',
    'Coding of dismissed immunity cases: how many would have failed on other grounds (merits, causation, Monell), and how many dismissals rest on a factual-identity reading of ''clearly established'' rather than fair notice.',
    'If most dismissals rest on discretionary strictness rather than on the immunity, the remedy is statutory or doctrinal refinement rather than abolition; if the doctrine itself does the work, abolition is the relevant lever.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(clearly_established_indeterminacy, empirical, 'Whether the extraction lives in the immunity or in the indeterminacy of its central term.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(qualified_immunity_doctrine__protective_scaffold_reading, 0, 40).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(qual_tr_t0, qualified_immunity_doctrine__protective_scaffold_reading, theater_ratio, 0, 0.15).
narrative_ontology:measurement(qual_tr_t8, qualified_immunity_doctrine__protective_scaffold_reading, theater_ratio, 8, 0.18).
narrative_ontology:measurement(qual_tr_t16, qualified_immunity_doctrine__protective_scaffold_reading, theater_ratio, 16, 0.22).
narrative_ontology:measurement(qual_tr_t24, qualified_immunity_doctrine__protective_scaffold_reading, theater_ratio, 24, 0.25).
narrative_ontology:measurement(qual_tr_t32, qualified_immunity_doctrine__protective_scaffold_reading, theater_ratio, 32, 0.28).
narrative_ontology:measurement(qual_tr_t40, qualified_immunity_doctrine__protective_scaffold_reading, theater_ratio, 40, 0.3).

% Extraction over time
narrative_ontology:measurement(qual_be_t0, qualified_immunity_doctrine__protective_scaffold_reading, base_extractiveness, 0, 0.42).
narrative_ontology:measurement(qual_be_t8, qualified_immunity_doctrine__protective_scaffold_reading, base_extractiveness, 8, 0.47).
narrative_ontology:measurement(qual_be_t16, qualified_immunity_doctrine__protective_scaffold_reading, base_extractiveness, 16, 0.52).
narrative_ontology:measurement(qual_be_t24, qualified_immunity_doctrine__protective_scaffold_reading, base_extractiveness, 24, 0.55).
narrative_ontology:measurement(qual_be_t32, qualified_immunity_doctrine__protective_scaffold_reading, base_extractiveness, 32, 0.56).
narrative_ontology:measurement(qual_be_t40, qualified_immunity_doctrine__protective_scaffold_reading, base_extractiveness, 40, 0.56).

% Suppression requirement over time
narrative_ontology:measurement(qual_su_t0, qualified_immunity_doctrine__protective_scaffold_reading, suppression_requirement, 0, 0.36).
narrative_ontology:measurement(qual_su_t8, qualified_immunity_doctrine__protective_scaffold_reading, suppression_requirement, 8, 0.42).
narrative_ontology:measurement(qual_su_t16, qualified_immunity_doctrine__protective_scaffold_reading, suppression_requirement, 16, 0.48).
narrative_ontology:measurement(qual_su_t24, qualified_immunity_doctrine__protective_scaffold_reading, suppression_requirement, 24, 0.52).
narrative_ontology:measurement(qual_su_t32, qualified_immunity_doctrine__protective_scaffold_reading, suppression_requirement, 32, 0.52).
narrative_ontology:measurement(qual_su_t40, qualified_immunity_doctrine__protective_scaffold_reading, suppression_requirement, 40, 0.5).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(qualified_immunity_doctrine__protective_scaffold_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(qualified_immunity_doctrine__protective_scaffold_reading, accountability_void_reading).
narrative_ontology:affects_constraint(qualified_immunity_doctrine__protective_scaffold_reading, constitutional_fidelity_reading).

% DUAL FORMULATION NOTE:
% The qualified_immunity_doctrine kernel decomposes into three readings of the same standing arrangement: protective_scaffold (this story), accountability_void, and constitutional_fidelity. Each reading authors its own extractiveness over the shared referent; the readings are linked as a constraint family rather than averaged into one story.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
