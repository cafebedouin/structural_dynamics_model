% ============================================================================
% CONSTRAINT STORY: qualified_immunity_doctrine__accountability_void_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_qualified_immunity_doctrine__accountability_void_reading, []).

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
 *   constraint_id: qualified_immunity_doctrine__accountability_void_reading
 *   human_readable: Qualified Immunity Doctrine (Accountability Void Reading)
 *   domain: legal/constitutional/civil_rights
 *
 * SUMMARY:
 *   Qualified immunity is the judge-made doctrine that shields government
 *   officials from damages liability under 42 U.S.C. Â§1983 unless the
 *   official violated a right that was 'clearly established' at the time of
 *   the conduct. This file is one reading of that kernel: the
 *   accountability-void reading, which holds that the doctrine's operative
 *   work is not the protection of good-faith conduct but the systematic
 *   foreclosure of any remedy for constitutional violations, so that the cost
 *   of the violation stays with the person who suffered it while the officer
 *   is guaranteed impunity. The reading does not claim the doctrine's stated
 *   rationale is insincere; it claims the rationale does not describe what
 *   the doctrine does. Sibling readings locate the same kernel differently:
 *   the protective-scaffold reading takes officer protection to be the
 *   doctrine's real function, and the constitutional-fidelity reading locates
 *   the defect in the doctrine's lack of constitutional or statutory
 *   authorization regardless of its policy effects. Only the
 *   accountability-void reading is instantiated here; the other readings are
 *   other constraints.
 *
 * KEY AGENTS:
 *   - shielded_officers: Primary beneficiary (moderate/mobile) â would otherwise face personal liability for constitutional violations; the doctrine ends the case before any merits finding
 *   - municipal_liability_pools: Institutional beneficiary (institutional/mobile) â the treasury that would satisfy a judgment; immunity removes the payout, the settlement value, and the public finding
 *   - police_unions: Organized beneficiary and political defender (organized/mobile) â converts the members' dispersed interest into a concentrated voice against contraction
 *   - federal_judiciary: Agenda setter (institutional/constrained) â administers the doctrine, defines what counts as clearly established, and resolves immunity at pleading or summary judgment
 *   - unremedied_violation_victims: Primary target (powerless/trapped) â carry the injury, then lose the damages action at the immunity stage without a ruling on the conduct
 *   - over_policed_communities: Target class (powerless/trapped) â the incidence of violations concentrates here; each immunity grant removes a public accounting
 *   - incarcerated_claimants: Excluded payer (powerless/trapped) â exhaustion, the PLRA, and immunity compound the same bar; rarely represented, rarely reported
 *   - civil_rights_scholars: Analytical observer (analytical/analytical) â code decisions, document circuit splits, and compare rationale with outcomes
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(qualified_immunity_doctrine__accountability_void_reading, 0.82).
domain_priors:suppression_score(qualified_immunity_doctrine__accountability_void_reading, 0.78).
domain_priors:theater_ratio(qualified_immunity_doctrine__accountability_void_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(qualified_immunity_doctrine__accountability_void_reading, extractiveness, 0.82).
narrative_ontology:constraint_metric(qualified_immunity_doctrine__accountability_void_reading, suppression_requirement, 0.78).
narrative_ontology:constraint_metric(qualified_immunity_doctrine__accountability_void_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(qualified_immunity_doctrine__accountability_void_reading, accessibility_collapse, 0.72).
narrative_ontology:constraint_metric(qualified_immunity_doctrine__accountability_void_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(qualified_immunity_doctrine__accountability_void_reading, snare).
narrative_ontology:human_readable(qualified_immunity_doctrine__accountability_void_reading, "Qualified Immunity Doctrine (Accountability Void Reading)").
narrative_ontology:topic_domain(qualified_immunity_doctrine__accountability_void_reading, "legal/constitutional/civil_rights").

domain_priors:requires_active_enforcement(qualified_immunity_doctrine__accountability_void_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(qualified_immunity_doctrine__accountability_void_reading, '3879b27d-a7ac-4fcd-9038-de9c41047c93').
narrative_ontology:cs_kernel_codification('3879b27d-a7ac-4fcd-9038-de9c41047c93', formalized).
narrative_ontology:cs_authority_grounding('3879b27d-a7ac-4fcd-9038-de9c41047c93', extraction).
narrative_ontology:cs_interpretation_layer_present('3879b27d-a7ac-4fcd-9038-de9c41047c93').
narrative_ontology:cs_reading_relation('3879b27d-a7ac-4fcd-9038-de9c41047c93', qualified_immunity_doctrine__protective_scaffold_reading, coexists_with).
narrative_ontology:cs_reading_relation('3879b27d-a7ac-4fcd-9038-de9c41047c93', qualified_immunity_doctrine__constitutional_fidelity_reading, coexists_with).
narrative_ontology:cs_axiom('3879b27d-a7ac-4fcd-9038-de9c41047c93', foundational, impunity_is_the_structural_output).
narrative_ontology:cs_axiom_status(impunity_is_the_structural_output, holdable).
narrative_ontology:cs_axiom_grounding('3879b27d-a7ac-4fcd-9038-de9c41047c93', impunity_is_the_structural_output, empirically_contingent).
narrative_ontology:cs_axiom('3879b27d-a7ac-4fcd-9038-de9c41047c93', foundational, a_right_without_a_remedy_is_no_right).
narrative_ontology:cs_axiom_status(a_right_without_a_remedy_is_no_right, holdable).
narrative_ontology:cs_axiom_grounding('3879b27d-a7ac-4fcd-9038-de9c41047c93', a_right_without_a_remedy_is_no_right, deontological).
narrative_ontology:cs_reference_frame('3879b27d-a7ac-4fcd-9038-de9c41047c93', section_1983_remedial_mandate).
narrative_ontology:cs_drift_state('3879b27d-a7ac-4fcd-9038-de9c41047c93', contemporary, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('3879b27d-a7ac-4fcd-9038-de9c41047c93', '').
narrative_ontology:cs_kernel_id(qualified_immunity_doctrine__accountability_void_reading, qualified_immunity_doctrine).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(qualified_immunity_doctrine__accountability_void_reading, shielded_officers).
narrative_ontology:constraint_beneficiary(qualified_immunity_doctrine__accountability_void_reading, municipal_liability_pools).
narrative_ontology:constraint_beneficiary(qualified_immunity_doctrine__accountability_void_reading, police_unions).
narrative_ontology:constraint_victim(qualified_immunity_doctrine__accountability_void_reading, unremedied_violation_victims).
narrative_ontology:constraint_victim(qualified_immunity_doctrine__accountability_void_reading, over_policed_communities).
narrative_ontology:constraint_victim(qualified_immunity_doctrine__accountability_void_reading, incarcerated_claimants).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Named defendants in damages actions under Â§1983 for uses of force, warrantless entries, and arrests without probable cause. The doctrine ends the case before any finding on the conduct, so what they receive is not a trial defense but the assurance that no judgment and no public record will attach. In the large jurisdictions that have been studied, officers pay almost none of the damages themselves; their employers indemnify them. Their relationship to the arrangement is that of a recipient who can leave the job without losing anything.
narrative_ontology:constraint_stakeholder(qualified_immunity_doctrine__accountability_void_reading, shielded_officers, beneficiary,
    moderate, biographical, mobile, national).

% Risk pools, self-insurance funds, and city budgets that would satisfy a judgment against an officer and that fund the defense. They gain from immunity the removal of payout, settlement value, and the finding that would support reform, and they bear the litigation cost of obtaining that removal. They are not themselves at risk of injury from the underlying conduct, so their position is comfortable either way.
narrative_ontology:constraint_stakeholder(qualified_immunity_doctrine__accountability_void_reading, municipal_liability_pools, beneficiary,
    institutional, generational, mobile, national).

% Organized defenders of the doctrine. They bargain over discipline, file amicus briefs, and make contraction politically costly. Their members are the people the doctrine shields, and the organization converts that dispersed interest into a concentrated voice. They can absorb reform attempts without direct structural loss.
narrative_ontology:constraint_stakeholder(qualified_immunity_doctrine__accountability_void_reading, police_unions, beneficiary,
    organized, generational, mobile, national).
narrative_ontology:stakeholder_secondary_role(qualified_immunity_doctrine__accountability_void_reading, police_unions, agenda_setter).

% District and circuit judges who apply the doctrine: they decide what counts as clearly established, resolve immunity at pleading or summary judgment, and hear interlocutory appeals. The Supreme Court sets the standard and reviews denials, often summarily. Lower courts are bound by precedent; the Court could revise the doctrine at any term, so the authority to change it is present but not exercised.
narrative_ontology:constraint_stakeholder(qualified_immunity_doctrine__accountability_void_reading, federal_judiciary, agenda_setter,
    institutional, generational, constrained, national).

% People who were shot, beaten, gassed, or detained without cause, or whose homes were entered unlawfully. They carry the injury (medical debt, lost work, disability, grief) and then lose the damages action at the immunity stage, often without any ruling on whether the conduct was constitutional. What remains is a set of partial alternatives: state-court claims in the states that have eliminated the defense, injunctive relief, a claim against the municipality, or nothing.
narrative_ontology:constraint_stakeholder(qualified_immunity_doctrine__accountability_void_reading, unremedied_violation_victims, payer,
    powerless, biographical, trapped, national).

% Neighborhoods where stops, arrests, and force concentrate. Each grant of immunity removes a public accounting that would otherwise be available to the community, and the pattern is collective even when the injury is individual. There is no exit from the policing relationship itself, and the horizon is generational rather than personal.
narrative_ontology:constraint_stakeholder(qualified_immunity_doctrine__accountability_void_reading, over_policed_communities, payer,
    powerless, generational, trapped, national).

% Prisoners and detainees with excessive-force or medical-indifference claims. They bear the same costs as other claimants plus exhaustion requirements, the Prison Litigation Reform Act's limits, and the near-absence of counsel. Their claims are the most likely to be dismissed and the least likely to be reported, so they are structurally out of the conversation even while paying into it.
narrative_ontology:constraint_stakeholder(qualified_immunity_doctrine__accountability_void_reading, incarcerated_claimants, payer,
    powerless, biographical, trapped, national).
narrative_ontology:stakeholder_secondary_role(qualified_immunity_doctrine__accountability_void_reading, incarcerated_claimants, excluded).

% Researchers and law professors who code immunity decisions, document circuit splits, and compare the doctrine's stated rationale with its outcomes. They neither collect from the doctrine nor bear its direct costs; their position is analytical, and their output is the main outside record of how the doctrine operates.
narrative_ontology:constraint_stakeholder(qualified_immunity_doctrine__accountability_void_reading, civil_rights_scholars, observer,
    analytical, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(qualified_immunity_doctrine__accountability_void_reading, shielded_officers).
narrative_ontology:fixing_cost_class(qualified_immunity_doctrine__accountability_void_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Supplies a shared expectation about when damages liability attaches to officials acting under legal uncertainty, so that officers, courts, and litigants can act without each case reopening the question of exposure; secondarily it lets courts decide constitutional cases without imposing retroactive liability for law that was not yet settled.
% TRANSFER_FUNCTION: Moves the cost of constitutional violations (medical expense, lost income, incapacity, death, dignitary harm) onto the person who suffered them, by extinguishing the corresponding liability; the benefit (impunity, no payout, no public finding) moves to the officer and the municipal treasury.
% ABSENT_VOICES: Would object if present: incarcerated claimants, the estates of the deceased, unrepresented claimants, and the communities who never learn whether the conduct was constitutional because the case ends at the immunity stage. Comparative courts in jurisdictions that abandoned the defense are also absent from the domestic conversation, though their experience bears directly on the deterrence question.
% DISAPPEARANCE_RATIONALE: If the doctrine disappeared overnight, Â§1983 damages actions would proceed to the merits; the pools would face judgments and reprice; departments would face financial and injunctive pressure; courts would issue constitutional rulings that now go unwritten; and the insurance and municipal-budget arrangements built around non-liability would reorganize. The policing relationship itself would not vanish, which is why the verdict is rearrangement rather than dissolution.
% FOUNDING_PROBLEM: Officials sued for damages under Â§1983 needed a defense where they acted in good faith under law that was not yet settled, so that personal liability would not deter vigorous enforcement and courts could develop constitutional law without retroactive punishment for novelty (Pierson v. Ray, 1967; Harlow v. Fitzgerald, 1982).
% FOUNDING_PROBLEM_CORROBORATION: Defenders inside the beneficiary set attest that the problem is live: the Supreme Court's opinions in Harlow, Pearson, Kisela, and City of Tahlequah, police unions, and municipal insurers. Critics attest otherwise from outside that set: dissenting justices (notably Sotomayor's opinions and statements respecting denials of certiorari), empirical scholarship on grant rates and circuit splits, state legislatures that eliminated the defense for state claims (Colorado 2020, New Mexico 2021, Virginia 2021), and Department of Justice pattern-or-practice findings. The contest is double: whether the founding problem survives, and whether the doctrine addresses it at all, given that officers are typically indemnified.
narrative_ontology:disappearance_verdict(qualified_immunity_doctrine__accountability_void_reading, world_rearranges).
narrative_ontology:founding_problem_status(qualified_immunity_doctrine__accountability_void_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(qualified_immunity_doctrine__accountability_void_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(qualified_immunity_doctrine__accountability_void_reading, 'none', 1).
narrative_ontology:epsilon_provenance(qualified_immunity_doctrine__accountability_void_reading, 0.82, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(qualified_immunity_doctrine__accountability_void_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(qualified_immunity_doctrine__accountability_void_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(qualified_immunity_doctrine__accountability_void_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.82) is high because the remedy is extinguished before the merits: the damages path that Â§1983 supplies is closed in the large majority of actions against officers, so the injury (medical cost, lost income, disability, death, dignitary harm) is not transferred anywhere. Suppression (0.78) is high because the bar is maintained by screening machinery rather than by the merits: pleading standards, summary judgment, interlocutory appeal, discretionary certiorari, fee-shifting risk, and the 'clearly established' specificity requirement. Theater (0.42) is moderate rather than high: the clearly-established inquiry is conducted as a real doctrinal analysis with briefs and opinions, but on this reading the analysis is outcome-directed, defining the right at the specificity of the facts at hand so that the inquiry ratifies a conclusion it appears to derive. Accessibility collapse (0.72) is substantial but not total: alternatives persist (state constitutional claims in jurisdictions that eliminated the defense, injunctive and declaratory relief, Monell claims against municipalities, internal discipline, political reform), which is why it is not 1.0. Resistance (0.55) is real: reform coalitions, dissenting justices, state legislatures, and the plaintiffs' bar contest the doctrine without dislodging it. The temporal series runs on one shared grid so that each metric is authored at every examined time point: extraction accumulates as the doctrine moved from a good-faith defense (Pierson v. Ray, 1967) to an objective standard (Harlow, 1982), to discretionary sequencing (Pearson, 2009), to summary per curiam reversals of denials of immunity (Kisela, 2018; City of Tahlequah, 2021).
 *
 * PERSPECTIVAL GAP:
 *   From the bench, the doctrine is a settled boundary rule that disposes of cases without reaching constitutional questions. From the officer's seat, it is an assurance that no finding will attach to the conduct. From the claimant's seat, the same structure is a closed door: the injury is real, the right may be real, and the case ends with neither a remedy nor a ruling. From the pools' seat, it is an actuarial line that removes the payout. The engine computes these differences from power and exit; this file supplies the structural data and does not adjudicate between the seats.
 *
 * DIRECTIONALITY LOGIC:
 *   shielded_officers and municipal_liability_pools are declared beneficiaries: the first receives the immunity, the second the treasury effect. Both have mobile exit from the constraint (they can leave the relationship without loss), which keeps their directionality near the beneficiary end. unremedied_violation_victims and over_policed_communities are declared victims with trapped exit (no remedy path, no exit from the policing relationship), which pushes their directionality toward the target end; incarcerated_claimants are victims whose exit is further constrained by exhaustion and the PLRA. federal_judiciary is an agenda setter rather than a collector, police_unions are organized beneficiaries who defend the arrangement, and civil_rights_scholars occupy an analytical seat. No directionality override is authored: the role and exit declarations already distinguish the seats, and an override keyed to a power atom would collapse the officer and the pool (both beneficiaries) or the claimant and the prisoner (both powerless) rather than differentiate them.
 *
 * MANDATROPHY ANALYSIS:
 *   This reading's mandatrophy claim is that the doctrine's founding justification has outlived its function while the arrangement persists on the strength of its beneficiaries. The founding problem was officer over-deterrence under unsettled law; the reading observes that officers are indemnified in the studied jurisdictions, that immunity is granted where the law was settled, and that application turns on the specificity of precedent rather than on the officer's good faith. If the function is atrophied and persistence is maintained by concentrated beneficiaries over a diffuse and powerless cost-bearer, the structure is a mandate that has outlived its function. The claim is bounded: it is about the doctrine's operation, not a claim that protection is worth nothing, and the founding-problem status is authored 'contested' rather than 'dead' because the protective premise is still asserted by courts and unions and the empirical case is not settled.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where does this reading part company with its siblings: in the doctrine''s function, its operation, or its provenance?',
    'Structural comparison across the three readings: the protective-scaffold reading would author the officers as coordinated beneficiaries with low extraction; the constitutional-fidelity reading would authorize the same operational bar but ground the defect in the absence of constitutional or statutory authorization; this reading grounds it in remedy foreclosure.',
    'If the operation is as this reading describes, the scaffold reading''s function claim is understated and the fidelity reading''s authorization question becomes decisive. If the protective function is real and sufficient, this reading''s extractiveness is overstated and the constraint is better modeled as a tangled rope.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'The disagreement among the kernel''s readings is located in the doctrine''s operation, not its stated function or its provenance.').

omega_variable(
    protective_function_residue,
    'How much of the immunity bar tracks genuinely unsettled law rather than foreclosing remedy independent of the officer''s good faith?',
    'Disaggregate immunity grants by whether the constitutional question was genuinely open (circuit split, no controlling precedent) or settled in the circuit; compare with jurisdictions that eliminated the defense for state claims.',
    'A large genuinely-open-law fraction supports the protective-scaffold reading and lowers effective extraction; a small fraction supports this reading''s near-absolute-bar claim.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(protective_function_residue, empirical, 'How much of the bar is genuine protection for unsettled-law conduct versus remedy foreclosure.').

omega_variable(
    victim_set_boundary,
    'Does the victim set contain only claimants whose rights were adjudicated and left unremedied, or also the larger set whose cases ended at the immunity stage with no merits ruling?',
    'Code dismissed cases by stage and by whether the court expressed any view of the merits; some opinions note that the conduct was unconstitutional while granting immunity because the law was not clearly established.',
    'If most dismissals occur without a merits ruling, the victim set is defined by alleged rather than established violations, and the extraction figure must be reported with that provenance.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(victim_set_boundary, conceptual, 'Whether the victim set is merits-adjudicated or immunity-screened.').

omega_variable(
    gain_incidence,
    'Do the gains from immunity accrue to the officer (impunity), to the municipal risk pool (no payout), or to the institution (no public finding)?',
    'Indemnification data on personal payments by officers, combined with judgment and settlement data for the pools and with the record of constitutional rulings issued.',
    'If the fiscal gain lands with the pools while impunity lands with the officers, the beneficiary set and the gain_flow seat diverge and the extraction should be reported as institutional rather than individual.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(gain_incidence, empirical, 'Where the immunity''s gains land: officer, pool, or institution.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(qualified_immunity_doctrine__accountability_void_reading, 0, 59).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(qual_tr_t0, qualified_immunity_doctrine__accountability_void_reading, theater_ratio, 0, 0.12).
narrative_ontology:measurement(qual_tr_t12, qualified_immunity_doctrine__accountability_void_reading, theater_ratio, 12, 0.18).
narrative_ontology:measurement(qual_tr_t24, qualified_immunity_doctrine__accountability_void_reading, theater_ratio, 24, 0.24).
narrative_ontology:measurement(qual_tr_t36, qualified_immunity_doctrine__accountability_void_reading, theater_ratio, 36, 0.3).
narrative_ontology:measurement(qual_tr_t48, qualified_immunity_doctrine__accountability_void_reading, theater_ratio, 48, 0.36).
narrative_ontology:measurement(qual_tr_t59, qualified_immunity_doctrine__accountability_void_reading, theater_ratio, 59, 0.42).

% Extraction over time
narrative_ontology:measurement(qual_be_t0, qualified_immunity_doctrine__accountability_void_reading, base_extractiveness, 0, 0.35).
narrative_ontology:measurement(qual_be_t12, qualified_immunity_doctrine__accountability_void_reading, base_extractiveness, 12, 0.45).
narrative_ontology:measurement(qual_be_t24, qualified_immunity_doctrine__accountability_void_reading, base_extractiveness, 24, 0.52).
narrative_ontology:measurement(qual_be_t36, qualified_immunity_doctrine__accountability_void_reading, base_extractiveness, 36, 0.58).
narrative_ontology:measurement(qual_be_t48, qualified_immunity_doctrine__accountability_void_reading, base_extractiveness, 48, 0.7).
narrative_ontology:measurement(qual_be_t59, qualified_immunity_doctrine__accountability_void_reading, base_extractiveness, 59, 0.82).

% Suppression requirement over time
narrative_ontology:measurement(qual_su_t0, qualified_immunity_doctrine__accountability_void_reading, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(qual_su_t12, qualified_immunity_doctrine__accountability_void_reading, suppression_requirement, 12, 0.4).
narrative_ontology:measurement(qual_su_t24, qualified_immunity_doctrine__accountability_void_reading, suppression_requirement, 24, 0.5).
narrative_ontology:measurement(qual_su_t36, qualified_immunity_doctrine__accountability_void_reading, suppression_requirement, 36, 0.58).
narrative_ontology:measurement(qual_su_t48, qualified_immunity_doctrine__accountability_void_reading, suppression_requirement, 48, 0.68).
narrative_ontology:measurement(qual_su_t59, qualified_immunity_doctrine__accountability_void_reading, suppression_requirement, 59, 0.78).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(qualified_immunity_doctrine__accountability_void_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(qualified_immunity_doctrine__accountability_void_reading, qualified_immunity_doctrine__protective_scaffold_reading).
narrative_ontology:affects_constraint(qualified_immunity_doctrine__accountability_void_reading, qualified_immunity_doctrine__constitutional_fidelity_reading).

% DUAL FORMULATION NOTE:
% This constraint is one reading of the qualified_immunity_doctrine kernel. The accountability-void reading (this file) treats the doctrine as an extraction mechanism whose protective rationale is cover; the protective-scaffold reading treats the protection as the doctrine's function; the constitutional-fidelity reading treats the doctrine as unauthorized regardless of function. Each reading authors its own epsilon over the same standing arrangement; they are linked as a family rather than merged into one story because their structural data (victim sets, beneficiary sets, authority grounding) differ materially.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
