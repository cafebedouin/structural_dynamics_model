% ============================================================================
% CONSTRAINT STORY: geneva_conventions_1949__security_maximization_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_geneva_conventions_1949__security_maximization_reading, []).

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
 *   constraint_id: geneva_conventions_1949__security_maximization_reading
 *   human_readable: Security-Maximization Reading of the 1949 Geneva Conventions
 *   domain: international_humanitarian_law/political_philosophy
 *
 * SUMMARY:
 *   An operating interpretation of the 1949 Geneva Conventions in which the
 *   Conventions are treated as peacetime aspirations that yield to
 *   operational necessity in asymmetric conflict. Under it the treaty's
 *   protected-person categories become status determinations made by the
 *   detaining power: irregular fighters are designated unlawful combatants
 *   rather than prisoners of war, detainees are held in administrative
 *   custody outside ordinary habeas, coercive interrogation is classified
 *   below the legal threshold of torture, and civilian immunity is
 *   administered through proportionality estimates that treat human shields
 *   as a risk transferred to the shielded. The coordination core is not
 *   fictional: the reciprocal prisoner-of-war and medical-neutrality
 *   provisions are retained where they protect the detaining state's own
 *   personnel and let coalitions operate together. The extraction is equally
 *   real and falls on non-citizen detainees, interrogation subjects, and the
 *   civilians of the territories where the state operates. KEY AGENTS (by
 *   structural relationship): detaining_state_executive: agenda-setter and
 *   primary beneficiary (institutional/arbitrage); combatant_commanders:
 *   agenda-setter and operational beneficiary, exposed to reciprocal risk
 *   (institutional/constrained); interrogation_workforce: beneficiary
 *   (organized/constrained); domestic_public: claimed beneficiary and
 *   indirect payer (organized/constrained); security_detainees: payer
 *   (powerless/trapped); interrogation_subjects: payer (powerless/trapped);
 *   civilians_in_armed_conflict_zones: payer (powerless/constrained);
 *   icrc_delegates: excluded monitor (organized/constrained);
 *   domestic_habeas_courts: analytical observer with partial jurisdiction
 *   (institutional/constrained).
 *
 * KEY AGENTS:
 *   - detaining_state_executive: agenda-setter and primary beneficiary (institutional/arbitrage)
 *   - combatant_commanders: agenda-setter and operational beneficiary, exposed to reciprocal risk (institutional/constrained)
 *   - interrogation_workforce: beneficiary (organized/constrained)
 *   - domestic_public: claimed beneficiary and indirect payer (organized/constrained)
 *   - security_detainees: payer (powerless/trapped)
 *   - interrogation_subjects: payer (powerless/trapped)
 *   - civilians_in_armed_conflict_zones: payer (powerless/constrained)
 *   - icrc_delegates: excluded monitor (organized/constrained)
 *   - domestic_habeas_courts: analytical observer with partial jurisdiction (institutional/constrained)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(geneva_conventions_1949__security_maximization_reading, 0.78).
domain_priors:suppression_score(geneva_conventions_1949__security_maximization_reading, 0.82).
domain_priors:theater_ratio(geneva_conventions_1949__security_maximization_reading, 0.48).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(geneva_conventions_1949__security_maximization_reading, extractiveness, 0.78).
narrative_ontology:constraint_metric(geneva_conventions_1949__security_maximization_reading, suppression_requirement, 0.82).
narrative_ontology:constraint_metric(geneva_conventions_1949__security_maximization_reading, theater_ratio, 0.48).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(geneva_conventions_1949__security_maximization_reading, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(geneva_conventions_1949__security_maximization_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(geneva_conventions_1949__security_maximization_reading, tangled_rope).
narrative_ontology:human_readable(geneva_conventions_1949__security_maximization_reading, "Security-Maximization Reading of the 1949 Geneva Conventions").
narrative_ontology:topic_domain(geneva_conventions_1949__security_maximization_reading, "international_humanitarian_law/political_philosophy").

domain_priors:requires_active_enforcement(geneva_conventions_1949__security_maximization_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(geneva_conventions_1949__security_maximization_reading, 'e765691c-2352-449a-b9c0-480c7df2af65').
narrative_ontology:cs_kernel_codification('e765691c-2352-449a-b9c0-480c7df2af65', fixed_text).
narrative_ontology:cs_authority_grounding('e765691c-2352-449a-b9c0-480c7df2af65', extraction).
narrative_ontology:cs_interpretation_layer_present('e765691c-2352-449a-b9c0-480c7df2af65').
narrative_ontology:cs_reading_relation('e765691c-2352-449a-b9c0-480c7df2af65', geneva_conventions_1949__humanitarian_ceiling_reading, forecloses).
narrative_ontology:cs_reading_relation('e765691c-2352-449a-b9c0-480c7df2af65', geneva_conventions_1949__conditional_reciprocity_reading, influences).
narrative_ontology:cs_axiom('e765691c-2352-449a-b9c0-480c7df2af65', foundational, military_necessity_inherently_limits_treaty_restraint).
narrative_ontology:cs_axiom_status(military_necessity_inherently_limits_treaty_restraint, holdable).
narrative_ontology:cs_axiom_grounding('e765691c-2352-449a-b9c0-480c7df2af65', military_necessity_inherently_limits_treaty_restraint, instrumental).
narrative_ontology:cs_axiom('e765691c-2352-449a-b9c0-480c7df2af65', foundational, unprivileged_belligerency_forfeits_protected_status).
narrative_ontology:cs_axiom_status(unprivileged_belligerency_forfeits_protected_status, holdable).
narrative_ontology:cs_axiom_grounding('e765691c-2352-449a-b9c0-480c7df2af65', unprivileged_belligerency_forfeits_protected_status, conventional).
narrative_ontology:cs_axiom('e765691c-2352-449a-b9c0-480c7df2af65', secondary, organ_failure_threshold_defines_torture).
narrative_ontology:cs_axiom_status(organ_failure_threshold_defines_torture, overridden).
narrative_ontology:cs_axiom_grounding('e765691c-2352-449a-b9c0-480c7df2af65', organ_failure_threshold_defines_torture, conventional).
narrative_ontology:cs_reference_frame('e765691c-2352-449a-b9c0-480c7df2af65', reciprocal_state_warfare_framework).
narrative_ontology:cs_drift_state('e765691c-2352-449a-b9c0-480c7df2af65', post_2001_asymmetric_conflict_era, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('e765691c-2352-449a-b9c0-480c7df2af65', '').
narrative_ontology:cs_kernel_id(geneva_conventions_1949__security_maximization_reading, geneva_conventions_1949).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(geneva_conventions_1949__security_maximization_reading, detaining_state_executive).
narrative_ontology:constraint_beneficiary(geneva_conventions_1949__security_maximization_reading, combatant_commanders).
narrative_ontology:constraint_beneficiary(geneva_conventions_1949__security_maximization_reading, interrogation_workforce).
narrative_ontology:constraint_beneficiary(geneva_conventions_1949__security_maximization_reading, domestic_public).
narrative_ontology:constraint_victim(geneva_conventions_1949__security_maximization_reading, security_detainees).
narrative_ontology:constraint_victim(geneva_conventions_1949__security_maximization_reading, interrogation_subjects).
narrative_ontology:constraint_victim(geneva_conventions_1949__security_maximization_reading, civilians_in_armed_conflict_zones).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(geneva_conventions_1949__security_maximization_reading, domestic_public).
narrative_ontology:constraint_vindicates(geneva_conventions_1949__security_maximization_reading, necessity_governs_treaty_interpretation).
narrative_ontology:constraint_vindicates(geneva_conventions_1949__security_maximization_reading, executive_authority_over_detention_status).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Interprets the Conventions through necessity determinations, designates detainees, selects the forum in which custody is reviewed, and controls what that forum may see. It converts custody, time, and coerced statements into security claims and institutional authority, and it can change its own interpretation without leaving anything it depends on. The gains of the arrangement land here.
narrative_ontology:constraint_stakeholder(geneva_conventions_1949__security_maximization_reading, detaining_state_executive, agenda_setter,
    institutional, generational, arbitrage, global).

% Apply proportionality and targeting determinations in theater and hold custody of captured persons before transfer. They gain operational latitude from the reading and lose something from it: their own captured personnel depend on the reciprocal protections the reading degrades. Their exit is constrained because they cannot opt out of the state's legal position while remaining in command.
narrative_ontology:constraint_stakeholder(geneva_conventions_1949__security_maximization_reading, combatant_commanders, agenda_setter,
    institutional, biographical, constrained, regional).
narrative_ontology:stakeholder_secondary_role(geneva_conventions_1949__security_maximization_reading, combatant_commanders, beneficiary).

% Designs and conducts the interrogations, receives the authorization that shields it from criminal exposure, and produces the intelligence product on which the necessity claim rests. Its craft identity and career advancement are bound up with the techniques' legitimacy; leaving means leaving the program, and the program's records are classified.
narrative_ontology:constraint_stakeholder(geneva_conventions_1949__security_maximization_reading, interrogation_workforce, beneficiary,
    organized, biographical, constrained, national).

% Receives the security the arrangement claims to produce and pays for it indirectly: fiscal cost, diplomatic exposure, the precedent risk to its own service members if reciprocity erodes, and the weakening of the legal restraints that would also protect it from its own state. It has no seat in the necessity determination and learns of it after the fact, if at all.
narrative_ontology:constraint_stakeholder(geneva_conventions_1949__security_maximization_reading, domestic_public, beneficiary,
    organized, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(geneva_conventions_1949__security_maximization_reading, domestic_public, payer).

% Held in administrative custody without charge or trial, often incommunicado, sometimes after being cleared for release by the state's own agencies yet left untransferable. The designation is made by the custodian, no forum compels release, and counsel access is restricted or classified. What flows from them is liberty, time, and health.
narrative_ontology:constraint_stakeholder(geneva_conventions_1949__security_maximization_reading, security_detainees, payer,
    powerless, biographical, trapped, national).

% Subjected to coercive techniques classified below the legal threshold of torture, in facilities whose location is not disclosed. The legal authorization is the only record of the conduct, and it is issued by the same authority that would have to prosecute it. What flows from them is bodily integrity, sleep, and the statements the program counts as intelligence.
narrative_ontology:constraint_stakeholder(geneva_conventions_1949__security_maximization_reading, interrogation_subjects, payer,
    powerless, biographical, trapped, local).

% Live where the strikes and ground operations occur. Their presence near a military objective is treated as a risk shifted onto them, either as shields whose protector is blamed or as an accepted collateral estimate in a calculation they never see and cannot contest. Displacement is possible but costly, and nowhere in the theater sits outside the estimate.
narrative_ontology:constraint_stakeholder(geneva_conventions_1949__security_maximization_reading, civilians_in_armed_conflict_zones, payer,
    powerless, biographical, constrained, regional).

% The treaty's designated impartial monitor. They request access to detainees, are granted it partially or not at all, and are bound to confidentiality, which keeps their findings out of the public record. They would testify to conditions and to the number of persons whose status is unresolved, but they are not in the conversation by design.
narrative_ontology:constraint_stakeholder(geneva_conventions_1949__security_maximization_reading, icrc_delegates, excluded,
    organized, generational, constrained, global).

% Take jurisdiction over detainees in episodic cases and are met with jurisdiction-stripping statutes, state-secrets invocations, and the argument that the necessity determination is committed to the political branches. They can more easily order that a process exist than change what the process produces. Their reach is real but partial.
narrative_ontology:constraint_stakeholder(geneva_conventions_1949__security_maximization_reading, domestic_habeas_courts, observer,
    institutional, generational, constrained, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(geneva_conventions_1949__security_maximization_reading, detaining_state_executive).
narrative_ontology:fixing_cost_class(geneva_conventions_1949__security_maximization_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Structures belligerent expectations so that captured personnel, medical workers, and envoys are recognized, protected, and exchanged; states reciprocally limit targets and treatment, coalitions share operating standards, and the same rules that restrain the state also protect its own captured soldiers. Even under this reading the reciprocal core is retained wherever it pays.
% TRANSFER_FUNCTION: Moves custody, time, and bodily risk away from the detaining state's population and forces and onto designated non-state persons and the civilians of the territories where it operates; in the other direction it moves intelligence, legal discretion, and political authority to the executive and its interrogation apparatus.
% ABSENT_VOICES: The detainees themselves, held incommunicado and sometimes cleared yet untransferable; the civilians of the affected territories, who have no seat in the security calculus; ICRC delegates, denied or supervised access; and the legal officers who resigned rather than sign the memos. They would argue that the necessity determinations are unfalsifiable and made by the party they benefit.
% DISAPPEARANCE_RATIONALE: If the reading vanished overnight, the military-commission and administrative-review apparatus would lose its legal premise, the unlawful-combatant designation would no longer hold detainees outside habeas, the interrogation program's authorization chain would collapse, and thousands of detentions would have to be charged, released, or moved into ordinary criminal or prisoner-of-war frameworks within weeks. Screening, transfer, and targeting practice would reorganize. The reciprocal protections would remain, which is why the military legal corps is a partial dissenter.
% FOUNDING_PROBLEM: The 1949 settlement regulated war between states with uniformed forces and reciprocal interests. After 2001, states confronted irregular, non-uniformed, non-state adversaries who do not reciprocate, and had to decide how far the Conventions constrain them while their own soldiers' protections still depend on reciprocity.
% FOUNDING_PROBLEM_CORROBORATION: The detaining state's executive and its legal advisers attest that the problem is live and the restraints unworkable. From outside the beneficiary set: ICRC studies and its detention accounts, the UN Special Rapporteur on torture, the Senate Armed Services and Senate Intelligence Committee reports, habeas judgments holding that statutory review and Common Article 3 apply, and military lawyers who withdrew from the interrogation process. These corroborate that asymmetric warfare created genuine legal gaps while disputing that the security-maximization reading solves them.
narrative_ontology:disappearance_verdict(geneva_conventions_1949__security_maximization_reading, world_rearranges).
narrative_ontology:founding_problem_status(geneva_conventions_1949__security_maximization_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(geneva_conventions_1949__security_maximization_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(geneva_conventions_1949__security_maximization_reading, 'none', 1).
narrative_ontology:epsilon_provenance(geneva_conventions_1949__security_maximization_reading, 0.78, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(geneva_conventions_1949__security_maximization_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(geneva_conventions_1949__security_maximization_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(geneva_conventions_1949__security_maximization_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is high (0.78) because the reading does not so much bound state violence as authorize its continuation against the treaty's text: what is taken is liberty, time, sleep, and bodily integrity from designated persons held without trial, plus the civilian risk shifted onto the populations of the conflict zone. Suppression (0.82) exceeds extractiveness because persistence depends on keeping alternative forums shut: jurisdiction-stripping, state-secrets invocations, classification of detention sites, restricted counsel access, and denied or supervised ICRC access. Theater (0.48) is substantial but not dominant: Article 5 tribunals, annual review boards, and military commissions perform adjudication while the designating authority keeps the substantive determination, and the boards released far fewer detainees than the state's own agencies cleared. Resistance (0.55) is real but institutionally bounded: habeas litigation, ICRC representations, congressional investigation, and dissent inside the military legal corps. Accessibility collapse (0.60): for the detainee alternatives nearly close (incommunicado custody, cleared-but-untransferable status), yet the legal alternative never disappears entirely, which is why the reading remains contested. The claimed type is tangled_rope because both halves are structurally required and both are present: a genuine reciprocal coordination core (prisoner-of-war status and exchange, medical neutrality, coalition interoperability) and an asymmetric extraction running through the same instrument. The cs drift_state records the reading's own reference frame: it takes the kernel to be a reciprocal state-warfare regime and observes that contemporary practice has drifted substantially from it toward asymmetric, non-state conflict, a drift its holders acknowledge openly and use as the argument for suspension.
 *
 * PERSPECTIVAL GAP:
 *   From the executive's seat the arrangement is coordination under an extraordinary threat: the treaty never anticipated non-state adversaries and the necessity determination is the only thing standing between the population and attack. From the detainee's seat the same structure is a custody regime in which no forum can compel release: the necessity determination is unreviewable, the designation is made by the custodian, and cleared status produces continued confinement rather than release. The military legal corps sits between, wanting the reciprocal protections for its own captured members and therefore reading the same necessity determination as a liability. The engine computes these divergences from power and exit; they are not authored classifications.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries sit near the beneficiary end: the executive lowest (arbitrage-grade exit lets it reinterpret, forum-shop, or reverse position at will), then the interrogation workforce, the domestic public, and the commanders who gain operational latitude while carrying constrained exit. Victims sit near the target end: detainees and interrogation subjects are trapped, which amplifies effective extraction, and civilians in theater are constrained rather than mobile. The ICRC is excluded rather than coordinated: its access is the object of the suppression, not a service the arrangement delivers. The courts sit near symmetric with constrained exit, neither collecting nor paying, their reach bounded by the statutes that constitute them.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem (regulating war against non-uniformed non-state adversaries) is real and live, but the arrangement's persistence is not explained by its success at solving it. The structure that would actually address the problem, individualized status determination with independent review, is precisely what the reading removes. Classifying as tangled_rope rather than snare matters: the reciprocal core is not theater, since the prisoner-of-war and medical protections still function for the detaining state's own people, so extraction is not the whole story. But the security claim is not the reason the arrangement persists either. It persists because the executive can change it and no one else can, and because the cost of fixing it falls on whoever would have to accept the claimed risk. That asymmetry, not the strength of the coordination, is what holds the arrangement in place.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_contest_geneva_1949,
    'Which reading of the Geneva Conventions kernel governs: security maximization, humanitarian ceiling, or conditional reciprocity?',
    'Track which interpretive premise states, courts, and treaty bodies actually apply across cases, and compare the resulting classification of each reading against the corpus.',
    'If the humanitarian ceiling reading governs, the same conduct becomes prohibited rather than suspended and the detaining state''s structural position changes; if conditional reciprocity governs, the restraint is bounded by adversary compliance rather than by a necessity determination made by the party it benefits.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_contest_geneva_1949, conceptual, 'This story is ONE reading of a contested kernel; the sibling readings would instantiate structurally different constraints from the same text.').

omega_variable(
    unlawful_combatant_category_stability,
    'Is the unlawful-combatant designation a determinate legal status with criteria, or a discretionary label that follows from the executive''s own determination?',
    'Compare the criteria applied in Article 5 tribunals with those applied in later administrative review boards, and test whether any detainee was ever released by the designating authority on the ground that the designation itself was wrong.',
    'If discretionary, the denial of prisoner-of-war status and habeas is not a classification error but an unreviewable executive act, and the civilian protections of the Fourth Convention would have had to be rebutted person by person rather than by category.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(unlawful_combatant_category_stability, empirical, 'Whether the unlawful-combatant category is a legal status or an executive label.').

omega_variable(
    coercion_intelligence_efficacy,
    'Does coercive interrogation produce reliable, non-substitutable intelligence compared with rapport-based interrogation?',
    'Compare the record review of interrogation products with rapport-based results on the same detainees, and check how many plots were independently corroborated and how many came from other sources.',
    'If coercion adds no reliable non-substitutable intelligence, the security justification fails on its own terms and the reading''s necessity premise is empirically empty rather than merely contested.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(coercion_intelligence_efficacy, empirical, 'Whether the security justification for coercive interrogation holds empirically.').

omega_variable(
    human_shield_complicity_threshold,
    'At what point does a civilian''s presence near a military objective convert them from protected person into a tolerated collateral cost, and who decides?',
    'Audit proportionality determinations in strike files: the estimated civilian casualty figures, the intelligence basis for the military advantage claimed, and whether anyone outside the targeting chain reviewed the determinations.',
    'If the determinations are unreviewable and the complicity threshold is set by the attacker, civilian immunity degrades from a constraint into a recording convention, and civilians become the largest victim class in the story.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(human_shield_complicity_threshold, conceptual, 'Where the line between protected civilian and collateral cost is drawn, and by whom.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(geneva_conventions_1949__security_maximization_reading, 0, 75).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(gene_tr_t0, geneva_conventions_1949__security_maximization_reading, theater_ratio, 0, 0.15).
narrative_ontology:measurement(gene_tr_t15, geneva_conventions_1949__security_maximization_reading, theater_ratio, 15, 0.2).
narrative_ontology:measurement(gene_tr_t30, geneva_conventions_1949__security_maximization_reading, theater_ratio, 30, 0.24).
narrative_ontology:measurement(gene_tr_t45, geneva_conventions_1949__security_maximization_reading, theater_ratio, 45, 0.3).
narrative_ontology:measurement(gene_tr_t60, geneva_conventions_1949__security_maximization_reading, theater_ratio, 60, 0.46).
narrative_ontology:measurement(gene_tr_t75, geneva_conventions_1949__security_maximization_reading, theater_ratio, 75, 0.48).

% Extraction over time
narrative_ontology:measurement(gene_be_t0, geneva_conventions_1949__security_maximization_reading, base_extractiveness, 0, 0.42).
narrative_ontology:measurement(gene_be_t15, geneva_conventions_1949__security_maximization_reading, base_extractiveness, 15, 0.48).
narrative_ontology:measurement(gene_be_t30, geneva_conventions_1949__security_maximization_reading, base_extractiveness, 30, 0.52).
narrative_ontology:measurement(gene_be_t45, geneva_conventions_1949__security_maximization_reading, base_extractiveness, 45, 0.58).
narrative_ontology:measurement(gene_be_t60, geneva_conventions_1949__security_maximization_reading, base_extractiveness, 60, 0.74).
narrative_ontology:measurement(gene_be_t75, geneva_conventions_1949__security_maximization_reading, base_extractiveness, 75, 0.78).

% Suppression requirement over time
narrative_ontology:measurement(gene_su_t0, geneva_conventions_1949__security_maximization_reading, suppression_requirement, 0, 0.45).
narrative_ontology:measurement(gene_su_t15, geneva_conventions_1949__security_maximization_reading, suppression_requirement, 15, 0.5).
narrative_ontology:measurement(gene_su_t30, geneva_conventions_1949__security_maximization_reading, suppression_requirement, 30, 0.55).
narrative_ontology:measurement(gene_su_t45, geneva_conventions_1949__security_maximization_reading, suppression_requirement, 45, 0.58).
narrative_ontology:measurement(gene_su_t60, geneva_conventions_1949__security_maximization_reading, suppression_requirement, 60, 0.86).
narrative_ontology:measurement(gene_su_t75, geneva_conventions_1949__security_maximization_reading, suppression_requirement, 75, 0.82).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(geneva_conventions_1949__security_maximization_reading, enforcement_mechanism).

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
