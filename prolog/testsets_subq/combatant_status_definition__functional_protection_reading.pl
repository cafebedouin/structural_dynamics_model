% ============================================================================
% CONSTRAINT STORY: combatant_status_definition__functional_protection_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_combatant_status_definition__functional_protection_reading, []).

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
 *   constraint_id: combatant_status_definition__functional_protection_reading
 *   human_readable: Combatant Status Determination as Protection Gate (Functional Protection Reading)
 *   domain: legal/international-humanitarian-law
 *
 * SUMMARY:
 *   Armed conflict produces captured people, and the law governing their
 *   treatment has long sorted them by status: prisoner of war, protected
 *   civilian, or fighter outside the privileged tiers. The
 *   functional-protection reading of that status definition holds that the
 *   sorting cannot decide whether a person receives the minimum protections
 *   of Common Article 3: humane treatment, no torture or outrages on personal
 *   dignity, and no sentence without fair trial. On this reading the status
 *   apparatus remains real and administratively necessary for targeting,
 *   exchange, and the regulation of detention, but it is not a protection
 *   gate. This story models the arrangement under contest as it operates in
 *   contemporary practice: a status-determination machinery run by detaining
 *   powers, delivering differential benefits to recognized prisoners of war
 *   and differential burdens to those classified outside the tiers. Legal
 *   landmarks since 2001 include the holding that Common Article 3 applies to
 *   the conflict with a non-state armed group, the restoration of habeas
 *   corpus to detainees held offshore, and the layer of combatant-status
 *   tribunals, administrative review boards, and periodic review boards built
 *   alongside them; a residual population has nevertheless been held for more
 *   than two decades without charge. The interval runs from 0 (2001, the
 *   start of the post-attack detention regime) to 24 (2025), and the
 *   measurements trace the legalization of process against the persistence of
 *   indefinite custody for those without recognized status.
 *
 * KEY AGENTS:
 *   - detaining_powers: agenda setter and primary collector (institutional/arbitrage) â administers status determination, receives custody, intelligence, and forum choice
 *   - state_military_pows: status beneficiary (powerless/constrained) â receives protected status and exchange eligibility while detained
 *   - non_state_actor_detainees: primary target (powerless/trapped) â bears indefinite detention and the thinnest process
 *   - civilian_internees: secondary target (powerless/constrained) â bears security internment with slow administrative review
 *   - review_courts: institutional administrator (institutional/constrained) â sets evidentiary and procedural standards, can order release, often defers
 *   - icrc: constrained observer (institutional/constrained) â monitors treatment under confidentiality, cannot adjudicate or release
 *   - detainee_families: excluded voice (powerless/trapped) â no standing in status determinations, carries the costs of opacity
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(combatant_status_definition__functional_protection_reading, 0.52).
domain_priors:suppression_score(combatant_status_definition__functional_protection_reading, 0.7).
domain_priors:theater_ratio(combatant_status_definition__functional_protection_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(combatant_status_definition__functional_protection_reading, extractiveness, 0.52).
narrative_ontology:constraint_metric(combatant_status_definition__functional_protection_reading, suppression_requirement, 0.7).
narrative_ontology:constraint_metric(combatant_status_definition__functional_protection_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(combatant_status_definition__functional_protection_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(combatant_status_definition__functional_protection_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(combatant_status_definition__functional_protection_reading, tangled_rope).
narrative_ontology:human_readable(combatant_status_definition__functional_protection_reading, "Combatant Status Determination as Protection Gate (Functional Protection Reading)").
narrative_ontology:topic_domain(combatant_status_definition__functional_protection_reading, "legal/international-humanitarian-law").

domain_priors:requires_active_enforcement(combatant_status_definition__functional_protection_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(combatant_status_definition__functional_protection_reading, 'fe212a0f-a8a4-48cf-8a0e-974bd251ceb9').
narrative_ontology:cs_kernel_codification('fe212a0f-a8a4-48cf-8a0e-974bd251ceb9', fixed_text).
narrative_ontology:cs_authority_grounding('fe212a0f-a8a4-48cf-8a0e-974bd251ceb9', lineage).
narrative_ontology:cs_interpretation_layer_present('fe212a0f-a8a4-48cf-8a0e-974bd251ceb9').
narrative_ontology:cs_reading_relation('fe212a0f-a8a4-48cf-8a0e-974bd251ceb9', combatant_status_definition__state_centric_reading, influences).
narrative_ontology:cs_reading_relation('fe212a0f-a8a4-48cf-8a0e-974bd251ceb9', combatant_status_definition__national_liberation_reading, coexists_with).
narrative_ontology:cs_axiom('fe212a0f-a8a4-48cf-8a0e-974bd251ceb9', foundational, protection_is_status_independent).
narrative_ontology:cs_axiom_status(protection_is_status_independent, holdable).
narrative_ontology:cs_axiom_grounding('fe212a0f-a8a4-48cf-8a0e-974bd251ceb9', protection_is_status_independent, deontological).
narrative_ontology:cs_axiom('fe212a0f-a8a4-48cf-8a0e-974bd251ceb9', secondary, minimum_yardstick_admits_no_status_exception).
narrative_ontology:cs_axiom_status(minimum_yardstick_admits_no_status_exception, holdable).
narrative_ontology:cs_axiom_grounding('fe212a0f-a8a4-48cf-8a0e-974bd251ceb9', minimum_yardstick_admits_no_status_exception, conventional).
narrative_ontology:cs_reference_frame('fe212a0f-a8a4-48cf-8a0e-974bd251ceb9', common_denominator_protection_floor).
narrative_ontology:cs_drift_state('fe212a0f-a8a4-48cf-8a0e-974bd251ceb9', contemporary_counterterrorism_detention, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('fe212a0f-a8a4-48cf-8a0e-974bd251ceb9', '').
narrative_ontology:cs_kernel_id(combatant_status_definition__functional_protection_reading, combatant_status_definition).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(combatant_status_definition__functional_protection_reading, detaining_powers).
narrative_ontology:constraint_beneficiary(combatant_status_definition__functional_protection_reading, state_military_pows).
narrative_ontology:constraint_victim(combatant_status_definition__functional_protection_reading, non_state_actor_detainees).
narrative_ontology:constraint_victim(combatant_status_definition__functional_protection_reading, civilian_internees).
narrative_ontology:constraint_vindicates(combatant_status_definition__functional_protection_reading, common_article_three_minimum_yardstick).
narrative_ontology:constraint_vindicates(combatant_status_definition__functional_protection_reading, status_independent_humane_treatment_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% State governments and their military and intelligence services that hold persons captured in armed conflict and counterterrorism operations. They decide where a detainee is held (offshore facilities, third-country transfers, domestic military prisons), which legal framework applies (prisoner-of-war status, security internment, military commission, criminal charge), and what evidence the detainee may see. Custody yields intelligence, operational security, and relief from the ordinary criminal burden of proof, and they also bear litigation risk from domestic courts. Their room to maneuver is wide because they can shift the forum and the characterization.
narrative_ontology:constraint_stakeholder(combatant_status_definition__functional_protection_reading, detaining_powers, agenda_setter,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(combatant_status_definition__functional_protection_reading, detaining_powers, beneficiary).

% Soldiers of a state's armed forces captured by another state. Because their status is recognized, they receive prisoner-of-war protections: notice of capture, visits from the International Committee of the Red Cross, regulated conditions of internment, rank privileges, and the prospect of exchange or repatriation. They remain in custody and may wait out the whole conflict, but the status machinery works in their favor and their government negotiates on their behalf.
narrative_ontology:constraint_stakeholder(combatant_status_definition__functional_protection_reading, state_military_pows, beneficiary,
    powerless, biographical, constrained, global).

% Persons captured while fighting for non-state armed groups, or accused of doing so, and classified outside privileged combatant status. They may be held for years without charge on preventive grounds, face commissions with evidentiary rules they cannot inspect, have no exchange prospect because there is no counterpart state to trade with, and are the population for whom status determination most often decides whether a hearing happens at all. Release depends entirely on decisions made by those holding them.
narrative_ontology:constraint_stakeholder(combatant_status_definition__functional_protection_reading, non_state_actor_detainees, payer,
    powerless, biographical, trapped, global).

% Civilians held for imperative security reasons without criminal charge, typically in occupied or conflict-affected territory. Their internment is supposed to be reviewed periodically, but reviews are administrative, slow, and deferential to the detaining authority's security assessment. Families may not be told where they are held. Release is procedurally possible in a way it is not for the non-state fighter, but the path is opaque and long.
narrative_ontology:constraint_stakeholder(combatant_status_definition__functional_protection_reading, civilian_internees, payer,
    powerless, biographical, constrained, global).

% Domestic courts and military review bodies that decide whether detention is lawful and whether a status determination was made properly. They set evidentiary and procedural standards (counsel, disclosure, burden of proof) and can order release, but they also defer to the executive on security judgments and frequently limit review to procedure rather than the substance of the designation.
narrative_ontology:constraint_stakeholder(combatant_status_definition__functional_protection_reading, review_courts, agenda_setter,
    institutional, generational, constrained, national).

% The International Committee of the Red Cross, which visits detainees, registers them, and makes confidential representations to detaining authorities. Its access depends on consent and on keeping its findings confidential, so it can be expelled or restricted. It adjudicates nothing and releases no one; it documents treatment and presses for the baseline floor, and its findings stay largely out of public view by design.
narrative_ontology:constraint_stakeholder(combatant_status_definition__functional_protection_reading, icrc, observer,
    institutional, generational, constrained, global).

% Relatives of detainees, who have no standing in status determinations, receive little or no information about the basis of detention, and often learn of transfers, illness, or release last. They carry the economic and emotional costs of the custody and of the opacity, and can press their case only through lawyers, parliamentarians, or public campaigns that the status process is not obliged to answer.
narrative_ontology:constraint_stakeholder(combatant_status_definition__functional_protection_reading, detainee_families, excluded,
    powerless, biographical, trapped, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(combatant_status_definition__functional_protection_reading, detaining_powers).
narrative_ontology:fixing_cost_class(combatant_status_definition__functional_protection_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Supplies a shared, administrable classification of persons in armed conflict so that parties can distinguish lawful targets from protected persons, exchange and intern prisoners of war on reciprocal terms, and hold security internees inside a legal framework rather than at the discretion of the captor.
% TRANSFER_FUNCTION: Moves liberty, legal protection, and procedural access: custody, intelligence, and security from detainees to detaining powers; and, selectively back to detainees, status-contingent protections, access by the International Committee of the Red Cross, exchange eligibility, and review hearings.
% ABSENT_VOICES: Detainees themselves are frequently absent from the proceedings that decide their treatment, appearing without counsel, without notice of the evidence, or without standing at all; families are absent from every formal step; and the criminal-prosecution alternative is structurally absent wherever detention is justified as preventive rather than punitive. The excluded seats would argue that the process is outcome-predictive and that the gate is the sentence.
% DISAPPEARANCE_RATIONALE: If the status-determination apparatus vanished overnight, detaining powers would have to charge or release, prisoner exchange and repatriation would lose their legal machinery, the targeting distinction between combatants and civilians would lose its institutional anchor, and detention would migrate toward ordinary criminal process or toward unregulated custody. The seats would not simply disperse: their situations are defined by the classification.
% FOUNDING_PROBLEM: Armed conflict produces captured persons whose treatment requires a rule. Without one, capture invites reciprocal atrocity, surrender becomes irrational, and the wounded and captured have no claim but the captor's restraint.
% FOUNDING_PROBLEM_CORROBORATION: The International Committee of the Red Cross attests that the reciprocity and protection problem remains live and cites the Common Article 3 floor as its universal core; detainee counsel, treaty bodies, and human rights organizations attest that in non-international conflict and counterterrorism the reciprocity engine no longer runs and the arrangement persists as custodial administration; military legal advisers attest that exchange still works among states. The detaining powers' own account of the founding problem is inside the beneficiary set and is discounted accordingly.
narrative_ontology:disappearance_verdict(combatant_status_definition__functional_protection_reading, world_rearranges).
narrative_ontology:founding_problem_status(combatant_status_definition__functional_protection_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(combatant_status_definition__functional_protection_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(combatant_status_definition__functional_protection_reading, 'none', 1).
narrative_ontology:epsilon_provenance(combatant_status_definition__functional_protection_reading, 0.52, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(combatant_status_definition__functional_protection_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(combatant_status_definition__functional_protection_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(combatant_status_definition__functional_protection_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate rather than extreme (0.52) because the floor is legally operative: torture is prohibited absolutely and courts have held that Common Article 3 reaches non-state detainees, so the arrangement cannot be pure extraction at the level of declared law. What remains is delivery: protections are conditioned on status determinations that the detainee cannot effectively contest. Suppression is high (0.70) because custody itself removes exit and the proceedings that would test custody are run by the custodian. Theater is moderate (0.45): status tribunals, review boards, and habeas do real work for some detainees, while a substantial share of the process reproduces the executive's own designation with a presumption in its favor. Accessibility collapse (0.50) reflects that alternatives do exist (criminal charge, release, transfer to a prosecuting state, diplomatic channels, ICRC representations) but each is blocked by detaining-power discretion. Resistance (0.60) is substantial: detainee litigation, ICRC representations, treaty bodies, and military lawyers have repeatedly contested the gate. The temporal series rises from the initial executive-dominated period toward the legalized-but-still-indefinite present, with suppression peaking as the review apparatus hardened and then eroding slightly under judicial pressure.
 *
 * PERSPECTIVAL GAP:
 *   From the detaining power's seat the apparatus is a burdensome administrative requirement: it must classify, review, disclose, and justify, while the detainee's own account is untestable and the security stakes are immediate. From the non-state detainee's seat the same apparatus decides how many years pass before any hearing and which evidentiary rules apply. From the prisoner-of-war seat it is protective. From the civilian internee's seat it is slow and opaque but procedurally alive. From the excluded family's seat it is a wall with no door. The engine computes these divergences from role, power, and exit data; this story supplies the structure, not the verdict.
 *
 * DIRECTIONALITY LOGIC:
 *   Detaining powers collect custody, intelligence, and flexibility while choosing the forum (arbitrage exit), so they sit near the beneficiary end. State military prisoners collect status-contingent protections and are coordinated by reciprocity, so they sit beneficiary-side despite being in custody. Non-state detainees bear the extraction with no exit (trapped) and sit at the target end. Civilian internees bear it with a constrained but real review path, slightly less target-side. Review courts and the ICRC are not parties to the extraction: they neither collect nor pay, though the courts administer the process and the ICRC is constrained by consent. No per-power-atom override is authored because role, not power level, is what differentiates these seats; an override keyed to a power atom would smear across the powerless beneficiary and the powerless target alike.
 *
 * MANDATROPHY ANALYSIS:
 *   The claim is hybrid rather than pure extraction because the reciprocity function is real: states treat each other's captured soldiers under a shared rule, and that rule has demonstrably protected people who would otherwise be at their captor's mercy. But the same structure distributes protection by membership in the state club. In contemporary practice most detention occurs in non-international conflict and counterterrorism, where the reciprocity engine has no counterpart to run against. That is the mandatrophic margin: the apparatus keeps its enforcement capacity and its gainers while the coordinating function it was built for serves a shrinking share of the detained population. It is not classified as degraded performance because active enforcement, a concentrated beneficiary, and real costs remain: the arrangement is not merely ceremonial. Coalition power among the powerless seats is thin and indirect: detainees cannot organize, and their effective coalition is the proxy network of counsel, families, and the ICRC.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the kernel''s disagreement located: in who qualifies for combatant status, or in whether status gates the protection floor at all?',
    'Compare the three readings as separate constraints: if the functional-protection and state-centric readings diverge most sharply over non-state detainees while agreeing on prisoner-of-war treatment, the disagreement sits at the gate; if they diverge across every detained class, it is about qualification.',
    'If the disagreement is at the gate, adopting the state-centric reading would raise effective extraction for non-state detainees without altering prisoner-of-war protections, while adopting this reading would lower it toward the Common Article 3 floor for everyone.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Locates the kernel disagreement at the protection gate rather than at status qualification.').

omega_variable(
    ca3_floor_delivery_gap,
    'Is the Common Article 3 floor actually delivered to all detainees, or only declared in law?',
    'Compare detention-visit records, habeas and review-board outcomes, and treaty-body findings against the legal declaration that the floor applies universally.',
    'If declared but not delivered, the theater ratio should be read higher and extraction higher than the legal form suggests; if delivered, extraction attributed to this reading falls toward the floor.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(ca3_floor_delivery_gap, empirical, 'Whether universal declaration of the minimum floor matches universal delivery.').

omega_variable(
    status_gate_separability,
    'Is the protection tiering separable from the targeting and exchange functions the status distinction serves?',
    'Examine settings where status is undeterminable but protections apply (non-international armed conflict, coalition detention), and observe whether targeting regulation and exchange continue to function.',
    'If separable, the tiering''s extraction is surplus over a genuine coordination function and the detainee seats approach pure extraction; if inseparable, part of the cost is the price of administering armed conflict at all.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(status_gate_separability, conceptual, 'Whether the coordination function and the protection gate can come apart.').

omega_variable(
    reciprocity_beneficiary_scope,
    'Does the reciprocity function benefit detainees generally, or only those whose states can negotiate for them?',
    'Compare exchange and repatriation rates for state soldiers against release rates for non-state detainees held in the same conflicts.',
    'If the benefit is confined to state soldiers, the status regime is a coordination club of states and the extraction from outsiders is structural rather than incidental.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(reciprocity_beneficiary_scope, empirical, 'Whether reciprocity benefits flow to all detainees or only to those with a negotiating state.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(combatant_status_definition__functional_protection_reading, 0, 24).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(comb_tr_t0, combatant_status_definition__functional_protection_reading, theater_ratio, 0, 0.26).
narrative_ontology:measurement(comb_tr_t4, combatant_status_definition__functional_protection_reading, theater_ratio, 4, 0.33).
narrative_ontology:measurement(comb_tr_t8, combatant_status_definition__functional_protection_reading, theater_ratio, 8, 0.41).
narrative_ontology:measurement(comb_tr_t12, combatant_status_definition__functional_protection_reading, theater_ratio, 12, 0.46).
narrative_ontology:measurement(comb_tr_t16, combatant_status_definition__functional_protection_reading, theater_ratio, 16, 0.47).
narrative_ontology:measurement(comb_tr_t20, combatant_status_definition__functional_protection_reading, theater_ratio, 20, 0.45).
narrative_ontology:measurement(comb_tr_t24, combatant_status_definition__functional_protection_reading, theater_ratio, 24, 0.45).

% Extraction over time
narrative_ontology:measurement(comb_be_t0, combatant_status_definition__functional_protection_reading, base_extractiveness, 0, 0.4).
narrative_ontology:measurement(comb_be_t4, combatant_status_definition__functional_protection_reading, base_extractiveness, 4, 0.46).
narrative_ontology:measurement(comb_be_t8, combatant_status_definition__functional_protection_reading, base_extractiveness, 8, 0.5).
narrative_ontology:measurement(comb_be_t12, combatant_status_definition__functional_protection_reading, base_extractiveness, 12, 0.52).
narrative_ontology:measurement(comb_be_t16, combatant_status_definition__functional_protection_reading, base_extractiveness, 16, 0.53).
narrative_ontology:measurement(comb_be_t20, combatant_status_definition__functional_protection_reading, base_extractiveness, 20, 0.52).
narrative_ontology:measurement(comb_be_t24, combatant_status_definition__functional_protection_reading, base_extractiveness, 24, 0.52).

% Suppression requirement over time
narrative_ontology:measurement(comb_su_t0, combatant_status_definition__functional_protection_reading, suppression_requirement, 0, 0.55).
narrative_ontology:measurement(comb_su_t4, combatant_status_definition__functional_protection_reading, suppression_requirement, 4, 0.63).
narrative_ontology:measurement(comb_su_t8, combatant_status_definition__functional_protection_reading, suppression_requirement, 8, 0.69).
narrative_ontology:measurement(comb_su_t12, combatant_status_definition__functional_protection_reading, suppression_requirement, 12, 0.72).
narrative_ontology:measurement(comb_su_t16, combatant_status_definition__functional_protection_reading, suppression_requirement, 16, 0.72).
narrative_ontology:measurement(comb_su_t20, combatant_status_definition__functional_protection_reading, suppression_requirement, 20, 0.7).
narrative_ontology:measurement(comb_su_t24, combatant_status_definition__functional_protection_reading, suppression_requirement, 24, 0.7).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(combatant_status_definition__functional_protection_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(combatant_status_definition__functional_protection_reading, combatant_status_definition__state_centric_reading).
narrative_ontology:affects_constraint(combatant_status_definition__functional_protection_reading, combatant_status_definition__national_liberation_reading).

% DUAL FORMULATION NOTE:
% The three readings are one constraint family sharing the combatant_status_definition kernel. The edge to the state-centric reading is substantive: this reading removes the protection rationale from status and so pressures that reading's legitimacy conditions. The edge to the national-liberation reading records family membership rather than strict influence: extending who qualifies for status and denying that status gates protection can be held together, and each changes what the other is worth.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
