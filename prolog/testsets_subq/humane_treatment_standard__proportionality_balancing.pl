% ============================================================================
% CONSTRAINT STORY: humane_treatment_standard__proportionality_balancing
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-10
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_humane_treatment_standard__proportionality_balancing, []).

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
 *   constraint_id: humane_treatment_standard__proportionality_balancing
 *   human_readable: Common Article 3 Humane Treatment Standard as Proportionality Balancing
 *   domain: international humanitarian law / state security / human rights
 *
 * SUMMARY:
 *   The humane treatment standard of Common Article 3 is a single legal text
 *   that different communities read as different constraints. This story
 *   instantiates one reading: proportionality balancing, on which the
 *   standard requires weighing detainee dignity against legitimate security
 *   needs, neither absolutely prohibiting harsh treatment nor granting
 *   unlimited discretion. The arrangement under contest is the actual
 *   detention-and-review apparatus administered under this standard: military
 *   interrogation governed by legal review, habeas-style challenge before
 *   courts and review boards, and the states that set conditions of
 *   confinement. This reading's structural signature is that courts become
 *   gatekeepers and permissibility is decided case by case, which moderates
 *   the constraint on interrogators while giving them procedural cover. The
 *   sibling readings (absolute_prohibition, contextual_necessity) are
 *   separate constraints with their own extractiveness, victim sets, and
 *   types; they are linked by network edges, not folded into this story.
 *
 * KEY AGENTS:
 *   - security_detainees: Primary target (powerless/trapped) - the only seat on which the arrangement's costs actually land
 *   - detaining_state_security_apparatus: Agenda setter and beneficiary (institutional/arbitrage) - sets conditions, controls the record, collects the latitude
 *   - military_interrogators: Dual seat (organized/constrained) - procedurally bound and substantively shielded by the same standard
 *   - review_courts_and_tribunals: Agenda setter (institutional/constrained) - the gatekeepers this reading installs, deciding largely on the detaining power's record
 *   - detainee_legal_counsel: Excluded (moderate/constrained) - present in form, absent from the decisive weighing
 *   - icrc_delegates: Analytical observer (organized/constrained) - access without standing
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(humane_treatment_standard__proportionality_balancing, 0.46).
domain_priors:suppression_score(humane_treatment_standard__proportionality_balancing, 0.58).
domain_priors:theater_ratio(humane_treatment_standard__proportionality_balancing, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(humane_treatment_standard__proportionality_balancing, extractiveness, 0.46).
narrative_ontology:constraint_metric(humane_treatment_standard__proportionality_balancing, suppression_requirement, 0.58).
narrative_ontology:constraint_metric(humane_treatment_standard__proportionality_balancing, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(humane_treatment_standard__proportionality_balancing, accessibility_collapse, 0.42).
narrative_ontology:constraint_metric(humane_treatment_standard__proportionality_balancing, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(humane_treatment_standard__proportionality_balancing, tangled_rope).
narrative_ontology:human_readable(humane_treatment_standard__proportionality_balancing, "Common Article 3 Humane Treatment Standard as Proportionality Balancing").
narrative_ontology:topic_domain(humane_treatment_standard__proportionality_balancing, "international humanitarian law / state security / human rights").

domain_priors:requires_active_enforcement(humane_treatment_standard__proportionality_balancing).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(humane_treatment_standard__proportionality_balancing, 'cee7d4f3-b6d8-4ff8-a588-0fb9d7cb6c8b').
narrative_ontology:cs_kernel_codification('cee7d4f3-b6d8-4ff8-a588-0fb9d7cb6c8b', fixed_text).
narrative_ontology:cs_authority_grounding('cee7d4f3-b6d8-4ff8-a588-0fb9d7cb6c8b', lineage).
narrative_ontology:cs_interpretation_layer_present('cee7d4f3-b6d8-4ff8-a588-0fb9d7cb6c8b').
narrative_ontology:cs_reading_relation('cee7d4f3-b6d8-4ff8-a588-0fb9d7cb6c8b', humane_treatment_standard__absolute_prohibition, forecloses).
narrative_ontology:cs_reading_relation('cee7d4f3-b6d8-4ff8-a588-0fb9d7cb6c8b', humane_treatment_standard__contextual_necessity, influences).
narrative_ontology:cs_axiom('cee7d4f3-b6d8-4ff8-a588-0fb9d7cb6c8b', foundational, graduated_dignity_protection).
narrative_ontology:cs_axiom_status(graduated_dignity_protection, holdable).
narrative_ontology:cs_axiom_grounding('cee7d4f3-b6d8-4ff8-a588-0fb9d7cb6c8b', graduated_dignity_protection, deontological).
narrative_ontology:cs_axiom('cee7d4f3-b6d8-4ff8-a588-0fb9d7cb6c8b', foundational, judicial_proportionality_gatekeeping).
narrative_ontology:cs_axiom_status(judicial_proportionality_gatekeeping, holdable).
narrative_ontology:cs_axiom_grounding('cee7d4f3-b6d8-4ff8-a588-0fb9d7cb6c8b', judicial_proportionality_gatekeeping, conventional).
narrative_ontology:cs_reference_frame('cee7d4f3-b6d8-4ff8-a588-0fb9d7cb6c8b', judicially_supervised_proportionality).
narrative_ontology:cs_drift_state('cee7d4f3-b6d8-4ff8-a588-0fb9d7cb6c8b', contemporary_security_deference_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('cee7d4f3-b6d8-4ff8-a588-0fb9d7cb6c8b', '').
narrative_ontology:cs_kernel_id(humane_treatment_standard__proportionality_balancing, humane_treatment_standard).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(humane_treatment_standard__proportionality_balancing, detaining_state_security_apparatus).
narrative_ontology:constraint_beneficiary(humane_treatment_standard__proportionality_balancing, military_interrogators).
narrative_ontology:constraint_victim(humane_treatment_standard__proportionality_balancing, security_detainees).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(humane_treatment_standard__proportionality_balancing, military_interrogators).
narrative_ontology:constraint_vindicates(humane_treatment_standard__proportionality_balancing, judicial_proportionality_review_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers detention and interrogation policy, invokes the balancing standard in litigation, and controls the classified record on which the balance is struck. It collects the discretionary latitude the standard leaves open and bears international criticism and litigation risk in return. Its exit is arbitrage: it can shift detainees, forums, and legal characterizations toward whichever jurisdiction's balance is more favorable.
narrative_ontology:constraint_stakeholder(humane_treatment_standard__proportionality_balancing, detaining_state_security_apparatus, agenda_setter,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(humane_treatment_standard__proportionality_balancing, detaining_state_security_apparatus, beneficiary).

% Hear challenges to detention and treatment, apply the proportionality framework, and decide what weight dignity receives against asserted security needs. They are the gatekeepers this reading installs, yet they decide on a record largely produced by the detaining power and frequently defer to it. They neither collect the gains nor bear the confinement, but their legitimacy rises or falls with how the balance is received.
narrative_ontology:constraint_stakeholder(humane_treatment_standard__proportionality_balancing, review_courts_and_tribunals, agenda_setter,
    institutional, generational, constrained, national).

% Conduct interrogation under legal review: they must document techniques, seek authorization, and risk liability if the balance is later struck against them. The same standard gives them lawful cover for the latitude it permits. They are procedurally constrained and substantively shielded at once, and their exposure is decided long after the interrogation ends.
narrative_ontology:constraint_stakeholder(humane_treatment_standard__proportionality_balancing, military_interrogators, payer,
    organized, immediate, constrained, national).
narrative_ontology:stakeholder_secondary_role(humane_treatment_standard__proportionality_balancing, military_interrogators, beneficiary).

% Are held and subjected to treatment whose permissibility is decided by a balance they cannot attend. They have no access to the classified evidence, limited counsel in the decisive proceedings, and no exit from the arrangement being weighed. Their dignity is one of the two quantities in the balance, and they are the only party for whom the outcome is not a policy preference but a condition of life.
narrative_ontology:constraint_stakeholder(humane_treatment_standard__proportionality_balancing, security_detainees, payer,
    powerless, biographical, trapped, national).

% Represent detainees in proceedings where the controlling evidence is withheld. They can file, argue, and appeal, but cannot see or test the security justification that carries most of the weight. They would argue for a floor rather than a balance, and they are kept out of the room where the balance is actually struck.
narrative_ontology:constraint_stakeholder(humane_treatment_standard__proportionality_balancing, detainee_legal_counsel, excluded,
    moderate, biographical, constrained, national).

% Visit places of detention, observe conditions, and report confidentially to the detaining power. They have access without standing: they can observe and object but cannot convert an observation into a legal claim or a remedy. Their leverage is the state's willingness to keep them admitted, which is why they speak quietly and why their silence is not consent.
narrative_ontology:constraint_stakeholder(humane_treatment_standard__proportionality_balancing, icrc_delegates, observer,
    organized, generational, constrained, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(humane_treatment_standard__proportionality_balancing, detaining_state_security_apparatus).
narrative_ontology:fixing_cost_class(humane_treatment_standard__proportionality_balancing, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared, administrable metric for resolving treatment disputes across legal systems with different security conditions, letting military lawyers, courts, and states agree on a procedure for deciding permissibility without first agreeing on absolute rules.
% TRANSFER_FUNCTION: Moves decisional authority over treatment permissibility from categorical legal rules into case-by-case adjudication, transferring discretionary latitude to security organs and reviewing courts while transferring the risk of harsh treatment onto the persons confined.
% ABSENT_VOICES: Detainees themselves are absent from the decisive proceedings: they cannot see or contest the classified record on which the balance turns and do not sit where the weights are set. Defence counsel and the ICRC are structurally outside the adjudication, and both would argue for a floor rather than a balance.
% DISAPPEARANCE_RATIONALE: Without the balancing standard and the review apparatus built around it, detention would revert either to categorical prohibition (which security organs resist in practice) or to unchecked discretion (which courts would have no metric to review). Military legal doctrine, review-board practice, and a large body of judicial decisions are organized around the balance.
% FOUNDING_PROBLEM: The 1949 drafting problem: states would not accept a common standard for internal armed conflict that criminalized ordinary military practice, while humanitarian drafters would not accept silence. A minimum standard broad enough to be ratified yet concrete enough to constrain was the compromise sought.
% FOUNDING_PROBLEM_CORROBORATION: The ICRC commentary tradition and human rights treaty bodies attest that the original problem (a floor in non-international conflict) remains live; many states and military legal experts attest that it is sufficiently solved and further constraint unnecessary. No party outside the benefiting set attests that the balancing reading alone resolves it.
narrative_ontology:disappearance_verdict(humane_treatment_standard__proportionality_balancing, world_rearranges).
narrative_ontology:founding_problem_status(humane_treatment_standard__proportionality_balancing, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(humane_treatment_standard__proportionality_balancing, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(humane_treatment_standard__proportionality_balancing, 'none', 1).
narrative_ontology:epsilon_provenance(humane_treatment_standard__proportionality_balancing, 0.46, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(humane_treatment_standard__proportionality_balancing_tests).
:- end_tests(humane_treatment_standard__proportionality_balancing_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Claimed type tangled_rope. The standard does real coordination work: it is the shared metric military lawyers, courts, and states use to resolve treatment disputes without agreeing on absolutes. The same structure extracts asymmetrically: the persons whose dignity is weighed have no seat at the weighing, no access to the classified record, and no exit. Both structural gates are satisfied by declaration, not by metric tuning. Metrics are authored independently of the claim. Extractiveness 0.46 is moderate because the standard genuinely limits state conduct while authorizing treatment an absolute floor would bar, and the authorization is the operative fact for people confined. Suppression 0.58 is not coercion by the standard itself but the closure it sits inside: classified evidence, absent counsel in decisive proceedings, and no viable legal alternative for a detainee contesting treatment. Accessibility_collapse 0.42 is comparatively low because rival readings remain legally live; resistance 0.55 reflects real opposition from both interrogators resisting constraint and detainee advocates resisting the balance. Theater_ratio 0.45: roughly half the procedural review is performative - adversarial forms run over a record the detainee cannot see, with deference doing most of the work. The temporal series uses one shared grid (t = 0, 10, ..., 70) for all three tracked metrics so no metric is sampled on a foreign grid. Base extractiveness and theater rise as the review apparatus matures and learns to defer. suppression_requirement is tracked because the enforcement picture is genuinely dynamic: after a period of expanding review, post-2001 detention and classification practice hardened the standard's suppressive face. Terminal points equal the scalar base_properties values.
 *
 * PERSPECTIVAL GAP:
 *   From the agenda-setter seat the standard is a coordination achievement: a state can interrogate within a legal framework and be reviewed rather than condemned. From the detainee seat the same structure is the machinery that converts their dignity into an input - a factor with a weight - while leaving them without standing to contest the weight. From the courts' seat the standard is burden and shield at once: they must give reasons, but reasons can be given for deference. The engine computes these seat divergences from power, exit, and beneficiary/victim position; the story does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   detaining_state_security_apparatus is the structural beneficiary: it sets conditions, controls the record, and collects the discretionary latitude the standard leaves open, so its directionality sits near the beneficiary end despite holding the agenda-setter role. military_interrogators are dual - constrained by review (target-side) and shielded by lawful authorization (beneficiary-side) - which is why they appear both as a beneficiary group and as a payer seat; their d is near symmetric. security_detainees are clean targets: powerless, trapped, biographical horizon, and the only seat carrying the actual cost, so d sits near the full-target end. review_courts_and_tribunals sit near the middle: they bear the legitimacy cost of the balance while ratifying its outputs, and their exit is analytical rather than practical. detainee_legal_counsel are excluded rather than extracted from; their exclusion is itself part of the suppression. icrc_delegates have access without adjudicative standing, so they observe and bear constraint without collecting or paying in the legal sense.
 *
 * MANDATROPHY ANALYSIS:
 *   The risk here is mislabeling in both directions. Read as pure coordination the standard looks benign: everyone agrees on a metric and nobody is coerced. Read as pure extraction it looks like cover: the coordination story pure pretext and exits deliberately closed. Tangled rope holds the middle because the coordination is real (states are constrained, courts sometimes find violations) and the extraction is real (costs concentrate on people who cannot exit or object). Which way it tips is recorded as an omega rather than settled by authoring. The kernel decomposition matters: if a categorical floor were later established, this reading would collapse toward absolute_prohibition and the extraction verdict would change; if necessity were held to override, it would collapse toward contextual_necessity and the coordination story would thin.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_indeterminacy,
    'This constraint is one reading of the humane_treatment_standard kernel: does the standard''s margin of appreciation have a categorical floor, or is it fully balanceable against security?',
    'Compare the emitted constraints of the sibling readings (absolute_prohibition, contextual_necessity, proportionality_balancing) over the same case set: identify which treatment practices each permits that the others forbid.',
    'If a categorical floor exists, this reading collapses toward absolute_prohibition and the permitted-treatment set narrows sharply, raising effective extractiveness for detainees subjected to any harsh treatment. If no floor exists, it collapses toward contextual_necessity and the victim set narrows to detainees subjected to treatment beyond even a necessity justification.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(kernel_reading_indeterminacy, conceptual, 'One reading of the humane_treatment_standard kernel; sibling readings relocate where the disagreement sits.').

omega_variable(
    balancing_metric_determinacy,
    'Does proportionality balancing supply a determinate metric for weighing dignity against security, or does it reduce to judicial deference to the state''s own security determination?',
    'Measure the rate at which reviewing bodies accept the asserted security justification against the rate at which they independently re-weigh it, across comparable jurisdictions and case classes.',
    'If balancing collapses into deference, the constraint''s effective extractiveness is higher than the scalar suggests and the courts'' gatekeeping role is largely theatrical; if it is determinate, the tangled_rope reading is reinforced and the victim set is bounded by adjudicated outcomes.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(balancing_metric_determinacy, empirical, 'Whether proportionality review has an independent metric or is deference in procedural dress.').

omega_variable(
    suppression_mechanism_ambiguity,
    'Is the suppression experienced by detainees structural (classification, absent counsel, confinement conditions) or internalized (the sense that their account will not be credited or that their treatment is deserved)?',
    'Post-release trajectories and interviews: if suppression persists after the legal mechanism is removed or the detainee is vindicated, reclassify as partially internalized.',
    'If internalized, effective suppression exceeds the structural measure and the detainee seat''s directionality moves nearer the full-target end, since they carry the suppression out with them.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(suppression_mechanism_ambiguity, empirical, 'Structural vs. internalized suppression in the detainee experience.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(humane_treatment_standard__proportionality_balancing, 0, 70).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(huma_tr_t0, humane_treatment_standard__proportionality_balancing, theater_ratio, 0, 0.15).
narrative_ontology:measurement(huma_tr_t10, humane_treatment_standard__proportionality_balancing, theater_ratio, 10, 0.2).
narrative_ontology:measurement(huma_tr_t20, humane_treatment_standard__proportionality_balancing, theater_ratio, 20, 0.25).
narrative_ontology:measurement(huma_tr_t30, humane_treatment_standard__proportionality_balancing, theater_ratio, 30, 0.3).
narrative_ontology:measurement(huma_tr_t40, humane_treatment_standard__proportionality_balancing, theater_ratio, 40, 0.35).
narrative_ontology:measurement(huma_tr_t50, humane_treatment_standard__proportionality_balancing, theater_ratio, 50, 0.4).
narrative_ontology:measurement(huma_tr_t60, humane_treatment_standard__proportionality_balancing, theater_ratio, 60, 0.43).
narrative_ontology:measurement(huma_tr_t70, humane_treatment_standard__proportionality_balancing, theater_ratio, 70, 0.45).

% Extraction over time
narrative_ontology:measurement(huma_be_t0, humane_treatment_standard__proportionality_balancing, base_extractiveness, 0, 0.28).
narrative_ontology:measurement(huma_be_t10, humane_treatment_standard__proportionality_balancing, base_extractiveness, 10, 0.31).
narrative_ontology:measurement(huma_be_t20, humane_treatment_standard__proportionality_balancing, base_extractiveness, 20, 0.35).
narrative_ontology:measurement(huma_be_t30, humane_treatment_standard__proportionality_balancing, base_extractiveness, 30, 0.38).
narrative_ontology:measurement(huma_be_t40, humane_treatment_standard__proportionality_balancing, base_extractiveness, 40, 0.41).
narrative_ontology:measurement(huma_be_t50, humane_treatment_standard__proportionality_balancing, base_extractiveness, 50, 0.44).
narrative_ontology:measurement(huma_be_t60, humane_treatment_standard__proportionality_balancing, base_extractiveness, 60, 0.46).
narrative_ontology:measurement(huma_be_t70, humane_treatment_standard__proportionality_balancing, base_extractiveness, 70, 0.46).

% Suppression requirement over time
narrative_ontology:measurement(huma_su_t0, humane_treatment_standard__proportionality_balancing, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(huma_su_t10, humane_treatment_standard__proportionality_balancing, suppression_requirement, 10, 0.35).
narrative_ontology:measurement(huma_su_t20, humane_treatment_standard__proportionality_balancing, suppression_requirement, 20, 0.4).
narrative_ontology:measurement(huma_su_t30, humane_treatment_standard__proportionality_balancing, suppression_requirement, 30, 0.45).
narrative_ontology:measurement(huma_su_t40, humane_treatment_standard__proportionality_balancing, suppression_requirement, 40, 0.5).
narrative_ontology:measurement(huma_su_t50, humane_treatment_standard__proportionality_balancing, suppression_requirement, 50, 0.54).
narrative_ontology:measurement(huma_su_t60, humane_treatment_standard__proportionality_balancing, suppression_requirement, 60, 0.57).
narrative_ontology:measurement(huma_su_t70, humane_treatment_standard__proportionality_balancing, suppression_requirement, 70, 0.58).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(humane_treatment_standard__proportionality_balancing, enforcement_mechanism).
narrative_ontology:affects_constraint(humane_treatment_standard__proportionality_balancing, humane_treatment_standard__absolute_prohibition).
narrative_ontology:affects_constraint(humane_treatment_standard__proportionality_balancing, humane_treatment_standard__contextual_necessity).

% DUAL FORMULATION NOTE:
% Constraint family decomposition of the humane_treatment_standard kernel. The three readings share a referent (the Common Article 3 standard as administered) but not an extractiveness value or a victim set: absolute_prohibition treats any harsh treatment as barred, contextual_necessity treats security as overriding, and proportionality_balancing treats permissibility as an adjudicated weight. Under the epsilon-invariance principle they are separate constraints rather than one constraint with a measurement parameter, so each is authored as its own story and linked here.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
