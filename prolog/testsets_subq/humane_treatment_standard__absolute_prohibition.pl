% ============================================================================
% CONSTRAINT STORY: humane_treatment_standard__absolute_prohibition
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_humane_treatment_standard__absolute_prohibition, []).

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
 *   constraint_id: humane_treatment_standard__absolute_prohibition
 *   human_readable: Common Article 3 Absolute Prohibition of Torture and Degrading Treatment
 *   domain: international_humanitarian_law/state_security/human_rights
 *
 * SUMMARY:
 *   Common Article 3 of the four Geneva Conventions (1949) sets a minimum
 *   standard for persons taking no active part in hostilities in conflicts
 *   not of an international character, prohibiting violence to life and
 *   person, torture, cruel treatment, outrages upon personal dignity, and
 *   humiliating and degrading treatment, and requiring that the wounded and
 *   sick be cared for. This constraint is the absolute_prohibition reading of
 *   the humane_treatment_standard kernel: the article's floor is
 *   non-derogable, and no security imperative, belligerent necessity, or
 *   emergency permits crossing it. The standing arrangement this story
 *   describes is the actual operation of that standard: a universally
 *   ratified, textually fixed restraint whose authoritative interpreters are
 *   many and whose enforcement is controlled by the parties that hold
 *   detainees. Extraction is authored as substantial because the detaining
 *   power decides in practice where the threshold sits for its own
 *   interrogators while invoking the standard's absoluteness for legitimacy;
 *   suppression is authored high because the arrangement persists through
 *   custody, classification, and secrecy rather than through the consent of
 *   those it governs. The claim and the metrics are authored independently:
 *   the reading holds that the floor genuinely coordinates reciprocal
 *   restraint and is not a mere extraction device, while the metric profile
 *   says the extraction riding on it is real and asymmetric.
 *
 * KEY AGENTS:
 *   - detaining_power_state: agenda-setter and secondary beneficiary (institutional / arbitrage) - administers the standard, holds custody, classifies status, captures the gains of interpretation
 *   - detainees_in_armed_conflict: named beneficiary (powerless / trapped) - the article's protected class, with no standing to enforce
 *   - persons_in_custody_lacking_recognized_status: primary target (powerless / trapped) - bears the extraction where classification discretion is widest
 *   - families_of_the_detained: target (powerless / trapped) - bears disappearance without standing
 *   - junior_interrogators_and_guards: target (moderate / constrained) - bears legal exposure at the point of application
 *   - icrc_delegates: observer (organized / constrained) - interprets and monitors, enforces nothing, depends on access
 *   - international_tribunals_and_treaty_bodies: agenda-setter (institutional / analytical) - sets interpretive standards without custody or compulsion
 *   - armed_non_state_groups: excluded (organized / trapped) - bound by the standard without a seat at its making
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(humane_treatment_standard__absolute_prohibition, 0.58).
domain_priors:suppression_score(humane_treatment_standard__absolute_prohibition, 0.7).
domain_priors:theater_ratio(humane_treatment_standard__absolute_prohibition, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(humane_treatment_standard__absolute_prohibition, extractiveness, 0.58).
narrative_ontology:constraint_metric(humane_treatment_standard__absolute_prohibition, suppression_requirement, 0.7).
narrative_ontology:constraint_metric(humane_treatment_standard__absolute_prohibition, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(humane_treatment_standard__absolute_prohibition, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(humane_treatment_standard__absolute_prohibition, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(humane_treatment_standard__absolute_prohibition, tangled_rope).
narrative_ontology:human_readable(humane_treatment_standard__absolute_prohibition, "Common Article 3 Absolute Prohibition of Torture and Degrading Treatment").
narrative_ontology:topic_domain(humane_treatment_standard__absolute_prohibition, "international_humanitarian_law/state_security/human_rights").

domain_priors:requires_active_enforcement(humane_treatment_standard__absolute_prohibition).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(humane_treatment_standard__absolute_prohibition, '9019288c-9a75-4939-aaac-64dee3f61e56').
narrative_ontology:cs_kernel_codification('9019288c-9a75-4939-aaac-64dee3f61e56', fixed_text).
narrative_ontology:cs_authority_grounding('9019288c-9a75-4939-aaac-64dee3f61e56', distributed).
narrative_ontology:cs_reading_relation('9019288c-9a75-4939-aaac-64dee3f61e56', humane_treatment_standard__contextual_necessity, forecloses).
narrative_ontology:cs_reading_relation('9019288c-9a75-4939-aaac-64dee3f61e56', humane_treatment_standard__proportionality_balancing, influences).
narrative_ontology:cs_axiom('9019288c-9a75-4939-aaac-64dee3f61e56', foundational, non_derogable_treatment_floor).
narrative_ontology:cs_axiom_status(non_derogable_treatment_floor, holdable).
narrative_ontology:cs_axiom_grounding('9019288c-9a75-4939-aaac-64dee3f61e56', non_derogable_treatment_floor, deontological).
narrative_ontology:cs_axiom('9019288c-9a75-4939-aaac-64dee3f61e56', foundational, detainee_personhood_not_status_contingent).
narrative_ontology:cs_axiom_status(detainee_personhood_not_status_contingent, holdable).
narrative_ontology:cs_axiom_grounding('9019288c-9a75-4939-aaac-64dee3f61e56', detainee_personhood_not_status_contingent, conventional).
narrative_ontology:cs_axiom('9019288c-9a75-4939-aaac-64dee3f61e56', secondary, no_security_exception_to_prohibited_treatment).
narrative_ontology:cs_axiom_status(no_security_exception_to_prohibited_treatment, holdable).
narrative_ontology:cs_axiom_grounding('9019288c-9a75-4939-aaac-64dee3f61e56', no_security_exception_to_prohibited_treatment, deontological).
narrative_ontology:cs_reference_frame('9019288c-9a75-4939-aaac-64dee3f61e56', non_derogable_humane_treatment_floor).
narrative_ontology:cs_drift_state('9019288c-9a75-4939-aaac-64dee3f61e56', post_counterterrorism_interrogation_era, gap(axiom_overriding, substantial, true)).
narrative_ontology:cs_created_at('9019288c-9a75-4939-aaac-64dee3f61e56', '').
narrative_ontology:cs_kernel_id(humane_treatment_standard__absolute_prohibition, humane_treatment_standard).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(humane_treatment_standard__absolute_prohibition, detainees_in_armed_conflict).
narrative_ontology:constraint_beneficiary(humane_treatment_standard__absolute_prohibition, detaining_power_state).
narrative_ontology:constraint_victim(humane_treatment_standard__absolute_prohibition, persons_in_custody_lacking_recognized_status).
narrative_ontology:constraint_victim(humane_treatment_standard__absolute_prohibition, families_of_the_detained).
narrative_ontology:constraint_victim(humane_treatment_standard__absolute_prohibition, junior_interrogators_and_guards).
narrative_ontology:constraint_vindicates(humane_treatment_standard__absolute_prohibition, elementary_considerations_of_humanity).
narrative_ontology:constraint_vindicates(humane_treatment_standard__absolute_prohibition, customary_status_of_common_article_three).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Holds custody of persons captured in the conflict, classifies their status, controls access to them, and gathers the evidence about what happened to them. It invokes the article's absolute standard to claim legitimacy and it also decides, in practice, where the threshold of prohibited treatment sits for its own interrogators. It collects the reciprocity benefit when its own personnel are captured, and it bears the constraint on its freedom of action.
narrative_ontology:constraint_stakeholder(humane_treatment_standard__absolute_prohibition, detaining_power_state, agenda_setter,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(humane_treatment_standard__absolute_prohibition, detaining_power_state, beneficiary).

% Persons who have laid down arms or are hors de combat - the article's named protected class. They receive the floor's protection when their status is recognized, but they have no standing to enforce it, depend on the captor for access to counsel and family, and experience the standard only through the captor's compliance.
narrative_ontology:constraint_stakeholder(humane_treatment_standard__absolute_prohibition, detainees_in_armed_conflict, beneficiary,
    powerless, immediate, trapped, local).

% Held outside the recognized categories - secret facilities, transferred to proxies, or classified as neither prisoner of war nor ordinary criminal. The protection is thinnest exactly where the captor's discretion to classify is widest. They bear confinement, interrogation, and disappearance without a forum to contest the status that determines their treatment.
narrative_ontology:constraint_stakeholder(humane_treatment_standard__absolute_prohibition, persons_in_custody_lacking_recognized_status, payer,
    powerless, immediate, trapped, global).

% Carry the cost of disappearance: no notice, no location, sometimes no body. They have standing in no jurisdiction that can compel the detaining power to disclose. Their situation is the constraint's cost at its most diffuse and most durable.
narrative_ontology:constraint_stakeholder(humane_treatment_standard__absolute_prohibition, families_of_the_detained, payer,
    powerless, biographical, trapped, local).

% Bound absolutely in their own conduct, and exposed to prosecution when policy authorizes techniques that later become unlawful. They carry the legal risk at the point of application while the officials who wrote the authorization are insulated by legal memoranda and command structure.
narrative_ontology:constraint_stakeholder(humane_treatment_standard__absolute_prohibition, junior_interrogators_and_guards, payer,
    moderate, biographical, constrained, national).

% Visit places of detention under confidentiality, interview detainees, and report to the detaining power. Their access depends on that power's consent and they cannot publish what they see without it. They interpret the standard and enforce nothing.
narrative_ontology:constraint_stakeholder(humane_treatment_standard__absolute_prohibition, icrc_delegates, observer,
    organized, generational, constrained, global).

% Adjudicate individual complaints and prosecutions - the Committee Against Torture, regional human rights courts, ad hoc tribunals. They can declare a treatment prohibited and convict perpetrators, but they hold no custody, have no access to detainees, and cannot compel a state to relinquish one. They set interpretive standards that states may accept or ignore.
narrative_ontology:constraint_stakeholder(humane_treatment_standard__absolute_prohibition, international_tribunals_and_treaty_bodies, agenda_setter,
    institutional, generational, analytical, global).

% Bound by the article as a matter of customary law but not seated at the treaty-making table. They argue the legal frame is applied to them selectively while state violations go unpunished, and their engagement with the legal frame risks counterterrorism designation. Their objection is not represented in the interpretive fora.
narrative_ontology:constraint_stakeholder(humane_treatment_standard__absolute_prohibition, armed_non_state_groups, excluded,
    organized, immediate, trapped, regional).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(humane_treatment_standard__absolute_prohibition, detaining_power_state).
narrative_ontology:fixing_cost_class(humane_treatment_standard__absolute_prohibition, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides one reciprocal, textually fixed standard of humane treatment that all parties to a non-international conflict can apply to captives without bargaining over status or ideology. It damps the reprisal-escalation spiral and gives third parties - courts, the ICRC, monitors - a common vocabulary for evaluating conduct.
% TRANSFER_FUNCTION: Moves restraint and discretion: from the detaining power's freedom of action toward the detainee's protected sphere, and back toward the power whenever it controls classification and evidence. It also moves legitimacy from the standard itself to whoever can credibly claim to be applying it.
% ABSENT_VOICES: Persons whose status is decided by their captor cannot speak in the fora that decide what counts as prohibited treatment; sub-state armed groups are bound without being seated; future detainees have no representative at all. Their objections are heard only through intermediaries - the ICRC, human rights organizations - that depend on state access.
% DISAPPEARANCE_RATIONALE: The article is the humanitarian-law baseline for detention in internal conflict and the vocabulary in which every party's conduct is evaluated. If it vanished, reciprocal restraint, the military doctrine built on it, and the residual protection for persons outside domestic legal reach would all have to be rebuilt elsewhere. The rearrangement would fall hardest on those already outside any forum.
% FOUNDING_PROBLEM: Internal armed conflict sat outside the prisoner-of-war regime: those captured in a civil war or insurgency had no status and no common standard, and states and insurgents alike treated them at will. The drafters aimed at a short minimum article applying to all parties in conflicts not of an international character, so that treatment of captives would have a floor independent of belligerency recognition or reciprocity.
% FOUNDING_PROBLEM_CORROBORATION: The ICRC - outside the benefiting parties - attests the problem persists by documenting the absence of a legal basis for detention in non-international conflicts and by continuing detention visits. Independent courts (the ICJ in Nicaragua, 1986; the ICTY in Tadic, 1995) corroborate the article's customary force while documenting the enforcement gap. States that hold detainees attest its liveness by insisting on the necessity of internment while declining a detention framework they do not administer.
narrative_ontology:disappearance_verdict(humane_treatment_standard__absolute_prohibition, world_rearranges).
narrative_ontology:founding_problem_status(humane_treatment_standard__absolute_prohibition, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(humane_treatment_standard__absolute_prohibition, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(humane_treatment_standard__absolute_prohibition, 'none', 1).
narrative_ontology:epsilon_provenance(humane_treatment_standard__absolute_prohibition, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(humane_treatment_standard__absolute_prohibition_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(humane_treatment_standard__absolute_prohibition, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(humane_treatment_standard__absolute_prohibition_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics. Extractiveness 0.58: the standard's operation transfers substantial discretion and cost; the detaining power both interprets and enforces it against itself, and the detention apparatus is maintained by coercion (custody, secrecy, classification) rather than consent. Suppression 0.70: persistence depends on the target's inability to contest status, on evidentiary control, and on refusal of independent access. Theater ratio 0.40: the humanitarian function is real (ICRC visits, prosecutions, doctrinal restraint), but a large share of compliance activity is performative - declarations of absoluteness coexisting with threshold redefinition. Accessibility collapse 0.45: alternatives (other readings, other fora, domestic remedies) remain partly available, which is why the prohibition does not function as natural law. Resistance 0.60: states resist the reading's implication that classification and evidence control must be given up. Measurements span one shared grid at t = 0, 6, 12, 18, 24, 30 (roughly 2.5 years per unit from 1949 to the present). The series rises through the Cold War and peaks at t = 24 (the post-9/11 interrogation regime: secret detention, enhanced interrogation, and the legal memoranda), then declines modestly as courts reaffirmed the article's application and treaty bodies consolidated; the decline is small because the structural features that produced the peak - custody, classification, evidentiary control - were not removed. Authority grounding is distributed: the text is fixed, but its authoritative interpreters are states, the ICRC, ad hoc tribunals, and regional courts, with no single adjudicator; the reading's claim to textual lineage does not create a centralized interpreter.
 *
 * PERSPECTIVAL GAP:
 *   The seats do not see the same constraint. From the detaining power's seat, the arrangement is reciprocal coordination it maintains at real cost, and interrogator exposure is a legal risk it manages. From the unclassified detainee's seat, the same structure is an extraction administered by the only party that decides what counts as prohibited, with no forum to contest the classification that determines everything. From the ICRC's seat it is a standard without enforcement, dependent on the goodwill of the party it monitors. From the tribunals' seat it is a norm with real force that states evade. The engine computes per-seat classifications from the structural data; this commentary does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiary side: detainees_in_armed_conflict (the floor's protection when status is recognized) and detaining_power_state (reciprocity for its own captured personnel, legitimacy from applying the standard). Target side: persons_in_custody_lacking_recognized_status (the extraction lands where classification discretion is widest), families_of_the_detained (disappearance), junior_interrogators_and_guards (legal exposure while policy authors are insulated). The detaining power is genuinely dual - it collects gains and is constrained - so its derived beneficiary position understates its target-ness. No directionality override is authored: overrides are keyed to power atoms, and an institutional override aimed at the state would equally capture the tribunals, which sit differently.
 *
 * MANDATROPHY ANALYSIS:
 *   The mislabeling this classification prevents: reading the prohibition as pure extraction (a fig leaf over state violence) or as pure coordination (a solved humanitarian problem). The structural data supports both at once - a real reciprocal standard (universal ratification, customary status corroborated by the ICJ and the ICTY, actual restraint in most detentions) and a real asymmetry (the custodial party interprets the standard against itself, and the cost falls on those it classifies). The mandatrophy question is whether the enforcement mandate has outlived its function. The function is live; the enforcement apparatus is what has atrophied, and it has atrophied in the direction of the party holding custody. That is why the claim is tangled_rope rather than snare: the coordination is not cover, but the extraction rides on it.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_scope,
    'This constraint is one reading of the humane_treatment_standard kernel. Where exactly do the sibling readings locate the boundary differently?',
    'Compare the compiled sibling constraint stories: the siblings move the boundary from the definitional question (what counts as prohibited treatment) to the justificatory question (whether security need can excuse it).',
    'If the disagreement is definitional, this reading and the proportionality reading may be operationally compatible; if it is justificatory, this reading forecloses the necessity reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_scope, conceptual, 'Locates the kernel disagreement between the absolute, necessity, and balancing readings.').

omega_variable(
    threshold_definition_vs_justification,
    'Does non-derogability bind the definition of prohibited treatment, or only the justification offered for it?',
    'Case-by-case analysis of whether severity assessments (duration of standing, stress positions, sensory deprivation, hooding) are treated as threshold determinations or as balancing exercises.',
    'If the threshold is itself weighed against security, the absolute reading collapses into proportionality at the margin while keeping absolute rhetoric.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(threshold_definition_vs_justification, conceptual, 'Whether absoluteness governs the threshold or only the excuse.').

omega_variable(
    interrogational_necessity_empirical,
    'Does coercion produce reliable intelligence that non-coercive methods cannot?',
    'Declassified interrogation records, comparative studies of intelligence yield, and the findings of the Senate Torture Report.',
    'If coercion yields no reliable marginal intelligence, the necessity exception has no instrumental basis and the contextual reading loses its empirical support; if it does, the absolute reading''s cost is concrete rather than merely formal.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(interrogational_necessity_empirical, empirical, 'The empirical premise behind any security exception.').

omega_variable(
    status_classification_discretion,
    'How much of the measured extraction is attributable to the detaining power''s discretion to classify status rather than to the prohibition''s own scope?',
    'Compare treatment outcomes across detainee categories (prisoner of war, criminal, security detainee, unprivileged) within one state and across states.',
    'If classification drives the asymmetry, remedies that expand standing and independent review matter more than re-declaring the absolute standard.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(status_classification_discretion, empirical, 'Whether the extraction rides on classification power.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(humane_treatment_standard__absolute_prohibition, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(huma_tr_t0, humane_treatment_standard__absolute_prohibition, theater_ratio, 0, 0.18).
narrative_ontology:measurement(huma_tr_t6, humane_treatment_standard__absolute_prohibition, theater_ratio, 6, 0.24).
narrative_ontology:measurement(huma_tr_t12, humane_treatment_standard__absolute_prohibition, theater_ratio, 12, 0.28).
narrative_ontology:measurement(huma_tr_t18, humane_treatment_standard__absolute_prohibition, theater_ratio, 18, 0.33).
narrative_ontology:measurement(huma_tr_t24, humane_treatment_standard__absolute_prohibition, theater_ratio, 24, 0.46).
narrative_ontology:measurement(huma_tr_t30, humane_treatment_standard__absolute_prohibition, theater_ratio, 30, 0.4).

% Extraction over time
narrative_ontology:measurement(huma_be_t0, humane_treatment_standard__absolute_prohibition, base_extractiveness, 0, 0.34).
narrative_ontology:measurement(huma_be_t6, humane_treatment_standard__absolute_prohibition, base_extractiveness, 6, 0.41).
narrative_ontology:measurement(huma_be_t12, humane_treatment_standard__absolute_prohibition, base_extractiveness, 12, 0.47).
narrative_ontology:measurement(huma_be_t18, humane_treatment_standard__absolute_prohibition, base_extractiveness, 18, 0.52).
narrative_ontology:measurement(huma_be_t24, humane_treatment_standard__absolute_prohibition, base_extractiveness, 24, 0.6).
narrative_ontology:measurement(huma_be_t30, humane_treatment_standard__absolute_prohibition, base_extractiveness, 30, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(huma_su_t0, humane_treatment_standard__absolute_prohibition, suppression_requirement, 0, 0.45).
narrative_ontology:measurement(huma_su_t6, humane_treatment_standard__absolute_prohibition, suppression_requirement, 6, 0.52).
narrative_ontology:measurement(huma_su_t12, humane_treatment_standard__absolute_prohibition, suppression_requirement, 12, 0.58).
narrative_ontology:measurement(huma_su_t18, humane_treatment_standard__absolute_prohibition, suppression_requirement, 18, 0.63).
narrative_ontology:measurement(huma_su_t24, humane_treatment_standard__absolute_prohibition, suppression_requirement, 24, 0.78).
narrative_ontology:measurement(huma_su_t30, humane_treatment_standard__absolute_prohibition, suppression_requirement, 30, 0.7).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(humane_treatment_standard__absolute_prohibition, enforcement_mechanism).
narrative_ontology:affects_constraint(humane_treatment_standard__absolute_prohibition, humane_treatment_standard__contextual_necessity).
narrative_ontology:affects_constraint(humane_treatment_standard__absolute_prohibition, humane_treatment_standard__proportionality_balancing).

% DUAL FORMULATION NOTE:
% This constraint is one reading of the humane_treatment_standard kernel; the sibling readings are separate constraints with their own epsilon. The family is linked here so contamination and comparison analysis can traverse it. The epsilon-invariance test applies: the readings differ in where the threshold/justification boundary sits, so they are distinct constraints rather than one constraint measured differently.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
