% ============================================================================
% CONSTRAINT STORY: humane_treatment_standard__contextual_necessity
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_humane_treatment_standard__contextual_necessity, []).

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
 *   constraint_id: humane_treatment_standard__contextual_necessity
 *   human_readable: Context-Dependent Humane Treatment Standard (Common Article 3 with a national-security necessity exception)
 *   domain: legal/security/human_rights
 *
 * SUMMARY:
 *   Common Article 3 states a minimum for persons taking no active part in
 *   hostilities: they shall in all circumstances be treated humanely. This
 *   story models the reading that treats the baseline as real but
 *   non-exhaustive, where humane treatment is a context-dependent judgment
 *   and enhanced interrogation is permitted within the standard rather than
 *   against it when national security imperatives are strong enough. On this
 *   reading security agencies and their legal reviewers hold definitional
 *   authority, detainee protections become conditional on a necessity
 *   determination, and the class counted as wronged narrows. The interval
 *   runs from the 2001 authorization of the post-attack detention regime (0)
 *   to the present (24). Across it, extractiveness rose, peaked, and settled
 *   at a lower but still substantial level, the performative share of the
 *   legal machinery rose and never fell back, and the enforcement requirement
 *   followed the same arc with a slower decline.
 *
 * KEY AGENTS:
 *   - executive_security_ministry: agenda setter and primary recipient of discretion (institutional/arbitrage)
 *   - security_agency_interrogators: immediate users of the standard, whose legal exposure tracks its breadth (organized/constrained)
 *   - private_interrogation_contractors: mobile sellers of technique at the edge of the standard (organized/mobile)
 *   - military_legal_review_officers: administer the review that defines the technique in the record (moderate/constrained)
 *   - high_value_detainees: most intensively interrogated, most documented, no seat in the process (powerless/trapped)
 *   - unreviewed_detainees: carry the floor with little legal attention (powerless/trapped)
 *   - rendered_detainees: transferred out from under the procedural layer (powerless/trapped)
 *   - domestic_habeas_courts: competing interpreter with real but bounded authority (institutional/analytical)
 *   - human_rights_treaty_bodies: would object, cannot reach the operational chain (organized/analytical)
 *   - international_committee_of_the_red_cross: confidential observer with conditional access (institutional/analytical)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(humane_treatment_standard__contextual_necessity, 0.62).
domain_priors:suppression_score(humane_treatment_standard__contextual_necessity, 0.8).
domain_priors:theater_ratio(humane_treatment_standard__contextual_necessity, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(humane_treatment_standard__contextual_necessity, extractiveness, 0.62).
narrative_ontology:constraint_metric(humane_treatment_standard__contextual_necessity, suppression_requirement, 0.8).
narrative_ontology:constraint_metric(humane_treatment_standard__contextual_necessity, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(humane_treatment_standard__contextual_necessity, accessibility_collapse, 0.68).
narrative_ontology:constraint_metric(humane_treatment_standard__contextual_necessity, resistance, 0.58).

% --- Constraint claim ---
narrative_ontology:constraint_claim(humane_treatment_standard__contextual_necessity, tangled_rope).
narrative_ontology:human_readable(humane_treatment_standard__contextual_necessity, "Context-Dependent Humane Treatment Standard (Common Article 3 with a national-security necessity exception)").
narrative_ontology:topic_domain(humane_treatment_standard__contextual_necessity, "legal/security/human_rights").

domain_priors:requires_active_enforcement(humane_treatment_standard__contextual_necessity).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(humane_treatment_standard__contextual_necessity, '9af3c92a-7649-4029-83a2-fe8c0995b9b0').
narrative_ontology:cs_kernel_codification('9af3c92a-7649-4029-83a2-fe8c0995b9b0', fixed_text).
narrative_ontology:cs_authority_grounding('9af3c92a-7649-4029-83a2-fe8c0995b9b0', practice).
narrative_ontology:cs_interpretation_layer_present('9af3c92a-7649-4029-83a2-fe8c0995b9b0').
narrative_ontology:cs_reading_relation('9af3c92a-7649-4029-83a2-fe8c0995b9b0', humane_treatment_standard__absolute_prohibition, forecloses).
narrative_ontology:cs_reading_relation('9af3c92a-7649-4029-83a2-fe8c0995b9b0', humane_treatment_standard__proportionality_balancing, influences).
narrative_ontology:cs_axiom('9af3c92a-7649-4029-83a2-fe8c0995b9b0', foundational, humane_treatment_context_dependent).
narrative_ontology:cs_axiom_status(humane_treatment_context_dependent, holdable).
narrative_ontology:cs_axiom_grounding('9af3c92a-7649-4029-83a2-fe8c0995b9b0', humane_treatment_context_dependent, empirically_contingent).
narrative_ontology:cs_axiom('9af3c92a-7649-4029-83a2-fe8c0995b9b0', foundational, necessity_overrides_detainee_protection).
narrative_ontology:cs_axiom_status(necessity_overrides_detainee_protection, holdable).
narrative_ontology:cs_axiom_grounding('9af3c92a-7649-4029-83a2-fe8c0995b9b0', necessity_overrides_detainee_protection, instrumental).
narrative_ontology:cs_axiom('9af3c92a-7649-4029-83a2-fe8c0995b9b0', secondary, executive_necessity_determination).
narrative_ontology:cs_axiom_status(executive_necessity_determination, holdable).
narrative_ontology:cs_axiom_grounding('9af3c92a-7649-4029-83a2-fe8c0995b9b0', executive_necessity_determination, conventional).
narrative_ontology:cs_reference_frame('9af3c92a-7649-4029-83a2-fe8c0995b9b0', article3_baseline_with_security_exception).
narrative_ontology:cs_drift_state('9af3c92a-7649-4029-83a2-fe8c0995b9b0', post_counterterrorism_jurisprudence, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('9af3c92a-7649-4029-83a2-fe8c0995b9b0', '').
narrative_ontology:cs_kernel_id(humane_treatment_standard__contextual_necessity, humane_treatment_standard).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(humane_treatment_standard__contextual_necessity, executive_security_ministry).
narrative_ontology:constraint_beneficiary(humane_treatment_standard__contextual_necessity, security_agency_interrogators).
narrative_ontology:constraint_beneficiary(humane_treatment_standard__contextual_necessity, private_interrogation_contractors).
narrative_ontology:constraint_victim(humane_treatment_standard__contextual_necessity, high_value_detainees).
narrative_ontology:constraint_victim(humane_treatment_standard__contextual_necessity, unreviewed_detainees).
narrative_ontology:constraint_victim(humane_treatment_standard__contextual_necessity, rendered_detainees).
narrative_ontology:constraint_vindicates(humane_treatment_standard__contextual_necessity, necessity_defense_in_interrogation).
narrative_ontology:constraint_vindicates(humane_treatment_standard__contextual_necessity, executive_interpretive_authority).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Owns the doctrine that humane treatment is judged against security necessity. Issues the legal opinions that authorize interrogation programs, defines which techniques fall inside the standard, and shields operators from liability. Its interpretive authority is largest exactly where a court can see the record least. Exit is easy for the ministry itself: it could narrow its own interpretation tomorrow, which makes the persistence question a question about incentive, not capacity.
narrative_ontology:constraint_stakeholder(humane_treatment_standard__contextual_necessity, executive_security_ministry, agenda_setter,
    institutional, generational, arbitrage, national).

% Apply the standard in the interrogation room and depend on its flexibility for lawful cover. Their careers, professional identity, and legal exposure are fused with the doctrine: if the standard became absolute, some of what they have already done would be reclassified as criminal. They are the immediate users of the discretion it grants.
narrative_ontology:constraint_stakeholder(humane_treatment_standard__contextual_necessity, security_agency_interrogators, beneficiary,
    organized, biographical, constrained, national).

% Train and staff interrogation programs, sell expertise in techniques that sit at the edge of the standard, and move to other jurisdictions or contracts when a legal climate closes. Their mobility is real in a way the detained population's is not.
narrative_ontology:constraint_stakeholder(humane_treatment_standard__contextual_necessity, private_interrogation_contractors, beneficiary,
    organized, biographical, mobile, global).

% Screen interrogation plans against the standard and sign off on them. Formally they set the agenda by deciding which techniques get reviewed and how; practically their clearance depends on command approval, and a reviewer who blocks too much is reassigned. Their reading of humane treatment is the one that reaches the record.
narrative_ontology:constraint_stakeholder(humane_treatment_standard__contextual_necessity, military_legal_review_officers, agenda_setter,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(humane_treatment_standard__contextual_necessity, military_legal_review_officers, observer).

% Are held and questioned under the most intensive measures, with the most paperwork around them. Every technique applied to them is authorized, reviewed, and medically monitored in a way ordinary detainees' treatment is not, and the necessity justification is constructed around their interrogations. They have no exit but release, transfer, or death, and no access to the process that defines what counts as humane.
narrative_ontology:constraint_stakeholder(humane_treatment_standard__contextual_necessity, high_value_detainees, payer,
    powerless, biographical, trapped, national).

% Held on battlefield or counterterrorism grounds without the legal attention the high-value track receives. Their interrogation plans are approved faster and reviewed less; they are the population for whom the standard's floor is the only protection, and the floor is measured by the agencies applying it. Exit is release, transfer, or indefinite custody.
narrative_ontology:constraint_stakeholder(humane_treatment_standard__contextual_necessity, unreviewed_detainees, payer,
    powerless, biographical, trapped, national).

% Are transferred to third states or non-state custody where the standard's procedural layer does not follow. Their interrogation is done by someone else, but it is done because of decisions made here, and the record of what happened sits outside the reach of the courts reviewing the originating government.
narrative_ontology:constraint_stakeholder(humane_treatment_standard__contextual_necessity, rendered_detainees, payer,
    powerless, biographical, trapped, global).

% Visits places of detention under confidential bilateral agreements, records treatment against the baseline, and reports privately to the detaining power. It does not adjudicate and cannot compel; its leverage is the detaining power's continued willingness to admit it, which can be withdrawn.
narrative_ontology:constraint_stakeholder(humane_treatment_standard__contextual_necessity, international_committee_of_the_red_cross, observer,
    institutional, generational, analytical, global).

% Hear challenges to detention and, occasionally, to conditions. They can order the record produced, and their reading of the standard can override the ministry's within their jurisdiction. They are also structurally dependent on the executive for classified information and on deference doctrines the ministry argues for.
narrative_ontology:constraint_stakeholder(humane_treatment_standard__contextual_necessity, domestic_habeas_courts, observer,
    institutional, generational, analytical, national).

% Review state reports, issue general comments on the meaning of cruel, inhuman, or degrading treatment, and decide individual communications. Their views are binding on no one and authoritative to almost no one inside the security apparatus; they would object in the strongest terms if their objection could reach the operational chain.
narrative_ontology:constraint_stakeholder(humane_treatment_standard__contextual_necessity, human_rights_treaty_bodies, excluded,
    organized, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(humane_treatment_standard__contextual_necessity, executive_security_ministry).
narrative_ontology:fixing_cost_class(humane_treatment_standard__contextual_necessity, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a single workable legal standard for the treatment of persons in custody during non-international armed conflict and counterterrorism operations: it lets a state hold and question people it cannot try, keeps a floor below which treatment is unlawful, and gives agencies, courts, and coalition partners a shared vocabulary for what counts as humane.
% TRANSFER_FUNCTION: Moves discretion over the meaning of humane treatment from courts and treaty bodies to security agencies and their legal reviewers; moves the physical and psychological cost of interrogation onto detainees; moves intelligence product and legal cover upward to the executive security ministry.
% ABSENT_VOICES: The detainees themselves have no seat in the process that decides whether their treatment was humane. The ICRC and treaty bodies can speak about them but not for them, and their findings are confidential or non-binding. Future detainees, who inherit whatever the standard settles into, are also absent.
% DISAPPEARANCE_RATIONALE: If the necessity exception vanished, the legal architecture built to authorize, document, and immunize interrogation would have to be dismantled: agencies would lose their interpretive monopoly over humane treatment, courts and treaty bodies would regain the definition, prosecutions of past conduct would become possible, and detention operations would be redesigned around absolute limits. The detainees' physical situation would change and so would the institutional situation of every security actor named here.
% FOUNDING_PROBLEM: After the Second World War, and again after 2001, states needed a minimal treatment baseline for conflicts they did not want to recognize as wars, without conferring combatant status on persons they intended to hold indefinitely, and they needed latitude to question those persons for security reasons without every detention becoming a war crime.
% FOUNDING_PROBLEM_CORROBORATION: The ICRC's customary IHL study and the ICTY's Tadic jurisprudence attest, from outside the benefiting parties, that the baseline was intended as an unconditional minimum; the executive legal memoranda and state-practice filings attest the necessity exception. The preparatory record of Article 3 supports the baseline intent, post-2001 state practice supports the exception, and no party outside the security apparatus attests that the founding problem is still live in the form the exception requires.
narrative_ontology:disappearance_verdict(humane_treatment_standard__contextual_necessity, world_rearranges).
narrative_ontology:founding_problem_status(humane_treatment_standard__contextual_necessity, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(humane_treatment_standard__contextual_necessity, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(humane_treatment_standard__contextual_necessity, 'none', 1).
narrative_ontology:epsilon_provenance(humane_treatment_standard__contextual_necessity, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(humane_treatment_standard__contextual_necessity_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(humane_treatment_standard__contextual_necessity, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(humane_treatment_standard__contextual_necessity_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.62: the standard's operation transfers discretion and physical cost from the detaining power to detainees, but a real minimum survives and some of what the arrangement provides (an administrable shared rule, a channel for ICRC visits, review rights) is genuine coordination. Suppression is higher at 0.80 because the alternative set available to a person in custody collapses almost completely, and the standard's enforcement machinery is what keeps it collapsed. Theater is 0.45: the humane-treatment vocabulary is not empty, but a growing share of legal activity around it is documentation and liability management rather than protection. Accessibility collapse (0.68) is high for a legal constraint, and resistance (0.58) is substantial, reflecting active contestation by courts, treaty bodies, and the ICRC. The temporal series run on one shared grid (0, 4, 8, 12, 16, 20, 24, indexed from 2001) so every metric is authored at every examined point. Extractiveness climbs to a peak around 12 as the authorization architecture matured, then falls as courts and legislation pushed back, settling on a plateau rather than returning to its starting level. The performative share rises to a plateau and never recedes. Enforcement requirement tracks the same arc with a slower decline. The plateau rather than oscillation is intentional: the post-2009 legal reversals did not remove the machinery, they relabeled it.
 *
 * PERSPECTIVAL GAP:
 *   From the ministry's seat the standard looks like disciplined coordination: a rule that lets a state do the minimum necessary and be judged against context. From the interrogator's seat it looks like a shield whose breadth determines personal liability. From the detainee's seat the same rule is the only thing between them and unlimited force, and it is administered by the party applying the force. From the court's seat it is a delegation it can partially revoke. The engine computes these divergences from power and exit; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: the ministry, the interrogators, and the contractors collect discretion, legal cover, and intelligence product, so their d sits near the beneficiary end, with the ministry lowest given its arbitrage-grade ability to change the rule for others while remaining inside it. Targets: the three detainee classes bear the coercive cost with trapped exit, which pushes d toward the full-target end; rendered detainees sit highest because the procedural layer does not follow them. Middle seats: the ICRC, habeas courts, treaty bodies, and review officers neither collect from the arrangement nor bear its physical cost, and their exit options are analytical rather than material. Review officers are the ambiguous case, administering the standard while being constrained by it.
 *
 * MANDATROPHY ANALYSIS:
 *   The standard was mandated to make security detention lawful without making it limitless. If the necessity exception now does most of the work of defining humane treatment, the mandate has inverted: the exception is the function and the baseline is the ornament. Classifying this as pure coordination would hide that; classifying it as pure extraction would hide the surviving minimum and the genuine administrability it provides. The structural data here (beneficiaries, victims, active enforcement) lets the engine decide whether the coordination share is substantive or residual rather than settling it by assertion. The R5 interview carries the genealogy: the founding problem is contested, and if it is judged dead while the world would clearly rearrange on disappearance, that mismatch is the capture flag, not a verdict asserted here.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_under_determination,
    'Is the necessity exception an operative interpretation of humane treatment or a post-hoc accountability defense layered over an unconditional baseline?',
    'Read treaty-body general comments, domestic constitutional adjudication, and state-practice records together, specifically whether any state has applied the exception openly as a rule rather than invoking it after the fact.',
    'If the exception is only an accountability defense, this reading''s structural claim collapses into the absolute_prohibition reading and the beneficiary set loses its legal footing; if it is operative, the interpretation layer is doing what this reading says it does.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_under_determination, conceptual, 'Whether contextual necessity is an operative rule or an ex-post defense.').

omega_variable(
    necessity_efficacy,
    'Does enhanced interrogation under necessity produce intelligence that cannot be obtained by non-coercive means, and is that intelligence reliable?',
    'Declassified interrogation records, comparisons between agency and law-enforcement questioning of the same detainees, and the findings on the efficacy of enhanced techniques in the Senate Select Committee study.',
    'If non-coercive means match the yield, the necessity premise is empirically false and the exception''s foundational axiom is overridden; if coercion is uniquely productive, part of the measured extraction is coordination cost.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(necessity_efficacy, empirical, 'Whether coercive interrogation is necessary and reliable.').

omega_variable(
    humane_definition_locus,
    'Who actually holds authority to define humane treatment in practice: courts and treaty bodies, or the security agencies and their legal reviewers?',
    'Code every contested technique by which body had final say over its legality, over time, and compare formal doctrine to the actual authorization chain.',
    'If agencies hold effective definitional power even where courts formally reject the exception, the measured suppression is higher than the legal text suggests and the interpretive layer is functioning as an immunity apparatus.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(humane_definition_locus, empirical, 'The effective locus of the definition of humane treatment.').

omega_variable(
    victim_set_boundary,
    'Should high-value detainees be counted inside or outside the victim set, given that they bear the most intensive measures but also the most procedural attention?',
    'Independent medical and psychiatric outcome data for high-value versus ordinary detainees, plus comparison of the review rights actually granted in each track.',
    'If high-value detainees bear comparable or greater harm with only marginally more review, excluding them from the victim set understates extraction; if the review track materially protects them, including them overstates it.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(victim_set_boundary, conceptual, 'Whether the necessity track removes high-value detainees from the victim set.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(humane_treatment_standard__contextual_necessity, 0, 24).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(huma_tr_t0, humane_treatment_standard__contextual_necessity, theater_ratio, 0, 0.2).
narrative_ontology:measurement(huma_tr_t4, humane_treatment_standard__contextual_necessity, theater_ratio, 4, 0.28).
narrative_ontology:measurement(huma_tr_t8, humane_treatment_standard__contextual_necessity, theater_ratio, 8, 0.38).
narrative_ontology:measurement(huma_tr_t12, humane_treatment_standard__contextual_necessity, theater_ratio, 12, 0.45).
narrative_ontology:measurement(huma_tr_t16, humane_treatment_standard__contextual_necessity, theater_ratio, 16, 0.47).
narrative_ontology:measurement(huma_tr_t20, humane_treatment_standard__contextual_necessity, theater_ratio, 20, 0.46).
narrative_ontology:measurement(huma_tr_t24, humane_treatment_standard__contextual_necessity, theater_ratio, 24, 0.45).

% Extraction over time
narrative_ontology:measurement(huma_be_t0, humane_treatment_standard__contextual_necessity, base_extractiveness, 0, 0.4).
narrative_ontology:measurement(huma_be_t4, humane_treatment_standard__contextual_necessity, base_extractiveness, 4, 0.52).
narrative_ontology:measurement(huma_be_t8, humane_treatment_standard__contextual_necessity, base_extractiveness, 8, 0.63).
narrative_ontology:measurement(huma_be_t12, humane_treatment_standard__contextual_necessity, base_extractiveness, 12, 0.7).
narrative_ontology:measurement(huma_be_t16, humane_treatment_standard__contextual_necessity, base_extractiveness, 16, 0.68).
narrative_ontology:measurement(huma_be_t20, humane_treatment_standard__contextual_necessity, base_extractiveness, 20, 0.65).
narrative_ontology:measurement(huma_be_t24, humane_treatment_standard__contextual_necessity, base_extractiveness, 24, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(huma_su_t0, humane_treatment_standard__contextual_necessity, suppression_requirement, 0, 0.55).
narrative_ontology:measurement(huma_su_t4, humane_treatment_standard__contextual_necessity, suppression_requirement, 4, 0.68).
narrative_ontology:measurement(huma_su_t8, humane_treatment_standard__contextual_necessity, suppression_requirement, 8, 0.78).
narrative_ontology:measurement(huma_su_t12, humane_treatment_standard__contextual_necessity, suppression_requirement, 12, 0.82).
narrative_ontology:measurement(huma_su_t16, humane_treatment_standard__contextual_necessity, suppression_requirement, 16, 0.8).
narrative_ontology:measurement(huma_su_t20, humane_treatment_standard__contextual_necessity, suppression_requirement, 20, 0.79).
narrative_ontology:measurement(huma_su_t24, humane_treatment_standard__contextual_necessity, suppression_requirement, 24, 0.8).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(humane_treatment_standard__contextual_necessity, enforcement_mechanism).

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
