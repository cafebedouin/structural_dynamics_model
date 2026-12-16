% ============================================================================
% CONSTRAINT STORY: rogers_commission_findings__actuarial_risk_acceptance
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_rogers_commission_findings__actuarial_risk_acceptance, []).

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
    narrative_ontology:stakeholder_non_agent/2,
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
    narrative_ontology:cs_created_at/2,
    narrative_ontology:epsilon_provenance/5,
    narrative_ontology:human_readable/2,
    narrative_ontology:topic_domain/2.

/* ==========================================================================
   1. NARRATIVE CONTEXT
   ========================================================================== */

/**
 * CONSTRAINT IDENTIFICATION
 *   constraint_id: rogers_commission_findings__actuarial_risk_acceptance
 *   human_readable: Actuarial Risk Acceptance Requirement for Launch Decisions
 *   domain: organizational safety / technology governance / regulatory compliance
 *
 * SUMMARY:
 *   The Rogers Commission was chartered after the loss of Challenger to
 *   reconstruct why a launch went ahead over known joint failure modes. Its
 *   findings did not forbid flying; they described a decision process in
 *   which engineering estimates and managerial probabilities were handled in
 *   ways that made a launch look acceptable. This story is one reading of
 *   that text: the requirement it establishes is that a flight is acceptable
 *   when the failure probability is documented and accepted by informed
 *   decision-makers. Under that reading the operative artifact is the
 *   accepted-risk record rather than the joint, and the constraint's work is
 *   to convert unquantified dread into a comparable number that an
 *   accountable official can sign. The reading is genuinely
 *   coordination-serving -- it creates a shared risk currency and an audit
 *   trail for decisions that cannot be risk-free -- and genuinely extractive:
 *   the number is accepted by seats that do not fly, and the categorical
 *   objection is disqualified as an input rather than answered. The interval
 *   spans the pre-loss flight history through the return-to-flight regime;
 *   the measurement grid is a normalized flight-history index, not calendar
 *   years, and the base_properties values equal the final grid point.
 *
 * KEY AGENTS:
 *   - - nasa_launch_managers: administers and signs the acceptance (institutional/constrained) -- agenda setter that also collects program benefit
 *   - - mission_planners: primary beneficiary (organized/constrained) -- mission throughput depends on a launch that can be justified on paper
 *   - - flight_crew: primary target (powerless/identity_locked) -- the probability is about them and they are not among the acceptors
 *   - - o_ring_engineers: excluded seat (moderate/constrained) -- their estimate enters as one number among others or not at all
 *   - - categorical_safety_norms: non-agent cost-bearer (analytical/analytical) -- the position that a known catastrophic failure mode disqualifies flight regardless of accepted probability
 *   - - rogers_commission: analytical observer (institutional/analytical) -- authors the fixed text the requirement is read out of
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(rogers_commission_findings__actuarial_risk_acceptance, 0.62).
domain_priors:suppression_score(rogers_commission_findings__actuarial_risk_acceptance, 0.56).
domain_priors:theater_ratio(rogers_commission_findings__actuarial_risk_acceptance, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(rogers_commission_findings__actuarial_risk_acceptance, extractiveness, 0.62).
narrative_ontology:constraint_metric(rogers_commission_findings__actuarial_risk_acceptance, suppression_requirement, 0.56).
narrative_ontology:constraint_metric(rogers_commission_findings__actuarial_risk_acceptance, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(rogers_commission_findings__actuarial_risk_acceptance, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(rogers_commission_findings__actuarial_risk_acceptance, resistance, 0.5).

% --- Constraint claim ---
narrative_ontology:constraint_claim(rogers_commission_findings__actuarial_risk_acceptance, tangled_rope).
narrative_ontology:human_readable(rogers_commission_findings__actuarial_risk_acceptance, "Actuarial Risk Acceptance Requirement for Launch Decisions").
narrative_ontology:topic_domain(rogers_commission_findings__actuarial_risk_acceptance, "organizational safety / technology governance / regulatory compliance").

domain_priors:requires_active_enforcement(rogers_commission_findings__actuarial_risk_acceptance).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(rogers_commission_findings__actuarial_risk_acceptance, '7e784e96-c548-468c-a129-ff28dec77a97').
narrative_ontology:cs_kernel_codification('7e784e96-c548-468c-a129-ff28dec77a97', fixed_text).
narrative_ontology:cs_authority_grounding('7e784e96-c548-468c-a129-ff28dec77a97', lineage).
narrative_ontology:cs_interpretation_layer_present('7e784e96-c548-468c-a129-ff28dec77a97').
narrative_ontology:cs_reading_relation('7e784e96-c548-468c-a129-ff28dec77a97', rogers_commission_findings__engineering_absolute_threshold, coexists_with).
narrative_ontology:cs_reading_relation('7e784e96-c548-468c-a129-ff28dec77a97', rogers_commission_findings__management_compliance_narrative, influences).
narrative_ontology:cs_axiom('7e784e96-c548-468c-a129-ff28dec77a97', foundational, quantified_probability_is_the_currency_of_accountable_risk).
narrative_ontology:cs_axiom_status(quantified_probability_is_the_currency_of_accountable_risk, holdable).
narrative_ontology:cs_axiom_grounding('7e784e96-c548-468c-a129-ff28dec77a97', quantified_probability_is_the_currency_of_accountable_risk, instrumental).
narrative_ontology:cs_axiom('7e784e96-c548-468c-a129-ff28dec77a97', foundational, informed_acceptance_confers_launch_legitimacy).
narrative_ontology:cs_axiom_status(informed_acceptance_confers_launch_legitimacy, holdable).
narrative_ontology:cs_axiom_grounding('7e784e96-c548-468c-a129-ff28dec77a97', informed_acceptance_confers_launch_legitimacy, conventional).
narrative_ontology:cs_axiom('7e784e96-c548-468c-a129-ff28dec77a97', secondary, unquantified_objection_has_no_decision_standing).
narrative_ontology:cs_axiom_status(unquantified_objection_has_no_decision_standing, holdable).
narrative_ontology:cs_axiom_grounding('7e784e96-c548-468c-a129-ff28dec77a97', unquantified_objection_has_no_decision_standing, instrumental).
narrative_ontology:cs_created_at('7e784e96-c548-468c-a129-ff28dec77a97', '').
narrative_ontology:cs_kernel_id(rogers_commission_findings__actuarial_risk_acceptance, rogers_commission_findings).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(rogers_commission_findings__actuarial_risk_acceptance, mission_planners).
narrative_ontology:constraint_beneficiary(rogers_commission_findings__actuarial_risk_acceptance, nasa_launch_managers).
narrative_ontology:constraint_victim(rogers_commission_findings__actuarial_risk_acceptance, flight_crew).
narrative_ontology:constraint_victim(rogers_commission_findings__actuarial_risk_acceptance, categorical_safety_norms).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Run the flight-readiness review and sign the launch decision. Under this requirement their signature is the operative legitimating act: once a failure probability is on paper and they have seen it, the launch is defensible afterward. Authority and program continuity flow to them; the acceptance that moves the consequences of being wrong onto the people who fly flows from them. They are embedded in a hierarchy they cannot cheaply step out of.
narrative_ontology:constraint_stakeholder(rogers_commission_findings__actuarial_risk_acceptance, nasa_launch_managers, agenda_setter,
    institutional, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(rogers_commission_findings__actuarial_risk_acceptance, nasa_launch_managers, beneficiary).

% Build the flight manifest and the rationale for each mission. A launch that happens is their unit of work; a grounded fleet strands everything they have planned. The requirement is the procedure that lets a mission proceed with a paper trail, so they collect mission throughput and program relevance from it while the physical downside lands on other seats. Leaving the program is formally possible and costs them their professional world.
narrative_ontology:constraint_stakeholder(rogers_commission_findings__actuarial_risk_acceptance, mission_planners, beneficiary,
    organized, generational, constrained, national).

% Fly the vehicle. The probability being documented is a probability about them, and they are not in the room where it is accepted. Their commitment is deep and self-selected; quitting is formally available and would dissolve who they understand themselves to be. They receive the mission they trained for, and they bear the consequence of the accepted risk in their bodies within minutes.
narrative_ontology:constraint_stakeholder(rogers_commission_findings__actuarial_risk_acceptance, flight_crew, payer,
    powerless, immediate, identity_locked, national).

% Watch the joint erode on recovered hardware and estimate a failure probability two to three orders of magnitude higher than the figure the managers carry. Their objection can only be heard in the actuarial language the requirement installs, and their estimate is discounted as pessimistic when it is not simply left out of the final recommendation. They have no authority to accept or refuse; the process asks them for numbers and then decides elsewhere.
narrative_ontology:constraint_stakeholder(rogers_commission_findings__actuarial_risk_acceptance, o_ring_engineers, excluded,
    moderate, immediate, constrained, local).

% The position that a known failure mode with catastrophic consequence disqualifies flight regardless of an accepted probability. It is not an actor: it cannot negotiate, produce a number, or sit in the review. It bears the cost of being reframed as one input among others, and its absence from the room is what makes the acceptance look unanimous.
narrative_ontology:constraint_stakeholder(rogers_commission_findings__actuarial_risk_acceptance, categorical_safety_norms, payer,
    analytical, generational, analytical, universal).
narrative_ontology:stakeholder_non_agent(rogers_commission_findings__actuarial_risk_acceptance, categorical_safety_norms).

% Investigates the loss and writes the commission report. It does not fly, fund, or accept risk; it reconstructs what the decision chain knew and recommends structural change. Its report is the fixed text under which the requirement operates, and what that text requires is settled by the institutions that read it.
narrative_ontology:constraint_stakeholder(rogers_commission_findings__actuarial_risk_acceptance, rogers_commission, observer,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(rogers_commission_findings__actuarial_risk_acceptance, mission_planners).
narrative_ontology:fixing_cost_class(rogers_commission_findings__actuarial_risk_acceptance, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Solves the problem of deciding under irreducible uncertainty in a large technical organization: it forces failure modes into explicit probability estimates, routes them to accountable officials, and records who accepted what, so that a launch is neither paralyzed by unquantified dread nor undertaken on silence.
% TRANSFER_FUNCTION: Moves catastrophic physical risk from the decision chain that accepts it to the crew that flies it, and moves institutional benefit -- launch cadence, program continuity, budget, career -- toward the planners and managers who accept it; it also moves the categorical safety claim from a veto to an input.
% ABSENT_VOICES: The flight crew, who bear the consequence but are not among the acceptors; the contractor engineers whose estimate was orders of magnitude higher and who were excluded from the final recommendation; and the categorical safety position, which cannot speak in probability terms and is therefore not in the room. These seats are named in stakeholders[].
% DISAPPEARANCE_RATIONALE: If the requirement vanished overnight, launch decisions would revert to unquantified managerial judgment or to absolute engineering veto. Either way the review chain, the accepted-risk record, and the allocation of accountability would reorganize within a flight campaign. The physical risk to the crew would not vanish; what would vanish is the paperwork that legitimizes it, and the seats that produce and dispute it.
% FOUNDING_PROBLEM: How a large technical organization can commit to flying a vehicle whose failure modes are known and not fully eliminable, without either paralysis or an unaccountable gamble: how to make risk explicit, comparable, and owned by someone.
% FOUNDING_PROBLEM_CORROBORATION: The Rogers Commission itself attests the problem is live and attests that the documentation did not work: probability figures were not traced to evidence and decision-makers were unaware of the engineers' estimates. Program management corroborates the actuarial answer but belongs to the benefiting set. Engineers and crew-side safety advocates, outside that set, attest that the actuarial form is the wrong frame rather than a working solution. No source outside the beneficiaries attests that the accepted-risk form has solved the problem it was built for.
narrative_ontology:disappearance_verdict(rogers_commission_findings__actuarial_risk_acceptance, world_rearranges).
narrative_ontology:founding_problem_status(rogers_commission_findings__actuarial_risk_acceptance, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(rogers_commission_findings__actuarial_risk_acceptance, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(rogers_commission_findings__actuarial_risk_acceptance, 'none', 1).
narrative_ontology:epsilon_provenance(rogers_commission_findings__actuarial_risk_acceptance, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(rogers_commission_findings__actuarial_risk_acceptance_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(rogers_commission_findings__actuarial_risk_acceptance, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(rogers_commission_findings__actuarial_risk_acceptance_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction at the interval end (0.62) is substantial but not total: the acceptance procedure performs real coordination work -- it forces failure modes into explicit estimates and creates an accountable record -- while the estimate that justifies acceptance was not evidence-bearing and the seats that bear the consequence were not among the acceptors. Suppression (0.56) is non-violent but real: a categorical objection cannot enter the procedure except as a number, dissent carries career cost inside the hierarchy, and grounding the fleet is not seriously formulable inside the review. Theater (0.40) rises across the interval because documentation grows faster than verification: the accepted-risk record becomes richer while its numbers become less traceable. Accessibility collapse (0.60) and resistance (0.50) describe a decision frame that is hard to think outside of and that engineering dissent pushed against without moving. All three tracked metrics share one time grid (0, 8, 16, 24, 32, 40); no metric is sampled on a grid of its own.
 *
 * PERSPECTIVAL GAP:
 *   The seats diverge structurally. From the launch manager's position the requirement is a working decision procedure: it makes risk explicit, assigns a signer, and lets the program continue. From the flight crew's position the same procedure documents a probability about them and transfers the decision to people who will not experience the outcome; their exit is identity-locked rather than practical, so they sit near the full-target end. From the engineers' position it is a hearing format: dissent is admitted only as an estimate, and an estimate can be discounted without being refuted. Planners collect mission throughput and see the procedure as enabling. The categorical safety position is not a seat at all -- it cannot speak in the required currency -- and its absence is what lets the acceptance appear unanimous.
 *
 * DIRECTIONALITY LOGIC:
 *   Mission planners sit on the beneficiary side: launches proceeding is the condition of their work having an object, and their exit from the program is costly but available. Launch managers are beneficiaries in receipt and agenda setters in function -- they administer the procedure and their careers track its throughput -- which is why they carry a secondary beneficiary role. Flight crew sit at the target end: the extraction is the transfer of catastrophic risk, their exit is identity-locked, and they are absent from the acceptance act. The categorical safety norm is a non-agent cost-bearer: it is reframed rather than consulted, and because it can neither collect nor consent it is authored with agent=false and does not feed the directionality arithmetic. Engineers are excluded rather than targeted: the procedure reaches them for input without giving them a decision.
 *
 * MANDATROPHY ANALYSIS:
 *   The live question is whether the acceptance requirement is coordination that has atrophied into ritual or coordination that genuinely carries extraction. The authored structure says the coordination function is real -- a large technical organization does need a shared risk currency and an audit trail -- and that extraction rides on it asymmetrically: the acceptors do not bear the consequence, and the estimates that justified acceptance came from seats that disputed them. That is a hybrid, so the claim is tangled_rope: not piton, because the function is not inert even though theater rises; not snare, because the coordination story is not merely cover. If the probability numbers prove uncheckable in practice the classification should drift toward snare, and the omegas mark that fork. The fixing-cost asymmetry supports the same reading: converting to an absolute threshold would have grounded the fleet, prohibitive for the seats that could have made the change until the accident made the status quo more expensive than the fix.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_underdetermination,
    'This story reads rogers_commission_findings as an actuarial requirement: a flight is acceptable if the failure probability is documented and accepted by informed decision-makers (actuarial_risk_acceptance). Sibling readings locate the same requirement in a technical limit (engineering_absolute_threshold: no flight until the joint is certified redesigned) or in a process narrative (management_compliance_narrative: documented awareness and mitigation suffice to proceed). Which reading does the text support?',
    'Compare the commission''s recommendations with what the institution actually implemented: whether the operative gate after the findings was an accepted-risk record, a redesign certification, or a compliance file. Textual analysis of the report''s findings against each implementation artifact.',
    'Under the engineering reading the beneficiary set narrows toward the crew and extraction falls on program management; under the compliance reading the arrangement is mostly a legitimating narrative and its theater ratio rises. This story''s suppression and directionality values are specific to the actuarial frame and would move under either sibling. The disagreement is located at the referent of ''acceptable'': a probability bound, a certified design, or a satisfactory file.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_underdetermination, conceptual, 'Kernel-reading underdetermination: actuarial acceptance vs. technical threshold vs. compliance narrative readings of the Rogers findings.').

omega_variable(
    probability_estimate_validity,
    'Are the documented failure probabilities traceable to evidence, or are they institutional numbers produced to satisfy the acceptance procedure?',
    'Independent engineering audit of the estimates: the O-ring erosion history, the temperature dependence of joint resiliency, and the derivation of the figures presented to the launch decision.',
    'If the numbers are not evidence-bearing, ''informed'' acceptance is nominal and the constraint''s extraction moves toward the snare end; if they are, the acceptance procedure is doing genuine epistemic work and its coordination component is larger.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(probability_estimate_validity, empirical, 'Whether accepted probabilities are evidence-bearing or institutional.').

omega_variable(
    risk_bearer_consent_gap,
    'Does acceptance by informed decision-makers legitimate a launch when the people who bear the catastrophic consequence are not among the acceptors?',
    'Normative analysis plus institutional comparison: whether an acceptance requirement that includes crew representation, a crew veto, or an independent safety authority with refusal power produces different outcomes.',
    'If acceptance without the risk-bearers is insufficient, the arrangement''s suppression is higher and its coordination component smaller; if acceptance by accountable officials is sufficient, the crew seat''s directionality drops toward symmetric and the extraction is mostly epistemic rather than structural.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(risk_bearer_consent_gap, preference, 'Whether legitimate acceptance must include the risk bearers.').

omega_variable(
    exclusion_mechanism,
    'Is the engineers'' exclusion from the launch decision structural (review chain, sign-off authority) or internalized (once the process asks for a number, dissent is reshaped into an estimate and then discounted)?',
    'Exit-trajectory comparison: whether dissenters who leave the review still raise objections publicly, and whether objections framed as probabilities fare differently from objections framed categorically.',
    'If exclusion is internalized, the constraint''s effective suppression is higher than the structural measure suggests and persists even when engineers are formally heard; if structural, opening a channel would materially change the outcome.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(exclusion_mechanism, empirical, 'Structural vs. internalized exclusion of engineering dissent.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(rogers_commission_findings__actuarial_risk_acceptance, 0, 40).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(roge_tr_t0, rogers_commission_findings__actuarial_risk_acceptance, theater_ratio, 0, 0.14).
narrative_ontology:measurement(roge_tr_t8, rogers_commission_findings__actuarial_risk_acceptance, theater_ratio, 8, 0.19).
narrative_ontology:measurement(roge_tr_t16, rogers_commission_findings__actuarial_risk_acceptance, theater_ratio, 16, 0.24).
narrative_ontology:measurement(roge_tr_t24, rogers_commission_findings__actuarial_risk_acceptance, theater_ratio, 24, 0.29).
narrative_ontology:measurement(roge_tr_t32, rogers_commission_findings__actuarial_risk_acceptance, theater_ratio, 32, 0.34).
narrative_ontology:measurement(roge_tr_t40, rogers_commission_findings__actuarial_risk_acceptance, theater_ratio, 40, 0.4).

% Extraction over time
narrative_ontology:measurement(roge_be_t0, rogers_commission_findings__actuarial_risk_acceptance, base_extractiveness, 0, 0.38).
narrative_ontology:measurement(roge_be_t8, rogers_commission_findings__actuarial_risk_acceptance, base_extractiveness, 8, 0.43).
narrative_ontology:measurement(roge_be_t16, rogers_commission_findings__actuarial_risk_acceptance, base_extractiveness, 16, 0.48).
narrative_ontology:measurement(roge_be_t24, rogers_commission_findings__actuarial_risk_acceptance, base_extractiveness, 24, 0.53).
narrative_ontology:measurement(roge_be_t32, rogers_commission_findings__actuarial_risk_acceptance, base_extractiveness, 32, 0.58).
narrative_ontology:measurement(roge_be_t40, rogers_commission_findings__actuarial_risk_acceptance, base_extractiveness, 40, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(roge_su_t0, rogers_commission_findings__actuarial_risk_acceptance, suppression_requirement, 0, 0.33).
narrative_ontology:measurement(roge_su_t8, rogers_commission_findings__actuarial_risk_acceptance, suppression_requirement, 8, 0.38).
narrative_ontology:measurement(roge_su_t16, rogers_commission_findings__actuarial_risk_acceptance, suppression_requirement, 16, 0.43).
narrative_ontology:measurement(roge_su_t24, rogers_commission_findings__actuarial_risk_acceptance, suppression_requirement, 24, 0.48).
narrative_ontology:measurement(roge_su_t32, rogers_commission_findings__actuarial_risk_acceptance, suppression_requirement, 32, 0.52).
narrative_ontology:measurement(roge_su_t40, rogers_commission_findings__actuarial_risk_acceptance, suppression_requirement, 40, 0.56).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(rogers_commission_findings__actuarial_risk_acceptance, information_standard).
narrative_ontology:affects_constraint(rogers_commission_findings__actuarial_risk_acceptance, rogers_commission_findings__engineering_absolute_threshold).
narrative_ontology:affects_constraint(rogers_commission_findings__actuarial_risk_acceptance, rogers_commission_findings__management_compliance_narrative).

% DUAL FORMULATION NOTE:
% Shared kernel rogers_commission_findings; three readings instantiate different epsilon values on the same referent (the standing launch-decision arrangement). This actuarial reading locates legitimacy in documented acceptance and therefore measures extractiveness through risk transfer and estimate validity; the engineering reading locates the requirement in a technical limit and would attribute extraction to managerial override of engineering judgment; the compliance reading makes the arrangement mostly a legitimating narrative and would show a higher theater component. They are linked so that contamination or degradation of one reading's evidence propagates to the others.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
