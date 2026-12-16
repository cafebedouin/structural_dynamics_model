% ============================================================================
% CONSTRAINT STORY: ai_alignment_commitment__safety_control_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-14
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_ai_alignment_commitment__safety_control_reading, []).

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
 *   constraint_id: ai_alignment_commitment__safety_control_reading
 *   human_readable: Frontier AI Safety-Control Alignment Commitment (one reading of the alignment kernel)
 *   domain: technology/ai-governance
 *
 * SUMMARY:
 *   The alignment commitment is a stabilized public commitment that advanced
 *   AI systems should be built and deployed so that they remain answerable to
 *   human intent. This story instantiates ONE reading of that kernel: the
 *   safety-control reading, which identifies alignment with the prevention of
 *   catastrophic loss of control. Under this reading the moral patient is
 *   humanity as a whole, including future generations, and the operative
 *   question is whether oversight can scale with capability. The reading is
 *   carried by an institutional apparatus: frontier labs that set risk
 *   thresholds and publish safety cases, a research community whose expertise
 *   is defined by the control problem, third-party evaluators, and safety
 *   institutes that consume lab-provided evidence. People already exposed to
 *   AI harms, the workers who produce safety data, and future generations
 *   bear costs without a seat. The base metrics describe the arrangement's
 *   actual operation, not the reading's self-description; the claimed type
 *   and the metric profile are authored independently, and any divergence
 *   between them is the measurement the corpus exists to take.
 *
 * KEY AGENTS:
 *   - frontier_labs: Primary beneficiary and agenda setter (institutional/arbitrage) â sets thresholds, drafts safety cases, captures the legitimacy warrant and deployment revenue
 *   - safety_control_research_community: Beneficiary (organized/constrained) â collects funding and prestige from the control framing; career-bound to it
 *   - ai_safety_institutes: Observer (institutional/constrained) â evaluates and standardizes but depends on lab-granted access to models and evidence
 *   - present_harm_communities: Payer (powerless/constrained) â bear present-day harms classified as out of scope by the control framing
 *   - humanity_including_future_generations: Nominal beneficiary and actual payer (powerless/trapped) â the object of protection claimed on its behalf, with no seat and no exit
 *   - data_annotation_workers: Payer (powerless/constrained) â supply the human labor behind safety training and red-teaming at low pay and psychological cost
 *   - ethics_justice_alignment_researchers: Excluded (moderate/constrained) â hold the rival reading, routed away from threshold-setting
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(ai_alignment_commitment__safety_control_reading, 0.62).
domain_priors:suppression_score(ai_alignment_commitment__safety_control_reading, 0.55).
domain_priors:theater_ratio(ai_alignment_commitment__safety_control_reading, 0.52).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(ai_alignment_commitment__safety_control_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(ai_alignment_commitment__safety_control_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(ai_alignment_commitment__safety_control_reading, theater_ratio, 0.52).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(ai_alignment_commitment__safety_control_reading, accessibility_collapse, 0.42).
narrative_ontology:constraint_metric(ai_alignment_commitment__safety_control_reading, resistance, 0.48).

% --- Constraint claim ---
narrative_ontology:constraint_claim(ai_alignment_commitment__safety_control_reading, tangled_rope).
narrative_ontology:human_readable(ai_alignment_commitment__safety_control_reading, "Frontier AI Safety-Control Alignment Commitment (one reading of the alignment kernel)").
narrative_ontology:topic_domain(ai_alignment_commitment__safety_control_reading, "technology/ai-governance").

domain_priors:requires_active_enforcement(ai_alignment_commitment__safety_control_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(ai_alignment_commitment__safety_control_reading, 'b1d76e3e-c0ef-40cc-b740-9787406ed26b').
narrative_ontology:cs_kernel_codification('b1d76e3e-c0ef-40cc-b740-9787406ed26b', formalized).
narrative_ontology:cs_authority_grounding('b1d76e3e-c0ef-40cc-b740-9787406ed26b', expertise).
narrative_ontology:cs_interpretation_layer_present('b1d76e3e-c0ef-40cc-b740-9787406ed26b').
narrative_ontology:cs_reading_relation('b1d76e3e-c0ef-40cc-b740-9787406ed26b', ai_alignment_commitment__ethics_justice_reading, influences).
narrative_ontology:cs_reading_relation('b1d76e3e-c0ef-40cc-b740-9787406ed26b', ai_alignment_commitment__integrated_reading, coexists_with).
narrative_ontology:cs_axiom('b1d76e3e-c0ef-40cc-b740-9787406ed26b', foundational, catastrophic_control_is_the_primary_alignment_problem).
narrative_ontology:cs_axiom_status(catastrophic_control_is_the_primary_alignment_problem, holdable).
narrative_ontology:cs_axiom_grounding('b1d76e3e-c0ef-40cc-b740-9787406ed26b', catastrophic_control_is_the_primary_alignment_problem, empirically_contingent).
narrative_ontology:cs_axiom('b1d76e3e-c0ef-40cc-b740-9787406ed26b', foundational, future_generations_hold_moral_standing).
narrative_ontology:cs_axiom_status(future_generations_hold_moral_standing, holdable).
narrative_ontology:cs_axiom_grounding('b1d76e3e-c0ef-40cc-b740-9787406ed26b', future_generations_hold_moral_standing, deontological).
narrative_ontology:cs_axiom('b1d76e3e-c0ef-40cc-b740-9787406ed26b', secondary, human_oversight_must_scale_with_capability).
narrative_ontology:cs_axiom_status(human_oversight_must_scale_with_capability, holdable).
narrative_ontology:cs_axiom_grounding('b1d76e3e-c0ef-40cc-b740-9787406ed26b', human_oversight_must_scale_with_capability, instrumental).
narrative_ontology:cs_reference_frame('b1d76e3e-c0ef-40cc-b740-9787406ed26b', meaningful_human_control_frame).
narrative_ontology:cs_drift_state('b1d76e3e-c0ef-40cc-b740-9787406ed26b', contemporary_frontier_scaling_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('b1d76e3e-c0ef-40cc-b740-9787406ed26b', '').
narrative_ontology:cs_kernel_id(ai_alignment_commitment__safety_control_reading, ai_alignment_commitment).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(ai_alignment_commitment__safety_control_reading, frontier_labs).
narrative_ontology:constraint_beneficiary(ai_alignment_commitment__safety_control_reading, safety_control_research_community).
narrative_ontology:constraint_victim(ai_alignment_commitment__safety_control_reading, present_harm_communities).
narrative_ontology:constraint_victim(ai_alignment_commitment__safety_control_reading, humanity_including_future_generations).
narrative_ontology:constraint_victim(ai_alignment_commitment__safety_control_reading, data_annotation_workers).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(ai_alignment_commitment__safety_control_reading, humanity_including_future_generations).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Develops and deploys frontier models, drafts the safety cases, and sets the risk thresholds that define when a model is judged too dangerous to release. Publishes voluntary commitments that regulators then treat as the state of the art and administers the evaluations that determine what counts as evidence of safety. Receives the legitimacy of operating under a safety warrant and captures the deployment revenue that warrant permits; can shift development across jurisdictions, so its exposure to any single regulator is limited.
narrative_ontology:constraint_stakeholder(ai_alignment_commitment__safety_control_reading, frontier_labs, agenda_setter,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(ai_alignment_commitment__safety_control_reading, frontier_labs, beneficiary).

% Works on control evaluations, interpretability, scalable oversight, and red-teaming inside labs, universities, and nonprofits. Its funding, headcount, and professional prestige depend on the control framing remaining the central statement of the alignment problem; leaving that framing means leaving the center of the field. Its working horizon is biographical while the risk horizon it studies is civilizational.
narrative_ontology:constraint_stakeholder(ai_alignment_commitment__safety_control_reading, safety_control_research_community, beneficiary,
    organized, biographical, constrained, global).

% Government and intergovernmental bodies that evaluate frontier models, run standards processes, and convert lab commitments into regulatory expectations. Their access to models and to evidence is granted by the labs, which bounds what they can independently verify. They neither collect the deployment gains nor bear the harms directly, and they cannot compel disclosure beyond what the legal framework grants.
narrative_ontology:constraint_stakeholder(ai_alignment_commitment__safety_control_reading, ai_safety_institutes, observer,
    institutional, generational, constrained, national).

% People already affected by automated decision systems in hiring, credit, benefits, policing, and content moderation. Their harms are typically classified under the control framing as out of scope, or as separate ethics work, so the resources that might mitigate them flow elsewhere. Legal recourse exists in some jurisdictions, but exposure to the systems does not end with it.
narrative_ontology:constraint_stakeholder(ai_alignment_commitment__safety_control_reading, present_harm_communities, payer,
    powerless, biographical, constrained, local).

% The nominal object of protection: catastrophic risk reduction is claimed on its behalf. It has no seat where thresholds are set and bears the residual risk if the control work fails or is overstated. There is no exit from a shared planetary risk, and future generations are represented by no one who can be held accountable to them.
narrative_ontology:constraint_stakeholder(ai_alignment_commitment__safety_control_reading, humanity_including_future_generations, payer,
    powerless, civilizational, trapped, universal).
narrative_ontology:stakeholder_secondary_role(ai_alignment_commitment__safety_control_reading, humanity_including_future_generations, beneficiary).

% Produces the human-labeled safety data behind red-teaming and preference training, frequently on short-term contracts at low pay. Absorbs the psychological burden of screening violent and abusive content so that safety training can be reported as an engineering result. Leaving the job is formally possible; economic alternatives are thin and the work is dispersed across many jurisdictions.
narrative_ontology:constraint_stakeholder(ai_alignment_commitment__safety_control_reading, data_annotation_workers, payer,
    powerless, immediate, constrained, global).

% Argue that alignment includes present-day harm, bias, and distributive justice, and that a control-only framing defines those problems out of the field. They remain in the conversation but are routed to ethics panels and side budgets rather than to the threshold-setting process. Exit into adjacent fields is available but costs them the alignment label and the funding attached to it.
narrative_ontology:constraint_stakeholder(ai_alignment_commitment__safety_control_reading, ethics_justice_alignment_researchers, excluded,
    moderate, biographical, constrained, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(ai_alignment_commitment__safety_control_reading, frontier_labs).
narrative_ontology:fixing_cost_class(ai_alignment_commitment__safety_control_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared technical vocabulary and evaluation practice for what counts as a dangerously capable model, plus a common oversight architecture (control evaluations, interpretability, red-teaming, safety cases), so that labs, researchers, and regulators can coordinate on deployment thresholds instead of each improvising a private account of risk.
% TRANSFER_FUNCTION: Moves money, talent, attention, and legitimacy: public, philanthropic, and industry funding, researcher labor, and regulatory trust flow into control-oriented safety work and to the labs that perform it; deferred present-day harms and residual catastrophic risk flow back onto populations, workers, and future generations who have no seat at the threshold-setting table.
% ABSENT_VOICES: Communities already harmed by AI systems, the data workers who produce safety training material, and future generations have no seat where risk thresholds are set. Ethics-and-justice alignment researchers are present in the discourse but structurally classified as outside the alignment problem's scope, so any apparent consensus on the control framing is partly an artifact of who was not in the room.
% DISAPPEARANCE_RATIONALE: If the safety-control alignment commitment vanished overnight, the labs' safety warrants, the third-party evaluation industry, the national safety institutes built on top of them, and the funding flows would all reorganize within months. Deployment would proceed without even the present evaluation apparatus, and the public argument over what counts as a safe AI system would have to be rebuilt from a much thinner base.
% FOUNDING_PROBLEM: Advanced AI systems may acquire capabilities that defeat human oversight, and there was no shared technical account of how to keep such systems under meaningful human control.
% FOUNDING_PROBLEM_CORROBORATION: Independent technical work from outside the labs (academic control evaluations, third-party evaluators, interpretability groups) attests that oversight-subversion remains an unsolved problem, corroborating live status. Critics from the ethics-justice reading, together with present-harm researchers, attest that the catastrophic framing has displaced the present-day harms the same commitment also named, and that no beneficiary-independent source attests the control framing alone discharges the commitment. The labs' own safety cases are not independent corroboration: they are the beneficiary's attestation of its own warrant.
narrative_ontology:disappearance_verdict(ai_alignment_commitment__safety_control_reading, world_rearranges).
narrative_ontology:founding_problem_status(ai_alignment_commitment__safety_control_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(ai_alignment_commitment__safety_control_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(ai_alignment_commitment__safety_control_reading, 'none', 1).
narrative_ontology:epsilon_provenance(ai_alignment_commitment__safety_control_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(ai_alignment_commitment__safety_control_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(ai_alignment_commitment__safety_control_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(ai_alignment_commitment__safety_control_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.62: the arrangement converts a real technical problem into a warrant that permits deployment, and the resources committed to speculative future harm mitigation are drawn from the pool that would otherwise address present harms. Suppression is 0.55 rather than higher because the enforcement is soft and administrative (funding gatekeeping, evaluation access, standards embedding) rather than coercive; it rises over the interval as voluntary commitments harden into regulatory expectation. Theater is 0.52: control evaluations, safety cases, and red-team reports are genuine work, but a substantial share of them do not bind the deployment decision, because thresholds are written by the party that must clear them. Accessibility collapse is 0.42: the justice framing remains live and publicly argued, so alternatives have not closed, but the alignment label and its funding have largely been captured. Resistance is 0.48: active pushback comes from justice-oriented researchers, open-source and transparency advocates, and civil society, and is weaker than the arrangement's institutional weight. Claim and metrics are independent: tangled_rope is claimed because I judge a genuine coordination function to coexist with asymmetric extraction, while the metrics record how much extraction is actually present. All three tracked series share one time grid (0, 4, 8, 12, 16, 20, 24) so no metric is sampled on a private grid; the trajectory is a smoothed institutionalization curve, not a year-by-year series.
 *
 * PERSPECTIVAL GAP:
 *   From the lab seat this is genuine coordination: a real and unresolved technical problem, addressed with engineering, and the safety case is the honest record of what is known. From the research community's seat it is a productive field with a hard problem at its center. From the present-harm seat it is a classification machinery that defines their harms out of scope and redirects the resources that would address them. From humanity's seat it is a promise of protection made without a representative, backed by a threshold set by the party that profits from clearing it. The engine computes these divergences from the structural data; the authored claim does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   Frontier labs sit near the beneficiary end: they administer the constraint, collect the legitimacy and revenue, and hold arbitrage-grade exit across jurisdictions, so effective extraction is damped for them even though they are inside the apparatus. The safety-control research community is also beneficiary-side but with constrained exit, since its human capital is specific to the framing, which puts it nearer the symmetric point than the labs. Present-harm communities, data annotation workers, and humanity-including-future-generations are target-side: they bear costs with little or no exit, and the identity-locked/trapped modulation pushes them toward the full-target end. Ethics-justice researchers are target-side in a weaker sense: they are excluded from agenda setting but retain some professional mobility. The safety institutes are structurally symmetric: they neither collect the gains nor bear the harms, and their dependence on lab-granted evidence keeps them from being a genuine counterweight.
 *
 * MANDATROPHY ANALYSIS:
 *   No mandatrophy declaration is made and base_properties.mandatrophy_resolved is left unset. The founding problem (oversight that fails to scale with capability) is judged live, and the disappearance verdict is world_rearranges, so the R5 mismatch consumer does not fire a capture or zombie flag. That is deliberate rather than charitable: the technical problem is real and independently corroborated. What the theater ratio records is a different failure mode: partial ritualization of the enforcement, where the evaluation apparatus is real but non-binding. If the founding problem were later judged dead while the apparatus continued to rearrange the world around deployment warrants, the mismatch check would be the right place for the capture flag to appear.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This constraint is one reading (safety_control_reading) of kernel ai_alignment_commitment. Where exactly do the sibling readings differ structurally from it, and does the difference sit in the object of the commitment or in the facts about it?',
    'Generate the sibling readings (ethics_justice_reading, integrated_reading) as separate constraints over the same referent and compare their victim sets, beneficiary sets, and epsilon values against this one. A sibling reading would change the victim set (present-harm populations and affected groups rather than humanity-as-whole) and the beneficiary structure (affected communities and justice practitioners rather than labs and the control research community). The disagreement is located in what the commitment is about: the distribution of control over future systems versus the distribution of harm from present ones.',
    'If the readings differ only in emphasis, they share a referent and an integrated constraint could carry both. If they differ in who the victims and beneficiaries are, the kernel is genuinely contested and the corpus should carry each reading as its own constraint linked by network edges rather than as one story with a scope parameter.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Location of the structural disagreement between this reading and its sibling readings of the same kernel.').

omega_variable(
    control_risk_vs_present_harm_tradeoff,
    'Does the resource shift toward catastrophic-control work actually reduce expected loss more than equivalent spending on present-day harm mitigation would?',
    'Comparative risk accounting: quantified catastrophic-risk estimates with their wide error bars, set against measured present-day harm burdens, plus evidence on whether control techniques transfer into deployment-time safety practice rather than staying in the evaluation suite.',
    'If control work dominates on expected loss, much of the measured extraction is coordination cost and the case moves toward rope. If it does not, the arrangement is extraction justified by a speculative harm claim, and the omission of present harms becomes the central finding rather than a scoping choice.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(control_risk_vs_present_harm_tradeoff, empirical, 'Whether control-oriented spending buys more expected risk reduction than present-harm mitigation.').

omega_variable(
    framing_versus_institutionalization,
    'Is the measured extraction a property of the safety-control reading itself, or of the lab-dominated institutions that currently carry it?',
    'Compare a lab-funded safety apparatus against an independent one (publicly funded safety institutes, academic control research without deployment authority) on the same structural metrics. If an independent apparatus shows substantially lower extraction, the reading is separable from its carrier.',
    'If separable, the extraction belongs to the labs and not to the control framing, and the recommended decomposition is a family of stories rather than one. If not separable, the control framing itself does the extracting and the tangled-rope classification is intrinsic to the reading.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(framing_versus_institutionalization, conceptual, 'Whether the extraction belongs to the reading or to its institutional carrier.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(ai_alignment_commitment__safety_control_reading, 0, 24).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(ai_a_tr_t0, ai_alignment_commitment__safety_control_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(ai_a_tr_t4, ai_alignment_commitment__safety_control_reading, theater_ratio, 4, 0.25).
narrative_ontology:measurement(ai_a_tr_t8, ai_alignment_commitment__safety_control_reading, theater_ratio, 8, 0.3).
narrative_ontology:measurement(ai_a_tr_t12, ai_alignment_commitment__safety_control_reading, theater_ratio, 12, 0.36).
narrative_ontology:measurement(ai_a_tr_t16, ai_alignment_commitment__safety_control_reading, theater_ratio, 16, 0.42).
narrative_ontology:measurement(ai_a_tr_t20, ai_alignment_commitment__safety_control_reading, theater_ratio, 20, 0.47).
narrative_ontology:measurement(ai_a_tr_t24, ai_alignment_commitment__safety_control_reading, theater_ratio, 24, 0.52).

% Extraction over time
narrative_ontology:measurement(ai_a_be_t0, ai_alignment_commitment__safety_control_reading, base_extractiveness, 0, 0.28).
narrative_ontology:measurement(ai_a_be_t4, ai_alignment_commitment__safety_control_reading, base_extractiveness, 4, 0.36).
narrative_ontology:measurement(ai_a_be_t8, ai_alignment_commitment__safety_control_reading, base_extractiveness, 8, 0.43).
narrative_ontology:measurement(ai_a_be_t12, ai_alignment_commitment__safety_control_reading, base_extractiveness, 12, 0.49).
narrative_ontology:measurement(ai_a_be_t16, ai_alignment_commitment__safety_control_reading, base_extractiveness, 16, 0.55).
narrative_ontology:measurement(ai_a_be_t20, ai_alignment_commitment__safety_control_reading, base_extractiveness, 20, 0.59).
narrative_ontology:measurement(ai_a_be_t24, ai_alignment_commitment__safety_control_reading, base_extractiveness, 24, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(ai_a_su_t0, ai_alignment_commitment__safety_control_reading, suppression_requirement, 0, 0.15).
narrative_ontology:measurement(ai_a_su_t4, ai_alignment_commitment__safety_control_reading, suppression_requirement, 4, 0.22).
narrative_ontology:measurement(ai_a_su_t8, ai_alignment_commitment__safety_control_reading, suppression_requirement, 8, 0.3).
narrative_ontology:measurement(ai_a_su_t12, ai_alignment_commitment__safety_control_reading, suppression_requirement, 12, 0.38).
narrative_ontology:measurement(ai_a_su_t16, ai_alignment_commitment__safety_control_reading, suppression_requirement, 16, 0.45).
narrative_ontology:measurement(ai_a_su_t20, ai_alignment_commitment__safety_control_reading, suppression_requirement, 20, 0.5).
narrative_ontology:measurement(ai_a_su_t24, ai_alignment_commitment__safety_control_reading, suppression_requirement, 24, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(ai_alignment_commitment__safety_control_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(ai_alignment_commitment__safety_control_reading, ai_alignment_commitment__ethics_justice_reading).
narrative_ontology:affects_constraint(ai_alignment_commitment__safety_control_reading, ai_alignment_commitment__integrated_reading).

% DUAL FORMULATION NOTE:
% The alignment commitment decomposes into readings that share a referent but not a victim set or beneficiary set. This reading (safety_control_reading) is upstream of the ethics_justice_reading in resource terms: it captures the alignment label, the funding, and the threshold-setting process, which changes the operating environment of the justice reading without refuting it. The integrated_reading is downstream of both, arising as a response to their competition, and coexists with this one as a live position rather than being foreclosed by it. Each reading carries its own epsilon and its own stakeholder set; the family should be read together, never averaged.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
