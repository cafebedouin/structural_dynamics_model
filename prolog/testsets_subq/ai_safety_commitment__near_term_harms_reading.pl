% ============================================================================
% CONSTRAINT STORY: ai_safety_commitment__near_term_harms_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_ai_safety_commitment__near_term_harms_reading, []).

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
 *   constraint_id: ai_safety_commitment__near_term_harms_reading
 *   human_readable: AI Safety Commitment (Near-Term Harms Reading)
 *   domain: technology/ai-governance
 *
 * SUMMARY:
 *   The AI safety commitment is the standing arrangement by which labs,
 *   funders, policy bodies and research communities decide what counts as a
 *   risk from AI and who is responsible for it. Read through the near-term
 *   harms lens, the arrangement currently allocates the bulk of its
 *   protective capacity to speculative future-system risk while
 *   already-deployed systems produce documented, measurable harm:
 *   discriminatory classifiers in hiring, credit, benefits and policing;
 *   exploitative data-annotation and content-moderation labor; and
 *   recommender-driven misinformation. A claimed coordination function (a
 *   shared vocabulary for risk) operates as a gate that determines which
 *   harms are legible and which communities are heard, and the firms whose
 *   products generate the harms both administer the voluntary commitments and
 *   collect the legitimacy those commitments confer. Persistence depends on
 *   active enforcement: funding panels, conference prestige, policy access,
 *   and the framing of near-term work as applied ethics rather than safety.
 *
 * KEY AGENTS:
 *   - - frontier_ai_developers: beneficiary/agenda_setter (institutional/arbitrage) - deploy the systems, write the voluntary commitments, collect legitimacy and forbearance
 *   - - long_horizon_funding_network: agenda_setter (powerful/mobile) - directs grants, prestige and hiring toward futures work
 *   - - data_and_content_workers: payer (powerless/trapped) - supply the labor that makes the systems usable, bear exposure and suppressed wages
 *   - - communities_under_algorithmic_decision_making: payer (powerless/constrained) - scored and screened by deployed systems, bear denials and undisclosed bases
 *   - - misinformation_exposed_publics: payer (moderate/constrained) - absorb the epistemic cost of amplified falsehood
 *   - - near_term_harms_researchers: excluded (moderate/constrained) - produce the evidence that is cited but not funded
 *   - - ai_regulators: analytical observer (institutional/analytical) - hold legal authority, depend on the establishment's vocabulary
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(ai_safety_commitment__near_term_harms_reading, 0.68).
domain_priors:suppression_score(ai_safety_commitment__near_term_harms_reading, 0.58).
domain_priors:theater_ratio(ai_safety_commitment__near_term_harms_reading, 0.52).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(ai_safety_commitment__near_term_harms_reading, extractiveness, 0.68).
narrative_ontology:constraint_metric(ai_safety_commitment__near_term_harms_reading, suppression_requirement, 0.58).
narrative_ontology:constraint_metric(ai_safety_commitment__near_term_harms_reading, theater_ratio, 0.52).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(ai_safety_commitment__near_term_harms_reading, accessibility_collapse, 0.44).
narrative_ontology:constraint_metric(ai_safety_commitment__near_term_harms_reading, resistance, 0.62).

% --- Constraint claim ---
narrative_ontology:constraint_claim(ai_safety_commitment__near_term_harms_reading, tangled_rope).
narrative_ontology:human_readable(ai_safety_commitment__near_term_harms_reading, "AI Safety Commitment (Near-Term Harms Reading)").
narrative_ontology:topic_domain(ai_safety_commitment__near_term_harms_reading, "technology/ai-governance").

domain_priors:requires_active_enforcement(ai_safety_commitment__near_term_harms_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(ai_safety_commitment__near_term_harms_reading, '559bc242-7ba9-4dc3-acd9-e39ab551bfbe').
narrative_ontology:cs_kernel_codification('559bc242-7ba9-4dc3-acd9-e39ab551bfbe', distributed).
narrative_ontology:cs_authority_grounding('559bc242-7ba9-4dc3-acd9-e39ab551bfbe', expertise).
narrative_ontology:cs_interpretation_layer_present('559bc242-7ba9-4dc3-acd9-e39ab551bfbe').
narrative_ontology:cs_reading_relation('559bc242-7ba9-4dc3-acd9-e39ab551bfbe', ai_safety_commitment__existential_risk_reading, influences).
narrative_ontology:cs_reading_relation('559bc242-7ba9-4dc3-acd9-e39ab551bfbe', ai_safety_commitment__dual_priority_reading, coexists_with).
narrative_ontology:cs_axiom('559bc242-7ba9-4dc3-acd9-e39ab551bfbe', foundational, documented_present_harms_define_the_safety_agenda).
narrative_ontology:cs_axiom_status(documented_present_harms_define_the_safety_agenda, holdable).
narrative_ontology:cs_axiom_grounding('559bc242-7ba9-4dc3-acd9-e39ab551bfbe', documented_present_harms_define_the_safety_agenda, empirically_contingent).
narrative_ontology:cs_axiom('559bc242-7ba9-4dc3-acd9-e39ab551bfbe', secondary, affected_populations_hold_standing_priority_over_speculative_futures).
narrative_ontology:cs_axiom_status(affected_populations_hold_standing_priority_over_speculative_futures, holdable).
narrative_ontology:cs_axiom_grounding('559bc242-7ba9-4dc3-acd9-e39ab551bfbe', affected_populations_hold_standing_priority_over_speculative_futures, deontological).
narrative_ontology:cs_reference_frame('559bc242-7ba9-4dc3-acd9-e39ab551bfbe', deployed_system_accountability).
narrative_ontology:cs_drift_state('559bc242-7ba9-4dc3-acd9-e39ab551bfbe', frontier_capability_era, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('559bc242-7ba9-4dc3-acd9-e39ab551bfbe', '').
narrative_ontology:cs_kernel_id(ai_safety_commitment__near_term_harms_reading, ai_safety_commitment).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(ai_safety_commitment__near_term_harms_reading, frontier_ai_developers).
narrative_ontology:constraint_beneficiary(ai_safety_commitment__near_term_harms_reading, long_horizon_funding_network).
narrative_ontology:constraint_victim(ai_safety_commitment__near_term_harms_reading, data_and_content_workers).
narrative_ontology:constraint_victim(ai_safety_commitment__near_term_harms_reading, communities_under_algorithmic_decision_making).
narrative_ontology:constraint_victim(ai_safety_commitment__near_term_harms_reading, misinformation_exposed_publics).
narrative_ontology:constraint_vindicates(ai_safety_commitment__near_term_harms_reading, frontier_risk_primacy_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Build and deploy the systems that produce the documented harms, draft their own safety commitments and evaluation policies, and staff the safety teams whose priorities the commitment reflects. Collect legitimacy from the existence of a safety discipline and forbearance from regulators on the strength of the claim that the field is self-governing. Can relocate staff, compute and legal entities across jurisdictions, and can present product-level mitigation as safety work.
narrative_ontology:constraint_stakeholder(ai_safety_commitment__near_term_harms_reading, frontier_ai_developers, beneficiary,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(ai_safety_commitment__near_term_harms_reading, frontier_ai_developers, agenda_setter).

% Directs grants, fellowships, conference prestige and hiring pipelines toward alignment and existential-risk research. Sets what counts as a serious safety question through the composition of review panels and the size of prize purses. Holds no regulatory authority, but shapes the career incentives of everyone who does safety work. Its resources are mobile: it can move between institutions, causes and jurisdictions without bearing any of the harms.
narrative_ontology:constraint_stakeholder(ai_safety_commitment__near_term_harms_reading, long_horizon_funding_network, agenda_setter,
    powerful, generational, mobile, global).

% Label training data, filter graphic content and rate model outputs, often through layered subcontracting with suppressed wages, psychological exposure and non-disclosure terms. Bear the labor cost of the systems whose safety is being assessed, and are rarely counted as subjects of safety research at all. Exit is blocked by geography, income dependency and the subcontracting structure that keeps the employer out of view.
narrative_ontology:constraint_stakeholder(ai_safety_commitment__near_term_harms_reading, data_and_content_workers, payer,
    powerless, immediate, trapped, global).

% Are scored, ranked or screened by automated systems in benefits eligibility, hiring, credit, housing, policing and healthcare. Bear the denials, the mistaken flags and the burden of appealing decisions whose basis is not disclosed. Can sometimes contest individual decisions, but cannot exit the systems; opting out is not offered by the agencies and firms that adopt them.
narrative_ontology:constraint_stakeholder(ai_safety_commitment__near_term_harms_reading, communities_under_algorithmic_decision_making, payer,
    powerless, biographical, constrained, national).

% Absorb the epistemic and sometimes physical cost of synthetic and amplified falsehood: contested elections, medical confusion, harassment campaigns. Individually can choose platforms, but cannot choose whether the information environment contains the content, and the ranking systems that distribute it are not under their control.
narrative_ontology:constraint_stakeholder(ai_safety_commitment__near_term_harms_reading, misinformation_exposed_publics, payer,
    moderate, biographical, constrained, global).

% Do the auditing, fairness measurement, red-teaming and labor research that documents present harms. Are cited as evidence that the field cares about these problems while funding, headcount and prestige flow to speculative alignment work. Can move to civil society, regulation or product teams, but leaving the research conversation means losing the audience that would act on the findings.
narrative_ontology:constraint_stakeholder(ai_safety_commitment__near_term_harms_reading, near_term_harms_researchers, excluded,
    moderate, biographical, constrained, global).

% Receive testimony and draft rules addressing transparency, documentation and frontier-risk reporting. Hold legal authority over deployment in some jurisdictions but thin enforcement capacity and limited access to model internals. Their work is shaped by the technical vocabulary the safety establishment supplies, which determines what they can see and ask about.
narrative_ontology:constraint_stakeholder(ai_safety_commitment__near_term_harms_reading, ai_regulators, observer,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(ai_safety_commitment__near_term_harms_reading, frontier_ai_developers).
narrative_ontology:fixing_cost_class(ai_safety_commitment__near_term_harms_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains shared standards of evidence, vocabulary and institutional capacity for identifying and mitigating risks from AI systems: safety teams, evaluation methods, disclosure norms, and a standing policy conversation about what counts as an AI harm and who is responsible for it.
% TRANSFER_FUNCTION: Moves money, prestige, talent and regulatory attention toward speculative future-system risk and away from auditing, labor protection and civil-rights work; confers legitimacy on the firms deploying the systems; and converts the underpaid labor of data and content workers into capability that is then assessed for safety without them.
% ABSENT_VOICES: Data and content workers, and the communities scored by automated systems, are largely absent from the rooms where safety agendas and voluntary commitments are set. Their objections reach the conversation through advocates, litigation and occasional labor organizing, not through a seat at the funding or standard-setting table.
% DISAPPEARANCE_RATIONALE: If the commitment vanished overnight, the funding streams, safety teams, evaluation regimes, policy narratives and career structures built on it would redistribute immediately: research capacity would move either toward applied accountability work or toward unconstrained deployment, the deploying firms would lose the legitimacy cover they now enjoy, and regulators would face a different evidentiary landscape. The harms themselves would not vanish, but the arrangement that determines who studies them and who is heard would reorganize.
% FOUNDING_PROBLEM: Deployed AI systems were producing measurable harm (biased classifiers, exploitative data labor, amplified misinformation) with no shared vocabulary, no safety discipline and no basis for policy response.
% FOUNDING_PROBLEM_CORROBORATION: Frontier developers and the funding network attest that the founding problem has been superseded by the control problem of future systems and that present harms are handled downstream by product and trust-and-safety teams. Near-term harms researchers, labor organizers and civil-rights advocates attest the original problem is unsolved and that the arrangement has reoriented away from it. Independent corroboration from outside the beneficiary set includes public audit studies, discrimination litigation, worker testimony, journalism documenting deployed-system harms, and regulatory filings.
narrative_ontology:disappearance_verdict(ai_safety_commitment__near_term_harms_reading, world_rearranges).
narrative_ontology:founding_problem_status(ai_safety_commitment__near_term_harms_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(ai_safety_commitment__near_term_harms_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(ai_safety_commitment__near_term_harms_reading, 'none', 1).
narrative_ontology:epsilon_provenance(ai_safety_commitment__near_term_harms_reading, 0.68, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(ai_safety_commitment__near_term_harms_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(ai_safety_commitment__near_term_harms_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(ai_safety_commitment__near_term_harms_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is high (0.68 at the interval's end) because the arrangement directs protective capacity away from harms that are already documented and borne while the deploying firms continue to operate. Suppression is moderate-high (0.58) because persistence depends on controlling what counts as a safety question rather than on direct coercion of the harmed. Theater is substantial (0.52): ethics review, safety cards and voluntary commitments consume real effort, but a growing share of that effort defends the agenda allocation rather than reducing harm. Accessibility collapse is moderate (0.44) because the near-term harms alternative genuinely exists and is practiced in academic centers, civil society and some regulators - this is not a closed system. Resistance is real (0.62) from labor organizing, civil-rights litigation and near-term researchers. All three temporal series are authored on one shared grid (0, 6, 12, 18, 24, 30), so no metric's end-state value is substituted at an earlier time point. fixing_cost is prohibitive because the actors who could reorient the agenda would bear the liability and legitimacy cost of doing so, while the beneficiaries of the reorientation do not sit at the table.
 *
 * PERSPECTIVAL GAP:
 *   From the developers' and funders' seats the commitment looks like a coordination institution they built and maintain: it harmonizes definitions, funds research, and gives regulators something to talk to. From the worker and community seats the same structure looks like a gate that decides which harms are legible, administered by parties who profit from the illegibility. The seats also differ in time horizon - the firms and funders act on generational horizons, the workers' harm is immediate, the communities' is biographical - which is part of why the harms stay low on the agenda. The engine computes this divergence from power, exit and scope; the authored claim does not adjudicate it.
 *
 * DIRECTIONALITY LOGIC:
 *   Frontier developers and the funding network sit near the beneficiary end: they collect legitimacy, agenda control and forbearance, and their exit is genuine (arbitrage for the firms, mobility for the funders), which damps effective extraction for them. Data and content workers and affected communities sit at the target end: they bear the costs, their exit is trapped or constrained, and their scope is large relative to their power, which amplifies effective extraction. Misinformation-exposed publics are intermediate: real costs, moderate capacity to change channels. Regulators are analytical: neither collecting nor paying, with institutional authority but no stake in the harms. Near-term harms researchers are a marginal seat holding the evidentiary function without the resources; their exit is a career exit, not a harm exit.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate question is whether the commitment still addresses the problem it was built for. On this reading the founding problem is live and unsolved while the arrangement's resources have migrated to a different problem. That is not yet mandatrophy in the strict sense - the function has not atrophied into pure theater, since real evaluation and policy work continues - but the cost asymmetry that produces mandatrophy is visible: whoever could reorient the agenda would bear the reorientation's cost (lost legitimacy, liability exposure), while the benefits accrue to communities who do not sit at the table. The high theater ratio and prohibitive fixing cost together mark drift toward a piton-like state rather than a functioning coordination mechanism. Classifying it as tangled rope rather than snare is deliberate: the coordination product (shared risk vocabulary, some genuine auditing) is real, so the extraction rides on a real function rather than on a pure cover story.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    reading_location_of_disagreement,
    'Is the disagreement between the readings of the ai_safety_commitment kernel about emphasis, or about the structural referent of epsilon itself?',
    'Compare the readings'' authored epsilon profiles over a common referent (the standing arrangement) together with their victim sets; if victim sets and epsilon referents diverge structurally, the readings are distinct constraints rather than perspectives on one.',
    'If they are merely emphases, the kernel should be modeled as one constraint with an observer axis; if structural, as linked sibling constraints. This story is the near_term_harms_reading of kernel ai_safety_commitment; a sibling existential_risk_reading would author low epsilon for present harms and high epsilon for speculative risk, and a dual_priority_reading would split the referent.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(reading_location_of_disagreement, conceptual, 'Where the disagreement between the near-term harms, existential risk and dual priority readings actually sits.').

omega_variable(
    framing_selection_under_determination,
    'Is the AI safety commitment best framed as the labs'' voluntary safety frameworks, the research-funding agenda, or the wider policy discourse?',
    'Check whether the three candidate framings produce the same commitment-system pattern: a voluntary-framework framing (a corporate rule-set), a funding-agenda framing (a resource allocation), and a discourse framing (an epistemic norm).',
    'The voluntary-framework framing would emphasize the labs as agenda setters and yield a snare-leaning classification; the funding-agenda framing emphasizes the funders and yields tangled rope; the discourse framing could yield a piton if the function has atrophied. This story adopts the funding-and-agenda framing because the decisive transfers documented here are prestige, attention and headcount rather than compliance with any written policy.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(framing_selection_under_determination, conceptual, 'Which layer of the AI safety commitment this constraint actually names.').

omega_variable(
    harm_attribution_counterfactual,
    'How much of the present-day harm is attributable to diverted safety attention rather than to deployment incentives that would exist regardless?',
    'Compare harm trajectories in jurisdictions or firms with mandated independent auditing against those relying on voluntary commitments, and measure whether near-term harm reduction improves when safety budgets shift.',
    'If the diversion is causally marginal, this constraint is a legitimacy mechanism rather than a harm-production mechanism and extraction should be scored lower; if substantial, the extraction is direct and the tangled-rope reading is supported.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(harm_attribution_counterfactual, empirical, 'The causal share of present harms attributable to the safety agenda''s allocation.').

omega_variable(
    suppression_mechanism_structural_or_internalized,
    'Is the marginalization of near-term harms work structural (funding, hiring, prestige) or internalized (researchers adopting the futures framing as the definition of rigor)?',
    'Track post-funding-shift behavior: if near-term work resumes when funding changes, the mechanism is structural; if researchers continue to frame their work as applied ethics or leave the field, it is internalized.',
    'If internalized, effective suppression is higher than the scalar measure suggests and the constraint carries its discipline with it after resources move.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_structural_or_internalized, empirical, 'Structural versus internalized suppression of the near-term harms framing.').

omega_variable(
    beneficiary_capture_degree,
    'Does the long-horizon funding network capture the extraction, or does it genuinely coordinate risk research that would otherwise be absent?',
    'Audit the counterfactual: would the research capacity exist without the futures framing, and do the funders'' own institutions bear any of the harms? Compare grant portfolios against harm incidence.',
    'Full capture would push the classification toward snare; genuine coordination with asymmetric extraction supports tangled rope. It also determines whether gain_flow should remain with the developers or be shared with the funding network.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(beneficiary_capture_degree, empirical, 'Whether the funding network is a coordinator or a rent collector.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(ai_safety_commitment__near_term_harms_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(ai_s_tr_t0, ai_safety_commitment__near_term_harms_reading, theater_ratio, 0, 0.22).
narrative_ontology:measurement(ai_s_tr_t6, ai_safety_commitment__near_term_harms_reading, theater_ratio, 6, 0.28).
narrative_ontology:measurement(ai_s_tr_t12, ai_safety_commitment__near_term_harms_reading, theater_ratio, 12, 0.35).
narrative_ontology:measurement(ai_s_tr_t18, ai_safety_commitment__near_term_harms_reading, theater_ratio, 18, 0.41).
narrative_ontology:measurement(ai_s_tr_t24, ai_safety_commitment__near_term_harms_reading, theater_ratio, 24, 0.47).
narrative_ontology:measurement(ai_s_tr_t30, ai_safety_commitment__near_term_harms_reading, theater_ratio, 30, 0.52).

% Extraction over time
narrative_ontology:measurement(ai_s_be_t0, ai_safety_commitment__near_term_harms_reading, base_extractiveness, 0, 0.38).
narrative_ontology:measurement(ai_s_be_t6, ai_safety_commitment__near_term_harms_reading, base_extractiveness, 6, 0.46).
narrative_ontology:measurement(ai_s_be_t12, ai_safety_commitment__near_term_harms_reading, base_extractiveness, 12, 0.54).
narrative_ontology:measurement(ai_s_be_t18, ai_safety_commitment__near_term_harms_reading, base_extractiveness, 18, 0.6).
narrative_ontology:measurement(ai_s_be_t24, ai_safety_commitment__near_term_harms_reading, base_extractiveness, 24, 0.65).
narrative_ontology:measurement(ai_s_be_t30, ai_safety_commitment__near_term_harms_reading, base_extractiveness, 30, 0.68).

% Suppression requirement over time
narrative_ontology:measurement(ai_s_su_t0, ai_safety_commitment__near_term_harms_reading, suppression_requirement, 0, 0.5).
narrative_ontology:measurement(ai_s_su_t6, ai_safety_commitment__near_term_harms_reading, suppression_requirement, 6, 0.52).
narrative_ontology:measurement(ai_s_su_t12, ai_safety_commitment__near_term_harms_reading, suppression_requirement, 12, 0.55).
narrative_ontology:measurement(ai_s_su_t18, ai_safety_commitment__near_term_harms_reading, suppression_requirement, 18, 0.57).
narrative_ontology:measurement(ai_s_su_t24, ai_safety_commitment__near_term_harms_reading, suppression_requirement, 24, 0.58).
narrative_ontology:measurement(ai_s_su_t30, ai_safety_commitment__near_term_harms_reading, suppression_requirement, 30, 0.58).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(ai_safety_commitment__near_term_harms_reading, information_standard).
narrative_ontology:affects_constraint(ai_safety_commitment__near_term_harms_reading, ai_safety_commitment__existential_risk_reading).
narrative_ontology:affects_constraint(ai_safety_commitment__near_term_harms_reading, ai_safety_commitment__dual_priority_reading).

% DUAL FORMULATION NOTE:
% This story is the near_term_harms_reading member of the ai_safety_commitment constraint family. The three readings share one kernel but author different epsilon over the same standing arrangement, different victim sets and different coordination emphases; they are linked rather than merged because merging them would make classification depend on which reading's observable is chosen, violating epsilon-invariance.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
