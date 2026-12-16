% ============================================================================
% CONSTRAINT STORY: ai_alignment_priority__existential_risk_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_ai_alignment_priority__existential_risk_reading, []).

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
 *   constraint_id: ai_alignment_priority__existential_risk_reading
 *   human_readable: Existential-Risk Priority Norm in AI Alignment
 *   domain: AI governance/technology ethics/risk assessment
 *
 * SUMMARY:
 *   This constraint is the normative priority structure that orients AI
 *   alignment work toward preventing catastrophic loss of control over
 *   advanced AI systems, authored here as one reading of the contested
 *   ai_alignment_priority kernel. In this reading alignment means control:
 *   systems must remain under meaningful human oversight as capabilities
 *   scale, and existential safety outranks other safety considerations
 *   because extinction is irreversible. The arrangement is not only a
 *   research agenda; it allocates funding, talent, regulatory attention, and
 *   moral legitimacy. Frontier developers administer it, the
 *   existential-safety research establishment interprets it, capital
 *   providers profit from the capability race it partly legitimizes, an
 *   undifferentiated global population bears the residual risk, and
 *   communities already harmed by deployed systems are reclassified as a
 *   lower-priority concern. The interval indexes the constraint's modern
 *   history from early deep-learning safety advocacy (t=0) to the current
 *   frontier-lab-dominated regime (t=30).
 *
 * KEY AGENTS:
 *   - frontier_ai_developers: Primary administrator and net collector (institutional/arbitrage) â sets the priority and draws legitimacy from it
 *   - existential_safety_research_establishment: Interpretive collector (organized/mobile) â defines what counts as alignment and is funded by the definition
 *   - ai_capital_providers: Collector (powerful/mobile) â profits from the capability race the framing legitimizes
 *   - all_of_humanity: Primary target (powerless/trapped) â bears residual catastrophic risk without a seat
 *   - deployed_ai_impacted_populations: Target and excluded seat (powerless/trapped) â carries present harms demoted by the framing
 *   - nearterm_harms_researchers: Excluded seat (moderate/constrained) â would object but stands outside the priority-setting venues
 *   - government_ai_regulators: Secondary administrator (institutional/analytical) â enforces in the vocabulary the developers supply
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(ai_alignment_priority__existential_risk_reading, 0.68).
domain_priors:suppression_score(ai_alignment_priority__existential_risk_reading, 0.62).
domain_priors:theater_ratio(ai_alignment_priority__existential_risk_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(ai_alignment_priority__existential_risk_reading, extractiveness, 0.68).
narrative_ontology:constraint_metric(ai_alignment_priority__existential_risk_reading, suppression_requirement, 0.62).
narrative_ontology:constraint_metric(ai_alignment_priority__existential_risk_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(ai_alignment_priority__existential_risk_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(ai_alignment_priority__existential_risk_reading, resistance, 0.52).

% --- Constraint claim ---
narrative_ontology:constraint_claim(ai_alignment_priority__existential_risk_reading, tangled_rope).
narrative_ontology:human_readable(ai_alignment_priority__existential_risk_reading, "Existential-Risk Priority Norm in AI Alignment").
narrative_ontology:topic_domain(ai_alignment_priority__existential_risk_reading, "AI governance/technology ethics/risk assessment").

domain_priors:requires_active_enforcement(ai_alignment_priority__existential_risk_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(ai_alignment_priority__existential_risk_reading, 'e87f2bff-e84a-4dea-a889-4fb5db3ee784').
narrative_ontology:cs_kernel_codification('e87f2bff-e84a-4dea-a889-4fb5db3ee784', distributed).
narrative_ontology:cs_authority_grounding('e87f2bff-e84a-4dea-a889-4fb5db3ee784', expertise).
narrative_ontology:cs_interpretation_layer_present('e87f2bff-e84a-4dea-a889-4fb5db3ee784').
narrative_ontology:cs_reading_relation('e87f2bff-e84a-4dea-a889-4fb5db3ee784', ai_alignment_priority__nearterm_harms_reading, influences).
narrative_ontology:cs_reading_relation('e87f2bff-e84a-4dea-a889-4fb5db3ee784', ai_alignment_priority__integrated_reading, coexists_with).
narrative_ontology:cs_axiom('e87f2bff-e84a-4dea-a889-4fb5db3ee784', foundational, irreversibility_grounds_lexical_priority).
narrative_ontology:cs_axiom_status(irreversibility_grounds_lexical_priority, holdable).
narrative_ontology:cs_axiom_grounding('e87f2bff-e84a-4dea-a889-4fb5db3ee784', irreversibility_grounds_lexical_priority, deontological).
narrative_ontology:cs_axiom('e87f2bff-e84a-4dea-a889-4fb5db3ee784', secondary, frontier_capability_work_required_for_safety_evidence).
narrative_ontology:cs_axiom_status(frontier_capability_work_required_for_safety_evidence, holdable).
narrative_ontology:cs_axiom_grounding('e87f2bff-e84a-4dea-a889-4fb5db3ee784', frontier_capability_work_required_for_safety_evidence, instrumental).
narrative_ontology:cs_reference_frame('e87f2bff-e84a-4dea-a889-4fb5db3ee784', existential_safety_primacy).
narrative_ontology:cs_drift_state('e87f2bff-e84a-4dea-a889-4fb5db3ee784', capability_race_consolidation, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('e87f2bff-e84a-4dea-a889-4fb5db3ee784', '').
narrative_ontology:cs_kernel_id(ai_alignment_priority__existential_risk_reading, ai_alignment_priority).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(ai_alignment_priority__existential_risk_reading, frontier_ai_developers).
narrative_ontology:constraint_beneficiary(ai_alignment_priority__existential_risk_reading, existential_safety_research_establishment).
narrative_ontology:constraint_beneficiary(ai_alignment_priority__existential_risk_reading, ai_capital_providers).
narrative_ontology:constraint_victim(ai_alignment_priority__existential_risk_reading, all_of_humanity).
narrative_ontology:constraint_victim(ai_alignment_priority__existential_risk_reading, deployed_ai_impacted_populations).
narrative_ontology:constraint_vindicates(ai_alignment_priority__existential_risk_reading, existential_risk_priority_doctrine).
narrative_ontology:constraint_vindicates(ai_alignment_priority__existential_risk_reading, catastrophic_control_framing).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Build and deploy frontier models, publish the safety frameworks that define acceptable risk, and staff the technical venues where alignment priorities are set. They collect the legitimacy the catastrophic-risk framing confers and keep scaling on the strength of it; research and regulatory engagement can be relocated across jurisdictions, so compliance pressure rarely binds where it matters.
narrative_ontology:constraint_stakeholder(ai_alignment_priority__existential_risk_reading, frontier_ai_developers, agenda_setter,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(ai_alignment_priority__existential_risk_reading, frontier_ai_developers, beneficiary).

% University groups, nonprofit institutes, and in-house safety teams that produce the risk models, evaluation methodologies, and policy language under which existential safety is treated as the priority. They collect grants, prestige, and agenda authority from that framing, and their careers move freely among the labs, the funders, and the agencies they advise.
narrative_ontology:constraint_stakeholder(ai_alignment_priority__existential_risk_reading, existential_safety_research_establishment, beneficiary,
    organized, civilizational, mobile, global).
narrative_ontology:stakeholder_secondary_role(ai_alignment_priority__existential_risk_reading, existential_safety_research_establishment, agenda_setter).

% Equity holders, compute suppliers, and institutional investors whose returns depend on continued capability scaling. The safety framing does not constrain their exposure: they collect from the race while the catastrophic-risk narrative helps keep the regulatory environment permissive and the technical talent pipeline supplied.
narrative_ontology:constraint_stakeholder(ai_alignment_priority__existential_risk_reading, ai_capital_providers, beneficiary,
    powerful, biographical, mobile, global).

% Bears the residual catastrophic risk with no exit: there is no other planet to move to and no individual can opt out of deployment. It holds no organized seat in the venues where thresholds and priorities are set, so its exposure is spoken for mainly by parties that also collect from the arrangement.
narrative_ontology:constraint_stakeholder(ai_alignment_priority__existential_risk_reading, all_of_humanity, payer,
    powerless, civilizational, trapped, universal).

% Already exposed to automated decision systems in hiring, benefits, credit, policing, and content work. Their documented harms are categorized as near-term and therefore lower priority under the existential framing, and they have little access to the technical forums where that categorization is made; the systems they encounter are rarely the ones being red-teamed.
narrative_ontology:constraint_stakeholder(ai_alignment_priority__existential_risk_reading, deployed_ai_impacted_populations, payer,
    powerless, immediate, trapped, global).
narrative_ontology:stakeholder_secondary_role(ai_alignment_priority__existential_risk_reading, deployed_ai_impacted_populations, excluded).

% Study fairness, labor displacement, surveillance, and extractive deployment practices. They compete for the same funding pools with a far smaller share, are routinely positioned as addressing 'different priorities', and their evidence enters the alignment conversation mostly as outside critique rather than as input to the priority ordering.
narrative_ontology:constraint_stakeholder(ai_alignment_priority__existential_risk_reading, nearterm_harms_researchers, excluded,
    moderate, biographical, constrained, national).

% Draft and enforce safety frameworks, often relying on evaluations and personnel supplied by the developers they oversee. Catastrophic-risk vocabulary is the shared language with industry, which makes the existential framing the path of least resistance for rulemaking, while distributional and present-day harms require evidence they are structurally less able to generate.
narrative_ontology:constraint_stakeholder(ai_alignment_priority__existential_risk_reading, government_ai_regulators, agenda_setter,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(ai_alignment_priority__existential_risk_reading, frontier_ai_developers).
narrative_ontology:fixing_cost_class(ai_alignment_priority__existential_risk_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Establishes a shared standard for what counts as safe development of systems with global catastrophic potential, so that developers, regulators, and researchers can coordinate on evaluations, disclosure, and red-teaming expectations instead of racing without any common safety baseline.
% TRANSFER_FUNCTION: Moves attention, research funding, talent, regulatory deference, and moral legitimacy toward frontier developers and the existential-safety research establishment, while assigning residual catastrophic risk to an undifferentiated global population and reclassifying present-day harms as a lesser category.
% ABSENT_VOICES: Present-day impacted communities, near-term harms researchers, workers displaced by deployed systems, Global South users, and non-human affected parties. Their absence is produced, not accidental: the venues where the priority is decided are funded and staffed by the seats that collect from it, so objections arrive framed as 'different priorities' rather than as counter-evidence.
% DISAPPEARANCE_RATIONALE: If the existential-priority norm vanished overnight, evaluation budgets, safety institutes, red-team contracts, and regulatory frameworks organized around catastrophic risk would reorganize toward deployed-system harms and capability governance; frontier developers would lose the legitimacy dividend of the safety framing and would have to justify scaling on other grounds.
% FOUNDING_PROBLEM: As AI capability scales, individual developers face a race incentive to under-invest in safety, and no one holds an authoritative standard for what 'safe enough' means; the alignment-priority norm was meant to impose a common catastrophic-risk floor before that race produced an irreversible loss of control.
% FOUNDING_PROBLEM_CORROBORATION: Independent catastrophic-risk researchers and national safety institutes attest that the race-without-a-floor problem is still live. Near-term harms researchers, affected communities, and several civil-society organizations attest that the problem is substantially addressed for the benefiting parties and that the norm now functions as legitimacy cover for continued scaling. Frontier developers attest it is more urgent than ever, but their capital expenditure on capability outpaces their safety spending, so their attestation is not independent of what they collect.
narrative_ontology:disappearance_verdict(ai_alignment_priority__existential_risk_reading, world_rearranges).
narrative_ontology:founding_problem_status(ai_alignment_priority__existential_risk_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(ai_alignment_priority__existential_risk_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(ai_alignment_priority__existential_risk_reading, 'none', 1).
narrative_ontology:epsilon_provenance(ai_alignment_priority__existential_risk_reading, 0.68, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(ai_alignment_priority__existential_risk_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(ai_alignment_priority__existential_risk_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(ai_alignment_priority__existential_risk_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is high (0.68 at the interval end, rising across the series) because the arrangement converts a public risk into private legitimacy: the seats that set the priority collect funding, deference, and the moral authority of the safety mission, while exposure stays with parties who hold no seat. Suppression (0.62) is the force that keeps the near-term reading out of the priority conversation rather than out of existence; it is authored high because the exclusion runs through funding and agenda control rather than through argument. Theater (0.45) is the share of safety activity that satisfies commitments without changing deployment decisions, and it rises over the interval as safety language becomes more decoupled from operational gates. Accessibility collapse (0.55) and resistance (0.52) are moderate: alternative readings remain articulable and are actively pushed, but the technical venues, evaluation pipelines, and regulatory vocabulary are all built around the catastrophic framing. All three tracked metrics share one time grid so no metric is sampled at a point where another is missing.
 *
 * PERSPECTIVAL GAP:
 *   Seat divergence here is structural, not attitudinal. The frontier developer seat, holding institutional power and arbitrage-grade exit, experiences the same arrangement as its own responsible stewardship: the safety framework is work it did, and the existential vocabulary is the language in which it is accountable. The undifferentiated humanity seat, powerless and trapped, experiences it as risk imposed without consent and without a channel to object. The deployed-AI-affected seat experiences it as active reclassification: harms already occurring are declared a different, lesser category. Near-term researchers are excluded rather than opposed, so their disagreement registers as absence. The engine derives these differences from power, exit options, and beneficiary/victim position, not from anyone's stated view.
 *
 * DIRECTIONALITY LOGIC:
 *   The beneficiary declarations name the seats that collect from the arrangement: frontier developers (legitimacy, talent, regulatory deference), the existential-safety research establishment (funding, prestige, agenda authority), and capital providers (returns from continued scaling). The victim declarations name the seats that bear the costs: all_of_humanity, which carries residual catastrophic risk with no exit, and deployed_ai_impacted_populations, which carry present harms the framing demotes. With powerless-trapped seats on one side and institutional-arbitrage seats on the other, the derivation yields near-full target directionality for the former and beneficiary-side directionality for the latter; no overrides are authored because the structural declarations already distinguish the seats.
 *
 * MANDATROPHY ANALYSIS:
 *   Two mislabelings are available and the tangled_rope claim blocks both. Read only the developers' stated mission and the constraint is pure coordination: everyone wants AI not to kill us and the floor is shared. Read only the exclusion of present harms and it is pure extraction: the coordination story is cover and exits are suppressed. Declaring beneficiaries, victims, and active enforcement together forces the story to carry both facts at once, so it cannot resolve to either by dropping the inconvenient half. The mandatrophy question is whether the safety function has outlived its purpose while the apparatus persists; the finding here is that the function is real but the priority ordering has outlived its justification, which is why the founding problem is marked contested rather than live or dead.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_contest_nearterm,
    'Does the alignment-priority norm locate the relevant extraction in speculative future risk or in present deployed-system harms, as the nearterm_harms_reading holds?',
    'Compare measured harm and resource flows: present-day harm incidence attributable to deployed systems versus resources allocated to catastrophic-risk work, plus an audit of who controls the priority-setting venues.',
    'If near-term harms dominate, the victim set relocates from undifferentiated humanity to specific impacted communities and the collection point shifts toward the developers; the constraint could compute closer to a snare than a tangled rope.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_contest_nearterm, conceptual, 'The kernel contest between the existential and near-term readings of alignment priority.').

omega_variable(
    kernel_reading_contest_integrated,
    'Are catastrophic and present harms structurally complementary, as the integrated_reading holds, rather than competing for priority?',
    'Evidence from interventions that reduce both (deployment audits, transparency requirements, incident reporting) and from budget experiments where addressing present harms improved safety engineering.',
    'If complementary, the zero-sum priority ordering is itself the extractive element and the epsilon differences between sibling readings shrink; the constraint would look more like a scaffold than a tangled rope.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(kernel_reading_contest_integrated, conceptual, 'Whether the priority framing is a real tradeoff or an artifact of the reading.').

omega_variable(
    speculative_capability_uncertainty,
    'How much of the declared extraction rests on speculative future capability rather than on observed system behavior?',
    'Forecast-independent evaluation: track empirically demonstrated dangerous capabilities and compare risk estimates against base rates of catastrophic incidents in deployed systems.',
    'If catastrophic risk is genuinely low-probability, the risk-imposition extraction attributed to all_of_humanity falls; if it is high, the under-investment extraction rises sharply. Either resolution moves epsilon materially.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(speculative_capability_uncertainty, empirical, 'The empirical uncertainty of the catastrophic-risk premise.').

omega_variable(
    undifferentiated_victim_set,
    'Is ''all of humanity'' a tractable victim class, or does it obscure that risk and benefit are distributed unevenly?',
    'Subgroup analysis: who lives near compute infrastructure, who is exposed to deployed systems, who is excluded from governance; distinguish who decides risk from who bears it.',
    'If the harm is distributional, directionality should be split across seats and the universal victim seat decomposed, raising computed extraction for the least powerful subgroups and lowering it for the median member of humanity.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(undifferentiated_victim_set, conceptual, 'Whether the universal victim framing hides distributional structure.').

omega_variable(
    performative_vs_functional_safety,
    'What share of the safety activity is functional (reduces real risk) versus performative (satisfies commitments)?',
    'Independent audit of whether safety evaluations change deployment decisions, comparing announced commitments against binding operational gates.',
    'If mostly performative, theater_ratio is understated and the constraint drifts toward piton; if functional, the coordination function is genuine and the measured extraction is partly its price.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(performative_vs_functional_safety, empirical, 'The functional share of safety activity.').

omega_variable(
    cs_framing_under_determination,
    'Is the commitment kernel the technical safety mission (alignment as control) or the institutional authority of frontier developers to define what alignment means?',
    'Trace who can revise the definition: if safety researchers outside the developing institutions cannot change what counts as aligned, the operative kernel is institutional authority rather than the technical mission.',
    'Under the mission framing the authority is expertise-grounded and the interpretation layer is legitimate; under the institutional framing the authority is extraction-grounded and the interpretation layer is a drift-absorption device. The cs_structure classification differs between the two.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(cs_framing_under_determination, conceptual, 'Two coherent framings of the alignment-priority commitment system.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(ai_alignment_priority__existential_risk_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(ai_a_tr_t0, ai_alignment_priority__existential_risk_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement(ai_a_tr_t6, ai_alignment_priority__existential_risk_reading, theater_ratio, 6, 0.24).
narrative_ontology:measurement(ai_a_tr_t12, ai_alignment_priority__existential_risk_reading, theater_ratio, 12, 0.3).
narrative_ontology:measurement(ai_a_tr_t18, ai_alignment_priority__existential_risk_reading, theater_ratio, 18, 0.35).
narrative_ontology:measurement(ai_a_tr_t24, ai_alignment_priority__existential_risk_reading, theater_ratio, 24, 0.4).
narrative_ontology:measurement(ai_a_tr_t30, ai_alignment_priority__existential_risk_reading, theater_ratio, 30, 0.45).

% Extraction over time
narrative_ontology:measurement(ai_a_be_t0, ai_alignment_priority__existential_risk_reading, base_extractiveness, 0, 0.45).
narrative_ontology:measurement(ai_a_be_t6, ai_alignment_priority__existential_risk_reading, base_extractiveness, 6, 0.5).
narrative_ontology:measurement(ai_a_be_t12, ai_alignment_priority__existential_risk_reading, base_extractiveness, 12, 0.55).
narrative_ontology:measurement(ai_a_be_t18, ai_alignment_priority__existential_risk_reading, base_extractiveness, 18, 0.6).
narrative_ontology:measurement(ai_a_be_t24, ai_alignment_priority__existential_risk_reading, base_extractiveness, 24, 0.64).
narrative_ontology:measurement(ai_a_be_t30, ai_alignment_priority__existential_risk_reading, base_extractiveness, 30, 0.68).

% Suppression requirement over time
narrative_ontology:measurement(ai_a_su_t0, ai_alignment_priority__existential_risk_reading, suppression_requirement, 0, 0.35).
narrative_ontology:measurement(ai_a_su_t6, ai_alignment_priority__existential_risk_reading, suppression_requirement, 6, 0.42).
narrative_ontology:measurement(ai_a_su_t12, ai_alignment_priority__existential_risk_reading, suppression_requirement, 12, 0.48).
narrative_ontology:measurement(ai_a_su_t18, ai_alignment_priority__existential_risk_reading, suppression_requirement, 18, 0.53).
narrative_ontology:measurement(ai_a_su_t24, ai_alignment_priority__existential_risk_reading, suppression_requirement, 24, 0.58).
narrative_ontology:measurement(ai_a_su_t30, ai_alignment_priority__existential_risk_reading, suppression_requirement, 30, 0.62).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(ai_alignment_priority__existential_risk_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(ai_alignment_priority__existential_risk_reading, ai_alignment_priority__nearterm_harms_reading).
narrative_ontology:affects_constraint(ai_alignment_priority__existential_risk_reading, ai_alignment_priority__integrated_reading).

% DUAL FORMULATION NOTE:
% The stories in this family are not perspectives on one constraint; they are structurally distinct constraints emitted by one kernel. This existential-risk reading estimates epsilon for the standing arrangement as it sees it: risk imposition on an undifferentiated global population, with collection concentrated in the seats that administer the priority. The nearterm_harms_reading shares the kernel but relocates the victim set to specific impacted communities and the extraction source to deployed systems; the integrated_reading denies that the two are in zero-sum competition. Because the existential framing supplies the vocabulary and legitimacy the other readings must argue against, this story influences its siblings rather than being independent of them.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
