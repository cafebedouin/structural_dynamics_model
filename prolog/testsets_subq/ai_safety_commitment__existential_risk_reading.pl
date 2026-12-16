% ============================================================================
% CONSTRAINT STORY: ai_safety_commitment__existential_risk_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-25
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_ai_safety_commitment__existential_risk_reading, []).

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
 *   constraint_id: ai_safety_commitment__existential_risk_reading
 *   human_readable: AI Safety as Extinction-Risk Prevention
 *   domain: technological/governance
 *
 * SUMMARY:
 *   An AI safety commitment is the standing arrangement that developers,
 *   researchers, and governments cite when justifying work on catastrophic
 *   risk from advanced AI systems. This story is the existential-risk reading
 *   of that commitment: safety means preventing extinction-level outcomes
 *   from misaligned superintelligent systems. Under this reading the referent
 *   harm is a future event with no present victims who can testify, the
 *   beneficiary is humanity conditional on alignment success, and the
 *   technical program is alignment research, evaluation, and governance aimed
 *   at slowdown or pause. The reading funds a real global public good and
 *   simultaneously concentrates resources, prestige, and regulatory
 *   legitimacy in the labs and the technical community that administer it;
 *   the metrics describe that combination, not the sincerity of anyone
 *   involved.
 *
 * KEY AGENTS:
 *   - frontier_ai_labs: agenda setter and collector (institutional/constrained) â develops frontier models, defines safety practice, holds compute and talent
 *   - alignment_research_establishment: beneficiary (organized/constrained) â technical community drawing funding and status from the framing
 *   - humanity_under_alignment_success: conditional beneficiary (organized/trapped) â receives the survival coordination good, bears residual risk
 *   - future_generations: primary payer (powerless/trapped) â no voice, largest downside
 *   - present_day_harmed_communities: payer (powerless/constrained) â documented harm now, attention deferred
 *   - near_term_harms_advocates: excluded (moderate/constrained) â would contest the agenda, kept out of it
 *   - national_ai_regulators: observer (institutional/constrained) â writes rules, depends on the framing to define them
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(ai_safety_commitment__existential_risk_reading, 0.6).
domain_priors:suppression_score(ai_safety_commitment__existential_risk_reading, 0.45).
domain_priors:theater_ratio(ai_safety_commitment__existential_risk_reading, 0.55).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(ai_safety_commitment__existential_risk_reading, extractiveness, 0.6).
narrative_ontology:constraint_metric(ai_safety_commitment__existential_risk_reading, suppression_requirement, 0.45).
narrative_ontology:constraint_metric(ai_safety_commitment__existential_risk_reading, theater_ratio, 0.55).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(ai_safety_commitment__existential_risk_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(ai_safety_commitment__existential_risk_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(ai_safety_commitment__existential_risk_reading, tangled_rope).
narrative_ontology:human_readable(ai_safety_commitment__existential_risk_reading, "AI Safety as Extinction-Risk Prevention").
narrative_ontology:topic_domain(ai_safety_commitment__existential_risk_reading, "technological/governance").

domain_priors:requires_active_enforcement(ai_safety_commitment__existential_risk_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(ai_safety_commitment__existential_risk_reading, 'ea353684-f808-471f-9763-a33540ddc111').
narrative_ontology:cs_kernel_codification('ea353684-f808-471f-9763-a33540ddc111', distributed).
narrative_ontology:cs_authority_grounding('ea353684-f808-471f-9763-a33540ddc111', expertise).
narrative_ontology:cs_interpretation_layer_present('ea353684-f808-471f-9763-a33540ddc111').
narrative_ontology:cs_reading_relation('ea353684-f808-471f-9763-a33540ddc111', ai_safety_commitment__near_term_harms_reading, influences).
narrative_ontology:cs_reading_relation('ea353684-f808-471f-9763-a33540ddc111', ai_safety_commitment__dual_priority_reading, coexists_with).
narrative_ontology:cs_axiom('ea353684-f808-471f-9763-a33540ddc111', foundational, superintelligent_misalignment_is_the_defining_ai_safety_risk).
narrative_ontology:cs_axiom_status(superintelligent_misalignment_is_the_defining_ai_safety_risk, holdable).
narrative_ontology:cs_axiom_grounding('ea353684-f808-471f-9763-a33540ddc111', superintelligent_misalignment_is_the_defining_ai_safety_risk, empirically_contingent).
narrative_ontology:cs_axiom('ea353684-f808-471f-9763-a33540ddc111', foundational, future_generations_hold_full_moral_weight).
narrative_ontology:cs_axiom_status(future_generations_hold_full_moral_weight, holdable).
narrative_ontology:cs_axiom_grounding('ea353684-f808-471f-9763-a33540ddc111', future_generations_hold_full_moral_weight, deontological).
narrative_ontology:cs_axiom('ea353684-f808-471f-9763-a33540ddc111', secondary, technical_alignment_suffices_without_governance).
narrative_ontology:cs_axiom_status(technical_alignment_suffices_without_governance, overridden).
narrative_ontology:cs_axiom_grounding('ea353684-f808-471f-9763-a33540ddc111', technical_alignment_suffices_without_governance, instrumental).
narrative_ontology:cs_reference_frame('ea353684-f808-471f-9763-a33540ddc111', technical_alignment_primacy).
narrative_ontology:cs_drift_state('ea353684-f808-471f-9763-a33540ddc111', contemporary_institutionalized_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('ea353684-f808-471f-9763-a33540ddc111', '').
narrative_ontology:cs_kernel_id(ai_safety_commitment__existential_risk_reading, ai_safety_commitment).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(ai_safety_commitment__existential_risk_reading, frontier_ai_labs).
narrative_ontology:constraint_beneficiary(ai_safety_commitment__existential_risk_reading, alignment_research_establishment).
narrative_ontology:constraint_beneficiary(ai_safety_commitment__existential_risk_reading, humanity_under_alignment_success).
narrative_ontology:constraint_victim(ai_safety_commitment__existential_risk_reading, future_generations).
narrative_ontology:constraint_victim(ai_safety_commitment__existential_risk_reading, present_day_harmed_communities).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Develops frontier models and administers the safety practices the commitment names: pre-deployment evaluations, red-teaming, frontier safety frameworks, and internal alignment teams. They decide what counts as sufficient evidence of safety before release, hold the compute and the staff, and in return collect investment, talent, and regulatory forbearance. Leaving the competitive race is possible in principle but costly, since stopping cedes capability leadership to rivals.
narrative_ontology:constraint_stakeholder(ai_safety_commitment__existential_risk_reading, frontier_ai_labs, agenda_setter,
    institutional, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(ai_safety_commitment__existential_risk_reading, frontier_ai_labs, beneficiary).

% The academic, non-profit, and lab-affiliated technical community that produces interpretability, preference-tuning, evaluation, and governance research. It draws funding, prestige, and career paths from the framing that extinction risk is the central AI safety problem. Members move between universities, funders, and labs, but the research agenda and the funding streams that support it are tied to the frame.
narrative_ontology:constraint_stakeholder(ai_safety_commitment__existential_risk_reading, alignment_research_establishment, beneficiary,
    organized, biographical, constrained, global).

% Everyone alive and their descendants, named conditionally on alignment succeeding. They receive the coordination benefit of a shared survival goal and the technical work funded in its name, but they bear residual risk with no exit from the planet or the technology, and they have little direct control over the deployment decisions that create the risk.
narrative_ontology:constraint_stakeholder(ai_safety_commitment__existential_risk_reading, humanity_under_alignment_success, beneficiary,
    organized, civilizational, trapped, global).

% People who do not yet exist, potentially very many of them. They bear the largest share of the downside if alignment fails, cannot speak in any current forum, and have no mechanism to consent to or veto the risk taken on their behalf. Their interests are represented only by advocates inside the institutions that also benefit from the arrangement.
narrative_ontology:constraint_stakeholder(ai_safety_commitment__existential_risk_reading, future_generations, payer,
    powerless, civilizational, trapped, universal).

% People already affected by deployed systems: workers under algorithmic management, people harmed by automated decision systems, communities subject to surveillance and synthetic misinformation. They carry documented costs now while the commitment's resources and regulatory attention flow toward speculative future risk. They can organize and litigate, but they cannot exit the systems that harm them.
narrative_ontology:constraint_stakeholder(ai_safety_commitment__existential_risk_reading, present_day_harmed_communities, payer,
    powerless, biographical, constrained, global).

% Researchers and civil-society groups who argue that safety should mean preventing documented present harms. They are present in the discourse but structurally outside the rooms where frontier safety agendas, evaluation standards, and funding allocations are set; their position competes with the reading's definition of what safety is, and they lack the institutional route the safety establishment has.
narrative_ontology:constraint_stakeholder(ai_safety_commitment__existential_risk_reading, near_term_harms_advocates, excluded,
    moderate, biographical, constrained, global).

% Governments and agencies that write and enforce AI rules. They depend on the safety community's framing to define what to regulate, are lobbied intensively by the labs, and can impose reporting, evaluation, and incident duties. Their attention is split between present harms and frontier risk, and their jurisdiction is bounded while the technology is not.
narrative_ontology:constraint_stakeholder(ai_safety_commitment__existential_risk_reading, national_ai_regulators, observer,
    institutional, generational, constrained, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(ai_safety_commitment__existential_risk_reading, frontier_ai_labs).
narrative_ontology:fixing_cost_class(ai_safety_commitment__existential_risk_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared focal goal and technical standards for a non-excludable global risk: if advanced systems can act catastrophically against their designers' intent, every developer and state faces a commons problem that no single party can solve alone. Evaluation norms, alignment research, and a common vocabulary for catastrophic risk are the coordination goods supplied.
% TRANSFER_FUNCTION: Moves money, talent, attention, and regulatory legitimacy from publics, present-day affected communities, and future generations toward frontier labs and the alignment research establishment, in exchange for the claimed protection of future generations.
% ABSENT_VOICES: Future generations, the primary victim set, cannot speak in any current forum. Present-day harmed communities and near-term harms advocates are outside the rooms where frontier safety agendas and funding are set (the excluded seat). Decelerationist positions are heard in the discourse but are not resourced at the scale of the safety establishment.
% DISAPPEARANCE_RATIONALE: If the extinction-risk framing vanished overnight, safety teams, frontier safety frameworks, evaluation budgets, philanthropic funding, and the regulatory forbearance built around them would reorganize within months: resources would shift toward near-term harm mitigation or toward capability, labs would lose the legitimacy cover the frame supplies, and several alignment research programs would end. The underlying physical risk would not vanish; the institutional arrangement around it would.
narrative_ontology:disappearance_verdict(ai_safety_commitment__existential_risk_reading, world_rearranges).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(ai_safety_commitment__existential_risk_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(ai_safety_commitment__existential_risk_reading, 'none', 1).
narrative_ontology:epsilon_provenance(ai_safety_commitment__existential_risk_reading, 0.6, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(ai_safety_commitment__existential_risk_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(ai_safety_commitment__existential_risk_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(ai_safety_commitment__existential_risk_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.60: the arrangement moves substantial money, talent, and political legitimacy toward interventions whose marginal effect on extinction risk is unmeasured, and toward institutions whose valuation and deployment authority grow alongside the safety frame. That is not an accusation that the risk is fabricated; a genuine public good can carry high overhead. Suppression is 0.45 rather than higher because the frame works through definitional authority, funding, and career structure rather than coercion: alternative framings are not forbidden, they are under-resourced. Theater is 0.55 because the binding instruments are largely voluntary commitments, self-administered evaluations, and pledges whose function is demonstrative relative to the pace of capability. Accessibility collapse (0.50) and resistance (0.55) reflect that alternatives (present-harms accountability, slowdown, open development) remain articulable and actively pressed but have no institutional route comparable to the safety establishment's. The temporal series share one grid (0, 2, 4, 6, 8, 10, 12) tracking the field's institutionalization: extraction and theater rise together as safety becomes a lab function, and suppression rises more slowly because enforcement capacity (regulators, standards bodies) matured over the same interval.
 *
 * PERSPECTIVAL GAP:
 *   From the labs' seat the arrangement is coordination: they bear evaluation costs, publish safety cases, and face liability if something goes wrong. From the seat of present-day harmed communities the same arrangement reallocates attention away from documented injury. From the seat of future generations there is no seat at all: the beneficiary named for them is a conditional collective that cannot consent. The engine computes each seat from power and exit; the authored claim does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiary declarations: frontier labs (administer and collect), the alignment research establishment (collects funding and status), and humanity conditional on alignment success (receives the survival good but is trapped with the residual risk, so it should compute near symmetric rather than fully subsidized). Victim declarations: future generations (powerless, trapped, universal scope: the full-target end) and present-day harmed communities (powerless, constrained: high target). Near-term harms advocates are an excluded seat, not a payer in this reading's structure, even though they would contest the resource flow; their exclusion is part of what the enforcement maintains.
 *
 * MANDATROPHY ANALYSIS:
 *   The reading's mandate is not dead: the coordination problem it names is real and its founding problem is contested rather than obsolete. But the arrangement carrying it has partly outlived its original form, since the technical program has been absorbed by the commercial institutions whose behavior it was meant to constrain. Claiming the hybrid type rather than pure extraction keeps the genuine coordination function in view (the risk is non-excludable and the research is real); claiming it rather than pure coordination keeps the asymmetric flow in view (resources and legitimacy concentrate where the extraction is administered). A degraded-inertia reading would require the function to be mostly performance; theater is high here, but the function is still live, so the honest claim is hybrid rather than degraded.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This story is one reading (existential_risk_reading) of the ai_safety_commitment kernel. Where is the disagreement with the sibling readings located structurally?',
    'Compare Îµ, victim sets, and beneficiary sets across the readings of the kernel: this reading locates the referent harm in future extinction and the beneficiary in humanity conditional on alignment; the near-term harms reading locates it in documented present harms to identifiable communities; the dual priority reading splits the referent across both.',
    'If a sibling reading were adopted, the victim set would shift from future generations to present-day harmed communities, Îµ would shift from speculative technical interventions to accountability mechanisms, and the beneficiary set would shift from labs and the alignment establishment to affected communities and accountability institutions.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Committer structure: which reading of the AI safety kernel this is and what the siblings would change.').

omega_variable(
    speculative_intervention_efficacy,
    'Do the technical interventions this reading funds (preference tuning, interpretability, evaluations, governance for slowdown) measurably reduce extinction risk, or do they mainly provide assurance?',
    'Track record of alignment techniques against capability scaling, independent evaluation of whether safety claims survived deployment, and comparison of risk estimates from inside and outside the funding stream.',
    'If efficacy is low, the measured extraction is rent and legitimacy rather than the price of genuine coordination; if efficacy is high, much of the cost is the unavoidable price of a real public good.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(speculative_intervention_efficacy, empirical, 'Whether the technical safety work funded under this reading actually reduces extinction risk.').

omega_variable(
    future_generations_moral_weight,
    'How much moral weight do potentially astronomical numbers of future people carry relative to present people, and who is authorized to decide on their behalf?',
    'A normative question not resolvable by data; it would be settled by explicit democratic or deliberative authorization rather than by the technical community''s own weighting.',
    'If future-generation weight dominates, as this reading holds, near-term harms legitimately rank lower; if it is discounted or capped, the same resource flow becomes extraction from present people for speculative benefit.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(future_generations_moral_weight, preference, 'The normative weighting that decides whether the reading''s resource allocation is justified.').

omega_variable(
    beneficiary_capture_ambiguity,
    'Are frontier labs genuine bearers of cost for a real global risk, or the primary beneficiaries of a frame that legitimizes their development?',
    'Compare safety spending with profit and valuation growth; examine whether safety claims constrain deployment decisions the labs would have made anyway; test whether removing the frame would change their behavior.',
    'If capture dominates, the coordination function is cover for extraction and the reading''s persistence depends on the legitimacy it produces for its beneficiaries; if labs genuinely bear cost, the arrangement is closer to a coordination mechanism with high overhead.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(beneficiary_capture_ambiguity, empirical, 'Whether the extinction-risk frame primarily protects the public or its institutional beneficiaries.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(ai_safety_commitment__existential_risk_reading, 0, 12).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(ai_s_tr_t0, ai_safety_commitment__existential_risk_reading, theater_ratio, 0, 0.25).
narrative_ontology:measurement(ai_s_tr_t2, ai_safety_commitment__existential_risk_reading, theater_ratio, 2, 0.3).
narrative_ontology:measurement(ai_s_tr_t4, ai_safety_commitment__existential_risk_reading, theater_ratio, 4, 0.35).
narrative_ontology:measurement(ai_s_tr_t6, ai_safety_commitment__existential_risk_reading, theater_ratio, 6, 0.4).
narrative_ontology:measurement(ai_s_tr_t8, ai_safety_commitment__existential_risk_reading, theater_ratio, 8, 0.45).
narrative_ontology:measurement(ai_s_tr_t10, ai_safety_commitment__existential_risk_reading, theater_ratio, 10, 0.5).
narrative_ontology:measurement(ai_s_tr_t12, ai_safety_commitment__existential_risk_reading, theater_ratio, 12, 0.55).

% Extraction over time
narrative_ontology:measurement(ai_s_be_t0, ai_safety_commitment__existential_risk_reading, base_extractiveness, 0, 0.35).
narrative_ontology:measurement(ai_s_be_t2, ai_safety_commitment__existential_risk_reading, base_extractiveness, 2, 0.4).
narrative_ontology:measurement(ai_s_be_t4, ai_safety_commitment__existential_risk_reading, base_extractiveness, 4, 0.45).
narrative_ontology:measurement(ai_s_be_t6, ai_safety_commitment__existential_risk_reading, base_extractiveness, 6, 0.5).
narrative_ontology:measurement(ai_s_be_t8, ai_safety_commitment__existential_risk_reading, base_extractiveness, 8, 0.54).
narrative_ontology:measurement(ai_s_be_t10, ai_safety_commitment__existential_risk_reading, base_extractiveness, 10, 0.57).
narrative_ontology:measurement(ai_s_be_t12, ai_safety_commitment__existential_risk_reading, base_extractiveness, 12, 0.6).

% Suppression requirement over time
narrative_ontology:measurement(ai_s_su_t0, ai_safety_commitment__existential_risk_reading, suppression_requirement, 0, 0.25).
narrative_ontology:measurement(ai_s_su_t2, ai_safety_commitment__existential_risk_reading, suppression_requirement, 2, 0.29).
narrative_ontology:measurement(ai_s_su_t4, ai_safety_commitment__existential_risk_reading, suppression_requirement, 4, 0.33).
narrative_ontology:measurement(ai_s_su_t6, ai_safety_commitment__existential_risk_reading, suppression_requirement, 6, 0.38).
narrative_ontology:measurement(ai_s_su_t8, ai_safety_commitment__existential_risk_reading, suppression_requirement, 8, 0.42).
narrative_ontology:measurement(ai_s_su_t10, ai_safety_commitment__existential_risk_reading, suppression_requirement, 10, 0.44).
narrative_ontology:measurement(ai_s_su_t12, ai_safety_commitment__existential_risk_reading, suppression_requirement, 12, 0.45).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(ai_safety_commitment__existential_risk_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(ai_safety_commitment__existential_risk_reading, ai_safety_commitment__near_term_harms_reading).
narrative_ontology:affects_constraint(ai_safety_commitment__existential_risk_reading, ai_safety_commitment__dual_priority_reading).

% DUAL FORMULATION NOTE:
% The AI safety commitment decomposes into readings that differ in referent harm, victim set, and Îµ. This reading supplies much of the vocabulary the siblings contest (catastrophic risk, alignment), so it shapes their legitimacy conditions even where their empirical base is stronger; the near-term harms reading in turn pressures this reading's agenda. Each reading is a separate constraint with a stable Îµ; they are linked rather than merged.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
