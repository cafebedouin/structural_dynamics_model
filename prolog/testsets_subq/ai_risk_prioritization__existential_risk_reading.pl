% ============================================================================
% CONSTRAINT STORY: ai_risk_prioritization__existential_risk_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-25
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_ai_risk_prioritization__existential_risk_reading, []).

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
 *   constraint_id: ai_risk_prioritization__existential_risk_reading
 *   human_readable: Existential-Risk Prioritization Regime in AI Safety
 *   domain: technology_governance/ai_safety
 *
 * SUMMARY:
 *   The AI risk prioritization regime is the institutional apparatus that
 *   decides how safety attention, funding, and policy capacity are
 *   distributed across competing accounts of what AI risk is. This story
 *   authors the existential-risk reading: misaligned frontier systems are
 *   treated as an extinction-level threat, and technical alignment research
 *   plus capability controls are treated as the paramount response. In this
 *   reading the moral community extends to persons who do not yet exist, the
 *   timescale of concern is the coming decades rather than the present
 *   deployment cycle, and the institutions that produce alignment research
 *   together with the funders that direct resources to them are the seats
 *   through which the priority is administered. The regime is not a single
 *   organization: it is a distributed commitment held together by funders,
 *   labs, research institutions, and regulators, each of which reads the same
 *   priority differently depending on what it gets from it. The base
 *   extractiveness is authored for the standing regime as it actually
 *   operates, assessed by this reading's own lights, not for the world the
 *   reading would prefer.
 *
 * KEY AGENTS:
 *   - frontier_ai_labs: agenda setter (institutional/arbitrage) â builds the systems, funds safety teams, administers the priority without bearing its costs
 *   - longtermist_funders: agenda setter and beneficiary (organized/arbitrage) â directs capital, confers standing
 *   - x_risk_research_institutions: primary beneficiary (institutional/constrained) â receives the transferred resources and mandate
 *   - alignment_researchers: beneficiary (moderate/identity_locked) â fused with the mission, poor checkers of it
 *   - near_term_harms_researchers: payer (moderate/constrained) â measurable harms treated as secondary
 *   - affected_communities: payer (powerless/trapped) â already subject to deployed systems, no leverage
 *   - future_humanity: payer and intended beneficiary (powerless/trapped) â stated justification, no voice
 *   - ai_safety_regulators: observer (institutional/constrained) â evidence-takers and rule-writers with bounded authority
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(ai_risk_prioritization__existential_risk_reading, 0.58).
domain_priors:suppression_score(ai_risk_prioritization__existential_risk_reading, 0.62).
domain_priors:theater_ratio(ai_risk_prioritization__existential_risk_reading, 0.48).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(ai_risk_prioritization__existential_risk_reading, extractiveness, 0.58).
narrative_ontology:constraint_metric(ai_risk_prioritization__existential_risk_reading, suppression_requirement, 0.62).
narrative_ontology:constraint_metric(ai_risk_prioritization__existential_risk_reading, theater_ratio, 0.48).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(ai_risk_prioritization__existential_risk_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(ai_risk_prioritization__existential_risk_reading, resistance, 0.42).

% --- Constraint claim ---
narrative_ontology:constraint_claim(ai_risk_prioritization__existential_risk_reading, tangled_rope).
narrative_ontology:human_readable(ai_risk_prioritization__existential_risk_reading, "Existential-Risk Prioritization Regime in AI Safety").
narrative_ontology:topic_domain(ai_risk_prioritization__existential_risk_reading, "technology_governance/ai_safety").

domain_priors:requires_active_enforcement(ai_risk_prioritization__existential_risk_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(ai_risk_prioritization__existential_risk_reading, '66965542-5e5d-43f6-a9a7-f7b5c60b97c0').
narrative_ontology:cs_kernel_codification('66965542-5e5d-43f6-a9a7-f7b5c60b97c0', distributed).
narrative_ontology:cs_authority_grounding('66965542-5e5d-43f6-a9a7-f7b5c60b97c0', expertise).
narrative_ontology:cs_interpretation_layer_present('66965542-5e5d-43f6-a9a7-f7b5c60b97c0').
narrative_ontology:cs_reading_relation('66965542-5e5d-43f6-a9a7-f7b5c60b97c0', ai_risk_prioritization__near_term_harms_reading, coexists_with).
narrative_ontology:cs_axiom('66965542-5e5d-43f6-a9a7-f7b5c60b97c0', foundational, extinction_irreversibility_grounds_priority).
narrative_ontology:cs_axiom_status(extinction_irreversibility_grounds_priority, holdable).
narrative_ontology:cs_axiom_grounding('66965542-5e5d-43f6-a9a7-f7b5c60b97c0', extinction_irreversibility_grounds_priority, deontological).
narrative_ontology:cs_axiom('66965542-5e5d-43f6-a9a7-f7b5c60b97c0', foundational, alignment_research_is_rate_limiting).
narrative_ontology:cs_axiom_status(alignment_research_is_rate_limiting, holdable).
narrative_ontology:cs_axiom_grounding('66965542-5e5d-43f6-a9a7-f7b5c60b97c0', alignment_research_is_rate_limiting, instrumental).
narrative_ontology:cs_reference_frame('66965542-5e5d-43f6-a9a7-f7b5c60b97c0', existential_risk_primacy).
narrative_ontology:cs_drift_state('66965542-5e5d-43f6-a9a7-f7b5c60b97c0', contemporary_frontier_deployment, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('66965542-5e5d-43f6-a9a7-f7b5c60b97c0', '').
narrative_ontology:cs_kernel_id(ai_risk_prioritization__existential_risk_reading, ai_risk_prioritization).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(ai_risk_prioritization__existential_risk_reading, x_risk_research_institutions).
narrative_ontology:constraint_beneficiary(ai_risk_prioritization__existential_risk_reading, longtermist_funders).
narrative_ontology:constraint_beneficiary(ai_risk_prioritization__existential_risk_reading, alignment_researchers).
narrative_ontology:constraint_victim(ai_risk_prioritization__existential_risk_reading, near_term_harms_researchers).
narrative_ontology:constraint_victim(ai_risk_prioritization__existential_risk_reading, affected_communities).
narrative_ontology:constraint_victim(ai_risk_prioritization__existential_risk_reading, future_humanity).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(ai_risk_prioritization__existential_risk_reading, future_humanity).
narrative_ontology:constraint_vindicates(ai_risk_prioritization__existential_risk_reading, existential_risk_primacy).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Builds frontier models and staffs the safety teams that define what counts as alignment work. Publishes risk frameworks, funds outside safety organizations, and shapes regulation through testimony and voluntary commitments. The existential framing lends moral seriousness to their safety efforts while capability development continues, and they can move between jurisdictions and between risk narratives as policy changes. They administer the priority without bearing its costs.
narrative_ontology:constraint_stakeholder(ai_risk_prioritization__existential_risk_reading, frontier_ai_labs, agenda_setter,
    institutional, generational, arbitrage, global).

% Direct philanthropic capital toward existential-risk reduction and set the agenda for which safety work gets funded. Their moral framework treats future persons as the dominant consideration, and their grantmaking decides which research institutions survive. They collect standing and influence from the arrangement while the costs fall on those whose work is defunded and on the persons the funding is meant to protect.
narrative_ontology:constraint_stakeholder(ai_risk_prioritization__existential_risk_reading, longtermist_funders, agenda_setter,
    organized, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(ai_risk_prioritization__existential_risk_reading, longtermist_funders, beneficiary).

% Research organizations, safety institutes, and think tanks whose funding, staffing, and public standing depend on the existential-risk framing. They produce alignment theory, risk assessments, and policy recommendations. Their institutional survival tracks whether funders keep treating existential risk as the priority; leaving the framing means losing the grants that sustain them, so they have little incentive to test whether the priority is correctly allocated.
narrative_ontology:constraint_stakeholder(ai_risk_prioritization__existential_risk_reading, x_risk_research_institutions, beneficiary,
    institutional, generational, constrained, global).

% Technical staff who produce alignment theory, evaluations, and safety engineering. Their professional identity, peer community, and career path are fused with the mission: leaving means not just changing jobs but abandoning work they believe may determine whether humanity survives. That fusion makes them devoted producers of the research and poor checkers of whether the research reduces the risk it is meant to address.
narrative_ontology:constraint_stakeholder(ai_risk_prioritization__existential_risk_reading, alignment_researchers, beneficiary,
    moderate, biographical, identity_locked, global).

% Study fairness, privacy, labor displacement, and surveillance in deployed systems. They compete for the same funders and policy attention and are routinely told their work matters but is secondary; their findings are treated as implementation details rather than as the risk itself. Exit means leaving the field or recasting their work in existential terms to be funded.
narrative_ontology:constraint_stakeholder(ai_risk_prioritization__existential_risk_reading, near_term_harms_researchers, payer,
    moderate, biographical, constrained, national).

% People already subject to automated decisions in welfare, policing, credit, and hiring. Their harms are measurable now, and their representation in the prioritization debate is indirect at best. The existential framing defers their concerns to a future in which the systems are already deployed; they cannot exit the systems that decide about them.
narrative_ontology:constraint_stakeholder(ai_risk_prioritization__existential_risk_reading, affected_communities, payer,
    powerless, biographical, trapped, local).

% Persons who do not yet exist, including those who would never exist if misaligned systems caused extinction. They are the stated justification for the priority and carry the residual risk it leaves, but they have no voice, no representative with standing, and no way to exit the gamble made on their behalf. Whether they count as parties at all is contested.
narrative_ontology:constraint_stakeholder(ai_risk_prioritization__existential_risk_reading, future_humanity, payer,
    powerless, civilizational, trapped, universal).
narrative_ontology:stakeholder_secondary_role(ai_risk_prioritization__existential_risk_reading, future_humanity, beneficiary).

% Government institutes, standards bodies, and legislators who assess frontier risk and write rules. They depend on the same technical community for evidence, take testimony from the other seats, and can impose requirements that would change what the priority costs the labs. Their authority is real but bounded by the pace of capability development and by the ambiguity of the evidence they receive.
narrative_ontology:constraint_stakeholder(ai_risk_prioritization__existential_risk_reading, ai_safety_regulators, observer,
    institutional, generational, constrained, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(ai_risk_prioritization__existential_risk_reading, x_risk_research_institutions).
narrative_ontology:fixing_cost_class(ai_risk_prioritization__existential_risk_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Sustains a shared assessment of frontier-model risk and a pooled technical agenda: researchers, funders, labs, and regulators coordinate on what counts as a dangerous capability, which safety properties to measure, and where safety labor is directed. The coordination is genuine even when the priority is contested, because the alternative is a fragmented risk picture and duplicated or absent safety work.
% TRANSFER_FUNCTION: Moves money, talent, prestige, and policy attention from present-day harm mitigation and the communities experiencing it toward existential-risk research institutions, alignment teams, and the funders that direct them. The transfer is justified as purchasing protection for future persons, whose interests cannot be represented directly.
% ABSENT_VOICES: Present-day people already subject to automated decisions, and all future persons, are absent. Affected communities appear at best through advocates with less standing and no funding leverage; future persons have no representative at all. Near-term harms researchers are in the room but structurally deprioritized: they would argue that the priority defunds harms that are measurable now in favor of a risk that cannot be observed until it is too late.
% DISAPPEARANCE_RATIONALE: Funding, institutions, careers, and policy mandates are built on the priority. If it vanished overnight, longtermist grantmaking would redirect, alignment teams and safety institutes would lose their rationale, the near-term harms agenda would expand into the vacuum, and capability development would continue with less safety labor attached to it. The risk itself would not vanish; only the coordinated response would fragment.
% FOUNDING_PROBLEM: Frontier AI development may produce systems that are misaligned with human interests at a scale where the failure is irreversible or terminal. The arrangement was built to direct technical research, funding, and policy attention at that possibility before it is realized.
% FOUNDING_PROBLEM_CORROBORATION: The x-risk institutions and funders attest it from inside the beneficiary set, which is not independent corroboration. Outside that set, independent scientific bodies (national AI safety institutes, the UN's independent scientific panel on AI, and the international AI safety reports) treat extreme risk as credible without treating it as the only risk; near-term harms researchers dispute that it is the primary problem; and frontier lab leadership attests it publicly while continuing capability development, which the reading itself treats as evidence of the gap between stated priority and practice.
narrative_ontology:disappearance_verdict(ai_risk_prioritization__existential_risk_reading, world_rearranges).
narrative_ontology:founding_problem_status(ai_risk_prioritization__existential_risk_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(ai_risk_prioritization__existential_risk_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(ai_risk_prioritization__existential_risk_reading, 'none', 1).
narrative_ontology:epsilon_provenance(ai_risk_prioritization__existential_risk_reading, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(ai_risk_prioritization__existential_risk_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(ai_risk_prioritization__existential_risk_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(ai_risk_prioritization__existential_risk_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The constraint is claimed as a tangled rope: the prioritization regime does real coordination work (a shared risk picture, pooled safety research, standards) while concentrating resources and standing in the institutions that administer the priority and deferring the concerns of those who bear present harms. The metrics are authored independently of that claim. Extractiveness (0.58 at the end of the interval) is moderate rather than extreme because the regime's transfers fund genuine safety labor, not only institutional rent. Suppression (0.62) is higher than extractiveness because the main mechanism is agenda control rather than resource transfer: near-term work is not banned, it is reframed as secondary, which is cheaper and more durable than prohibition. Theater (0.48) is substantial because much safety activity is statement-making and evaluation without authority over deployment decisions. Accessibility collapse (0.45) and resistance (0.42) are moderate: the near-term framing remains available and is actively defended. The three tracked metrics share one time grid so every metric is authored at every examined time point, and the end values equal the base properties.
 *
 * PERSPECTIVAL GAP:
 *   Seat divergence is the substance of the story. From the x-risk institution's seat the regime is coordination under deep uncertainty: someone must think about extinction, and the alternative is neglect. From the near-term researcher's seat the same structure is a funding gate that recodes present suffering as a distraction. From the affected community's seat it is deferral: decisions about their lives keep being made by systems the priority treats as a future problem. From the lab's seat it is both a constraint (safety obligations, reputational exposure) and a license (the moral seriousness of the mission). From future humanity's counterfactual seat it is the only institution standing between them and non-existence, administered by people who cannot be held to account by them. The engine computes these divergences from power, exit, and beneficiary/victim structure; the authored claim does not adjudicate among them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries sit near the subsidy end. The research institutions receive the transferred resources directly, the funders receive agenda power and moral standing, and alignment researchers receive career and identity returns but are identity-locked, which pulls them back toward symmetry because exit is psychologically unavailable rather than because they pay. Payers sit near the target end. Near-term harms researchers are constrained rather than trapped: they can leave the field, but only by abandoning the work. Affected communities are powerless and trapped inside deployed systems, so their directionality is near the full-target end regardless of the priority's intent. Future humanity is the limiting case: powerless, trapped, universal in scope, and the stated beneficiary of the whole arrangement, which is exactly why their directionality is high rather than low, since they cannot refuse the gamble, cannot be consulted, and bear the residual risk if it fails. The labs and regulators are neither: the labs administer the priority and can move between jurisdictions, and the regulators observe with bounded authority.
 *
 * MANDATROPHY ANALYSIS:
 *   The R5 question is whether the founding problem is still live. It is contested: the extinction risk is unrefuted but unmeasurable within the interval, while the near-term harms are measurable now. The classification as tangled rope rather than snare turns on whether the alignment work reduces risk, and the alignment_research_risk_reduction omega is the resolution mechanism. If it does not, the coordination function is cover and the arrangement degrades toward a snare whose victims include future humanity. The piton test fails: there are concentrated beneficiaries (research institutions, funders), so this is not an arrangement maintained by inertia with no one profiting. The R5 mismatch consumer reads founding_problem_status (contested) against disappearance_verdict (world_rearranges) and should not fire a zombie flag, since the problem is not declared dead while the apparatus is maintained. On the receipt surface, the gains are named to the research institutions and fixing is prohibitive: whoever redirects the priority must bet against the possibility of extinction, and that bet cannot be checked before it is too late to matter.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where does the disagreement between the existential-risk reading and the near-term harms reading sit structurally, given that both are readings of the same ai_risk_prioritization kernel?',
    'Author the sibling reading as its own constraint and compare structural fields: the victim set (future humanity versus present affected communities), the resource allocation (alignment research and capability controls versus justice interventions), the timescale (decades versus the current deployment cycle), and the direction of suppression (near-term justice framed as distraction versus existential concern framed as speculative).',
    'If the disagreement is located in the victim set and the timescale, the two readings are not competing descriptions of one constraint but two constraints with different referents of concern. If it is located only in emphasis, they are one constraint under two framings and the decomposition is an authoring convenience rather than a structural fact.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Location of the kernel contest between the existential-risk and near-term-harms readings.').

omega_variable(
    nonexistent_persons_standing,
    'Do future persons, including those who would never exist, have standing as parties whose expected welfare can outweigh measurable present harms?',
    'Normative analysis plus a check on whether the framework admits non-present stakeholders: compare how the directionality derivation treats a powerless, trapped, non-present collective against a powerless, trapped, present one.',
    'If future persons lack standing, the victim set collapses to present communities, the priority''s moral justification weakens, and the arrangement is more extractive than this reading claims. If they have full standing, present harms are legitimately secondary under uncertainty about extinction.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(nonexistent_persons_standing, preference, 'Whether non-present persons count as parties, and at what weight.').

omega_variable(
    alignment_research_risk_reduction,
    'Does the alignment research this regime funds measurably reduce existential risk, or does it mainly certify continued capability development?',
    'Track whether safety evaluations have ever altered a frontier deployment decision; compare safety-motivated research outputs against capability investment; examine whether lab safety teams hold authority independent of commercial pressure.',
    'If alignment work does reduce risk, the arrangement is a genuine tangled rope whose extraction is the price of a real public good. If it does not, the coordination function is cover and the arrangement moves toward a snare with future humanity as the victim.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(alignment_research_risk_reduction, empirical, 'Whether funded alignment research reduces the risk it targets.').

omega_variable(
    suppression_mechanism,
    'Is the deprioritization of near-term harms structural (funding gates, agenda control, hiring and publication incentives) or internalized (researchers accepting the existential framing as the condition of being taken seriously)?',
    'Compare funding flows before and after the existential framing became dominant; survey near-term harms researchers on whether they recast their work in existential terms to obtain support; observe what happens to the field if a major funder redirects.',
    'If structural, redirecting funding would restore the near-term agenda quickly. If internalized, the suppression persists after the money moves, and the effective suppression is higher than the structural measure suggests.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism, empirical, 'Structural versus internalized suppression of the near-term harms agenda.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(ai_risk_prioritization__existential_risk_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(ai_r_tr_t0, ai_risk_prioritization__existential_risk_reading, theater_ratio, 0, 0.22).
narrative_ontology:measurement(ai_r_tr_t6, ai_risk_prioritization__existential_risk_reading, theater_ratio, 6, 0.27).
narrative_ontology:measurement(ai_r_tr_t12, ai_risk_prioritization__existential_risk_reading, theater_ratio, 12, 0.33).
narrative_ontology:measurement(ai_r_tr_t18, ai_risk_prioritization__existential_risk_reading, theater_ratio, 18, 0.39).
narrative_ontology:measurement(ai_r_tr_t24, ai_risk_prioritization__existential_risk_reading, theater_ratio, 24, 0.44).
narrative_ontology:measurement(ai_r_tr_t30, ai_risk_prioritization__existential_risk_reading, theater_ratio, 30, 0.48).

% Extraction over time
narrative_ontology:measurement(ai_r_be_t0, ai_risk_prioritization__existential_risk_reading, base_extractiveness, 0, 0.34).
narrative_ontology:measurement(ai_r_be_t6, ai_risk_prioritization__existential_risk_reading, base_extractiveness, 6, 0.4).
narrative_ontology:measurement(ai_r_be_t12, ai_risk_prioritization__existential_risk_reading, base_extractiveness, 12, 0.46).
narrative_ontology:measurement(ai_r_be_t18, ai_risk_prioritization__existential_risk_reading, base_extractiveness, 18, 0.51).
narrative_ontology:measurement(ai_r_be_t24, ai_risk_prioritization__existential_risk_reading, base_extractiveness, 24, 0.55).
narrative_ontology:measurement(ai_r_be_t30, ai_risk_prioritization__existential_risk_reading, base_extractiveness, 30, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(ai_r_su_t0, ai_risk_prioritization__existential_risk_reading, suppression_requirement, 0, 0.35).
narrative_ontology:measurement(ai_r_su_t6, ai_risk_prioritization__existential_risk_reading, suppression_requirement, 6, 0.42).
narrative_ontology:measurement(ai_r_su_t12, ai_risk_prioritization__existential_risk_reading, suppression_requirement, 12, 0.48).
narrative_ontology:measurement(ai_r_su_t18, ai_risk_prioritization__existential_risk_reading, suppression_requirement, 18, 0.54).
narrative_ontology:measurement(ai_r_su_t24, ai_risk_prioritization__existential_risk_reading, suppression_requirement, 24, 0.58).
narrative_ontology:measurement(ai_r_su_t30, ai_risk_prioritization__existential_risk_reading, suppression_requirement, 30, 0.62).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(ai_risk_prioritization__existential_risk_reading, resource_allocation).
narrative_ontology:affects_constraint(ai_risk_prioritization__existential_risk_reading, ai_risk_prioritization__near_term_harms_reading).

% DUAL FORMULATION NOTE:
% The ai_risk_prioritization kernel decomposes into readings that share a referent (the prioritization regime) but not a cost distribution. This reading locates the costs in future humanity and in the deprioritized near-term agenda; the sibling reading locates them in present affected communities and treats the x-risk institutions as the extractors. Because Îµ is reading-indexed over a fixed referent, the two are one constraint family, not one story with two measurements. The existential reading's institutional dominance shapes the sibling's funding and legitimacy environment, which is why the network edge runs from this story to the sibling.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
