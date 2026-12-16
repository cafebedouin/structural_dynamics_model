% ============================================================================
% CONSTRAINT STORY: ai_alignment_commitment__ethics_justice_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_ai_alignment_commitment__ethics_justice_reading, []).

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
 *   constraint_id: ai_alignment_commitment__ethics_justice_reading
 *   human_readable: AI Alignment Commitment (Ethics-Justice Reading)
 *   domain: AI governance/technology ethics
 *
 * SUMMARY:
 *   The AI alignment commitment is a contested kernel: a shared commitment
 *   that AI systems should be aligned, read differently by different parties.
 *   This story instantiates the ethics-justice reading, on which alignment
 *   means preventing the reproduction of social bias and present-day harm. On
 *   this reading the standing arrangement is the field's dominant
 *   control-oriented framing, which treats alignment as preventing
 *   catastrophic loss of control over advanced systems. The reading does not
 *   deny that control research is real work; it holds that the framing
 *   narrows what counts as alignment, concentrates funding and authority in
 *   the control community and the labs that host it, and leaves the people
 *   bearing present harms outside the agenda. The commitment coordinates
 *   professional identity and membership in a technical field (who counts as
 *   an alignment researcher), which is why identity_coordination is the
 *   declared coordination type. The claimed type is tangled rope because the
 *   coordination function (shared evaluations and safety practice) is genuine
 *   while the distribution of costs and benefits is asymmetric.
 *
 * KEY AGENTS:
 *   - frontier_ai_labs: agenda setter (institutional/arbitrage) - funds the agenda, gains legitimacy from the control framing
 *   - ai_safety_standards_bodies: agenda setter (institutional/constrained) - codify the field's consensus into evaluation requirements
 *   - safety_control_researchers: beneficiary (organized/mobile) - receive funding, positions, and definitional authority
 *   - marginalized_affected_communities: payer (powerless/constrained) - bear present harms with little standing in the definitional venues
 *   - ethics_justice_researchers: payer (moderate/constrained) - document present harm and are treated as adjacent to alignment
 *   - global_south_ai_researchers: excluded (powerless/constrained) - hold local knowledge without agenda authority
 *   - alignment_policy_analysts: observer (moderate/analytical) - document the definitional gap without power to change it
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(ai_alignment_commitment__ethics_justice_reading, 0.58).
domain_priors:suppression_score(ai_alignment_commitment__ethics_justice_reading, 0.55).
domain_priors:theater_ratio(ai_alignment_commitment__ethics_justice_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(ai_alignment_commitment__ethics_justice_reading, extractiveness, 0.58).
narrative_ontology:constraint_metric(ai_alignment_commitment__ethics_justice_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(ai_alignment_commitment__ethics_justice_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(ai_alignment_commitment__ethics_justice_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(ai_alignment_commitment__ethics_justice_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(ai_alignment_commitment__ethics_justice_reading, tangled_rope).
narrative_ontology:human_readable(ai_alignment_commitment__ethics_justice_reading, "AI Alignment Commitment (Ethics-Justice Reading)").
narrative_ontology:topic_domain(ai_alignment_commitment__ethics_justice_reading, "AI governance/technology ethics").

domain_priors:requires_active_enforcement(ai_alignment_commitment__ethics_justice_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(ai_alignment_commitment__ethics_justice_reading, '9152639f-d926-49e7-b41b-b0e6489d63d3').
narrative_ontology:cs_kernel_codification('9152639f-d926-49e7-b41b-b0e6489d63d3', distributed).
narrative_ontology:cs_authority_grounding('9152639f-d926-49e7-b41b-b0e6489d63d3', expertise).
narrative_ontology:cs_interpretation_layer_present('9152639f-d926-49e7-b41b-b0e6489d63d3').
narrative_ontology:cs_reading_relation('9152639f-d926-49e7-b41b-b0e6489d63d3', ai_alignment_commitment__safety_control_reading, coexists_with).
narrative_ontology:cs_reading_relation('9152639f-d926-49e7-b41b-b0e6489d63d3', ai_alignment_commitment__integrated_reading, influences).
narrative_ontology:cs_axiom('9152639f-d926-49e7-b41b-b0e6489d63d3', foundational, present_day_bias_reproduction_is_core_alignment_failure).
narrative_ontology:cs_axiom_status(present_day_bias_reproduction_is_core_alignment_failure, holdable).
narrative_ontology:cs_axiom_grounding('9152639f-d926-49e7-b41b-b0e6489d63d3', present_day_bias_reproduction_is_core_alignment_failure, empirically_contingent).
narrative_ontology:cs_axiom('9152639f-d926-49e7-b41b-b0e6489d63d3', foundational, justification_defers_to_those_bearing_present_harm).
narrative_ontology:cs_axiom_status(justification_defers_to_those_bearing_present_harm, holdable).
narrative_ontology:cs_axiom_grounding('9152639f-d926-49e7-b41b-b0e6489d63d3', justification_defers_to_those_bearing_present_harm, deontological).
narrative_ontology:cs_reference_frame('9152639f-d926-49e7-b41b-b0e6489d63d3', present_harm_prevention_framework).
narrative_ontology:cs_drift_state('9152639f-d926-49e7-b41b-b0e6489d63d3', contemporary_frontier_capability_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('9152639f-d926-49e7-b41b-b0e6489d63d3', '').
narrative_ontology:cs_kernel_id(ai_alignment_commitment__ethics_justice_reading, ai_alignment_commitment).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(ai_alignment_commitment__ethics_justice_reading, frontier_ai_labs).
narrative_ontology:constraint_beneficiary(ai_alignment_commitment__ethics_justice_reading, safety_control_researchers).
narrative_ontology:constraint_victim(ai_alignment_commitment__ethics_justice_reading, marginalized_affected_communities).
narrative_ontology:constraint_victim(ai_alignment_commitment__ethics_justice_reading, ethics_justice_researchers).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Build and deploy frontier models and fund much of the alignment research agenda. They gain legitimacy and regulatory cover when alignment is defined around speculative future control rather than around harms from systems already deployed, and they can shift research staff, lobbying, and deployment across jurisdictions. The definitional terms they set are inherited by standards bodies.
narrative_ontology:constraint_stakeholder(ai_alignment_commitment__ethics_justice_reading, frontier_ai_labs, agenda_setter,
    institutional, generational, arbitrage, global).

% Draw up evaluation thresholds, reporting duties, and safety frameworks. They depend on the technical consensus the alignment field produces, so the control-oriented definition enters their documents as the default, and they face industry pressure over scope and compliance cost. They could require present-harm testing, but only if the field treats such testing as alignment work.
narrative_ontology:constraint_stakeholder(ai_alignment_commitment__ethics_justice_reading, ai_safety_standards_bodies, agenda_setter,
    institutional, generational, constrained, national).

% Hold most of the alignment funding, lab positions, and public credibility for the view that alignment is the problem of keeping advanced systems under control. Their technical work is real and difficult. They move among labs, universities, and funders, and their standards of rigor decide what counts as a serious contribution.
narrative_ontology:constraint_stakeholder(ai_alignment_commitment__ethics_justice_reading, safety_control_researchers, beneficiary,
    organized, biographical, mobile, global).

% Live with automated decisions in benefits administration, hiring, policing, health care, and translation services. They bear the consequences when systems reproduce bias, and they have little standing in the venues where alignment is defined. They can sometimes avoid a particular service, but not the systems as a class.
narrative_ontology:constraint_stakeholder(ai_alignment_commitment__ethics_justice_reading, marginalized_affected_communities, payer,
    powerless, biographical, constrained, global).

% Document bias, build community-grounded evaluations, and measure present harm. Their work is often treated as adjacent to alignment rather than as alignment itself, which shows up in funding, hiring, and publication outcomes. Leaving the field or reframing the work as control research are the realistic paths available.
narrative_ontology:constraint_stakeholder(ai_alignment_commitment__ethics_justice_reading, ethics_justice_researchers, payer,
    moderate, biographical, constrained, global).

% Would bring direct knowledge of present harms and localization failures, but are underrepresented in the conferences, labs, and standards committees that define alignment. When included, it is usually as consultation rather than as agenda authority.
narrative_ontology:constraint_stakeholder(ai_alignment_commitment__ethics_justice_reading, global_south_ai_researchers, excluded,
    powerless, biographical, constrained, global).

% Compare how jurisdictions and disciplines define alignment and can document the gap between the control framing and present-harm accountability. They can convene and publicize, but cannot set the agenda or change funding.
narrative_ontology:constraint_stakeholder(ai_alignment_commitment__ethics_justice_reading, alignment_policy_analysts, observer,
    moderate, biographical, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(ai_alignment_commitment__ethics_justice_reading, frontier_ai_labs).
narrative_ontology:fixing_cost_class(ai_alignment_commitment__ethics_justice_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a shared technical standard for what counts as a safe, aligned AI system, so researchers, labs, and regulators can coordinate on evaluations, disclosure, and acceptable deployment without renegotiating the criteria from scratch each time.
% TRANSFER_FUNCTION: Moves research funding, prestige, agenda authority, and regulatory legitimacy toward control-oriented safety work and the labs that host it, while the costs of present-day bias and displacement settle on affected communities and on the researchers who document them.
% ABSENT_VOICES: Communities experiencing bias now, and Global South researchers, are largely absent from the rooms where alignment is defined; they would argue that the referent should be present harm. They appear here as payer and excluded seats rather than as agenda setters.
% DISAPPEARANCE_RATIONALE: Evaluation standards, lab safety policies, funding streams, conference norms, and regulatory expectations are all built on the commitment; removing it would force each to be rebuilt. The harms would not disappear, but the structure that decides who is responsible for them would.
% FOUNDING_PROBLEM: AI systems may behave in ways their builders do not intend or cannot foresee; the field was built to make 'systems do what we want' a tractable, shared engineering problem.
% FOUNDING_PROBLEM_CORROBORATION: Safety-control researchers and the labs attest that the founding problem is live and getting harder. Ethics and justice researchers, community advocates, and independent auditors attest from outside the benefiting set that the founding problem was always narrower than the present framing implies, since present harm to identifiable people was the original concern of fairness and accountability work. No party outside the benefiting set attests that the control framing alone addresses the problem.
narrative_ontology:disappearance_verdict(ai_alignment_commitment__ethics_justice_reading, world_rearranges).
narrative_ontology:founding_problem_status(ai_alignment_commitment__ethics_justice_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(ai_alignment_commitment__ethics_justice_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(ai_alignment_commitment__ethics_justice_reading, 'none', 1).
narrative_ontology:epsilon_provenance(ai_alignment_commitment__ethics_justice_reading, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(ai_alignment_commitment__ethics_justice_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(ai_alignment_commitment__ethics_justice_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(ai_alignment_commitment__ethics_justice_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate-high (0.58 at the interval end) because the arrangement channels attention, funding, and legitimacy away from present-harm work while still producing real safety output. Suppression is 0.55: the pressure is agenda and career pressure rather than force, but it is active. Theater is 0.45: ethics reviews, red-team reports, and responsible-AI statements frequently do not change deployment decisions, and the performative share rises over the interval. Accessibility collapse (0.45) and resistance (0.60) reflect that justice-oriented alignment work remains possible and contested. All three time series share one six-point grid (0, 6, 12, 18, 24, 30) so no metric is sampled on a different grid; the values rise with capability scaling and the consolidation of the control framing.
 *
 * PERSPECTIVAL GAP:
 *   From the labs and control-researcher seats the commitment reads as genuine coordination: shared evaluations, disclosed risks, safer systems. From the affected-community seat the same commitment reads as a structure that decides whose harm counts as a safety problem, with the answer being future harm rather than theirs. The engine computes the per-seat types from the structural data; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   The derivation runs from the beneficiary/victim declarations plus exit options. Frontier labs and control researchers are beneficiaries with arbitrage or mobile exit, so their d sits near the beneficiary end. Affected communities and ethics-justice researchers are declared victims with constrained exit, so their d sits near the target end; the communities' powerlessness pushes them further than the researchers' moderate standing. Standards bodies are agenda setters but constrained by political and industry inputs, so they land mid-range. No overrides are authored because the structural derivation already distinguishes the seats.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem (systems behaving in unintended ways) is live, but the ethics reading argues that the arrangement's mandate has drifted: the definition that funds control research also protects deployment. The tangled-rope classification is what keeps this from being mislabeled in either direction. A snare classification would assert that the coordination function is pure cover, which this reading does not establish and the complementarity omega leaves open. A rope classification would treat the asymmetric distribution of authority and cost as incidental, which the beneficiary/victim structure contradicts. A piton reading is also wrong at this point: there is a concentrated beneficiary that actively maintains the arrangement, so inertia is not the mechanism.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_contest_location,
    'This story is one reading of the ai_alignment_commitment kernel (ethics_justice_reading); where does it structurally diverge from the safety_control_reading and the integrated_reading?',
    'Compare the three stories'' referents and victim sets (present harmed communities here, future humanity in the safety reading, both in the integrated reading) together with their authored epsilon values.',
    'If the kernel is genuinely conjunctive, the integrated reading is the correct constraint and this reading''s claim of asymmetric extraction overstates the contest; if the commitment is disjunctive, this reading stands as a separate constraint with its own stable epsilon.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_contest_location, conceptual, 'Location of the kernel contest across the three alignment readings').

omega_variable(
    present_harm_causal_attribution,
    'Are the biases and harms this reading points to caused by alignment choices, or by deployment and product decisions outside the alignment function?',
    'Causal attribution studies that separate model behavior from deployment context, plus disclosure of where in the pipeline a mitigation was available and declined.',
    'If the harms are mostly deployment decisions, the extractiveness attributed to the alignment commitment falls and the constraint moves toward rope; if they are model-behavior failures, the reading''s attribution holds.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(present_harm_causal_attribution, empirical, 'Whether present harms are attributable to the alignment commitment').

omega_variable(
    safety_research_complementarity,
    'Does long-term control research compete with present-harm work for the same scarce resources, or does it produce tools that also reduce present harm?',
    'Portfolio analysis of funding and personnel over the interval, plus evaluation of whether interpretability, red-teaming, and evaluation methods developed for control transfer to bias and misuse testing.',
    'Strong complementarity would lower extractiveness toward the rope range and weaken the asymmetric-extraction claim; strong substitution would keep the constraint in the tangled-rope to snare range.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(safety_research_complementarity, empirical, 'Whether control-oriented safety research substitutes for or complements present-harm work').

omega_variable(
    extraction_receipt_seat,
    'Do the gains of the dominant framing accrue to the labs (legitimacy, regulatory cover, deployment freedom) or to the control research community (funding, prestige)?',
    'Trace funding flows, regulatory outcomes, and hiring against the two candidate seats; this reading names the labs, but a diffuse or researcher-captured receipt remains possible.',
    'If receipt is diffuse, the piton refinement and the receipt surface change; if it is the control community, the beneficiary structure shifts even though the victim structure does not.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(extraction_receipt_seat, empirical, 'Which seat receives the gains of the dominant alignment framing').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(ai_alignment_commitment__ethics_justice_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(ai_a_tr_t0, ai_alignment_commitment__ethics_justice_reading, theater_ratio, 0, 0.12).
narrative_ontology:measurement(ai_a_tr_t6, ai_alignment_commitment__ethics_justice_reading, theater_ratio, 6, 0.18).
narrative_ontology:measurement(ai_a_tr_t12, ai_alignment_commitment__ethics_justice_reading, theater_ratio, 12, 0.25).
narrative_ontology:measurement(ai_a_tr_t18, ai_alignment_commitment__ethics_justice_reading, theater_ratio, 18, 0.32).
narrative_ontology:measurement(ai_a_tr_t24, ai_alignment_commitment__ethics_justice_reading, theater_ratio, 24, 0.39).
narrative_ontology:measurement(ai_a_tr_t30, ai_alignment_commitment__ethics_justice_reading, theater_ratio, 30, 0.45).

% Extraction over time
narrative_ontology:measurement(ai_a_be_t0, ai_alignment_commitment__ethics_justice_reading, base_extractiveness, 0, 0.36).
narrative_ontology:measurement(ai_a_be_t6, ai_alignment_commitment__ethics_justice_reading, base_extractiveness, 6, 0.41).
narrative_ontology:measurement(ai_a_be_t12, ai_alignment_commitment__ethics_justice_reading, base_extractiveness, 12, 0.46).
narrative_ontology:measurement(ai_a_be_t18, ai_alignment_commitment__ethics_justice_reading, base_extractiveness, 18, 0.5).
narrative_ontology:measurement(ai_a_be_t24, ai_alignment_commitment__ethics_justice_reading, base_extractiveness, 24, 0.54).
narrative_ontology:measurement(ai_a_be_t30, ai_alignment_commitment__ethics_justice_reading, base_extractiveness, 30, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(ai_a_su_t0, ai_alignment_commitment__ethics_justice_reading, suppression_requirement, 0, 0.35).
narrative_ontology:measurement(ai_a_su_t6, ai_alignment_commitment__ethics_justice_reading, suppression_requirement, 6, 0.4).
narrative_ontology:measurement(ai_a_su_t12, ai_alignment_commitment__ethics_justice_reading, suppression_requirement, 12, 0.45).
narrative_ontology:measurement(ai_a_su_t18, ai_alignment_commitment__ethics_justice_reading, suppression_requirement, 18, 0.49).
narrative_ontology:measurement(ai_a_su_t24, ai_alignment_commitment__ethics_justice_reading, suppression_requirement, 24, 0.52).
narrative_ontology:measurement(ai_a_su_t30, ai_alignment_commitment__ethics_justice_reading, suppression_requirement, 30, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(ai_alignment_commitment__ethics_justice_reading, identity_coordination).
narrative_ontology:affects_constraint(ai_alignment_commitment__ethics_justice_reading, ai_alignment_commitment__safety_control_reading).
narrative_ontology:affects_constraint(ai_alignment_commitment__ethics_justice_reading, ai_alignment_commitment__integrated_reading).

% DUAL FORMULATION NOTE:
% The alignment commitment is one commitment read three ways. Each reading is a separate constraint with its own referent, victim set, and epsilon; linking them lets contamination propagate across the family without averaging their classifications.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
