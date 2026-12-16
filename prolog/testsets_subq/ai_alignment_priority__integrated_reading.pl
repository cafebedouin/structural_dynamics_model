% ============================================================================
% CONSTRAINT STORY: ai_alignment_priority__integrated_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-10
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_ai_alignment_priority__integrated_reading, []).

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
    narrative_ontology:measurement_basis/2,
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
 *   constraint_id: ai_alignment_priority__integrated_reading
 *   human_readable: Integrated Alignment Priority Norm (catastrophic and present harms as complementary)
 *   domain: technology_ethics/ai_governance
 *
 * SUMMARY:
 *   The alignment-priority constraint governs how the AI field allocates
 *   attention, funding, and legitimacy between catastrophic risk and present
 *   harms. This story is one reading of that kernel: the integrated reading
 *   holds that the two harm classes are complementary and that alignment
 *   should serve both without lexical priority. The sibling readings
 *   (existential_risk_reading, nearterm_harms_reading) each claim priority
 *   for one class; they are separate constraints with different extraction
 *   values, and this reading's extraction is moderate because it neither
 *   ignores present harms nor abandons catastrophic risk. What makes the
 *   reading structurally interesting is that its coordination function and
 *   its legitimacy function are the same structure: the both-and frame
 *   genuinely solves a portfolio problem and simultaneously supplies
 *   deployment with a defensible public position.
 *
 * KEY AGENTS:
 *   - frontier_ai_developers: Primary beneficiary and agenda shaper (institutional/arbitrage) â collects legitimacy and deployment latitude from the frame
 *   - alignment_research_funders: Agenda setter and secondary beneficiary (institutional/mobile) â administers the split between harm classes
 *   - present_affected_communities: Primary target (powerless/constrained) â bears deployment harms while receiving a share rather than priority
 *   - future_populations: Target without representation (powerless/trapped) â bears tail outcomes through proxies only
 *   - dual_methodology_evaluators: Secondary target (moderate/constrained) â carries the dual mandate on one budget
 *   - marginalized_community_advocates: Excluded voice (moderate/constrained) â represents affected communities without allocation power
 *   - ai_governance_regulators: Analytical observer (institutional/analytical) â reads the debate and mandates the evidence base
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(ai_alignment_priority__integrated_reading, 0.52).
domain_priors:suppression_score(ai_alignment_priority__integrated_reading, 0.44).
domain_priors:theater_ratio(ai_alignment_priority__integrated_reading, 0.38).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(ai_alignment_priority__integrated_reading, extractiveness, 0.52).
narrative_ontology:constraint_metric(ai_alignment_priority__integrated_reading, suppression_requirement, 0.44).
narrative_ontology:constraint_metric(ai_alignment_priority__integrated_reading, theater_ratio, 0.38).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(ai_alignment_priority__integrated_reading, accessibility_collapse, 0.35).
narrative_ontology:constraint_metric(ai_alignment_priority__integrated_reading, resistance, 0.48).

% --- Constraint claim ---
narrative_ontology:constraint_claim(ai_alignment_priority__integrated_reading, tangled_rope).
narrative_ontology:human_readable(ai_alignment_priority__integrated_reading, "Integrated Alignment Priority Norm (catastrophic and present harms as complementary)").
narrative_ontology:topic_domain(ai_alignment_priority__integrated_reading, "technology_ethics/ai_governance").

domain_priors:requires_active_enforcement(ai_alignment_priority__integrated_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(ai_alignment_priority__integrated_reading, '46e4a9c3-509a-47ca-853a-cbb78c4a5b64').
narrative_ontology:cs_kernel_codification('46e4a9c3-509a-47ca-853a-cbb78c4a5b64', distributed).
narrative_ontology:cs_authority_grounding('46e4a9c3-509a-47ca-853a-cbb78c4a5b64', distributed).
narrative_ontology:cs_reading_relation('46e4a9c3-509a-47ca-853a-cbb78c4a5b64', ai_alignment_priority__existential_risk_reading, influences).
narrative_ontology:cs_reading_relation('46e4a9c3-509a-47ca-853a-cbb78c4a5b64', ai_alignment_priority__nearterm_harms_reading, coexists_with).
narrative_ontology:cs_axiom('46e4a9c3-509a-47ca-853a-cbb78c4a5b64', foundational, dual_track_without_lexical_priority).
narrative_ontology:cs_axiom_status(dual_track_without_lexical_priority, holdable).
narrative_ontology:cs_axiom_grounding('46e4a9c3-509a-47ca-853a-cbb78c4a5b64', dual_track_without_lexical_priority, empirically_contingent).
narrative_ontology:cs_axiom('46e4a9c3-509a-47ca-853a-cbb78c4a5b64', foundational, moral_standing_spans_present_and_future).
narrative_ontology:cs_axiom_status(moral_standing_spans_present_and_future, holdable).
narrative_ontology:cs_axiom_grounding('46e4a9c3-509a-47ca-853a-cbb78c4a5b64', moral_standing_spans_present_and_future, deontological).
narrative_ontology:cs_reference_frame('46e4a9c3-509a-47ca-853a-cbb78c4a5b64', balanced_portfolio_alignment).
narrative_ontology:cs_drift_state('46e4a9c3-509a-47ca-853a-cbb78c4a5b64', contemporary_scaling_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('46e4a9c3-509a-47ca-853a-cbb78c4a5b64', '').
narrative_ontology:cs_kernel_id(ai_alignment_priority__integrated_reading, ai_alignment_priority).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(ai_alignment_priority__integrated_reading, frontier_ai_developers).
narrative_ontology:constraint_beneficiary(ai_alignment_priority__integrated_reading, alignment_research_funders).
narrative_ontology:constraint_victim(ai_alignment_priority__integrated_reading, present_affected_communities).
narrative_ontology:constraint_victim(ai_alignment_priority__integrated_reading, future_populations).
narrative_ontology:constraint_victim(ai_alignment_priority__integrated_reading, dual_methodology_evaluators).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Build and deploy frontier models and fund the largest safety organizations. The both-and framing gives them a defensible public position: they can point to red-teaming, audits, and present-harm programs as evidence of comprehensive alignment work while deployment continues. They shape what counts as 'both' by choosing which evaluations are run and published. They face little pressure from the arrangement itself and can move regulatory and reputational exposure across jurisdictions.
narrative_ontology:constraint_stakeholder(ai_alignment_priority__integrated_reading, frontier_ai_developers, beneficiary,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(ai_alignment_priority__integrated_reading, frontier_ai_developers, agenda_setter).

% Philanthropic and corporate programs that set the research portfolio. The integrated framing lets them justify balanced allocations without adjudicating between rival research communities, and lets them convene both camps under one agenda. Their exit is easy in principle, which is why the framing survives by keeping both camps willing to participate rather than by any single funder's commitment.
narrative_ontology:constraint_stakeholder(ai_alignment_priority__integrated_reading, alignment_research_funders, agenda_setter,
    institutional, generational, mobile, global).
narrative_ontology:stakeholder_secondary_role(ai_alignment_priority__integrated_reading, alignment_research_funders, beneficiary).

% People subject to automated decisions in hiring, benefits, policing, medicine, and moderation. Under the integrated norm their harms are acknowledged as one legitimate half of alignment, but they receive a share of a budget rather than priority, and they have no vote in how the share is set. They can avoid individual products; they cannot avoid the deployment environment.
narrative_ontology:constraint_stakeholder(ai_alignment_priority__integrated_reading, present_affected_communities, payer,
    powerless, biographical, constrained, global).

% People who do not yet exist and would bear the tail outcomes of advanced systems. They cannot advocate, testify, or withdraw, and their interests enter the debate only through proxies. Treating present and future harms as complementary makes their relative weight an ordinary budget question rather than a boundary that cannot be traded away.
narrative_ontology:constraint_stakeholder(ai_alignment_priority__integrated_reading, future_populations, payer,
    powerless, civilizational, trapped, global).

% Researchers and auditors who run red-teaming, benchmarks, and deployment audits under one mandate. The integrated norm asks them to cover both capability-risk and present-harm evaluation, while their headcount and timelines come from the same budget as the capability programs they assess. They can specialize in one methodology only by leaving the seat that requires both.
narrative_ontology:constraint_stakeholder(ai_alignment_priority__integrated_reading, dual_methodology_evaluators, payer,
    moderate, biographical, constrained, national).

% Civil-society organizations representing communities exposed to deployed systems. They are invited to comment periods and workshops but not to the allocation decisions where 'both' becomes percentages. Their testimony is cited as evidence that the present-harm half is legitimate, while their proposals about priority are treated as one input among many.
narrative_ontology:constraint_stakeholder(ai_alignment_priority__integrated_reading, marginalized_community_advocates, excluded,
    moderate, biographical, constrained, global).

% Agencies that write evaluation and reporting requirements. They read the priority debate from outside and tend to adopt the integrated framing because it lets them require both safety cases and impact assessments without picking a winner. Their remedies change what evidence counts, not who sets the balance.
narrative_ontology:constraint_stakeholder(ai_alignment_priority__integrated_reading, ai_governance_regulators, observer,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(ai_alignment_priority__integrated_reading, frontier_ai_developers).
narrative_ontology:fixing_cost_class(ai_alignment_priority__integrated_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Establishes a shared agenda and evaluation vocabulary for a field whose harm classes are causally entangled: capability advances generate both deployment harms and catastrophic risk, and separate communities had been duplicating infrastructure while discounting each other's evidence. One integrated agenda lets funders, labs, and auditors compare work, share benchmarks, and justify a portfolio instead of fighting over a single priority.
% TRANSFER_FUNCTION: Moves money, attention, and legitimacy. Money and attention flow from funders to the labs and research programs that can claim both halves. Legitimacy flows from the affected communities and future populations whose harms justify the alignment budget to the developers and funders who decide the split.
% ABSENT_VOICES: The people the budget is nominally for. Present affected communities are represented by advocates who are excluded from allocation decisions, and future populations have no representative at all. Both would object to being made commensurable in a share calculation; neither is in the room where 'both' becomes percentages.
% DISAPPEARANCE_RATIONALE: If the integrated norm vanished overnight, the field would split back into rival agendas: capability-risk programs would claim the safety budget and present-harm work would move to a separate applied-ethics track. Portfolio decisions, evaluation mandates, and the labs' public alignment claims would all have to be rebuilt around one camp or the other.
% FOUNDING_PROBLEM: Early alignment work was bifurcated: applied fairness and accountability work and long-horizon safety work used different methods, venues, and funding, and each treated the other as unserious or irrelevant. The result was duplicated infrastructure, incoherent policy advice, and no shared answer to what a safe deployed system would look like.
% FOUNDING_PROBLEM_CORROBORATION: Funders and labs attest that the bifurcation was real and that integration solved it. Independent academic surveys of the field, and civil-society organizations outside the beneficiary set, attest that the bifurcation was real but that integration in practice has meant present harms receiving a minority share while supplying legitimacy to deployment. Neither account is corroborated by the parties who bear the costs, because those parties were not present.
narrative_ontology:disappearance_verdict(ai_alignment_priority__integrated_reading, world_rearranges).
narrative_ontology:founding_problem_status(ai_alignment_priority__integrated_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(ai_alignment_priority__integrated_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(ai_alignment_priority__integrated_reading, 'none', 1).
narrative_ontology:epsilon_provenance(ai_alignment_priority__integrated_reading, 0.52, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(ai_alignment_priority__integrated_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(ai_alignment_priority__integrated_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(ai_alignment_priority__integrated_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate (0.52): the framing does not itself take anything from anyone, but it allocates a share and legitimizes the arrangement that produces the harms. Suppression is 0.44 rather than higher because the frame works mainly by reframing dissent as a false dichotomy rather than by exclusion; resistance (0.48) comes from both camps, each of which reads the frame as diluting its priority. Accessibility collapse is low (0.35): the rival readings stay live and articulable, which is why the constraint needs continuous rhetorical maintenance. Theater is 0.38: dual-methodology work is real, but the balance claim is asserted more often than measured. The measurement series run on one shared grid (0, 5, 10, 15, 20, 25, 30) with all three tracked metrics authored at every point; points at 25 and 30 are marked projected. The receipt surface records that the gains of the framing land on the developer seat and that fixing would be prohibitive for whoever could fix it, since any reallocation would cost more legitimacy than the fixer would individually recover.
 *
 * PERSPECTIVAL GAP:
 *   From the developer and funder seats the constraint reads as a mature, comprehensive agenda: both evaluation streams are funded and both communities are at the table. From the affected-communities seat the same structure reads as extraction with representation: their harms are the currency that legitimizes the budget while the split is decided elsewhere. From the evaluator seat it reads as an impossible workload. The same arrangement appears as coordination, as cover, and as overload depending on where you sit, and the engine computes that divergence from the seats rather than from the authored claim.
 *
 * DIRECTIONALITY LOGIC:
 *   Frontier developers sit nearest the beneficiary end: they collect legitimacy and continued deployment latitude from the frame. Funders sit slightly less beneficiary: they administer the split and are exposed if either camp withdraws. Present affected communities and future populations sit at the target end because the arrangement's justification rests on their harms while they control nothing. Evaluators sit near symmetric: they gain research funding and career standing from the dual mandate and pay with divided capacity. No directionality overrides are declared: derivation from the beneficiary/victim declarations plus exit options already separates the institutional seats (developers arbitrage, funders mobile, regulators analytical), and an override keyed to a power atom would blur seats the exit data already distinguishes.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether the integrated reading is a genuine coordination mechanism that has been partly captured, or a coordination story that was always cover. The victim declarations and the active-enforcement flag keep those apart: if the dual methodology were purely theatrical and no present-harm budget existed, the structure would compute as pure extraction with the developers as sole beneficiary. Because real evaluation work is funded and real harms are named, the structure is tangled rather than purely extractive. The genealogy check is the other half: the founding problem's status is contested and the disappearance verdict is world_rearranges, so the interview does not by itself raise a zombie flag; the capture signal is carried by the receipt naming the developer seat.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_commitment,
    'How should the ai_alignment_priority kernel be split among its readings, and is the integrated reading a distinct constraint or a weighted sum of the two priority readings?',
    'Compare extraction values and victim sets across the three readings once each is authored; if this reading''s extraction equals a weighted average of the siblings'' with no distinct victim structure, it is a sum rather than a reading.',
    'If it is a sum, this story should be merged into a weighted formulation and the kernel has two readings rather than three; if distinct, it stands as its own constraint with its own allocation structure.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_commitment, conceptual, 'Whether the integrated reading is structurally distinct from the two priority readings.').

omega_variable(
    coordination_vs_legitimation,
    'Is the integrated framing primarily a solution to a real portfolio problem, or a legitimacy device that lets deployment continue under an alignment label?',
    'Track whether present-harm findings actually change deployment decisions or only the public statements that accompany them; compare evaluation budgets against deployment revenue over the same period.',
    'If legitimacy dominates, the structure moves toward pure extraction with the developer seat as the sole capturer; if coordination dominates, it moves toward pure coordination and the victim declarations overstate the extraction.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(coordination_vs_legitimation, empirical, 'Coordination function versus legitimacy function of the both-and frame.').

omega_variable(
    allocation_rhetoric_gap,
    'Does the actual research and evaluation budget match the rhetorical balance between capability risk and present harms?',
    'Line-item audit of funder portfolios and lab safety budgets, classified by harm class, against the public statements that invoke both.',
    'A large gap would establish that the balance is performative and raise the theater ratio; a small gap would support the reading''s own account.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(allocation_rhetoric_gap, empirical, 'Whether the balanced allocation is real or asserted.').

omega_variable(
    victim_set_boundary,
    'Should future populations and present affected communities be weighted in one commensurable budget, or does the boundary between them rule out trade-off?',
    'Normative analysis of whether moral standing under uncertainty permits exchange rates between present and future harms; not resolvable by data.',
    'If incommensurable, the reading''s central move (a single balanced budget) is structurally invalid and each harm class needs its own constraint; if commensurable, the allocation question is well formed.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(victim_set_boundary, preference, 'Whether present and future harms can be traded off in one budget.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(ai_alignment_priority__integrated_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(ai_a_tr_t0, ai_alignment_priority__integrated_reading, theater_ratio, 0, 0.08).
narrative_ontology:measurement_basis(ai_a_tr_t0, observed).
narrative_ontology:measurement(ai_a_tr_t5, ai_alignment_priority__integrated_reading, theater_ratio, 5, 0.12).
narrative_ontology:measurement_basis(ai_a_tr_t5, observed).
narrative_ontology:measurement(ai_a_tr_t10, ai_alignment_priority__integrated_reading, theater_ratio, 10, 0.17).
narrative_ontology:measurement_basis(ai_a_tr_t10, observed).
narrative_ontology:measurement(ai_a_tr_t15, ai_alignment_priority__integrated_reading, theater_ratio, 15, 0.23).
narrative_ontology:measurement_basis(ai_a_tr_t15, observed).
narrative_ontology:measurement(ai_a_tr_t20, ai_alignment_priority__integrated_reading, theater_ratio, 20, 0.29).
narrative_ontology:measurement_basis(ai_a_tr_t20, observed).
narrative_ontology:measurement(ai_a_tr_t25, ai_alignment_priority__integrated_reading, theater_ratio, 25, 0.34).
narrative_ontology:measurement_basis(ai_a_tr_t25, projected).
narrative_ontology:measurement(ai_a_tr_t30, ai_alignment_priority__integrated_reading, theater_ratio, 30, 0.38).
narrative_ontology:measurement_basis(ai_a_tr_t30, projected).

% Extraction over time
narrative_ontology:measurement(ai_a_be_t0, ai_alignment_priority__integrated_reading, base_extractiveness, 0, 0.16).
narrative_ontology:measurement_basis(ai_a_be_t0, observed).
narrative_ontology:measurement(ai_a_be_t5, ai_alignment_priority__integrated_reading, base_extractiveness, 5, 0.22).
narrative_ontology:measurement_basis(ai_a_be_t5, observed).
narrative_ontology:measurement(ai_a_be_t10, ai_alignment_priority__integrated_reading, base_extractiveness, 10, 0.29).
narrative_ontology:measurement_basis(ai_a_be_t10, observed).
narrative_ontology:measurement(ai_a_be_t15, ai_alignment_priority__integrated_reading, base_extractiveness, 15, 0.36).
narrative_ontology:measurement_basis(ai_a_be_t15, observed).
narrative_ontology:measurement(ai_a_be_t20, ai_alignment_priority__integrated_reading, base_extractiveness, 20, 0.42).
narrative_ontology:measurement_basis(ai_a_be_t20, observed).
narrative_ontology:measurement(ai_a_be_t25, ai_alignment_priority__integrated_reading, base_extractiveness, 25, 0.47).
narrative_ontology:measurement_basis(ai_a_be_t25, projected).
narrative_ontology:measurement(ai_a_be_t30, ai_alignment_priority__integrated_reading, base_extractiveness, 30, 0.52).
narrative_ontology:measurement_basis(ai_a_be_t30, projected).

% Suppression requirement over time
narrative_ontology:measurement(ai_a_su_t0, ai_alignment_priority__integrated_reading, suppression_requirement, 0, 0.1).
narrative_ontology:measurement_basis(ai_a_su_t0, observed).
narrative_ontology:measurement(ai_a_su_t5, ai_alignment_priority__integrated_reading, suppression_requirement, 5, 0.15).
narrative_ontology:measurement_basis(ai_a_su_t5, observed).
narrative_ontology:measurement(ai_a_su_t10, ai_alignment_priority__integrated_reading, suppression_requirement, 10, 0.21).
narrative_ontology:measurement_basis(ai_a_su_t10, observed).
narrative_ontology:measurement(ai_a_su_t15, ai_alignment_priority__integrated_reading, suppression_requirement, 15, 0.27).
narrative_ontology:measurement_basis(ai_a_su_t15, observed).
narrative_ontology:measurement(ai_a_su_t20, ai_alignment_priority__integrated_reading, suppression_requirement, 20, 0.34).
narrative_ontology:measurement_basis(ai_a_su_t20, observed).
narrative_ontology:measurement(ai_a_su_t25, ai_alignment_priority__integrated_reading, suppression_requirement, 25, 0.39).
narrative_ontology:measurement_basis(ai_a_su_t25, projected).
narrative_ontology:measurement(ai_a_su_t30, ai_alignment_priority__integrated_reading, suppression_requirement, 30, 0.44).
narrative_ontology:measurement_basis(ai_a_su_t30, projected).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(ai_alignment_priority__integrated_reading, identity_coordination).
narrative_ontology:affects_constraint(ai_alignment_priority__integrated_reading, ai_alignment_priority__existential_risk_reading).
narrative_ontology:affects_constraint(ai_alignment_priority__integrated_reading, ai_alignment_priority__nearterm_harms_reading).

% DUAL FORMULATION NOTE:
% Constraint family ai_alignment_priority: one kernel (what alignment should prioritize) read three ways. This reading (integrated) has moderate extraction because it grants both harm classes; the existential-risk reading concentrates on catastrophic loss of control and the near-term-harms reading on present discriminatory and extractive harms. Each is authored as its own constraint with its own extraction value, victim set, and stakeholders; the family is linked here rather than folded into one story with a weighting parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
