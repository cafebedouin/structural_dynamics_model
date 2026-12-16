% ============================================================================
% CONSTRAINT STORY: article_51_self_defense__expansive_preventive_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_article_51_self_defense__expansive_preventive_reading, []).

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
    constraint_indexing:directionality_override/3,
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
 *   constraint_id: article_51_self_defense__expansive_preventive_reading
 *   human_readable: Article 51 Self-Defense: Expansive Preventive Reading
 *   domain: international law / security studies / constitutional interpretation
 *
 * SUMMARY:
 *   Article 51 of the UN Charter preserves 'the inherent right of individual
 *   or collective self-defence if an armed attack occurs.' This story is one
 *   reading of that kernel: the expansive preventive reading, on which the
 *   right is not exhausted by the charter text and extends to preemptive or
 *   preventive force against non-state actors and emerging threats whenever
 *   the acting state judges necessity demonstrated. It is a single,
 *   epsilon-invariant constraint; the sibling readings of the same text are
 *   separate constraints, not perspectives folded into this one. Structurally
 *   the reading is hybrid: it performs a real coordination function
 *   (decentralized deterrence and enforcement in the gap before collective
 *   action) while moving decision authority from the Security Council to the
 *   acting state and transferring physical costs onto target-region
 *   populations.
 *
 * KEY AGENTS:
 *   - militarily_capable_states: agenda setter and beneficiary (powerful/arbitrage) â interpret necessity, act, and collect strategic latitude
 *   - defense_industrial_base: organized beneficiary (organized/mobile) â collects procurement and sustainment revenue
 *   - target_region_populations: primary payer (powerless/trapped) â bears casualties, displacement, institutional collapse
 *   - security_council_authorization_authority: institutional payer (institutional/constrained) â loses the authorization function it holds by charter text
 *   - non_state_armed_group: excluded (moderate/trapped) â supplies the factual predicate without standing
 *   - international_law_epistemic_community: analytical observer (analytical/analytical) â renders competing doctrinal readings
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(article_51_self_defense__expansive_preventive_reading, 0.72).
domain_priors:suppression_score(article_51_self_defense__expansive_preventive_reading, 0.78).
domain_priors:theater_ratio(article_51_self_defense__expansive_preventive_reading, 0.56).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(article_51_self_defense__expansive_preventive_reading, extractiveness, 0.72).
narrative_ontology:constraint_metric(article_51_self_defense__expansive_preventive_reading, suppression_requirement, 0.78).
narrative_ontology:constraint_metric(article_51_self_defense__expansive_preventive_reading, theater_ratio, 0.56).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(article_51_self_defense__expansive_preventive_reading, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(article_51_self_defense__expansive_preventive_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(article_51_self_defense__expansive_preventive_reading, tangled_rope).
narrative_ontology:human_readable(article_51_self_defense__expansive_preventive_reading, "Article 51 Self-Defense: Expansive Preventive Reading").
narrative_ontology:topic_domain(article_51_self_defense__expansive_preventive_reading, "international law / security studies / constitutional interpretation").

domain_priors:requires_active_enforcement(article_51_self_defense__expansive_preventive_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(article_51_self_defense__expansive_preventive_reading, 'b17d193f-c8ea-4a16-a50a-8e415a308455').
narrative_ontology:cs_kernel_codification('b17d193f-c8ea-4a16-a50a-8e415a308455', fixed_text).
narrative_ontology:cs_authority_grounding('b17d193f-c8ea-4a16-a50a-8e415a308455', practice).
narrative_ontology:cs_interpretation_layer_present('b17d193f-c8ea-4a16-a50a-8e415a308455').
narrative_ontology:cs_reading_relation('b17d193f-c8ea-4a16-a50a-8e415a308455', article_51_self_defense__narrow_armed_attack_reading, forecloses).
narrative_ontology:cs_reading_relation('b17d193f-c8ea-4a16-a50a-8e415a308455', article_51_self_defense__unable_unwilling_doctrine_reading, influences).
narrative_ontology:cs_axiom('b17d193f-c8ea-4a16-a50a-8e415a308455', foundational, inherent_right_not_exhausted_by_charter_text).
narrative_ontology:cs_axiom_status(inherent_right_not_exhausted_by_charter_text, holdable).
narrative_ontology:cs_axiom_grounding('b17d193f-c8ea-4a16-a50a-8e415a308455', inherent_right_not_exhausted_by_charter_text, conventional).
narrative_ontology:cs_axiom('b17d193f-c8ea-4a16-a50a-8e415a308455', foundational, necessity_determination_rests_with_acting_state).
narrative_ontology:cs_axiom_status(necessity_determination_rests_with_acting_state, holdable).
narrative_ontology:cs_axiom_grounding('b17d193f-c8ea-4a16-a50a-8e415a308455', necessity_determination_rests_with_acting_state, instrumental).
narrative_ontology:cs_axiom('b17d193f-c8ea-4a16-a50a-8e415a308455', secondary, caroline_imminence_formula_controls).
narrative_ontology:cs_axiom_status(caroline_imminence_formula_controls, overridden).
narrative_ontology:cs_axiom_grounding('b17d193f-c8ea-4a16-a50a-8e415a308455', caroline_imminence_formula_controls, conventional).
narrative_ontology:cs_reference_frame('b17d193f-c8ea-4a16-a50a-8e415a308455', inherent_right_of_anticipatory_self_defense).
narrative_ontology:cs_drift_state('b17d193f-c8ea-4a16-a50a-8e415a308455', post_2001_security_environment, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('b17d193f-c8ea-4a16-a50a-8e415a308455', '').
narrative_ontology:cs_kernel_id(article_51_self_defense__expansive_preventive_reading, article_51_self_defense).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(article_51_self_defense__expansive_preventive_reading, militarily_capable_states).
narrative_ontology:constraint_beneficiary(article_51_self_defense__expansive_preventive_reading, defense_industrial_base).
narrative_ontology:constraint_victim(article_51_self_defense__expansive_preventive_reading, target_region_populations).
narrative_ontology:constraint_victim(article_51_self_defense__expansive_preventive_reading, security_council_authorization_authority).
narrative_ontology:constraint_vindicates(article_51_self_defense__expansive_preventive_reading, inherent_self_defense_right).
narrative_ontology:constraint_vindicates(article_51_self_defense__expansive_preventive_reading, unilateral_necessity_determination).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Have the reach to strike across borders and interpret for themselves whether necessity has been demonstrated. They gain strategic latitude and domestic political credit from the reading, and can choose among unilateral action, regional organization, coalition, or Council authorization. What they bear is legal exposure, precedent risk, and the possibility that the same reading is later turned against them.
narrative_ontology:constraint_stakeholder(article_51_self_defense__expansive_preventive_reading, militarily_capable_states, agenda_setter,
    powerful, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(article_51_self_defense__expansive_preventive_reading, militarily_capable_states, beneficiary).

% Supplies munitions, surveillance, and logistics to states exercising the reading. Procurement, sustainment, and intelligence contracts grow with each operation, and it can sell to other buyers if one state's demand falls. It collects materially without bearing the legal exposure or the physical risk of the operations.
narrative_ontology:constraint_stakeholder(article_51_self_defense__expansive_preventive_reading, defense_industrial_base, beneficiary,
    organized, biographical, mobile, global).

% Live where the strikes occur. They bear casualties, displacement, and the collapse of local institutions, and have no channel to contest the necessity determination that authorizes force against them. Their objections reach the record, if at all, through distant organizations and post-hoc investigations.
narrative_ontology:constraint_stakeholder(article_51_self_defense__expansive_preventive_reading, target_region_populations, payer,
    powerless, biographical, trapped, local).

% Holds the charter's collective-security decision role: the Council is supposed to determine threats and authorize force. Each unilateral preventive operation discharges that function without its authorization and makes the authorization less necessary next time. It can convene, protest, and pass resolutions, but it cannot reverse an operation already under way.
narrative_ontology:constraint_stakeholder(article_51_self_defense__expansive_preventive_reading, security_council_authorization_authority, payer,
    institutional, generational, constrained, global).

% Is the named threat in many of the necessity determinations but has no standing in the forum that assesses them. Its conduct supplies the factual predicate; its own account of the conflict is not admitted. It is subject to force and to designation, and can shape the record only by acting or ceasing to act.
narrative_ontology:constraint_stakeholder(article_51_self_defense__expansive_preventive_reading, non_state_armed_group, excluded,
    moderate, biographical, trapped, regional).

% Scholars, treaty-body experts, and jurists read the same text and render competing interpretations. They produce both the doctrines the acting states cite and the critiques their opponents cite. They neither collect the gains nor bear the physical costs, but their framing shapes what counts as necessity demonstrated.
narrative_ontology:constraint_stakeholder(article_51_self_defense__expansive_preventive_reading, international_law_epistemic_community, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(article_51_self_defense__expansive_preventive_reading, militarily_capable_states).
narrative_ontology:fixing_cost_class(article_51_self_defense__expansive_preventive_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides decentralized enforcement of the prohibition on the use of force: when a threat is identified and the Security Council cannot or will not act, a state can respond to protect itself and its allies. The right also serves as a deterrent signal and as assurance that states are not defenseless during the gap before collective action.
% TRANSFER_FUNCTION: Moves decision authority from the Security Council to the acting state, physical security and political autonomy toward militarily capable states, and casualties, displacement, and institutional destruction onto target-region populations; procurement revenue moves from state budgets to the defense industrial base.
% ABSENT_VOICES: Target-region populations, non-state groups, and states without military reach: they bear the consequences of necessity determinations they cannot contest. The General Assembly and the ICJ speak but do not adjudicate. Their absence is what lets 'necessity demonstrated' remain a self-certified formula.
% DISAPPEARANCE_RATIONALE: States with military reach would re-create an equivalent right through practice within a generation: deterrence planning, alliance commitments, and the procurement base all presuppose it. Target populations would see fewer strikes in the short run and the Council's authorization role would become more central, but the underlying security demand would push toward a renegotiated exception rather than its abolition.
% FOUNDING_PROBLEM: After 1945, war was outlawed but states needed an exception preserving the ability to defend themselves during the interval before the Security Council could act; the founding problem was how to leave states a defensive recourse without restoring a general right of war.
% FOUNDING_PROBLEM_CORROBORATION: Militarily capable states and defense ministries attest that the problem is live, citing non-state terrorism and emerging-weapon threats. International law scholars, the ICJ's advisory tradition, and target-region organizations attest that the arrangement has moved well past the founding problem into discretionary preventive force. No external body has been able to adjudicate the disagreement, which is itself part of what the constraint does.
narrative_ontology:disappearance_verdict(article_51_self_defense__expansive_preventive_reading, world_rearranges).
narrative_ontology:founding_problem_status(article_51_self_defense__expansive_preventive_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(article_51_self_defense__expansive_preventive_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(article_51_self_defense__expansive_preventive_reading, 'none', 1).
narrative_ontology:epsilon_provenance(article_51_self_defense__expansive_preventive_reading, 0.72, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(article_51_self_defense__expansive_preventive_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(article_51_self_defense__expansive_preventive_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(article_51_self_defense__expansive_preventive_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.72 at the end of the interval because the trigger has migrated from a verifiable event (armed attack) to a judgment the actor makes about itself (necessity), decoupling the cost imposed from any check on the imposer. Suppression is 0.78: target populations cannot contest the determination, and the institutional alternative is displaced rather than defeated in argument. Theater ratio is 0.56 and rising: legal memoranda, coalition statements, and post-hoc justification consume real resources while the operative test remains self-certification. Accessibility collapse of 0.6 reflects that judicial and multilateral alternatives remain formally available but have not altered an operation in progress; resistance of 0.55 reflects real contestation from target-region organizations, scholarly communities, and some states. The temporal series run on one shared grid (1945, 1967, 1986, 2001, 2011, 2025) so every tracked metric is authored at every point; the trajectory is monotonic and reads as accumulation of extraction on a stable coordination base rather than a phase change.
 *
 * PERSPECTIVAL GAP:
 *   From the acting state's seat the arrangement is protective and largely coordinative: a threat is identified, force is calibrated, and the alternative is paralysis. From the target-region seat the same structure is an unaccountable imposition of lethal cost. From the Security Council's seat it is a transfer of the authorization function it holds by text. From the defense industrial seat it is demand. From the epistemic community's seat it is a contested doctrinal claim. The engine computes this divergence from the seat data; the authored claim does not adjudicate it.
 *
 * DIRECTIONALITY LOGIC:
 *   Militarily capable states are beneficiaries (strategic latitude, political credit) but not full beneficiaries: they bear legal exposure, precedent risk, and the risk that the reading is later used against them, so the powerful atom is overridden from the derived near-beneficiary value to 0.3. The defense industrial base is a beneficiary with mobile exit, so it sits near the beneficiary end. Target-region populations are powerless with no exit, so they sit at the target end. The Security Council authorization authority is a payer by loss of function but retains institutional continuity and constrained exit, so it is a target without being at the extreme. Non-state armed groups are excluded from the legal conversation rather than coordinated by it.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem is contested rather than dead, so the R5 mismatch test does not flag capture or zombie persistence: the security demand is real, while the self-certifying procedure no longer tracks the problem it was built to solve. The distinction that matters is between coordination and extraction. If necessity were an objective, reviewable condition with a functioning multilateral check, the reading would be coordination-like. If the coordination story were pure cover, it would be a snare. The authored metrics place it in between, which is why the claim is tangled_rope. A theater ratio above 0.5 warns that the justification apparatus is increasingly performative, but it does not by itself make the constraint inert: the arrangement is actively maintained and enforced, not merely staged.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This is one reading of the article_51_self_defense kernel: where does the disagreement with the sibling readings sit structurally, and does the choice of reading change the measured extractiveness?',
    'Hold the kernel fixed and vary only the reading: compare this file with article_51_self_defense__narrow_armed_attack_reading and article_51_self_defense__unable_unwilling_doctrine_reading on the trigger condition (armed attack vs. emerging threat), the attributing actor (state vs. non-state), and who determines necessity.',
    'The narrow reading would sharply reduce extractiveness for capable states and raise suppression of unilateral force; the unable/unwilling reading would shift extraction toward host-state populations while preserving multilateral framing. If the readings'' extractiveness differ by a wide margin, they are separate constraints rather than one constraint with a perspective parameter.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Kernel-reading under-determination: one charter text emits structurally different constraints under different trigger premises.').

omega_variable(
    necessity_self_judgment,
    'Is ''necessity demonstrated'' an objective condition subject to ex post review, or a self-certification by the acting state?',
    'Compare cases where the necessity claim was later contradicted by evidence (threat intelligence, capability assessments) and observe whether any external body altered the legal consequence or the operation.',
    'If self-judged, effective extraction rises toward the target end for populations and the coordination function reduces largely to the acting state''s own assurance; if objective, the reading converges toward the narrow sibling and extractiveness falls.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(necessity_self_judgment, conceptual, 'Whether necessity is a reviewable fact or a state-certified formula.').

omega_variable(
    imminence_threshold,
    'Does the reading retain imminence as a hard threshold, or is imminence one factor inside a broader preventive calculus?',
    'Case comparison of operations against threats later shown to be years from capability versus operations against imminent ones, plus reading of legal memoranda for whether imminence is argued or presumed.',
    'Dropping imminence moves the reading from preemption toward preventive war and would raise both extractiveness and the theater ratio; retaining it keeps the reading closer to the narrow sibling.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(imminence_threshold, conceptual, 'The preemptive versus preventive boundary inside the expansive reading.').

omega_variable(
    defense_sector_capture,
    'Is the expansion of the reading driven by the threat environment or by the material interests of the defense sector and the political economy of military spending?',
    'Compare threat assessments against procurement and lobbying records; test whether operations cluster where contracts and basing exist, controlling for threat indicators.',
    'If capture is substantial, gain_flow should shift from the acting states to the defense industrial base and the constraint reads closer to extraction; if threat-driven, the coordination function carries more of the measured extractiveness.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(defense_sector_capture, empirical, 'Whether the beneficiary structure is strategic or commercial.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(article_51_self_defense__expansive_preventive_reading, 1945, 2025).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(arti_tr_t1945, article_51_self_defense__expansive_preventive_reading, theater_ratio, 1945, 0.25).
narrative_ontology:measurement(arti_tr_t1967, article_51_self_defense__expansive_preventive_reading, theater_ratio, 1967, 0.3).
narrative_ontology:measurement(arti_tr_t1986, article_51_self_defense__expansive_preventive_reading, theater_ratio, 1986, 0.34).
narrative_ontology:measurement(arti_tr_t2001, article_51_self_defense__expansive_preventive_reading, theater_ratio, 2001, 0.42).
narrative_ontology:measurement(arti_tr_t2011, article_51_self_defense__expansive_preventive_reading, theater_ratio, 2011, 0.5).
narrative_ontology:measurement(arti_tr_t2025, article_51_self_defense__expansive_preventive_reading, theater_ratio, 2025, 0.56).

% Extraction over time
narrative_ontology:measurement(arti_be_t1945, article_51_self_defense__expansive_preventive_reading, base_extractiveness, 1945, 0.45).
narrative_ontology:measurement(arti_be_t1967, article_51_self_defense__expansive_preventive_reading, base_extractiveness, 1967, 0.5).
narrative_ontology:measurement(arti_be_t1986, article_51_self_defense__expansive_preventive_reading, base_extractiveness, 1986, 0.54).
narrative_ontology:measurement(arti_be_t2001, article_51_self_defense__expansive_preventive_reading, base_extractiveness, 2001, 0.61).
narrative_ontology:measurement(arti_be_t2011, article_51_self_defense__expansive_preventive_reading, base_extractiveness, 2011, 0.67).
narrative_ontology:measurement(arti_be_t2025, article_51_self_defense__expansive_preventive_reading, base_extractiveness, 2025, 0.72).

% Suppression requirement over time
narrative_ontology:measurement(arti_su_t1945, article_51_self_defense__expansive_preventive_reading, suppression_requirement, 1945, 0.4).
narrative_ontology:measurement(arti_su_t1967, article_51_self_defense__expansive_preventive_reading, suppression_requirement, 1967, 0.47).
narrative_ontology:measurement(arti_su_t1986, article_51_self_defense__expansive_preventive_reading, suppression_requirement, 1986, 0.54).
narrative_ontology:measurement(arti_su_t2001, article_51_self_defense__expansive_preventive_reading, suppression_requirement, 2001, 0.64).
narrative_ontology:measurement(arti_su_t2011, article_51_self_defense__expansive_preventive_reading, suppression_requirement, 2011, 0.72).
narrative_ontology:measurement(arti_su_t2025, article_51_self_defense__expansive_preventive_reading, suppression_requirement, 2025, 0.78).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(article_51_self_defense__expansive_preventive_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(article_51_self_defense__expansive_preventive_reading, article_51_self_defense__narrow_armed_attack_reading).
narrative_ontology:affects_constraint(article_51_self_defense__expansive_preventive_reading, article_51_self_defense__unable_unwilling_doctrine_reading).

% DUAL FORMULATION NOTE:
% Constraint family for the Article 51 kernel: the expansive preventive reading (this story), the narrow armed attack reading, and the unable/unwilling doctrine reading are structurally distinct constraints emitted from one text. They differ in trigger (armed attack vs. emerging threat vs. host-state failure), in who determines necessity (state vs. Council vs. hybrid), and therefore in extractiveness; they are linked rather than merged because each has a stable value under its own reading.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(article_51_self_defense__expansive_preventive_reading, powerful, 0.3).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
