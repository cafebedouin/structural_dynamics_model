% ============================================================================
% CONSTRAINT STORY: total_war_reachability_boundary__contingent_reachability_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_total_war_reachability_boundary__contingent_reachability_reading, []).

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
 *   constraint_id: total_war_reachability_boundary__contingent_reachability_reading
 *   human_readable: Total War Reachability Boundary (Contingent Reachability Reading)
 *   domain: international_relations/strategic_studies/nuclear_deterrence
 *
 * SUMMARY:
 *   The total-war reachability boundary is the standing arrangement that
 *   keeps unlimited war between great powers out of the feasible set: nuclear
 *   posture and command systems, alliance guarantees, treaty machinery,
 *   export controls, and the strategic community that interprets them. This
 *   file is ONE READING of that kernel (kernel_id
 *   total_war_reachability_boundary, reading_id
 *   contingent_reachability_reading). It holds that reachability is
 *   technology-dependent: the current contraction of the strategic space is
 *   an atrophied capability maintained by inertia and theater, and it could
 *   reverse with technological change (counterforce accuracy, missile
 *   defense, sensing, autonomy, cyber). The standing arrangement under
 *   contest is the same for all readings; epsilon differs because each
 *   reading assesses its robustness differently. contraction_reading treats
 *   the contraction as a near-structural elimination of winnable total war
 *   (low epsilon, mountain-like); dropping_reading treats it as a
 *   coordination equilibrium that holds because all parties prefer it
 *   (moderate epsilon, rope-like); this reading treats it as a hybrid with
 *   genuine coordination, active enforcement, asymmetric extraction, and a
 *   substantial theatrical maintenance layer (epsilon 0.58, claimed
 *   tangled_rope with piton-like maintenance). The three are linked as a
 *   constraint family rather than merged into one file.
 *
 * KEY AGENTS:
 *   - nuclear_armed_states: agenda setter and beneficiary (institutional / constrained) â set doctrine and posture, collect security and status, bear reciprocal vulnerability
 *   - defense_industrial_base: beneficiary (organized / mobile) â builds and maintains the systems, captures modernization revenue
 *   - exposed_populations: primary payer (powerless / trapped) â bear annihilation risk without voice in posture decisions
 *   - non_nuclear_states: payer (moderate / constrained) â bound by an asymmetric bargain, dependent on protection or exposed to pressure
 *   - disarmament_coalition: excluded (moderate / constrained) â would object, holds treaty language but no posture authority
 *   - strategic_studies_analysts: observer (analytical / analytical) â model stability, argue over whether the contraction is robust
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(total_war_reachability_boundary__contingent_reachability_reading, 0.58).
domain_priors:suppression_score(total_war_reachability_boundary__contingent_reachability_reading, 0.72).
domain_priors:theater_ratio(total_war_reachability_boundary__contingent_reachability_reading, 0.58).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(total_war_reachability_boundary__contingent_reachability_reading, extractiveness, 0.58).
narrative_ontology:constraint_metric(total_war_reachability_boundary__contingent_reachability_reading, suppression_requirement, 0.72).
narrative_ontology:constraint_metric(total_war_reachability_boundary__contingent_reachability_reading, theater_ratio, 0.58).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(total_war_reachability_boundary__contingent_reachability_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(total_war_reachability_boundary__contingent_reachability_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(total_war_reachability_boundary__contingent_reachability_reading, tangled_rope).
narrative_ontology:human_readable(total_war_reachability_boundary__contingent_reachability_reading, "Total War Reachability Boundary (Contingent Reachability Reading)").
narrative_ontology:topic_domain(total_war_reachability_boundary__contingent_reachability_reading, "international_relations/strategic_studies/nuclear_deterrence").

domain_priors:requires_active_enforcement(total_war_reachability_boundary__contingent_reachability_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(total_war_reachability_boundary__contingent_reachability_reading, '8d1f41dd-c3dc-4f80-bde5-bdc1cef988f8').
narrative_ontology:cs_kernel_codification('8d1f41dd-c3dc-4f80-bde5-bdc1cef988f8', distributed).
narrative_ontology:cs_authority_grounding('8d1f41dd-c3dc-4f80-bde5-bdc1cef988f8', practice).
narrative_ontology:cs_interpretation_layer_present('8d1f41dd-c3dc-4f80-bde5-bdc1cef988f8').
narrative_ontology:cs_reading_relation('8d1f41dd-c3dc-4f80-bde5-bdc1cef988f8', total_war_reachability_boundary__contraction_reading, influences).
narrative_ontology:cs_reading_relation('8d1f41dd-c3dc-4f80-bde5-bdc1cef988f8', total_war_reachability_boundary__dropping_reading, coexists_with).
narrative_ontology:cs_axiom('8d1f41dd-c3dc-4f80-bde5-bdc1cef988f8', foundational, reachability_is_technology_contingent).
narrative_ontology:cs_axiom_status(reachability_is_technology_contingent, holdable).
narrative_ontology:cs_axiom_grounding('8d1f41dd-c3dc-4f80-bde5-bdc1cef988f8', reachability_is_technology_contingent, empirically_contingent).
narrative_ontology:cs_axiom('8d1f41dd-c3dc-4f80-bde5-bdc1cef988f8', secondary, maintenance_capability_is_atrophied).
narrative_ontology:cs_axiom_status(maintenance_capability_is_atrophied, holdable).
narrative_ontology:cs_axiom_grounding('8d1f41dd-c3dc-4f80-bde5-bdc1cef988f8', maintenance_capability_is_atrophied, empirically_contingent).
narrative_ontology:cs_reference_frame('8d1f41dd-c3dc-4f80-bde5-bdc1cef988f8', technology_contingent_reachability).
narrative_ontology:cs_drift_state('8d1f41dd-c3dc-4f80-bde5-bdc1cef988f8', contemporary_second_nuclear_age, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('8d1f41dd-c3dc-4f80-bde5-bdc1cef988f8', '').
narrative_ontology:cs_kernel_id(total_war_reachability_boundary__contingent_reachability_reading, total_war_reachability_boundary).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(total_war_reachability_boundary__contingent_reachability_reading, nuclear_armed_states).
narrative_ontology:constraint_beneficiary(total_war_reachability_boundary__contingent_reachability_reading, defense_industrial_base).
narrative_ontology:constraint_victim(total_war_reachability_boundary__contingent_reachability_reading, exposed_populations).
narrative_ontology:constraint_victim(total_war_reachability_boundary__contingent_reachability_reading, non_nuclear_states).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Sit at the table that defines the boundary: they write doctrine, set posture, and fund modernization while their warheads and command systems are what make unlimited war self-defeating. They collect the security and status the boundary confers and cannot leave the arrangement unilaterally without accepting vulnerability. The same states invest in counterforce, missile defense, sensing, and autonomy that could, over time, erode the mutual vulnerability their protection rests on.
narrative_ontology:constraint_stakeholder(total_war_reachability_boundary__contingent_reachability_reading, nuclear_armed_states, agenda_setter,
    institutional, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(total_war_reachability_boundary__contingent_reachability_reading, nuclear_armed_states, beneficiary).

% Designs, builds, and maintains warheads, delivery systems, and command infrastructure under contracts justified by the boundary's persistence. Revenue rises with modernization cycles and with uncertainty about the boundary's strength; firms can shift between programs and customers but not out of the enterprise.
narrative_ontology:constraint_stakeholder(total_war_reachability_boundary__contingent_reachability_reading, defense_industrial_base, beneficiary,
    organized, generational, mobile, national).

% Live inside the boundary's guarantee and its risk at once: they receive the absence of great-power war and bear the possibility of annihilation in a crisis they do not control. They cannot leave the planet, cannot audit the posture decisions that set their risk, and are represented in the process only indirectly.
narrative_ontology:constraint_stakeholder(total_war_reachability_boundary__contingent_reachability_reading, exposed_populations, payer,
    powerless, biographical, trapped, global).

% Trade freedom of action for the regime's promise of protection or disarmament: some shelter under extended deterrence, some face sanctions or military pressure for any nuclear ambition, and most are bound by a treaty whose bargain is enforced asymmetrically. Their exit options run from legal and diplomatic work to breakout, both costly.
narrative_ontology:constraint_stakeholder(total_war_reachability_boundary__contingent_reachability_reading, non_nuclear_states, payer,
    moderate, generational, constrained, national).

% Would object to the arrangement's permanence and to the risk imposed on them without consent; they argue the boundary's maintenance has become an end in itself. They hold moral authority, hibakusha testimony, and treaty language, but they sit outside the councils where posture is decided, and their prohibition treaty binds no armed state.
narrative_ontology:constraint_stakeholder(total_war_reachability_boundary__contingent_reachability_reading, disarmament_coalition, excluded,
    moderate, generational, constrained, global).

% Study whether the boundary is holding, eroding, or reversing; they model crises, estimate arsenal survivability, and argue over whether the current contraction is robust or an atrophied capability. They neither collect the arrangement's gains nor bear its risk more than anyone else.
narrative_ontology:constraint_stakeholder(total_war_reachability_boundary__contingent_reachability_reading, strategic_studies_analysts, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(total_war_reachability_boundary__contingent_reachability_reading, nuclear_armed_states).
narrative_ontology:fixing_cost_class(total_war_reachability_boundary__contingent_reachability_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Organizes restraint among great powers around shared vulnerability: it makes unlimited war self-defeating, provides channels for crisis communication and accident prevention, and coordinates expectations about what counts as a survivable provocation. The same structure stabilizes alliance commitments and nonproliferation bargaining.
% TRANSFER_FUNCTION: Moves existential risk from decision-makers to populations, resources from publics to strategic establishments and industry, and strategic autonomy from non-nuclear states to armed states; in return it delivers the absence of great-power total war.
% ABSENT_VOICES: The people who would bear the consequences of failure are not in the room where posture is set: populations of the global South, hibakusha, TPNW states, and future generations. They would object that their risk is set by others and that the disarmament bargain is unenforced; they are structurally excluded from the councils that decide modernization.
% DISAPPEARANCE_RATIONALE: If the boundary and its supporting posture vanished overnight, alliance guarantees, force structures, and nonproliferation assumptions would reorganize within years: some states would seek warheads, others would disarm, and crisis behavior would change immediately. The absence of great-power war since 1945 is not a fact of nature that would simply persist.
% FOUNDING_PROBLEM: Industrial total war made great-power conflict self-annihilating; after 1945 the problem was how to prevent unlimited war between states that could wage it.
% FOUNDING_PROBLEM_CORROBORATION: Nuclear-armed states attest the founding problem is live and the boundary is doing its job. No one outside the beneficiary set attests that it is being solved: TPNW states, humanitarian disarmament organizations, hibakusha testimony, and independent strategic analysts document that arms-control implementation has atrophied while modernization continues and that the disarmament commitment has no enforcement. Corroboration for the 'managed risk, not solved problem' reading comes from outside the benefiting parties; corroboration for the 'solved' reading comes only from them.
narrative_ontology:disappearance_verdict(total_war_reachability_boundary__contingent_reachability_reading, world_rearranges).
narrative_ontology:founding_problem_status(total_war_reachability_boundary__contingent_reachability_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(total_war_reachability_boundary__contingent_reachability_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(total_war_reachability_boundary__contingent_reachability_reading, 'none', 1).
narrative_ontology:epsilon_provenance(total_war_reachability_boundary__contingent_reachability_reading, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(total_war_reachability_boundary__contingent_reachability_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(total_war_reachability_boundary__contingent_reachability_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(total_war_reachability_boundary__contingent_reachability_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Scores are descriptive, not tuned to the claim. Extractiveness 0.58: the arrangement delivers a real public good (no great-power total war since 1945), so part of its cost is coordination cost; the extractive part is the transfer of existential risk to populations, the concentration of strategic resources in armed states and industry, and the denial of autonomy to non-nuclear states. Suppression 0.72: exits are blocked structurally rather than by preference alone â no alternative security architecture has been demonstrated at scale, defection is sanctioned, and the disarmament treaty binds no armed state. Theater ratio 0.58: a large share of maintenance activity is signaling, doctrinal reproduction, and modernization justified by threat claims rather than by demonstrated function; under this reading that ratio is the diagnostic of the atrophied capability, and the post-Cold-War dip (0.38 at t=48) followed by re-rise tracks the arms-control interlude and its collapse. Accessibility collapse 0.50: alternatives are only partly collapsed â once the structure is understood, a different architecture is conceivable but expensive, and technological change could reopen options the contraction reading treats as closed. Resistance 0.45: humanitarian disarmament, TPNW states, hibakusha testimony, and some military professionals push back, but the resistance is institutionally weak. Measurement series share one time grid (0, 16, 32, 48, 64, 80) so no metric is sampled on a different grid than another.
 *
 * PERSPECTIVAL GAP:
 *   From the agenda setter's seat the boundary is responsible stewardship of a dangerous technology and modernization is maintenance of stability. From the payer seats the same arrangement is a risk imposed without consent, sustained by institutions with no incentive to end it. The contractor sees a legitimate mission; the excluded see a permanent apparatus that has outlived its stated transition. The engine computes per-seat classifications from these structural positions; the authored claim does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   The derivation runs from beneficiary/victim declarations plus exit options. Nuclear-armed states are declared beneficiaries and hold the agenda: derivation gives them a low d (subsidy), but they are also the targets of one another's warheads, so an explicit override (institutional -> 0.35) records that they are not pure beneficiaries. The defense industrial base is a beneficiary with mobile exit (low d). Exposed populations are declared victims with trapped exit: derivation gives them d near 1.0 (full target). Non-nuclear states are declared victims with constrained exit: high d, slightly below the populations' because some shelter under extended deterrence. The disarmament coalition is excluded rather than paid: it bears the arrangement's costs with no seat at the table. No override is declared for moderate power because it is shared by non-nuclear states (correctly high d) and the disarmament coalition; an override would corrupt the first to fix the second.
 *
 * MANDATROPHY ANALYSIS:
 *   The boundary's founding mandate was to prevent great-power total war. Under this reading the mandate is contested rather than simply live or dead: the restraint function still operates (no total war), while the arms-control implementation meant to make it transitional has atrophied (ABM withdrawal, INF collapse, New START expiry, CTBT never in force) and modernization continues. That is why founding_problem_status is contested while disappearance_verdict is world_rearranges: the arrangement does something real, but its self-justification and its actual work have come apart. The classification prevents two misreadings: pure coordination (rope) would ignore the risk transfer and the enforcement; pure extraction (snare) would ignore the genuine restraint delivered. The receipt surface records the capture side: gain_flow names the armed states (they capture the strategic gains; contractors capture a subsidiary revenue stream), and fixing_cost is prohibitive.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    piton_or_captured_rents,
    'Is the standing boundary best read as an inertial, theatrical arrangement that no party profits enough to maintain (piton), or as an actively resourced arrangement whose rents are captured by armed states and industry (tangled rope)?',
    'Compare modernization and posture budgets, doctrinal innovation, and political capital invested in the boundary against the theater ratio of its signaling activity; test whether any party''s material interest predicts maintenance better than inertia does.',
    'If piton, the extraction is diffuse and the mandate is atrophied, and technological reversal would meet little deliberate resistance. If tangled rope, reversal would be actively contested by well-resourced beneficiaries.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(piton_or_captured_rents, conceptual, 'Whether the boundary is maintained by capture or by inertia.').

omega_variable(
    technology_reversal_threshold,
    'What combination of technological change (counterforce accuracy, missile defense, sensing, autonomy, cyber) would actually reverse the contraction of reachability rather than merely stress it?',
    'Technical assessment of second-strike survivability under counterforce-plus-defense scenarios; crisis wargaming; declassified posture reviews and independent arsenal estimates.',
    'If the threshold is low, the contraction is fragile and this reading''s contingency claim is confirmed; if high, the contraction is robust and the reading''s atrophied-capability claim is weakened.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(technology_reversal_threshold, empirical, 'The technological threshold at which non-reachability fails.').

omega_variable(
    kernel_reading_individuation,
    'This constraint is one reading (contingent_reachability_reading) of kernel total_war_reachability_boundary. Which structural element actually differentiates it from contraction_reading and dropping_reading?',
    'Compare the readings'' epsilon values and claimed types over the same standing arrangement: the disagreement is about permanence (contraction), about the mechanism of restraint (dropping), or about the maintenance state (contingent reachability).',
    'If the readings differ only in emphasis, they are perspectives on one constraint; if their epsilon values differ structurally, they are distinct constraints linked as a family by network edges.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_individuation, conceptual, 'Committer-axis omega: what differentiates this reading from its siblings.').

omega_variable(
    declared_sunset_versus_permanent_maintenance,
    'Is the NPT Article VI disarmament commitment a genuine sunset clause for the boundary, or a legitimating narrative that helps perpetuate it?',
    'Track whether disarmament obligations produce posture changes when enforcement conditions allow, or whether they are satisfied by interpretive restatement and review-cycle language.',
    'If genuine, the boundary is scaffold-like and transitional and current maintenance is a failure to honor a sunset; if narrative, the transition story is itself part of the extraction and the arrangement is steady-state.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(declared_sunset_versus_permanent_maintenance, conceptual, 'Whether the declared transition is operative or legitimating.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(total_war_reachability_boundary__contingent_reachability_reading, 0, 80).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(tota_tr_t0, total_war_reachability_boundary__contingent_reachability_reading, theater_ratio, 0, 0.15).
narrative_ontology:measurement(tota_tr_t16, total_war_reachability_boundary__contingent_reachability_reading, theater_ratio, 16, 0.3).
narrative_ontology:measurement(tota_tr_t32, total_war_reachability_boundary__contingent_reachability_reading, theater_ratio, 32, 0.42).
narrative_ontology:measurement(tota_tr_t48, total_war_reachability_boundary__contingent_reachability_reading, theater_ratio, 48, 0.38).
narrative_ontology:measurement(tota_tr_t64, total_war_reachability_boundary__contingent_reachability_reading, theater_ratio, 64, 0.5).
narrative_ontology:measurement(tota_tr_t80, total_war_reachability_boundary__contingent_reachability_reading, theater_ratio, 80, 0.58).

% Extraction over time
narrative_ontology:measurement(tota_be_t0, total_war_reachability_boundary__contingent_reachability_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(tota_be_t16, total_war_reachability_boundary__contingent_reachability_reading, base_extractiveness, 16, 0.48).
narrative_ontology:measurement(tota_be_t32, total_war_reachability_boundary__contingent_reachability_reading, base_extractiveness, 32, 0.55).
narrative_ontology:measurement(tota_be_t48, total_war_reachability_boundary__contingent_reachability_reading, base_extractiveness, 48, 0.45).
narrative_ontology:measurement(tota_be_t64, total_war_reachability_boundary__contingent_reachability_reading, base_extractiveness, 64, 0.52).
narrative_ontology:measurement(tota_be_t80, total_war_reachability_boundary__contingent_reachability_reading, base_extractiveness, 80, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(tota_su_t0, total_war_reachability_boundary__contingent_reachability_reading, suppression_requirement, 0, 0.4).
narrative_ontology:measurement(tota_su_t16, total_war_reachability_boundary__contingent_reachability_reading, suppression_requirement, 16, 0.62).
narrative_ontology:measurement(tota_su_t32, total_war_reachability_boundary__contingent_reachability_reading, suppression_requirement, 32, 0.7).
narrative_ontology:measurement(tota_su_t48, total_war_reachability_boundary__contingent_reachability_reading, suppression_requirement, 48, 0.55).
narrative_ontology:measurement(tota_su_t64, total_war_reachability_boundary__contingent_reachability_reading, suppression_requirement, 64, 0.65).
narrative_ontology:measurement(tota_su_t80, total_war_reachability_boundary__contingent_reachability_reading, suppression_requirement, 80, 0.72).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(total_war_reachability_boundary__contingent_reachability_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(total_war_reachability_boundary__contingent_reachability_reading, total_war_reachability_boundary__contraction_reading).
narrative_ontology:affects_constraint(total_war_reachability_boundary__contingent_reachability_reading, total_war_reachability_boundary__dropping_reading).

% DUAL FORMULATION NOTE:
% The three files are one constraint family: each is a reading of the same kernel with a different epsilon. contraction_reading treats reachability as structurally eliminated; dropping_reading treats it as a coordination equilibrium; this reading treats it as a technology-contingent, actively maintained arrangement with an atrophied maintenance layer. The upstream (contraction) claim is commonly cited as evidence for the others' framing.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(total_war_reachability_boundary__contingent_reachability_reading, institutional, 0.35).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
