% ============================================================================
% CONSTRAINT STORY: nuclear_impossibility_kernel__structural_contraction_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_nuclear_impossibility_kernel__structural_contraction_reading, []).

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
    narrative_ontology:measurement_basis/2,
    narrative_ontology:coordination_type/2,
    constraint_indexing:constraint_classification/3,
    narrative_ontology:constraint_stakeholder/7,
    narrative_ontology:stakeholder_secondary_role/3,
    narrative_ontology:disappearance_verdict/2,
    narrative_ontology:founding_problem_status/2,
    narrative_ontology:stakeholder_gain_flow/2,
    narrative_ontology:fixing_cost_class/2,
    domain_priors:emerges_naturally/1,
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
 *   constraint_id: nuclear_impossibility_kernel__structural_contraction_reading
 *   human_readable: Nuclear Impossibility of Victory (Structural Contraction Reading)
 *   domain: strategic studies / international relations / nuclear deterrence theory
 *
 * SUMMARY:
 *   The structural contraction reading holds that thermonuclear weapons did
 *   not merely raise the price of war but removed it from the reachable set:
 *   once each side can destroy the other's society regardless of who strikes
 *   first, no sequence of military moves terminates in a victory that can be
 *   cashed out. The constraint is topological rather than budgetary. What
 *   persists under the umbrella (proxy campaigns, sanctions, conventional
 *   intervention) is substitution: conflict displaced into theaters where the
 *   annihilation guarantee does not bind, not great-power war continued by
 *   other means. The reading treats the exclusion as a structural feature of
 *   the physical and strategic world and treats the institutions that
 *   administer it (arsenals, alliances, targeting plans) as downstream. The
 *   metrics authored here record what the arrangement built on that exclusion
 *   does: the exclusion itself extracts almost nothing, but the order
 *   administering it has grown steadily more extractive as arsenals
 *   modernized, arms control collapsed, and warfighting doctrine returned to
 *   counterforce targeting.
 *
 * KEY AGENTS:
 *   - nuclear_armed_states: agenda setter and chief beneficiary (institutional/generational) - write the doctrine, hold the arsenals, convert the exclusion into leverage
 *   - defense_industrial_base: concentrated beneficiary (powerful/biographical) - receives the modernization budgets the arsenal sustains
 *   - umbrella_allied_states: beneficiary and hostage (organized/generational) - protected by a pledge their own cities secure
 *   - civilian_target_populations: primary payer (powerless/trapped) - the hostage whose destruction is the mechanism
 *   - non_aligned_hedging_states: payer (moderate/constrained) - outside the guarantee, pressed by the order's enforcement
 *   - disarmament_humanitarian_coalition: excluded voice (organized/constrained) - argues disarmament follows from the impossibility rather than arsenal retention
 *   - strategic_studies_community: analytical observer (analytical) - models what the reachable set contains and disputes whether the exclusion is structural
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(nuclear_impossibility_kernel__structural_contraction_reading, 0.55).
domain_priors:suppression_score(nuclear_impossibility_kernel__structural_contraction_reading, 0.66).
domain_priors:theater_ratio(nuclear_impossibility_kernel__structural_contraction_reading, 0.38).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(nuclear_impossibility_kernel__structural_contraction_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(nuclear_impossibility_kernel__structural_contraction_reading, suppression_requirement, 0.66).
narrative_ontology:constraint_metric(nuclear_impossibility_kernel__structural_contraction_reading, theater_ratio, 0.38).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(nuclear_impossibility_kernel__structural_contraction_reading, accessibility_collapse, 0.85).
narrative_ontology:constraint_metric(nuclear_impossibility_kernel__structural_contraction_reading, resistance, 0.3).

% --- Constraint claim ---
narrative_ontology:constraint_claim(nuclear_impossibility_kernel__structural_contraction_reading, mountain).
narrative_ontology:human_readable(nuclear_impossibility_kernel__structural_contraction_reading, "Nuclear Impossibility of Victory (Structural Contraction Reading)").
narrative_ontology:topic_domain(nuclear_impossibility_kernel__structural_contraction_reading, "strategic studies / international relations / nuclear deterrence theory").

domain_priors:requires_active_enforcement(nuclear_impossibility_kernel__structural_contraction_reading).
domain_priors:emerges_naturally(nuclear_impossibility_kernel__structural_contraction_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(nuclear_impossibility_kernel__structural_contraction_reading, '1368bc9a-b052-4a83-a908-143c57303e98').
narrative_ontology:cs_kernel_codification('1368bc9a-b052-4a83-a908-143c57303e98', distributed).
narrative_ontology:cs_authority_grounding('1368bc9a-b052-4a83-a908-143c57303e98', expertise).
narrative_ontology:cs_interpretation_layer_present('1368bc9a-b052-4a83-a908-143c57303e98').
narrative_ontology:cs_reading_relation('1368bc9a-b052-4a83-a908-143c57303e98', nuclear_impossibility_kernel__rational_dropout_reading, forecloses).
narrative_ontology:cs_reading_relation('1368bc9a-b052-4a83-a908-143c57303e98', nuclear_impossibility_kernel__credibility_paradox_reading, influences).
narrative_ontology:cs_axiom('1368bc9a-b052-4a83-a908-143c57303e98', foundational, war_exits_the_reachable_set).
narrative_ontology:cs_axiom_status(war_exits_the_reachable_set, holdable).
narrative_ontology:cs_axiom_grounding('1368bc9a-b052-4a83-a908-143c57303e98', war_exits_the_reachable_set, empirically_contingent).
narrative_ontology:cs_axiom('1368bc9a-b052-4a83-a908-143c57303e98', secondary, proxy_conflict_is_substitution_not_continuation).
narrative_ontology:cs_axiom_status(proxy_conflict_is_substitution_not_continuation, holdable).
narrative_ontology:cs_axiom_grounding('1368bc9a-b052-4a83-a908-143c57303e98', proxy_conflict_is_substitution_not_continuation, empirically_contingent).
narrative_ontology:cs_reference_frame('1368bc9a-b052-4a83-a908-143c57303e98', absolute_vulnerability_frame).
narrative_ontology:cs_drift_state('1368bc9a-b052-4a83-a908-143c57303e98', contemporary_counterforce_revival, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('1368bc9a-b052-4a83-a908-143c57303e98', '').
narrative_ontology:cs_kernel_id(nuclear_impossibility_kernel__structural_contraction_reading, nuclear_impossibility_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(nuclear_impossibility_kernel__structural_contraction_reading, nuclear_armed_states).
narrative_ontology:constraint_beneficiary(nuclear_impossibility_kernel__structural_contraction_reading, defense_industrial_base).
narrative_ontology:constraint_beneficiary(nuclear_impossibility_kernel__structural_contraction_reading, umbrella_allied_states).
narrative_ontology:constraint_victim(nuclear_impossibility_kernel__structural_contraction_reading, civilian_target_populations).
narrative_ontology:constraint_victim(nuclear_impossibility_kernel__structural_contraction_reading, non_aligned_hedging_states).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(nuclear_impossibility_kernel__structural_contraction_reading, umbrella_allied_states).
narrative_ontology:constraint_vindicates(nuclear_impossibility_kernel__structural_contraction_reading, nuclear_revolution_thesis).
narrative_ontology:constraint_vindicates(nuclear_impossibility_kernel__structural_contraction_reading, mutual_vulnerability_principle).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Write the doctrine, set the alert levels, and decide what the arsenal is for. They hold the only seats where targeting plans and employment rules are made, and they convert the fact that major war cannot be won into diplomatic leverage, alliance leadership, and status. Their own cities are hostages too, but they control the terms on which everyone else's risk is distributed, and they can shift posture without leaving the arrangement.
narrative_ontology:constraint_stakeholder(nuclear_impossibility_kernel__structural_contraction_reading, nuclear_armed_states, agenda_setter,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(nuclear_impossibility_kernel__structural_contraction_reading, nuclear_armed_states, beneficiary).

% Designs, builds, and maintains the warheads, delivery systems, and command infrastructure. It receives the modernization budgets that flow from keeping the arsenal credible, and its employment and profits are tied to the program continuing rather than to any change in the underlying impossibility. Its people can move to other work; the organization's interest is that the program does not end.
narrative_ontology:constraint_stakeholder(nuclear_impossibility_kernel__structural_contraction_reading, defense_industrial_base, beneficiary,
    powerful, biographical, mobile, national).

% Accept protection extended from another state's arsenal. They gain a security guarantee they could not build themselves, and they pay by hosting forces and bases, by appearing in someone else's plans as the pledge, and by having little say over the doctrine that would decide their fate. Leaving means building their own arsenal or accepting a much weaker position, and either path is costly.
narrative_ontology:constraint_stakeholder(nuclear_impossibility_kernel__structural_contraction_reading, umbrella_allied_states, beneficiary,
    organized, generational, constrained, regional).
narrative_ontology:stakeholder_secondary_role(nuclear_impossibility_kernel__structural_contraction_reading, umbrella_allied_states, payer).

% Live in the cities that appear on targeting lists. Their continued existence is the mechanism by which the threat works: what is promised is that these people would die. They have no seat where posture is decided, no way out of the designated space, and they carry the risk of accident, miscalculation, and unauthorized use in addition to the deliberate case.
narrative_ontology:constraint_stakeholder(nuclear_impossibility_kernel__structural_contraction_reading, civilian_target_populations, payer,
    powerless, biographical, trapped, global).

% Stay outside the recognized arsenal order. They are pressed by export controls, sanctions, and guarantees offered to their neighbors, and they face the choice of accepting second-class status, buying protection through alignment, or pursuing their own weapons at the price of isolation. The order's enforcement falls on them hardest.
narrative_ontology:constraint_stakeholder(nuclear_impossibility_kernel__structural_contraction_reading, non_aligned_hedging_states, payer,
    moderate, generational, constrained, regional).

% States and organizations that argue the impossibility is a reason to disarm rather than a reason to keep the arsenals: humanitarian-initiative governments, the Hibakusha, and advocacy groups. They have a forum in the United Nations and the treaty-prohibition process, but no seat where doctrine or targeting plans are written, and their proposals do not bind the states holding weapons.
narrative_ontology:constraint_stakeholder(nuclear_impossibility_kernel__structural_contraction_reading, disarmament_humanitarian_coalition, excluded,
    organized, generational, constrained, global).

% Models what the reachable set contains, disputes whether the exclusion is structural or a pricing effect, and supplies the vocabulary the other seats use to justify posture. It neither collects the budgets nor bears the risk, but its argument over whether victory is conceivable shapes what planners are allowed to assume.
narrative_ontology:constraint_stakeholder(nuclear_impossibility_kernel__structural_contraction_reading, strategic_studies_community, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(nuclear_impossibility_kernel__structural_contraction_reading, nuclear_armed_states).
narrative_ontology:fixing_cost_class(nuclear_impossibility_kernel__structural_contraction_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Removes general war among the strongest states as a live option by making its outcome catastrophic for both sides, so disputes settle into bargaining, sanctions, proxy campaigns, and crisis management rather than a contest whose winner would inherit a destroyed prize.
% TRANSFER_FUNCTION: Moves risk from the states holding arsenals onto the populations that would be destroyed, and moves public money from taxpayers into the weapons establishment; converts possession into diplomatic leverage, alliance leadership, and status within the international order.
% ABSENT_VOICES: The populations on targeting lists, future generations inheriting the fissile material and the risk, and non-nuclear states outside any guarantee have no seat where posture is set. The humanitarian disarmament coalition argues in UN forums, but not in the rooms where employment plans are written.
% DISAPPEARANCE_RATIONALE: If the impossibility vanished overnight - through effective defense or general disarmament - great-power war would return to the reachable set, and the alliance system, force posture, defense budgets, and diplomatic hierarchy built on the exclusion would reorganize quickly. That the world would rearrange is evidence an arrangement, not only a natural fact, is doing the governing.
% FOUNDING_PROBLEM: Prevent great-power war and the use of nuclear weapons after 1945, when industrial total war had already shown it could end in mutual destruction and the new weapons made that destruction instantaneous.
% FOUNDING_PROBLEM_CORROBORATION: Attested from outside the benefiting parties: humanitarian disarmament states, the Hibakusha, non-nuclear parties to the Non-Proliferation Treaty, and independent historians of the arms race all agree the prevention problem persists. They dispute whether the arrangement solves or perpetuates it, not whether it is live. The nuclear-armed states attest it too, while claiming the arrangement is the only available solution.
narrative_ontology:disappearance_verdict(nuclear_impossibility_kernel__structural_contraction_reading, world_rearranges).
narrative_ontology:founding_problem_status(nuclear_impossibility_kernel__structural_contraction_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(nuclear_impossibility_kernel__structural_contraction_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(nuclear_impossibility_kernel__structural_contraction_reading, 'none', 1).
narrative_ontology:epsilon_provenance(nuclear_impossibility_kernel__structural_contraction_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(nuclear_impossibility_kernel__structural_contraction_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(nuclear_impossibility_kernel__structural_contraction_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

% OQ-194: diagnostic probe, NOT a gate. Failure here means the authored
% mountain claim diverges from the story's computed metrics (claim != actual
% is the DR core) -- contested/extractive territory, not a regression. Bars
% (E=<0.25, S=<0.05, AC>=0.85, R=<0.15) are hardcoded; recalibration -> OQ-48.
test(mountain_threshold_validation) :-
    config:param(extractiveness_metric_name, ExtMetricName),
    narrative_ontology:constraint_metric(nuclear_impossibility_kernel__structural_contraction_reading, ExtMetricName, E),
    domain_priors:suppression_score(nuclear_impossibility_kernel__structural_contraction_reading, S),
    E =< 0.25,
    S =< 0.05.

test(nl_profile_validation) :-
    domain_priors:emerges_naturally(nuclear_impossibility_kernel__structural_contraction_reading),
    narrative_ontology:constraint_metric(nuclear_impossibility_kernel__structural_contraction_reading, accessibility_collapse, AC),
    narrative_ontology:constraint_metric(nuclear_impossibility_kernel__structural_contraction_reading, resistance, R),
    AC >= 0.85,
    R =< 0.15.

:- end_tests(nuclear_impossibility_kernel__structural_contraction_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.55: the exclusion is nearly costless as a physical fact, but the order that administers it has decoupled from it, so a growing share of the arrangement serves institutional interest rather than war prevention. Suppression is 0.66 because the order is actively enforced - export controls, classification, alliance discipline, sanctions on hedging states, and maintenance of the taboo. Theater ratio is 0.38 because doctrinal activity increasingly performs warfighting functions (limited-option targeting, low-yield systems, missile defense, escalation dominance) whose operational premise the exclusion contradicts. Accessibility collapse is 0.85: in the total-war frame alternatives to mutual destruction collapse almost completely. Resistance is 0.30: relatively few actors resist the exclusion itself, though many resist the order built on it. All three tracked metrics share one time grid (1945, 1962, 1972, 1991, 2010, 2025) so every metric is authored at every examined point; the 1991 dip records the post-Cold War contraction of the arsenal order and the subsequent rise records modernization and arms-control collapse. The active-enforcement flag is true because the administered order, not the physical impossibility, requires enforcement - the physical core would hold with no one defending it.
 *
 * PERSPECTIVAL GAP:
 *   From the nuclear-armed state's seat the arrangement is coordination it maintains at its own cost and risk. From the hostage population's seat the same arrangement is a permanent threat it never consented to and cannot leave. From the allied state's seat it is protection and a pledge it does not control at once. From the hedging state's seat it is an enforcement regime. The engine derives these differences from power and exit rather than from the authored claim.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are declared for nuclear-armed states, the defense industrial base, and umbrella allies: each collects something (leverage, budgets, protection) without bearing proportional risk. Victims are declared for civilian target populations and non-aligned hedging states: each bears costs it cannot exit. The hostage populations are trapped, which sits them near the full-target end. The allied states are constrained rather than trapped and carry a payer secondary role, so their derived position falls nearer the symmetric middle. The defense industrial base is mobile and collects, so it sits near the beneficiary end. No overrides are authored: the derivation from beneficiary/victim declarations plus exit options already distinguishes these seats.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem - preventing nuclear use - is live, so this is not a mandatrophy case in the strict sense and no resolved-mandate flag is claimed. But the warfighting apparatus surrounding the exclusion has drifted from the stated function: targeting plans for limited options and counterforce campaigns presuppose that advantage is attainable, which is exactly what the exclusion denies. The rising theater ratio records that drift. Whether the order is a solution or a self-perpetuating institution is contested, which is why the founding-problem status is authored live while the naturalness of the claim remains an open omega.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement between this reading and its siblings located: in set membership (this reading), in the cost calculus (rational dropout), or in the credibility of the use-threat (credibility paradox)?',
    'Compare the readings'' observable predictions: if war is out of the set, behavior should show substitution (proxy campaigns, sanctions, conventional war) rather than bargaining over limited nuclear options; if costs dominate, war plans should visibly price the cost; if credibility dominates, states should build commitment devices and delegation mechanisms.',
    'If the disagreement resolves toward the pricing or credibility readings, the contraction claim is too strong and the constraint is a commitment problem rather than a structural exclusion.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'This story is one reading (structural_contraction_reading) of the nuclear_impossibility_kernel; the siblings are rational_dropout_reading and credibility_paradox_reading.').

omega_variable(
    m_set_representability,
    'Can the contraction of the war-outcome set be represented by a site-expansion cell at all, or does it require removing the war site outright?',
    'Formal check on the representation: attempt to encode ''this site is unreachable'' as a cell expansion; if every expansion only makes the site more costly rather than absent, the reading needs a representation change rather than a parameter change.',
    'If no site-expansion cell can represent it, the contraction reading is a different model rather than a variant of the same one, and comparison with its siblings is a comparison of frameworks, not of parameter values.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(m_set_representability, conceptual, 'Whether M-set contraction is representable in the existing model vocabulary.').

omega_variable(
    proxy_substitution_claim,
    'Are proxy wars substitution for great-power war (this reading''s claim) or its continuation by other means?',
    'Compare sponsor aims, escalation dynamics, and casualties in proxy theaters against pre-nuclear great-power wars; test whether proxies are used because direct war is unavailable (substitution) or because proxy war has independent strategic value (continuation).',
    'If continuation, the contraction does not remove war from the set but relocates it, which raises the measured extractiveness of the arrangement and weakens the naturalness of the mountain claim.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(proxy_substitution_claim, empirical, 'Whether the conflict that persists under the umbrella is displaced or merely disguised.').

omega_variable(
    physical_impossibility_vs_institutional_naturalization,
    'Is the impossibility a physical fact of nature, or a constructed frame that benefits the states and establishments maintaining the arsenals?',
    'Separate the physical core (a general exchange destroys both belligerents) from the strategic claim (no rational path to victory): test the latter against war-planning documents and counterforce doctrines that assert usable advantage is attainable.',
    'If the strategic claim is constructed, the constraint is not a natural limit but an administered arrangement with beneficiaries, and its naturalization is a cover rather than a description.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(physical_impossibility_vs_institutional_naturalization, conceptual, 'Natural law versus institutional frame for the impossibility claim.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(nuclear_impossibility_kernel__structural_contraction_reading, 1945, 2025).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(nucl_tr_t1945, nuclear_impossibility_kernel__structural_contraction_reading, theater_ratio, 1945, 0.05).
narrative_ontology:measurement_basis(nucl_tr_t1945, observed).
narrative_ontology:measurement(nucl_tr_t1962, nuclear_impossibility_kernel__structural_contraction_reading, theater_ratio, 1962, 0.16).
narrative_ontology:measurement_basis(nucl_tr_t1962, observed).
narrative_ontology:measurement(nucl_tr_t1972, nuclear_impossibility_kernel__structural_contraction_reading, theater_ratio, 1972, 0.22).
narrative_ontology:measurement_basis(nucl_tr_t1972, observed).
narrative_ontology:measurement(nucl_tr_t1991, nuclear_impossibility_kernel__structural_contraction_reading, theater_ratio, 1991, 0.26).
narrative_ontology:measurement_basis(nucl_tr_t1991, observed).
narrative_ontology:measurement(nucl_tr_t2010, nuclear_impossibility_kernel__structural_contraction_reading, theater_ratio, 2010, 0.32).
narrative_ontology:measurement_basis(nucl_tr_t2010, observed).
narrative_ontology:measurement(nucl_tr_t2025, nuclear_impossibility_kernel__structural_contraction_reading, theater_ratio, 2025, 0.38).
narrative_ontology:measurement_basis(nucl_tr_t2025, observed).

% Extraction over time
narrative_ontology:measurement(nucl_be_t1945, nuclear_impossibility_kernel__structural_contraction_reading, base_extractiveness, 1945, 0.08).
narrative_ontology:measurement_basis(nucl_be_t1945, observed).
narrative_ontology:measurement(nucl_be_t1962, nuclear_impossibility_kernel__structural_contraction_reading, base_extractiveness, 1962, 0.28).
narrative_ontology:measurement_basis(nucl_be_t1962, observed).
narrative_ontology:measurement(nucl_be_t1972, nuclear_impossibility_kernel__structural_contraction_reading, base_extractiveness, 1972, 0.4).
narrative_ontology:measurement_basis(nucl_be_t1972, observed).
narrative_ontology:measurement(nucl_be_t1991, nuclear_impossibility_kernel__structural_contraction_reading, base_extractiveness, 1991, 0.32).
narrative_ontology:measurement_basis(nucl_be_t1991, observed).
narrative_ontology:measurement(nucl_be_t2010, nuclear_impossibility_kernel__structural_contraction_reading, base_extractiveness, 2010, 0.44).
narrative_ontology:measurement_basis(nucl_be_t2010, observed).
narrative_ontology:measurement(nucl_be_t2025, nuclear_impossibility_kernel__structural_contraction_reading, base_extractiveness, 2025, 0.55).
narrative_ontology:measurement_basis(nucl_be_t2025, observed).

% Suppression requirement over time
narrative_ontology:measurement(nucl_su_t1945, nuclear_impossibility_kernel__structural_contraction_reading, suppression_requirement, 1945, 0.15).
narrative_ontology:measurement_basis(nucl_su_t1945, observed).
narrative_ontology:measurement(nucl_su_t1962, nuclear_impossibility_kernel__structural_contraction_reading, suppression_requirement, 1962, 0.45).
narrative_ontology:measurement_basis(nucl_su_t1962, observed).
narrative_ontology:measurement(nucl_su_t1972, nuclear_impossibility_kernel__structural_contraction_reading, suppression_requirement, 1972, 0.52).
narrative_ontology:measurement_basis(nucl_su_t1972, observed).
narrative_ontology:measurement(nucl_su_t1991, nuclear_impossibility_kernel__structural_contraction_reading, suppression_requirement, 1991, 0.4).
narrative_ontology:measurement_basis(nucl_su_t1991, observed).
narrative_ontology:measurement(nucl_su_t2010, nuclear_impossibility_kernel__structural_contraction_reading, suppression_requirement, 2010, 0.54).
narrative_ontology:measurement_basis(nucl_su_t2010, observed).
narrative_ontology:measurement(nucl_su_t2025, nuclear_impossibility_kernel__structural_contraction_reading, suppression_requirement, 2025, 0.66).
narrative_ontology:measurement_basis(nucl_su_t2025, observed).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(nuclear_impossibility_kernel__structural_contraction_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(nuclear_impossibility_kernel__structural_contraction_reading, rational_dropout_reading).
narrative_ontology:affects_constraint(nuclear_impossibility_kernel__structural_contraction_reading, credibility_paradox_reading).

% DUAL FORMULATION NOTE:
% The nuclear impossibility kernel decomposes into three readings sharing a referent but locating the constraint in different structures: set membership (structural contraction), cost (rational dropout), and threat credibility (credibility paradox). They are separate constraints because their epsilon values differ - the exclusion itself costs little, while the pricing and commitment readings describe substantially extractive bargaining structures.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
