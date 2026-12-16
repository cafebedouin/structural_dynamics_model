% ============================================================================
% CONSTRAINT STORY: total_war_possibility_space__space_contraction_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_total_war_possibility_space__space_contraction_reading, []).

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
 *   constraint_id: total_war_possibility_space__space_contraction_reading
 *   human_readable: Nuclear Space-Contraction of Total War Possibility
 *   domain: international_relations/strategic_studies
 *
 * SUMMARY:
 *   The international system after 1945 is governed by a constraint whose
 *   content, on this reading, is that thermonuclear weapons removed general
 *   war between great powers from the strategically thinkable rather than
 *   merely from the preferable. It is not that total war became a bad option
 *   statesmen weigh; it ceased to be an option that can be chosen coherently,
 *   because no sequence of battlefield decisions produces a political outcome
 *   that survives the exchange. The arrangement's operating surface is the
 *   institutional apparatus grown around this contraction: arsenals and
 *   posture, alliance guarantees, nonproliferation enforcement, and planning
 *   institutions whose original object dissolved. This story treats the
 *   arrangement as descriptively tangled: it performs a genuine coordination
 *   function (great-power total war has not recurred) while distributing the
 *   residual possibility of war and the costs of the order unevenly toward
 *   non-nuclear states and peripheral populations. The claim is authored
 *   independently of the metrics; the measurement series traces extraction,
 *   theater, and enforcement capacity across the nuclear age.
 *
 * KEY AGENTS:
 *   - nuclear_armed_states: possessors and administrators (institutional / arbitrage) - collect the security and coercive latitude of the contraction
 *   - non_nuclear_states: outside the protection the contraction provides (moderate / constrained) - bear residual war risk
 *   - peripheral_populations: primary targets of the residual violence (powerless / trapped) - absorb sub-nuclear war
 *   - general_staffs_and_war_planners: hollowed administrators (organized / identity_locked) - the reading's atrophy test case
 *   - defense_industrial_maintainers: beneficiaries (organized / mobile) - convert impossibility into procurement
 *   - strategic_studies_academy: interpretive beneficiaries (organized / constrained) - relocate as the object dissolves
 *   - anti_nuclear_movements: excluded objectors (powerless / constrained) - contest the naturalness of the order
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(total_war_possibility_space__space_contraction_reading, 0.6).
domain_priors:suppression_score(total_war_possibility_space__space_contraction_reading, 0.65).
domain_priors:theater_ratio(total_war_possibility_space__space_contraction_reading, 0.52).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(total_war_possibility_space__space_contraction_reading, extractiveness, 0.6).
narrative_ontology:constraint_metric(total_war_possibility_space__space_contraction_reading, suppression_requirement, 0.65).
narrative_ontology:constraint_metric(total_war_possibility_space__space_contraction_reading, theater_ratio, 0.52).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(total_war_possibility_space__space_contraction_reading, accessibility_collapse, 0.7).
narrative_ontology:constraint_metric(total_war_possibility_space__space_contraction_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(total_war_possibility_space__space_contraction_reading, tangled_rope).
narrative_ontology:human_readable(total_war_possibility_space__space_contraction_reading, "Nuclear Space-Contraction of Total War Possibility").
narrative_ontology:topic_domain(total_war_possibility_space__space_contraction_reading, "international_relations/strategic_studies").

domain_priors:requires_active_enforcement(total_war_possibility_space__space_contraction_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(total_war_possibility_space__space_contraction_reading, 'c8a8b9f4-f991-4959-bdf0-121de8e8cf25').
narrative_ontology:cs_kernel_codification('c8a8b9f4-f991-4959-bdf0-121de8e8cf25', distributed).
narrative_ontology:cs_authority_grounding('c8a8b9f4-f991-4959-bdf0-121de8e8cf25', self_enforcing).
narrative_ontology:cs_reading_relation('c8a8b9f4-f991-4959-bdf0-121de8e8cf25', total_war_possibility_space__deterrence_equilibrium_reading, coexists_with).
narrative_ontology:cs_reading_relation('c8a8b9f4-f991-4959-bdf0-121de8e8cf25', total_war_possibility_space__nuclear_taboo_reading, influences).
narrative_ontology:cs_axiom('c8a8b9f4-f991-4959-bdf0-121de8e8cf25', foundational, categorical_impossibility_not_high_cost).
narrative_ontology:cs_axiom_status(categorical_impossibility_not_high_cost, holdable).
narrative_ontology:cs_axiom_grounding('c8a8b9f4-f991-4959-bdf0-121de8e8cf25', categorical_impossibility_not_high_cost, empirically_contingent).
narrative_ontology:cs_axiom('c8a8b9f4-f991-4959-bdf0-121de8e8cf25', secondary, planning_space_exit_atrophies_apparatus).
narrative_ontology:cs_axiom_status(planning_space_exit_atrophies_apparatus, holdable).
narrative_ontology:cs_axiom_grounding('c8a8b9f4-f991-4959-bdf0-121de8e8cf25', planning_space_exit_atrophies_apparatus, empirically_contingent).
narrative_ontology:cs_reference_frame('c8a8b9f4-f991-4959-bdf0-121de8e8cf25', categorical_impossibility_of_general_war).
narrative_ontology:cs_drift_state('c8a8b9f4-f991-4959-bdf0-121de8e8cf25', contemporary_renewed_great_power_competition, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('c8a8b9f4-f991-4959-bdf0-121de8e8cf25', '').
narrative_ontology:cs_kernel_id(total_war_possibility_space__space_contraction_reading, total_war_possibility_space).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(total_war_possibility_space__space_contraction_reading, nuclear_armed_states).
narrative_ontology:constraint_beneficiary(total_war_possibility_space__space_contraction_reading, defense_industrial_maintainers).
narrative_ontology:constraint_victim(total_war_possibility_space__space_contraction_reading, non_nuclear_states).
narrative_ontology:constraint_victim(total_war_possibility_space__space_contraction_reading, peripheral_populations).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(total_war_possibility_space__space_contraction_reading, strategic_studies_academy).
narrative_ontology:constraint_victim(total_war_possibility_space__space_contraction_reading, general_staffs_and_war_planners).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hold, modernize, and posture the arsenals that make general war self-defeating, and set the alliance terms under which others operate. The contraction protects their homelands most completely and leaves them room to press conventional and proxy advantages below the nuclear threshold. They administer the nonproliferation regime that keeps the circle of possession small, and their establishments justify budgets by the impossibility they announce.
narrative_ontology:constraint_stakeholder(total_war_possibility_space__space_contraction_reading, nuclear_armed_states, agenda_setter,
    institutional, generational, arbitrage, global).

% Live outside the protection the contraction provides: wars among and against them remain possible and have repeatedly occurred. They buy guarantees, accept alignment, or stay exposed, and they absorb the costs of sanctions regimes and of being the venue for great-power competition. Their exit is protection-seeking or risky proliferation, as Iraq, Libya, Iran, and North Korea show at different points on the range.
narrative_ontology:constraint_stakeholder(total_war_possibility_space__space_contraction_reading, non_nuclear_states, payer,
    moderate, biographical, constrained, national).

% Absorb the limited wars, proxy conflicts, and coercive operations that the contraction channels below the nuclear threshold. For them the unthinkable war was never the immediate danger; the small war is. They have no exit from the ground they live on and no voice in the posture decisions that shape it.
narrative_ontology:constraint_stakeholder(total_war_possibility_space__space_contraction_reading, peripheral_populations, payer,
    powerless, immediate, trapped, local).

% Administer the planning apparatus the reading says atrophied: mobilization schemes, war games, doctrine. They produced vast nuclear employment plans that could not be executed as written, and later returned to great-power war-gaming. Their professional identity is bound to planning for war, and the contraction emptied the plans' object while the institution persisted.
narrative_ontology:constraint_stakeholder(total_war_possibility_space__space_contraction_reading, general_staffs_and_war_planners, agenda_setter,
    organized, biographical, identity_locked, national).
narrative_ontology:stakeholder_secondary_role(total_war_possibility_space__space_contraction_reading, general_staffs_and_war_planners, payer).

% Maintain and modernize the arsenals and delivery systems. Every reassertion of the impossibility doubles as a procurement justification, and modernization funding has not followed any atrophy of total-war planning. They can move across programs and states, and they collect the monetary side of the order.
narrative_ontology:constraint_stakeholder(total_war_possibility_space__space_contraction_reading, defense_industrial_maintainers, beneficiary,
    organized, generational, mobile, national).

% Produces the authoritative interpretations of what is thinkable. Careers were built first on nuclear strategy, then on sub-nuclear and counterinsurgency domains as the expected shift occurred. It collects prestige and funding from interpreting the order, and it is constrained by the funding and institutional structures that reward continued doctrinal production.
narrative_ontology:constraint_stakeholder(total_war_possibility_space__space_contraction_reading, strategic_studies_academy, beneficiary,
    organized, biographical, constrained, national).

% Would contest the claim that the impossibility is a natural fact rather than a maintained order, and would demand universal protection rather than protection for possessors. They are admitted as protest, not as participants in posture decisions, and their objections to the residual wars have no channel into the councils that set them.
narrative_ontology:constraint_stakeholder(total_war_possibility_space__space_contraction_reading, anti_nuclear_movements, excluded,
    powerless, generational, constrained, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(total_war_possibility_space__space_contraction_reading, nuclear_armed_states).
narrative_ontology:fixing_cost_class(total_war_possibility_space__space_contraction_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Aligns states' expectations onto the fact that general war among possessors has no battlefield outcome capable of settling a dispute: escalation is self-defeating regardless of conduct. This lets disputes be conducted through bargaining, alliance management, and sub-nuclear channels without the periodic resort to general war that the first half of the century exhibited.
% TRANSFER_FUNCTION: Moves security toward nuclear-armed states and their establishments; moves residual coercion, war risk, and the costs of the order toward non-nuclear states and peripheral populations; moves professional function away from mobilization planning toward nuclear posture management and sub-nuclear operations.
% ABSENT_VOICES: Anti-nuclear movements and the populations of non-nuclear states would object that the impossibility is announced as universal while its protection is not, and that the order converts the impossibility into a license for smaller wars. They have no seat where posture is set; they appear as protest or as subjects of enforcement.
% DISAPPEARANCE_RATIONALE: If the contraction vanished overnight, the planning apparatus would be rebuilt, alliances would re-price their guarantees, the nonproliferation regime would lose its rationale, and the sub-nuclear wars it currently channels would face different escalation expectations. The institutional arrangements that atrophied are precisely the ones that would have to be reconstituted.
% FOUNDING_PROBLEM: Industrial total war in the first half of the twentieth century exhausted entire societies and killed tens of millions twice; with thermonuclear weapons a third occurrence could end the enterprise. The arrangement was built to prevent the repetition now that the destructive capacity had become qualitatively different.
% FOUNDING_PROBLEM_CORROBORATION: Nuclear-armed states and their establishments attest the problem is live and contained by the arrangement. Anti-nuclear movements and non-nuclear states attest it was displaced rather than solved, and that the arrangement now produces the smaller wars it claims to prevent. No source outside the benefiting parties attests that the problem is dead: the absence of great-power war is claimed by the establishments as their doing, while rival explanations (interdependence, norms, shifts in war's profitability) attribute it to other causes, and the space-contraction reading's own inference is testimony from inside the interpretation.
narrative_ontology:disappearance_verdict(total_war_possibility_space__space_contraction_reading, world_rearranges).
narrative_ontology:founding_problem_status(total_war_possibility_space__space_contraction_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(total_war_possibility_space__space_contraction_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(total_war_possibility_space__space_contraction_reading, 'none', 1).
narrative_ontology:epsilon_provenance(total_war_possibility_space__space_contraction_reading, 0.6, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(total_war_possibility_space__space_contraction_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(total_war_possibility_space__space_contraction_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(total_war_possibility_space__space_contraction_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored from the arrangement's operation, not from the material impossibility: at the interval end it is 0.60, above the midpoint because security returns concentrate on possessors while residual war risk concentrates elsewhere. The series is non-monotonic: rising through the early Cold War to a 1983 peak (0.65) as arsenals, alliance structures, and nonproliferation enforcement matured; falling after 1991 (0.52) as the rivalry justifying the machinery subsided; rising to 2025 (0.60) with renewed great-power competition and modernization. Theater rises from 0.22 at 1945, when planning was tied to a war that had just been executed, to a 1983 peak (0.55) as nuclear employment plans multiplied plans that could not be executed as written, then settles at 0.52 as strategic studies relocated to sub-nuclear domains and great-power planning revived. Suppression requirement tracks enforcement capacity rather than a static picture: NPT entry into force, safeguards, sanctions, and alliance command (0.28 to 0.64 by 1983), a post-Cold War dip (0.56), renewal (0.65 at 2025). All three series share one time grid, so no metric is backfilled from its end state. The metrics do not encode the reading's categorical claim; they measure the arrangement that administers it.
 *
 * PERSPECTIVAL GAP:
 *   Seats compute differently because the same contraction faces different agents oppositely. From the nuclear-armed states' seat the arrangement is a coordinating success they administer, and the impossibility grounds both their security and their freedom below the threshold. From non-nuclear states and peripheral populations the same structure is a protection deficit and a channel for violence, with exit options ranging from alignment to risky proliferation to none at all. The planning seat is the reading's own test case: its function was emptied while the institution persisted, so it should read as a hollowed administrator bearing cost rather than as a beneficiary. The academy relocated rather than disappeared, which is why it reads as a beneficiary of the order's interpretive authority.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiary declarations: nuclear_armed_states and defense_industrial_maintainers collect security, coercive latitude, and procurement from the arrangement and derive toward the beneficiary end. Victim declarations: non_nuclear_states and peripheral_populations bear the residual war risk and coercion the contraction pushes outward and derive toward the target end. The general staffs sit between: they administer the apparatus but their object has dissolved, so their situation is nearer symmetric than their formal power suggests. Exit options modulate the derivation: trapped peripheral populations sit nearest the full-target end; mobile defense maintainers sit nearest the beneficiary end.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification that matters is between a genuine coordination function and an extraction story riding on it, and the reading can be misused in both directions. Treating the impossibility as a pure mountain would erase the administered monopoly that distributes its protection, making the non-nuclear states' position look like a natural fact rather than an arrangement. Treating it as a pure snare would erase the real coordination: great-power total war has not recurred, and states do orient to a shared material fact. Tangled rope holds both, because one structure produces them. The R5 interview carries the mandatrophy question: the founding problem (prevent a third, now unsurvivable, great-power war) has contested status. If dead, the apparatus persists as administration of a solved problem and its extraction is rent; if live, the extraction is the price of a service. Contested is authored because the parties dispute it and no source outside the benefiting parties resolves it.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    possibility_space_versus_cost_and_norm_location,
    'Where is the contraction located? This constraint instantiates the space_contraction_reading of kernel total_war_possibility_space: the mechanism is that total war left the strategically thinkable. The deterrence_equilibrium_reading locates the same kernel''s mechanism in reachable-but-deterred cost; the nuclear_taboo_reading locates it in a constructed normative prohibition independent of material capability.',
    'Audit of general-staff doctrine, mobilization plans, and war-gaming output from 1945 to the present to establish whether great-power total war exited planning entirely (space), was continuously planned and priced (cost), or was normatively proscribed while still planned (norm).',
    'If planning never exited the space, this reading''s categorical claim reduces to an overlay on the deterrence account and the constraint should be re-authored under the deterrence_equilibrium_reading. If planning exited, the material-impossibility account is supported and the extraction analyzed here belongs to the administered monopoly rather than to the impossibility itself.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(possibility_space_versus_cost_and_norm_location, empirical, 'Location of the kernel''s mechanism: possibility space vs cost vs norm.').

omega_variable(
    planning_atrophy_versus_relocation,
    'Did the total-war planning apparatus atrophy as this reading predicts (mobilization doctrine disappears, great-power war-gaming ceases, strategic studies shifts to sub-nuclear domains), or did it relocate into nuclear employment planning and later revive as great-power planning?',
    'Comparative measurement of planning documents, exercises, doctrinal publications, and staff manning for mobilization, nuclear employment, and conventional great-power planning before and after 1945.',
    'Relocation rather than atrophy would raise the honest theater ratio and support an inertial characterization of the planning apparatus; genuine atrophy supports the reading''s institutional prediction and lowers the extraction attributable to the apparatus.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(planning_atrophy_versus_relocation, empirical, 'Whether the planning apparatus left the space or moved within it.').

omega_variable(
    material_impossibility_versus_maintained_order,
    'Is the contraction a self-enforcing consequence of the material situation (mountain-like), or an institutionally maintained order with beneficiaries (a constructed arrangement)? A sibling reading answers differently: the nuclear_taboo_reading treats the maintenance as normative construction.',
    'Test whether the impossibility survives without maintenance activity (posture, alliances, nonproliferation enforcement) and examine near-miss records (1983, 1995) where use was approached despite the declared impossibility.',
    'If maintained, the extraction attributed to the order is real and the tangled characterization holds. If purely material, most institutional extraction is a political overlay separable from the impossibility, and the constraint trends toward a mountain carrying institutional barnacles.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(material_impossibility_versus_maintained_order, conceptual, 'Naturalness of the contraction vs institutional maintenance.').

omega_variable(
    protection_scope_asymmetry,
    'Does the impossibility protect all states alike, or is protection concentrated on nuclear-armed states while non-nuclear states remain inside the war-possible space?',
    'Comparative record of interstate wars by belligerents'' nuclear possession status, and of coercion directed at non-nuclear states.',
    'If asymmetric, the victim seats are real and the extractive component is confirmed. If protection is broadly shared, the constraint trends toward rope and the victim declarations should be withdrawn.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(protection_scope_asymmetry, empirical, 'Whether the protection is universal or possessor-concentrated.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(total_war_possibility_space__space_contraction_reading, 0, 80).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(tota_tr_t0, total_war_possibility_space__space_contraction_reading, theater_ratio, 0, 0.22).
narrative_ontology:measurement(tota_tr_t12, total_war_possibility_space__space_contraction_reading, theater_ratio, 12, 0.35).
narrative_ontology:measurement(tota_tr_t25, total_war_possibility_space__space_contraction_reading, theater_ratio, 25, 0.48).
narrative_ontology:measurement(tota_tr_t38, total_war_possibility_space__space_contraction_reading, theater_ratio, 38, 0.55).
narrative_ontology:measurement(tota_tr_t50, total_war_possibility_space__space_contraction_reading, theater_ratio, 50, 0.43).
narrative_ontology:measurement(tota_tr_t65, total_war_possibility_space__space_contraction_reading, theater_ratio, 65, 0.47).
narrative_ontology:measurement(tota_tr_t80, total_war_possibility_space__space_contraction_reading, theater_ratio, 80, 0.52).

% Extraction over time
narrative_ontology:measurement(tota_be_t0, total_war_possibility_space__space_contraction_reading, base_extractiveness, 0, 0.42).
narrative_ontology:measurement(tota_be_t12, total_war_possibility_space__space_contraction_reading, base_extractiveness, 12, 0.5).
narrative_ontology:measurement(tota_be_t25, total_war_possibility_space__space_contraction_reading, base_extractiveness, 25, 0.56).
narrative_ontology:measurement(tota_be_t38, total_war_possibility_space__space_contraction_reading, base_extractiveness, 38, 0.65).
narrative_ontology:measurement(tota_be_t50, total_war_possibility_space__space_contraction_reading, base_extractiveness, 50, 0.52).
narrative_ontology:measurement(tota_be_t65, total_war_possibility_space__space_contraction_reading, base_extractiveness, 65, 0.55).
narrative_ontology:measurement(tota_be_t80, total_war_possibility_space__space_contraction_reading, base_extractiveness, 80, 0.6).

% Suppression requirement over time
narrative_ontology:measurement(tota_su_t0, total_war_possibility_space__space_contraction_reading, suppression_requirement, 0, 0.28).
narrative_ontology:measurement(tota_su_t12, total_war_possibility_space__space_contraction_reading, suppression_requirement, 12, 0.44).
narrative_ontology:measurement(tota_su_t25, total_war_possibility_space__space_contraction_reading, suppression_requirement, 25, 0.55).
narrative_ontology:measurement(tota_su_t38, total_war_possibility_space__space_contraction_reading, suppression_requirement, 38, 0.64).
narrative_ontology:measurement(tota_su_t50, total_war_possibility_space__space_contraction_reading, suppression_requirement, 50, 0.56).
narrative_ontology:measurement(tota_su_t65, total_war_possibility_space__space_contraction_reading, suppression_requirement, 65, 0.6).
narrative_ontology:measurement(tota_su_t80, total_war_possibility_space__space_contraction_reading, suppression_requirement, 80, 0.65).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(total_war_possibility_space__space_contraction_reading, enforcement_mechanism).

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
