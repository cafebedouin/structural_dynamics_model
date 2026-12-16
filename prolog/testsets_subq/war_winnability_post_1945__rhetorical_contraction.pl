% ============================================================================
% CONSTRAINT STORY: war_winnability_post_1945__rhetorical_contraction
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-10
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_war_winnability_post_1945__rhetorical_contraction, []).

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
 *   constraint_id: war_winnability_post_1945__rhetorical_contraction
 *   human_readable: Dual-Layer Winnability Regime: Public Taboo over Classified Planning
 *   domain: strategic studies / nuclear deterrence / international relations
 *
 * SUMMARY:
 *   After 1945 the public vocabulary of victory contracted: officials and
 *   strategists progressively described nuclear war as unthinkable,
 *   unwinnable, and mutually destructive. The operational enterprise did not
 *   contract with it. War plans retained target sets, damage expectancy
 *   calculations, and options that presumed limited and counterforce
 *   employment could be advantageous. This constraint is the dual structure:
 *   a rhetorical taboo that makes winnability unsayable, layered over a
 *   planning practice that keeps treating it as constrained-but-reachable. It
 *   is one reading of the war_winnability_post_1945 kernel and takes no side
 *   on whether nuclear war is winnable; it claims that the sayable and the
 *   planned diverged, and that the divergence allocates flexibility to
 *   planners and opacity to everyone else.
 *
 * KEY AGENTS:
 *   - strategic_command_planners: agenda-setter and beneficiary (institutional/constrained) - draft the war plans while publicly describing them as deterrent-only
 *   - elected_leadership: dual-seat agenda-setter and beneficiary (powerful/constrained) - speaks the taboo and signs the plans
 *   - classification_apparatus: enforcement seat (institutional/constrained) - administers Restricted Data and clearance regimes
 *   - civilian_nuclear_strategists: secondary beneficiary (moderate/mobile) - produce the doctrine that reconciles the layers
 *   - democratic_oversight: primary target (organized/constrained) - bears the information asymmetry
 *   - nuclear_target_populations: primary target (powerless/trapped) - bear the risk without voice
 *   - anti_nuclear_movement: excluded (organized/constrained) - has access to the rhetorical layer only
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(war_winnability_post_1945__rhetorical_contraction, 0.58).
domain_priors:suppression_score(war_winnability_post_1945__rhetorical_contraction, 0.6).
domain_priors:theater_ratio(war_winnability_post_1945__rhetorical_contraction, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(war_winnability_post_1945__rhetorical_contraction, extractiveness, 0.58).
narrative_ontology:constraint_metric(war_winnability_post_1945__rhetorical_contraction, suppression_requirement, 0.6).
narrative_ontology:constraint_metric(war_winnability_post_1945__rhetorical_contraction, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(war_winnability_post_1945__rhetorical_contraction, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(war_winnability_post_1945__rhetorical_contraction, resistance, 0.42).

% --- Constraint claim ---
narrative_ontology:constraint_claim(war_winnability_post_1945__rhetorical_contraction, tangled_rope).
narrative_ontology:human_readable(war_winnability_post_1945__rhetorical_contraction, "Dual-Layer Winnability Regime: Public Taboo over Classified Planning").
narrative_ontology:topic_domain(war_winnability_post_1945__rhetorical_contraction, "strategic studies / nuclear deterrence / international relations").

domain_priors:requires_active_enforcement(war_winnability_post_1945__rhetorical_contraction).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(war_winnability_post_1945__rhetorical_contraction, '0eaab164-1ba7-4029-a817-91a31d2cf83f').
narrative_ontology:cs_kernel_codification('0eaab164-1ba7-4029-a817-91a31d2cf83f', distributed).
narrative_ontology:cs_authority_grounding('0eaab164-1ba7-4029-a817-91a31d2cf83f', extraction).
narrative_ontology:cs_interpretation_layer_present('0eaab164-1ba7-4029-a817-91a31d2cf83f').
narrative_ontology:cs_reading_relation('0eaab164-1ba7-4029-a817-91a31d2cf83f', war_winnability_post_1945__deterrence_unthinkable, coexists_with).
narrative_ontology:cs_reading_relation('0eaab164-1ba7-4029-a817-91a31d2cf83f', war_winnability_post_1945__countervailing_thinkable, influences).
narrative_ontology:cs_axiom('0eaab164-1ba7-4029-a817-91a31d2cf83f', foundational, rhetorical_taboo_is_not_operational_restraint).
narrative_ontology:cs_axiom_status(rhetorical_taboo_is_not_operational_restraint, holdable).
narrative_ontology:cs_axiom_grounding('0eaab164-1ba7-4029-a817-91a31d2cf83f', rhetorical_taboo_is_not_operational_restraint, empirically_contingent).
narrative_ontology:cs_axiom('0eaab164-1ba7-4029-a817-91a31d2cf83f', secondary, democratic_legitimacy_requires_planning_transparency).
narrative_ontology:cs_axiom_status(democratic_legitimacy_requires_planning_transparency, holdable).
narrative_ontology:cs_axiom_grounding('0eaab164-1ba7-4029-a817-91a31d2cf83f', democratic_legitimacy_requires_planning_transparency, deontological).
narrative_ontology:cs_reference_frame('0eaab164-1ba7-4029-a817-91a31d2cf83f', public_taboo_with_classified_planning).
narrative_ontology:cs_drift_state('0eaab164-1ba7-4029-a817-91a31d2cf83f', contemporary_competition_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('0eaab164-1ba7-4029-a817-91a31d2cf83f', '').
narrative_ontology:cs_kernel_id(war_winnability_post_1945__rhetorical_contraction, war_winnability_post_1945).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(war_winnability_post_1945__rhetorical_contraction, strategic_command_planners).
narrative_ontology:constraint_beneficiary(war_winnability_post_1945__rhetorical_contraction, elected_leadership).
narrative_ontology:constraint_beneficiary(war_winnability_post_1945__rhetorical_contraction, civilian_nuclear_strategists).
narrative_ontology:constraint_victim(war_winnability_post_1945__rhetorical_contraction, democratic_oversight).
narrative_ontology:constraint_victim(war_winnability_post_1945__rhetorical_contraction, nuclear_target_populations).
narrative_ontology:constraint_vindicates(war_winnability_post_1945__rhetorical_contraction, nuclear_taboo_norm).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Draft the integrated war plans, target sets, and employment options in classified channels and brief the President on choices that include limited and counterforce use. Their institutional standing, budget, and operational latitude grow with the size of the planned enterprise, while public doctrine describes the same work as deterrence only. An individual officer can retire, but the clearance system binds what that officer may ever say afterward, and the institution has no exit from the mission.
narrative_ontology:constraint_stakeholder(war_winnability_post_1945__rhetorical_contraction, strategic_command_planners, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(war_winnability_post_1945__rhetorical_contraction, strategic_command_planners, beneficiary).

% Speaks the public doctrine that nuclear war cannot be won and must never be fought, and signs the plans that presume limited employment is possible. Gains moral cover from the taboo and flexibility from the planning. Constrained because disclosure carries alliance, deterrence, and domestic costs, and because the plans arrive as professional products with few alternatives presented.
narrative_ontology:constraint_stakeholder(war_winnability_post_1945__rhetorical_contraction, elected_leadership, agenda_setter,
    powerful, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(war_winnability_post_1945__rhetorical_contraction, elected_leadership, beneficiary).

% Administers Restricted Data under the Atomic Energy Act, adjudicates clearances, and controls declassification. Decides which statements about war plans, damage estimates, and targeting become sayable and which remain classified. Its mandate is protective; the effect is to bound the space of public strategy. Individual disclosures are punished through clearance revocation or prosecution.
narrative_ontology:constraint_stakeholder(war_winnability_post_1945__rhetorical_contraction, classification_apparatus, agenda_setter,
    institutional, generational, constrained, national).

% Work in laboratories, think tanks, and policy offices producing the doctrine that reconciles public unthinkability with operational options. Their careers move between government and outside institutions, and their reputations depend on the terms of this discourse. They can publish some conclusions and not others; they collect from the arrangement while being disciplined by it.
narrative_ontology:constraint_stakeholder(war_winnability_post_1945__rhetorical_contraction, civilian_nuclear_strategists, beneficiary,
    moderate, biographical, mobile, national).

% Holds hearings, confirms officials, and funds programs, but can only oversee what is disclosed. Receives assurances that planning is deterrent in purpose while operational detail stays in closed briefings. Bears responsibility for decisions it cannot independently evaluate; its members also rely on the public taboo and face electoral risk if they open the debate.
narrative_ontology:constraint_stakeholder(war_winnability_post_1945__rhetorical_contraction, democratic_oversight, payer,
    organized, generational, constrained, national).

% Live in cities and regions listed in target sets they cannot see or contest. Bear the risk without a seat in the planning; peacetime exit is individual emigration and does not remove the exposure. Their horizon is generational because the plans outlast any one administration.
narrative_ontology:constraint_stakeholder(war_winnability_post_1945__rhetorical_contraction, nuclear_target_populations, payer,
    powerless, generational, trapped, global).

% Campaigns publicly for disarmament and uses the unwinnable language the taboo supplies, but is not seated in the operational planning. Its access is to the rhetorical layer; it has repeatedly asked for the planning layer and been refused. It would demand disclosure and restructuring if admitted.
narrative_ontology:constraint_stakeholder(war_winnability_post_1945__rhetorical_contraction, anti_nuclear_movement, excluded,
    organized, generational, constrained, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(war_winnability_post_1945__rhetorical_contraction, strategic_command_planners).
narrative_ontology:fixing_cost_class(war_winnability_post_1945__rhetorical_contraction, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a shared public norm that nuclear use is unthinkable, which makes first use politically costly and reassures populations and allies, while preserving a credible operational threat that deters adversaries and underwrites extended deterrence. The two layers coordinate expectations that neither a pure taboo nor pure planning could coordinate alone.
% TRANSFER_FUNCTION: Moves discretion, information, and budget toward planners and the executive, and moves risk and the burden of uninformed consent toward the electorate, the legislature, and target populations; it also moves the political cost of nuclear decisions off the public record.
% ABSENT_VOICES: Populations that would be targets and the publics that would bear the consequences are not in the planning conversation; disarmament advocates are heard on the rhetorical layer but excluded from the operational layer; officials who resigned over targeting policy are not seated. They would argue that a norm strong enough to be unsayable should also bind the plans.
% DISAPPEARANCE_RATIONALE: If the taboo vanished, public debate would reopen war-fighting doctrine, force posture, and budget priorities, and alliance politics would shift. If the planning vanished and only the taboo remained, deterrence credibility and assurance would be contested and allies would demand alternatives. Both layers are load-bearing, so the surrounding arrangements would reorganize either way.
% FOUNDING_PROBLEM: After 1945, states needed a way to make a weapon of city destruction serve political ends: to threaten credibly without triggering panic, to reassure allies without promising suicide, and to plan employment without normalizing it. The public taboo and the classified planning were the joint answer.
% FOUNDING_PROBLEM_CORROBORATION: Planners and official doctrine attest the problem is still live because deterrence requires credible options. Historians and outside scholars working from declassified plans and nuclear-norm research attest that the taboo restrains use independently of the plans, and disarmament advocates attest the founding problem is dead as a justification for the current posture. No party outside the benefiting set attests that both layers remain jointly necessary.
narrative_ontology:disappearance_verdict(war_winnability_post_1945__rhetorical_contraction, world_rearranges).
narrative_ontology:founding_problem_status(war_winnability_post_1945__rhetorical_contraction, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(war_winnability_post_1945__rhetorical_contraction, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(war_winnability_post_1945__rhetorical_contraction, 'none', 1).
narrative_ontology:epsilon_provenance(war_winnability_post_1945__rhetorical_contraction, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(war_winnability_post_1945__rhetorical_contraction_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(war_winnability_post_1945__rhetorical_contraction, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(war_winnability_post_1945__rhetorical_contraction_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The interval is read as years since 1945 (0-80). Extractiveness is 0.58 and suppression is 0.60. The suppression is not physical coercion: it is classification of Restricted Data, clearance adjudication, career sanction, and a shared norm about what a serious official may say. Extractiveness is substantial but not total because the taboo also does real work restraining first use, because declassification, leaks, and treaty processes keep some alternatives reachable (accessibility_collapse 0.55), and because disarmament and some legislative actors push back (resistance 0.42). Theater is 0.45: a large share of public activity is ritual repetition of unthinkable while plans are updated, but the ritual is not only ritual. The series is non-monotonic: extraction and suppression rise through the early Cold War, relax after 1991 under declassification and reduced posture, and rise again with modernization and renewed great-power rhetoric. All three metrics share one time grid so no metric's end-state is substituted into an earlier row.
 *
 * PERSPECTIVAL GAP:
 *   From the planners' seat the taboo is a political constraint on the honest conduct of the profession, and the planning is prudent hedging no responsible state can abandon. From the oversight seat the same taboo is an information barrier: officials say the plans are deterrent while the documents describe employment. From the target populations' seat the taboo is reassurance that conceals risk. The engine computes these differences from the declared power and exit options; the authored claim does not adjudicate which seat is right.
 *
 * DIRECTIONALITY LOGIC:
 *   Strategic planners, the elected leadership, and the civilian strategists sit near the beneficiary end: the arrangement subsidizes their discretion, budget, and authority, and their exits are constrained or mobile rather than trapped. Democratic oversight and target populations sit near the target end: oversight is informationally dependent and cannot exit its responsibility, and populations are trapped in the risk. The classification apparatus is an enforcer seat that neither collects rents nor bears the risk; its power is institutional and its relation to the constraint is administrative.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem was credible deterrence without public panic. Whether it is still live is contested: the taboo may now be doing the restraint work the planning claims to do, while the planning is sustained by institutional inertia and by allies' assurance demands. Reading this as hybrid coordination-and-extraction rather than pure extraction matters because the taboo does constrain first use; reading it as pure coordination would be too generous because the operational space is not publicly accountable. The R5 mismatch check is where this shows: status contested with a world_rearranges verdict means the arrangement cannot simply be dismantled without rearrangement, but its justification is not settled.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This constraint is one reading of the war_winnability_post_1945 kernel (rhetorical_contraction). Where is the disagreement with the sibling readings located structurally?',
    'Cross-reading comparison: deterrence_unthinkable and countervailing_thinkable differ on whether planning for victory is coherent and whether limited victory is achievable; this reading differs on the separability of the rhetorical and operational layers.',
    'If the layers are not separable, this reading collapses into one of its siblings; if they are separable, the dual-layer structure is the kernel''s actual form and the siblings are readings of one layer each.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Location of the kernel disagreement across readings.').

omega_variable(
    sibling_reading_counterfactual,
    'What would the sibling readings change structurally? A deterrence_unthinkable reading would treat the operational planning as incoherent and the taboo as the whole constraint; a countervailing_thinkable reading would treat the planning as the whole constraint and the taboo as an obstacle.',
    'Author both sibling stories and compare their beneficiary and victim sets and their extractiveness values.',
    'Under deterrence_unthinkable the planners are not beneficiaries but self-deceiving administrators; under countervailing_thinkable the public taboo is a pure cost to strategic effectiveness. This reading''s beneficiary and victim structure is distinct only if the dual structure is real.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(sibling_reading_counterfactual, conceptual, 'Structural counterfactual of the sibling readings.').

omega_variable(
    taboo_planning_causality,
    'Does the public taboo enable the persistence of operational planning by shielding it, or does planning persist despite the taboo through institutional inertia?',
    'Archival comparison of programs that were publicly debated (missile defense, civil defense) with those that were not (target list revisions, counterforce options), measuring whether public exposure constrained program content.',
    'If the taboo enables planning, the coordination function is real and the constraint is genuinely hybrid; if planning persists despite the taboo, the taboo is mostly performance and the constraint leans toward pure extraction.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(taboo_planning_causality, empirical, 'Causal direction between the rhetorical taboo and operational planning.').

omega_variable(
    coordination_extraction_boundary,
    'Is the secrecy surrounding war planning structurally necessary for deterrence credibility and alliance assurance, or is it separable from the deterrent''s function?',
    'Compare deterrence and assurance outcomes in higher-disclosure regimes (declassified plans, declared postures, treaty transparency) with lower-disclosure ones.',
    'If separable, the extraction from democratic oversight is rent; if inseparable, part of the measured extraction is the price of deterrence coordination.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(coordination_extraction_boundary, conceptual, 'Whether the planning''s opacity is coordination cost or extraction.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(war_winnability_post_1945__rhetorical_contraction, 0, 80).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(war__tr_t0, war_winnability_post_1945__rhetorical_contraction, theater_ratio, 0, 0.2).
narrative_ontology:measurement(war__tr_t10, war_winnability_post_1945__rhetorical_contraction, theater_ratio, 10, 0.3).
narrative_ontology:measurement(war__tr_t20, war_winnability_post_1945__rhetorical_contraction, theater_ratio, 20, 0.38).
narrative_ontology:measurement(war__tr_t30, war_winnability_post_1945__rhetorical_contraction, theater_ratio, 30, 0.42).
narrative_ontology:measurement(war__tr_t40, war_winnability_post_1945__rhetorical_contraction, theater_ratio, 40, 0.5).
narrative_ontology:measurement(war__tr_t50, war_winnability_post_1945__rhetorical_contraction, theater_ratio, 50, 0.48).
narrative_ontology:measurement(war__tr_t60, war_winnability_post_1945__rhetorical_contraction, theater_ratio, 60, 0.44).
narrative_ontology:measurement(war__tr_t80, war_winnability_post_1945__rhetorical_contraction, theater_ratio, 80, 0.45).

% Extraction over time
narrative_ontology:measurement(war__be_t0, war_winnability_post_1945__rhetorical_contraction, base_extractiveness, 0, 0.35).
narrative_ontology:measurement(war__be_t10, war_winnability_post_1945__rhetorical_contraction, base_extractiveness, 10, 0.44).
narrative_ontology:measurement(war__be_t20, war_winnability_post_1945__rhetorical_contraction, base_extractiveness, 20, 0.52).
narrative_ontology:measurement(war__be_t30, war_winnability_post_1945__rhetorical_contraction, base_extractiveness, 30, 0.55).
narrative_ontology:measurement(war__be_t40, war_winnability_post_1945__rhetorical_contraction, base_extractiveness, 40, 0.57).
narrative_ontology:measurement(war__be_t50, war_winnability_post_1945__rhetorical_contraction, base_extractiveness, 50, 0.5).
narrative_ontology:measurement(war__be_t60, war_winnability_post_1945__rhetorical_contraction, base_extractiveness, 60, 0.5).
narrative_ontology:measurement(war__be_t80, war_winnability_post_1945__rhetorical_contraction, base_extractiveness, 80, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(war__su_t0, war_winnability_post_1945__rhetorical_contraction, suppression_requirement, 0, 0.4).
narrative_ontology:measurement(war__su_t10, war_winnability_post_1945__rhetorical_contraction, suppression_requirement, 10, 0.55).
narrative_ontology:measurement(war__su_t20, war_winnability_post_1945__rhetorical_contraction, suppression_requirement, 20, 0.65).
narrative_ontology:measurement(war__su_t30, war_winnability_post_1945__rhetorical_contraction, suppression_requirement, 30, 0.68).
narrative_ontology:measurement(war__su_t40, war_winnability_post_1945__rhetorical_contraction, suppression_requirement, 40, 0.7).
narrative_ontology:measurement(war__su_t50, war_winnability_post_1945__rhetorical_contraction, suppression_requirement, 50, 0.55).
narrative_ontology:measurement(war__su_t60, war_winnability_post_1945__rhetorical_contraction, suppression_requirement, 60, 0.55).
narrative_ontology:measurement(war__su_t80, war_winnability_post_1945__rhetorical_contraction, suppression_requirement, 80, 0.6).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(war_winnability_post_1945__rhetorical_contraction, identity_coordination).
narrative_ontology:affects_constraint(war_winnability_post_1945__rhetorical_contraction, war_winnability_post_1945__deterrence_unthinkable).
narrative_ontology:affects_constraint(war_winnability_post_1945__rhetorical_contraction, war_winnability_post_1945__countervailing_thinkable).

% DUAL FORMULATION NOTE:
% The winnability kernel decomposes into three readings: categorical unthinkability (deterrence_unthinkable), counterforce-limited winnability (countervailing_thinkable), and this reading's dual-layer contraction (rhetorical taboo over persistent operational planning). Each has its own extractiveness and beneficiary/victim structure; they are linked rather than merged because measuring one layer yields a different extractiveness than measuring the other.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
