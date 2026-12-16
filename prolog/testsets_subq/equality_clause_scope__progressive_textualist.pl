% ============================================================================
% CONSTRAINT STORY: equality_clause_scope__progressive_textualist
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_equality_clause_scope__progressive_textualist, []).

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
 *   constraint_id: equality_clause_scope__progressive_textualist
 *   human_readable: Equality Clause Scope Fixed by Democratic Amendment (Progressive Textualist Reading)
 *   domain: legal/political
 *
 * SUMMARY:
 *   This is the progressive_textualist reading of the equality_clause_scope
 *   kernel. The kernel is the equality guarantee itself - the Declaration's
 *   premise, the Equal Protection Clause, and the amendment tradition built
 *   on both. This reading holds that the guarantee has real textual content,
 *   but that its application scope is what the ratifying majorities wrote, so
 *   expansion beyond the enacted scope must run through Article V rather than
 *   judicial reinterpretation. The constraint described is the
 *   scope-allocation arrangement this reading asserts: text supplies the
 *   principle, democratic amendment supplies the scope, courts apply. Its
 *   epsilon referent is that standing arrangement as this reading sees it,
 *   not the arrangement the reading would prefer, and the metrics are
 *   authored independently of the claim. The sibling readings of the same
 *   kernel - restrictive_originalist (scope fixed at the founding social
 *   contract) and expansive_universalist (scope immediate in universal moral
 *   status) - are separate constraints linked through the network section;
 *   this story does not average over them.
 *
 * KEY AGENTS:
 *   - supreme_court: agenda-setter and institutional beneficiary - adjudicates scope and in practice sets it
 *   - congress: agenda-setter - holds the two-thirds proposal gate and section-five enforcement
 *   - ratification_veto_states: organized agenda-setter - hold the three-quarters ratification gate and with it a blocking veto
 *   - amendment_dependent_claimants: powerless payer - bear the supermajority threshold across generations
 *   - declined_claim_litigants: moderate payer - carry litigation risk under a scope that moves with appointments
 *   - status_quo_legislative_majorities: organized beneficiary - their enacted schemes are protected by the amendment bar
 *   - equal_rights_amendment_coalition: excluded - a failed ratification campaign, not in the room
 *   - constitutional_law_scholars: analytical observer - document the amendment record and its interpretation
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(equality_clause_scope__progressive_textualist, 0.58).
domain_priors:suppression_score(equality_clause_scope__progressive_textualist, 0.5).
domain_priors:theater_ratio(equality_clause_scope__progressive_textualist, 0.5).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(equality_clause_scope__progressive_textualist, extractiveness, 0.58).
narrative_ontology:constraint_metric(equality_clause_scope__progressive_textualist, suppression_requirement, 0.5).
narrative_ontology:constraint_metric(equality_clause_scope__progressive_textualist, theater_ratio, 0.5).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(equality_clause_scope__progressive_textualist, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(equality_clause_scope__progressive_textualist, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(equality_clause_scope__progressive_textualist, tangled_rope).
narrative_ontology:human_readable(equality_clause_scope__progressive_textualist, "Equality Clause Scope Fixed by Democratic Amendment (Progressive Textualist Reading)").
narrative_ontology:topic_domain(equality_clause_scope__progressive_textualist, "legal/political").

domain_priors:requires_active_enforcement(equality_clause_scope__progressive_textualist).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(equality_clause_scope__progressive_textualist, '5f9f409c-2dda-4794-b55f-d67b84c3eada').
narrative_ontology:cs_kernel_codification('5f9f409c-2dda-4794-b55f-d67b84c3eada', fixed_text).
narrative_ontology:cs_authority_grounding('5f9f409c-2dda-4794-b55f-d67b84c3eada', distributed).
narrative_ontology:cs_reading_relation('5f9f409c-2dda-4794-b55f-d67b84c3eada', equality_clause_scope__restrictive_originalist, coexists_with).
narrative_ontology:cs_reading_relation('5f9f409c-2dda-4794-b55f-d67b84c3eada', equality_clause_scope__expansive_universalist, influences).
narrative_ontology:cs_axiom('5f9f409c-2dda-4794-b55f-d67b84c3eada', foundational, democratic_amendment_is_the_sole_scope_expansion_mechanism).
narrative_ontology:cs_axiom_status(democratic_amendment_is_the_sole_scope_expansion_mechanism, holdable).
narrative_ontology:cs_axiom_grounding('5f9f409c-2dda-4794-b55f-d67b84c3eada', democratic_amendment_is_the_sole_scope_expansion_mechanism, conventional).
narrative_ontology:cs_axiom('5f9f409c-2dda-4794-b55f-d67b84c3eada', foundational, equality_principle_has_bounded_textual_content).
narrative_ontology:cs_axiom_status(equality_principle_has_bounded_textual_content, holdable).
narrative_ontology:cs_axiom_grounding('5f9f409c-2dda-4794-b55f-d67b84c3eada', equality_principle_has_bounded_textual_content, deontological).
narrative_ontology:cs_reference_frame('5f9f409c-2dda-4794-b55f-d67b84c3eada', enacted_scope_democratic_consent).
narrative_ontology:cs_drift_state('5f9f409c-2dda-4794-b55f-d67b84c3eada', contemporary_judicial_scope_expansion, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('5f9f409c-2dda-4794-b55f-d67b84c3eada', '').
narrative_ontology:cs_kernel_id(equality_clause_scope__progressive_textualist, equality_clause_scope).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(equality_clause_scope__progressive_textualist, supreme_court).
narrative_ontology:constraint_beneficiary(equality_clause_scope__progressive_textualist, ratification_veto_states).
narrative_ontology:constraint_beneficiary(equality_clause_scope__progressive_textualist, status_quo_legislative_majorities).
narrative_ontology:constraint_victim(equality_clause_scope__progressive_textualist, amendment_dependent_claimants).
narrative_ontology:constraint_victim(equality_clause_scope__progressive_textualist, declined_claim_litigants).
narrative_ontology:constraint_vindicates(equality_clause_scope__progressive_textualist, article_v_amendment_authority).
narrative_ontology:constraint_vindicates(equality_clause_scope__progressive_textualist, democratic_legitimation_of_rights_scope).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Adjudicates what the equality clause covers and hears every claim that the enacted text does not reach. Under this reading its legitimate office is to apply the scope the ratifying majorities wrote; in practice it has announced scope expansions that no amendment ratified. It cannot leave the arrangement it administers, and its authority grows each time the other branches accept a settlement it hands down.
narrative_ontology:constraint_stakeholder(equality_clause_scope__progressive_textualist, supreme_court, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(equality_clause_scope__progressive_textualist, supreme_court, beneficiary).

% Holds the two-thirds proposal gate and the section-five enforcement power. More than twelve thousand amendment proposals have been introduced and twenty-seven have been ratified. It can also legislate equality scope within whatever the Court will sustain, so its members choose between the slow amendment route and the faster statutory one.
narrative_ontology:constraint_stakeholder(equality_clause_scope__progressive_textualist, congress, agenda_setter,
    institutional, generational, constrained, national).

% Thirty-eight state legislatures must concur before any equality amendment becomes text, so thirteen can block. They bear almost none of the cost of delay; the claimants do. Their concurrence is the structural point where an equality claim either becomes law or stops.
narrative_ontology:constraint_stakeholder(equality_clause_scope__progressive_textualist, ratification_veto_states, agenda_setter,
    organized, generational, constrained, regional).
narrative_ontology:stakeholder_secondary_role(equality_clause_scope__progressive_textualist, ratification_veto_states, beneficiary).

% People whose equality claim has no enacted text behind it: women seeking the protection an unratified amendment would have given, sexual minorities without a ratified guarantee, disabled and poor claimants whose classifications no amendment addresses. Their only legitimate route under this reading runs through two-thirds of Congress and three-quarters of the states, and they live their whole lives inside the delay.
narrative_ontology:constraint_stakeholder(equality_clause_scope__progressive_textualist, amendment_dependent_claimants, payer,
    powerless, generational, trapped, national).

% Bring equality claims to court. Under this reading they are told the claim belongs to the legislature or the amendment process; under current doctrine they may win without any amendment, so their prospects depend on which reading the bench holds. They carry litigation costs and the uncertainty of a scope that moves with appointments.
narrative_ontology:constraint_stakeholder(equality_clause_scope__progressive_textualist, declined_claim_litigants, payer,
    moderate, biographical, constrained, national).

% Legislative majorities whose enacted schemes survive equality challenge because the amendment bar makes revision expensive. They collect the stability: budgets, classifications, and distributions that no court will disturb and no amendment will reach. They are not organized around the arrangement, but each of them is a defender of it.
narrative_ontology:constraint_stakeholder(equality_clause_scope__progressive_textualist, status_quo_legislative_majorities, beneficiary,
    organized, generational, mobile, national).

% The organized campaign for the Equal Rights Amendment: congressional proposal in 1972, an extended deadline, thirty-five of the needed thirty-eight states, later purported ratifications and rescissions, and no amendment in the text. It is not in the room where the current scope is settled, and its claim is that sex equality should not hang on a supermajority that has already failed once.
narrative_ontology:constraint_stakeholder(equality_clause_scope__progressive_textualist, equal_rights_amendment_coalition, excluded,
    organized, generational, constrained, national).

% Study the distribution of scope-setting between amendments and courts. They document the amendment record, count judicial expansions, and disagree among themselves about whether the Fourteenth Amendment's own ratifiers intended a broad or a narrow scope. They hold no vote in either venue.
narrative_ontology:constraint_stakeholder(equality_clause_scope__progressive_textualist, constitutional_law_scholars, observer,
    analytical, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(equality_clause_scope__progressive_textualist, supreme_court).
narrative_ontology:fixing_cost_class(equality_clause_scope__progressive_textualist, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Settles what equality requires as law, so that disputes are resolved by a common enacted text rather than by each faction's preferred principle, and gives losing coalitions an orderly, non-violent path to change the settlement.
% TRANSFER_FUNCTION: Moves the burden of proof: a claimant must convert an equality claim into a supermajority coalition before it becomes law, while the beneficiaries of the current scope keep the default. Delay, uncertainty, and the cost of organizing flow from excluded claimants toward settled arrangements.
% ABSENT_VOICES: The excluded constituencies: women after the ERA's failure, sexual minorities with no ratified guarantee, disabled and poor claimants, and the founding-era excluded whose consent was never sought at all. The equal_rights_amendment_coalition is the organized version of that absence; it would argue that a supermajority requirement presupposes a political community that has already included the claimants it is asking to wait.
% DISAPPEARANCE_RATIONALE: If the amendment-bounded scope rule vanished overnight, courts would become the sole scope-setter (as they largely are in practice), equality amendment campaigns would lose their constitutional rationale, and the states' veto over rights would collapse at once. The clause's scope would then track judicial coalitions rather than ratified text, and every settled classification would be re-litigated.
narrative_ontology:disappearance_verdict(equality_clause_scope__progressive_textualist, world_rearranges).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(equality_clause_scope__progressive_textualist, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(equality_clause_scope__progressive_textualist, 'none', 1).
narrative_ontology:epsilon_provenance(equality_clause_scope__progressive_textualist, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(equality_clause_scope__progressive_textualist_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(equality_clause_scope__progressive_textualist, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(equality_clause_scope__progressive_textualist_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.58 at the end of the interval: the arrangement delivers real settlement (the equality principle is law, and six equality-relevant amendments were ratified) while the supermajority gate concentrates cost on claimants whose claims have no enacted text. Suppression is 0.5: the barrier is structural and legal rather than violent, but it is a barrier - Article V gives thirteen states a standing veto and gives courts discretion to send a claim elsewhere. Theater is 0.5: over twelve thousand amendment proposals against twenty-seven ratifications, with modern equality amendment campaigns largely declarative. The measurements share one seven-point grid, each point a phase: 0 = 1789 founding, 1 = 1868 Reconstruction, 2 = 1920 suffrage, 3 = 1954 desegregation, 4 = 1973 ERA-extension era, 5 = 2000 judicial-settlement era, 6 = present. Extractiveness falls as amendments landed, then flattens and ticks up as the amendment route went unused and the judicial route proved reversible; theater rises steadily; suppression requirement falls with formal subordination and then flattens. The level-resolved coercion picture (the individual claimant meets denial, the class meets the threshold, the structure holds the veto) was considered and deliberately left unauthored: the level axis is not the story's central subject, and the scalar series already carry its direction.
 *
 * PERSPECTIVAL GAP:
 *   The seats compute differently. From the supreme_court seat the arrangement is a framework it administers and improves; from the amendment_dependent_claimants seat the same framework is a lifetime of waiting on a supermajority that has already failed once for sex equality. From the ratification_veto_states seat the threshold is ordinary federalism; from the claimants it is a veto held over them by bodies they did not ask to decide. The engine derives the divergence from structural data - power, exit options, beneficiary and victim declarations - and the authored claim does not adjudicate it.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are declared as supreme_court, ratification_veto_states, and status_quo_legislative_majorities: each collects something (authority, blocking power, stability of enacted schemes) without bearing the gate's cost. Victims are amendment_dependent_claimants (powerless, trapped, generational - nearest the full-target end) and declined_claim_litigants (moderate, constrained, biographical - nearer the middle). The excluded ERA coalition is neither beneficiary nor target of the same kind: it stands outside the conversation where scope is set. No directionality overrides are declared: derivation from beneficiary/victim status plus exit options already separates the seats, and an override keyed to a power atom would smear across distinct agents that happen to share an atom.
 *
 * MANDATROPHY ANALYSIS:
 *   The question is whether the amendment mechanism's mandate has outlived its function. The evidence runs both ways. For mandate survival: the equality-relevant amendments are settlements no court created, and the mechanism still structures live fights (late ERA ratifications, balanced-budget proposals, statehood debates). For mandate outliving: the last equality-relevant ratification is the Twenty-Sixth in 1971, while nearly every major scope change since 1954 has been judicial. The classification as a hybrid rather than pure extraction turns on the first fact - the coordination record is not a cover story. The classification as a hybrid rather than an inert performance turns on the concentration of beneficiaries: states hold a live veto, majorities hold live protection, and the court holds live authority, so someone has an interest in maintaining the arrangement. Where the reading's own claim and the metrics diverge (the reading calls the arrangement democratic; the metrics record the theater and the veto), that divergence is the measurement, not an error to reconcile.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where does the disagreement among the equality_clause_scope readings sit: in the text''s meaning, or in the mechanism that fixes the text''s application scope?',
    'Hold the kernel text fixed and vary only the scope-expansion mechanism across the declared readings. If all three readings affirm the same clause while disagreeing about who may extend its application, the disagreement is in the mechanism; if they disagree about what the clause asserts, it is in the meaning.',
    'If the disagreement is mechanism-located, the three readings form one constraint family over a shared kernel and their epsilon differences are indexed to the same referent. If it is meaning-located, they are separate constraints whose texts only appear to coincide.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Locates the kernel''s under-determination for this reading.').

omega_variable(
    supermajority_threshold_coordination_or_entrenchment,
    'Is the Article V supermajority a coordination cost of durable equality settlements, or an entrenchment device that extracts from excluded claimants?',
    'Compare the equality-relevant ratified amendments (Thirteenth, Fourteenth, Fifteenth, Nineteenth, Twenty-Fourth, Twenty-Sixth) against claims that never reached ratification (the ERA after the extended deadline, LGBTQ+ equality, wealth and disability classifications), and compare each outcome with what courts did in the same period.',
    'If the threshold is coordination, extraction is the delay only and epsilon falls toward the pure-coordination region; if it is entrenchment, extraction is structural exclusion and epsilon rises toward the pure-extraction region.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(supermajority_threshold_coordination_or_entrenchment, empirical, 'Whether the supermajority threshold coordinates or entrenches.').

omega_variable(
    operative_mechanism_amendment_or_judicial_construction,
    'In actual operation, has equality-clause scope been set by democratic amendment or by judicial construction since the Reconstruction settlement?',
    'Enumerate post-1868 equal-protection scope changes and classify each by mechanism (amendment, statute, judicial construction). A judicial-construction majority would confirm the drift estimate; an amendment majority would disconfirm it.',
    'If judicial construction dominates, the arrangement as it operates is a judicial-supremacy constraint rather than this reading''s reference frame, and the drift magnitude should be revised from substantial to severe.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(operative_mechanism_amendment_or_judicial_construction, empirical, 'Whether the operative mechanism matches this reading''s reference frame.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(equality_clause_scope__progressive_textualist, 0, 6).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(equa_tr_t0, equality_clause_scope__progressive_textualist, theater_ratio, 0, 0.12).
narrative_ontology:measurement(equa_tr_t1, equality_clause_scope__progressive_textualist, theater_ratio, 1, 0.2).
narrative_ontology:measurement(equa_tr_t2, equality_clause_scope__progressive_textualist, theater_ratio, 2, 0.28).
narrative_ontology:measurement(equa_tr_t3, equality_clause_scope__progressive_textualist, theater_ratio, 3, 0.34).
narrative_ontology:measurement(equa_tr_t4, equality_clause_scope__progressive_textualist, theater_ratio, 4, 0.42).
narrative_ontology:measurement(equa_tr_t5, equality_clause_scope__progressive_textualist, theater_ratio, 5, 0.46).
narrative_ontology:measurement(equa_tr_t6, equality_clause_scope__progressive_textualist, theater_ratio, 6, 0.5).

% Extraction over time
narrative_ontology:measurement(equa_be_t0, equality_clause_scope__progressive_textualist, base_extractiveness, 0, 0.8).
narrative_ontology:measurement(equa_be_t1, equality_clause_scope__progressive_textualist, base_extractiveness, 1, 0.7).
narrative_ontology:measurement(equa_be_t2, equality_clause_scope__progressive_textualist, base_extractiveness, 2, 0.64).
narrative_ontology:measurement(equa_be_t3, equality_clause_scope__progressive_textualist, base_extractiveness, 3, 0.58).
narrative_ontology:measurement(equa_be_t4, equality_clause_scope__progressive_textualist, base_extractiveness, 4, 0.54).
narrative_ontology:measurement(equa_be_t5, equality_clause_scope__progressive_textualist, base_extractiveness, 5, 0.55).
narrative_ontology:measurement(equa_be_t6, equality_clause_scope__progressive_textualist, base_extractiveness, 6, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(equa_su_t0, equality_clause_scope__progressive_textualist, suppression_requirement, 0, 0.85).
narrative_ontology:measurement(equa_su_t1, equality_clause_scope__progressive_textualist, suppression_requirement, 1, 0.72).
narrative_ontology:measurement(equa_su_t2, equality_clause_scope__progressive_textualist, suppression_requirement, 2, 0.62).
narrative_ontology:measurement(equa_su_t3, equality_clause_scope__progressive_textualist, suppression_requirement, 3, 0.55).
narrative_ontology:measurement(equa_su_t4, equality_clause_scope__progressive_textualist, suppression_requirement, 4, 0.5).
narrative_ontology:measurement(equa_su_t5, equality_clause_scope__progressive_textualist, suppression_requirement, 5, 0.48).
narrative_ontology:measurement(equa_su_t6, equality_clause_scope__progressive_textualist, suppression_requirement, 6, 0.5).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(equality_clause_scope__progressive_textualist, enforcement_mechanism).
narrative_ontology:affects_constraint(equality_clause_scope__progressive_textualist, equality_clause_scope__restrictive_originalist).
narrative_ontology:affects_constraint(equality_clause_scope__progressive_textualist, equality_clause_scope__expansive_universalist).

% DUAL FORMULATION NOTE:
% The equality_clause_scope kernel decomposes into three readings that share a text and differ on who may fix its application scope. This reading supplies the amendment record that the expansive_universalist cites as evidence of the principle while denying its judicial method, and it supplies the historical warrant that the restrictive_originalist must answer. Each reading is a separate constraint with its own epsilon; they are linked here rather than averaged into one story.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
