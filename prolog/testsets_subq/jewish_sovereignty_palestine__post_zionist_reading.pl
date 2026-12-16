% ============================================================================
% CONSTRAINT STORY: jewish_sovereignty_palestine__post_zionist_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_jewish_sovereignty_palestine__post_zionist_reading, []).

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
 *   constraint_id: jewish_sovereignty_palestine__post_zionist_reading
 *   human_readable: Israeli Ethnic-National State Framework (Post-Zionist Reading)
 *   domain: political/nationalism/postcolonial
 *
 * SUMMARY:
 *   This is the post-Zionist reading of the Jewish sovereignty in Palestine
 *   kernel. The Zionist project achieved statehood and built a functioning
 *   state; this reading holds that the founding narrative and the
 *   ethnic-national framework it institutionalized now obstruct civic
 *   equality for Palestinians and regional integration. The beneficiaries are
 *   Jewish citizens and returnees (Law of Return, land access); those who
 *   bear the costs are Palestinian citizens of Israel, Palestinians under
 *   occupation, and refugees. The reading does not deny a Jewish national
 *   connection or the historical refuge function: it argues that the ethnic
 *   character of the state has become separable from, and hostile to, both
 *   equal citizenship and long-term integration. The claimed type is
 *   tangled_rope (a genuine coordination function fused with asymmetric
 *   extraction); the metrics are authored independently and describe
 *   substantial extractiveness under active enforcement.
 *
 * KEY AGENTS:
 *   - israeli_state_institutions: Primary agenda setter (institutional/constrained) - administers Law of Return, land, and occupation
 *   - jewish_national_fund: Land agenda setter (organized/constrained) - holds land in trust for Jews only
 *   - religious_zionist_settler_movement: Agenda setter and concentrated beneficiary (organized/identity_locked) - drives settlement
 *   - jewish_israeli_citizens: Primary beneficiary (organized/mobile) - collects land access and security
 *   - jewish_immigrant_returnees: Beneficiary (moderate/arbitrage) - automatic citizenship versus denied return
 *   - palestinian_citizens_of_israel: Target (moderate/constrained) - formal citizenship, structural inequality
 *   - palestinians_under_occupation: Primary target (powerless/trapped) - military law, no political rights
 *   - palestinian_refugees: Target outside the polity (powerless/trapped) - denied return
 *   - post_zionist_scholars: Analytical observer (analytical/analytical) - archival critique of the founding narrative
 *   - external_patron_states: Inter-institutional patron (institutional/mobile) - arms, aid, diplomatic cover
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(jewish_sovereignty_palestine__post_zionist_reading, 0.68).
domain_priors:suppression_score(jewish_sovereignty_palestine__post_zionist_reading, 0.76).
domain_priors:theater_ratio(jewish_sovereignty_palestine__post_zionist_reading, 0.48).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(jewish_sovereignty_palestine__post_zionist_reading, extractiveness, 0.68).
narrative_ontology:constraint_metric(jewish_sovereignty_palestine__post_zionist_reading, suppression_requirement, 0.76).
narrative_ontology:constraint_metric(jewish_sovereignty_palestine__post_zionist_reading, theater_ratio, 0.48).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(jewish_sovereignty_palestine__post_zionist_reading, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(jewish_sovereignty_palestine__post_zionist_reading, resistance, 0.62).

% --- Constraint claim ---
narrative_ontology:constraint_claim(jewish_sovereignty_palestine__post_zionist_reading, tangled_rope).
narrative_ontology:human_readable(jewish_sovereignty_palestine__post_zionist_reading, "Israeli Ethnic-National State Framework (Post-Zionist Reading)").
narrative_ontology:topic_domain(jewish_sovereignty_palestine__post_zionist_reading, "political/nationalism/postcolonial").

domain_priors:requires_active_enforcement(jewish_sovereignty_palestine__post_zionist_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(jewish_sovereignty_palestine__post_zionist_reading, '5230fed8-7c78-4f0d-8eb2-0265b7636de9').
narrative_ontology:cs_kernel_codification('5230fed8-7c78-4f0d-8eb2-0265b7636de9', fixed_text).
narrative_ontology:cs_authority_grounding('5230fed8-7c78-4f0d-8eb2-0265b7636de9', extraction).
narrative_ontology:cs_interpretation_layer_present('5230fed8-7c78-4f0d-8eb2-0265b7636de9').
narrative_ontology:cs_reading_relation('5230fed8-7c78-4f0d-8eb2-0265b7636de9', jewish_sovereignty_palestine__liberal_nationalist_reading, coexists_with).
narrative_ontology:cs_reading_relation('5230fed8-7c78-4f0d-8eb2-0265b7636de9', jewish_sovereignty_palestine__settler_colonial_reading, influences).
narrative_ontology:cs_reading_relation('5230fed8-7c78-4f0d-8eb2-0265b7636de9', jewish_sovereignty_palestine__religious_zionist_reading, forecloses).
narrative_ontology:cs_reading_relation('5230fed8-7c78-4f0d-8eb2-0265b7636de9', jewish_sovereignty_palestine__cultural_zionist_reading, coexists_with).
narrative_ontology:cs_axiom('5230fed8-7c78-4f0d-8eb2-0265b7636de9', foundational, equal_citizenship_overrides_ethnic_state_privilege).
narrative_ontology:cs_axiom_status(equal_citizenship_overrides_ethnic_state_privilege, holdable).
narrative_ontology:cs_axiom_grounding('5230fed8-7c78-4f0d-8eb2-0265b7636de9', equal_citizenship_overrides_ethnic_state_privilege, deontological).
narrative_ontology:cs_axiom('5230fed8-7c78-4f0d-8eb2-0265b7636de9', secondary, refuge_function_separable_from_ethnic_sovereignty).
narrative_ontology:cs_axiom_status(refuge_function_separable_from_ethnic_sovereignty, holdable).
narrative_ontology:cs_axiom_grounding('5230fed8-7c78-4f0d-8eb2-0265b7636de9', refuge_function_separable_from_ethnic_sovereignty, empirically_contingent).
narrative_ontology:cs_reference_frame('5230fed8-7c78-4f0d-8eb2-0265b7636de9', civic_equality_framework).
narrative_ontology:cs_drift_state('5230fed8-7c78-4f0d-8eb2-0265b7636de9', post_nation_state_law_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('5230fed8-7c78-4f0d-8eb2-0265b7636de9', '').
narrative_ontology:cs_kernel_id(jewish_sovereignty_palestine__post_zionist_reading, jewish_sovereignty_palestine).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(jewish_sovereignty_palestine__post_zionist_reading, jewish_israeli_citizens).
narrative_ontology:constraint_beneficiary(jewish_sovereignty_palestine__post_zionist_reading, jewish_immigrant_returnees).
narrative_ontology:constraint_victim(jewish_sovereignty_palestine__post_zionist_reading, palestinian_citizens_of_israel).
narrative_ontology:constraint_victim(jewish_sovereignty_palestine__post_zionist_reading, palestinians_under_occupation).
narrative_ontology:constraint_victim(jewish_sovereignty_palestine__post_zionist_reading, palestinian_refugees).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(jewish_sovereignty_palestine__post_zionist_reading, religious_zionist_settler_movement).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the Law of Return, the land registry, budget allocation, and military government over the occupied territories. Declares the state both Jewish and democratic, and enforces demographic priorities through planning law, admissions committees, and residency rules. Its continuity depends on maintaining a Jewish majority; coalition politics make de-ethnicization a constitutional rupture rather than an ordinary policy change.
narrative_ontology:constraint_stakeholder(jewish_sovereignty_palestine__post_zionist_reading, israeli_state_institutions, agenda_setter,
    institutional, generational, constrained, national).

% Holds a large share of the land in trust for Jewish settlement only and finances land acquisition and afforestation. Its charter makes leasing to non-Jews structurally difficult. It shapes the land asymmetry the framework rests on, and it answers to a narrow membership rather than to the general population.
narrative_ontology:constraint_stakeholder(jewish_sovereignty_palestine__post_zionist_reading, jewish_national_fund, agenda_setter,
    organized, generational, constrained, national).

% Builds and defends settlements in the occupied territories, reads the land as divine inheritance, and draws state subsidies, roads, and military protection. Its exit is identity-locked: the settlement project is fused with a messianic self-understanding, so withdrawal is experienced as a religious and personal catastrophe rather than a policy loss.
narrative_ontology:constraint_stakeholder(jewish_sovereignty_palestine__post_zionist_reading, religious_zionist_settler_movement, agenda_setter,
    organized, generational, identity_locked, regional).
narrative_ontology:stakeholder_secondary_role(jewish_sovereignty_palestine__post_zionist_reading, religious_zionist_settler_movement, beneficiary).

% Hold citizenship with automatic immigration rights, preferential land and housing access, and a security apparatus oriented to their protection. Benefits are spread unevenly across this class: Ashkenazi, Mizrahi, Russian-speaking, Ethiopian, and Haredi citizens receive very different shares, but all stand above Palestinians in access to land, residency, and political power. Exit is available: passports, dual citizenship, and emigration make dissent an option rather than a trap.
narrative_ontology:constraint_stakeholder(jewish_sovereignty_palestine__post_zionist_reading, jewish_israeli_citizens, beneficiary,
    organized, biographical, mobile, national).

% Any person recognized as Jewish may immigrate and receive citizenship immediately, with absorption grants and housing support, while Palestinian refugees from the same territory are denied return. The option itself is the benefit, even for those who never exercise it; those who do can leave again if they choose, which makes their position the most mobile in the constraint.
narrative_ontology:constraint_stakeholder(jewish_sovereignty_palestine__post_zionist_reading, jewish_immigrant_returnees, beneficiary,
    moderate, biographical, arbitrage, global).

% About a fifth of the citizenry: they vote, but face land restrictions, unequal budgets, family-unification limits, loyalty conditions, and the Nation-State Law's declaration that national self-determination is exclusively Jewish. Their parties are usually outside governing coalitions. Emigration exists but means abandoning home, family, and national identity; staying means living under a framework that defines them as a demographic problem.
narrative_ontology:constraint_stakeholder(jewish_sovereignty_palestine__post_zionist_reading, palestinian_citizens_of_israel, payer,
    moderate, biographical, constrained, national).

% Live under military law in the West Bank and under blockade and war in Gaza: permits, checkpoints, settlements, land seizures, administrative detention, and no citizenship or political rights in the state that governs them. Movement out is blocked by physical closure and by the absence of a return right, so the only exits are internal displacement or exile without return.
narrative_ontology:constraint_stakeholder(jewish_sovereignty_palestine__post_zionist_reading, palestinians_under_occupation, payer,
    powerless, generational, trapped, regional).

% Descendants of those displaced in 1948 and 1967, living in camps and host states across the region and beyond. Return is denied as a matter of state policy while Jewish return is automatic; their status is inherited across generations. They have no seat at the table where their fate is negotiated and no exit that restores what was lost.
narrative_ontology:constraint_stakeholder(jewish_sovereignty_palestine__post_zionist_reading, palestinian_refugees, payer,
    powerless, generational, trapped, global).

% Read declassified archival material and challenge the founding narrative from inside Israeli academia and diaspora institutions. They document dispossession and the construction of ethnic privilege; they face political attack, funding pressure, and exclusion from official memory while their work circulates internationally.
narrative_ontology:constraint_stakeholder(jewish_sovereignty_palestine__post_zionist_reading, post_zionist_scholars, observer,
    analytical, generational, analytical, global).

% Supply arms, aid, diplomatic cover, and technology. They sustain the framework's military and economic margin while claiming to support a two-state outcome; their own interest is regional influence rather than the ethnic character of the state, so they could change the constraint's terms if they conditioned support. Their exit is mobile: they can shift policy without paying the demographic costs that local actors would.
narrative_ontology:constraint_stakeholder(jewish_sovereignty_palestine__post_zionist_reading, external_patron_states, agenda_setter,
    institutional, generational, mobile, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(jewish_sovereignty_palestine__post_zionist_reading, jewish_israeli_citizens).
narrative_ontology:fixing_cost_class(jewish_sovereignty_palestine__post_zionist_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides shelter and collective self-determination for a historically persecuted people, and coordinates immigration absorption, language revival, defense, and a welfare state across a national territory.
% TRANSFER_FUNCTION: Moves land, water, residency rights, budgetary resources, and political demography from Palestinians toward Jewish citizens and immigrants: land held in trust for Jews, citizenship for returnees versus denial for refugees, security spending and settlement subsidies drawn from the general budget, and a demographically managed electorate.
% ABSENT_VOICES: Palestinian refugees denied return, the occupied population with no political rights, and Palestinian citizens whose parties are excluded from coalition arithmetic. They would argue for return, equal citizenship, and a binational or de-Zionized state; the framework keeps them outside the room where its character is decided. Post-Zionist scholars speak partly for them but from a seat inside the academy.
% DISAPPEARANCE_RATIONALE: If the ethnic-national framework vanished overnight, the Law of Return, land tenure, immigration policy, budget priorities, and the regional alliance structure would reorganize within years: citizenship would become civic, a single or binational state would emerge with a Palestinian majority or parity, and normalization with the region would accelerate. The state's infrastructure would remain, but the distributional logic that decides who may live where would invert.
% FOUNDING_PROBLEM: The persecution and statelessness of Jews, culminating in the Holocaust, together with the project of national revival after two millennia of dispersion.
% FOUNDING_PROBLEM_CORROBORATION: Holocaust historians and antisemitism researchers attest that the founding problem was real and that Jewish insecurity persists. Post-Zionist and Palestinian historians working from declassified Israeli archives attest that the response transformed the problem into an ethnic-dominance regime; B'Tselem, Human Rights Watch, and Amnesty International (2021-2022) document the resulting system from outside the beneficiary set. The state's own account is attested mainly by its beneficiaries.
narrative_ontology:disappearance_verdict(jewish_sovereignty_palestine__post_zionist_reading, world_rearranges).
narrative_ontology:founding_problem_status(jewish_sovereignty_palestine__post_zionist_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(jewish_sovereignty_palestine__post_zionist_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(jewish_sovereignty_palestine__post_zionist_reading, 'none', 1).
narrative_ontology:epsilon_provenance(jewish_sovereignty_palestine__post_zionist_reading, 0.68, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(jewish_sovereignty_palestine__post_zionist_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(jewish_sovereignty_palestine__post_zionist_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(jewish_sovereignty_palestine__post_zionist_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.68: high because land, residency, and immigration rights are allocated by ethnic category, but not maximal because the state also delivers real services and a refuge function to its beneficiaries. Suppression is 0.76: military law governs the occupied population, blockade and war govern Gaza, and inside the state family unification, planning committees, and the Nation-State Law narrow alternatives for Palestinian citizens. Theater is 0.48: the self-presentation as 'the only democracy in the Middle East' and the peace-process diplomacy coexist with permanent non-citizenship for millions, so performative and functional activity are close to balanced. Accessibility collapse is 0.60: Jewish citizens have exit, Palestinian citizens have costly exit, and the occupied and refugees are structurally trapped. Resistance is 0.62, from Palestinians, post-Zionist scholarship, human-rights organizations, and international legal institutions. The temporal series runs on one shared grid of six points (1948, 1967, 1987, 2000, 2010, 2024); every tracked metric is authored at every point.
 *
 * PERSPECTIVAL GAP:
 *   From the agenda-setter seat, the framework is coordination: refuge, nation-building, defense. From the beneficiary seat, it distributes real goods (land, security, belonging) that would be hard to reproduce. From the payer seats, the same structure is enforced disadvantage: legal categories that decide who can return, where one may live, and who is a demographic threat. The engine computes per-seat classifications; the reading's claim that the framework is extractive is a claim about how the payer seats experience it, not a denial that the beneficiary seats experience coordination.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries (Jewish citizens, returnees) receive low d: the constraint subsidizes their access to land, residency, and protection. Victims receive high d: Palestinian citizens (constrained exit, so nearer the target end), the occupied population and refugees (trapped, so at the full-target end). The state institutions and the Jewish National Fund are agenda setters rather than beneficiaries in the technical sense: they administer the constraint but are not listed in the beneficiary arrays. External patrons are mobile agenda setters: their d is near neutral because they can shift policy at low cost to themselves.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem was refuge from persecution. The post-Zionist reading argues that the mandate has outlived its function because a civic state could protect Jewish safety while extending equality, and because the framework's persistence is increasingly maintained by theater and inertia. But antisemitism persists and the security claims are not mere theater, so the mandate's status is contested rather than dead. The claimed type is tangled_rope precisely because the coordination function is real: calling it a pure snare would mislabel a genuine refuge arrangement as mere extraction, while calling it a rope would ignore the ethnic transfer. Declaring identity_coordination as the coordination type is itself contested: identity narratives are a common cover story, which is why the metrics are authored independently of the claim.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the structural disagreement between the post-Zionist reading and its four sibling readings located?',
    'Compare the structural elements of each reading: this reading disputes the legitimacy of ethnic state privilege while accepting the historical refuge claim; the religious reading disputes the secular basis; the settler-colonial reading disputes the intent-level narrative; the liberal nationalist reading disputes the claim that self-determination requires ethnic neutrality; the cultural reading disputes the necessity of sovereignty.',
    'The location of the disagreement determines whether the readings are foreclosing, coexisting, or influencing; it changes the family classification but not this reading''s own extractiveness.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'This constraint is one reading (post_zionist) of kernel jewish_sovereignty_palestine; siblings are liberal_nationalist, settler_colonial, religious_zionist, cultural_zionist. The disagreement is located on the legitimacy of ethnic state privilege, not on the historical connection or the refuge need.').

omega_variable(
    refuge_security_separability,
    'Can Jewish safety and collective self-determination be secured in a de-ethnicized or binational state, or does demographic majority remain a structural requirement?',
    'Counterfactual and comparative evidence from other national minorities, plus the trajectory of antisemitism and regional conflict; the reading''s own claim is that the refuge function is separable.',
    'If inseparable, the framework carries a genuine natural constraint component and the tangled_rope claim should shift toward rope; if separable, the disadvantage is contingent and de-Zionization is feasible.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(refuge_security_separability, empirical, 'Whether the refuge function is separable from ethnic sovereignty.').

omega_variable(
    beneficiary_incidence,
    'Do the gains accrue to Jewish citizens as a class, or concentrate in particular strata (settler movement, religious nationalists, security industries, wealthy households)?',
    'Distributional data on land ownership, housing subsidies, budget transfers, and wage differentials within Jewish society, plus comparison with Palestinian losses.',
    'Concentration would make the constraint look more like a snare captured by a narrow coalition; broad incidence supports the tangled_rope reading. It also changes which stakeholder should carry gain_flow.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(beneficiary_incidence, empirical, 'Whether the extraction is captured by a narrow coalition or spread across the beneficiary class.').

omega_variable(
    demographic_naturalness,
    'Is the ethnic-majority requirement a natural fact of national self-determination or a constructed constraint sustained by law and force?',
    'Examine how majorities have been produced: immigration law, land law, war, and expulsions; compare with other states that have moved from ethnic to civic definitions.',
    'If natural, the framework has a natural-law component and disadvantage is partly the price of self-determination; if constructed, the disadvantage is contingent and reversible in principle.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(demographic_naturalness, conceptual, 'Whether the demographic requirement is natural or constructed.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(jewish_sovereignty_palestine__post_zionist_reading, 0, 76).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(jewi_tr_t0, jewish_sovereignty_palestine__post_zionist_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement(jewi_tr_t19, jewish_sovereignty_palestine__post_zionist_reading, theater_ratio, 19, 0.28).
narrative_ontology:measurement(jewi_tr_t39, jewish_sovereignty_palestine__post_zionist_reading, theater_ratio, 39, 0.36).
narrative_ontology:measurement(jewi_tr_t52, jewish_sovereignty_palestine__post_zionist_reading, theater_ratio, 52, 0.42).
narrative_ontology:measurement(jewi_tr_t62, jewish_sovereignty_palestine__post_zionist_reading, theater_ratio, 62, 0.45).
narrative_ontology:measurement(jewi_tr_t76, jewish_sovereignty_palestine__post_zionist_reading, theater_ratio, 76, 0.48).

% Extraction over time
narrative_ontology:measurement(jewi_be_t0, jewish_sovereignty_palestine__post_zionist_reading, base_extractiveness, 0, 0.5).
narrative_ontology:measurement(jewi_be_t19, jewish_sovereignty_palestine__post_zionist_reading, base_extractiveness, 19, 0.58).
narrative_ontology:measurement(jewi_be_t39, jewish_sovereignty_palestine__post_zionist_reading, base_extractiveness, 39, 0.6).
narrative_ontology:measurement(jewi_be_t52, jewish_sovereignty_palestine__post_zionist_reading, base_extractiveness, 52, 0.62).
narrative_ontology:measurement(jewi_be_t62, jewish_sovereignty_palestine__post_zionist_reading, base_extractiveness, 62, 0.65).
narrative_ontology:measurement(jewi_be_t76, jewish_sovereignty_palestine__post_zionist_reading, base_extractiveness, 76, 0.68).

% Suppression requirement over time
narrative_ontology:measurement(jewi_su_t0, jewish_sovereignty_palestine__post_zionist_reading, suppression_requirement, 0, 0.6).
narrative_ontology:measurement(jewi_su_t19, jewish_sovereignty_palestine__post_zionist_reading, suppression_requirement, 19, 0.66).
narrative_ontology:measurement(jewi_su_t39, jewish_sovereignty_palestine__post_zionist_reading, suppression_requirement, 39, 0.68).
narrative_ontology:measurement(jewi_su_t52, jewish_sovereignty_palestine__post_zionist_reading, suppression_requirement, 52, 0.64).
narrative_ontology:measurement(jewi_su_t62, jewish_sovereignty_palestine__post_zionist_reading, suppression_requirement, 62, 0.72).
narrative_ontology:measurement(jewi_su_t76, jewish_sovereignty_palestine__post_zionist_reading, suppression_requirement, 76, 0.76).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(jewish_sovereignty_palestine__post_zionist_reading, identity_coordination).
narrative_ontology:affects_constraint(jewish_sovereignty_palestine__post_zionist_reading, jewish_sovereignty_palestine__liberal_nationalist_reading).
narrative_ontology:affects_constraint(jewish_sovereignty_palestine__post_zionist_reading, jewish_sovereignty_palestine__settler_colonial_reading).
narrative_ontology:affects_constraint(jewish_sovereignty_palestine__post_zionist_reading, jewish_sovereignty_palestine__religious_zionist_reading).
narrative_ontology:affects_constraint(jewish_sovereignty_palestine__post_zionist_reading, jewish_sovereignty_palestine__cultural_zionist_reading).

% DUAL FORMULATION NOTE:
% The kernel jewish_sovereignty_palestine decomposes into five structurally distinct readings, each with its own extractiveness and beneficiary/victim structure: religious_zionist (divine mandate), liberal_nationalist (collective self-determination), post_zionist (ethnic framework obstructs civic equality), settler_colonial (displacement regime), cultural_zionist (cultural renaissance without sovereignty). This story is the post-Zionist reading; its links to the siblings are family edges, not identity claims.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
