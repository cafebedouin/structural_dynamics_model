% ============================================================================
% CONSTRAINT STORY: territorial_legitimacy_dual__palestinian_autochthony_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_territorial_legitimacy_dual__palestinian_autochthony_reading, []).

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
 *   constraint_id: territorial_legitimacy_dual__palestinian_autochthony_reading
 *   human_readable: Territorial Sovereignty over Historic Palestine as Read from Palestinian Autochthony and Right of Return
 *   domain: political/international_relations/territorial_sovereignty
 *
 * SUMMARY:
 *   This constraint is the Palestinian autochthony reading of territorial
 *   legitimacy over historic Palestine. From this seat, the arrangement's
 *   legitimacy is not grounded in refuge, partition, or negotiated
 *   recognition but in continuous habitation and in the unresolved
 *   consequences of 1948 displacement: an individual right of return that no
 *   agreement has extinguished. The reading treats the territorial reduction
 *   of Palestinian-held land as severe deprivation rather than compromise,
 *   contests the legitimacy of the Israeli state as currently constituted,
 *   and treats return as non-negotiable. The story measures the standing
 *   sovereignty-and-displacement arrangement as this reading experiences it,
 *   not the arrangement the reading would put in its place: extractiveness is
 *   high because the reading attributes the continuing statelessness of
 *   millions to an enforced transfer, and suppression is high because
 *   borders, residency law, and military government actively maintain that
 *   transfer. The theater ratio is moderate because humanitarian and legal
 *   frameworks perform a real welfare function while leaving the transfer in
 *   place.
 *
 * KEY AGENTS:
 *   - israeli_state_institutions: agenda setter and primary beneficiary (institutional/arbitrage) - administers borders, land registry, and military control
 *   - jewish_citizenry: beneficiary (organized/mobile) - receives security, citizenship, and immigration rights
 *   - palestinian_refugees: primary target (powerless/trapped) - displaced descendants holding inaccessible title
 *   - internally_displaced_palestinians: target (powerless/trapped) - barred from former villages inside the state
 *   - west_bank_and_gaza_palestinians: target (powerless/trapped) - bear occupation, closure, and war
 *   - palestinian_authority: constrained administrator (organized/constrained) - limited civil governance, revenue-dependent
 *   - unrwa_and_humanitarian_agencies: analytical observer (organized/constrained) - maintains refugee registration and services
 *   - third_state_mediators: analytical observer (institutional/analytical) - broker and fund while declining enforcement
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(territorial_legitimacy_dual__palestinian_autochthony_reading, 0.82).
domain_priors:suppression_score(territorial_legitimacy_dual__palestinian_autochthony_reading, 0.78).
domain_priors:theater_ratio(territorial_legitimacy_dual__palestinian_autochthony_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(territorial_legitimacy_dual__palestinian_autochthony_reading, extractiveness, 0.82).
narrative_ontology:constraint_metric(territorial_legitimacy_dual__palestinian_autochthony_reading, suppression_requirement, 0.78).
narrative_ontology:constraint_metric(territorial_legitimacy_dual__palestinian_autochthony_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(territorial_legitimacy_dual__palestinian_autochthony_reading, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(territorial_legitimacy_dual__palestinian_autochthony_reading, resistance, 0.72).

% --- Constraint claim ---
narrative_ontology:constraint_claim(territorial_legitimacy_dual__palestinian_autochthony_reading, tangled_rope).
narrative_ontology:human_readable(territorial_legitimacy_dual__palestinian_autochthony_reading, "Territorial Sovereignty over Historic Palestine as Read from Palestinian Autochthony and Right of Return").
narrative_ontology:topic_domain(territorial_legitimacy_dual__palestinian_autochthony_reading, "political/international_relations/territorial_sovereignty").

domain_priors:requires_active_enforcement(territorial_legitimacy_dual__palestinian_autochthony_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(territorial_legitimacy_dual__palestinian_autochthony_reading, 'a563554a-29cf-4026-8e02-40d85fa9a110').
narrative_ontology:cs_kernel_codification('a563554a-29cf-4026-8e02-40d85fa9a110', distributed).
narrative_ontology:cs_authority_grounding('a563554a-29cf-4026-8e02-40d85fa9a110', distributed).
narrative_ontology:cs_reading_relation('a563554a-29cf-4026-8e02-40d85fa9a110', territorial_legitimacy_dual__zionist_refuge_reading, coexists_with).
narrative_ontology:cs_reading_relation('a563554a-29cf-4026-8e02-40d85fa9a110', territorial_legitimacy_dual__two_state_coexistence_reading, influences).
narrative_ontology:cs_axiom('a563554a-29cf-4026-8e02-40d85fa9a110', foundational, return_right_inalienable).
narrative_ontology:cs_axiom_status(return_right_inalienable, holdable).
narrative_ontology:cs_axiom_grounding('a563554a-29cf-4026-8e02-40d85fa9a110', return_right_inalienable, deontological).
narrative_ontology:cs_axiom('a563554a-29cf-4026-8e02-40d85fa9a110', foundational, continuous_habitation_grounds_title).
narrative_ontology:cs_axiom_status(continuous_habitation_grounds_title, holdable).
narrative_ontology:cs_axiom_grounding('a563554a-29cf-4026-8e02-40d85fa9a110', continuous_habitation_grounds_title, empirically_contingent).
narrative_ontology:cs_axiom('a563554a-29cf-4026-8e02-40d85fa9a110', secondary, territorial_compensation_cannot_extinguish_return).
narrative_ontology:cs_axiom_status(territorial_compensation_cannot_extinguish_return, holdable).
narrative_ontology:cs_axiom_grounding('a563554a-29cf-4026-8e02-40d85fa9a110', territorial_compensation_cannot_extinguish_return, deontological).
narrative_ontology:cs_reference_frame('a563554a-29cf-4026-8e02-40d85fa9a110', continuous_habitation_and_return_right).
narrative_ontology:cs_drift_state('a563554a-29cf-4026-8e02-40d85fa9a110', post_oslo_contemporary, gap(repudiation_pressure, substantial, true)).
narrative_ontology:cs_created_at('a563554a-29cf-4026-8e02-40d85fa9a110', '').
narrative_ontology:cs_kernel_id(territorial_legitimacy_dual__palestinian_autochthony_reading, territorial_legitimacy_dual).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(territorial_legitimacy_dual__palestinian_autochthony_reading, israeli_state_institutions).
narrative_ontology:constraint_beneficiary(territorial_legitimacy_dual__palestinian_autochthony_reading, jewish_citizenry).
narrative_ontology:constraint_victim(territorial_legitimacy_dual__palestinian_autochthony_reading, palestinian_refugees).
narrative_ontology:constraint_victim(territorial_legitimacy_dual__palestinian_autochthony_reading, internally_displaced_palestinians).
narrative_ontology:constraint_victim(territorial_legitimacy_dual__palestinian_autochthony_reading, west_bank_and_gaza_palestinians).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(territorial_legitimacy_dual__palestinian_autochthony_reading, palestinian_authority).
narrative_ontology:constraint_vindicates(territorial_legitimacy_dual__palestinian_autochthony_reading, indigenous_land_title).
narrative_ontology:constraint_vindicates(territorial_legitimacy_dual__palestinian_autochthony_reading, right_of_return_principle).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administer the territorial, legal, and military apparatus that controls borders, land registry, residency, and the terms of return. Enforce the arrangement through military government, planning law, and diplomatic strategy. Have broad room to maneuver across legal, diplomatic, and security venues; the return claim is processed as a security and sovereignty question rather than as a property claim.
narrative_ontology:constraint_stakeholder(territorial_legitimacy_dual__palestinian_autochthony_reading, israeli_state_institutions, agenda_setter,
    institutional, generational, arbitrage, national).

% Collect the security, demographic, and material benefits of a sovereign national home, including immigration absorption and citizenship. Carry obligations such as military service and taxation, but hold the option to leave and be received elsewhere as a recognized nationality. Are politically divided about borders and about Palestinian rights.
narrative_ontology:constraint_stakeholder(territorial_legitimacy_dual__palestinian_autochthony_reading, jewish_citizenry, beneficiary,
    organized, generational, mobile, national).

% Displaced in 1948 and their descendants, dispersed across Jordan, Lebanon, Syria, Gaza, the West Bank, and diaspora states. Hold registered claims to homes and land they cannot access. Most lack a return option, many lack citizenship in host states, and the status is transmitted across generations. Their claim is voiced through UNGA Resolution 194, the PLO, and refugee organizations, but they are not a party with enforcement power in negotiations.
narrative_ontology:constraint_stakeholder(territorial_legitimacy_dual__palestinian_autochthony_reading, palestinian_refugees, payer,
    powerless, generational, trapped, global).

% Displaced within what became Israel and within the occupied territories in 1948 and 1967. Many hold residency in the state that displaced them while being barred from their former villages and land. Face planning restrictions and precarious legal status; their return is treated as an internal administrative question rather than an international one.
narrative_ontology:constraint_stakeholder(territorial_legitimacy_dual__palestinian_autochthony_reading, internally_displaced_palestinians, payer,
    powerless, generational, trapped, national).

% Live under occupation, closure, settlement expansion, and in Gaza under blockade and recurrent war. Bear the day-to-day costs of the arrangement: land confiscation, movement permits, military law, and economic dependency. Their exits are restricted by physical closure and by the unwillingness of receiving states to absorb them.
narrative_ontology:constraint_stakeholder(territorial_legitimacy_dual__palestinian_autochthony_reading, west_bank_and_gaza_palestinians, payer,
    powerless, biographical, trapped, regional).

% Administers limited civil functions in parts of the West Bank, derives revenue from customs clearance controlled by the enforcing authority, and depends on donor funds. Negotiates on behalf of some Palestinians but holds no sovereignty over borders, return, or settlement. Its mandate is contested among Palestinians and elections have been postponed.
narrative_ontology:constraint_stakeholder(territorial_legitimacy_dual__palestinian_autochthony_reading, palestinian_authority, agenda_setter,
    organized, biographical, constrained, regional).
narrative_ontology:stakeholder_secondary_role(territorial_legitimacy_dual__palestinian_autochthony_reading, palestinian_authority, payer).

% Provide education, health, and relief to registered refugees and maintain the registration records through which refugee status and return claims are documented. Neither collect from the arrangement nor set it; they depend financially on states and face access restrictions. Their continued existence is politically contested by some parties to the arrangement.
narrative_ontology:constraint_stakeholder(territorial_legitimacy_dual__palestinian_autochthony_reading, unrwa_and_humanitarian_agencies, observer,
    organized, generational, constrained, regional).

% States and UN bodies that broker negotiations, fund humanitarian services, and recognize or withhold recognition of sovereignty claims. Have endorsed the two-state framework and refugee rights in successive resolutions while declining to enforce return or to reverse settlement. Their interests include regional stability, alliance commitments, and domestic constituencies.
narrative_ontology:constraint_stakeholder(territorial_legitimacy_dual__palestinian_autochthony_reading, third_state_mediators, observer,
    institutional, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(territorial_legitimacy_dual__palestinian_autochthony_reading, israeli_state_institutions).
narrative_ontology:fixing_cost_class(territorial_legitimacy_dual__palestinian_autochthony_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Operates a state infrastructure that coordinates security, immigration absorption, civil administration, and land allocation for a national population across a contested territory.
% TRANSFER_FUNCTION: Moves land, water, residency rights, and political control from the Palestinian population holding prior habitation and title claims to Israeli state institutions and immigrant-citizen society, and moves the costs of that transfer onto displaced Palestinians who remain stateless or occupied.
% ABSENT_VOICES: Palestinian refugees, who would object to any settlement extinguishing return, are absent as a voting constituency: they are dispersed, mostly stateless, represented only indirectly by the PLO and by registration records, and classified as a deferred final-status issue. Internally displaced Palestinians inside Israel are similarly marginal to negotiations.
% DISAPPEARANCE_RATIONALE: If the sovereignty and border apparatus vanished overnight, land registry and residency controls would cease, return claims would become immediately actionable, and millions of claimants would move or negotiate over property. The regional state system, Jordanian and Lebanese host arrangements, and Israeli society would reorganize around new demographic and security conditions.
% FOUNDING_PROBLEM: Establish a secure national home for Jews after persecution and genocide, and administer a territory that already had a majority population with its own national claims.
% FOUNDING_PROBLEM_CORROBORATION: Israeli state institutions and many Jewish diaspora organizations attest that the refuge problem remains live given continuing antisemitism. Palestinian historians, UNRWA registration records, and UN documentation attest that the 1948 displacement created a new refugee problem the founding design did not address. Neither attestation comes from outside the party that benefits from it; the 1948 displacement record itself is corroborated by declassified Israeli archives, UN mediator reports, and demographic records.
narrative_ontology:disappearance_verdict(territorial_legitimacy_dual__palestinian_autochthony_reading, world_rearranges).
narrative_ontology:founding_problem_status(territorial_legitimacy_dual__palestinian_autochthony_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(territorial_legitimacy_dual__palestinian_autochthony_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(territorial_legitimacy_dual__palestinian_autochthony_reading, 'none', 1).
narrative_ontology:epsilon_provenance(territorial_legitimacy_dual__palestinian_autochthony_reading, 0.82, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(territorial_legitimacy_dual__palestinian_autochthony_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(territorial_legitimacy_dual__palestinian_autochthony_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(territorial_legitimacy_dual__palestinian_autochthony_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The metrics are authored as descriptively true from this reading's position, independently of the claimed type. Extractiveness (0.82 at the interval end) reflects the reading's assessment that land, water, residency, and demographic control flow in one direction while the costs of statelessness and occupation flow in the other. Suppression (0.78) is high because the arrangement is maintained by military government, closure, and denial of return rather than by the consent of those it governs. Theater is moderate (0.45): UNRWA services, legal proceedings, and humanitarian coordination are functional but do not alter the transfer, and the share of activity that is performative rises across the interval. Accessibility collapse (0.60) and resistance (0.72) are both substantial: exits are constrained but not eliminated (Jordanian citizenship for some, diaspora resettlement, legal and diplomatic venues), and the population resists through institutional, legal, and violent means. The measurement series share one time grid (1948, 1967, 1986, 2005, 2024) so no metric is sampled on its own grid. suppression_requirement is tracked because enforcement capacity itself changed across the interval: expulsion and military government, occupation and settlement, the Oslo security arrangement and closure, and the Gaza blockade and recurrent war. The claimed type is tangled_rope: the arrangement coordinates a genuine national-refuge function and simultaneously transfers costs onto a population that pays for it, which is why the engine will compute different types from different seats.
 *
 * PERSPECTIVAL GAP:
 *   From the agenda-setter and beneficiary seats, the arrangement looks like a rope or a mountain: a state protecting a persecuted people, with the Palestinian claim experienced as a security demand rather than a title. From the refugee and occupied seats, the same structure looks like a snare: a coordination story (humanitarian frameworks, negotiations, final-status language) that never reaches their return. The gap is structural, not merely attitudinal: the seats differ in exit options (arbitrage or mobile versus trapped) and in what flows to them. The engine computes each seat's type; this story authors the data that makes the divergence legible.
 *
 * DIRECTIONALITY LOGIC:
 *   israeli_state_institutions administer and enforce the arrangement and collect its sovereign gains: institutional power with arbitrage-grade maneuver, so d should sit near the beneficiary end. jewish_citizenry receives security, citizenship, and immigration rights without administering them: organized power, mobile exit, low d. palestinian_refugees, internally_displaced_palestinians, and west_bank_and_gaza_palestinians bear the costs with powerless standing and trapped exits, so d should sit near the full-target end. palestinian_authority is dual-positioned: it administers limited functions while depending on revenue and permits controlled by the enforcing authority, so its d should sit mid-range, higher than the state's and lower than the refugees'. unrwa_and_humanitarian_agencies and third_state_mediators are analytical seats: neither collect from the transfer nor bear its costs directly, so they sit near the symmetric midpoint.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification problem is whether the sovereignty arrangement is still coordination (refuge and self-determination) or has become extraction wearing a coordination story. The tangled_rope claim keeps both facts visible: the refuge function is real and has beneficiaries, the transfer is real and has victims, and both run through the same institutions. The R5 genealogy records the founding problem's status as contested rather than dead: the refuge problem is attested as live by the beneficiary side, while the refugee problem the arrangement created is attested as live by records outside that side. The mismatch consumer fires only on dead plus world_rearranges, which this story avoids not by assertion but because the parties genuinely dispute the status.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_committer_structure,
    'Where is the disagreement among readings of territorial_legitimacy_dual located, and what would a sibling reading change structurally?',
    'Compare the structural elements of the sibling constraints (title source, victim set, status of return, legitimacy of the present state) as separate epsilon-invariant stories; the disagreement is located in the title-grounding axiom and in the status of return, not in the empirical record of habitation or displacement.',
    'If the disagreement is located in normative axioms rather than empirical claims, no shared classification can adjudicate it and the readings coexist as a kernel; if it is located in empirical claims, the corpus can resolve it with evidence.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_committer_structure, conceptual, 'Committer structure: this is one reading of a contested kernel, not a complete account of the contest.').

omega_variable(
    displacement_ongoing_or_completed,
    'Is the 1948 displacement a completed historical event or an ongoing condition?',
    'Track whether descendants remain stateless, whether property remains inaccessible, and whether return is legally available; a status transmitted across generations indicates an ongoing condition rather than a completed event.',
    'If ongoing, the victim set includes descendants and the extractiveness is current; if completed, the victim set is limited to survivors and the extractiveness is largely historical.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(displacement_ongoing_or_completed, empirical, 'Continuity of the displacement condition across generations.').

omega_variable(
    return_scope_and_feasibility,
    'What does right of return require in practice: demographic return, family reunification, compensation, or a negotiated combination?',
    'Negotiated interpretation of UNGA Resolution 194 (the earliest practicable date), comparative state practice on restitution, and feasibility analysis of absorption capacity; the normative right and the remedy are separable questions.',
    'A maximal reading raises the fixing cost and the beneficiary side''s perceived threat; a remedy-based reading lowers fixing cost and changes the directionality of the beneficiary seats.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(return_scope_and_feasibility, preference, 'Scope of the return remedy; normative, not settled by evidence.').

omega_variable(
    autochthony_evidentiary_basis,
    'How robust is the continuous-habitation record for Palestinian title relative to competing historical claims?',
    'Demographic records, land registry, Ottoman and British Mandate records, archaeological evidence, and comparative indigenous-title doctrine.',
    'If the record is robust, the entitlement axiom rests on firm empirical ground; if contested, the reading''s legitimacy rests more heavily on displacement and return than on habitation.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(autochthony_evidentiary_basis, empirical, 'Evidentiary strength of the continuous-habitation claim.').

omega_variable(
    territorial_reduction_measure,
    'What measure of territorial reduction is the right one: landholding, jurisdiction, population control, or access?',
    'Cross-compare land registry, Area A/B/C jurisdiction, settlement municipal boundaries, and access permits.',
    'Different measures yield different severities of deprivation; the ranking of severity is stable across measures but the magnitude is not.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(territorial_reduction_measure, empirical, 'Which measure of territorial loss the reading should use.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(territorial_legitimacy_dual__palestinian_autochthony_reading, 0, 76).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(terr_tr_t0, territorial_legitimacy_dual__palestinian_autochthony_reading, theater_ratio, 0, 0.1).
narrative_ontology:measurement(terr_tr_t19, territorial_legitimacy_dual__palestinian_autochthony_reading, theater_ratio, 19, 0.2).
narrative_ontology:measurement(terr_tr_t38, territorial_legitimacy_dual__palestinian_autochthony_reading, theater_ratio, 38, 0.32).
narrative_ontology:measurement(terr_tr_t57, territorial_legitimacy_dual__palestinian_autochthony_reading, theater_ratio, 57, 0.44).
narrative_ontology:measurement(terr_tr_t76, territorial_legitimacy_dual__palestinian_autochthony_reading, theater_ratio, 76, 0.45).

% Extraction over time
narrative_ontology:measurement(terr_be_t0, territorial_legitimacy_dual__palestinian_autochthony_reading, base_extractiveness, 0, 0.88).
narrative_ontology:measurement(terr_be_t19, territorial_legitimacy_dual__palestinian_autochthony_reading, base_extractiveness, 19, 0.84).
narrative_ontology:measurement(terr_be_t38, territorial_legitimacy_dual__palestinian_autochthony_reading, base_extractiveness, 38, 0.8).
narrative_ontology:measurement(terr_be_t57, territorial_legitimacy_dual__palestinian_autochthony_reading, base_extractiveness, 57, 0.78).
narrative_ontology:measurement(terr_be_t76, territorial_legitimacy_dual__palestinian_autochthony_reading, base_extractiveness, 76, 0.82).

% Suppression requirement over time
narrative_ontology:measurement(terr_su_t0, territorial_legitimacy_dual__palestinian_autochthony_reading, suppression_requirement, 0, 0.7).
narrative_ontology:measurement(terr_su_t19, territorial_legitimacy_dual__palestinian_autochthony_reading, suppression_requirement, 19, 0.8).
narrative_ontology:measurement(terr_su_t38, territorial_legitimacy_dual__palestinian_autochthony_reading, suppression_requirement, 38, 0.84).
narrative_ontology:measurement(terr_su_t57, territorial_legitimacy_dual__palestinian_autochthony_reading, suppression_requirement, 57, 0.76).
narrative_ontology:measurement(terr_su_t76, territorial_legitimacy_dual__palestinian_autochthony_reading, suppression_requirement, 76, 0.78).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(territorial_legitimacy_dual__palestinian_autochthony_reading, resource_allocation).
narrative_ontology:affects_constraint(territorial_legitimacy_dual__palestinian_autochthony_reading, territorial_legitimacy_dual__zionist_refuge_reading).
narrative_ontology:affects_constraint(territorial_legitimacy_dual__palestinian_autochthony_reading, territorial_legitimacy_dual__two_state_coexistence_reading).

% DUAL FORMULATION NOTE:
% The territorial legitimacy kernel decomposes into three readings with distinct epsilon values. This reading (palestinian autochthony) assesses the standing arrangement as highly extractive from the displaced population. The zionist refuge reading assesses the same arrangement as protective coordination for a persecuted population, with lower epsilon. The two-state coexistence reading assesses it as a contested allocation whose legitimate remedy is mutual recognition within 1967 lines, placing epsilon in between and shifting the victim set toward settlers and occupation. The family is linked because each reading's claim is cited as evidence in the others' debates.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
