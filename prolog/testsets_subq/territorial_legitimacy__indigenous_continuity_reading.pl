% ============================================================================
% CONSTRAINT STORY: territorial_legitimacy__indigenous_continuity_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_territorial_legitimacy__indigenous_continuity_reading, []).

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
 *   constraint_id: territorial_legitimacy__indigenous_continuity_reading
 *   human_readable: Israeli Sovereignty over Historic Palestine (Indigenous-Continuity Reading)
 *   domain: political/international_law/territorial_sovereignty
 *
 * SUMMARY:
 *   The constraint is the territorial legitimacy arrangement established in
 *   1948 and maintained since: sovereign Israeli control over historic
 *   Palestine, military occupation of the West Bank and Gaza, and the
 *   exclusion of 1948 refugees from return. This story instantiates the
 *   indigenous_continuity_reading, one of three declared readings of the
 *   territorial_legitimacy kernel. The reading holds that title derives from
 *   continuous indigenous habitation and anti-colonial self-determination,
 *   that 1948 is the Nakba rather than the partition, that Palestinian
 *   sovereignty extends over all of historic Palestine, and that the right of
 *   return is structurally central rather than a negotiable final-status
 *   item. The claim (snare) and the metrics are authored independently: the
 *   claim states what the reading believes is structurally true, the metrics
 *   state what its analysis finds descriptively true of the arrangement's
 *   operation.
 *
 * KEY AGENTS:
 *   - israeli_state: agenda-setter and primary beneficiary (institutional; arbitrage) â administers and enforces the arrangement
 *   - jewish_israeli_citizens: beneficiary (organized; mobile) â hold land, water, and civil status under the arrangement
 *   - jewish_national_institutions: beneficiary (organized; arbitrage) â hold and allocate land for Jewish use
 *   - united_states_patron: beneficiary and co-agenda-setter (powerful; arbitrage) â funds and shields the arrangement
 *   - palestinian_1948_refugees: primary target (powerless; constrained; excluded from decision) â barred from return
 *   - palestinians_under_occupation: primary target (powerless; trapped) â military government without political membership
 *   - palestinian_citizens_of_israel: secondary target (moderate; constrained) â citizens under a preferential land and budget regime
 *   - united_nations_and_courts: analytical observer (institutional; analytical) â documents and adjudicates without enforcement
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(territorial_legitimacy__indigenous_continuity_reading, 0.82).
domain_priors:suppression_score(territorial_legitimacy__indigenous_continuity_reading, 0.88).
domain_priors:theater_ratio(territorial_legitimacy__indigenous_continuity_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(territorial_legitimacy__indigenous_continuity_reading, extractiveness, 0.82).
narrative_ontology:constraint_metric(territorial_legitimacy__indigenous_continuity_reading, suppression_requirement, 0.88).
narrative_ontology:constraint_metric(territorial_legitimacy__indigenous_continuity_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(territorial_legitimacy__indigenous_continuity_reading, accessibility_collapse, 0.72).
narrative_ontology:constraint_metric(territorial_legitimacy__indigenous_continuity_reading, resistance, 0.78).

% --- Constraint claim ---
narrative_ontology:constraint_claim(territorial_legitimacy__indigenous_continuity_reading, snare).
narrative_ontology:human_readable(territorial_legitimacy__indigenous_continuity_reading, "Israeli Sovereignty over Historic Palestine (Indigenous-Continuity Reading)").
narrative_ontology:topic_domain(territorial_legitimacy__indigenous_continuity_reading, "political/international_law/territorial_sovereignty").

domain_priors:requires_active_enforcement(territorial_legitimacy__indigenous_continuity_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(territorial_legitimacy__indigenous_continuity_reading, '3b08db5c-05be-44e4-94f8-9e8cc2745e31').
narrative_ontology:cs_kernel_codification('3b08db5c-05be-44e4-94f8-9e8cc2745e31', distributed).
narrative_ontology:cs_authority_grounding('3b08db5c-05be-44e4-94f8-9e8cc2745e31', practice).
narrative_ontology:cs_interpretation_layer_present('3b08db5c-05be-44e4-94f8-9e8cc2745e31').
narrative_ontology:cs_reading_relation('3b08db5c-05be-44e4-94f8-9e8cc2745e31', territorial_legitimacy__partition_reading, forecloses).
narrative_ontology:cs_reading_relation('3b08db5c-05be-44e4-94f8-9e8cc2745e31', territorial_legitimacy__security_necessity_reading, influences).
narrative_ontology:cs_axiom('3b08db5c-05be-44e4-94f8-9e8cc2745e31', foundational, continuous_habitation_grounds_territorial_title).
narrative_ontology:cs_axiom_status(continuous_habitation_grounds_territorial_title, holdable).
narrative_ontology:cs_axiom_grounding('3b08db5c-05be-44e4-94f8-9e8cc2745e31', continuous_habitation_grounds_territorial_title, deontological).
narrative_ontology:cs_axiom('3b08db5c-05be-44e4-94f8-9e8cc2745e31', foundational, refugee_return_is_constitutive_of_legitimacy).
narrative_ontology:cs_axiom_status(refugee_return_is_constitutive_of_legitimacy, holdable).
narrative_ontology:cs_axiom_grounding('3b08db5c-05be-44e4-94f8-9e8cc2745e31', refugee_return_is_constitutive_of_legitimacy, conventional).
narrative_ontology:cs_reference_frame('3b08db5c-05be-44e4-94f8-9e8cc2745e31', continuous_indigenous_habitation_baseline).
narrative_ontology:cs_drift_state('3b08db5c-05be-44e4-94f8-9e8cc2745e31', contemporary_post_oslo_order, gap(repudiation_pressure, severe, false)).
narrative_ontology:cs_created_at('3b08db5c-05be-44e4-94f8-9e8cc2745e31', '').
narrative_ontology:cs_kernel_id(territorial_legitimacy__indigenous_continuity_reading, territorial_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(territorial_legitimacy__indigenous_continuity_reading, israeli_state).
narrative_ontology:constraint_beneficiary(territorial_legitimacy__indigenous_continuity_reading, jewish_israeli_citizens).
narrative_ontology:constraint_beneficiary(territorial_legitimacy__indigenous_continuity_reading, jewish_national_institutions).
narrative_ontology:constraint_beneficiary(territorial_legitimacy__indigenous_continuity_reading, united_states_patron).
narrative_ontology:constraint_victim(territorial_legitimacy__indigenous_continuity_reading, palestinian_1948_refugees).
narrative_ontology:constraint_victim(territorial_legitimacy__indigenous_continuity_reading, palestinians_under_occupation).
narrative_ontology:constraint_victim(territorial_legitimacy__indigenous_continuity_reading, palestinian_citizens_of_israel).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the territory and sets the rules governing residency, land, and entry: immigration law admits Jews from anywhere in the world while barring the descendants of those who left; planning and land law allocate most land to Jewish municipalities and settlement. Operates military government in the West Bank, the blockade of Gaza, and the border regime, backed by courts, police, army, and administrative detention. Claims legitimacy from statehood, Jewish self-determination, and security, and receives diplomatic and military support from an external patron. Its own population can emigrate freely; return for the excluded population is barred as a matter of law.
narrative_ontology:constraint_stakeholder(territorial_legitimacy__indigenous_continuity_reading, israeli_state, agenda_setter,
    institutional, generational, arbitrage, national).
narrative_ontology:stakeholder_secondary_role(territorial_legitimacy__indigenous_continuity_reading, israeli_state, beneficiary).

% Hold citizenship with full political rights, the largest share of land and public resources, and access to a developed economy. Immigration law gives them a standing entry right that the excluded population lacks. Many serve in the military that enforces the arrangement; a minority oppose it politically or refuse service. Emigration and second citizenship are open to them in a way that return is not open to refugees.
narrative_ontology:constraint_stakeholder(territorial_legitimacy__indigenous_continuity_reading, jewish_israeli_citizens, beneficiary,
    organized, generational, mobile, national).

% Land and settlement bodies (the Jewish National Fund, World Zionist Organization settlement divisions, diaspora federations) hold or administer land reserved for Jewish use, finance settlement, and lobby governments. They decide allocations without accountability to the Palestinian population affected by them, and their fundraising base is transnational.
narrative_ontology:constraint_stakeholder(territorial_legitimacy__indigenous_continuity_reading, jewish_national_institutions, beneficiary,
    organized, generational, arbitrage, global).

% Supplies military assistance, diplomatic cover including Security Council vetoes, and economic support. Officials describe the relationship in strategic and shared-values terms. It has brokered negotiations without altering the core rules, and its own domestic politics constrain how far it presses the state it supports.
narrative_ontology:constraint_stakeholder(territorial_legitimacy__indigenous_continuity_reading, united_states_patron, beneficiary,
    powerful, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(territorial_legitimacy__indigenous_continuity_reading, united_states_patron, agenda_setter).

% Descendants of the roughly three-quarters of a million people displaced in 1948-49, registered with UNRWA and dispersed across Gaza, the West Bank, Jordan, Lebanon, Syria, and elsewhere. They hold property records in what is now Israel and are barred from return by immigration law. Some are citizens of host states; many in camps are not. They can move among host countries in some cases but cannot go home, and they are not party to the negotiations that decide their status.
narrative_ontology:constraint_stakeholder(territorial_legitimacy__indigenous_continuity_reading, palestinian_1948_refugees, payer,
    powerless, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(territorial_legitimacy__indigenous_continuity_reading, palestinian_1948_refugees, excluded).

% Live in the West Bank and Gaza under military occupation: checkpoints, permits, home demolition, settlement expansion, detention without charge, and in Gaza blockade and repeated military campaigns. They have no vote in the state that controls their lives, little freedom of movement, and a labor market shaped by the permit regime. They protest, petition courts, and have organized armed resistance.
narrative_ontology:constraint_stakeholder(territorial_legitimacy__indigenous_continuity_reading, palestinians_under_occupation, payer,
    powerless, biographical, trapped, regional).

% Hold Israeli citizenship and the vote but live under land, planning, and budget rules that favor Jewish municipalities, with the state's character defined as Jewish and democratic. Communities were internally displaced in 1948 and many villages remain unrecognized. Exit to a host state is possible but costly; changing the arrangement from within has repeatedly failed.
narrative_ontology:constraint_stakeholder(territorial_legitimacy__indigenous_continuity_reading, palestinian_citizens_of_israel, payer,
    moderate, biographical, constrained, national).

% General Assembly committees, UNRWA, treaty bodies, the International Court of Justice (the 2004 advisory opinion on the wall and the 2024 opinion finding the occupation unlawful), the ICC, and human rights organizations document and adjudicate the claims. They issue opinions and resolutions that the arrangement's administrators do not treat as binding, and their authority depends on states that fund and selectively follow them.
narrative_ontology:constraint_stakeholder(territorial_legitimacy__indigenous_continuity_reading, united_nations_and_courts, observer,
    institutional, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(territorial_legitimacy__indigenous_continuity_reading, israeli_state).
narrative_ontology:fixing_cost_class(territorial_legitimacy__indigenous_continuity_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Administers a territory and a population: maintains public services, infrastructure, a legal order, defense, and a national project of refuge for Jews. Within this reading's account, the genuine coordination is the government of people on a shared territory; the exclusion of the indigenous population is not required by that coordination.
% TRANSFER_FUNCTION: Moves land, water, and political rights from the Palestinian Arab population (refugees, occupied residents, and citizens) toward the Israeli state, Jewish citizens, and settlement institutions, through expropriation, residency and immigration law, military rule, and the denial of return.
% ABSENT_VOICES: Palestinian refugees, who have no vote on the arrangement and no standing in the institutions that decide it; Bedouin communities in the Negev whose villages lack statutory recognition; and the non-Zionist Jewish critics marginalized inside the founding institutions. The refugees would object that self-determination for one people was enacted as dispossession of another.
% DISAPPEARANCE_RATIONALE: If the arrangement vanished overnight, sovereignty, land registries, water rights, and citizenship would all be renegotiated: return would become possible, restitution claims would be adjudicated, and a new constitutional order would have to be built. This reading holds the world would rearrange; the security-necessity reading holds the disappearance would produce chaos and violence. The dispute is about consequences, not about whether arrangements depend on the constraint.
% FOUNDING_PROBLEM: Refuge and self-determination for Jews fleeing persecution and genocide in Europe, and the collapse of the Ottoman and British Mandate orders that left no agreed sovereign in Palestine.
% FOUNDING_PROBLEM_CORROBORATION: The Israeli state and its historians attest the refuge and self-determination problem as the founding and still-live motive, citing antisemitism and regional hostility. Palestinian historians, UNRWA records, and Israeli 'New Historian' work in declassified archives (Plan Dalet documentation, IDF files, expropriation records) attest that dispossession was a component of the founding rather than an accident; UN General Assembly Resolution 194 and its repeated reaffirmation corroborate the refugees' standing claim. No party attests the founding account of the other without qualification.
narrative_ontology:disappearance_verdict(territorial_legitimacy__indigenous_continuity_reading, world_rearranges).
narrative_ontology:founding_problem_status(territorial_legitimacy__indigenous_continuity_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(territorial_legitimacy__indigenous_continuity_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(territorial_legitimacy__indigenous_continuity_reading, 'none', 1).
narrative_ontology:epsilon_provenance(territorial_legitimacy__indigenous_continuity_reading, 0.82, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(territorial_legitimacy__indigenous_continuity_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(territorial_legitimacy__indigenous_continuity_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(territorial_legitimacy__indigenous_continuity_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness 0.82: land, water, residency, and political rights flow in one direction and are sustained by law rather than consent. Suppression 0.88: military government, permits, administrative detention, blockade, and the denial of return are enforcement machinery, not incidental friction. Theater 0.45: real administration coexists with performative layers (negotiation rounds, declarations of democratic character, resolutions without enforcement), so the performative share is substantial but not dominant. Accessibility collapse 0.72: alternatives for the excluded population are largely closed but not completely (legal fora, host-state citizenship, diaspora institutions). Resistance 0.78: sustained civil, legal, and armed resistance across the interval. The measurement series runs on a single shared grid (0, 15, 30, 45, 60, 76) so every metric is authored at every examined time point; the Oslo-era dip in suppression and extractiveness is followed by renewed increase.
 *
 * PERSPECTIVAL GAP:
 *   From the state's seat the arrangement is a lawful sovereign order defended in security terms and administering services. From the refugee seat it is a structure that bars return by law while admitting others by law. From the Palestinian citizen's seat it is a state that grants the vote but defines itself as belonging to another people. From the occupied seat it is a military government without political membership. The engine computes these divergences from the structural data; the reading's claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   israeli_state and jewish_israeli_citizens sit near the beneficiary end: the arrangement allocates land, water, and status to them, and their exit options are wide (emigration, arbitrage). Settlement institutions collect without administering. The United States patron collects strategic and domestic-political value while underwriting enforcement. palestinian_1948_refugees, palestinians_under_occupation, and palestinian_citizens_of_israel sit near the target end: they bear the costs and their exit options are narrow to nonexistent, since return is barred and leaving the territory is not leaving the constraint. No overrides are needed because the beneficiary/victim declarations and exit options already distinguish the seats.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is snare versus tangled_rope. The arrangement does provide genuine coordination (civil administration, a refuge, governance); this reading holds that the coordination does not require the exclusion of the indigenous population, so the extraction is separable and the type is snare. If return and equal citizenship could be implemented while the administrative coordination persisted, separability is established; if the state's function is inseparable from a Jewish demographic majority, coordination and extraction are fused and tangled_rope is correct. The reading claims snare; the engine measures the authored structure. The founding-problem/disappearance pair (contested / world_rearranges) records that the refuge problem and the dispossession are disputed rather than settled.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_identity,
    'Which reading of the territorial_legitimacy kernel does this constraint instantiate, and what would the sibling readings change?',
    'Cross-reading comparison within the constraint family: partition_reading and security_necessity_reading, each with its own epsilon over the same kernel.',
    'If the readings differed only in justification, they would share beneficiary and victim structure; they do not. The reading determines who counts as beneficiary and who as victim, not merely how the arrangement is defended.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_identity, conceptual, 'This is the indigenous_continuity_reading: title from continuous habitation and anti-colonial self-determination, with 1948 read as Nakba.').

omega_variable(
    disagreement_location,
    'Where exactly do the readings disagree: the source of title, the status of 1948, or the standing of refugees?',
    'Compare each reading''s axioms and reference frames; the disagreement is over whether habitation or recognized statehood grounds title, and whether return is constitutive of legitimacy.',
    'If the disagreement were merely about borders, the readings would share a beneficiary set; because it concerns the state''s legitimacy, the beneficiary and victim sets invert across readings.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(disagreement_location, conceptual, 'The disagreement is located in the title''s source and in the status of 1948 refugees.').

omega_variable(
    refugee_return_scope,
    'What is the operational scope of the right of return: the 1948 refugees only, their descendants, or a negotiated subset?',
    'Legal interpretation of General Assembly Resolution 194 and refugee law, comparative restitution practice, and negotiated settlement.',
    'A narrow scope would reduce the demographic magnitude of the remedy and shift the extraction measure; a broad scope makes return structurally central, as this reading holds.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(refugee_return_scope, preference, 'The scope of return is under-determined by the legal sources.').

omega_variable(
    habitation_vs_effective_control,
    'Does international law give title priority to continuous habitation or to effective control and recognition?',
    'Compare the 2024 ICJ advisory opinion, the uti possidetis literature, and restitution case law; doctrine is under-determined on the priority.',
    'If effective control governs, the arrangement''s persistence tends to consolidate title and the extraction measure is ''legal but unjust''; if habitation governs, the arrangement has no title at all.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(habitation_vs_effective_control, conceptual, 'The doctrinal priority between habitation and effective control.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(territorial_legitimacy__indigenous_continuity_reading, 0, 76).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(terr_tr_t0, territorial_legitimacy__indigenous_continuity_reading, theater_ratio, 0, 0.12).
narrative_ontology:measurement(terr_tr_t15, territorial_legitimacy__indigenous_continuity_reading, theater_ratio, 15, 0.2).
narrative_ontology:measurement(terr_tr_t30, territorial_legitimacy__indigenous_continuity_reading, theater_ratio, 30, 0.3).
narrative_ontology:measurement(terr_tr_t45, territorial_legitimacy__indigenous_continuity_reading, theater_ratio, 45, 0.38).
narrative_ontology:measurement(terr_tr_t60, territorial_legitimacy__indigenous_continuity_reading, theater_ratio, 60, 0.42).
narrative_ontology:measurement(terr_tr_t76, territorial_legitimacy__indigenous_continuity_reading, theater_ratio, 76, 0.45).

% Extraction over time
narrative_ontology:measurement(terr_be_t0, territorial_legitimacy__indigenous_continuity_reading, base_extractiveness, 0, 0.88).
narrative_ontology:measurement(terr_be_t15, territorial_legitimacy__indigenous_continuity_reading, base_extractiveness, 15, 0.86).
narrative_ontology:measurement(terr_be_t30, territorial_legitimacy__indigenous_continuity_reading, base_extractiveness, 30, 0.84).
narrative_ontology:measurement(terr_be_t45, territorial_legitimacy__indigenous_continuity_reading, base_extractiveness, 45, 0.8).
narrative_ontology:measurement(terr_be_t60, territorial_legitimacy__indigenous_continuity_reading, base_extractiveness, 60, 0.81).
narrative_ontology:measurement(terr_be_t76, territorial_legitimacy__indigenous_continuity_reading, base_extractiveness, 76, 0.82).

% Suppression requirement over time
narrative_ontology:measurement(terr_su_t0, territorial_legitimacy__indigenous_continuity_reading, suppression_requirement, 0, 0.85).
narrative_ontology:measurement(terr_su_t15, territorial_legitimacy__indigenous_continuity_reading, suppression_requirement, 15, 0.8).
narrative_ontology:measurement(terr_su_t30, territorial_legitimacy__indigenous_continuity_reading, suppression_requirement, 30, 0.82).
narrative_ontology:measurement(terr_su_t45, territorial_legitimacy__indigenous_continuity_reading, suppression_requirement, 45, 0.78).
narrative_ontology:measurement(terr_su_t60, territorial_legitimacy__indigenous_continuity_reading, suppression_requirement, 60, 0.84).
narrative_ontology:measurement(terr_su_t76, territorial_legitimacy__indigenous_continuity_reading, suppression_requirement, 76, 0.88).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(territorial_legitimacy__indigenous_continuity_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(territorial_legitimacy__indigenous_continuity_reading, partition_reading).
narrative_ontology:affects_constraint(territorial_legitimacy__indigenous_continuity_reading, security_necessity_reading).

% DUAL FORMULATION NOTE:
% territorial_legitimacy decomposes into three readings of one kernel: partition_reading, security_necessity_reading, and indigenous_continuity_reading. They share the territory and the question, and differ in the source of title, the status of 1948, and the standing of refugees. Each is a separate constraint with its own epsilon because the beneficiary and victim structure differs by reading.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
