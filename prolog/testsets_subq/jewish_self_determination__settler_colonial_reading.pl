% ============================================================================
% CONSTRAINT STORY: jewish_self_determination__settler_colonial_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_jewish_self_determination__settler_colonial_reading, []).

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
 *   constraint_id: jewish_self_determination__settler_colonial_reading
 *   human_readable: Zionist Settler-Colonial Dispossession (Settler-Colonial Reading)
 *   domain: political/nationalism/postcolonial
 *
 * SUMMARY:
 *   This constraint is the settler-colonial reading of Jewish
 *   self-determination. It analyzes Zionism as a European-origin settler
 *   project that built a Jewish-majority state in Palestine through
 *   immigration, land acquisition, military victory, and the expulsion and
 *   legal exclusion of the resident Palestinian population. On this reading
 *   the state's institutions continue the structure: the Law of Return admits
 *   Jews born anywhere while barring Palestinian return, planning and land
 *   law allocate space to settlements, and military government in the West
 *   Bank and Gaza administers a population that cannot vote in the sovereign
 *   that controls it. The reading does not deny Jewish historical presence or
 *   persecution; it denies that these ground a sovereignty which displaces a
 *   resident population, and it treats the founding emergency as having
 *   become a permanent institutional interest.
 *
 * KEY AGENTS:
 *   - israeli_state_apparatus: agenda setter (institutional/arbitrage) - administers the legal and military architecture
 *   - jewish_settler_population: primary beneficiary (organized/mobile) - receives land, water, and protected residency
 *   - palestinian_refugees: target (powerless/trapped) - displaced and barred from return
 *   - palestinian_residents_under_occupation: target (powerless/constrained) - under military administration
 *   - palestinian_citizens_of_israel: target (moderate/constrained) - citizens with unequal standing
 *   - diaspora_jewish_dissent_groups: excluded voice (moderate/mobile) - object and are marginalized
 *   - united_nations_and_human_rights_bodies: analytical observer (institutional/analytical) - documents without enforcement
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(jewish_self_determination__settler_colonial_reading, 0.86).
domain_priors:suppression_score(jewish_self_determination__settler_colonial_reading, 0.88).
domain_priors:theater_ratio(jewish_self_determination__settler_colonial_reading, 0.55).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(jewish_self_determination__settler_colonial_reading, extractiveness, 0.86).
narrative_ontology:constraint_metric(jewish_self_determination__settler_colonial_reading, suppression_requirement, 0.88).
narrative_ontology:constraint_metric(jewish_self_determination__settler_colonial_reading, theater_ratio, 0.55).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(jewish_self_determination__settler_colonial_reading, accessibility_collapse, 0.72).
narrative_ontology:constraint_metric(jewish_self_determination__settler_colonial_reading, resistance, 0.68).

% --- Constraint claim ---
narrative_ontology:constraint_claim(jewish_self_determination__settler_colonial_reading, snare).
narrative_ontology:human_readable(jewish_self_determination__settler_colonial_reading, "Zionist Settler-Colonial Dispossession (Settler-Colonial Reading)").
narrative_ontology:topic_domain(jewish_self_determination__settler_colonial_reading, "political/nationalism/postcolonial").

domain_priors:requires_active_enforcement(jewish_self_determination__settler_colonial_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(jewish_self_determination__settler_colonial_reading, 'cc2c773b-ed65-419f-bb44-98f86cce285f').
narrative_ontology:cs_kernel_codification('cc2c773b-ed65-419f-bb44-98f86cce285f', formalized).
narrative_ontology:cs_authority_grounding('cc2c773b-ed65-419f-bb44-98f86cce285f', extraction).
narrative_ontology:cs_interpretation_layer_present('cc2c773b-ed65-419f-bb44-98f86cce285f').
narrative_ontology:cs_reading_relation('cc2c773b-ed65-419f-bb44-98f86cce285f', jewish_self_determination__diasporist_reading, coexists_with).
narrative_ontology:cs_reading_relation('cc2c773b-ed65-419f-bb44-98f86cce285f', jewish_self_determination__indigenous_return_reading, forecloses).
narrative_ontology:cs_reading_relation('cc2c773b-ed65-419f-bb44-98f86cce285f', jewish_self_determination__liberal_nationalist_reading, influences).
narrative_ontology:cs_reading_relation('cc2c773b-ed65-419f-bb44-98f86cce285f', jewish_self_determination__religious_covenant_reading, coexists_with).
narrative_ontology:cs_axiom('cc2c773b-ed65-419f-bb44-98f86cce285f', foundational, zionism_is_settler_colonial_project).
narrative_ontology:cs_axiom_status(zionism_is_settler_colonial_project, holdable).
narrative_ontology:cs_axiom_grounding('cc2c773b-ed65-419f-bb44-98f86cce285f', zionism_is_settler_colonial_project, empirically_contingent).
narrative_ontology:cs_axiom('cc2c773b-ed65-419f-bb44-98f86cce285f', foundational, resident_rights_priority_over_historical_connection).
narrative_ontology:cs_axiom_status(resident_rights_priority_over_historical_connection, holdable).
narrative_ontology:cs_axiom_grounding('cc2c773b-ed65-419f-bb44-98f86cce285f', resident_rights_priority_over_historical_connection, deontological).
narrative_ontology:cs_reference_frame('cc2c773b-ed65-419f-bb44-98f86cce285f', decolonization_framework).
narrative_ontology:cs_drift_state('cc2c773b-ed65-419f-bb44-98f86cce285f', contemporary_post_oslo, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('cc2c773b-ed65-419f-bb44-98f86cce285f', '').
narrative_ontology:cs_kernel_id(jewish_self_determination__settler_colonial_reading, jewish_self_determination).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(jewish_self_determination__settler_colonial_reading, israeli_state_apparatus).
narrative_ontology:constraint_beneficiary(jewish_self_determination__settler_colonial_reading, jewish_settler_population).
narrative_ontology:constraint_victim(jewish_self_determination__settler_colonial_reading, palestinian_refugees).
narrative_ontology:constraint_victim(jewish_self_determination__settler_colonial_reading, palestinian_residents_under_occupation).
narrative_ontology:constraint_victim(jewish_self_determination__settler_colonial_reading, palestinian_citizens_of_israel).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the legal and military architecture: the Law of Return and citizenship regime, land and planning authorities, military government in the West Bank and the closure regime in Gaza, and the settlement budget. Receives diplomatic and military support, tax revenue, and internal legitimacy; bears the costs of security operations and international legal proceedings. Its statutes and budgets decide who may enter, where anyone may build, and which court applies to whom.
narrative_ontology:constraint_stakeholder(jewish_self_determination__settler_colonial_reading, israeli_state_apparatus, agenda_setter,
    institutional, generational, arbitrage, national).
narrative_ontology:stakeholder_secondary_role(jewish_self_determination__settler_colonial_reading, israeli_state_apparatus, beneficiary).

% Holds citizenship and residency rights independent of birthplace, and receives land allocations, water quotas, housing, roads, and protected movement. Individuals can emigrate, hold other passports, and return at will; the collective's material position expands with the territory it settles. The gains are distributed unevenly across this population by class and origin, but the legal position is shared.
narrative_ontology:constraint_stakeholder(jewish_self_determination__settler_colonial_reading, jewish_settler_population, beneficiary,
    organized, biographical, mobile, national).

% Displaced in 1948 and afterward, and barred by law from returning to their homes while Jews born elsewhere are admitted. Live in camps and diaspora, many dependent on UNRWA services; their property is administered, leased, or built over. Resettlement in third countries is possible for individuals, but return depends on a political settlement they cannot force.
narrative_ontology:constraint_stakeholder(jewish_self_determination__settler_colonial_reading, palestinian_refugees, payer,
    powerless, generational, trapped, global).

% Live under military administration: permits, checkpoints, closures, water quotas below those of settlements, administrative detention, military courts, and periodic large-scale operations. Many work in low-wage sectors inside or for the Israeli economy. Leaving is legally possible and practically hard; they cannot vote in the government that controls their lives.
narrative_ontology:constraint_stakeholder(jewish_self_determination__settler_colonial_reading, palestinian_residents_under_occupation, payer,
    powerless, biographical, constrained, regional).

% Hold Israeli citizenship and vote, but face planning restrictions, land expropriation, unequal municipal budgets, and the 2018 Nation-State Law declaring self-determination a Jewish national right. They work, study, and litigate inside the system. Emigration is open and costly; they have the most legal standing inside the state and the least ability to change its character.
narrative_ontology:constraint_stakeholder(jewish_self_determination__settler_colonial_reading, palestinian_citizens_of_israel, payer,
    moderate, biographical, constrained, national).

% Object to the arrangement on diasporist, Jewish-ethical, or human-rights grounds and are marginalized in communal institutions and in the state's policy conversation. They hold citizenship elsewhere, can organize and speak, and have no legal standing in the decisions they criticize.
narrative_ontology:constraint_stakeholder(jewish_self_determination__settler_colonial_reading, diaspora_jewish_dissent_groups, excluded,
    moderate, generational, mobile, global).

% Document the arrangement through UNRWA mandates, Security Council resolutions, treaty bodies, the International Court of Justice, and organizations such as B'Tselem, Amnesty, and Human Rights Watch. They hear testimony from the residents and refugees, publish findings, and command little enforcement. Their access to the territory is granted or refused by the state apparatus.
narrative_ontology:constraint_stakeholder(jewish_self_determination__settler_colonial_reading, united_nations_and_human_rights_bodies, observer,
    institutional, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(jewish_self_determination__settler_colonial_reading, jewish_settler_population).
narrative_ontology:fixing_cost_class(jewish_self_determination__settler_colonial_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a collective refuge and self-governing institutions for a historically persecuted population, and administers the allocation of land, water, and legal status across the territory it controls; membership and immigration are coordinated through the Law of Return.
% TRANSFER_FUNCTION: Moves land, water, housing, and political rights from the Palestinian population to the Jewish settler population and the state apparatus, through expropriation, planning law, military administration, and demographic policy.
% ABSENT_VOICES: Palestinian refugees are absent from the sovereign that governs their property and return; diaspora Jewish dissent and Palestinian citizens' representatives are marginal to decisions; international legal bodies have no vote. The excluded seats would argue for return, equal citizenship, or binational arrangements.
% DISAPPEARANCE_RATIONALE: If the legal and military architecture vanished overnight, the Law of Return, land registry, settlement blocs, and the demographic majority would reorganize at once: refugees would have a legal basis to return, property claims would reopen, and the state's constitutional definition as Jewish would be contested. The occupying administration and the settler population are materially constituted by the arrangement.
% FOUNDING_PROBLEM: Jewish collective insecurity and statelessness in Europe: persecution, pogroms, and the Holocaust, plus the nineteenth-century nationalist project for a sovereign Jewish homeland.
% FOUNDING_PROBLEM_CORROBORATION: The state and Zionist institutions attest that antisemitism is live and the refuge function is real, and antisemitism researchers and diaspora communities corroborate the persistence of the danger. From outside the benefiting parties: Israeli revisionist historians (Morris, Pappe, Shlaim), Palestinian historians and oral archives, B'Tselem, Amnesty, Human Rights Watch, and the 2024 ICJ advisory opinion attest the dispossession and legal asymmetry, while scholars of settler colonialism (Wolfe, Veracini) supply the comparative framework. Whether the founding problem was the Jewish predicament or the colonial project is precisely what is contested.
narrative_ontology:disappearance_verdict(jewish_self_determination__settler_colonial_reading, world_rearranges).
narrative_ontology:founding_problem_status(jewish_self_determination__settler_colonial_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(jewish_self_determination__settler_colonial_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(jewish_self_determination__settler_colonial_reading, 'none', 1).
narrative_ontology:epsilon_provenance(jewish_self_determination__settler_colonial_reading, 0.86, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(jewish_self_determination__settler_colonial_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(jewish_self_determination__settler_colonial_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(jewish_self_determination__settler_colonial_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is high (0.86) because the arrangement transfers land, water, and political rights continuously and by law, not only in 1948: expropriation, settlement, and differential legal status persist across the whole interval. Suppression is higher (0.88) because the arrangement is maintained by military administration, detention, closure, and the denial of return rather than by the governed population's consent. Theater is moderate (0.55): the reading sees real administrative and security functions alongside performative ones (the peace process, the democratic framing of a state that governs non-citizens, the security rationale for settlement). Accessibility collapse is 0.72: alternatives such as return, a viable Palestinian state, or equal citizenship are heavily but not completely foreclosed, which is why resistance is 0.68. The temporal series run on one shared year grid (1948, 1967, 1987, 2000, 2015, 2024) so every metric is authored at every examined point; the trajectory shows extraction and enforcement growing with occupation and settlement rather than decaying.
 *
 * PERSPECTIVAL GAP:
 *   Seats diverge by structural position. From the state apparatus and the settler population the arrangement is experienced as refuge, self-government, and security; from the Palestinian seats it is experienced as displacement, administration, and exclusion. The engine computes per-seat classifications from power, exit, and role: the state apparatus is institutional with arbitrage exit; the settler population is organized and mobile; the refugee seat is powerless and trapped; the occupied seat is powerless and constrained; the citizen seat is moderate and constrained. The reading predicts the widest gap between the first two seats and the last three.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: israeli_state_apparatus and jewish_settler_population receive the material and legal gains (land, water, residency, protected mobility) and sit at the low-d end. Victims: palestinian_refugees (trapped, powerless), palestinian_residents_under_occupation (constrained, powerless), and palestinian_citizens_of_israel (constrained, moderate) bear the costs and sit at the high-d end. The refugees are nearest the full-target end because their exclusion is legally permanent; the citizens are farthest because they hold formal standing inside the system. The diaspora dissent groups and the international bodies are neither beneficiaries nor victims of the constraint's operation: one is excluded, one observes.
 *
 * MANDATROPHY ANALYSIS:
 *   The coordination story is not empty: a persecuted population did seek refuge and self-government, and the state does provide them. The reading's claim is that the coordination does not require the dispossession: a refuge state within some borders, or a binational arrangement, could have coordinated the same goods without eliminating the indigenous majority. Because the structure serves both functions, a naive analysis would classify it as coordination; the reading classifies it as a snare because the coordination is delivered to one population by unmaking another's position, and because the arrangement persists past the founding emergency through enforcement and settlement. The classification is the reading's, not the engine's; the engine computes from the authored structural data.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location_settler_colonial,
    'Where does the settler-colonial reading''s disagreement with its sibling readings of the jewish_self_determination kernel lie?',
    'Compare the readings on identical historical evidence: each is a separate constraint with its own epsilon. Empirical disagreements (scale and intentionality of the 1948 displacement, proportion of land acquired by purchase versus conquest, function of the Law of Return) are evidence-addressable; normative disagreements (whether a historical connection grounds sovereignty over a resident population) are not.',
    'If the disagreement is mainly empirical, new archival evidence could move this reading''s epsilon; if normative, the kernel remains a contested family and the classification is reading-dependent by construction.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location_settler_colonial, conceptual, 'This constraint is one reading of the jewish_self_determination kernel; sibling readings are separate constraints with their own epsilon.').

omega_variable(
    indigeneity_and_sovereignty_priority,
    'Which population''s relation to the land grounds sovereignty: the Jewish historical connection and return, or the continuous residence of the Palestinian population?',
    'Historical, archaeological, and demographic evidence establishes the facts of connection and presence; the priority between them requires a normative theory of indigenous rights or national self-determination.',
    'If the Jewish connection is given priority, the story moves toward the indigenous_return reading (low epsilon, coordination); if continuous residence is decisive, the high-epsilon account here holds.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(indigeneity_and_sovereignty_priority, preference, 'The normative priority between historical connection and continuous residence.').

omega_variable(
    law_of_return_symmetry,
    'Is the Law of Return an ordinary expression of national self-determination or an exceptional exclusion mechanism?',
    'Comparative legal analysis of citizenship-of-descent and return regimes (Germany, Greece, Armenia, Japan, Hungary) and counterfactual analysis of a Palestinian return right under any negotiated settlement.',
    'If the law is ordinary among nation-states, the extraction attributed to legal asymmetry is reduced and the constraint moves toward the liberal-nationalist reading; if exceptional in its demographic effect, it supports the snare classification.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(law_of_return_symmetry, conceptual, 'Whether the legal asymmetry is ordinary or exceptional.').

omega_variable(
    elimination_versus_land_extraction,
    'Does the structure aim at eliminating the indigenous population or at extracting land and labor while retaining a subordinate population?',
    'Labor-market and demographic analysis: if Palestinian labor is incorporated and depended upon, the structure is extractive with a subordinate population; if the population is expelled and excluded from labor markets, the structure is eliminatory.',
    'Affects the victim seats'' directionality and whether the constraint is best classified as a snare with an elimination dimension rather than a labor-extraction regime.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(elimination_versus_land_extraction, empirical, 'Whether the structure''s aim is elimination or land-and-labor extraction.').

omega_variable(
    settler_collective_composition,
    'Does the European settler characterization capture the settler collective, given that a large share of Israeli Jews are of Middle Eastern, North African, Ethiopian, Indian, and other origins?',
    'Distinguish the settler structure (institutions, land regime, citizenship) from settler demographics; comparative theory treats the structure as settler-colonial independently of the settlers'' origins, while the European descriptor tracks the movement''s origins and its Ashkenazi leadership.',
    'If the structure is decisive, the beneficiary seat is the Jewish citizenry rather than a European group; if European origin is essential, the beneficiary description narrows.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(settler_collective_composition, conceptual, 'The composition of the settler collective and the European descriptor.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(jewish_self_determination__settler_colonial_reading, 1948, 2024).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(jewi_tr_t1948, jewish_self_determination__settler_colonial_reading, theater_ratio, 1948, 0.3).
narrative_ontology:measurement(jewi_tr_t1967, jewish_self_determination__settler_colonial_reading, theater_ratio, 1967, 0.35).
narrative_ontology:measurement(jewi_tr_t1987, jewish_self_determination__settler_colonial_reading, theater_ratio, 1987, 0.4).
narrative_ontology:measurement(jewi_tr_t2000, jewish_self_determination__settler_colonial_reading, theater_ratio, 2000, 0.48).
narrative_ontology:measurement(jewi_tr_t2015, jewish_self_determination__settler_colonial_reading, theater_ratio, 2015, 0.52).
narrative_ontology:measurement(jewi_tr_t2024, jewish_self_determination__settler_colonial_reading, theater_ratio, 2024, 0.55).

% Extraction over time
narrative_ontology:measurement(jewi_be_t1948, jewish_self_determination__settler_colonial_reading, base_extractiveness, 1948, 0.72).
narrative_ontology:measurement(jewi_be_t1967, jewish_self_determination__settler_colonial_reading, base_extractiveness, 1967, 0.78).
narrative_ontology:measurement(jewi_be_t1987, jewish_self_determination__settler_colonial_reading, base_extractiveness, 1987, 0.8).
narrative_ontology:measurement(jewi_be_t2000, jewish_self_determination__settler_colonial_reading, base_extractiveness, 2000, 0.82).
narrative_ontology:measurement(jewi_be_t2015, jewish_self_determination__settler_colonial_reading, base_extractiveness, 2015, 0.84).
narrative_ontology:measurement(jewi_be_t2024, jewish_self_determination__settler_colonial_reading, base_extractiveness, 2024, 0.86).

% Suppression requirement over time
narrative_ontology:measurement(jewi_su_t1948, jewish_self_determination__settler_colonial_reading, suppression_requirement, 1948, 0.7).
narrative_ontology:measurement(jewi_su_t1967, jewish_self_determination__settler_colonial_reading, suppression_requirement, 1967, 0.76).
narrative_ontology:measurement(jewi_su_t1987, jewish_self_determination__settler_colonial_reading, suppression_requirement, 1987, 0.8).
narrative_ontology:measurement(jewi_su_t2000, jewish_self_determination__settler_colonial_reading, suppression_requirement, 2000, 0.84).
narrative_ontology:measurement(jewi_su_t2015, jewish_self_determination__settler_colonial_reading, suppression_requirement, 2015, 0.86).
narrative_ontology:measurement(jewi_su_t2024, jewish_self_determination__settler_colonial_reading, suppression_requirement, 2024, 0.88).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(jewish_self_determination__settler_colonial_reading, identity_coordination).
narrative_ontology:affects_constraint(jewish_self_determination__settler_colonial_reading, jewish_self_determination__liberal_nationalist_reading).
narrative_ontology:affects_constraint(jewish_self_determination__settler_colonial_reading, jewish_self_determination__indigenous_return_reading).
narrative_ontology:affects_constraint(jewish_self_determination__settler_colonial_reading, jewish_self_determination__religious_covenant_reading).
narrative_ontology:affects_constraint(jewish_self_determination__settler_colonial_reading, jewish_self_determination__diasporist_reading).

% DUAL FORMULATION NOTE:
% The Jewish self-determination label covers several structurally distinct claims. This story is the settler-colonial reading: the same historical record characterized as a European settler-colonial project with ongoing dispossession. Sibling readings are separate constraints over the same kernel (indigenous return: Jewish indigeneity; liberal nationalist: equal national claim; religious covenant: divine obligation; diasporist: diaspora over sovereignty). Their epsilon values differ because the readings differ on what the arrangement is, not because they observe different facts; per DP-001 each is authored as its own constraint and linked here for contamination propagation.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
