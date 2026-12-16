% ============================================================================
% CONSTRAINT STORY: zionist_legitimacy_basis__settler_colonial_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_zionist_legitimacy_basis__settler_colonial_reading, []).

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
 *   constraint_id: zionist_legitimacy_basis__settler_colonial_reading
 *   human_readable: Zionist Legitimacy Basis (Settler-Colonial Reading)
 *   domain: political_history/nationalism/settler_colonialism
 *
 * SUMMARY:
 *   This constraint is the legitimacy basis of the Zionist state-building
 *   project as read through settler-colonial theory. Under this reading the
 *   movement is a European-origin settler project that constructed an
 *   ethno-national state by displacing the indigenous Arab population, and
 *   the displacement is constitutive of the political structure rather than
 *   an accident of war or an incidental cost. The constraint governs the
 *   territory and the people inside and outside it: land allocation,
 *   immigration and return law, citizenship, military administration, and the
 *   historical narrative that justifies them. The reading is one member of
 *   the zionist_legitimacy_basis family; the national-liberation and
 *   religious-restoration readings are separate constraints with their own
 *   extractiveness values, not hedges inside this one. Measurement time
 *   points are scaled years (T=0 approximately 1882, T=140 approximately
 *   2022).
 *
 * KEY AGENTS:
 *   - - israeli_state_apparatus: Primary agenda setter (institutional/constrained) â administers land, return law, citizenship, and military force
 *   - - zionist_movement_institutions: Beneficiary and para-state builder (institutional/constrained) â holds land and channels immigration and settlement
 *   - - jewish_settler_society: Beneficiary (organized/mobile) â receives citizenship, land, and majority status
 *   - - palestinian_arab_population: Primary target (powerless/trapped) â loses land and lives under structured inequality
 *   - - palestinian_refugees: Target across generations (powerless/trapped) â denied return, status inherited
 *   - - palestinian_national_movement: Organized target (organized/constrained) â contests the arrangement from a weaker military position
 *   - - british_mandatory_authority: Historical agenda setter (institutional/mobile) â issued the Balfour Declaration and administered the mandate
 *   - - united_states_patron: Beneficiary patron (institutional/mobile) â provides aid and diplomatic cover
 *   - - arab_regional_states: Excluded (institutional/constrained) â oppose but are outside the framework
 *   - - united_nations: Analytical observer (institutional/analytical) â documents and issues opinions without enforcement
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(zionist_legitimacy_basis__settler_colonial_reading, 0.72).
domain_priors:suppression_score(zionist_legitimacy_basis__settler_colonial_reading, 0.78).
domain_priors:theater_ratio(zionist_legitimacy_basis__settler_colonial_reading, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(zionist_legitimacy_basis__settler_colonial_reading, extractiveness, 0.72).
narrative_ontology:constraint_metric(zionist_legitimacy_basis__settler_colonial_reading, suppression_requirement, 0.78).
narrative_ontology:constraint_metric(zionist_legitimacy_basis__settler_colonial_reading, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(zionist_legitimacy_basis__settler_colonial_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(zionist_legitimacy_basis__settler_colonial_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(zionist_legitimacy_basis__settler_colonial_reading, tangled_rope).
narrative_ontology:human_readable(zionist_legitimacy_basis__settler_colonial_reading, "Zionist Legitimacy Basis (Settler-Colonial Reading)").
narrative_ontology:topic_domain(zionist_legitimacy_basis__settler_colonial_reading, "political_history/nationalism/settler_colonialism").

domain_priors:requires_active_enforcement(zionist_legitimacy_basis__settler_colonial_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(zionist_legitimacy_basis__settler_colonial_reading, 'ccd262fa-dbc5-483f-9503-b30fd22b5548').
narrative_ontology:cs_kernel_codification('ccd262fa-dbc5-483f-9503-b30fd22b5548', formalized).
narrative_ontology:cs_authority_grounding('ccd262fa-dbc5-483f-9503-b30fd22b5548', extraction).
narrative_ontology:cs_interpretation_layer_present('ccd262fa-dbc5-483f-9503-b30fd22b5548').
narrative_ontology:cs_reading_relation('ccd262fa-dbc5-483f-9503-b30fd22b5548', zionist_legitimacy_basis__national_liberation_reading, coexists_with).
narrative_ontology:cs_reading_relation('ccd262fa-dbc5-483f-9503-b30fd22b5548', zionist_legitimacy_basis__religious_restoration_reading, coexists_with).
narrative_ontology:cs_axiom('ccd262fa-dbc5-483f-9503-b30fd22b5548', foundational, displacement_is_constitutive_not_incidental).
narrative_ontology:cs_axiom_status(displacement_is_constitutive_not_incidental, holdable).
narrative_ontology:cs_axiom_grounding('ccd262fa-dbc5-483f-9503-b30fd22b5548', displacement_is_constitutive_not_incidental, empirically_contingent).
narrative_ontology:cs_axiom('ccd262fa-dbc5-483f-9503-b30fd22b5548', foundational, indigenous_consent_grounds_political_legitimacy).
narrative_ontology:cs_axiom_status(indigenous_consent_grounds_political_legitimacy, holdable).
narrative_ontology:cs_axiom_grounding('ccd262fa-dbc5-483f-9503-b30fd22b5548', indigenous_consent_grounds_political_legitimacy, deontological).
narrative_ontology:cs_reference_frame('ccd262fa-dbc5-483f-9503-b30fd22b5548', indigenous_consent_framework).
narrative_ontology:cs_drift_state('ccd262fa-dbc5-483f-9503-b30fd22b5548', post_1967_settlement_consolidation, gap(practice_drift, severe, false)).
narrative_ontology:cs_created_at('ccd262fa-dbc5-483f-9503-b30fd22b5548', '').
narrative_ontology:cs_kernel_id(zionist_legitimacy_basis__settler_colonial_reading, zionist_legitimacy_basis).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(zionist_legitimacy_basis__settler_colonial_reading, israeli_state_apparatus).
narrative_ontology:constraint_beneficiary(zionist_legitimacy_basis__settler_colonial_reading, zionist_movement_institutions).
narrative_ontology:constraint_beneficiary(zionist_legitimacy_basis__settler_colonial_reading, jewish_settler_society).
narrative_ontology:constraint_victim(zionist_legitimacy_basis__settler_colonial_reading, palestinian_arab_population).
narrative_ontology:constraint_victim(zionist_legitimacy_basis__settler_colonial_reading, palestinian_refugees).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(zionist_legitimacy_basis__settler_colonial_reading, united_states_patron).
narrative_ontology:constraint_victim(zionist_legitimacy_basis__settler_colonial_reading, palestinian_national_movement).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers land allocation, immigration and return law, citizenship, and the military across the territory between the river and the sea. It maintains the Jewish majority through return and naturalization policy, holds most land as state or national-fund property, and provides security, courts, and welfare to citizens. Its authority is bound up with the historical narrative that justifies the state's existence, and its officials set the terms on which the legitimacy question can be raised.
narrative_ontology:constraint_stakeholder(zionist_legitimacy_basis__settler_colonial_reading, israeli_state_apparatus, agenda_setter,
    institutional, generational, constrained, national).

% Diaspora and pre-state organizations (Jewish Agency, Jewish National Fund, World Zionist Organization) that bought and held land as inalienable Jewish property, organized immigration, raised funds, and built institutions that later became state ones. They still hold land and channel settlement activity; their mandate is the demographic and territorial outcome rather than the welfare of the whole resident population.
narrative_ontology:constraint_stakeholder(zionist_legitimacy_basis__settler_colonial_reading, zionist_movement_institutions, beneficiary,
    institutional, generational, constrained, global).

% Immigrants and their descendants who receive citizenship, land, housing, language, and a state that secures them. They carry military service and the costs of ongoing conflict, and many hold second passports or the option of leaving; they stay because the arrangement delivers a national home and a material position that leaving would forfeit.
narrative_ontology:constraint_stakeholder(zionist_legitimacy_basis__settler_colonial_reading, jewish_settler_society, beneficiary,
    organized, biographical, mobile, global).

% The Arab population that remained inside the territory after 1948. They lost most of their land, lived under military administration until 1966, and now hold citizenship with formally equal rights and markedly unequal outcomes in land, budgets, employment, and policing. Their options are to stay under those conditions, move, or resist.
narrative_ontology:constraint_stakeholder(zionist_legitimacy_basis__settler_colonial_reading, palestinian_arab_population, payer,
    powerless, biographical, trapped, local).

% Those displaced in 1948 and 1967 and their descendants, several million people. Most lack citizenship in the place they came from, many live in camps or as minorities in host states, and they inherit title claims and keys to villages they cannot enter. Return is barred by the state's law, so their position passes unchanged to the next generation.
narrative_ontology:constraint_stakeholder(zionist_legitimacy_basis__settler_colonial_reading, palestinian_refugees, payer,
    powerless, generational, trapped, regional).

% Organized Palestinian parties, armed groups, civil-society bodies, and legal campaigns. They contest the arrangement from a position of much weaker military power, divided over strategy between armed struggle, negotiation, and rights-based litigation. The state does not accept their claims as grounds for revising the legitimacy basis, and their leaders are sometimes negotiating partners and sometimes targeted.
narrative_ontology:constraint_stakeholder(zionist_legitimacy_basis__settler_colonial_reading, palestinian_national_movement, payer,
    organized, biographical, constrained, national).

% The League of Nations mandate power until 1948. It issued the Balfour Declaration, recognized the Jewish Agency as a public body, managed immigration quotas, and also suppressed Arab and Jewish violence; it left with the question unresolved and the institutions of both national communities in place.
narrative_ontology:constraint_stakeholder(zionist_legitimacy_basis__settler_colonial_reading, british_mandatory_authority, agenda_setter,
    institutional, generational, mobile, national).

% Provides military aid, diplomatic protection, and economic support. It gains strategic alignment and domestic political benefit from the relationship, and its backing underwrites the state's capacity to sustain the arrangement against international pressure.
narrative_ontology:constraint_stakeholder(zionist_legitimacy_basis__settler_colonial_reading, united_states_patron, beneficiary,
    institutional, generational, mobile, global).

% Neighboring and regional states that opposed the state's establishment, fought wars, host refugee populations, and remain outside the legitimacy framework. Their opposition has not changed the structure; some have moved toward normalization while their populations remain largely hostile.
narrative_ontology:constraint_stakeholder(zionist_legitimacy_basis__settler_colonial_reading, arab_regional_states, excluded,
    institutional, generational, constrained, regional).

% The international body that voted the partition plan, created UNRWA, passes annual resolutions, and hosts legal proceedings. It documents the situation and issues opinions but has no enforcement capacity over the state.
narrative_ontology:constraint_stakeholder(zionist_legitimacy_basis__settler_colonial_reading, united_nations, observer,
    institutional, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(zionist_legitimacy_basis__settler_colonial_reading, jewish_settler_society).
narrative_ontology:fixing_cost_class(zionist_legitimacy_basis__settler_colonial_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a national refuge and state institutions for a persecuted minority: immigration absorption, language revival, defense, economic development, and a single legal-political framework for a dispersed people.
% TRANSFER_FUNCTION: Moves land, water, labor, housing, and political sovereignty from the Palestinian Arab population to the Jewish settler society and the Israeli state apparatus, and channels diaspora capital, immigration, and great-power recognition inward.
% ABSENT_VOICES: Palestinian refugees and the Arab population of the territory were excluded from the institutions that decided the state's legitimacy. They would argue that a refuge for Jews could not legitimately be built at their expense and without their consent; they are outside the borders, outside the franchise, or both.
% DISAPPEARANCE_RATIONALE: If the ethno-national structure of sovereignty, land tenure, and return law vanished overnight, citizenship, property, and migration would reorganize across the whole territory and region, and the settler society's institutionalized majority would no longer be secured by law.
% FOUNDING_PROBLEM: Persecution of Jews in Europe and the diaspora, culminating in the Holocaust, created a demand for a secure national home, and the Zionist movement selected Ottoman and then British Palestine as its site.
% FOUNDING_PROBLEM_CORROBORATION: Persecution records, refugee agencies, and diaspora testimony outside the state's beneficiary structure attest the founding problem. Its status is contested: Israeli state institutions and Zionist historiography attest it remains live, while Palestinian historiography and settler-colonial scholarship attest it was substantially resolved by 1948 and that the structure now serves territorial and demographic expansion. Ottoman, British, and UN demographic records corroborate the displacement this reading treats as constitutive.
narrative_ontology:disappearance_verdict(zionist_legitimacy_basis__settler_colonial_reading, world_rearranges).
narrative_ontology:founding_problem_status(zionist_legitimacy_basis__settler_colonial_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(zionist_legitimacy_basis__settler_colonial_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(zionist_legitimacy_basis__settler_colonial_reading, 'none', 1).
narrative_ontology:epsilon_provenance(zionist_legitimacy_basis__settler_colonial_reading, 0.72, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(zionist_legitimacy_basis__settler_colonial_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(zionist_legitimacy_basis__settler_colonial_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(zionist_legitimacy_basis__settler_colonial_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is high (0.72 at the end of the interval) because the arrangement transfers land, water, sovereignty, and demographic majority to the beneficiary seats while denying return to the displaced. Suppression is higher (0.78) because persistence depends on military control, land law, and immigration law that actively prevent reversal, not on the governed population's consent. Theater is moderate (0.40): legal and democratic forms are real for citizens inside the state, while the legitimacy narrative does more justificatory work than the practice it describes, especially where national liberation is the frame. Accessibility collapse is 0.55 because alternatives (return, binational state, single state with equal citizenship) remain thinkable but are institutionally blocked; resistance is 0.60 from the Palestinian population, international civil society, and domestic dissent. The three temporal series share one grid so every metric is authored at every time point, and each rises monotonically as the structure consolidated.
 *
 * PERSPECTIVAL GAP:
 *   From the state, movement, and settler seats the arrangement is a national home and a functioning democracy with real security costs; from the refugee and indigenous seats the same structure is an ongoing dispossession without consent. The seats also differ in exit: settlers can leave with their citizenship and assets, refugees cannot return, and the state cannot exit the structure it administers. The engine computes per-seat classifications from this structural data; this narrative does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   The state apparatus, movement institutions, and settler society are beneficiaries: they receive land, sovereignty, and citizenship, and their exit from the constraint is cheap or irrelevant, which pushes directionality toward the beneficiary end. The Palestinian Arab population and the refugees are targets: they bear land loss, denial of return, and military control with trapped exit, pushing directionality to the target end, most extremely for refugees whose status is inherited and whose return is legally barred. The national movement is a target with organized but constrained capacity. Great-power patrons sit near the beneficiary end with high mobility, and the excluded regional states sit outside the arrangement with constrained exit.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem was the persecution of Jews in Europe and the diaspora. Under this reading that problem was substantially answered by 1948, yet the structure continues to expand, consuming land, military capacity, and international legitimacy. The R5 status is authored as contested rather than dead: the state and Zionist historiography attest that antisemitism persists and the refuge problem is live, while Palestinian historiography and settler-colonial scholarship attest that the structure now serves territorial and demographic expansion. If the status were dead while the world would rearrange on disappearance, the mismatch consumer would flag a capture pattern; the flag is computed from the authored fields, not from this prose.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where does the disagreement among the declared readings of zionist_legitimacy_basis actually lie?',
    'Compare the structural elements each reading treats as constitutive: the source of legitimacy (colonial structure vs national self-determination vs divine promise), the status of the Arab population (displaced indigenous nation vs incidental residents vs subordinate minority), and the unit whose self-determination is claimed.',
    'If the disagreement is located in the legitimacy criterion rather than in demographic facts, the readings are competing normative frames over a shared history, and their extractiveness differs because what counts as extraction differs; this reading''s classification does not adjudicate between them.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'This constraint is one reading (settler_colonial_reading) of kernel zionist_legitimacy_basis; the siblings are national_liberation_reading and religious_restoration_reading.').

omega_variable(
    indigenous_status_basis,
    'Are Jewish immigrants to Palestine properly classified as settlers rather than returners, refugees, or an indigenous people?',
    'Historical and genealogical evidence on continuous presence, comparative settler-colonial typologies, and the criterion used to define indigeneity (prior occupancy, consent, cultural continuity).',
    'If returner or indigenous status is accepted, the colonial description weakens and the national_liberation_reading''s extraction estimate drops; if settler status is accepted, displacement is constitutive and this reading''s estimate holds.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(indigenous_status_basis, conceptual, 'The classification of the immigrant population as settler versus returner.').

omega_variable(
    non_european_immigrant_position,
    'Does a European-settler frame apply equally to Jews from Middle East and North Africa, who arrived as refugees rather than as European colonists?',
    'Comparative analysis of Mizrahi immigration circumstances, their position in the state''s hierarchy, and their relation to the Palestinian population.',
    'If the frame applies unevenly, the beneficiary set is internally stratified and the reading needs a more differentiated account of who the colonial subject is; if it applies uniformly, the settler society is one seat.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(non_european_immigrant_position, empirical, 'The heterogeneity of the settler population and the European-origin assumption.').

omega_variable(
    labor_versus_land_extraction,
    'Is the extraction primarily territorial (land and water) or labor-based (employing Palestinians while excluding them from citizenship)?',
    'Historiography of the Hebrew labor campaign, the occupation labor market, and land transfers, compared across periods.',
    'Different extraction profiles imply different remedies (land restitution, citizenship, or both) and change which seat bears the most cost.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(labor_versus_land_extraction, empirical, 'The mix of territorial and labor extraction across the period.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(zionist_legitimacy_basis__settler_colonial_reading, 0, 140).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(zion_tr_t0, zionist_legitimacy_basis__settler_colonial_reading, theater_ratio, 0, 0.1).
narrative_ontology:measurement(zion_tr_t28, zionist_legitimacy_basis__settler_colonial_reading, theater_ratio, 28, 0.16).
narrative_ontology:measurement(zion_tr_t56, zionist_legitimacy_basis__settler_colonial_reading, theater_ratio, 56, 0.22).
narrative_ontology:measurement(zion_tr_t84, zionist_legitimacy_basis__settler_colonial_reading, theater_ratio, 84, 0.3).
narrative_ontology:measurement(zion_tr_t112, zionist_legitimacy_basis__settler_colonial_reading, theater_ratio, 112, 0.36).
narrative_ontology:measurement(zion_tr_t140, zionist_legitimacy_basis__settler_colonial_reading, theater_ratio, 140, 0.4).

% Extraction over time
narrative_ontology:measurement(zion_be_t0, zionist_legitimacy_basis__settler_colonial_reading, base_extractiveness, 0, 0.28).
narrative_ontology:measurement(zion_be_t28, zionist_legitimacy_basis__settler_colonial_reading, base_extractiveness, 28, 0.4).
narrative_ontology:measurement(zion_be_t56, zionist_legitimacy_basis__settler_colonial_reading, base_extractiveness, 56, 0.52).
narrative_ontology:measurement(zion_be_t84, zionist_legitimacy_basis__settler_colonial_reading, base_extractiveness, 84, 0.62).
narrative_ontology:measurement(zion_be_t112, zionist_legitimacy_basis__settler_colonial_reading, base_extractiveness, 112, 0.68).
narrative_ontology:measurement(zion_be_t140, zionist_legitimacy_basis__settler_colonial_reading, base_extractiveness, 140, 0.72).

% Suppression requirement over time
narrative_ontology:measurement(zion_su_t0, zionist_legitimacy_basis__settler_colonial_reading, suppression_requirement, 0, 0.22).
narrative_ontology:measurement(zion_su_t28, zionist_legitimacy_basis__settler_colonial_reading, suppression_requirement, 28, 0.38).
narrative_ontology:measurement(zion_su_t56, zionist_legitimacy_basis__settler_colonial_reading, suppression_requirement, 56, 0.52).
narrative_ontology:measurement(zion_su_t84, zionist_legitimacy_basis__settler_colonial_reading, suppression_requirement, 84, 0.64).
narrative_ontology:measurement(zion_su_t112, zionist_legitimacy_basis__settler_colonial_reading, suppression_requirement, 112, 0.72).
narrative_ontology:measurement(zion_su_t140, zionist_legitimacy_basis__settler_colonial_reading, suppression_requirement, 140, 0.78).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(zionist_legitimacy_basis__settler_colonial_reading, identity_coordination).
narrative_ontology:affects_constraint(zionist_legitimacy_basis__settler_colonial_reading, zionist_legitimacy_basis__national_liberation_reading).
narrative_ontology:affects_constraint(zionist_legitimacy_basis__settler_colonial_reading, zionist_legitimacy_basis__religious_restoration_reading).

% DUAL FORMULATION NOTE:
% Constraint family for kernel zionist_legitimacy_basis: the same historical structure is read as national liberation (national_liberation_reading), as religious restoration (religious_restoration_reading), and as settler colonialism (this reading). Each reading has its own extractiveness value because the evaluation criterion differs: what counts as coordination versus extraction changes with the legitimacy criterion. They are linked rather than merged, per the constraint-identity principle.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
