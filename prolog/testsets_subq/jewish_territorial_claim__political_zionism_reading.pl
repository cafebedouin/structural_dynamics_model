% ============================================================================
% CONSTRAINT STORY: jewish_territorial_claim__political_zionism_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_jewish_territorial_claim__political_zionism_reading, []).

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
 *   constraint_id: jewish_territorial_claim__political_zionism_reading
 *   human_readable: Political Zionism: Jewish Statehood through Territorial Sovereignty and Demographic Majority
 *   domain: political/historical
 *
 * SUMMARY:
 *   Political Zionism, from Herzl's Der Judenstaat and the 1897 Basel Program
 *   through the British Mandate and the establishment of the State of Israel,
 *   treats Jewish statehood as the answer to antisemitism: if the Jewish
 *   Question is a national question produced by statelessness, the remedy is
 *   a sovereign state with a Jewish majority. This reading is state-centered:
 *   cultural content is instrumental, diplomacy and institutions are primary,
 *   and the demographic majority is a condition of sovereignty rather than a
 *   by-product. In Mandate Palestine the Arab population was the majority;
 *   the pursuit of a Jewish majority treated that population as an obstacle,
 *   and proposals for its transfer (Peel 1937, Ben-Gurion's statements of
 *   1937-38, the 1948 displacement) mark where the demographic requirement
 *   becomes an extraction mechanism. The coordination function for Jews is
 *   real: refuge from persecution, self-rule, protected national existence.
 *   The asymmetric extraction from Arabs is also real: land, political
 *   rights, homes, and in 1948 lives and villages, sustained by active
 *   enforcement. Assumption: metrics describe the standing arrangement over
 *   1896-2024, not the reading's ideal or any sibling reading's program.
 *
 * KEY AGENTS:
 *   - zionist_political_institutions: agenda setter (institutional/mobile) - administers the claim; land and authority accumulate here
 *   - jewish_immigrants_and_refugees: primary beneficiary (powerless/constrained) - receive protection and nationality; bear service and war
 *   - palestinian_arab_population: primary target (organized/trapped) - lose land and political standing; resist and are suppressed
 *   - palestinian_refugees: target (powerless/trapped) - displaced and denied return
 *   - british_mandatory_authority: administrator (institutional/mobile) - enables, restricts, then exits
 *   - great_powers_and_united_nations: external adjudicator (institutional/analytical) - legitimacy and recognition
 *   - non_zionist_jewish_diaspora: excluded claimant (organized/mobile) - represented without consent
 *   - arab_league_states: regional guardian (institutional/mobile) - sets Arab political terms and administers refugees
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(jewish_territorial_claim__political_zionism_reading, 0.72).
domain_priors:suppression_score(jewish_territorial_claim__political_zionism_reading, 0.78).
domain_priors:theater_ratio(jewish_territorial_claim__political_zionism_reading, 0.35).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(jewish_territorial_claim__political_zionism_reading, extractiveness, 0.72).
narrative_ontology:constraint_metric(jewish_territorial_claim__political_zionism_reading, suppression_requirement, 0.78).
narrative_ontology:constraint_metric(jewish_territorial_claim__political_zionism_reading, theater_ratio, 0.35).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(jewish_territorial_claim__political_zionism_reading, accessibility_collapse, 0.62).
narrative_ontology:constraint_metric(jewish_territorial_claim__political_zionism_reading, resistance, 0.75).

% --- Constraint claim ---
narrative_ontology:constraint_claim(jewish_territorial_claim__political_zionism_reading, tangled_rope).
narrative_ontology:human_readable(jewish_territorial_claim__political_zionism_reading, "Political Zionism: Jewish Statehood through Territorial Sovereignty and Demographic Majority").
narrative_ontology:topic_domain(jewish_territorial_claim__political_zionism_reading, "political/historical").

domain_priors:requires_active_enforcement(jewish_territorial_claim__political_zionism_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(jewish_territorial_claim__political_zionism_reading, '4eb84164-6ef3-4b8f-abf4-27042819f28d').
narrative_ontology:cs_kernel_codification('4eb84164-6ef3-4b8f-abf4-27042819f28d', formalized).
narrative_ontology:cs_authority_grounding('4eb84164-6ef3-4b8f-abf4-27042819f28d', lineage).
narrative_ontology:cs_interpretation_layer_present('4eb84164-6ef3-4b8f-abf4-27042819f28d').
narrative_ontology:cs_reading_relation('4eb84164-6ef3-4b8f-abf4-27042819f28d', jewish_territorial_claim__cultural_zionism_reading, coexists_with).
narrative_ontology:cs_reading_relation('4eb84164-6ef3-4b8f-abf4-27042819f28d', jewish_territorial_claim__labor_zionism_reading, influences).
narrative_ontology:cs_reading_relation('4eb84164-6ef3-4b8f-abf4-27042819f28d', jewish_territorial_claim__revisionist_zionism_reading, coexists_with).
narrative_ontology:cs_axiom('4eb84164-6ef3-4b8f-abf4-27042819f28d', foundational, sovereignty_required_for_jewish_security).
narrative_ontology:cs_axiom_status(sovereignty_required_for_jewish_security, holdable).
narrative_ontology:cs_axiom_grounding('4eb84164-6ef3-4b8f-abf4-27042819f28d', sovereignty_required_for_jewish_security, empirically_contingent).
narrative_ontology:cs_axiom('4eb84164-6ef3-4b8f-abf4-27042819f28d', foundational, jewish_majority_required_for_jewish_sovereignty).
narrative_ontology:cs_axiom_status(jewish_majority_required_for_jewish_sovereignty, holdable).
narrative_ontology:cs_axiom_grounding('4eb84164-6ef3-4b8f-abf4-27042819f28d', jewish_majority_required_for_jewish_sovereignty, instrumental).
narrative_ontology:cs_reference_frame('4eb84164-6ef3-4b8f-abf4-27042819f28d', sovereign_statehood_as_jewish_question_solution).
narrative_ontology:cs_drift_state('4eb84164-6ef3-4b8f-abf4-27042819f28d', contemporary_post_sovereignty, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('4eb84164-6ef3-4b8f-abf4-27042819f28d', '').
narrative_ontology:cs_kernel_id(jewish_territorial_claim__political_zionism_reading, jewish_territorial_claim).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(jewish_territorial_claim__political_zionism_reading, jewish_immigrants_and_refugees).
narrative_ontology:constraint_beneficiary(jewish_territorial_claim__political_zionism_reading, zionist_political_institutions).
narrative_ontology:constraint_victim(jewish_territorial_claim__political_zionism_reading, palestinian_arab_population).
narrative_ontology:constraint_victim(jewish_territorial_claim__political_zionism_reading, palestinian_refugees).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(jewish_territorial_claim__political_zionism_reading, jewish_immigrants_and_refugees).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% The World Zionist Organization and Jewish Agency, the Jewish National Fund, and after 1948 the Israeli state: they raise money from diaspora Jewry, buy and hold land in perpetual trust, allocate immigration certificates, negotiate with Britain, the League and later the United Nations, and administer the bodies that become a government. Land, demographic weight, and sovereign authority accumulate in their hands; they decide who enters, who is settled where, and whose property is taken.
narrative_ontology:constraint_stakeholder(jewish_territorial_claim__political_zionism_reading, zionist_political_institutions, agenda_setter,
    institutional, generational, mobile, global).

% Jews leaving pogroms, war, and later persecution in the Middle East and North Africa, who arrive to receive land, work, a language, and a nationality. They come from dispossession and gain collective protection; in return they pay taxes, serve in the military, and bear the wars. They can emigrate again, but they cannot leave the conflict their new state sits inside.
narrative_ontology:constraint_stakeholder(jewish_territorial_claim__political_zionism_reading, jewish_immigrants_and_refugees, beneficiary,
    powerless, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(jewish_territorial_claim__political_zionism_reading, jewish_immigrants_and_refugees, payer).

% The Arab majority of Mandate Palestine: peasants, townspeople, a press, national committees, and notables. They watch their country promised to another people, tenants evicted from purchased land, and their labor excluded from Jewish enterprise. They strike in 1936 and revolt, and the revolt is crushed by the mandatory power. After 1948 those who remain become a minority ruled by military administration until 1966. The constraint governs their land, and there is no outside to exit to.
narrative_ontology:constraint_stakeholder(jewish_territorial_claim__political_zionism_reading, palestinian_arab_population, payer,
    organized, generational, trapped, national).

% Those expelled or who fled during the 1947-49 war, roughly 700,000 to 750,000 people, and their descendants. They keep keys and deeds, live under camp administrations and in diaspora states, and are refused return by the state holding their property. Their options were flight, camp, or unequal citizenship elsewhere.
narrative_ontology:constraint_stakeholder(jewish_territorial_claim__political_zionism_reading, palestinian_refugees, payer,
    powerless, generational, trapped, global).

% The imperial power holding the Mandate from 1920 to 1948. It endorsed a Jewish national home in 1917, administered land transfers and immigration, suppressed the Arab Revolt with troops, then reversed policy with the 1939 White Paper and handed the question to the United Nations. It absorbs costs from both populations and can leave, which it does in 1948.
narrative_ontology:constraint_stakeholder(jewish_territorial_claim__political_zionism_reading, british_mandatory_authority, agenda_setter,
    institutional, biographical, mobile, national).

% The League of Nations, the UN General Assembly, and the great powers (Britain, the United States, the Soviet Union). They adjudicate the claim's legitimacy from outside: the UN votes partition in November 1947, and the powers extend recognition in 1948. Their standing is not at stake in the country's daily life, and their verdicts shift with international politics.
narrative_ontology:constraint_stakeholder(jewish_territorial_claim__political_zionism_reading, great_powers_and_united_nations, agenda_setter,
    institutional, generational, analytical, global).

% Bundists, Orthodox anti-Zionists, assimilationists, and diaspora communists who argue for civil emancipation, diaspora national-cultural autonomy, or religious waiting. They object that agencies claiming to speak for world Jewry do not represent them and that a state makes them a nation-in-exile whether or not they choose it. They are not in the diplomatic room where the claim is adjudicated.
narrative_ontology:constraint_stakeholder(jewish_territorial_claim__political_zionism_reading, non_zionist_jewish_diaspora, excluded,
    organized, biographical, mobile, global).

% The neighboring and regional states that claimed guardianship of Palestine, rejected partition, went to war in 1948 and lost, signed the armistices, and later administered the camps, the West Bank, and Gaza. Their own sovereignty is not at stake; they can negotiate, absorb, or refuse refugees, and they set much of the Arab side's political terms while the Palestinian population bears the daily consequences.
narrative_ontology:constraint_stakeholder(jewish_territorial_claim__political_zionism_reading, arab_league_states, agenda_setter,
    institutional, generational, mobile, regional).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(jewish_territorial_claim__political_zionism_reading, zionist_political_institutions).
narrative_ontology:fixing_cost_class(jewish_territorial_claim__political_zionism_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Organizes a dispersed, persecuted minority into a self-governing collective: it pools diaspora capital, acquires and allocates land, absorbs immigrants, builds a language and labor market, and provides defense and diplomatic representation. The problem it addresses is collective insecurity and statelessness.
% TRANSFER_FUNCTION: Moves land, political authority, and demographic weight from the Palestinian Arab population to Jewish immigrants and the institutions representing them; moves diaspora Jewish capital and labor into Palestine; after 1948 moves the property of expelled Arabs into state custody and redistributes it.
% ABSENT_VOICES: The Palestinian Arab population was present in the country but absent from the forums deciding its future (Balfour-era diplomacy, the implementation of partition, the UN vote it had no veto over, and armistice talks where it was not a party). Non-Zionist Jewish voices were excluded from the agencies claiming to speak for the Jews. Both would say the solution was decided over their heads; the Palestinians would add that it was decided at their expense.
% DISAPPEARANCE_RATIONALE: If the territorial claim and the state built on it vanished overnight, land, population, and the region's balance would reorganize immediately: refugees could return, the property regime would unwind, and Jewish residents would face an acute status question. It is not a natural fact whose removal changes nothing.
% FOUNDING_PROBLEM: European antisemitism and the absence of a secure legal status for Jews: pogroms, expulsions, restricted citizenship, and the apparent failure of emancipation and assimilation to prevent persecution.
% FOUNDING_PROBLEM_CORROBORATION: Zionist institutions and Israeli official historiography attest it is still live, citing continuing antisemitism. Outside the beneficiary set, anti-Zionist historians (Pappe, Khalidi), the Palestinian national movement, and many Jewish diaspora critics attest that the European statelessness problem was substantially addressed by other means (emancipation, the postwar human-rights order, migration to the Americas) and that the arrangement now persists on national-identity and security grounds. Independent antisemitism scholars attest the persistence of antisemitism while not endorsing territorial sovereignty as its remedy.
narrative_ontology:disappearance_verdict(jewish_territorial_claim__political_zionism_reading, world_rearranges).
narrative_ontology:founding_problem_status(jewish_territorial_claim__political_zionism_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(jewish_territorial_claim__political_zionism_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(jewish_territorial_claim__political_zionism_reading, 'none', 1).
narrative_ontology:epsilon_provenance(jewish_territorial_claim__political_zionism_reading, 0.72, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(jewish_territorial_claim__political_zionism_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(jewish_territorial_claim__political_zionism_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(jewish_territorial_claim__political_zionism_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored high (final 0.72) because the constraint's operation includes dispossession, not merely redistribution: land purchases with tenant evictions, exclusion from labor, military government, and the 1948 displacement of most of the Arab population of the territory that became Israel. Suppression is higher (0.78) because persistence has depended on active force at every stage: crushing the 1936-39 revolt, martial administration of Arab citizens until 1966, occupation after 1967, and continuing military administration. Theater stays moderate (0.35) and rises: the functional core is real (a state exists and absorbs immigrants), but the justificatory narrative increasingly performs work the practice no longer does (the peace process, the only-democracy claim, the security rationale for settlement). All three metrics run on one shared grid (1896, 1917, 1936, 1947, 1948, 1967, 2000, 2024), so each value is asserted at every examined point.
 *
 * PERSPECTIVAL GAP:
 *   The same structure computes differently by seat. From the immigrant and refugee seat it is a rope: land, protection, and nationality obtained at the price of service and war. From the Palestinian seats it is a snare: the coordination vocabulary (a land without a people, national home, self-defense) covers a transfer of land and political control. From the institutional seat it is a tangled rope whose administrators know the extraction funds the coordination. The engine derives per-seat classification from power, exit, and the beneficiary/victim declarations; the authored claim settles none of it.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are the immigrants and the institutions: they collect protection, land, and authority, so their directionality sits near the beneficiary end with low or negative effective extraction. The Palestinian population and refugees are the targets: they bear the transfer and are trapped (no return, no exit from the governed territory), so their directionality sits near the target end and their effective extraction is amplified. The British authority, the great powers, and the Arab states are neither declared beneficiary nor victim; they are transient administrators and guardians with real exit, so they fall to the fallback rather than to a target polarity. No overrides are authored: the declarations plus exit options already distinguish the seats.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem is European antisemitism and statelessness. If that problem is solved or transformed (postwar rights regimes, emancipation, migration) while the arrangement persists on national identity, security, and sovereign fact, the arrangement is a mandatrophy candidate. The classification distinguishes the cases: it is not a piton, because concentrated beneficiaries still collect and enforcement is active and costly; it is not pure rope, because the extraction is asymmetric and enforced; the tangled rope records that the coordination function is genuine and the extraction rides on it. The R5 mismatch check (founding_problem_status contested against disappearance_verdict world_rearranges) flags the genealogy question without adjudicating it.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    reading_committer_structure,
    'This constraint is one reading of the jewish_territorial_claim kernel: which structural element does the political-Zionist reading fix, and what would a sibling reading change?',
    'Cross-reading comparison once the sibling constraints (labor, cultural, revisionist) are compiled: they differ on whether the kernel''s substance is sovereignty, settlement and labor, cultural content, or maximalist territory.',
    'If the kernel''s substance is cultural rather than sovereign, this reading''s high extractiveness attaches to the state-building program rather than to the kernel itself.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(reading_committer_structure, conceptual, 'Committer structure: one reading of a contested kernel.').

omega_variable(
    transfer_necessity,
    'Was a Jewish majority unattainable without displacing the Arab population, or was transfer one political choice among feasible alternatives?',
    'Demographic reconstruction of immigration capacity and land purchase absent expulsion, compared with the archival record of transfer proposals (Peel 1937, Ben-Gurion''s 1937-38 statements, the 1948 expulsions and flight).',
    'If a majority was possible by immigration and natural growth alone, the displacement is extraction separable from the coordination function and the constraint moves toward the snare end; if not, part of the extraction is the price this reading assigns to sovereignty.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(transfer_necessity, empirical, 'Whether demographic majority required displacement.').

omega_variable(
    self_determination_vs_settler_colonial_extraction,
    'Is the arrangement best read as national self-determination for a persecuted people or as settler-colonial dispossession, and are those mutually exclusive?',
    'Comparative analysis of settler-colonial cases (Algeria, South Africa, Australia) and national-liberation cases, attending to whether the indigenous population was incorporated, excluded, or expelled, and to documented policy intent.',
    'The settler-colonial framing raises epsilon and treats the coordination function as cover; the self-determination framing lowers epsilon for the Jewish seat and centers refuge. The whole-constraint epsilon depends on which framing governs, while the per-seat computation already registers both.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(self_determination_vs_settler_colonial_extraction, conceptual, 'Framing under-determination: liberation versus dispossession.').

omega_variable(
    antisemitism_solution_efficacy,
    'Did territorial sovereignty actually reduce the vulnerability it was meant to solve?',
    'Long-run comparison of antisemitic violence and legal vulnerability among Jews in diaspora states and in Israel, including the state''s own regional entanglements and the threats they generate.',
    'If statehood did not reduce vulnerability and generated new threats, the founding problem''s status shifts toward dead or transformed and the arrangement looks mandatrophic; if it did, the coordination benefit is real and the tangled-rope classification is reinforced.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(antisemitism_solution_efficacy, empirical, 'Whether statehood solved the problem it was founded on.').

omega_variable(
    majority_territorial_scope,
    'Over what territory is the Jewish majority required: the land as a whole, the partitioned state, or the area of effective control?',
    'Trace the majority premise through each partition proposal and through the post-1967 arrangement, where demographic control over the greater land is preserved by withholding citizenship.',
    'Scoped to the whole land, the reading converges on the revisionist one; scoped to a sovereign state, the post-1967 arrangement must explain why the majority is preserved by exclusion rather than by consent.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(majority_territorial_scope, conceptual, 'The territorial scope of the majority requirement.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(jewish_territorial_claim__political_zionism_reading, 1896, 2024).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(jewi_tr_t1896, jewish_territorial_claim__political_zionism_reading, theater_ratio, 1896, 0.1).
narrative_ontology:measurement(jewi_tr_t1917, jewish_territorial_claim__political_zionism_reading, theater_ratio, 1917, 0.12).
narrative_ontology:measurement(jewi_tr_t1936, jewish_territorial_claim__political_zionism_reading, theater_ratio, 1936, 0.16).
narrative_ontology:measurement(jewi_tr_t1947, jewish_territorial_claim__political_zionism_reading, theater_ratio, 1947, 0.2).
narrative_ontology:measurement(jewi_tr_t1948, jewish_territorial_claim__political_zionism_reading, theater_ratio, 1948, 0.22).
narrative_ontology:measurement(jewi_tr_t1967, jewish_territorial_claim__political_zionism_reading, theater_ratio, 1967, 0.26).
narrative_ontology:measurement(jewi_tr_t2000, jewish_territorial_claim__political_zionism_reading, theater_ratio, 2000, 0.3).
narrative_ontology:measurement(jewi_tr_t2024, jewish_territorial_claim__political_zionism_reading, theater_ratio, 2024, 0.35).

% Extraction over time
narrative_ontology:measurement(jewi_be_t1896, jewish_territorial_claim__political_zionism_reading, base_extractiveness, 1896, 0.2).
narrative_ontology:measurement(jewi_be_t1917, jewish_territorial_claim__political_zionism_reading, base_extractiveness, 1917, 0.28).
narrative_ontology:measurement(jewi_be_t1936, jewish_territorial_claim__political_zionism_reading, base_extractiveness, 1936, 0.4).
narrative_ontology:measurement(jewi_be_t1947, jewish_territorial_claim__political_zionism_reading, base_extractiveness, 1947, 0.48).
narrative_ontology:measurement(jewi_be_t1948, jewish_territorial_claim__political_zionism_reading, base_extractiveness, 1948, 0.62).
narrative_ontology:measurement(jewi_be_t1967, jewish_territorial_claim__political_zionism_reading, base_extractiveness, 1967, 0.66).
narrative_ontology:measurement(jewi_be_t2000, jewish_territorial_claim__political_zionism_reading, base_extractiveness, 2000, 0.69).
narrative_ontology:measurement(jewi_be_t2024, jewish_territorial_claim__political_zionism_reading, base_extractiveness, 2024, 0.72).

% Suppression requirement over time
narrative_ontology:measurement(jewi_su_t1896, jewish_territorial_claim__political_zionism_reading, suppression_requirement, 1896, 0.15).
narrative_ontology:measurement(jewi_su_t1917, jewish_territorial_claim__political_zionism_reading, suppression_requirement, 1917, 0.3).
narrative_ontology:measurement(jewi_su_t1936, jewish_territorial_claim__political_zionism_reading, suppression_requirement, 1936, 0.55).
narrative_ontology:measurement(jewi_su_t1947, jewish_territorial_claim__political_zionism_reading, suppression_requirement, 1947, 0.62).
narrative_ontology:measurement(jewi_su_t1948, jewish_territorial_claim__political_zionism_reading, suppression_requirement, 1948, 0.72).
narrative_ontology:measurement(jewi_su_t1967, jewish_territorial_claim__political_zionism_reading, suppression_requirement, 1967, 0.75).
narrative_ontology:measurement(jewi_su_t2000, jewish_territorial_claim__political_zionism_reading, suppression_requirement, 2000, 0.76).
narrative_ontology:measurement(jewi_su_t2024, jewish_territorial_claim__political_zionism_reading, suppression_requirement, 2024, 0.78).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(jewish_territorial_claim__political_zionism_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(jewish_territorial_claim__political_zionism_reading, jewish_territorial_claim__labor_zionism_reading).
narrative_ontology:affects_constraint(jewish_territorial_claim__political_zionism_reading, jewish_territorial_claim__cultural_zionism_reading).
narrative_ontology:affects_constraint(jewish_territorial_claim__political_zionism_reading, jewish_territorial_claim__revisionist_zionism_reading).

% DUAL FORMULATION NOTE:
% The kernel jewish_territorial_claim is decomposed into four readings because each instantiates a structurally distinct constraint with its own epsilon, beneficiary/victim structure, and demographic premise. This file is the political reading; the others are separate constraints linked here.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
