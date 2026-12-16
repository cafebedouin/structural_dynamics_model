% ============================================================================
% CONSTRAINT STORY: zionist_legitimacy_basis__national_liberation_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_zionist_legitimacy_basis__national_liberation_reading, []).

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
 *   constraint_id: zionist_legitimacy_basis__national_liberation_reading
 *   human_readable: Zionist Legitimacy Basis - National Liberation Reading
 *   domain: political_history/nationalism/settler_colonialism_studies
 *
 * SUMMARY:
 *   This constraint is the legitimacy structure of the Zionist project read
 *   as a national liberation movement. On this reading the Jewish people is
 *   the indigenous nation of the land of Israel; after two millennia of
 *   exile, persecution, and expulsion - ending in the Holocaust and in the
 *   uprooting of Jewish communities from Arab and Muslim states - it
 *   exercised the same right of self-determination other peoples claim, and
 *   the state of Israel is the instrument of that right and a refuge for Jews
 *   who had nowhere else to go. The arrangement the reading legitimates has
 *   also operated as a transfer: it moved the land and sovereignty of the
 *   Palestinian Arab population to a new Jewish majority, kept the Arab
 *   minority under military administration until 1966, and has held millions
 *   of Palestinians under occupation, settlement, and blockade since 1967.
 *   The reading treats those costs as consequences of wars imposed on it; the
 *   structural record also shows they were produced by deliberate state
 *   action and are maintained by enforcement. The metrics describe the
 *   arrangement's operation, not the reading's justification of it.
 *
 * KEY AGENTS:
 *   - israeli_state_government: administrator (institutional/arbitrage) - enforces the arrangement, holds land and sovereignty
 *   - zionist_movement_organizations: administrator (organized/arbitrage) - acquires and holds land, channels immigration and diaspora money
 *   - jewish_israeli_citizens: primary beneficiary (organized/constrained) - collect sovereignty, land access, and refuge
 *   - jewish_refugees_and_olim: beneficiary (moderate/constrained) - receive refuge and citizenship
 *   - palestinian_refugees_and_descendants: target (powerless/trapped) - displaced and denied return
 *   - palestinian_citizens_of_israel: target (moderate/constrained) - national minority inside a Jewish state
 *   - palestinians_under_military_rule: target (powerless/trapped) - live under occupation, settlement, and blockade
 *   - palestinian_national_movement: excluded claimant (organized/constrained) - not seated in the legitimacy conversation
 *   - united_nations_and_international_community: analytical observer (institutional/analytical) - records principles but does not enforce them
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(zionist_legitimacy_basis__national_liberation_reading, 0.78).
domain_priors:suppression_score(zionist_legitimacy_basis__national_liberation_reading, 0.82).
domain_priors:theater_ratio(zionist_legitimacy_basis__national_liberation_reading, 0.55).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(zionist_legitimacy_basis__national_liberation_reading, extractiveness, 0.78).
narrative_ontology:constraint_metric(zionist_legitimacy_basis__national_liberation_reading, suppression_requirement, 0.82).
narrative_ontology:constraint_metric(zionist_legitimacy_basis__national_liberation_reading, theater_ratio, 0.55).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(zionist_legitimacy_basis__national_liberation_reading, accessibility_collapse, 0.7).
narrative_ontology:constraint_metric(zionist_legitimacy_basis__national_liberation_reading, resistance, 0.65).

% --- Constraint claim ---
narrative_ontology:constraint_claim(zionist_legitimacy_basis__national_liberation_reading, tangled_rope).
narrative_ontology:human_readable(zionist_legitimacy_basis__national_liberation_reading, "Zionist Legitimacy Basis - National Liberation Reading").
narrative_ontology:topic_domain(zionist_legitimacy_basis__national_liberation_reading, "political_history/nationalism/settler_colonialism_studies").

domain_priors:requires_active_enforcement(zionist_legitimacy_basis__national_liberation_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(zionist_legitimacy_basis__national_liberation_reading, 'a91ee212-08bf-4a81-96c2-f6bd7226c05f').
narrative_ontology:cs_kernel_codification('a91ee212-08bf-4a81-96c2-f6bd7226c05f', formalized).
narrative_ontology:cs_authority_grounding('a91ee212-08bf-4a81-96c2-f6bd7226c05f', lineage).
narrative_ontology:cs_interpretation_layer_present('a91ee212-08bf-4a81-96c2-f6bd7226c05f').
narrative_ontology:cs_reading_relation('a91ee212-08bf-4a81-96c2-f6bd7226c05f', zionist_legitimacy_basis__settler_colonial_reading, forecloses).
narrative_ontology:cs_reading_relation('a91ee212-08bf-4a81-96c2-f6bd7226c05f', zionist_legitimacy_basis__religious_restoration_reading, coexists_with).
narrative_ontology:cs_axiom('a91ee212-08bf-4a81-96c2-f6bd7226c05f', foundational, jewish_people_indigenous_returning_nation).
narrative_ontology:cs_axiom_status(jewish_people_indigenous_returning_nation, holdable).
narrative_ontology:cs_axiom_grounding('a91ee212-08bf-4a81-96c2-f6bd7226c05f', jewish_people_indigenous_returning_nation, empirically_contingent).
narrative_ontology:cs_axiom('a91ee212-08bf-4a81-96c2-f6bd7226c05f', foundational, persecuted_people_entitled_to_sovereign_refuge).
narrative_ontology:cs_axiom_status(persecuted_people_entitled_to_sovereign_refuge, holdable).
narrative_ontology:cs_axiom_grounding('a91ee212-08bf-4a81-96c2-f6bd7226c05f', persecuted_people_entitled_to_sovereign_refuge, deontological).
narrative_ontology:cs_reference_frame('a91ee212-08bf-4a81-96c2-f6bd7226c05f', jewish_national_self_determination_frame).
narrative_ontology:cs_drift_state('a91ee212-08bf-4a81-96c2-f6bd7226c05f', post_1967_contemporary, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('a91ee212-08bf-4a81-96c2-f6bd7226c05f', '').
narrative_ontology:cs_kernel_id(zionist_legitimacy_basis__national_liberation_reading, zionist_legitimacy_basis).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(zionist_legitimacy_basis__national_liberation_reading, jewish_israeli_citizens).
narrative_ontology:constraint_beneficiary(zionist_legitimacy_basis__national_liberation_reading, jewish_refugees_and_olim).
narrative_ontology:constraint_victim(zionist_legitimacy_basis__national_liberation_reading, palestinian_refugees_and_descendants).
narrative_ontology:constraint_victim(zionist_legitimacy_basis__national_liberation_reading, palestinian_citizens_of_israel).
narrative_ontology:constraint_victim(zionist_legitimacy_basis__national_liberation_reading, palestinians_under_military_rule).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the arrangement: controls borders, land allocation, immigration under the Law of Return, and the military. Its declared purpose is a Jewish and democratic state that serves as a refuge; it also administers military rule over Palestinians in the West Bank, a blockade and repeated wars in Gaza, and a land and residency regime that favors Jewish citizens. It can change the terms of the arrangement - settlement policy, citizenship rules, military orders - in ways no other seat can.
narrative_ontology:constraint_stakeholder(zionist_legitimacy_basis__national_liberation_reading, israeli_state_government, agenda_setter,
    institutional, generational, arbitrage, national).

% The World Zionist Organization, Jewish Agency, and Jewish National Fund raise diaspora money, acquire and hold land for Jewish use, and help select and absorb immigrants. They are formally non-state bodies, but their land holdings and settlement decisions shape who can live where, and their constituency is the Jewish people worldwide rather than the citizens of the state.
narrative_ontology:constraint_stakeholder(zionist_legitimacy_basis__national_liberation_reading, zionist_movement_organizations, agenda_setter,
    organized, generational, arbitrage, global).

% Hold sovereignty, a demographic majority, and access to land, water, and institutions. They serve in the military and bear its wars, taxes, and casualties; many hold second passports and could emigrate, but family and identity tie them to the country. They are internally stratified - Haredi, Mizrahi, Ethiopian, and Russian-speaking segments have very different incomes, service rates, and standing - so the benefit is real but unevenly distributed.
narrative_ontology:constraint_stakeholder(zionist_legitimacy_basis__national_liberation_reading, jewish_israeli_citizens, beneficiary,
    organized, biographical, constrained, national).

% Holocaust survivors, Jews expelled from Arab and Muslim lands, and later Ethiopian and post-Soviet arrivals received citizenship, refuge, and a state that would take them when other states would not. Absorption was unequal: Mizrahi and Ethiopian Jews were often routed to peripheral towns and faced discrimination, and Haredi and Russian-speaking arrivals have their own trajectories. Their benefit - a refuge - is the reading's central claim; their cost is absorption into institutions shaped by earlier European-Jewish settlers.
narrative_ontology:constraint_stakeholder(zionist_legitimacy_basis__national_liberation_reading, jewish_refugees_and_olim, beneficiary,
    moderate, biographical, constrained, global).

% About 700,000 people and several million descendants were displaced in 1948 and denied return by the state that took their land and property. They live in camps and cities in Jordan, Lebanon, Syria, the West Bank, and Gaza; citizenship varies by host state, and UNRWA provides services. Return is refused because it would end the Jewish majority, so they experience the refusal as permanent expulsion while the state's justification is demographic.
narrative_ontology:constraint_stakeholder(zionist_legitimacy_basis__national_liberation_reading, palestinian_refugees_and_descendants, payer,
    powerless, generational, trapped, regional).

% About a fifth of Israel's citizens. They lived under military administration until 1966, lost most of their land through expropriation, and remain a national minority in a state defined as Jewish. They vote, sit in parliament, and work in the economy, but face discrimination in land, planning, budgets, and employment; many have family among the refugees. Exit is limited: they are citizens of a state that classes them outside the Jewish nation.
narrative_ontology:constraint_stakeholder(zionist_legitimacy_basis__national_liberation_reading, palestinian_citizens_of_israel, payer,
    moderate, biographical, constrained, national).

% About five million people in the West Bank, East Jerusalem, and Gaza live under different degrees of military rule, settlement, closure, and - in Gaza - blockade and repeated war. They are subject to military courts, permits, and residency rules, and settlements have expanded on land they farmed. They are not citizens of the state that controls their lives, and their movement is restricted by Israel and by neighboring states.
narrative_ontology:constraint_stakeholder(zionist_legitimacy_basis__national_liberation_reading, palestinians_under_military_rule, payer,
    powerless, generational, trapped, regional).

% The PLO, the Palestinian Authority, Hamas, and other factions claim self-determination and the right of return. The legitimacy structure has not seated Palestinian consent as a party to the arrangement: negotiations under Oslo addressed limited self-rule, not the basis, and the movement is divided between those who accept a partitioned outcome and those who reject Israel's existence. It would object that the founding problem was solved by creating it, not by consulting it.
narrative_ontology:constraint_stakeholder(zionist_legitimacy_basis__national_liberation_reading, palestinian_national_movement, excluded,
    organized, generational, constrained, regional).

% Adopted the 1947 partition plan, recognized Israel, adopted Resolution 194 on return, and passes repeated General Assembly resolutions; the Security Council is shaped by US vetoes. It funds UNRWA and recognizes states, but has never enforced a settlement. It records principles that the parties do not implement.
narrative_ontology:constraint_stakeholder(zionist_legitimacy_basis__national_liberation_reading, united_nations_and_international_community, observer,
    institutional, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(zionist_legitimacy_basis__national_liberation_reading, jewish_israeli_citizens).
narrative_ontology:fixing_cost_class(zionist_legitimacy_basis__national_liberation_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Organizes a scattered and endangered minority into a self-governing polity with a refuge function: immigration absorption, a common language and welfare institutions, a defense force, and a democratic process among citizens.
% TRANSFER_FUNCTION: Moves land, water, and sovereign control from the Palestinian Arab population to the Jewish national project and its citizens; moves Palestinian labor into Israeli agriculture and construction, especially after 1967; moves diaspora donations, military service, and taxes from Jews abroad and citizens into the state; and moves refuge and citizenship to Jews who arrive.
% ABSENT_VOICES: Palestinian refugees and their descendants are outside the polity that defines the arrangement's legitimacy, represented only through an excluded national movement; within the Jewish world, Haredi anti-Zionists reject the state theologically and post-Zionist critics reject its national-majority basis, and neither is seated as an authoritative voice.
% DISAPPEARANCE_RATIONALE: The state's borders, land regime, immigration law, and military control all rest on this legitimacy structure. If it vanished overnight, the citizenship and refuge of more than seven million Jewish citizens, the status of more than five million Palestinians under Israeli control, and the claims of the refugees would all have to be renegotiated at once; the region's arrangements would visibly reorganize.
% FOUNDING_PROBLEM: A stateless and dispersed people subjected to recurring mass violence - pogroms, expulsions, and the Holocaust that killed about six million - had no sovereign refuge, no capacity for self-defense, and no state that would reliably admit them.
% FOUNDING_PROBLEM_CORROBORATION: The persecution is independently attested by historians of European antisemitism, by the records of Jewish communities uprooted from Arab lands, and by the 1947 international recognition of the problem - sources outside the benefiting parties. Whether the problem is still live is contested: the state and most Jewish organizations attest ongoing antisemitism and delegitimization; Palestinian historians, post-Zionist Israeli historians, and UN bodies attest that the problem was solved for Jews by creating a new one for Palestinians, and that a refuge no longer requires control over another people. Each side attests the half that serves it; the persecution is documented, the persistence is disputed.
narrative_ontology:disappearance_verdict(zionist_legitimacy_basis__national_liberation_reading, world_rearranges).
narrative_ontology:founding_problem_status(zionist_legitimacy_basis__national_liberation_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(zionist_legitimacy_basis__national_liberation_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(zionist_legitimacy_basis__national_liberation_reading, 'none', 1).
narrative_ontology:epsilon_provenance(zionist_legitimacy_basis__national_liberation_reading, 0.78, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(zionist_legitimacy_basis__national_liberation_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(zionist_legitimacy_basis__national_liberation_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(zionist_legitimacy_basis__national_liberation_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Base extractiveness (0.78) is high because the arrangement transfers land and sovereignty on a national scale and maintains military control over a non-citizen population; the series rises sharply at 1948 (displacement and military administration) and again after 1967 (occupation and settlement), with a plateau during the Oslo years when enforcement was partly delegated to the Palestinian Authority while settlements kept expanding. Suppression (0.82) is higher still because persistence depends on enforcement - military courts, permits, checkpoints, closures, the Gaza blockade - rather than on the consent of the governed. Theater ratio (0.55) is moderate and rising past the substitution threshold: the refuge and democratic functions are real, but the liberation account increasingly does rhetorical work that permanent rule over millions does not support. Accessibility collapse (0.7) records how far alternatives - binational state, return, a two-state settlement - have closed for the parties. Resistance (0.65) records sustained Palestinian resistance, regional wars, and internal Jewish dissent. The claimed type is tangled rope: a genuine coordination function (refuge and self-government) and an asymmetric transfer run through the same structure, held in place by active enforcement. The measurements share one time grid so no metric is backfilled from the endpoint.
 *
 * PERSPECTIVAL GAP:
 *   From the Jewish citizen seat the same institutions read as a normal democracy and a refuge - the constraint is the answer to persecution. From the refugee seat they read as the mechanism of permanent expulsion - the constraint is the cause of statelessness. From the Palestinian citizen seat the state is at once a democracy the person votes in and a structure that defines the person as not belonging to the nation. The engine computes these per-seat classifications from the declared power and exit data; this reading's legitimacy account addresses mainly the first seat's experience.
 *
 * DIRECTIONALITY LOGIC:
 *   The Jewish citizen and refugee seats are beneficiaries: land, immigration, and security institutions give them a refuge, a majority, and access to resources, so their directionality sits near the beneficiary end (low d), moderated for refugees by the costs of absorption. The Palestinian seats are targets: refugees are trapped by denial of return (near full target), those under military rule are trapped by permits and closures (near full target), and citizens of Israel are constrained rather than trapped because they hold formal rights while remaining subject to structural discrimination (high d, but lower than the trapped seats). The state and the Zionist organizations are agenda setters that administer the rules and can adjust them (arbitrage). The UN is analytic: it records principles without enforcing them. The gains of the land regime are administered by the state but accrue to the citizen collective, which is why the receipt surface names the citizens.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether the arrangement is coordination with costs (rope), a hybrid (tangled rope), or extraction with a coordination story (snare). The refuge function is real and ongoing - immigration continues, and the state admits Jews who have no other safe destination - so the coordination half is not mere theater; a pure snare would require the coordination story to be cover. But the transfer is also not incidental: the same institutions that absorb refugees expropriate land and refuse return, and the enforcement apparatus is not required by the refuge function. Tangled rope records both. Piton is ruled out because the function has not atrophied; if anything the enforcement has grown. The R5 interview is left contested: Jewish statelessness was solved for Jews while statelessness was created for Palestinians, so neither 'dead' nor 'live' is asserted, and the mismatch consumer is not triggered by a contested status - the resolution is left to evidence rather than to a narrative.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement among the readings of zionist_legitimacy_basis located - in the historical facts, in the normative principle, or in the characterization of the state''s structure?',
    'Author the sibling readings as separate constraints (settler_colonial_reading, religious_restoration_reading) and compare their structural data. The readings share many facts (immigration, the 1948 displacement, the occupation) and diverge on indigeneity, on the authority of divine promise, and on whether the state is a liberation or a colonial structure.',
    'If the disagreement is normative rather than empirical, no archival discovery can settle it and the corpus should record three stable readings rather than drift toward one. If it is empirical, the readings are competing hypotheses about one structure and one can be refuted.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Committer structure: this is the national_liberation_reading of kernel zionist_legitimacy_basis; sibling readings would relocate the same facts under a different legitimacy frame.').

omega_variable(
    indigenous_status_definition,
    'Does ''indigenous'' apply to a people with continuous ancestral and liturgical attachment but two millennia of demographic absence, and on which definition - prior occupancy, continuous presence, self-identification, or political subordination?',
    'Apply the criteria used in indigenous-rights law and in settler-colonial historiography uniformly to Jews and Palestinians; the answer differs by criterion.',
    'If indigeneity requires continuous demographic presence, the settler-colonial reading''s premise strengthens; if it rests on ancestral attachment and self-identification, the national-liberation reading''s premise strengthens. The classification of this constraint shifts with the definition.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(indigenous_status_definition, conceptual, 'Whether the Jewish people''s relation to the land counts as indigenous return.').

omega_variable(
    displacement_planned_or_war_contingent,
    'Was the 1948 Palestinian displacement the consequence of a defensive war, or was expulsion a deliberate policy of the new state?',
    'Declassified Israeli and British archives, the Plan Dalet text, village-level records (Deir Yassin, Tantura), and the New Historians'' work (Morris, Pappe) set against traditionalist accounts.',
    'If expulsion was deliberate, the war-consequence half of the reading weakens and the extractiveness measure should rise; if it was largely war contingent, the reading''s account of the origin is corroborated while the denial of return remains a separate transfer.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(displacement_planned_or_war_contingent, empirical, 'Causal attribution of the 1948 displacement.').

omega_variable(
    return_and_jewish_majority_tradeoff,
    'If the refugees were allowed to return, would the Jewish-majority state survive - and is a Jewish-majority state a legitimate requirement in the first place?',
    'Demographic projection for the factual half; for the normative half, deciding whether national self-determination includes a right to a demographic majority and whether return or compensation is compatible with it.',
    'A preference conflict, not a factual gap: if a Jewish majority is a legitimate requirement, the refusal of return is a coordination cost; if it is not, the refusal is the central transfer. The arrangement''s extractiveness moves a lot depending on the resolution.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(return_and_jewish_majority_tradeoff, preference, 'The normative core: demographic majority versus refugee return.').

omega_variable(
    authority_framing_under_determination,
    'Is the kernel''s authority best framed as lineage (continuity with ancestral and founding tradition), practice (the ongoing exercise of self-determination), or distributed (competing interpreters - courts, rabbinate, historians, the state)?',
    'Compare how the same legitimacy questions are adjudicated in the Law of Return, Supreme Court ''Jewish and democratic'' rulings, rabbinic conversion disputes, and historical scholarship; different framings yield different cs_structure classifications.',
    'Under a lineage framing the kernel is a tradition with an interpretive layer; under a distributed framing there is no single adjudicator and legitimacy is contested by design. The declared frame is lineage; the alternative would change interpretation_layer_present and the drift reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(authority_framing_under_determination, conceptual, 'cs_structure framing under-determination: lineage versus practice versus distributed authority.').

omega_variable(
    security_necessity_boundary,
    'How much of the enforcement apparatus is necessary for the security the reading invokes, and how much is domination that persists because it benefits its administrators?',
    'Compare military-rule functions across periods (the 1948-66 administration of Arab citizens versus the post-1967 occupation), the settlement enterprise''s relation to security, and the outcomes of withdrawals (Sinai, Gaza 2005).',
    'If most suppression is security-necessary, the arrangement is closer to coordination with costs; if most is domination, the transfer is the primary function and the reading''s coordination account weakens.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(security_necessity_boundary, empirical, 'Security necessity versus domination in the enforcement apparatus.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(zionist_legitimacy_basis__national_liberation_reading, 0, 127).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(zion_tr_t0, zionist_legitimacy_basis__national_liberation_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(zion_tr_t20, zionist_legitimacy_basis__national_liberation_reading, theater_ratio, 20, 0.25).
narrative_ontology:measurement(zion_tr_t51, zionist_legitimacy_basis__national_liberation_reading, theater_ratio, 51, 0.3).
narrative_ontology:measurement(zion_tr_t70, zionist_legitimacy_basis__national_liberation_reading, theater_ratio, 70, 0.35).
narrative_ontology:measurement(zion_tr_t93, zionist_legitimacy_basis__national_liberation_reading, theater_ratio, 93, 0.45).
narrative_ontology:measurement(zion_tr_t110, zionist_legitimacy_basis__national_liberation_reading, theater_ratio, 110, 0.5).
narrative_ontology:measurement(zion_tr_t127, zionist_legitimacy_basis__national_liberation_reading, theater_ratio, 127, 0.55).

% Extraction over time
narrative_ontology:measurement(zion_be_t0, zionist_legitimacy_basis__national_liberation_reading, base_extractiveness, 0, 0.25).
narrative_ontology:measurement(zion_be_t20, zionist_legitimacy_basis__national_liberation_reading, base_extractiveness, 20, 0.3).
narrative_ontology:measurement(zion_be_t51, zionist_legitimacy_basis__national_liberation_reading, base_extractiveness, 51, 0.65).
narrative_ontology:measurement(zion_be_t70, zionist_legitimacy_basis__national_liberation_reading, base_extractiveness, 70, 0.72).
narrative_ontology:measurement(zion_be_t93, zionist_legitimacy_basis__national_liberation_reading, base_extractiveness, 93, 0.7).
narrative_ontology:measurement(zion_be_t110, zionist_legitimacy_basis__national_liberation_reading, base_extractiveness, 110, 0.74).
narrative_ontology:measurement(zion_be_t127, zionist_legitimacy_basis__national_liberation_reading, base_extractiveness, 127, 0.78).

% Suppression requirement over time
narrative_ontology:measurement(zion_su_t0, zionist_legitimacy_basis__national_liberation_reading, suppression_requirement, 0, 0.1).
narrative_ontology:measurement(zion_su_t20, zionist_legitimacy_basis__national_liberation_reading, suppression_requirement, 20, 0.2).
narrative_ontology:measurement(zion_su_t51, zionist_legitimacy_basis__national_liberation_reading, suppression_requirement, 51, 0.55).
narrative_ontology:measurement(zion_su_t70, zionist_legitimacy_basis__national_liberation_reading, suppression_requirement, 70, 0.7).
narrative_ontology:measurement(zion_su_t93, zionist_legitimacy_basis__national_liberation_reading, suppression_requirement, 93, 0.68).
narrative_ontology:measurement(zion_su_t110, zionist_legitimacy_basis__national_liberation_reading, suppression_requirement, 110, 0.75).
narrative_ontology:measurement(zion_su_t127, zionist_legitimacy_basis__national_liberation_reading, suppression_requirement, 127, 0.82).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(zionist_legitimacy_basis__national_liberation_reading, identity_coordination).
narrative_ontology:affects_constraint(zionist_legitimacy_basis__national_liberation_reading, zionist_legitimacy_basis__religious_restoration_reading).
narrative_ontology:affects_constraint(zionist_legitimacy_basis__national_liberation_reading, zionist_legitimacy_basis__settler_colonial_reading).

% DUAL FORMULATION NOTE:
% The kernel zionist_legitimacy_basis decomposes into readings that share a referent - the standing arrangement - and differ in what grounds its legitimacy: national liberation (this file), divine restoration, and settler-colonial delegitimation. The family is linked because each reading is cited as evidence for and against the others; extractiveness differs across readings because they assess the same arrangement by different lights, not because the referent differs.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
