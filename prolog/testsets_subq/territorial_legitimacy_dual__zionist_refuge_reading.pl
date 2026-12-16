% ============================================================================
% CONSTRAINT STORY: territorial_legitimacy_dual__zionist_refuge_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_territorial_legitimacy_dual__zionist_refuge_reading, []).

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
 *   constraint_id: territorial_legitimacy_dual__zionist_refuge_reading
 *   human_readable: Israeli Sovereignty and Refuge-Based Territorial Legitimacy
 *   domain: political/international_relations/territorial_sovereignty
 *
 * SUMMARY:
 *   The sovereignty arrangement of the State of Israel as this reading
 *   understands it: a national home for a people that had been repeatedly
 *   persecuted and dispossessed, legitimated by the historical and religious
 *   tie to the land, by the refuge it provided, and by its acceptance of the
 *   1947 UN partition recommendation while the other side rejected it. Within
 *   this reading 1948 is settled and the boundaries beyond the 1949 armistice
 *   line are matters of security negotiation rather than founding legitimacy.
 *   As it operates, the arrangement is a state with elections, courts, and
 *   citizenship for most of its inhabitants, plus a military administration
 *   over the territories held since 1967, and a refugee population excluded
 *   from entry and return. This story measures the arrangement, not the
 *   reading's normative assessment of it.
 *
 * KEY AGENTS:
 *   - israeli_state_apparatus: primary agenda-setter (institutional/constrained) - administers sovereignty, military government, settlement planning, land records, and revenue
 *   - jewish_israeli_citizenry: primary beneficiary (organized/mobile) - receives security, self-government, and entry rights
 *   - settler_population: beneficiary (organized/constrained) - receives land, subsidies, and military protection beyond the armistice line
 *   - diaspora_jewish_communities: beneficiary (organized/mobile) - receives entry guarantee and cultural center without bearing residence costs
 *   - arab_citizens_of_israel: dual seat (organized/constrained) - citizen with rights who also bears discrimination and family separation
 *   - palestinians_under_military_administration: primary target (powerless/trapped) - governed without citizenship
 *   - gaza_population: primary target (powerless/trapped) - under blockade and war
 *   - palestinian_refugees: target and excluded seat (powerless/trapped) - no entry right, dispersed, status inherited
 *   - palestinian_national_authority: partial administrator and cost-bearer (organized/constrained)
 *   - united_states_patron_state: external agenda-setter (institutional/mobile) - provides aid and diplomatic cover
 *   - international_legal_institutions: analytical observer (institutional/analytical)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(territorial_legitimacy_dual__zionist_refuge_reading, 0.62).
domain_priors:suppression_score(territorial_legitimacy_dual__zionist_refuge_reading, 0.76).
domain_priors:theater_ratio(territorial_legitimacy_dual__zionist_refuge_reading, 0.34).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(territorial_legitimacy_dual__zionist_refuge_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(territorial_legitimacy_dual__zionist_refuge_reading, suppression_requirement, 0.76).
narrative_ontology:constraint_metric(territorial_legitimacy_dual__zionist_refuge_reading, theater_ratio, 0.34).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(territorial_legitimacy_dual__zionist_refuge_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(territorial_legitimacy_dual__zionist_refuge_reading, resistance, 0.62).

% --- Constraint claim ---
narrative_ontology:constraint_claim(territorial_legitimacy_dual__zionist_refuge_reading, tangled_rope).
narrative_ontology:human_readable(territorial_legitimacy_dual__zionist_refuge_reading, "Israeli Sovereignty and Refuge-Based Territorial Legitimacy").
narrative_ontology:topic_domain(territorial_legitimacy_dual__zionist_refuge_reading, "political/international_relations/territorial_sovereignty").

domain_priors:requires_active_enforcement(territorial_legitimacy_dual__zionist_refuge_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(territorial_legitimacy_dual__zionist_refuge_reading, '29c8c7b1-b175-4e42-a56e-29850695f946').
narrative_ontology:cs_kernel_codification('29c8c7b1-b175-4e42-a56e-29850695f946', formalized).
narrative_ontology:cs_authority_grounding('29c8c7b1-b175-4e42-a56e-29850695f946', lineage).
narrative_ontology:cs_interpretation_layer_present('29c8c7b1-b175-4e42-a56e-29850695f946').
narrative_ontology:cs_reading_relation('29c8c7b1-b175-4e42-a56e-29850695f946', territorial_legitimacy_dual__palestinian_autochthony_reading, coexists_with).
narrative_ontology:cs_reading_relation('29c8c7b1-b175-4e42-a56e-29850695f946', territorial_legitimacy_dual__two_state_coexistence_reading, influences).
narrative_ontology:cs_axiom('29c8c7b1-b175-4e42-a56e-29850695f946', foundational, refuge_from_persecution_grounds_statehood).
narrative_ontology:cs_axiom_status(refuge_from_persecution_grounds_statehood, holdable).
narrative_ontology:cs_axiom_grounding('29c8c7b1-b175-4e42-a56e-29850695f946', refuge_from_persecution_grounds_statehood, deontological).
narrative_ontology:cs_axiom('29c8c7b1-b175-4e42-a56e-29850695f946', foundational, partition_acceptance_confers_legal_title).
narrative_ontology:cs_axiom_status(partition_acceptance_confers_legal_title, holdable).
narrative_ontology:cs_axiom_grounding('29c8c7b1-b175-4e42-a56e-29850695f946', partition_acceptance_confers_legal_title, conventional).
narrative_ontology:cs_axiom('29c8c7b1-b175-4e42-a56e-29850695f946', secondary, divine_promise_corroborates_historical_tie).
narrative_ontology:cs_axiom_status(divine_promise_corroborates_historical_tie, holdable).
narrative_ontology:cs_axiom_grounding('29c8c7b1-b175-4e42-a56e-29850695f946', divine_promise_corroborates_historical_tie, theological).
narrative_ontology:cs_axiom('29c8c7b1-b175-4e42-a56e-29850695f946', secondary, beyond_armistice_lines_is_security_contingent).
narrative_ontology:cs_axiom_status(beyond_armistice_lines_is_security_contingent, holdable).
narrative_ontology:cs_axiom_grounding('29c8c7b1-b175-4e42-a56e-29850695f946', beyond_armistice_lines_is_security_contingent, instrumental).
narrative_ontology:cs_reference_frame('29c8c7b1-b175-4e42-a56e-29850695f946', partition_acceptance_1947_baseline).
narrative_ontology:cs_drift_state('29c8c7b1-b175-4e42-a56e-29850695f946', post_1967_occupation_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('29c8c7b1-b175-4e42-a56e-29850695f946', '').
narrative_ontology:cs_kernel_id(territorial_legitimacy_dual__zionist_refuge_reading, territorial_legitimacy_dual).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(territorial_legitimacy_dual__zionist_refuge_reading, jewish_israeli_citizenry).
narrative_ontology:constraint_beneficiary(territorial_legitimacy_dual__zionist_refuge_reading, settler_population).
narrative_ontology:constraint_beneficiary(territorial_legitimacy_dual__zionist_refuge_reading, diaspora_jewish_communities).
narrative_ontology:constraint_victim(territorial_legitimacy_dual__zionist_refuge_reading, arab_citizens_of_israel).
narrative_ontology:constraint_victim(territorial_legitimacy_dual__zionist_refuge_reading, palestinians_under_military_administration).
narrative_ontology:constraint_victim(territorial_legitimacy_dual__zionist_refuge_reading, gaza_population).
narrative_ontology:constraint_victim(territorial_legitimacy_dual__zionist_refuge_reading, palestinian_refugees).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(territorial_legitimacy_dual__zionist_refuge_reading, arab_citizens_of_israel).
narrative_ontology:constraint_victim(territorial_legitimacy_dual__zionist_refuge_reading, palestinian_national_authority).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Legislates citizenship and entry, runs the military government in the territories, plans and authorizes settlements, keeps land records, collects taxes and customs, and conducts diplomacy. It cannot walk away from the arrangement it administers: its choices are bounded by coalition politics, court rulings, external patrons, and the security budget. It holds the sovereignty gains and the revenue.
narrative_ontology:constraint_stakeholder(territorial_legitimacy_dual__zionist_refuge_reading, israeli_state_apparatus, agenda_setter,
    institutional, generational, constrained, national).

% Holds citizenship, votes, works in the economy, and receives security, welfare, and an entry right for Jewish relatives from abroad. Bears military service and exposure to attack. Many hold second passports and could emigrate; most do not.
narrative_ontology:constraint_stakeholder(territorial_legitimacy_dual__zionist_refuge_reading, jewish_israeli_citizenry, beneficiary,
    organized, biographical, mobile, national).

% Lives in communities beyond the 1949 armistice line in the West Bank and East Jerusalem. Holds Israeli citizenship while the Palestinian neighbors hold none; receives subsidized housing, municipal services, water allocation, and army protection. Relocation inside Israel is possible but means giving up home, community, and ideological commitment.
narrative_ontology:constraint_stakeholder(territorial_legitimacy_dual__zionist_refuge_reading, settler_population, beneficiary,
    organized, biographical, constrained, regional).

% Does not live under the arrangement but receives an entry-and-citizenship guarantee, a cultural center, and a diplomatic alignment. Its members bear the arrangement's costs only indirectly and can support or criticize it without the consequence of residence, which gives them a voice disproportionate to their exposure.
narrative_ontology:constraint_stakeholder(territorial_legitimacy_dual__zionist_refuge_reading, diaspora_jewish_communities, beneficiary,
    organized, generational, mobile, global).

% Holds citizenship and voting rights and receives public services, while facing discrimination in land allocation, budgeting, and employment; many are descendants of families displaced in 1948 and separated from relatives who are refugees, with family unification restricted. Few hold another citizenship they could use to leave, so their exit is limited by land, family, and language.
narrative_ontology:constraint_stakeholder(territorial_legitimacy_dual__zionist_refuge_reading, arab_citizens_of_israel, payer,
    organized, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(territorial_legitimacy_dual__zionist_refuge_reading, arab_citizens_of_israel, beneficiary).

% Lives in the West Bank under military law administered by the occupying state, with a limited Palestinian Authority handling some civil affairs. Permits govern movement, construction, water, and access to farmland; detentions run through military courts; settlers in the same territory live under a different legal system. There is no citizenship or national vote in the state that holds ultimate authority; exit means emigration that forfeits residency.
narrative_ontology:constraint_stakeholder(territorial_legitimacy_dual__zionist_refuge_reading, palestinians_under_military_administration, payer,
    powerless, biographical, trapped, regional).

% Lives in a territory under blockade and repeated military operations, governed by a local authority that controls neither borders, airspace, water, nor electricity. Residents cannot leave except through permits rarely granted, and the infrastructure of daily life has been repeatedly destroyed. They hold citizenship in no state and hold no vote over the power that governs their movement.
narrative_ontology:constraint_stakeholder(territorial_legitimacy_dual__zionist_refuge_reading, gaza_population, payer,
    powerless, biographical, trapped, local).

% Descendants of families displaced in 1948 and 1967, dispersed across camps and cities in several countries. They hold no Israeli entry or return right, and their property claims sit outside the sovereignty arrangement. Status is inherited across generations. Their practical options are naturalization elsewhere, resettlement programs, or remaining a refugee; few have any voice in the arrangement that determines their status.
narrative_ontology:constraint_stakeholder(territorial_legitimacy_dual__zionist_refuge_reading, palestinian_refugees, payer,
    powerless, generational, trapped, global).
narrative_ontology:stakeholder_secondary_role(territorial_legitimacy_dual__zionist_refuge_reading, palestinian_refugees, excluded).

% Administers limited self-government in parts of the West Bank: schools, police, courts, and some permits. It coordinates security with the Israeli military and depends on clearance revenue the Israeli treasury collects on its behalf, so its budget and movement are constrained by the sovereign. It sets policy in some domains while bearing the legitimacy cost of a population that sees it as both an authority and a subcontractor.
narrative_ontology:constraint_stakeholder(territorial_legitimacy_dual__zionist_refuge_reading, palestinian_national_authority, agenda_setter,
    organized, biographical, constrained, regional).
narrative_ontology:stakeholder_secondary_role(territorial_legitimacy_dual__zionist_refuge_reading, palestinian_national_authority, payer).

% Supplies military aid, arms, and diplomatic protection at the UN Security Council, and in return gets a strategic partner and domestic political returns. It can shape the arrangement's scope by what it funds or permits, and it bears almost none of the arrangement's costs; it can also disengage, which gives it leverage the resident parties do not have.
narrative_ontology:constraint_stakeholder(territorial_legitimacy_dual__zionist_refuge_reading, united_states_patron_state, agenda_setter,
    institutional, generational, mobile, global).

% Adjudicate and opine on the arrangement's legality through UN bodies, the International Court of Justice, the International Criminal Court, and human rights mechanisms. They issue advisory opinions, warrants, and resolutions but command no enforcement capacity over the arrangement; their authority is discursive and depends on the parties' willingness to be constrained.
narrative_ontology:constraint_stakeholder(territorial_legitimacy_dual__zionist_refuge_reading, international_legal_institutions, observer,
    institutional, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(territorial_legitimacy_dual__zionist_refuge_reading, israeli_state_apparatus).
narrative_ontology:fixing_cost_class(territorial_legitimacy_dual__zionist_refuge_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a single sovereign authority over a defined territory with an entry regime that has absorbed and housed large refugee populations, provides courts, security services, and civil administration to citizens, and governs the residents of the territories through military administration. For its citizen population it solves the problem of collective protection and self-rule after statelessness.
% TRANSFER_FUNCTION: Moves land, water, labor, and tax revenue from Palestinian residents of the territories toward the Israeli state and Jewish Israeli citizens; moves military and economic aid from external patrons into the state's security budget; moves immigration and diaspora donations into the citizen population.
% ABSENT_VOICES: Palestinian refugees, who hold no entry right and are dispersed outside the territory, and Palestinians under military administration, who are governed without citizenship or franchise, would object to the arrangement's legitimacy account and to its distribution. Arab citizens of Israel have formal voice but limited influence over the sovereignty question, and Israeli opponents of the occupation argue from a minority position.
% DISAPPEARANCE_RATIONALE: If the sovereignty arrangement vanished overnight, citizenship, property titles, refugee status, security provision, and the water and electricity systems would all have to reorganize; several million people's legal status and residence depend on it directly.
% FOUNDING_PROBLEM: A people that had faced repeated persecution, expulsion, and genocide needed a territory where it could govern itself and guarantee entry to other Jews. The Zionist movement located that territory in the historic homeland, and the 1947 UN partition plan gave the claim an international legal form that the Jewish side accepted and the Arab side rejected, with war following.
% FOUNDING_PROBLEM_CORROBORATION: The refuge component is corroborated from outside the benefiting parties by antisemitism monitoring bodies, refugee-absorption statistics, and immigration records. The claim that continued territorial control serves that founding problem is attested mainly by the state's own security establishment; historians and international legal bodies outside the benefiting parties dispute that the control is required by, rather than detached from, the founding problem.
narrative_ontology:disappearance_verdict(territorial_legitimacy_dual__zionist_refuge_reading, world_rearranges).
narrative_ontology:founding_problem_status(territorial_legitimacy_dual__zionist_refuge_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(territorial_legitimacy_dual__zionist_refuge_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(territorial_legitimacy_dual__zionist_refuge_reading, 'none', 1).
narrative_ontology:epsilon_provenance(territorial_legitimacy_dual__zionist_refuge_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(territorial_legitimacy_dual__zionist_refuge_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(territorial_legitimacy_dual__zionist_refuge_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(territorial_legitimacy_dual__zionist_refuge_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The metrics describe the arrangement's operation across the interval. Extractiveness (0.62) is substantial but not totalizing: the state delivers genuine security, courts, and welfare to citizens while transferring land, water, movement, and revenue away from a non-citizen population under military rule. Suppression (0.76) runs higher than extractiveness because persistence depends on active coercion - permits, checkpoints, administrative detention, the separation barrier, the blockade of Gaza - and on maintaining a demographic majority through entry law and the denial of return. Theater (0.34) is moderate: the security establishment faces real threats, but a share of the security discourse now does legitimating work for settlement expansion. Alternatives collapse at 0.55: two-state, confederation, and autonomy frameworks remain thinkable but are hard to reach given settlement geography. Resistance at 0.62 reflects the Palestinian national movement, legal challenges, and internal Israeli dissent. The claimed type is tangled_rope because coordination and extraction run through the same structure: the army that protects the citizen also administers the occupied. The time series run on one shared grid (1948, 1967, 1987, 2000, 2012, 2025) so every metric is authored at every examined point.
 *
 * PERSPECTIVAL GAP:
 *   From the state's seat the arrangement is self-government plus a defensive burden. From the settler's seat it is ordinary municipal life with an army at the edge of town. From the refugee's seat it is a permanent, inherited exclusion with no address to appeal to. From the West Bank resident's seat it is a military court system and a permit regime. The same checkpoint is protection, inconvenience, or domination depending on which seat you occupy; the engine should compute different classifications across these seats from the same structural data.
 *
 * DIRECTIONALITY LOGIC:
 *   The citizenry, the settlers, and the diaspora are declared beneficiaries: they receive security, land, and entry rights with low structural direction toward the constraint (d near the beneficiary end). The refugees, the West Bank population, and Gaza are declared victims: they bear the costs with trapped exits, pushing d toward the full-target end. Arab citizens of Israel sit between: citizenship gives them benefits, but discrimination, land dispossession, and family separation keep them paying. No directionality override is authored, because the power atom organized is shared with the beneficiary citizenry and settlers, and an override keyed to that atom would distort the beneficiary seats as well. The patron state and the legal institutions sit near the analytical end.
 *
 * MANDATROPHY ANALYSIS:
 *   Classifying as rope would make the military administration and the denial of return invisible as costs. Classifying as snare would deny the genuine refuge function and would represent the citizen population as pure extractors, when they are also protected by and dependent on the same structure. Tangled rope keeps both facts in view. On the R5 interview: the founding problem status is marked contested rather than dead, because the refuge problem is corroborated as live from outside the benefiting parties while the claim that territorial control serves it is not. Because the disappearance verdict is world_rearranges and the status is not dead, the mismatch consumer does not raise a capture flag; it would be the right outcome only if the state asserted a dead founding problem while the arrangement persisted.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement among the readings of the territorial_legitimacy_dual kernel actually located - in the description of the arrangement, in who benefits and pays, or only in the normative evaluation?',
    'Line up the structural data of the sibling readings (palestinian_autochthony_reading, two_state_coexistence_reading) against this one: if the seats and their roles invert, the disagreement is in beneficiary/victim assignment; if the seats match and only the verdicts differ, it is evaluative.',
    'If evaluative only, the readings share one arrangement description and their different extractiveness values are reading-indexed values over one referent; if structural, each reading is a genuinely different constraint and cross-reading comparisons of extractiveness are meaningless.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Locates the kernel disagreement; this constraint instantiates the zionist_refuge_reading.').

omega_variable(
    boundary_baseline_partition_vs_armistice,
    'Which boundary is the operative legitimacy baseline for this reading - the 1947 partition lines, the 1949 armistice lines, or the post-1967 status quo?',
    'Trace which boundary the reading''s own instruments treat as authoritative across the interval: the 1948 Declaration, UNSC 242''s ''secure and recognized boundaries'', the 2004 ICJ advisory opinion, and settlement policy documents.',
    'If the armistice line is the baseline, the settlements are practice drift from the reading''s own reference frame; if the status quo is the baseline, they are consolidation of it.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(boundary_baseline_partition_vs_armistice, empirical, 'Determines whether post-1967 settlement reads as drift or consolidation.').

omega_variable(
    divine_promise_weight,
    'How much of the reading''s legitimacy is carried by the divine-promise component once refuge necessity and partition acceptance are present?',
    'Examine whether the secular grounds stand alone in the reading''s own documents, and whether religious Zionist constituencies weight the covenant more heavily than the state''s legal instruments do.',
    'If the theological component is load-bearing, the reading''s authority grounding is lineage-theological and not responsive to evidence; if decorative, it is a conventional and deontological claim about refuge and legal title.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(divine_promise_weight, conceptual, 'Weighs theological against secular grounds within this reading.').

omega_variable(
    security_justification_vs_territorial_consolidation,
    'Does continued control of the territories address the security problem the founding claim names, or does it now produce part of that problem?',
    'Independent security assessment of withdrawal and continued-control scenarios, plus the record of settler-driven escalation and the military''s own threat estimates.',
    'If control is net security-negative, the reading''s own justifying premise is undermined from within: the costs borne by the payer seats would not be redeemed by the refuge and security account.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(security_justification_vs_territorial_consolidation, empirical, 'Tests the reading''s central justificatory claim from within.').

omega_variable(
    return_and_majority_compatibility,
    'Is a Jewish-majority refuge state compatible with any substantial implementation of Palestinian return?',
    'Demographic modeling under return scenarios of varying scale, compared against binational and confederal frameworks.',
    'If incompatible, this reading logically forecloses the return premise of the autochthony reading, and the reading relation should be forecloses rather than coexists_with.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(return_and_majority_compatibility, empirical, 'Tests whether refuge and return can coexist inside one framework.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(territorial_legitimacy_dual__zionist_refuge_reading, 1948, 2025).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(terr_tr_t1948, territorial_legitimacy_dual__zionist_refuge_reading, theater_ratio, 1948, 0.12).
narrative_ontology:measurement(terr_tr_t1967, territorial_legitimacy_dual__zionist_refuge_reading, theater_ratio, 1967, 0.2).
narrative_ontology:measurement(terr_tr_t1987, territorial_legitimacy_dual__zionist_refuge_reading, theater_ratio, 1987, 0.26).
narrative_ontology:measurement(terr_tr_t2000, territorial_legitimacy_dual__zionist_refuge_reading, theater_ratio, 2000, 0.32).
narrative_ontology:measurement(terr_tr_t2012, territorial_legitimacy_dual__zionist_refuge_reading, theater_ratio, 2012, 0.3).
narrative_ontology:measurement(terr_tr_t2025, territorial_legitimacy_dual__zionist_refuge_reading, theater_ratio, 2025, 0.34).

% Extraction over time
narrative_ontology:measurement(terr_be_t1948, territorial_legitimacy_dual__zionist_refuge_reading, base_extractiveness, 1948, 0.48).
narrative_ontology:measurement(terr_be_t1967, territorial_legitimacy_dual__zionist_refuge_reading, base_extractiveness, 1967, 0.55).
narrative_ontology:measurement(terr_be_t1987, territorial_legitimacy_dual__zionist_refuge_reading, base_extractiveness, 1987, 0.6).
narrative_ontology:measurement(terr_be_t2000, territorial_legitimacy_dual__zionist_refuge_reading, base_extractiveness, 2000, 0.6).
narrative_ontology:measurement(terr_be_t2012, territorial_legitimacy_dual__zionist_refuge_reading, base_extractiveness, 2012, 0.61).
narrative_ontology:measurement(terr_be_t2025, territorial_legitimacy_dual__zionist_refuge_reading, base_extractiveness, 2025, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(terr_su_t1948, territorial_legitimacy_dual__zionist_refuge_reading, suppression_requirement, 1948, 0.52).
narrative_ontology:measurement(terr_su_t1967, territorial_legitimacy_dual__zionist_refuge_reading, suppression_requirement, 1967, 0.65).
narrative_ontology:measurement(terr_su_t1987, territorial_legitimacy_dual__zionist_refuge_reading, suppression_requirement, 1987, 0.72).
narrative_ontology:measurement(terr_su_t2000, territorial_legitimacy_dual__zionist_refuge_reading, suppression_requirement, 2000, 0.7).
narrative_ontology:measurement(terr_su_t2012, territorial_legitimacy_dual__zionist_refuge_reading, suppression_requirement, 2012, 0.73).
narrative_ontology:measurement(terr_su_t2025, territorial_legitimacy_dual__zionist_refuge_reading, suppression_requirement, 2025, 0.76).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(territorial_legitimacy_dual__zionist_refuge_reading, identity_coordination).
narrative_ontology:affects_constraint(territorial_legitimacy_dual__zionist_refuge_reading, palestinian_autochthony_reading).
narrative_ontology:affects_constraint(territorial_legitimacy_dual__zionist_refuge_reading, two_state_coexistence_reading).

% DUAL FORMULATION NOTE:
% territorial_legitimacy_dual decomposes into three readings of one kernel. Each is a separate constraint with its own extractiveness because the readings assign the arrangement's seats differently (who is beneficiary, who pays) and locate the disagreement at different structural points. They share one referent arrangement but not one measurement.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
