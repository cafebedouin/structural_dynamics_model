% ============================================================================
% CONSTRAINT STORY: territorial_sovereignty_legitimacy__self_determination_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_territorial_sovereignty_legitimacy__self_determination_reading, []).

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
 *   constraint_id: territorial_sovereignty_legitimacy__self_determination_reading
 *   human_readable: Territorial Sovereignty Legitimacy (Self-Determination Reading)
 *   domain: political/international_relations
 *
 * SUMMARY:
 *   This constraint is one reading of the contested kernel
 *   territorial_sovereignty_legitimacy. On this reading, legitimate
 *   sovereignty over the territory between the Jordan and the sea derives
 *   from the self-determination of its resident population, and during the
 *   modern period (19th-20th centuries) that population was overwhelmingly
 *   Arab, with continuous residence predating Zionist immigration. The
 *   reading treats the 1947 partition plan as an imposition by external
 *   powers, frames the Israeli state as a settler-colonial project, and
 *   treats refugee return as restoration of the status quo ante rather than a
 *   concession. Per the epsilon-invariance principle this reading is a
 *   separate constraint from its siblings (covenant_continuity_reading,
 *   existential_matrix_reading); they are not described here and have their
 *   own epsilon, beneficiary sets, and stakeholders. The constraint modeled
 *   is the standing sovereignty arrangement, assessed from this reading's
 *   seat. The claim (tangled_rope) and the metrics are authored
 *   independently: the reading's own framework would call the arrangement
 *   colonial extraction, and that divergence between claim, reading, and
 *   metrics is the measurement the corpus exists to take, not an error to
 *   reconcile.
 *
 * KEY AGENTS:
 *   - israeli_state_governance: agenda setter (institutional/arbitrage) -- administers sovereignty, borders, land, and military government
 *   - jewish_israeli_citizenry: primary beneficiary (organized/mobile) -- holds the sovereignty being distributed
 *   - west_bank_settler_movement: beneficiary (organized/mobile) -- captures land and infrastructure in the West Bank
 *   - palestinian_arab_citizens_of_israel: payer with citizen benefit (moderate/constrained) -- formal citizenship, national exclusion
 *   - west_bank_palestinians: primary target (powerless/trapped) -- military occupation under a separate legal system
 *   - gazan_palestinians: primary target (powerless/trapped) -- blockade and military control
 *   - palestinian_refugees_displaced_1948_1967: primary target (powerless/identity_locked) -- return claim denied
 *   - united_nations_general_assembly: observer (organized/analytical) -- normative recommendations without enforcement
 *   - international_court_of_justice: observer (institutional/analytical) -- advisory opinions without enforcement
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(territorial_sovereignty_legitimacy__self_determination_reading, 0.82).
domain_priors:suppression_score(territorial_sovereignty_legitimacy__self_determination_reading, 0.85).
domain_priors:theater_ratio(territorial_sovereignty_legitimacy__self_determination_reading, 0.55).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(territorial_sovereignty_legitimacy__self_determination_reading, extractiveness, 0.82).
narrative_ontology:constraint_metric(territorial_sovereignty_legitimacy__self_determination_reading, suppression_requirement, 0.85).
narrative_ontology:constraint_metric(territorial_sovereignty_legitimacy__self_determination_reading, theater_ratio, 0.55).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(territorial_sovereignty_legitimacy__self_determination_reading, accessibility_collapse, 0.65).
narrative_ontology:constraint_metric(territorial_sovereignty_legitimacy__self_determination_reading, resistance, 0.72).

% --- Constraint claim ---
narrative_ontology:constraint_claim(territorial_sovereignty_legitimacy__self_determination_reading, tangled_rope).
narrative_ontology:human_readable(territorial_sovereignty_legitimacy__self_determination_reading, "Territorial Sovereignty Legitimacy (Self-Determination Reading)").
narrative_ontology:topic_domain(territorial_sovereignty_legitimacy__self_determination_reading, "political/international_relations").

domain_priors:requires_active_enforcement(territorial_sovereignty_legitimacy__self_determination_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(territorial_sovereignty_legitimacy__self_determination_reading, '8c75088b-2db1-43c9-a2f3-c733a0446665').
narrative_ontology:cs_kernel_codification('8c75088b-2db1-43c9-a2f3-c733a0446665', fixed_text).
narrative_ontology:cs_authority_grounding('8c75088b-2db1-43c9-a2f3-c733a0446665', distributed).
narrative_ontology:cs_reading_relation('8c75088b-2db1-43c9-a2f3-c733a0446665', territorial_sovereignty_legitimacy__covenant_continuity_reading, coexists_with).
narrative_ontology:cs_reading_relation('8c75088b-2db1-43c9-a2f3-c733a0446665', territorial_sovereignty_legitimacy__existential_matrix_reading, influences).
narrative_ontology:cs_axiom('8c75088b-2db1-43c9-a2f3-c733a0446665', foundational, resident_majority_self_determination_grounds_sovereignty).
narrative_ontology:cs_axiom_status(resident_majority_self_determination_grounds_sovereignty, holdable).
narrative_ontology:cs_axiom_grounding('8c75088b-2db1-43c9-a2f3-c733a0446665', resident_majority_self_determination_grounds_sovereignty, deontological).
narrative_ontology:cs_axiom('8c75088b-2db1-43c9-a2f3-c733a0446665', foundational, modern_period_residence_is_the_legitimacy_baseline).
narrative_ontology:cs_axiom_status(modern_period_residence_is_the_legitimacy_baseline, holdable).
narrative_ontology:cs_axiom_grounding('8c75088b-2db1-43c9-a2f3-c733a0446665', modern_period_residence_is_the_legitimacy_baseline, conventional).
narrative_ontology:cs_axiom('8c75088b-2db1-43c9-a2f3-c733a0446665', secondary, refugee_return_restores_status_quo_ante).
narrative_ontology:cs_axiom_status(refugee_return_restores_status_quo_ante, holdable).
narrative_ontology:cs_axiom_grounding('8c75088b-2db1-43c9-a2f3-c733a0446665', refugee_return_restores_status_quo_ante, deontological).
narrative_ontology:cs_reference_frame('8c75088b-2db1-43c9-a2f3-c733a0446665', resident_popular_sovereignty).
narrative_ontology:cs_drift_state('8c75088b-2db1-43c9-a2f3-c733a0446665', post_oslo_era, gap(repudiation_pressure, substantial, true)).
narrative_ontology:cs_created_at('8c75088b-2db1-43c9-a2f3-c733a0446665', '').
narrative_ontology:cs_kernel_id(territorial_sovereignty_legitimacy__self_determination_reading, territorial_sovereignty_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(territorial_sovereignty_legitimacy__self_determination_reading, jewish_israeli_citizenry).
narrative_ontology:constraint_beneficiary(territorial_sovereignty_legitimacy__self_determination_reading, west_bank_settler_movement).
narrative_ontology:constraint_victim(territorial_sovereignty_legitimacy__self_determination_reading, palestinian_arab_citizens_of_israel).
narrative_ontology:constraint_victim(territorial_sovereignty_legitimacy__self_determination_reading, west_bank_palestinians).
narrative_ontology:constraint_victim(territorial_sovereignty_legitimacy__self_determination_reading, gazan_palestinians).
narrative_ontology:constraint_victim(territorial_sovereignty_legitimacy__self_determination_reading, palestinian_refugees_displaced_1948_1967).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(territorial_sovereignty_legitimacy__self_determination_reading, palestinian_arab_citizens_of_israel).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers sovereignty over the territory: controls borders, the population registry, land allocation, water, the military government in the West Bank, and naturalization. The Law of Return grants citizenship to Jews worldwide while Palestinian entry and family unification are denied or conditional. It enforces the arrangement through courts, police, and army, and presents it as the exercise of Jewish self-determination and national security. It writes the rules, so leaving is not an option for this seat; changing the rules is.
narrative_ontology:constraint_stakeholder(territorial_sovereignty_legitimacy__self_determination_reading, israeli_state_governance, agenda_setter,
    institutional, generational, arbitrage, national).

% Holds the sovereignty the arrangement distributes: elects the government, is served by the state's courts, welfare, and economy, shares the majority's cultural dominance, and enjoys immigration and family-unification rights Palestinians do not. Many serve in the military and bear security costs, and some oppose the occupation. The arrangement subsidizes this seat rather than charging it, and emigration remains open.
narrative_ontology:constraint_stakeholder(territorial_sovereignty_legitimacy__self_determination_reading, jewish_israeli_citizenry, beneficiary,
    organized, biographical, mobile, national).

% Lives in settlements across the West Bank and East Jerusalem under Israeli civil law, connected by roads and infrastructure Palestinian residents cannot freely use. It captures land, water, and security budget, and its presence makes any sovereignty division harder. Settlers organize politically and ground their claim in the historic homeland, religious commandment, and security; they also carry the risk of living at the frontier.
narrative_ontology:constraint_stakeholder(territorial_sovereignty_legitimacy__self_determination_reading, west_bank_settler_movement, beneficiary,
    organized, generational, mobile, regional).

% About a fifth of Israel's citizens, with the vote and formal legal rights but documented inequality in land, budgets, and hiring, and a military administration within living memory (1948-1966). They are citizens of a state whose symbols and self-definition exclude their national collectivity, and their situation is tied to relatives under occupation and in exile. Leaving often means losing property and residency, so exit is constrained rather than open.
narrative_ontology:constraint_stakeholder(territorial_sovereignty_legitimacy__self_determination_reading, palestinian_arab_citizens_of_israel, payer,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(territorial_sovereignty_legitimacy__self_determination_reading, palestinian_arab_citizens_of_israel, beneficiary).

% Live under a military occupation administered by the Israeli army under a legal system separate from the settlers beside them, subject to permits for movement, wells, and construction, to land requisition, and to administrative detention. They hold no citizenship of any state. Residency rules and unattainable permits make exit practically closed, and the Palestinian Authority governs some urban areas without sovereignty.
narrative_ontology:constraint_stakeholder(territorial_sovereignty_legitimacy__self_determination_reading, west_bank_palestinians, payer,
    powerless, biographical, trapped, regional).

% Live under blockade and repeated military operations, with movement, airspace, and water controlled from outside. Most are descendants of refugees from 1948, and the surrounding states and the state controlling the perimeter close most exits. This seat is the most exposed to the arrangement's coercive face and has the least voice in it.
narrative_ontology:constraint_stakeholder(territorial_sovereignty_legitimacy__self_determination_reading, gazan_palestinians, payer,
    powerless, immediate, trapped, local).

% Displaced in 1948 and 1967 and their descendants, roughly six million registered with UNRWA, living in camps and cities across the region and beyond. Their return claim is affirmed by UNGA 194 and 3236 and denied in practice by the state holding their property. Many are stateless or hold restricted status in host states; the return claim constitutes their status, so exit from it depends on a settlement they cannot force.
narrative_ontology:constraint_stakeholder(territorial_sovereignty_legitimacy__self_determination_reading, palestinian_refugees_displaced_1948_1967, payer,
    powerless, generational, identity_locked, global).

% Deliberates and recommends. It adopted the 1947 partition plan over the Arab majority's objection, and later adopted resolutions affirming refugee return and Palestinian self-determination. It has no enforcement power, and both parties cite its resolutions selectively. It records positions and provides a forum, neither collecting from nor paying into the arrangement.
narrative_ontology:constraint_stakeholder(territorial_sovereignty_legitimacy__self_determination_reading, united_nations_general_assembly, observer,
    organized, generational, analytical, global).

% Adjudicates inter-state disputes and issues advisory opinions. Its 2004 opinion held the West Bank barrier contrary to international law, and its 2024 opinion held Israel's continued presence in the occupied territories unlawful, the settlements contrary to international law, and the treatment of Palestinians discriminatory. It has no enforcement arm; its findings are invoked by both parties and executed by neither automatically.
narrative_ontology:constraint_stakeholder(territorial_sovereignty_legitimacy__self_determination_reading, international_court_of_justice, observer,
    institutional, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(territorial_sovereignty_legitimacy__self_determination_reading, jewish_israeli_citizenry).
narrative_ontology:fixing_cost_class(territorial_sovereignty_legitimacy__self_determination_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Sovereignty supplies what no decentralized arrangement can: a final adjudicator of disputes, enforcement of contracts and criminal law, one border and currency regime, and providers of public goods across a territory where Ottoman imperial rule had collapsed and two national movements claimed the same land. The Mandate, the 1947 partition plan, and the Israeli state each attempted to solve the problem of who governs where.
% TRANSFER_FUNCTION: Moves sovereign authority, land title, water, budget, and the legitimate use of force from the Palestinian Arab residents (the demographic majority of Mandatory Palestine) to the Israeli state and its Jewish citizenry. Between roughly 700,000 and 750,000 people were displaced in 1948-49 and their property was absorbed; the refugees' return claim is the counter-claim the arrangement holds off.
% ABSENT_VOICES: The Arab majority of Mandatory Palestine was not a party to the 1947 General Assembly partition vote and rejected it. The 1948 refugees have never held a self-represented seat in sovereignty negotiations, and Gaza residents have no voice in the arrangements governing their borders, airspace, and water. Those absent would argue that a settlement which never sought the resident majority's consent fails the very principle it invokes.
% DISAPPEARANCE_RATIONALE: The order allocates citizenship, land, water, and political rights to millions of people and supports a refugee regime, a settlement system, and a body of international law built around it. If it vanished overnight, both the seats that collect and the seats that pay would find their world reorganized, not unchanged.
% FOUNDING_PROBLEM: After the collapse of Ottoman rule, two national movements claimed the same territory under incompatible self-determination claims, while the Mandate power's commitment to a Jewish national home conflicted with the resident Arab majority's demand for independence on majority-residence grounds.
% FOUNDING_PROBLEM_CORROBORATION: Attested from outside each beneficiary set: the League of Nations Mandates Commission and the 1937 Peel Commission documented Arab majority opposition; UNGA 194 and 3236 and the ICJ's 2004 and 2024 opinions attest the Palestinian return and self-determination claims from within the international legal system; Israeli and Palestinian historiography documents the 1948 displacement. The Israeli state attests the parallel founding problem of Jewish refuge and self-determination, which external parties dispute as a basis for sovereignty over the whole territory but not as a historical need.
narrative_ontology:disappearance_verdict(territorial_sovereignty_legitimacy__self_determination_reading, world_rearranges).
narrative_ontology:founding_problem_status(territorial_sovereignty_legitimacy__self_determination_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(territorial_sovereignty_legitimacy__self_determination_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(territorial_sovereignty_legitimacy__self_determination_reading, 'none', 1).
narrative_ontology:epsilon_provenance(territorial_sovereignty_legitimacy__self_determination_reading, 0.82, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(territorial_sovereignty_legitimacy__self_determination_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(territorial_sovereignty_legitimacy__self_determination_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(territorial_sovereignty_legitimacy__self_determination_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.82) is high because the arrangement transfers sovereignty, land, water, and political rights away from the resident Arab population and maintains a refugee exclusion regime. Suppression (0.85) is higher still because persistence rests on military government, occupation law, blockade, and denial of entry rather than on the governed population's consent. Theater (0.55) is substantial: the peace process, the language of a two-state solution alongside roughly 700,000 settlers, and the performance of self-determination through an authority without sovereignty are declaratory activity largely decoupled from the arrangement's operation. Accessibility collapse (0.65) is high but not complete: statelessness and closure foreclose most alternatives while international legal avenues remain open. Resistance (0.72) is high: two intifadas, legal campaigns, and recognition of Palestine by a large majority of UN member states. The claimed type is tangled_rope because a functioning state does coordinate a real society, including Arab citizens, while extracting asymmetrically from Palestinians; whether that coordination is genuine or cover is exactly what the engine's classification measures. The temporal series runs on one shared grid (1850, 1880, 1917, 1948, 1967, 1993, 2020) so every metric is authored at every point: the 1948 step records the displacement and property absorption, the 1967 step the occupation, and the post-1993 segment a flat-to-rising profile with rising theater as negotiation substituted for change.
 *
 * PERSPECTIVAL GAP:
 *   The same structure computes differently by seat. From the governance and citizenry seats the arrangement is legitimate coordination providing courts, welfare, and security to a national collective. From the West Bank, Gaza, and refugee seats it is an enforced exclusion denying political voice and return. The state holds the rules and can change them; the refugee and Gazan seats hold nothing but the claim itself. Arab citizens of Israel sit between: formal citizenship and some benefit, while their national collectivity is excluded from the state's self-definition and their relatives are under occupation. The engine computes per-seat types from power and exit; the authored claim does not adjudicate among them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries (jewish_israeli_citizenry, west_bank_settler_movement) sit near d=0: the arrangement allocates sovereignty, land, and immigration rights to them. The agenda setter (israeli_state_governance) also sits near the beneficiary end because it writes and enforces the rules. Victims (palestinian_arab_citizens_of_israel, west_bank_palestinians, gazan_palestinians, palestinian_refugees_displaced_1948_1967) sit toward d=1: they bear the transfer and their exits are constrained or closed, with the trapped seats nearer the full-target end than the constrained citizen seat, and the identity-locked refugee seat nearest of all because the return claim constitutes the status it cannot realize. The UNGA and ICJ are analytical seats at d approximately 0.5: they neither collect nor pay, and their opinions bind neither party. No directionality overrides are declared: the derivation from beneficiary/victim plus exit already produces these positions, and because overrides key on the power atom, the institutional atom shared by the state and the ICJ would be corrupted by any single override.
 *
 * MANDATROPHY ANALYSIS:
 *   There is a genuine mandatrophy question, but at the level of the Mandate rather than the sovereignty arrangement. The British Mandate's founding function was to prepare the territory for self-government; it atrophied into partition and ended in 1948 as an administrative form that outlived its coordinating purpose. The current arrangement's founding problem, two national movements claiming one land, is live, so the genealogy status is live rather than dead. Classification still matters for remedy: if the arrangement is genuine coordination plus extraction, constitutional remedies (equal citizenship, shared sovereignty, negotiated partition) are available; if it is extraction with coordination as cover, only power reversal would change it. This reading's framework pushes toward the extraction pole; the authored metrics describe a state that does coordinate while extracting, so tangled_rope is claimed at the arrangement level. The engine may compute a different type for the payer seats, which is the per-seat divergence the framework exists to record.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_identity,
    'Which reading of the territorial_sovereignty_legitimacy kernel is authoritative, and how would a sibling reading change this constraint''s structure?',
    'Cross-reading comparison: generate the covenant_continuity_reading and existential_matrix_reading as separate constraints and compare their epsilon, beneficiary sets, and temporal baselines against this one.',
    'The covenant reading makes the Jewish people the subject and extends the baseline to antiquity, inverting the beneficiary and victim structure; the existential reading makes legal argument subsidiary to security facts and would shift the arrangement toward a coordination or natural-fact reading on the security side.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_identity, conceptual, 'This constraint is one reading of a contested kernel; the sibling readings are separate constraints.').

omega_variable(
    territorial_unit_ambiguity,
    'Which territorial unit does the demographic-majority criterion apply to: Mandatory Palestine, Israel within the pre-1967 lines, the occupied territories, or the whole area between the Jordan and the sea?',
    'Specify the boundary convention and the population base (resident, citizen, or registered refugee) for each candidate unit and recompute the majority finding.',
    'Arabs were roughly two-thirds of Mandatory Palestine''s population by 1946 and a far larger share in 1922; Jews became a majority within the 1949 armistice lines after the 1948 displacement; in the whole area between the Jordan and the sea current counts are near parity. The legitimacy conclusion therefore depends on the unit chosen, and the reading''s strength varies with it.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(territorial_unit_ambiguity, empirical, 'The majority finding is boundary-dependent.').

omega_variable(
    refugee_inclusion_in_the_demographic_baseline,
    'Should the roughly six million UNRWA-registered refugees and their descendants be counted in the population for the self-determination criterion?',
    'Compare the majority finding under three conventions: present residents only, residents plus those with a recognized return right, and all persons with a registered claim.',
    'Inclusion strengthens the reading''s demographic claim but requires treating return as prior to the sovereignty question; exclusion makes the criterion depend on the success of the very displacement the reading contests.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(refugee_inclusion_in_the_demographic_baseline, conceptual, 'Whether the demographic majority is measured on residents or on all persons with a return claim.').

omega_variable(
    self_determination_universality,
    'Is self-determination a universal principle applying to both peoples, or a principle applied selectively to one?',
    'Test the principle symmetrically: apply the same majority-plus-residence criterion to Jews within Israel and to Arabs across the whole territory, and check whether the reading''s conclusion survives.',
    'If universal, the reading supports mutual claims (two states, or one shared state with equal rights) and the arrangement becomes a coordination problem between claimants; if applied to Arabs only, the criterion is partisan and the extraction structure stands more exposed.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(self_determination_universality, conceptual, 'Whether the self-determination criterion is applied symmetrically.').

omega_variable(
    coordination_vs_cover,
    'Is the Israeli state''s coordination function (courts, welfare, economy, services to Arab citizens) genuine coordination, or cover for extraction?',
    'Compare service delivery and rights for Arab citizens and for Palestinians under occupation; if the same structure delivers real public goods while extracting, it is hybrid coordination, and if the goods are incidental, it is pure extraction.',
    'Determines whether the remedy is constitutional (equal citizenship, shared sovereignty) or power-reversal, and determines whether the authored claim of tangled_rope or the reading''s own extraction claim is correct.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(coordination_vs_cover, empirical, 'Whether the state''s coordination is genuine or a cover story.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(territorial_sovereignty_legitimacy__self_determination_reading, 0, 170).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(terr_tr_t0, territorial_sovereignty_legitimacy__self_determination_reading, theater_ratio, 0, 0.15).
narrative_ontology:measurement(terr_tr_t30, territorial_sovereignty_legitimacy__self_determination_reading, theater_ratio, 30, 0.2).
narrative_ontology:measurement(terr_tr_t67, territorial_sovereignty_legitimacy__self_determination_reading, theater_ratio, 67, 0.35).
narrative_ontology:measurement(terr_tr_t98, territorial_sovereignty_legitimacy__self_determination_reading, theater_ratio, 98, 0.3).
narrative_ontology:measurement(terr_tr_t117, territorial_sovereignty_legitimacy__self_determination_reading, theater_ratio, 117, 0.4).
narrative_ontology:measurement(terr_tr_t143, territorial_sovereignty_legitimacy__self_determination_reading, theater_ratio, 143, 0.5).
narrative_ontology:measurement(terr_tr_t170, territorial_sovereignty_legitimacy__self_determination_reading, theater_ratio, 170, 0.55).

% Extraction over time
narrative_ontology:measurement(terr_be_t0, territorial_sovereignty_legitimacy__self_determination_reading, base_extractiveness, 0, 0.4).
narrative_ontology:measurement(terr_be_t30, territorial_sovereignty_legitimacy__self_determination_reading, base_extractiveness, 30, 0.42).
narrative_ontology:measurement(terr_be_t67, territorial_sovereignty_legitimacy__self_determination_reading, base_extractiveness, 67, 0.46).
narrative_ontology:measurement(terr_be_t98, territorial_sovereignty_legitimacy__self_determination_reading, base_extractiveness, 98, 0.72).
narrative_ontology:measurement(terr_be_t117, territorial_sovereignty_legitimacy__self_determination_reading, base_extractiveness, 117, 0.8).
narrative_ontology:measurement(terr_be_t143, territorial_sovereignty_legitimacy__self_determination_reading, base_extractiveness, 143, 0.8).
narrative_ontology:measurement(terr_be_t170, territorial_sovereignty_legitimacy__self_determination_reading, base_extractiveness, 170, 0.82).

% Suppression requirement over time
narrative_ontology:measurement(terr_su_t0, territorial_sovereignty_legitimacy__self_determination_reading, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(terr_su_t30, territorial_sovereignty_legitimacy__self_determination_reading, suppression_requirement, 30, 0.32).
narrative_ontology:measurement(terr_su_t67, territorial_sovereignty_legitimacy__self_determination_reading, suppression_requirement, 67, 0.45).
narrative_ontology:measurement(terr_su_t98, territorial_sovereignty_legitimacy__self_determination_reading, suppression_requirement, 98, 0.75).
narrative_ontology:measurement(terr_su_t117, territorial_sovereignty_legitimacy__self_determination_reading, suppression_requirement, 117, 0.84).
narrative_ontology:measurement(terr_su_t143, territorial_sovereignty_legitimacy__self_determination_reading, suppression_requirement, 143, 0.82).
narrative_ontology:measurement(terr_su_t170, territorial_sovereignty_legitimacy__self_determination_reading, suppression_requirement, 170, 0.85).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(territorial_sovereignty_legitimacy__self_determination_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(territorial_sovereignty_legitimacy__self_determination_reading, territorial_sovereignty_legitimacy__covenant_continuity_reading).
narrative_ontology:affects_constraint(territorial_sovereignty_legitimacy__self_determination_reading, territorial_sovereignty_legitimacy__existential_matrix_reading).

% DUAL FORMULATION NOTE:
% The three readings are one kernel decomposed by epsilon-invariance: each reading fixes its own temporal baseline, subject of self-determination, and beneficiary/victim structure, producing structurally distinct constraints with different epsilon. The links are mutual because each reading is used as evidence against the others in public argument.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
