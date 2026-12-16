% ============================================================================
% CONSTRAINT STORY: territorial_legitimacy__partition_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_territorial_legitimacy__partition_reading, []).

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
    narrative_ontology:measurement_basis/2,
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
 *   constraint_id: territorial_legitimacy__partition_reading
 *   human_readable: Territorial Legitimacy via International Partition and State Recognition (UN Resolution 181, 1949/1967 lines)
 *   domain: political/international_law
 *
 * SUMMARY:
 *   The partition reading holds that territorial legitimacy between the river
 *   and the sea derives from international legal partition and state
 *   recognition: UN Resolution 181 as the originating act, the 1949 armistice
 *   lines as the practical border, and the 1967 lines as the recognized
 *   boundary of a Palestinian state. On this reading both Israeli and
 *   Palestinian states are legitimate within recognized borders, settlements
 *   beyond the 1967 lines are illegitimate, and a two-state solution is
 *   structurally possible. The constraint described here is the standing
 *   territorial arrangement itself: a recognized-border legal order that
 *   coexists with, and is contradicted by, an ongoing military administration
 *   and settlement enterprise. The reading treats the legal framework as
 *   genuinely coordinating (title, admission, refugee registration,
 *   adjudication) while measuring heavy extraction from the Palestinians who
 *   live under it.
 *
 * KEY AGENTS:
 *   - israeli_state_government: agenda-setter and beneficiary (institutional/constrained) â administers the territory, holds recognized sovereignty, collects land, water, and strategic control
 *   - settlement_enterprise: beneficiary (organized/identity_locked) â holds and expands land beyond the 1967 lines with state subsidy and military protection
 *   - palestinian_authority: payer with limited recognition (organized/constrained) â administers fragments of the West Bank under revenue and movement constraints
 *   - palestinian_refugee_population: payer and excluded voice (powerless/trapped) â bears displacement costs, holds a return claim, sits outside the negotiating room
 *   - west_bank_palestinian_communities: payer (powerless/trapped) â live under permits, Area C planning limits, and settler violence
 *   - gaza_population: payer (powerless/trapped) â lives under blockade and war
 *   - un_security_council_members: agenda-setter (institutional/mobile) â sponsor, veto, and arm the framework without bearing its costs
 *   - recognition_extending_states: agenda-setter (organized/mobile) â confer Palestinian statehood status within the 1967 lines
 *   - israeli_peace_and_rights_organizations: excluded voice (organized/mobile) â document and litigate against the arrangement without setting its agenda
 *   - international_court_of_justice: observer (institutional/analytical) â interprets the framework without enforcement power
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(territorial_legitimacy__partition_reading, 0.8).
domain_priors:suppression_score(territorial_legitimacy__partition_reading, 0.88).
domain_priors:theater_ratio(territorial_legitimacy__partition_reading, 0.55).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(territorial_legitimacy__partition_reading, extractiveness, 0.8).
narrative_ontology:constraint_metric(territorial_legitimacy__partition_reading, suppression_requirement, 0.88).
narrative_ontology:constraint_metric(territorial_legitimacy__partition_reading, theater_ratio, 0.55).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(territorial_legitimacy__partition_reading, accessibility_collapse, 0.62).
narrative_ontology:constraint_metric(territorial_legitimacy__partition_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(territorial_legitimacy__partition_reading, tangled_rope).
narrative_ontology:human_readable(territorial_legitimacy__partition_reading, "Territorial Legitimacy via International Partition and State Recognition (UN Resolution 181, 1949/1967 lines)").
narrative_ontology:topic_domain(territorial_legitimacy__partition_reading, "political/international_law").

domain_priors:requires_active_enforcement(territorial_legitimacy__partition_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(territorial_legitimacy__partition_reading, 'aae8d52e-688d-43e4-b946-8e8b5973b516').
narrative_ontology:cs_kernel_codification('aae8d52e-688d-43e4-b946-8e8b5973b516', formalized).
narrative_ontology:cs_authority_grounding('aae8d52e-688d-43e4-b946-8e8b5973b516', distributed).
narrative_ontology:cs_reading_relation('aae8d52e-688d-43e4-b946-8e8b5973b516', territorial_legitimacy__security_necessity_reading, influences).
narrative_ontology:cs_reading_relation('aae8d52e-688d-43e4-b946-8e8b5973b516', territorial_legitimacy__indigenous_continuity_reading, coexists_with).
narrative_ontology:cs_axiom('aae8d52e-688d-43e4-b946-8e8b5973b516', foundational, recognition_within_recognized_borders_confers_sovereign_title).
narrative_ontology:cs_axiom_status(recognition_within_recognized_borders_confers_sovereign_title, holdable).
narrative_ontology:cs_axiom_grounding('aae8d52e-688d-43e4-b946-8e8b5973b516', recognition_within_recognized_borders_confers_sovereign_title, conventional).
narrative_ontology:cs_axiom('aae8d52e-688d-43e4-b946-8e8b5973b516', foundational, settlement_beyond_1967_lines_illegitimate).
narrative_ontology:cs_axiom_status(settlement_beyond_1967_lines_illegitimate, holdable).
narrative_ontology:cs_axiom_grounding('aae8d52e-688d-43e4-b946-8e8b5973b516', settlement_beyond_1967_lines_illegitimate, deontological).
narrative_ontology:cs_reference_frame('aae8d52e-688d-43e4-b946-8e8b5973b516', international_legal_partition_order).
narrative_ontology:cs_drift_state('aae8d52e-688d-43e4-b946-8e8b5973b516', post_2024_icj_advisory_opinion_and_recognition_wave, gap(practice_drift, severe, true)).
narrative_ontology:cs_created_at('aae8d52e-688d-43e4-b946-8e8b5973b516', '').
narrative_ontology:cs_kernel_id(territorial_legitimacy__partition_reading, territorial_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(territorial_legitimacy__partition_reading, israeli_state_government).
narrative_ontology:constraint_beneficiary(territorial_legitimacy__partition_reading, settlement_enterprise).
narrative_ontology:constraint_victim(territorial_legitimacy__partition_reading, palestinian_refugee_population).
narrative_ontology:constraint_victim(territorial_legitimacy__partition_reading, west_bank_palestinian_communities).
narrative_ontology:constraint_victim(territorial_legitimacy__partition_reading, gaza_population).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(territorial_legitimacy__partition_reading, palestinian_authority).
narrative_ontology:constraint_vindicates(territorial_legitimacy__partition_reading, inadmissibility_of_territorial_acquisition_by_force).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the territory between the river and the sea through military government, planning committees, the land registry, and border control, and holds recognized statehood within the 1949 lines and beyond. It collects the practical gains of the arrangement (land, water, strategic depth, labor access) while bearing security and diplomatic costs. It could implement the recognized-border framework or continue the settlement track; domestic coalitions and security doctrine constrain that choice, and recognition by other states has not been conditioned on which it chooses.
narrative_ontology:constraint_stakeholder(territorial_legitimacy__partition_reading, israeli_state_government, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(territorial_legitimacy__partition_reading, israeli_state_government, beneficiary).

% Israeli citizens and municipal bodies living in West Bank and East Jerusalem settlements, sustained by state subsidies, dedicated roads, water allocation, and military protection. It gains land and subsidized housing from the arrangement's operation; residents are ideologically and residentially committed, so leaving would mean abandoning homes, communities, and a worldview. Under the partition reading its presence beyond the line is illegitimate, which makes its continuation the framework's central failure.
narrative_ontology:constraint_stakeholder(territorial_legitimacy__partition_reading, settlement_enterprise, beneficiary,
    organized, generational, identity_locked, regional).

% Holds limited self-rule in parts of the West Bank, receives donor funds and tax transfers controlled by Israel, and coordinates security with the occupying power. It gains recognition status and public-sector employment while its jurisdiction, movement, and revenues are bounded by the arrangement. It can negotiate, build institutions, or dissolve; dissolution would end the services it provides, and confrontation has brought closures and withheld revenues.
narrative_ontology:constraint_stakeholder(territorial_legitimacy__partition_reading, palestinian_authority, payer,
    organized, biographical, constrained, regional).

% Descendants of those displaced in 1948 and 1967, registered with UNRWA across Gaza, the West Bank, Jordan, Lebanon, and Syria, holding a return claim under Resolution 194. They bear the arrangement's costs without a seat at the negotiations that define its borders; their status is derivative of the partition framework and would be redefined by any final settlement. They are formally outside the room where the two-state framework is discussed.
narrative_ontology:constraint_stakeholder(territorial_legitimacy__partition_reading, palestinian_refugee_population, payer,
    powerless, generational, trapped, global).
narrative_ontology:stakeholder_secondary_role(territorial_legitimacy__partition_reading, palestinian_refugee_population, excluded).

% Farmers and town residents living under military administration, permit regimes, and Area C planning restrictions, adjacent to expanding settlements. They lose land, water, and movement access through the arrangement's operation while gaining some municipal services and employment in Israeli labor markets. Exit would mean emigration; remaining means continuous negotiation with administrative authorities over building permits, access, and protection from settler violence.
narrative_ontology:constraint_stakeholder(territorial_legitimacy__partition_reading, west_bank_palestinian_communities, payer,
    powerless, biographical, trapped, local).

% Lives under blockade and repeated war, with movement, imports, and fishing restricted, and in the final measurement year under direct military operations. It bears the heaviest physical costs of the arrangement while the political framework that determines its status is negotiated elsewhere. Exit is effectively closed by closure and by the surrounding states' refusal of mass displacement.
narrative_ontology:constraint_stakeholder(territorial_legitimacy__partition_reading, gaza_population, payer,
    powerless, biographical, trapped, local).

% The permanent members sponsor, veto, and enforce (or decline to enforce) the partition and recognition framework through Chapter VI and VII instruments, arms transfers, and diplomatic cover. They set the agenda of what counts as a legitimate territorial outcome while bearing little of the arrangement's costs. Their interests in regional order, alliance politics, and energy shape whether the recognized-border framework is ever enforced.
narrative_ontology:constraint_stakeholder(territorial_legitimacy__partition_reading, un_security_council_members, agenda_setter,
    institutional, generational, mobile, global).

% States that recognize Palestinian statehood within the 1967 lines, following the 2012 General Assembly status resolution and a 2024 wave of bilateral recognitions. They confer the legal status the partition reading treats as foundational, bear little cost for recognizing, and gain standing with international-law constituencies. Their recognition changes legal status without changing ground control.
narrative_ontology:constraint_stakeholder(territorial_legitimacy__partition_reading, recognition_extending_states, agenda_setter,
    organized, biographical, mobile, global).

% Israeli citizens and civil-society organizations who oppose the occupation and support partition or equal rights. They have access to courts, parliament, and media, and bear social and political costs for their positions, but they do not set the agenda that administers the arrangement. Their documentation and litigation feed the record that the international legal bodies rely on.
narrative_ontology:constraint_stakeholder(territorial_legitimacy__partition_reading, israeli_peace_and_rights_organizations, excluded,
    organized, biographical, mobile, national).

% The UN's principal judicial organ, which in 2004 found the separation barrier contrary to international law and in 2024 found Israel's continued presence unlawful and settlements in violation of the Fourth Geneva Convention. It interprets the framework without enforcement power, so its opinions set the authoritative reading while leaving implementation to the Security Council and states. It neither collects nor pays.
narrative_ontology:constraint_stakeholder(territorial_legitimacy__partition_reading, international_court_of_justice, observer,
    institutional, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(territorial_legitimacy__partition_reading, israeli_state_government).
narrative_ontology:fixing_cost_class(territorial_legitimacy__partition_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared legal grammar for territorial title and state recognition: borders can be specified, states admitted to the UN, refugee status registered, disputes taken to adjudication, and claims negotiated without each party having to prove title by force. It coordinates the expectations of states, the two national movements, and aid institutions around the same territorial referents.
% TRANSFER_FUNCTION: Moves land, water, labor access, and political control from Palestinians in the West Bank, Gaza, and the refugee population toward the Israeli state and settlement enterprise; moves recognition status and aid from the international community toward Israeli and Palestinian authorities, unequally, since Israel's statehood is universally recognized and Palestine's is partial.
% ABSENT_VOICES: Palestinian refugees in the diaspora, Gaza's population under blockade, and Hamas are outside the framework's negotiating seats; they would demand return, an end to closure, or reject partition outright. Israeli settlers' interests are represented through the state, while Israeli dissent organizations are present but excluded from the governing agenda, and Palestinian civil society is consulted only marginally.
% DISAPPEARANCE_RATIONALE: If the partition and recognition framework vanished overnight, the armistice lines, UNRWA registration, recognition statuses, and the two-state vocabulary would lose their referents. The parties would have to establish title by other means (force, bilateral deals, or a single-state or confederal arrangement), and refugee status and aid flows would collapse.
% FOUNDING_PROBLEM: In 1947 the British Mandate was ending with two national movements claiming the same territory and no agreed sovereign. The international community sought a legal partition that would settle title without endless war.
% FOUNDING_PROBLEM_CORROBORATION: Both national movements attest the competing-claims problem is live, as does the UN record of 1947. The partition reading's claim that partition remains the solution is corroborated by the 2012 General Assembly status resolution, the 2024 ICJ advisory opinion, and the 2024 recognitions, but rejected by the two governing parties to the dispute: the Israeli government pursues settlement and annexation, and Hamas rejects partition. No party collecting the arrangement's gains attests that partition is still the operative solution.
narrative_ontology:disappearance_verdict(territorial_legitimacy__partition_reading, world_rearranges).
narrative_ontology:founding_problem_status(territorial_legitimacy__partition_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(territorial_legitimacy__partition_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(territorial_legitimacy__partition_reading, 'none', 1).
narrative_ontology:epsilon_provenance(territorial_legitimacy__partition_reading, 0.8, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(territorial_legitimacy__partition_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(territorial_legitimacy__partition_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(territorial_legitimacy__partition_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is high (0.80 at the end of the interval) because the arrangement transfers land, water, movement, and political control from Palestinians to the Israeli state and settlement enterprise while the recognized-border framework stays nominally authoritative. Suppression is higher (0.88) because persistence rests on military administration, closures, detention, and blockade rather than on the consent of the governed. Theater is substantial (0.55): recognition declarations, negotiation rounds, and UN resolutions without enforcement coexist with real legal and administrative functions, so a large share of activity signals an outcome it does not deliver. Accessibility collapse (0.62) and resistance (0.60) reflect that alternatives are pressed but not closed: emigration, litigation, armed resistance, and recognition diplomacy remain available at high cost. The claimed type is tangled rope on the reading's own logic: the legal order genuinely coordinates title and recognition while the same structure distributes costs asymmetrically. The metrics are authored independently of the claim; if the engine computes a more extractive type, that divergence is the measurement.
 *
 * PERSPECTIVAL GAP:
 *   From the Israeli state seat the arrangement is a recognized-border order with security costs and a legal process that treats its claims seriously. From the Palestinian seats it is an administered occupation whose legal protections arrive slowly, partially, or not at all. The same institutions that deliver recognition to one side deliver permits, closures, and land loss to the other, so the seats compute different directionalities from one structure.
 *
 * DIRECTIONALITY LOGIC:
 *   The Israeli state collects the arrangement's gains and holds the administration, so it sits near the beneficiary end (low d); the settlement enterprise receives land, subsidies, and protection, and its identity-locked residents sit even closer to the beneficiary end. Refugee, West Bank, and Gaza communities bear the costs, are governed without consent, and have trapped exits, so they sit near the target end (high d). The Palestinian Authority is intermediate: it collects donor funds and recognition status while its jurisdiction, revenues, and movement remain bounded by the occupying power. Security Council members and recognition-extending states are mobile agenda-setters with little cost exposure; the ICJ is analytical, neither collecting nor paying.
 *
 * MANDATROPHY ANALYSIS:
 *   The partition mandate may have outlived its function or may remain the only non-violent structure available. If the two-state framework is dead but continues as diplomatic performance, the arrangement is a mandatrophic shell maintained for lack of an alternative. If partition is still the only path that avoids either permanent domination or a single binational state, the framework is doing real coordination work. The evidence cuts both ways: recognition expanded in 2012 and 2024 while settlements expanded over the same period, and the ICJ affirmed the legal framework in 2024 while the Security Council did not enforce it. The R5 answer records the founding problem as live, not dead, because the competing claims persist regardless of which reading of them prevails.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_partition_legitimacy,
    'territorial_legitimacy is a contested kernel and this story is the partition_reading: where is the disagreement with the sibling readings structurally located, and does it change the constraint''s beneficiary and victim structure or only its justification?',
    'Compare the three readings'' axioms and beneficiary sets: partition locates legitimacy in recognition within borders; indigenous continuity in habitation and self-determination with return; security necessity in defensive control and strategic depth.',
    'If the readings converge on the same payers and the same enforcement while differing only in justification, the kernel dispute is superstructural; if they produce different victim sets (return-based versus border-based), they are genuinely different constraints.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_partition_legitimacy, conceptual, 'Kernel-reading provenance: territorial_legitimacy / partition_reading / siblings security_necessity_reading and indigenous_continuity_reading.').

omega_variable(
    recognition_operational_efficacy,
    'Does state recognition within the partition framework actually constrain territorial behavior, or does it register status while ground control proceeds unchanged?',
    'Compare recognition events (2012 UNGA observer state, 2024 bilateral recognitions) against settlement population, land control, and closure metrics before and after.',
    'If recognition has no operational effect, the coordination component is largely theatrical and the arrangement moves toward snare or piton; if it does, the tangled-rope coordination reading is supported.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(recognition_operational_efficacy, empirical, 'Whether recognition changes ground control or only legal status.').

omega_variable(
    border_referent_ambiguity,
    'Which line is the recognized border: the 1949 armistice line, the 1967 line, or the Resolution 181 partition lines?',
    'Legal analysis of the armistice agreements, UN resolutions, and recognition instruments; states'' recognition statements specify 1967 lines while 181''s lines differ substantially.',
    'The referent determines the size of the territory judged illegitimate, the affected victim set (East Jerusalem, the Latrun corridor, Galilee), and whether the two states described are territorially viable.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(border_referent_ambiguity, conceptual, 'Which territorial line the partition reading''s legitimacy claim refers to.').

omega_variable(
    coordination_versus_extraction,
    'Is the international legal framework a genuine coordination mechanism being violated, or the legitimating cover for an extraction regime?',
    'Test whether the framework delivers protection to the paying parties independent of the beneficiaries'' interests: do UNRWA, ICJ proceedings, ICC warrants, or recognition alter land, movement, or detention outcomes?',
    'If protection is independent and partial, the constraint is a tangled rope; if the framework only legitimates, it is a snare; if it is maintained theatrically after function has atrophied, it is a piton.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(coordination_versus_extraction, empirical, 'Whether the legal order coordinates or legitimates.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(territorial_legitimacy__partition_reading, 0, 76).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(terr_tr_t0, territorial_legitimacy__partition_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement_basis(terr_tr_t0, observed).
narrative_ontology:measurement(terr_tr_t19, territorial_legitimacy__partition_reading, theater_ratio, 19, 0.25).
narrative_ontology:measurement_basis(terr_tr_t19, observed).
narrative_ontology:measurement(terr_tr_t39, territorial_legitimacy__partition_reading, theater_ratio, 39, 0.35).
narrative_ontology:measurement_basis(terr_tr_t39, observed).
narrative_ontology:measurement(terr_tr_t44, territorial_legitimacy__partition_reading, theater_ratio, 44, 0.42).
narrative_ontology:measurement_basis(terr_tr_t44, observed).
narrative_ontology:measurement(terr_tr_t51, territorial_legitimacy__partition_reading, theater_ratio, 51, 0.45).
narrative_ontology:measurement_basis(terr_tr_t51, observed).
narrative_ontology:measurement(terr_tr_t62, territorial_legitimacy__partition_reading, theater_ratio, 62, 0.5).
narrative_ontology:measurement_basis(terr_tr_t62, observed).
narrative_ontology:measurement(terr_tr_t76, territorial_legitimacy__partition_reading, theater_ratio, 76, 0.55).
narrative_ontology:measurement_basis(terr_tr_t76, observed).

% Extraction over time
narrative_ontology:measurement(terr_be_t0, territorial_legitimacy__partition_reading, base_extractiveness, 0, 0.55).
narrative_ontology:measurement_basis(terr_be_t0, observed).
narrative_ontology:measurement(terr_be_t19, territorial_legitimacy__partition_reading, base_extractiveness, 19, 0.62).
narrative_ontology:measurement_basis(terr_be_t19, observed).
narrative_ontology:measurement(terr_be_t39, territorial_legitimacy__partition_reading, base_extractiveness, 39, 0.7).
narrative_ontology:measurement_basis(terr_be_t39, observed).
narrative_ontology:measurement(terr_be_t44, territorial_legitimacy__partition_reading, base_extractiveness, 44, 0.66).
narrative_ontology:measurement_basis(terr_be_t44, observed).
narrative_ontology:measurement(terr_be_t51, territorial_legitimacy__partition_reading, base_extractiveness, 51, 0.75).
narrative_ontology:measurement_basis(terr_be_t51, observed).
narrative_ontology:measurement(terr_be_t62, territorial_legitimacy__partition_reading, base_extractiveness, 62, 0.78).
narrative_ontology:measurement_basis(terr_be_t62, observed).
narrative_ontology:measurement(terr_be_t76, territorial_legitimacy__partition_reading, base_extractiveness, 76, 0.8).
narrative_ontology:measurement_basis(terr_be_t76, observed).

% Suppression requirement over time
narrative_ontology:measurement(terr_su_t0, territorial_legitimacy__partition_reading, suppression_requirement, 0, 0.5).
narrative_ontology:measurement_basis(terr_su_t0, observed).
narrative_ontology:measurement(terr_su_t19, territorial_legitimacy__partition_reading, suppression_requirement, 19, 0.6).
narrative_ontology:measurement_basis(terr_su_t19, observed).
narrative_ontology:measurement(terr_su_t39, territorial_legitimacy__partition_reading, suppression_requirement, 39, 0.7).
narrative_ontology:measurement_basis(terr_su_t39, observed).
narrative_ontology:measurement(terr_su_t44, territorial_legitimacy__partition_reading, suppression_requirement, 44, 0.62).
narrative_ontology:measurement_basis(terr_su_t44, observed).
narrative_ontology:measurement(terr_su_t51, territorial_legitimacy__partition_reading, suppression_requirement, 51, 0.78).
narrative_ontology:measurement_basis(terr_su_t51, observed).
narrative_ontology:measurement(terr_su_t62, territorial_legitimacy__partition_reading, suppression_requirement, 62, 0.8).
narrative_ontology:measurement_basis(terr_su_t62, observed).
narrative_ontology:measurement(terr_su_t76, territorial_legitimacy__partition_reading, suppression_requirement, 76, 0.88).
narrative_ontology:measurement_basis(terr_su_t76, observed).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(territorial_legitimacy__partition_reading, resource_allocation).
narrative_ontology:affects_constraint(territorial_legitimacy__partition_reading, territorial_legitimacy__security_necessity_reading).
narrative_ontology:affects_constraint(territorial_legitimacy__partition_reading, territorial_legitimacy__indigenous_continuity_reading).

% DUAL FORMULATION NOTE:
% The territorial_legitimacy kernel decomposes into three readings that share a referent (the sovereignty arrangement over Israel-Palestine) but author different legitimacy criteria, beneficiary structures, and extractiveness values. This story is the partition reading: it treats recognition within borders as title-conferring, which coexists with the indigenous-continuity reading's return claims and influences the security-necessity reading by delegitimizing control beyond the line without logically ruling out defense arguments.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
