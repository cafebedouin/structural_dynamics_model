% ============================================================================
% CONSTRAINT STORY: territorial_legitimacy_dual__two_state_coexistence_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_territorial_legitimacy_dual__two_state_coexistence_reading, []).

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
 *   constraint_id: territorial_legitimacy_dual__two_state_coexistence_reading
 *   human_readable: Mutual Recognition of Dual Legitimacy on the 1967 Boundary Basis
 *   domain: political/international_relations/territorial_sovereignty
 *
 * SUMMARY:
 *   The two-state coexistence framework is the diplomatic architecture that
 *   treats the 1948-49 armistice line as the basis for dividing the land
 *   between two sovereign states with mutual recognition. Its documentary
 *   spine runs from General Assembly resolution 181 through Security Council
 *   resolutions 242, 338, and 1397, the Oslo accords, the 2000-01 Camp David
 *   and Taba negotiations, the 2002 Arab Peace Initiative, and the Quartet
 *   roadmap. This constraint is one reading of the
 *   territorial_legitimacy_dual kernel: it accepts 1948 legitimacy for both
 *   peoples, makes the 1967 lines the sovereignty baseline subject to agreed
 *   swaps, limits the right of return to the Palestinian state, and replaces
 *   zero-sum competition with security cooperation. Structurally it is a
 *   partition compromise with a genuine coordination function (allocating
 *   sovereignty instead of prosecuting an elimination contest) and a genuine
 *   asymmetric extraction (the refugee seat bears the entire cost of the
 *   compromise while the state meant to compensate it does not exist; the
 *   West Bank population lives under the administration the state was
 *   supposed to end). The metrics are authored independently of the claim:
 *   they describe a framework whose theater ratio has risen for three decades
 *   while its territorial referent has shrunk.
 *
 * KEY AGENTS:
 *   - israeli_security_establishment: primary agenda-setter and enforcement agent (institutional/mobile) â administers the population the framework would govern
 *   - palestinian_authority_elite: co-administrator and secondary beneficiary (organized/constrained) â collects rents from the framework's persistence
 *   - israeli_citizens_within_green_line: beneficiary (organized/mobile) â receives the security dividend and the absence of a binational electorate
 *   - palestinian_refugees: primary target (powerless/identity_locked) â bears the foreclosed return
 *   - west_bank_palestinians: primary target (powerless/constrained) â bears the administrative and territorial extraction
 *   - gaza_residents: primary target (powerless/trapped) â excluded from both the electorate and the model
 *   - west_bank_settler_movement: rival agenda-setter (powerful/constrained) â assigned the framework's cost, organized to defeat it
 *   - hamas_and_rejectionist_factions: excluded party (organized/trapped) â kept out by the legitimate-partner rule
 *   - international_mediators: observer with agenda-setting power (institutional/analytical)
 *   - international_legal_bodies: analytical observer (analytical/analytical) â acknowledges the drift the negotiating track denies
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(territorial_legitimacy_dual__two_state_coexistence_reading, 0.72).
domain_priors:suppression_score(territorial_legitimacy_dual__two_state_coexistence_reading, 0.82).
domain_priors:theater_ratio(territorial_legitimacy_dual__two_state_coexistence_reading, 0.72).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(territorial_legitimacy_dual__two_state_coexistence_reading, extractiveness, 0.72).
narrative_ontology:constraint_metric(territorial_legitimacy_dual__two_state_coexistence_reading, suppression_requirement, 0.82).
narrative_ontology:constraint_metric(territorial_legitimacy_dual__two_state_coexistence_reading, theater_ratio, 0.72).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(territorial_legitimacy_dual__two_state_coexistence_reading, accessibility_collapse, 0.52).
narrative_ontology:constraint_metric(territorial_legitimacy_dual__two_state_coexistence_reading, resistance, 0.71).

% --- Constraint claim ---
narrative_ontology:constraint_claim(territorial_legitimacy_dual__two_state_coexistence_reading, tangled_rope).
narrative_ontology:human_readable(territorial_legitimacy_dual__two_state_coexistence_reading, "Mutual Recognition of Dual Legitimacy on the 1967 Boundary Basis").
narrative_ontology:topic_domain(territorial_legitimacy_dual__two_state_coexistence_reading, "political/international_relations/territorial_sovereignty").

domain_priors:requires_active_enforcement(territorial_legitimacy_dual__two_state_coexistence_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(territorial_legitimacy_dual__two_state_coexistence_reading, '5ebf3ef5-316c-46ec-b9b9-286f6fbe82b6').
narrative_ontology:cs_kernel_codification('5ebf3ef5-316c-46ec-b9b9-286f6fbe82b6', fixed_text).
narrative_ontology:cs_authority_grounding('5ebf3ef5-316c-46ec-b9b9-286f6fbe82b6', distributed).
narrative_ontology:cs_reading_relation('5ebf3ef5-316c-46ec-b9b9-286f6fbe82b6', territorial_legitimacy_dual__zionist_refuge_reading, influences).
narrative_ontology:cs_reading_relation('5ebf3ef5-316c-46ec-b9b9-286f6fbe82b6', territorial_legitimacy_dual__palestinian_autochthony_reading, coexists_with).
narrative_ontology:cs_axiom('5ebf3ef5-316c-46ec-b9b9-286f6fbe82b6', foundational, mutual_recognition_of_both_national_rights).
narrative_ontology:cs_axiom_status(mutual_recognition_of_both_national_rights, holdable).
narrative_ontology:cs_axiom_grounding('5ebf3ef5-316c-46ec-b9b9-286f6fbe82b6', mutual_recognition_of_both_national_rights, deontological).
narrative_ontology:cs_axiom('5ebf3ef5-316c-46ec-b9b9-286f6fbe82b6', foundational, green_line_as_sovereignty_baseline).
narrative_ontology:cs_axiom_status(green_line_as_sovereignty_baseline, holdable).
narrative_ontology:cs_axiom_grounding('5ebf3ef5-316c-46ec-b9b9-286f6fbe82b6', green_line_as_sovereignty_baseline, conventional).
narrative_ontology:cs_axiom('5ebf3ef5-316c-46ec-b9b9-286f6fbe82b6', secondary, return_realized_within_palestinian_state).
narrative_ontology:cs_axiom_status(return_realized_within_palestinian_state, holdable).
narrative_ontology:cs_axiom_grounding('5ebf3ef5-316c-46ec-b9b9-286f6fbe82b6', return_realized_within_palestinian_state, conventional).
narrative_ontology:cs_reference_frame('5ebf3ef5-316c-46ec-b9b9-286f6fbe82b6', green_line_sovereignty_baseline).
narrative_ontology:cs_drift_state('5ebf3ef5-316c-46ec-b9b9-286f6fbe82b6', post_october_2023_war, gap(practice_drift, severe, true)).
narrative_ontology:cs_created_at('5ebf3ef5-316c-46ec-b9b9-286f6fbe82b6', '').
narrative_ontology:cs_kernel_id(territorial_legitimacy_dual__two_state_coexistence_reading, territorial_legitimacy_dual).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(territorial_legitimacy_dual__two_state_coexistence_reading, israeli_security_establishment).
narrative_ontology:constraint_beneficiary(territorial_legitimacy_dual__two_state_coexistence_reading, palestinian_authority_elite).
narrative_ontology:constraint_beneficiary(territorial_legitimacy_dual__two_state_coexistence_reading, israeli_citizens_within_green_line).
narrative_ontology:constraint_victim(territorial_legitimacy_dual__two_state_coexistence_reading, palestinian_refugees).
narrative_ontology:constraint_victim(territorial_legitimacy_dual__two_state_coexistence_reading, west_bank_palestinians).
narrative_ontology:constraint_victim(territorial_legitimacy_dual__two_state_coexistence_reading, gaza_residents).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(territorial_legitimacy_dual__two_state_coexistence_reading, west_bank_settler_movement).
narrative_ontology:constraint_vindicates(territorial_legitimacy_dual__two_state_coexistence_reading, two_state_partition_principle).
narrative_ontology:constraint_vindicates(territorial_legitimacy_dual__two_state_coexistence_reading, land_for_peace_formula).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the military government over the West Bank, controls permits and entry, conducts operations into Gaza, and maintains the security coordination channel with the Palestinian Authority's forces. The framework's logic asks it to be the counterpart that Palestinian statehood would reassure; in practice it polices the population that state would govern. It receives intelligence, quiet, and a defense budget justified by the conflict's continuation.
narrative_ontology:constraint_stakeholder(territorial_legitimacy_dual__two_state_coexistence_reading, israeli_security_establishment, agenda_setter,
    institutional, generational, mobile, national).

% Administers West Bank population centers, pays salaries, coordinates security with Israel, and depends on clearance revenues Israel collects on its behalf plus international donors. Its legitimacy rests on the framework's promise of statehood; its survival rests on the framework's security architecture. Exiting would forfeit both at once.
narrative_ontology:constraint_stakeholder(territorial_legitimacy_dual__two_state_coexistence_reading, palestinian_authority_elite, agenda_setter,
    organized, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(territorial_legitimacy_dual__two_state_coexistence_reading, palestinian_authority_elite, beneficiary).

% Live inside the 1948-49 lines and receive the framework's security dividend: cooperation with the Palestinian Authority, normalization with Arab states, and the absence of a single binational electorate. They bear the costs of war and of the conflict's continuation, but not the costs of administering the occupied population.
narrative_ontology:constraint_stakeholder(territorial_legitimacy_dual__two_state_coexistence_reading, israeli_citizens_within_green_line, beneficiary,
    organized, biographical, mobile, national).

% Registered descendants of the 1948 displaced, several million people across Gaza, the West Bank, Jordan, Lebanon, and Syria. The reading's compromise limits return to the Palestinian state, so they bear the whole of the compromise's cost while the state that is supposed to compensate them does not exist. Their claim refers to villages now inside Israel that no longer exist under their original names. Exit is unavailable because the claim constitutes identity.
narrative_ontology:constraint_stakeholder(territorial_legitimacy_dual__two_state_coexistence_reading, palestinian_refugees, payer,
    powerless, generational, identity_locked, global).

% Live under military administration in Areas B and C, subject to permit regimes, settler violence, movement restrictions, and land expropriation. The framework assigns them eventual citizenship in a state whose prospective territory has been progressively reduced by the settlement enterprise the framework was meant to freeze.
narrative_ontology:constraint_stakeholder(territorial_legitimacy_dual__two_state_coexistence_reading, west_bank_palestinians, payer,
    powerless, biographical, constrained, regional).

% Live under blockade, repeated bombardment, and humanitarian administration since 2007. They are excluded from the framework's electorate and from its negotiating table. The two-state model treats Gaza as a territorial appendage of the Palestinian state without asking who governs it or what its population would accept.
narrative_ontology:constraint_stakeholder(territorial_legitimacy_dual__two_state_coexistence_reading, gaza_residents, payer,
    powerless, generational, trapped, local).

% Roughly half a million people in the West Bank plus the East Jerusalem neighborhoods. They vote in Israel, are represented in governing coalitions, and have built municipal and road facts that the 1967 baseline would have to undo. The reading assigns them evacuation or swap; they have organized to prevent exactly that. Their exit is not emigration but the framework's own defeat.
narrative_ontology:constraint_stakeholder(territorial_legitimacy_dual__two_state_coexistence_reading, west_bank_settler_movement, agenda_setter,
    powerful, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(territorial_legitimacy_dual__two_state_coexistence_reading, west_bank_settler_movement, payer).

% Governed Gaza from 2007 until the war, rejects the mutual-recognition premise, and is kept from the negotiating table by the mediators' definition of a legitimate partner. They would object that the compromise concedes 1948 and abandons return. They are excluded by the same security architecture the framework depends on, so their exclusion is part of the framework's operation rather than a gap in it.
narrative_ontology:constraint_stakeholder(territorial_legitimacy_dual__two_state_coexistence_reading, hamas_and_rejectionist_factions, excluded,
    organized, generational, trapped, regional).

% The United States, European states, Russia, the United Nations, and Arab governments. They broker negotiations, fund the Palestinian Authority, set the legitimate-partner rules, and derive diplomatic standing from the framework's survival. Its continuation serves their relevance; its resolution would remove their function.
narrative_ontology:constraint_stakeholder(territorial_legitimacy_dual__two_state_coexistence_reading, international_mediators, observer,
    institutional, generational, analytical, global).

% Produce advisory opinions, arrest warrants, and General Assembly resolutions that treat the occupation as unlawful and the settlement enterprise as a breach of international law. They acknowledge the drift the negotiating track denies. Their output changes legitimacy conditions without changing the facts on the ground.
narrative_ontology:constraint_stakeholder(territorial_legitimacy_dual__two_state_coexistence_reading, international_legal_bodies, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(territorial_legitimacy_dual__two_state_coexistence_reading, israeli_security_establishment).
narrative_ontology:fixing_cost_class(territorial_legitimacy_dual__two_state_coexistence_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Partitions sovereignty over a single territory between two national movements claiming the same land, supplying mutual recognition, a boundary formula, a security-cooperation channel between two authorities, and a procedure for allocating land and population without either side's elimination.
% TRANSFER_FUNCTION: Moves sovereignty claims, land, security services, tax revenues, and donor aid. From refugees and West Bank and Gaza residents (who forgo return and territorial scope, and supply the quiet that security cooperation requires) toward the Israeli security establishment and the Palestinian Authority elite (who administer and collect); and from international donors toward both authorities in the form of legitimacy and funding.
% ABSENT_VOICES: Refugees were not in the room when the scope of return was negotiated in 2000-2001 and have no electorate within the Authority's mandate; Gaza residents are absent from the negotiations entirely; Hamas is excluded by the legitimate-partner rule; Palestinian citizens of Israel are absent from the state meant to represent Palestinians. Each would object that the compromise disposes of their claims without their consent.
% DISAPPEARANCE_RATIONALE: If the framework vanished overnight, security coordination would collapse along with the Authority's funding and legitimacy; the diplomatic architecture of resolutions 242, 338, and 1397 would dissolve into competing annexationist and one-state claims; the refugee question would reopen without the 'return to the Palestinian state' formula; and the international legal track would become the primary arena. The regional state system, not only the two parties, would reorganize.
% FOUNDING_PROBLEM: After 1948 and 1967 two national movements held overlapping claims to one territory, one of them exercising military rule over the other's population. The problem was how to allocate sovereignty without either people's elimination, and how to convert a zero-sum contest over the whole land into a boundary question.
% FOUNDING_PROBLEM_CORROBORATION: Attested from outside the benefiting parties by UN Security Council resolutions 242 (1967), 338 (1973), and 1397 (2002); the PLO's 1988 declaration and its 1993 recognition of Israel; Israel's reciprocal 1993 recognition; the 2002 Arab Peace Initiative; and the 2024 International Court of Justice advisory opinion. Israeli settlement and annexation policy and Hamas's rejection of mutual recognition attest that the problem is now dead or transformed. Independent demographic analysis attests that a one-state outcome would end Jewish electoral majority, which is a principal reason the two-state formula persists as the only internationally recognized reference.
narrative_ontology:disappearance_verdict(territorial_legitimacy_dual__two_state_coexistence_reading, world_rearranges).
narrative_ontology:founding_problem_status(territorial_legitimacy_dual__two_state_coexistence_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(territorial_legitimacy_dual__two_state_coexistence_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(territorial_legitimacy_dual__two_state_coexistence_reading, 'none', 1).
narrative_ontology:epsilon_provenance(territorial_legitimacy_dual__two_state_coexistence_reading, 0.72, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(territorial_legitimacy_dual__two_state_coexistence_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(territorial_legitimacy_dual__two_state_coexistence_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(territorial_legitimacy_dual__two_state_coexistence_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness 0.72: the arrangement transfers land, quiet, and legitimacy while foreclosing return and permitting settlement growth; the West Bank settler population went from zero in 1967 to roughly half a million by the 2020s, a trajectory the framework's own monitoring bodies documented while negotiating. Suppression 0.82: military administration, permits, detention, blockade, and policing by the Authority's own forces. Theater 0.72: final-status negotiations have run for more than thirty years without a final status, and the performative content rose as functional content (freezing settlements, creating a state) declined. Accessibility collapse 0.52: alternatives remain live and even gain adherents (one-state, confederation, annexation, binational arrangements). Resistance 0.71: from settlers, Hamas, right-wing coalitions, boycott movements, and refugee organizations. All three series share one time grid (0 = 1967, 11 = Camp David 1978, 21 = PLO declaration 1988, 26 = Oslo 1993, 33 = Camp David II and the second intifada, 40 = the Gaza split 2007, 46 = the 2013-14 Kerry round, 53 = the Abraham Accords, 57 = the post-October-2023 war and the ICJ advisory opinion), so no metric is imputed at another's time point.
 *
 * PERSPECTIVAL GAP:
 *   From the security establishment's seat the framework is the only alternative to permanent war and the security channel is a genuine mutual good. From the refugee seat the same framework converts a right into a resettlement offer in a state that does not exist. From the settler seat it is a threat to be defeated by facts on the ground. From the Authority's seat it is simultaneously the source of its revenue and the ceiling on its ambition. The engine computes these divergences from power and exit-option data; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: israeli_security_establishment (administers, collects quiet and land), palestinian_authority_elite (collects donor aid and clearance revenue, gains from the framework's persistence), israeli_citizens_within_green_line (security dividend, normalization, no binational electorate). Targets: palestinian_refugees (identity-locked, generational horizon, directionality near the full-target end), west_bank_palestinians (constrained exit), gaza_residents (trapped). The settler movement is dual-positioned: it is an agenda-setter capturing current enforcement while being assigned the framework's eventual cost, so the automatic derivation likely places it nearer the beneficiary end than its long-run position warrants. That ambiguity is recorded in its situation text rather than corrected by an override, because an override keyed to the 'powerful' atom would also move agents whose derived directionality is already correct.
 *
 * MANDATROPHY ANALYSIS:
 *   The framework's mandate was partition and mutual recognition. Whether that mandate is now dead (settlement facts made partition impossible and the 'process' persists as an industry) or live (two peoples remain on one land and demographics make a one-state outcome unacceptable to one side) is the central question. If the framework still coordinates, it is a tangled rope with high extraction; if the coordination function is gone and only ritual remains, it approaches piton. The piton reading fails the cost-asymmetry test here: some seats do concentrate benefit (the security establishment and the Authority elite), so this is not an arrangement nobody profits from. The honest classification is tangled rope with a rising theater ratio, and the R5 interview records the contested genealogy rather than resolving it.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement between this reading and its sibling readings structurally located?',
    'Compare the referent each reading assigns to ''return'' and the baseline each assigns to legitimacy: this reading refers return to the Palestinian state and treats 1967 as the sovereignty baseline; the autochthony reading refers return to original homes; the refuge reading grounds legitimacy in 1948 without a 1967 cap.',
    'If the readings differ only in rhetoric they collapse into one constraint; if they differ in the referent of return and the legitimacy baseline they are distinct constraints with distinct extractiveness values and must not be merged.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Committer-structure omega: this constraint is the two_state_coexistence_reading of kernel territorial_legitimacy_dual, with siblings zionist_refuge_reading and palestinian_autochthony_reading.').

omega_variable(
    settlement_physical_viability,
    'Is a contiguous Palestinian state on the 1967 lines with agreed swaps still physically constructible given the settlement footprint?',
    'Contiguity analysis of built-up settlement blocs, road networks, and Area C land use, compared against swap scenarios that satisfy Palestinian territorial contiguity requirements.',
    'If not constructible, the coordination function has atrophied while the legitimacy function persists, pushing the computed classification toward piton or snare and raising effective extraction on the West Bank seats.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(settlement_physical_viability, empirical, 'Whether the two-state geometry is still physically available.').

omega_variable(
    return_scope_satisfaction,
    'Does limiting return to the Palestinian state satisfy the refugee right or extinguish it?',
    'Survey refugee households directly rather than through negotiating proxies, and analyze legally whether state membership discharges a home-recovery claim under General Assembly resolution 194 and the 1951 Refugee Convention.',
    'If it extinguishes rather than satisfies, the refugee seat''s directionality is near maximal and the framework''s coordination component is correspondingly smaller.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(return_scope_satisfaction, preference, 'Whether compensated statehood discharges or overrides the return claim.').

omega_variable(
    security_cooperation_direction,
    'Is the Authority-Israel security cooperation a mutual coordination benefit or a one-directional extraction from Palestinians?',
    'Compare the incidence of Palestinian arrests by Authority forces against Israeli incursions during periods of cooperation collapse, and assess who bears the violence when coordination lapses.',
    'If one-directional, the Authority seat sits nearer the target end than the beneficiary end, changing its computed classification and weakening the tangled-rope coordination gate.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(security_cooperation_direction, empirical, 'Direction of the security-cooperation channel.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(territorial_legitimacy_dual__two_state_coexistence_reading, 0, 57).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(terr_tr_t0, territorial_legitimacy_dual__two_state_coexistence_reading, theater_ratio, 0, 0.22).
narrative_ontology:measurement(terr_tr_t11, territorial_legitimacy_dual__two_state_coexistence_reading, theater_ratio, 11, 0.34).
narrative_ontology:measurement(terr_tr_t21, territorial_legitimacy_dual__two_state_coexistence_reading, theater_ratio, 21, 0.42).
narrative_ontology:measurement(terr_tr_t26, territorial_legitimacy_dual__two_state_coexistence_reading, theater_ratio, 26, 0.55).
narrative_ontology:measurement(terr_tr_t33, territorial_legitimacy_dual__two_state_coexistence_reading, theater_ratio, 33, 0.6).
narrative_ontology:measurement(terr_tr_t40, territorial_legitimacy_dual__two_state_coexistence_reading, theater_ratio, 40, 0.62).
narrative_ontology:measurement(terr_tr_t46, territorial_legitimacy_dual__two_state_coexistence_reading, theater_ratio, 46, 0.66).
narrative_ontology:measurement(terr_tr_t53, territorial_legitimacy_dual__two_state_coexistence_reading, theater_ratio, 53, 0.7).
narrative_ontology:measurement(terr_tr_t57, territorial_legitimacy_dual__two_state_coexistence_reading, theater_ratio, 57, 0.72).

% Extraction over time
narrative_ontology:measurement(terr_be_t0, territorial_legitimacy_dual__two_state_coexistence_reading, base_extractiveness, 0, 0.5).
narrative_ontology:measurement(terr_be_t11, territorial_legitimacy_dual__two_state_coexistence_reading, base_extractiveness, 11, 0.52).
narrative_ontology:measurement(terr_be_t21, territorial_legitimacy_dual__two_state_coexistence_reading, base_extractiveness, 21, 0.55).
narrative_ontology:measurement(terr_be_t26, territorial_legitimacy_dual__two_state_coexistence_reading, base_extractiveness, 26, 0.58).
narrative_ontology:measurement(terr_be_t33, territorial_legitimacy_dual__two_state_coexistence_reading, base_extractiveness, 33, 0.62).
narrative_ontology:measurement(terr_be_t40, territorial_legitimacy_dual__two_state_coexistence_reading, base_extractiveness, 40, 0.66).
narrative_ontology:measurement(terr_be_t46, territorial_legitimacy_dual__two_state_coexistence_reading, base_extractiveness, 46, 0.68).
narrative_ontology:measurement(terr_be_t53, territorial_legitimacy_dual__two_state_coexistence_reading, base_extractiveness, 53, 0.7).
narrative_ontology:measurement(terr_be_t57, territorial_legitimacy_dual__two_state_coexistence_reading, base_extractiveness, 57, 0.72).

% Suppression requirement over time
narrative_ontology:measurement(terr_su_t0, territorial_legitimacy_dual__two_state_coexistence_reading, suppression_requirement, 0, 0.42).
narrative_ontology:measurement(terr_su_t11, territorial_legitimacy_dual__two_state_coexistence_reading, suppression_requirement, 11, 0.48).
narrative_ontology:measurement(terr_su_t21, territorial_legitimacy_dual__two_state_coexistence_reading, suppression_requirement, 21, 0.52).
narrative_ontology:measurement(terr_su_t26, territorial_legitimacy_dual__two_state_coexistence_reading, suppression_requirement, 26, 0.56).
narrative_ontology:measurement(terr_su_t33, territorial_legitimacy_dual__two_state_coexistence_reading, suppression_requirement, 33, 0.66).
narrative_ontology:measurement(terr_su_t40, territorial_legitimacy_dual__two_state_coexistence_reading, suppression_requirement, 40, 0.7).
narrative_ontology:measurement(terr_su_t46, territorial_legitimacy_dual__two_state_coexistence_reading, suppression_requirement, 46, 0.72).
narrative_ontology:measurement(terr_su_t53, territorial_legitimacy_dual__two_state_coexistence_reading, suppression_requirement, 53, 0.74).
narrative_ontology:measurement(terr_su_t57, territorial_legitimacy_dual__two_state_coexistence_reading, suppression_requirement, 57, 0.82).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(territorial_legitimacy_dual__two_state_coexistence_reading, identity_coordination).
narrative_ontology:affects_constraint(territorial_legitimacy_dual__two_state_coexistence_reading, territorial_legitimacy_dual__zionist_refuge_reading).
narrative_ontology:affects_constraint(territorial_legitimacy_dual__two_state_coexistence_reading, territorial_legitimacy_dual__palestinian_autochthony_reading).

% DUAL FORMULATION NOTE:
% The kernel territorial_legitimacy_dual decomposes into three readings with different referents for 'return' and different legitimacy baselines: this one (mutual recognition on the 1967 basis), zionist_refuge_reading, and palestinian_autochthony_reading. They are linked as a family; the edges here follow the kernel naming convention and mirror cs_structure.reading_relations.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
