% ============================================================================
% CONSTRAINT STORY: territorial_sovereignty_legitimacy__covenant_continuity_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_territorial_sovereignty_legitimacy__covenant_continuity_reading, []).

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
 *   constraint_id: territorial_sovereignty_legitimacy__covenant_continuity_reading
 *   human_readable: Covenant-Continuity Ground of Territorial Sovereignty
 *   domain: political/international_relations
 *
 * SUMMARY:
 *   This story is one reading of the territorial_sovereignty_legitimacy
 *   kernel: the covenant-continuity reading. It grounds sovereignty in an
 *   ancient covenant (the biblical promise of the land), continuous Jewish
 *   presence across the intervening millennia, and modern international
 *   recognition (the 1917 Balfour Declaration, the League mandate, UNGA 181,
 *   the 1948 establishment and subsequent bilateral recognition).
 *   Structurally the arrangement is a sovereignty regime that coordinates a
 *   national community and allocates control of land, water, and movement
 *   away from the resident Palestinian population. It is authored as
 *   tangled_rope: a genuine coordination function (self-rule, security, legal
 *   order, identity maintenance for a historically stateless people) fused
 *   with asymmetric extraction (displacement, military rule, differential
 *   citizenship) that requires active enforcement. The reading's own
 *   rhetorical form is closer to a natural-law title; the metrics describe
 *   the enforced arrangement. Claim and metrics are authored independently,
 *   and the divergence is the measurement.
 *
 * KEY AGENTS:
 *   - israeli_state_institutions: agenda setter (institutional/constrained) - administers the title and collects its returns
 *   - religious_zionist_settlement_movement: agenda setter and secondary beneficiary (organized/identity_locked) - acts on the title in land
 *   - jewish_national_movement: beneficiary (organized/mobile) - receives self-rule and immigration rights
 *   - haredi_anti_zionist_communities: excluded (moderate/constrained) - rejects the claim from within the tradition
 *   - palestinian_arab_population: payer (powerless/trapped) - bears military rule and dispossession
 *   - palestinian_refugees: payer (powerless/trapped) - bears statelessness and excluded return
 *   - palestinian_representative_institutions: excluded (moderate/constrained) - no sovereign standing
 *   - international_court_of_justice_un_bodies: observer (institutional/analytical) - adjudicates externally
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(territorial_sovereignty_legitimacy__covenant_continuity_reading, 0.7).
domain_priors:suppression_score(territorial_sovereignty_legitimacy__covenant_continuity_reading, 0.82).
domain_priors:theater_ratio(territorial_sovereignty_legitimacy__covenant_continuity_reading, 0.5).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(territorial_sovereignty_legitimacy__covenant_continuity_reading, extractiveness, 0.7).
narrative_ontology:constraint_metric(territorial_sovereignty_legitimacy__covenant_continuity_reading, suppression_requirement, 0.82).
narrative_ontology:constraint_metric(territorial_sovereignty_legitimacy__covenant_continuity_reading, theater_ratio, 0.5).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(territorial_sovereignty_legitimacy__covenant_continuity_reading, accessibility_collapse, 0.62).
narrative_ontology:constraint_metric(territorial_sovereignty_legitimacy__covenant_continuity_reading, resistance, 0.75).

% --- Constraint claim ---
narrative_ontology:constraint_claim(territorial_sovereignty_legitimacy__covenant_continuity_reading, tangled_rope).
narrative_ontology:human_readable(territorial_sovereignty_legitimacy__covenant_continuity_reading, "Covenant-Continuity Ground of Territorial Sovereignty").
narrative_ontology:topic_domain(territorial_sovereignty_legitimacy__covenant_continuity_reading, "political/international_relations").

domain_priors:requires_active_enforcement(territorial_sovereignty_legitimacy__covenant_continuity_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(territorial_sovereignty_legitimacy__covenant_continuity_reading, 'c0c34cf7-2e05-43d1-977b-699aa96cbdd9').
narrative_ontology:cs_kernel_codification('c0c34cf7-2e05-43d1-977b-699aa96cbdd9', fixed_text).
narrative_ontology:cs_authority_grounding('c0c34cf7-2e05-43d1-977b-699aa96cbdd9', lineage).
narrative_ontology:cs_interpretation_layer_present('c0c34cf7-2e05-43d1-977b-699aa96cbdd9').
narrative_ontology:cs_reading_relation('c0c34cf7-2e05-43d1-977b-699aa96cbdd9', territorial_sovereignty_legitimacy__self_determination_reading, forecloses).
narrative_ontology:cs_reading_relation('c0c34cf7-2e05-43d1-977b-699aa96cbdd9', territorial_sovereignty_legitimacy__existential_matrix_reading, coexists_with).
narrative_ontology:cs_axiom('c0c34cf7-2e05-43d1-977b-699aa96cbdd9', foundational, covenantal_title_survives_demographic_absence).
narrative_ontology:cs_axiom_status(covenantal_title_survives_demographic_absence, holdable).
narrative_ontology:cs_axiom_grounding('c0c34cf7-2e05-43d1-977b-699aa96cbdd9', covenantal_title_survives_demographic_absence, theological).
narrative_ontology:cs_axiom('c0c34cf7-2e05-43d1-977b-699aa96cbdd9', secondary, partition_is_compromise_of_preexisting_right).
narrative_ontology:cs_axiom_status(partition_is_compromise_of_preexisting_right, holdable).
narrative_ontology:cs_axiom_grounding('c0c34cf7-2e05-43d1-977b-699aa96cbdd9', partition_is_compromise_of_preexisting_right, conventional).
narrative_ontology:cs_axiom('c0c34cf7-2e05-43d1-977b-699aa96cbdd9', secondary, passive_messianic_waiting_for_return).
narrative_ontology:cs_axiom_status(passive_messianic_waiting_for_return, overridden).
narrative_ontology:cs_axiom_grounding('c0c34cf7-2e05-43d1-977b-699aa96cbdd9', passive_messianic_waiting_for_return, theological).
narrative_ontology:cs_reference_frame('c0c34cf7-2e05-43d1-977b-699aa96cbdd9', covenantal_historic_title_framework).
narrative_ontology:cs_drift_state('c0c34cf7-2e05-43d1-977b-699aa96cbdd9', post_2024_icj_advisory_opinion, gap(repudiation_pressure, substantial, false)).
narrative_ontology:cs_created_at('c0c34cf7-2e05-43d1-977b-699aa96cbdd9', '').
narrative_ontology:cs_kernel_id(territorial_sovereignty_legitimacy__covenant_continuity_reading, territorial_sovereignty_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(territorial_sovereignty_legitimacy__covenant_continuity_reading, israeli_state_institutions).
narrative_ontology:constraint_beneficiary(territorial_sovereignty_legitimacy__covenant_continuity_reading, jewish_national_movement).
narrative_ontology:constraint_beneficiary(territorial_sovereignty_legitimacy__covenant_continuity_reading, religious_zionist_settlement_movement).
narrative_ontology:constraint_victim(territorial_sovereignty_legitimacy__covenant_continuity_reading, palestinian_arab_population).
narrative_ontology:constraint_victim(territorial_sovereignty_legitimacy__covenant_continuity_reading, palestinian_refugees).
narrative_ontology:constraint_vindicates(territorial_sovereignty_legitimacy__covenant_continuity_reading, covenantal_title_doctrine).
narrative_ontology:constraint_vindicates(territorial_sovereignty_legitimacy__covenant_continuity_reading, continuous_presence_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the sovereignty claim through the land registry, planning committees, military administration, courts, and recognition diplomacy. Its public justification cites the covenant narrative alongside statutory continuity and international instruments, while daily authority runs through permits, closures, and citizenship rules. It collects the material returns of the arrangement (land, water, tax base, labor access) and allocates its coercive costs to non-citizens; it also carries defense and diplomatic costs that its agenda-setting power lets it distribute.
narrative_ontology:constraint_stakeholder(territorial_sovereignty_legitimacy__covenant_continuity_reading, israeli_state_institutions, agenda_setter,
    institutional, generational, constrained, national).

% Treats the covenant as a live title and acts on it: founding settlements, lobbying for annexation, staffing land-classification and educational institutions. It receives subsidies, security, and land, and frames its presence as return rather than colonization. Exit is identity-locked: leaving the redemptive frame would dissolve the life project in which members' self-understanding is embedded.
narrative_ontology:constraint_stakeholder(territorial_sovereignty_legitimacy__covenant_continuity_reading, religious_zionist_settlement_movement, agenda_setter,
    organized, generational, identity_locked, regional).
narrative_ontology:stakeholder_secondary_role(territorial_sovereignty_legitimacy__covenant_continuity_reading, religious_zionist_settlement_movement, beneficiary).

% Receives a state that secures a language, immigration rights, and self-rule for Jews worldwide, and supplies volunteers, fundraising, and advocacy in return. Many of its members hold other citizenships and can leave, while the population under the arrangement cannot; the benefits accrue to it without the coercive labor of administration.
narrative_ontology:constraint_stakeholder(territorial_sovereignty_legitimacy__covenant_continuity_reading, jewish_national_movement, beneficiary,
    organized, generational, mobile, global).

% Rejects the sovereignty claim on traditional grounds, holding that human sovereignty before messianic redemption is illegitimate. Members live inside the state, use its economy and welfare, and refuse its ideological basis. Their objection is not part of the legitimating conversation, which treats covenant-continuity as the religious voice, though they are a living counter-reading within the same tradition.
narrative_ontology:constraint_stakeholder(territorial_sovereignty_legitimacy__covenant_continuity_reading, haredi_anti_zionist_communities, excluded,
    moderate, generational, constrained, national).

% Lives inside the arrangement without citizenship or with second-class civic status: military law, checkpoints, permits, home demolitions, land expropriation. It bears the costs of the sovereignty claim and receives little of its coordination benefits; exit is blocked by borders controlled by the state and by neighboring states' refusal of refuge or return.
narrative_ontology:constraint_stakeholder(territorial_sovereignty_legitimacy__covenant_continuity_reading, palestinian_arab_population, payer,
    powerless, generational, trapped, regional).

% Descendants of those displaced in 1947-49, without citizenship in the territory, whose return claim is rejected by the covenant reading's sovereignty logic. They carry the arrangement's costs through statelessness and camp life, and their objections are excluded from the negotiating framework.
narrative_ontology:constraint_stakeholder(territorial_sovereignty_legitimacy__covenant_continuity_reading, palestinian_refugees, payer,
    powerless, generational, trapped, global).

% Represents Palestinians in negotiations and administers parts of the West Bank, but holds no sovereign standing inside the arrangement. Its security cooperation sustains arrangements it cannot change, and its objections are not incorporated into the legitimacy framework.
narrative_ontology:constraint_stakeholder(territorial_sovereignty_legitimacy__covenant_continuity_reading, palestinian_representative_institutions, excluded,
    moderate, biographical, constrained, regional).

% Adjudicates and reports from outside the arrangement: advisory opinions (2004 on the wall, 2024 on the occupation), General Assembly resolutions, and treaty monitoring. It has no enforcement capacity against the sovereignty arrangement; its authority is interpretive and its findings are contested by the agenda setter.
narrative_ontology:constraint_stakeholder(territorial_sovereignty_legitimacy__covenant_continuity_reading, international_court_of_justice_un_bodies, observer,
    institutional, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(territorial_sovereignty_legitimacy__covenant_continuity_reading, israeli_state_institutions).
narrative_ontology:fixing_cost_class(territorial_sovereignty_legitimacy__covenant_continuity_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Operates one sovereign legal order over the territory: courts, defense, citizenship, language maintenance, immigration absorption, and land administration for a people that experienced statelessness and persecution; it also administers the governed population through military and civil bureaucracy.
% TRANSFER_FUNCTION: Moves control of land, water, and movement from the resident Palestinian population to the state and to Jewish citizens and settlers, and moves protection and political rights toward the beneficiary community; permits, taxes, and labor access flow from the governed population into the state economy.
% ABSENT_VOICES: The refugees and the descendants of the pre-1948 Arab majority have no sovereign standing and would object that their residence, property, and consent claims were never admitted to the covenant framework. Also absent from the legitimating conversation are anti-Zionist religious Jews, who object from within the tradition that sovereignty before redemption is illegitimate.
% DISAPPEARANCE_RATIONALE: The sovereignty order, the settlement enterprise, recognition diplomacy, and refugee claims all reference this legitimacy structure. If it vanished overnight, the arrangement would have to be re-grounded (self-determination, uti possidetis, bilateral agreement) and legal entitlements over land and return would be reallocated across the territory.
% FOUNDING_PROBLEM: A stateless, repeatedly persecuted people sought secure self-rule in its ancestral homeland, and the legitimacy of that rule had to be grounded in something other than the consent of the resident Arab majority.
% FOUNDING_PROBLEM_CORROBORATION: The Israeli state and Zionist historians attest it as still live, citing antisemitism and security threats. Outside the beneficiary set: Israeli revisionist historians and Palestinian historians (Morris, Shlaim, Masalha, Khalidi) attest the founding problem's historical reality while disputing that the arrangement still serves it rather than later functions (territorial expansion, settlement); the ICJ and UN bodies attest that the current arrangement performs functions distinct from the founding problem. Anti-Zionist religious communities attest a theological dispute about the founding problem itself.
narrative_ontology:disappearance_verdict(territorial_sovereignty_legitimacy__covenant_continuity_reading, world_rearranges).
narrative_ontology:founding_problem_status(territorial_sovereignty_legitimacy__covenant_continuity_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(territorial_sovereignty_legitimacy__covenant_continuity_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(territorial_sovereignty_legitimacy__covenant_continuity_reading, 'none', 1).
narrative_ontology:epsilon_provenance(territorial_sovereignty_legitimacy__covenant_continuity_reading, 0.7, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(territorial_sovereignty_legitimacy__covenant_continuity_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(territorial_sovereignty_legitimacy__covenant_continuity_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(territorial_sovereignty_legitimacy__covenant_continuity_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.70 at the interval end: the arrangement moves land, water, and movement control to one national community while the other bears the costs, though the coordination component is real (a functioning legal order, defense, absorption for a previously stateless population), which is why it is authored tangled_rope rather than pure snare. Suppression is 0.82: military administration, closures, permits, administrative detention, and settler enforcement mean persistence depends on coercion more than on the consent of the governed. Theater is 0.50: ceremonial legitimation and archaeological-claim work have grown relative to the functional core, but the core is not atrophied as a piton's would be. Accessibility collapse is 0.62: alternatives (shared sovereignty, return, one-state) exist on paper but are practically closed by the parties' vetoes. Resistance is 0.75: sustained Palestinian resistance, international litigation, and boycott campaigns. Time series are judgments on one shared grid (1917, 1939, 1947, 1967, 1993, 2005, 2024, 2026); the 2026 values are projections. Declaring identity_coordination as the Boltzmann type flags the known gaming risk: identity narratives commonly cover extraction, so the high authored extraction is the diagnostic signal, not a contradiction of the type.
 *
 * PERSPECTIVAL GAP:
 *   From the agenda-setter seat the arrangement is a lawful return and a defensive necessity whose costs are the price of survival; from the payer seats the same structure is enforced dispossession in which the covenant narrative supplies legitimacy while the permit system supplies the mechanism. The engine computes per-seat types from the structural data; the reading's claim of a natural title is exactly what the per-seat divergence tests. The excluded seats (haredi communities, Palestinian representative institutions) diverge in opposite directions from within their own frameworks.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries (low d): the state institutions, the national movement, and the settlement movement, which the arrangement subsidizes with land, security, and status. Targets (high d): the Palestinian population and refugees, trapped and exit-blocked, sitting near the full-target end. The representative institutions sit nearer symmetric: they administer some functions and absorb some costs. The haredi communities belong to the beneficiary nation yet reject the legitimating frame; their position follows from exit options, not belief. The ICJ and UN bodies are analytical seats that bear no extraction themselves.
 *
 * MANDATROPHY ANALYSIS:
 *   Mandatrophy is the possibility that the mandate has outlived its function. Here the founding problem (stateless Jewish vulnerability) is plausibly addressed for the beneficiary community, while the arrangement's continued expansion serves territorial and ideological functions the founding problem does not require. But the founding problem is not clearly dead: antisemitism and security threats are attested by parties outside the beneficiary set, so the status is contested. The tangled_rope classification reflects that the arrangement is actively maintained for concentrated gains rather than inertially theatrical; if the settlement gains were shown to be diffuse and enforcement merely performative, the piton reading would become available. The omega extraction_beneficiary_boundary tracks that question. The classification also prevents the opposite error: reading a genuinely functioning coordination core as pure extraction would erase why the beneficiary community consents to and sustains the arrangement.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_relativity,
    'This constraint is one reading (covenant_continuity) of the territorial_sovereignty_legitimacy kernel; the siblings locate legitimacy in the modern resident majority''s self-determination or in existential necessity. Which structural element does the disagreement actually concern, and would a sibling reading change the beneficiary/victim set or only the legitimacy rhetoric?',
    'Compare the three readings'' axioms and epsilon over the same referent (reading-indexed comparison): check whether declared axioms contradict (foreclosure) or merely compete, and whether the same agents occupy beneficiary and payer seats under each reading.',
    'If the readings disagree only about justification while allocating the same agents the same seats, they collapse into one constraint with different rhetoric; if the seat sets differ, they are genuinely distinct constraints with distinct epsilon.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_relativity, conceptual, 'Framing under-determination across the three readings of the sovereignty-legitimacy kernel.').

omega_variable(
    covenant_naturalness,
    'Is the covenantal title a natural-law-like constraint that would persist regardless of enforcement, or a constructed legitimacy narrative maintained by identifiable beneficiaries?',
    'Test persistence without enforcement: does the claim survive institutional collapse as theological conviction, or does it depend on state power to remain operative? Compare with theological and historical-critical accounts of how the promise has been interpreted.',
    'If mountain-like, the measured extraction belongs to adjacent political constraints rather than the title claim; if constructed, the false-summit signature applies and the extraction is attributed to the legitimacy structure that benefits its holders.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(covenant_naturalness, conceptual, 'Whether the covenant title is a natural constraint or a maintained legitimacy narrative.').

omega_variable(
    demographic_independence,
    'Does the legitimacy claim actually survive demographic absence as the reading asserts, or does modern recognition in practice track effective control and majority presence?',
    'Review recognition records and international practice: cases where title claims persisted without presence versus cases where recognition followed effective control. Assess whether the recognition instruments were framed as rights-conferring on a resident population or on a historic people.',
    'If the claim does not survive absence in practice, the continuity component collapses into an effective-control constraint and the reading becomes recognition-dependent; if it does, the demography-independent title is structurally distinct from the self-determination reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(demographic_independence, empirical, 'Whether title is actually demography-independent in international practice.').

omega_variable(
    recognition_constitutive_or_declaratory,
    'Is modern international recognition (Balfour, the mandate, UNGA 181, bilateral recognition) constitutive of the sovereignty or merely declaratory confirmation of a pre-existing covenantal right?',
    'Read the instruments'' own language against state practice: whether recognition was treated as creating a legal entity or as acknowledging a historic right, and whether withdrawal of recognition would change legal status under declaratory versus constitutive theory.',
    'If constitutive, the reading is a conventional legal-title constraint with a theological gloss and its extractiveness is bounded by what recognizing states authorized; if declaratory, the covenant carries the title and the recognition layer is largely theater.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(recognition_constitutive_or_declaratory, conceptual, 'Whether recognition creates or confirms the covenant title.').

omega_variable(
    settlement_return_or_colonization,
    'Is the settlement presence a return to a pre-existing title (the reading''s frame) or colonization of a resident population (the frame of the self-determination reading and the Fourth Geneva Convention)?',
    'Apply both legal frames to the same facts: covenant title versus the law of occupation (transfer of the occupier''s population is prohibited; Rome Statute Art. 8(2)(b)(viii)), which the 2024 ICJ advisory opinion evaluated.',
    'The answer changes settlers'' directionality: as returners they are beneficiaries of a right; as transferred civilians they are beneficiaries of an unlawful allocation. It also reclassifies the state''s enforcement from defending title to maintaining a transfer.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(settlement_return_or_colonization, conceptual, 'Competing legal frames for the settlement presence.').

omega_variable(
    extraction_beneficiary_boundary,
    'How much of the arrangement''s accrual is genuine coordination benefit (security, self-rule, legal order) versus extraction above the Boltzmann floor of identity coordination?',
    'Cost accounting of settlement subsidies, land and water allocation, and labor flows, compared with the floor for identity coordination. Examine whether beneficiaries would accept a coordination-only version of the arrangement without the territorial expansion.',
    'Near the floor, the arrangement is closer to rope and the coordination claim is defensible; far above it, the extraction component dominates and the snare reading of the payer seats becomes strong.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(extraction_beneficiary_boundary, empirical, 'Where the coordination/extraction boundary falls in the arrangement''s gains.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(territorial_sovereignty_legitimacy__covenant_continuity_reading, 1917, 2026).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(terr_tr_t1917, territorial_sovereignty_legitimacy__covenant_continuity_reading, theater_ratio, 1917, 0.35).
narrative_ontology:measurement(terr_tr_t1939, territorial_sovereignty_legitimacy__covenant_continuity_reading, theater_ratio, 1939, 0.3).
narrative_ontology:measurement(terr_tr_t1947, territorial_sovereignty_legitimacy__covenant_continuity_reading, theater_ratio, 1947, 0.25).
narrative_ontology:measurement(terr_tr_t1967, territorial_sovereignty_legitimacy__covenant_continuity_reading, theater_ratio, 1967, 0.35).
narrative_ontology:measurement(terr_tr_t1993, territorial_sovereignty_legitimacy__covenant_continuity_reading, theater_ratio, 1993, 0.45).
narrative_ontology:measurement(terr_tr_t2005, territorial_sovereignty_legitimacy__covenant_continuity_reading, theater_ratio, 2005, 0.45).
narrative_ontology:measurement(terr_tr_t2024, territorial_sovereignty_legitimacy__covenant_continuity_reading, theater_ratio, 2024, 0.48).
narrative_ontology:measurement(terr_tr_t2026, territorial_sovereignty_legitimacy__covenant_continuity_reading, theater_ratio, 2026, 0.5).
narrative_ontology:measurement_basis(terr_tr_t2026, projected).

% Extraction over time
narrative_ontology:measurement(terr_be_t1917, territorial_sovereignty_legitimacy__covenant_continuity_reading, base_extractiveness, 1917, 0.45).
narrative_ontology:measurement(terr_be_t1939, territorial_sovereignty_legitimacy__covenant_continuity_reading, base_extractiveness, 1939, 0.5).
narrative_ontology:measurement(terr_be_t1947, territorial_sovereignty_legitimacy__covenant_continuity_reading, base_extractiveness, 1947, 0.55).
narrative_ontology:measurement(terr_be_t1967, territorial_sovereignty_legitimacy__covenant_continuity_reading, base_extractiveness, 1967, 0.62).
narrative_ontology:measurement(terr_be_t1993, territorial_sovereignty_legitimacy__covenant_continuity_reading, base_extractiveness, 1993, 0.64).
narrative_ontology:measurement(terr_be_t2005, territorial_sovereignty_legitimacy__covenant_continuity_reading, base_extractiveness, 2005, 0.66).
narrative_ontology:measurement(terr_be_t2024, territorial_sovereignty_legitimacy__covenant_continuity_reading, base_extractiveness, 2024, 0.69).
narrative_ontology:measurement(terr_be_t2026, territorial_sovereignty_legitimacy__covenant_continuity_reading, base_extractiveness, 2026, 0.7).
narrative_ontology:measurement_basis(terr_be_t2026, projected).

% Suppression requirement over time
narrative_ontology:measurement(terr_su_t1917, territorial_sovereignty_legitimacy__covenant_continuity_reading, suppression_requirement, 1917, 0.3).
narrative_ontology:measurement(terr_su_t1939, territorial_sovereignty_legitimacy__covenant_continuity_reading, suppression_requirement, 1939, 0.5).
narrative_ontology:measurement(terr_su_t1947, territorial_sovereignty_legitimacy__covenant_continuity_reading, suppression_requirement, 1947, 0.6).
narrative_ontology:measurement(terr_su_t1967, territorial_sovereignty_legitimacy__covenant_continuity_reading, suppression_requirement, 1967, 0.72).
narrative_ontology:measurement(terr_su_t1993, territorial_sovereignty_legitimacy__covenant_continuity_reading, suppression_requirement, 1993, 0.7).
narrative_ontology:measurement(terr_su_t2005, territorial_sovereignty_legitimacy__covenant_continuity_reading, suppression_requirement, 2005, 0.72).
narrative_ontology:measurement(terr_su_t2024, territorial_sovereignty_legitimacy__covenant_continuity_reading, suppression_requirement, 2024, 0.8).
narrative_ontology:measurement(terr_su_t2026, territorial_sovereignty_legitimacy__covenant_continuity_reading, suppression_requirement, 2026, 0.82).
narrative_ontology:measurement_basis(terr_su_t2026, projected).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(territorial_sovereignty_legitimacy__covenant_continuity_reading, identity_coordination).
narrative_ontology:affects_constraint(territorial_sovereignty_legitimacy__covenant_continuity_reading, territorial_sovereignty_legitimacy__self_determination_reading).
narrative_ontology:affects_constraint(territorial_sovereignty_legitimacy__covenant_continuity_reading, territorial_sovereignty_legitimacy__existential_matrix_reading).

% DUAL FORMULATION NOTE:
% The territorial_sovereignty_legitimacy kernel decomposes into three linked readings. All share the referent (the standing territorial arrangement) but instantiate different epsilon: covenant-continuity (demography-independent title), self-determination (modern resident-majority title), existential matrix (survival-necessity title bracketing juridical argument). This story influences the other two because its assertion of pre-existing title sets the legal vocabulary the others must accept or reject; it is not the same constraint viewed from another angle, since the beneficiary/victim sets and epsilon differ.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
