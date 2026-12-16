% ============================================================================
% CONSTRAINT STORY: hagia_sophia_substrate__islamic_sovereignty_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_hagia_sophia_substrate__islamic_sovereignty_reading, []).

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
 *   constraint_id: hagia_sophia_substrate__islamic_sovereignty_reading
 *   human_readable: Hagia Sophia as Sovereign Islamic Worship Space under Turkish State Authority
 *   domain: cultural_heritage/sovereignty/religious_authority
 *
 * SUMMARY:
 *   Hagia Sophia is administered as a mosque under the authority of the
 *   Turkish Presidency and the Religious Affairs Presidency (Diyanet), with
 *   its status grounded in the 1453 Ottoman conquest and the waqf endowment
 *   attributed to Mehmed II. The 1934 cabinet decision that converted the
 *   building to a museum was annulled by the Council of State in July 2020,
 *   and a presidential decree transferred administration to the Diyanet. The
 *   arrangement combines free Islamic worship, a paid visitor regime for
 *   non-worshippers, state control of the endowment's administration, and the
 *   political consolidation of the governing coalition's religious
 *   constituency. The metrics describe this standing arrangement; the
 *   reading's legitimacy claim is that it is sovereign Islamic worship space
 *   under Turkish state authority.
 *
 * KEY AGENTS:
 *   - turkish_presidency_executive: agenda setter, issues the decrees and sets the visitor regime
 *   - diyanet_affairs_presidency: agenda setter, runs worship and access scheduling
 *   - akp_political_coalition: beneficiary, collects the political returns
 *   - turkish_muslim_constituency: beneficiary, worships free of charge
 *   - sunni_ummah_worshippers: beneficiary, symbolic standing abroad
 *   - non_muslim_visitors: payer, paid and restricted access
 *   - secularist_turkish_citizens: payer, symbolic and constitutional loss
 *   - unesco_world_heritage_committee: payer, advisory authority without jurisdiction
 *   - ecumenical_patriarchate: excluded, holds claims but no standing
 *   - art_historians_conservators: observer, documents conservation condition
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(hagia_sophia_substrate__islamic_sovereignty_reading, 0.62).
domain_priors:suppression_score(hagia_sophia_substrate__islamic_sovereignty_reading, 0.48).
domain_priors:theater_ratio(hagia_sophia_substrate__islamic_sovereignty_reading, 0.32).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(hagia_sophia_substrate__islamic_sovereignty_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(hagia_sophia_substrate__islamic_sovereignty_reading, suppression_requirement, 0.48).
narrative_ontology:constraint_metric(hagia_sophia_substrate__islamic_sovereignty_reading, theater_ratio, 0.32).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(hagia_sophia_substrate__islamic_sovereignty_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(hagia_sophia_substrate__islamic_sovereignty_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(hagia_sophia_substrate__islamic_sovereignty_reading, tangled_rope).
narrative_ontology:human_readable(hagia_sophia_substrate__islamic_sovereignty_reading, "Hagia Sophia as Sovereign Islamic Worship Space under Turkish State Authority").
narrative_ontology:topic_domain(hagia_sophia_substrate__islamic_sovereignty_reading, "cultural_heritage/sovereignty/religious_authority").

domain_priors:requires_active_enforcement(hagia_sophia_substrate__islamic_sovereignty_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(hagia_sophia_substrate__islamic_sovereignty_reading, '5e711e59-75c9-4a3f-be53-75e3c76784ff').
narrative_ontology:cs_kernel_codification('5e711e59-75c9-4a3f-be53-75e3c76784ff', fixed_text).
narrative_ontology:cs_authority_grounding('5e711e59-75c9-4a3f-be53-75e3c76784ff', lineage).
narrative_ontology:cs_interpretation_layer_present('5e711e59-75c9-4a3f-be53-75e3c76784ff').
narrative_ontology:cs_reading_relation('5e711e59-75c9-4a3f-be53-75e3c76784ff', hagia_sophia_substrate__orthodox_restitution_reading, forecloses).
narrative_ontology:cs_reading_relation('5e711e59-75c9-4a3f-be53-75e3c76784ff', hagia_sophia_substrate__universal_heritage_reading, influences).
narrative_ontology:cs_axiom('5e711e59-75c9-4a3f-be53-75e3c76784ff', foundational, waqf_endowment_purpose_is_perpetual).
narrative_ontology:cs_axiom_status(waqf_endowment_purpose_is_perpetual, holdable).
narrative_ontology:cs_axiom_grounding('5e711e59-75c9-4a3f-be53-75e3c76784ff', waqf_endowment_purpose_is_perpetual, conventional).
narrative_ontology:cs_axiom('5e711e59-75c9-4a3f-be53-75e3c76784ff', foundational, conquest_constitutes_sovereign_custody).
narrative_ontology:cs_axiom_status(conquest_constitutes_sovereign_custody, holdable).
narrative_ontology:cs_axiom_grounding('5e711e59-75c9-4a3f-be53-75e3c76784ff', conquest_constitutes_sovereign_custody, conventional).
narrative_ontology:cs_axiom('5e711e59-75c9-4a3f-be53-75e3c76784ff', secondary, visitor_access_subordinate_to_worship).
narrative_ontology:cs_axiom_status(visitor_access_subordinate_to_worship, holdable).
narrative_ontology:cs_axiom_grounding('5e711e59-75c9-4a3f-be53-75e3c76784ff', visitor_access_subordinate_to_worship, conventional).
narrative_ontology:cs_reference_frame('5e711e59-75c9-4a3f-be53-75e3c76784ff', ottoman_waqf_worship_continuity).
narrative_ontology:cs_drift_state('5e711e59-75c9-4a3f-be53-75e3c76784ff', contemporary_post_2020_reconversion, gap(revival_pressure, substantial, false)).
narrative_ontology:cs_created_at('5e711e59-75c9-4a3f-be53-75e3c76784ff', '').
narrative_ontology:cs_kernel_id(hagia_sophia_substrate__islamic_sovereignty_reading, hagia_sophia_substrate).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(hagia_sophia_substrate__islamic_sovereignty_reading, akp_political_coalition).
narrative_ontology:constraint_beneficiary(hagia_sophia_substrate__islamic_sovereignty_reading, turkish_muslim_constituency).
narrative_ontology:constraint_beneficiary(hagia_sophia_substrate__islamic_sovereignty_reading, sunni_ummah_worshippers).
narrative_ontology:constraint_victim(hagia_sophia_substrate__islamic_sovereignty_reading, non_muslim_visitors).
narrative_ontology:constraint_victim(hagia_sophia_substrate__islamic_sovereignty_reading, secularist_turkish_citizens).
narrative_ontology:constraint_victim(hagia_sophia_substrate__islamic_sovereignty_reading, unesco_world_heritage_committee).
narrative_ontology:constraint_vindicates(hagia_sophia_substrate__islamic_sovereignty_reading, waqf_inalienability_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Issues the decrees that govern the site and in 2020 transferred its administration to the religious affairs presidency. Converts mosque status into nationalist and religious legitimacy, sets the terms of tourist access and pricing, and can alter the arrangement again by decree. Its authority over the site is direct and discretionary.
narrative_ontology:constraint_stakeholder(hagia_sophia_substrate__islamic_sovereignty_reading, turkish_presidency_executive, agenda_setter,
    institutional, generational, arbitrage, national).

% Runs worship at the site: appoints imams, sets prayer schedules, decides when visitor access must pause or sacred imagery be screened, and administers religious programming. Its institutional mandate is the Islamic character of the site, but it owns neither the building nor its revenues and depends on the executive for its authority.
narrative_ontology:constraint_stakeholder(hagia_sophia_substrate__islamic_sovereignty_reading, diyanet_affairs_presidency, agenda_setter,
    institutional, generational, constrained, national).

% Collects the political returns of the reconversion: nationalist and religious constituencies read mosque status as a restoration, and the coalition uses anniversaries and ceremonies at the site to consolidate support. It bears none of the access restrictions or diplomatic costs directly.
narrative_ontology:constraint_stakeholder(hagia_sophia_substrate__islamic_sovereignty_reading, akp_political_coalition, beneficiary,
    organized, generational, mobile, national).

% Worships at the site without charge and experiences its status as religious and national affirmation. Also absorbs the practical costs: crowding, the co-presence of tourists, and the political meaning attached to their prayer. No alternative mosque carries comparable symbolic weight.
narrative_ontology:constraint_stakeholder(hagia_sophia_substrate__islamic_sovereignty_reading, turkish_muslim_constituency, beneficiary,
    organized, biographical, constrained, national).

% Non-Turkish Muslims who read the site as a recovered communal symbol and visit or celebrate it from abroad. They receive symbolic standing from the arrangement but no material benefit, no voice in administration, and no claim on the endowment.
narrative_ontology:constraint_stakeholder(hagia_sophia_substrate__islamic_sovereignty_reading, sunni_ummah_worshippers, beneficiary,
    moderate, generational, constrained, global).

% Enter on paid tickets, in restricted areas and times, with the upper gallery treated as a visitor zone and sacred imagery obscured during prayer. Muslims enter to pray freely; others queue and pay. Leaving is easy, but the loss is the experience of the building itself.
narrative_ontology:constraint_stakeholder(hagia_sophia_substrate__islamic_sovereignty_reading, non_muslim_visitors, payer,
    moderate, immediate, mobile, global).

% See the 1934 museum settlement reversed and their vision of a secular republic diminished. They can petition courts and vote, but the Council of State ruling and the executive decree have moved the site's status decisively. They bear the symbolic cost without access restrictions.
narrative_ontology:constraint_stakeholder(hagia_sophia_substrate__islamic_sovereignty_reading, secularist_turkish_citizens, payer,
    organized, generational, constrained, national).

% Holds advisory and monitoring authority over the Historic Areas of Istanbul listing but no jurisdiction over the site's use. It registers concern, requests conservation reports, and can threaten the listing's status, while Turkey retains sovereign authority. Its technical voice is heard and not binding.
narrative_ontology:constraint_stakeholder(hagia_sophia_substrate__islamic_sovereignty_reading, unesco_world_heritage_committee, payer,
    institutional, generational, constrained, global).

% Holds liturgical and historical claims to the building from the Orthodox tradition and would contest the exclusivity of the Islamic arrangement, but has no standing in the legal proceedings that govern the site. It remains in Istanbul, publicly observes the changes, and is not consulted.
narrative_ontology:constraint_stakeholder(hagia_sophia_substrate__islamic_sovereignty_reading, ecumenical_patriarchate, excluded,
    institutional, generational, constrained, global).

% Document the condition of the mosaics, frescoes, and structure, and debate how prayer use, lighting, humidity, and visitor volume affect the fabric. They have no authority over use, only expertise and publication.
narrative_ontology:constraint_stakeholder(hagia_sophia_substrate__islamic_sovereignty_reading, art_historians_conservators, observer,
    moderate, biographical, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(hagia_sophia_substrate__islamic_sovereignty_reading, turkish_presidency_executive).
narrative_ontology:fixing_cost_class(hagia_sophia_substrate__islamic_sovereignty_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Governs a monumental contested place: scheduling worship and visitor access, securing the building, maintaining the fabric, administering the endowment, and providing a sacred centre for a large religious constituency. The problem is real: millions of people, one building, conflicting uses.
% TRANSFER_FUNCTION: Moves symbolic legitimacy and administrative authority toward the Turkish state and the governing coalition, religious standing toward the Muslim constituency, and money from visitors through tickets and guided access into state and foundation channels, while restricting the access and standing of non-Muslims, secularists, and the international heritage bodies.
% ABSENT_VOICES: The Ecumenical Patriarchate and Orthodox communities hold liturgical and historical claims but are not consulted and have no standing in the proceedings. Non-Muslim visitors can object only by staying away. UNESCO's technical voice exists without jurisdiction. Secularist citizens speak through parties and courts rather than through the site's administration.
% DISAPPEARANCE_RATIONALE: If mosque status and state administration vanished overnight, worship would be reconfigured, the visitor regime and fee structure would change, the governing coalition would lose a signature symbolic asset, the Diyanet would lose its most visible national site, and the heritage and Orthodox claimants would immediately re-enter the dispute. The building would remain; the political and religious order around it would reorganize.
% FOUNDING_PROBLEM: After the 1453 conquest Mehmed II endowed the principal church of the conquered capital as an Islamic mosque-endowment, solving two problems at once: providing a central place of worship and securing the conquered city's principal building as perpetual Islamic property. In 1934 the Turkish state converted it to a museum to resolve a different problem: secularizing the republic's most contested monument and opening it to the world.
% FOUNDING_PROBLEM_CORROBORATION: The Diyanet and the governing coalition attest that the endowment purpose is live and was never extinguished. Ottoman archival records and the Council of State's 2020 reasoning support the waqf's documentary existence and its mosque purpose, but independent legal historians disagree on whether the 1934 decision validly altered it, and UNESCO and the Patriarchate attest that the relevant founding problem is heritage or ecclesial rather than Islamic worship. No source outside the benefiting parties attests that political consolidation belongs to the founding problem.
narrative_ontology:disappearance_verdict(hagia_sophia_substrate__islamic_sovereignty_reading, world_rearranges).
narrative_ontology:founding_problem_status(hagia_sophia_substrate__islamic_sovereignty_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(hagia_sophia_substrate__islamic_sovereignty_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(hagia_sophia_substrate__islamic_sovereignty_reading, 'none', 1).
narrative_ontology:epsilon_provenance(hagia_sophia_substrate__islamic_sovereignty_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(hagia_sophia_substrate__islamic_sovereignty_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(hagia_sophia_substrate__islamic_sovereignty_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(hagia_sophia_substrate__islamic_sovereignty_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The interval runs from 0 (1994) to 30 (2024). Extractiveness is 0.62 at the endpoint: the arrangement transfers authority, revenue, and standing toward the state and its religious constituency while imposing access asymmetry and symbolic loss on others. Suppression is 0.48: security presence, screening, ticketing, and legal finality constrain behaviour without physical coercion. Theater is 0.32: the waqf narrative does real legal work, but ceremonial, commemorative, and visitor-management activity increasingly serves political and fiscal ends. Accessibility collapse is 0.50 because the site has no substitute and the legal route has been closed by the highest administrative court; resistance is 0.55 because secularists, heritage bodies, and the Patriarchate continue to contest it without effect. The claimed type is tangled_rope: a genuine coordination function (worship, conservation, crowd management) and an asymmetric capture run through the same structure, and the arrangement is actively enforced. The claim is authored independently of the metrics; if the engine computes a different seat-level type, that divergence is the measurement. All three temporal series share one time grid so no metric is backfilled from its end state.
 *
 * PERSPECTIVAL GAP:
 *   From the Presidency and Diyanet seats the arrangement reads as restoration and public service. From the non-Muslim visitor seat it is a paid, screened, unequal access. From the secularist seat it is a court-and-decree reversal of a constitutional settlement. From UNESCO it is a sovereignty barrier to monitoring. From the Patriarchate it is exclusion without a hearing. The engine computes each seat's type from power and exit, not from these descriptions.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are the AKP coalition, the Turkish Muslim constituency, and the Sunni ummah: they collect political capital, free worship, or symbolic standing, and the coalition has mobile exit while worshippers are constrained by attachment. Victims are non-Muslim visitors (mobile exit, milder directionality), secularist citizens (constrained exit, high directionality because they cannot leave the polity), and UNESCO (institutional standing but constrained exit, so its effective position is more target-like than its formal power suggests). The Presidency and Diyanet are agenda setters rather than declared beneficiaries, though the Presidency is the seat where the gains demonstrably accrue. The Patriarchate is excluded rather than extracted: no standing, no payment, no voice.
 *
 * MANDATROPHY ANALYSIS:
 *   The waqf's founding mandate was perpetual worship plus upkeep funded by endowment revenues. Presently the endowment's properties are administered by the state foundations directorate, worship is staffed and funded by the Diyanet, and visitor revenue is priced by the executive. The original economic mandate has atrophied into a legal shell that still legitimizes the use, while new functions (political consolidation, tourism) have accreted. Calling this a rope would mistake the genuine coordination of worship for the whole arrangement; calling it a snare would ignore real sacred and conservation services. Tangled rope captures both. Theater is moderate because the waqf narrative does real work in the court decision while much of the ceremonial and visitor apparatus serves political and fiscal ends.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_commitment_islamic_sovereignty,
    'Which legitimacy source governs the site: the Ottoman conquest and waqf endowment, the Byzantine founding and Orthodox claim, or universal cultural heritage?',
    'No empirical settlement exists; the question is resolved only by adopting a normative-legal framework (Turkish waqf law and sovereign authority, ecclesial canonical claim, or international heritage norms) and testing which reading the governing institutions actually apply.',
    'The sibling readings reallocate the seats: under orthodox restitution the Patriarchate holds the beneficiary seat and the Turkish state and Muslim constituency become payers; under universal heritage the international heritage regime and all visitors gain standing while both religious claimants become partial payers. This story''s beneficiary and victim declarations are true only within the Islamic sovereignty reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_commitment_islamic_sovereignty, conceptual, 'This constraint is one reading of kernel hagia_sophia_substrate; the disagreement is located in the legitimacy source and the authority seat.').

omega_variable(
    waqf_purpose_legal_continuity,
    'Was the 1934 museum conversion legally valid against the Mehmed II waqf deed, and does the endowment''s purpose bind present use?',
    'Independent archival examination of the Ottoman vakfiye and Turkish foundations law, plus legal analysis of the Council of State''s 2020 reasoning.',
    'If the waqf purpose binds, the state''s role is custodial rather than proprietary and the measured extraction is administration over a sacred trust; if the 1934 act validly extinguished the endowment, the 2020 ruling is a political reversal rather than a restoration, raising the extraction estimate.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(waqf_purpose_legal_continuity, empirical, 'Whether the waqf endowment legally binds the site to Islamic worship.').

omega_variable(
    visitor_revenue_vs_worship_accommodation,
    'Is the paid visitor regime a worship accommodation cost or a revenue stream layered onto the mosque function?',
    'Disclosure of ticket revenue and its allocation, visitor access data by time and area, and comparison with other Turkish mosques and museums.',
    'If revenue accrues to the state rather than to the endowment''s upkeep, part of the measured extraction is fiscal rather than religious and the theater ratio rises; if it funds conservation, the coordination function is stronger than measured.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(visitor_revenue_vs_worship_accommodation, empirical, 'Whether entry fees and gallery restrictions fund conservation or extract revenue.').

omega_variable(
    conquest_title_modern_legitimacy,
    'Does the 1453 conquest ground present sovereignty under contemporary international law?',
    'Normative legal judgment: contemporary doctrine does not recognize acquisition of territory by force as title, but the Turkish state''s sovereignty is universally recognized regardless of the conquest''s status.',
    'If conquest is not a present title, the reading''s legitimacy reduces to state sovereignty plus waqf property law, and the measured extraction shifts from legitimate sovereign custody to sovereign custodial capture.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(conquest_title_modern_legitimacy, preference, 'Whether conquest is a valid source of present sovereignty.').

omega_variable(
    worship_function_vs_identity_signal,
    'Is mosque status primarily a worship provision or a political identity signal?',
    'Attendance data, prayer frequency versus ceremony frequency, and the allocation of the site''s calendar between worship and political commemoration.',
    'If worship is genuine and primary, the coordination function is high and the arrangement sits nearer the rope end; if political signalling dominates, the theater ratio and extraction are higher.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(worship_function_vs_identity_signal, empirical, 'Whether worship or political signalling is the dominant function.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(hagia_sophia_substrate__islamic_sovereignty_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(hagia_sophia_islamic_sovereignty_tr_t0, hagia_sophia_substrate__islamic_sovereignty_reading, theater_ratio, 0, 0.14).
narrative_ontology:measurement(hagia_sophia_islamic_sovereignty_tr_t5, hagia_sophia_substrate__islamic_sovereignty_reading, theater_ratio, 5, 0.16).
narrative_ontology:measurement(hagia_sophia_islamic_sovereignty_tr_t10, hagia_sophia_substrate__islamic_sovereignty_reading, theater_ratio, 10, 0.19).
narrative_ontology:measurement(hagia_sophia_islamic_sovereignty_tr_t15, hagia_sophia_substrate__islamic_sovereignty_reading, theater_ratio, 15, 0.22).
narrative_ontology:measurement(hagia_sophia_islamic_sovereignty_tr_t20, hagia_sophia_substrate__islamic_sovereignty_reading, theater_ratio, 20, 0.25).
narrative_ontology:measurement(hagia_sophia_islamic_sovereignty_tr_t26, hagia_sophia_substrate__islamic_sovereignty_reading, theater_ratio, 26, 0.29).
narrative_ontology:measurement(hagia_sophia_islamic_sovereignty_tr_t30, hagia_sophia_substrate__islamic_sovereignty_reading, theater_ratio, 30, 0.32).

% Extraction over time
narrative_ontology:measurement(hagia_sophia_islamic_sovereignty_be_t0, hagia_sophia_substrate__islamic_sovereignty_reading, base_extractiveness, 0, 0.34).
narrative_ontology:measurement(hagia_sophia_islamic_sovereignty_be_t5, hagia_sophia_substrate__islamic_sovereignty_reading, base_extractiveness, 5, 0.37).
narrative_ontology:measurement(hagia_sophia_islamic_sovereignty_be_t10, hagia_sophia_substrate__islamic_sovereignty_reading, base_extractiveness, 10, 0.41).
narrative_ontology:measurement(hagia_sophia_islamic_sovereignty_be_t15, hagia_sophia_substrate__islamic_sovereignty_reading, base_extractiveness, 15, 0.45).
narrative_ontology:measurement(hagia_sophia_islamic_sovereignty_be_t20, hagia_sophia_substrate__islamic_sovereignty_reading, base_extractiveness, 20, 0.49).
narrative_ontology:measurement(hagia_sophia_islamic_sovereignty_be_t26, hagia_sophia_substrate__islamic_sovereignty_reading, base_extractiveness, 26, 0.56).
narrative_ontology:measurement(hagia_sophia_islamic_sovereignty_be_t30, hagia_sophia_substrate__islamic_sovereignty_reading, base_extractiveness, 30, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(hagia_sophia_islamic_sovereignty_su_t0, hagia_sophia_substrate__islamic_sovereignty_reading, suppression_requirement, 0, 0.24).
narrative_ontology:measurement(hagia_sophia_islamic_sovereignty_su_t5, hagia_sophia_substrate__islamic_sovereignty_reading, suppression_requirement, 5, 0.26).
narrative_ontology:measurement(hagia_sophia_islamic_sovereignty_su_t10, hagia_sophia_substrate__islamic_sovereignty_reading, suppression_requirement, 10, 0.29).
narrative_ontology:measurement(hagia_sophia_islamic_sovereignty_su_t15, hagia_sophia_substrate__islamic_sovereignty_reading, suppression_requirement, 15, 0.32).
narrative_ontology:measurement(hagia_sophia_islamic_sovereignty_su_t20, hagia_sophia_substrate__islamic_sovereignty_reading, suppression_requirement, 20, 0.36).
narrative_ontology:measurement(hagia_sophia_islamic_sovereignty_su_t26, hagia_sophia_substrate__islamic_sovereignty_reading, suppression_requirement, 26, 0.43).
narrative_ontology:measurement(hagia_sophia_islamic_sovereignty_su_t30, hagia_sophia_substrate__islamic_sovereignty_reading, suppression_requirement, 30, 0.48).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(hagia_sophia_substrate__islamic_sovereignty_reading, identity_coordination).
narrative_ontology:affects_constraint(hagia_sophia_substrate__islamic_sovereignty_reading, hagia_sophia_substrate__orthodox_restitution_reading).
narrative_ontology:affects_constraint(hagia_sophia_substrate__islamic_sovereignty_reading, hagia_sophia_substrate__universal_heritage_reading).

% DUAL FORMULATION NOTE:
% This constraint is one member of the hagia_sophia_substrate family. The kernel is the site's legitimacy; this reading locates it in the 1453 conquest and continuous Islamic endowment. The sibling readings locate it in the Byzantine founding (orthodox restitution) or in shared human heritage (universal heritage). The epsilon values differ because the extraction each reading measures runs in different directions: here from non-Muslim visitors, secularists, and the heritage regime toward the Turkish state and Muslim constituency; the siblings invert those directions.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
