% ============================================================================
% CONSTRAINT STORY: commerce_clause_text__originalist_narrow_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_commerce_clause_text__originalist_narrow_reading, []).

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
 *   constraint_id: commerce_clause_text__originalist_narrow_reading
 *   human_readable: Commerce Clause as Operated, Read Narrowly: Border-Crossing Trade and Instrumentalities of Movement
 *   domain: constitutional_law/federalism/commerce_regulation
 *
 * SUMMARY:
 *   The Commerce Clause is one sentence of enumerated power, and its scope
 *   has been the central axis of American federalism since Gibbons v. Ogden.
 *   This story is the originalist narrow reading: commerce among the several
 *   States means trade crossing state lines plus the instrumentalities of
 *   that movement (channels, carriers, goods in transit), leaving purely
 *   intrastate activity to the states' police power. The standing arrangement
 *   it assesses is the contemporary operation of the clause, in which federal
 *   power reaches intrastate activity whenever that activity, aggregated with
 *   everyone else's, substantially affects interstate commerce. Read from
 *   this seat, the arrangement transfers state authority to the federal
 *   government on a scale the text does not warrant; read from the expansive
 *   seat, the same arrangement is ordinary national governance. The metrics
 *   below are authored from the narrow seat against that shared referent. The
 *   claimed type is tangled rope because the commerce power plainly
 *   coordinates a real national-market problem while also carrying an
 *   extractive component that this reading locates in the aggregation
 *   doctrine.
 *
 * KEY AGENTS:
 *   - federal_government_congress: agenda setter (institutional/arbitrage) - holds and defines the commerce power
 *   - federal_administrative_agencies: agenda setter (institutional/arbitrage) - enforces the power inside state borders
 *   - state_governments: payer with beneficiary secondary (institutional/constrained) - police power displaced, federal funds received
 *   - national_regulated_industries: beneficiary (powerful/mobile) - prefers one national rulebook
 *   - small_local_enterprises: payer (moderate/constrained) - bears costs without influence
 *   - civil_rights_claimants: beneficiary (powerless/constrained) - protected by federal reach, no local remedy
 *   - anti_consolidation_advocates: observer (organized/constrained) - argues for the narrow construction, collects nothing
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(commerce_clause_text__originalist_narrow_reading, 0.66).
domain_priors:suppression_score(commerce_clause_text__originalist_narrow_reading, 0.58).
domain_priors:theater_ratio(commerce_clause_text__originalist_narrow_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(commerce_clause_text__originalist_narrow_reading, extractiveness, 0.66).
narrative_ontology:constraint_metric(commerce_clause_text__originalist_narrow_reading, suppression_requirement, 0.58).
narrative_ontology:constraint_metric(commerce_clause_text__originalist_narrow_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(commerce_clause_text__originalist_narrow_reading, accessibility_collapse, 0.62).
narrative_ontology:constraint_metric(commerce_clause_text__originalist_narrow_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(commerce_clause_text__originalist_narrow_reading, tangled_rope).
narrative_ontology:human_readable(commerce_clause_text__originalist_narrow_reading, "Commerce Clause as Operated, Read Narrowly: Border-Crossing Trade and Instrumentalities of Movement").
narrative_ontology:topic_domain(commerce_clause_text__originalist_narrow_reading, "constitutional_law/federalism/commerce_regulation").

domain_priors:requires_active_enforcement(commerce_clause_text__originalist_narrow_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(commerce_clause_text__originalist_narrow_reading, 'c6f3476d-cb52-4f6c-834f-ac8d58f4b13f').
narrative_ontology:cs_kernel_codification('c6f3476d-cb52-4f6c-834f-ac8d58f4b13f', fixed_text).
narrative_ontology:cs_authority_grounding('c6f3476d-cb52-4f6c-834f-ac8d58f4b13f', lineage).
narrative_ontology:cs_interpretation_layer_present('c6f3476d-cb52-4f6c-834f-ac8d58f4b13f').
narrative_ontology:cs_reading_relation('c6f3476d-cb52-4f6c-834f-ac8d58f4b13f', commerce_clause_text__expansive_federal_reading, coexists_with).
narrative_ontology:cs_reading_relation('c6f3476d-cb52-4f6c-834f-ac8d58f4b13f', commerce_clause_text__substantial_effects_limited_reading, influences).
narrative_ontology:cs_axiom('c6f3476d-cb52-4f6c-834f-ac8d58f4b13f', foundational, commerce_is_trade_across_state_lines_and_instrumentalities_of_movement).
narrative_ontology:cs_axiom_status(commerce_is_trade_across_state_lines_and_instrumentalities_of_movement, holdable).
narrative_ontology:cs_axiom_grounding('c6f3476d-cb52-4f6c-834f-ac8d58f4b13f', commerce_is_trade_across_state_lines_and_instrumentalities_of_movement, conventional).
narrative_ontology:cs_axiom('c6f3476d-cb52-4f6c-834f-ac8d58f4b13f', foundational, reserved_state_police_power_bounds_the_commerce_grant).
narrative_ontology:cs_axiom_status(reserved_state_police_power_bounds_the_commerce_grant, holdable).
narrative_ontology:cs_axiom_grounding('c6f3476d-cb52-4f6c-834f-ac8d58f4b13f', reserved_state_police_power_bounds_the_commerce_grant, deontological).
narrative_ontology:cs_reference_frame('c6f3476d-cb52-4f6c-834f-ac8d58f4b13f', enumerated_powers_federalism).
narrative_ontology:cs_drift_state('c6f3476d-cb52-4f6c-834f-ac8d58f4b13f', contemporary_doctrinal_settlement, gap(practice_drift, severe, false)).
narrative_ontology:cs_created_at('c6f3476d-cb52-4f6c-834f-ac8d58f4b13f', '').
narrative_ontology:cs_kernel_id(commerce_clause_text__originalist_narrow_reading, commerce_clause_text).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(commerce_clause_text__originalist_narrow_reading, federal_government_congress).
narrative_ontology:constraint_beneficiary(commerce_clause_text__originalist_narrow_reading, federal_administrative_agencies).
narrative_ontology:constraint_beneficiary(commerce_clause_text__originalist_narrow_reading, national_regulated_industries).
narrative_ontology:constraint_beneficiary(commerce_clause_text__originalist_narrow_reading, civil_rights_claimants).
narrative_ontology:constraint_victim(commerce_clause_text__originalist_narrow_reading, state_governments).
narrative_ontology:constraint_victim(commerce_clause_text__originalist_narrow_reading, small_local_enterprises).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(commerce_clause_text__originalist_narrow_reading, state_governments).
narrative_ontology:constraint_vindicates(commerce_clause_text__originalist_narrow_reading, national_market_integration).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Holds the commerce power and defines its reach by statute. Once a regulated activity is found to have a substantial relation to interstate commerce, its enactments are presumed valid, and it can condition federal money on state acceptance of federal terms. Exit is not a real question for this seat: it sets the terms others must meet, and its members answer only to national electorates.
narrative_ontology:constraint_stakeholder(commerce_clause_text__originalist_narrow_reading, federal_government_congress, agenda_setter,
    institutional, generational, arbitrage, national).

% Translate commerce-power statutes into binding rules over firms, land, and working conditions. They interpret statutory reach, adjudicate permits and penalties, and are the day-to-day face of federal authority inside a state's borders. They have no exit from the regime they administer; they are its enforcement machinery.
narrative_ontology:constraint_stakeholder(commerce_clause_text__originalist_narrow_reading, federal_administrative_agencies, agenda_setter,
    institutional, generational, arbitrage, national).

% Retain general police power over health, safety, and morals, but find it displaced wherever federal regulation exists or wherever a regulated activity is aggregated into a finding of interstate effects. They receive conditioned federal funds, administer many federal programs, and can litigate in federal court, though outcomes are rarely favorable. Their exit is constrained: they cannot leave the union or opt out of supremacy, and their only lever is litigation and negotiation over implementation.
narrative_ontology:constraint_stakeholder(commerce_clause_text__originalist_narrow_reading, state_governments, payer,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(commerce_clause_text__originalist_narrow_reading, state_governments, beneficiary).

% Operate across state lines and prefer one national rulebook to fifty. They bear compliance costs but gain predictable standards, and they are the most influential participants in federal rulemaking. They can relocate facilities across states, which makes them less exposed to any single state's policy than their local competitors.
narrative_ontology:constraint_stakeholder(commerce_clause_text__originalist_narrow_reading, national_regulated_industries, beneficiary,
    powerful, biographical, mobile, national).

% Operate inside one state or locality yet are covered by federal statutes once their activity is aggregated with everyone else's. They carry the same paperwork and standards as national firms without the staff to shape the rules and without the option of reorganizing across state lines. Closing or staying small is the only realistic alternative.
narrative_ontology:constraint_stakeholder(commerce_clause_text__originalist_narrow_reading, small_local_enterprises, payer,
    moderate, biographical, constrained, local).

% Relied on the commerce power to reach places of public accommodation that states refused to regulate during Jim Crow. They hold no independent leverage over the federal power that protects them, and if federal reach contracts the only remaining forum is the state that discriminated. Their exit is constrained because the alternative jurisdiction is the one that denied them a remedy.
narrative_ontology:constraint_stakeholder(commerce_clause_text__originalist_narrow_reading, civil_rights_claimants, beneficiary,
    powerless, biographical, constrained, national).

% Litigate and argue for the narrow construction, through advocacy organizations, state attorneys general offices, and a minority of judges. They collect nothing from the arrangement and bear no direct cost from it; their influence is episodic, producing occasional limits that rarely disturb the general settlement.
narrative_ontology:constraint_stakeholder(commerce_clause_text__originalist_narrow_reading, anti_consolidation_advocates, observer,
    organized, generational, constrained, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(commerce_clause_text__originalist_narrow_reading, federal_government_congress).
narrative_ontology:fixing_cost_class(commerce_clause_text__originalist_narrow_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Keeps one national market: it prevents states from taxing or discriminating against each other's goods, persons, and carriers, and gives a single forum responsibility for regulating things that cross state lines. The problem is real and predates the Constitution, which was partly a response to state commercial warfare under the Articles of Confederation.
% TRANSFER_FUNCTION: Moves regulatory authority over economic life from state legislatures to Congress and federal agencies, and with it the political leverage and rents that attach to regulatory control. Compliance costs flow onto enterprises and individuals wherever they sit, while the authority itself accumulates in Washington.
% ABSENT_VOICES: The founding Anti-Federalists, who warned that the commerce power would swallow the states and who are dead. Unorganized local communities that bear federal policy without access to the national lobbying that shapes it. And in the counterfactual world of this reading itself, the national minorities and interstate travelers whose protection under the commerce power would lose its federal source.
% DISAPPEARANCE_RATIONALE: If the federal commerce power vanished overnight, states would immediately regulate interstate goods, carriers, and instruments on their own terms; tariff-like and discriminatory barriers would reappear; fifty regulatory regimes would govern products, labor, and environmental discharge; interstate firms would reorganize around the most permissive state. The national market would not stay unchanged, whatever one thinks of the current division of authority.
% FOUNDING_PROBLEM: The Articles of Confederation left commercial regulation with the states, which taxed and discriminated against one another's goods and flouted treaty obligations; no national body could keep the market open or manage costs that crossed state lines.
% FOUNDING_PROBLEM_CORROBORATION: Historians of the Confederation period attest the founding problem, and contemporary practice corroborates that it is live: state attorneys general and the Supreme Court's dormant commerce clause docket remain busy with interstate trade barriers, and every reading in this kernel agrees the market-keeping problem exists. What is disputed is the scope of federal power needed to address it, not the existence of the problem.
narrative_ontology:disappearance_verdict(commerce_clause_text__originalist_narrow_reading, world_rearranges).
narrative_ontology:founding_problem_status(commerce_clause_text__originalist_narrow_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(commerce_clause_text__originalist_narrow_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(commerce_clause_text__originalist_narrow_reading, 'none', 1).
narrative_ontology:epsilon_provenance(commerce_clause_text__originalist_narrow_reading, 0.66, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(commerce_clause_text__originalist_narrow_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(commerce_clause_text__originalist_narrow_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(commerce_clause_text__originalist_narrow_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.66 for the standing arrangement as this reading sees it: federal regulation now reaches activity that never crosses a state line (home-consumed wheat, home-grown produce, wetlands on private land), and states lose police power whenever a court finds aggregate effects. Suppression (0.58) is the supremacy and preemption machinery, which is real but not absolute: states retain genuine authority over most local affairs, so this is not a total constraint. Theater is 0.45: the post-1995 doctrinal tests (jurisdictional elements, substantial-effects findings, anti-commandeering, clear-statement rules) generate a great deal of judicial activity while the core settlement has not moved, and the theater value rises over the interval as the tests multiply. Accessibility collapse (0.62) measures how far alternatives to federal regulation close once aggregation is accepted: a state cannot opt out of a federal scheme, and the only alternative forum is a federal court applying federal law. Resistance (0.55) is the federalism litigation and state attorney general activity that has produced episodic limits. The claimed type and the metrics are authored independently: the claim is that the arrangement genuinely coordinates (a national market cannot be run by fifty tariff regimes) while also extracting, and the metrics say the extraction is substantial but not total.
 *
 * PERSPECTIVAL GAP:
 *   From the federal seat the clause is a coordination device that solves a problem the states could not solve, and the aggregation doctrine is what makes it work; extraction looks near zero. From the state seat the same clause is a one-way transfer of authority, with aggregation as the transfer mechanism; extraction looks near one. From a national firm's seat it is a mild cost with a large benefit (one rulebook). From a small local enterprise's seat it is a cost with no matching benefit. From a civil rights claimant's seat the power is the only protection available. The engine computes these divergences from the declared roles and exit options; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are the federal government and its agencies (they accumulate authority, directionality near the beneficiary end), national regulated industries (uniform rulebook, mobile, low directionality), and civil rights claimants (protected against state-sanctioned discrimination; low directionality despite being powerless, because the constraint subsidizes them). Payers are state governments (police power displaced, high directionality, but not maximal because they administer federal programs and receive federal funds) and small local enterprises (cost without influence, high directionality). Anti-consolidation advocates are seated as observers: they neither collect nor pay, and their influence is episodic.
 *
 * MANDATROPHY ANALYSIS:
 *   The clause's founding mandate is market-keeping: preventing state tariffs and discrimination. That mandate is alive. But the arrangement has accumulated functions the founding problem does not require (national labor standards, land-use regulation, criminal law), and the aggregation doctrine is the mechanism by which they were justified. The classification question is whether the accumulated part is coordination or extraction. This reading says extraction; the expansive reading says coordination; the honest structural answer is that both are present, which is why the claim is tangled rope rather than snare or rope. The misfit also runs the other way under the counterfactual: under the narrow reading, externality management would lose its federal provider, and the interstate-externality problem (pollution, labor standards, discrimination) would go unaddressed where states preferred inaction.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_commitment,
    'This story is one reading of kernel commerce_clause_text: what do the sibling readings'' constructions of commerce among the several States change structurally, and where is the disagreement located?',
    'Compare this story against commerce_clause_text__expansive_federal_reading and commerce_clause_text__substantial_effects_limited_reading. All three share the referent (the clause''s operative arrangement) and differ at one structural point: the boundary of the enumerated grant over intrastate activity.',
    'Under the expansive reading the same arrangement computes as low extraction (plenary power as ordinary governance); under this narrow reading it computes as substantially extractive (authority taken from states without textual warrant). The extraction value is reading-indexed over a fixed referent, not topic-indexed.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_commitment, conceptual, 'Committer structure: this story is the originalist narrow reading of the commerce_clause_text kernel.').

omega_variable(
    referent_operated_clause_versus_adopted_reading,
    'Is extraction assessed against the clause as currently operated (the post-1937 expansive construction) or against the clause as this reading would operate it?',
    'Apply the fixed referent rule: for a kernel reading, extraction is authored for the standing arrangement under contest as the reading sees it, never for the reading''s endorsed alternative. Recomputing against the reading''s preferred world would drop the value toward the coordination floor.',
    'Under the fixed referent the arrangement scores 0.66; under the alternative it would score near 0.10, because border-crossing trade regulation is mostly coordination. The two numbers support opposite classifications, so the referent choice matters more than any other parameter in this story.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(referent_operated_clause_versus_adopted_reading, conceptual, 'Which world the extraction metric describes.').

omega_variable(
    externality_management_displacement,
    'If the narrow reading governed, would states actually supply the externality management (labor standards, environmental discharge, civil rights) currently supplied federally, or would the gap simply persist?',
    'Comparative evidence from fields where the federal role has shrunk or where states have had primary authority: pre-1937 labor and environmental regulation, and contemporary state-level variance in civil rights, environmental, and labor protections.',
    'If states fill the gap adequately, this reading''s extraction score is overstated and the arrangement is closer to a genuine coordination partition. If the gap persists, the narrow world is itself extractive from the beneficiaries of uniform standards, and the sibling readings gain real evidence.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(externality_management_displacement, empirical, 'Whether states would replace federal externality management under the narrow reading.').

omega_variable(
    who_actually_benefits_from_narrowing,
    'Does the narrow reading''s revival primarily benefit state governments as democratic units, or the economic interests that prefer regulatory fragmentation and a race to the bottom?',
    'Observe which litigants fund and bring narrow-reading commerce cases (states as plaintiffs versus industry coalitions) and which distributive outcomes follow from the wins (wetlands jurisdiction, Medicaid conditions, labor standards).',
    'If industry capture rather than state autonomy is the real beneficiary, the narrow reading computes closer to a snare in practice, and its federalism coordination function is weaker than this story''s tangled rope assignment assumes.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(who_actually_benefits_from_narrowing, empirical, 'Whether the beneficiaries of narrowing are states or regulated industry.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(commerce_clause_text__originalist_narrow_reading, 1937, 2024).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(comm_tr_t1937, commerce_clause_text__originalist_narrow_reading, theater_ratio, 1937, 0.25).
narrative_ontology:measurement_basis(comm_tr_t1937, observed).
narrative_ontology:measurement(comm_tr_t1942, commerce_clause_text__originalist_narrow_reading, theater_ratio, 1942, 0.3).
narrative_ontology:measurement_basis(comm_tr_t1942, observed).
narrative_ontology:measurement(comm_tr_t1964, commerce_clause_text__originalist_narrow_reading, theater_ratio, 1964, 0.35).
narrative_ontology:measurement_basis(comm_tr_t1964, observed).
narrative_ontology:measurement(comm_tr_t1995, commerce_clause_text__originalist_narrow_reading, theater_ratio, 1995, 0.32).
narrative_ontology:measurement_basis(comm_tr_t1995, observed).
narrative_ontology:measurement(comm_tr_t2012, commerce_clause_text__originalist_narrow_reading, theater_ratio, 2012, 0.4).
narrative_ontology:measurement_basis(comm_tr_t2012, observed).
narrative_ontology:measurement(comm_tr_t2022, commerce_clause_text__originalist_narrow_reading, theater_ratio, 2022, 0.43).
narrative_ontology:measurement_basis(comm_tr_t2022, observed).
narrative_ontology:measurement(comm_tr_t2024, commerce_clause_text__originalist_narrow_reading, theater_ratio, 2024, 0.45).
narrative_ontology:measurement_basis(comm_tr_t2024, observed).

% Extraction over time
narrative_ontology:measurement(comm_be_t1937, commerce_clause_text__originalist_narrow_reading, base_extractiveness, 1937, 0.45).
narrative_ontology:measurement_basis(comm_be_t1937, observed).
narrative_ontology:measurement(comm_be_t1942, commerce_clause_text__originalist_narrow_reading, base_extractiveness, 1942, 0.62).
narrative_ontology:measurement_basis(comm_be_t1942, observed).
narrative_ontology:measurement(comm_be_t1964, commerce_clause_text__originalist_narrow_reading, base_extractiveness, 1964, 0.72).
narrative_ontology:measurement_basis(comm_be_t1964, observed).
narrative_ontology:measurement(comm_be_t1995, commerce_clause_text__originalist_narrow_reading, base_extractiveness, 1995, 0.78).
narrative_ontology:measurement_basis(comm_be_t1995, observed).
narrative_ontology:measurement(comm_be_t2012, commerce_clause_text__originalist_narrow_reading, base_extractiveness, 2012, 0.7).
narrative_ontology:measurement_basis(comm_be_t2012, observed).
narrative_ontology:measurement(comm_be_t2022, commerce_clause_text__originalist_narrow_reading, base_extractiveness, 2022, 0.68).
narrative_ontology:measurement_basis(comm_be_t2022, observed).
narrative_ontology:measurement(comm_be_t2024, commerce_clause_text__originalist_narrow_reading, base_extractiveness, 2024, 0.66).
narrative_ontology:measurement_basis(comm_be_t2024, observed).

% Suppression requirement over time
narrative_ontology:measurement(comm_su_t1937, commerce_clause_text__originalist_narrow_reading, suppression_requirement, 1937, 0.4).
narrative_ontology:measurement_basis(comm_su_t1937, observed).
narrative_ontology:measurement(comm_su_t1942, commerce_clause_text__originalist_narrow_reading, suppression_requirement, 1942, 0.55).
narrative_ontology:measurement_basis(comm_su_t1942, observed).
narrative_ontology:measurement(comm_su_t1964, commerce_clause_text__originalist_narrow_reading, suppression_requirement, 1964, 0.7).
narrative_ontology:measurement_basis(comm_su_t1964, observed).
narrative_ontology:measurement(comm_su_t1995, commerce_clause_text__originalist_narrow_reading, suppression_requirement, 1995, 0.65).
narrative_ontology:measurement_basis(comm_su_t1995, observed).
narrative_ontology:measurement(comm_su_t2012, commerce_clause_text__originalist_narrow_reading, suppression_requirement, 2012, 0.62).
narrative_ontology:measurement_basis(comm_su_t2012, observed).
narrative_ontology:measurement(comm_su_t2022, commerce_clause_text__originalist_narrow_reading, suppression_requirement, 2022, 0.6).
narrative_ontology:measurement_basis(comm_su_t2022, observed).
narrative_ontology:measurement(comm_su_t2024, commerce_clause_text__originalist_narrow_reading, suppression_requirement, 2024, 0.58).
narrative_ontology:measurement_basis(comm_su_t2024, observed).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(commerce_clause_text__originalist_narrow_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(commerce_clause_text__originalist_narrow_reading, expansive_federal_reading).
narrative_ontology:affects_constraint(commerce_clause_text__originalist_narrow_reading, substantial_effects_limited_reading).

% DUAL FORMULATION NOTE:
% Constraint family commerce_clause_text: three readings of one kernel, each written as its own story with its own extractiveness, stakeholders, and classification. This member is the narrow reading; the expansive and substantial-effects-limited members are separate constraints linked here rather than folded into one story, because their extraction values differ by a wide margin and their beneficiary sets differ.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
