% ============================================================================
% CONSTRAINT STORY: valuation_legitimacy__governance_skeptic
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_valuation_legitimacy__governance_skeptic, []).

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
 *   constraint_id: valuation_legitimacy__governance_skeptic
 *   human_readable: Dual-Class Founder Control of a Public Valuation (Governance-Skeptic Reading)
 *   domain: corporate_finance/governance/space_economics
 *
 * SUMMARY:
 *   The arrangement under assessment is the dual-class governance of the
 *   Tesla/SpaceX complex: 82.4% of votes held on 42% of equity,
 *   controlled-company exemptions from independent-committee requirements, a
 *   charter that renounces corporate opportunities for the controller, and a
 *   valuation near $1.75T. This constraint is the governance-skeptic reading
 *   of the valuation-legitimacy kernel. Its referent is that standing
 *   arrangement. Its claim is that a valuation is legitimate only when the
 *   governance structure protects the minority who supply the capital, and
 *   that the control premium capitalizes the controller's private benefits
 *   rather than value creation available to public holders. The metrics
 *   describe what this reading sees as structurally true of the arrangement's
 *   operation.
 *
 * KEY AGENTS:
 *   - elon_musk_controller: agenda setter and beneficiary (powerful/arbitrage) - holds 82.4% of votes on 42% of equity; sets strategy, pay, and cross-company allocation
 *   - tesla_board_of_directors: agenda setter (institutional/constrained) - administers the vote and compensation under controlled-company exemptions
 *   - early_supervoting_insiders: beneficiary (powerful/mobile) - supervoting allies whose returns ride the control premium
 *   - musk_affiliated_ventures: beneficiary (institutional/mobile) - receive time and opportunities diverted from the public company
 *   - institutional_asset_managers: primary target (organized/constrained) - large minority holders with no effective vote
 *   - retail_class_a_shareholders: primary target (powerless/constrained) - ordinary holders bearing dilution with no governance rights
 *   - delaware_chancery_court: analytical observer (institutional/analytical) - adjudicated the package and was subsequently routed around
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(valuation_legitimacy__governance_skeptic, 0.72).
domain_priors:suppression_score(valuation_legitimacy__governance_skeptic, 0.65).
domain_priors:theater_ratio(valuation_legitimacy__governance_skeptic, 0.5).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(valuation_legitimacy__governance_skeptic, extractiveness, 0.72).
narrative_ontology:constraint_metric(valuation_legitimacy__governance_skeptic, suppression_requirement, 0.65).
narrative_ontology:constraint_metric(valuation_legitimacy__governance_skeptic, theater_ratio, 0.5).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(valuation_legitimacy__governance_skeptic, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(valuation_legitimacy__governance_skeptic, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(valuation_legitimacy__governance_skeptic, tangled_rope).
narrative_ontology:human_readable(valuation_legitimacy__governance_skeptic, "Dual-Class Founder Control of a Public Valuation (Governance-Skeptic Reading)").
narrative_ontology:topic_domain(valuation_legitimacy__governance_skeptic, "corporate_finance/governance/space_economics").

domain_priors:requires_active_enforcement(valuation_legitimacy__governance_skeptic).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(valuation_legitimacy__governance_skeptic, 'f3acd379-1b74-4ea0-9940-624a48889ba3').
narrative_ontology:cs_kernel_codification('f3acd379-1b74-4ea0-9940-624a48889ba3', formalized).
narrative_ontology:cs_authority_grounding('f3acd379-1b74-4ea0-9940-624a48889ba3', extraction).
narrative_ontology:cs_interpretation_layer_present('f3acd379-1b74-4ea0-9940-624a48889ba3').
narrative_ontology:cs_reading_relation('f3acd379-1b74-4ea0-9940-624a48889ba3', valuation_legitimacy__dcf_fundamentalist, coexists_with).
narrative_ontology:cs_reading_relation('f3acd379-1b74-4ea0-9940-624a48889ba3', valuation_legitimacy__real_options_technologist, influences).
narrative_ontology:cs_reading_relation('f3acd379-1b74-4ea0-9940-624a48889ba3', valuation_legitimacy__musk_cult_believer, coexists_with).
narrative_ontology:cs_axiom('f3acd379-1b74-4ea0-9940-624a48889ba3', foundational, governance_protection_constitutive_of_valuation_legitimacy).
narrative_ontology:cs_axiom_status(governance_protection_constitutive_of_valuation_legitimacy, holdable).
narrative_ontology:cs_axiom_grounding('f3acd379-1b74-4ea0-9940-624a48889ba3', governance_protection_constitutive_of_valuation_legitimacy, instrumental).
narrative_ontology:cs_axiom('f3acd379-1b74-4ea0-9940-624a48889ba3', secondary, controller_vote_premium_capitalizes_private_benefit).
narrative_ontology:cs_axiom_status(controller_vote_premium_capitalizes_private_benefit, holdable).
narrative_ontology:cs_axiom_grounding('f3acd379-1b74-4ea0-9940-624a48889ba3', controller_vote_premium_capitalizes_private_benefit, empirically_contingent).
narrative_ontology:cs_reference_frame('f3acd379-1b74-4ea0-9940-624a48889ba3', one_share_one_vote_primacy).
narrative_ontology:cs_drift_state('f3acd379-1b74-4ea0-9940-624a48889ba3', post_tornetta_texas_reincorporation, gap(repudiation_pressure, substantial, false)).
narrative_ontology:cs_created_at('f3acd379-1b74-4ea0-9940-624a48889ba3', '').
narrative_ontology:cs_kernel_id(valuation_legitimacy__governance_skeptic, valuation_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(valuation_legitimacy__governance_skeptic, elon_musk_controller).
narrative_ontology:constraint_beneficiary(valuation_legitimacy__governance_skeptic, early_supervoting_insiders).
narrative_ontology:constraint_beneficiary(valuation_legitimacy__governance_skeptic, musk_affiliated_ventures).
narrative_ontology:constraint_victim(valuation_legitimacy__governance_skeptic, institutional_asset_managers).
narrative_ontology:constraint_victim(valuation_legitimacy__governance_skeptic, retail_class_a_shareholders).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Holds 42% of the equity and 82.4% of the votes through supervoting shares. Sets strategy, nominates directors, negotiates his own pay, and can direct opportunities among his affiliated companies. When a court voided his compensation package, he moved the company's incorporation to Texas and re-ran the shareholder vote. The arrangement disciplines everyone else; for him, changing jurisdictions or shifting his time to another company is a live option.
narrative_ontology:constraint_stakeholder(valuation_legitimacy__governance_skeptic, elon_musk_controller, agenda_setter,
    powerful, generational, arbitrage, global).

% Nominates and pays the controller under controlled-company exemptions from independent-committee requirements; several members have personal or financial ties to him. Writes the proxy materials defending the pay package, runs the shareholder vote, and led the reincorporation after the Delaware ruling. Members' seats and fees depend on the controller's goodwill; their exit is resignation or removal.
narrative_ontology:constraint_stakeholder(valuation_legitimacy__governance_skeptic, tesla_board_of_directors, agenda_setter,
    institutional, biographical, constrained, national).

% Early backers and allies who hold supervoting shares. Their votes stack with the controller's block, and their returns ride the founder-led strategy and the control premium. They can sell into the public market and face no governance discount of the kind ordinary holders carry.
narrative_ontology:constraint_stakeholder(valuation_legitimacy__governance_skeptic, early_supervoting_insiders, beneficiary,
    powerful, generational, mobile, global).

% Hold large ordinary-share blocks with no effective vote. They file proposals, vote against packages, and occasionally litigate, but the vote arithmetic means they cannot win. Index mandates often bar them from selling. They carry the dilution that funds the controller's pay while holding the same class of shares as everyone else.
narrative_ontology:constraint_stakeholder(valuation_legitimacy__governance_skeptic, institutional_asset_managers, payer,
    organized, biographical, constrained, global).

% Hold ordinary shares with no governance rights. They cannot nominate directors or outvote the controller, and many vote with management by default. Their only exit is selling. They bear dilution and key-person risk, and they have no say in how capital is allocated across the controller's other companies.
narrative_ontology:constraint_stakeholder(valuation_legitimacy__governance_skeptic, retail_class_a_shareholders, payer,
    powerless, biographical, constrained, global).

% The controller's other companies, including SpaceX, xAI, Neuralink and Boring. They receive his time, talent, and the corporate opportunities that the charter allows to flow away from the public company. Their investors benefit from the shared person without carrying the public company's governance constraints.
narrative_ontology:constraint_stakeholder(valuation_legitimacy__governance_skeptic, musk_affiliated_ventures, beneficiary,
    institutional, generational, mobile, global).

% Adjudicated the compensation challenge as a fiduciary-duty question and voided the package. Its finding was then routed around by reincorporation and a re-run vote, so it holds no continuing seat in the company's governance. It produces authoritative findings that the parties can relocate away from.
narrative_ontology:constraint_stakeholder(valuation_legitimacy__governance_skeptic, delaware_chancery_court, observer,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(valuation_legitimacy__governance_skeptic, elon_musk_controller).
narrative_ontology:fixing_cost_class(valuation_legitimacy__governance_skeptic, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Pools dispersed public capital behind a founder-operator who can commit to multi-decade, capital-intensive programs (electric vehicles, reusable launch, interplanetary goals) without being displaced by quarterly-market pressure, and gives one decision authority for allocating capital across high-risk, long-horizon bets.
% TRANSFER_FUNCTION: Moves money, decision rights, and opportunities from ordinary shareholders to the controller and his supervoting allies: dilution funds his compensation, the vote premium capitalizes his control, and the charter lets corporate opportunities flow to his affiliated companies. It also moves control upward from dispersed holders to a single person.
% ABSENT_VOICES: Ordinary holders as a class cannot prevail in any vote, and the controlled-company exemptions mean their view is not structurally represented in nomination or pay-setting. Would-be acquirers and activist investors are absent because the vote arithmetic forecloses them. Employees and customers are not parties to the governance question at all.
% DISAPPEARANCE_RATIONALE: Overnight reversion to one-share-one-vote would strip the controller of his vote majority, expose his pay and related-party allocations to independent approval, force a strategic review of how capital is allocated across his companies, and likely re-rate the equity. The pricing of the company, its board, and its strategy would all be renegotiated.
% FOUNDING_PROBLEM: Public-market investors backing a high-risk, long-horizon founder need protection from short-term displacement while the founder executes a strategy longer than any product cycle; dual-class control was the answer to that coordination problem.
% FOUNDING_PROBLEM_CORROBORATION: No one outside the beneficiary set attests that the horizon-protection problem still requires supermajority control over the combined entity. Proxy advisors (ISS, Glass Lewis), institutional investors who voted against the 2018 and 2024 awards, the Delaware Chancery's post-trial opinion in Tornetta v. Musk, and corporate-governance scholarship attest that the pay-setting process was captured and that the justification has shifted toward protecting private benefits. The controller and the board attest the problem remains live; that attestation comes from inside the beneficiary set.
narrative_ontology:disappearance_verdict(valuation_legitimacy__governance_skeptic, world_rearranges).
narrative_ontology:founding_problem_status(valuation_legitimacy__governance_skeptic, dead).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(valuation_legitimacy__governance_skeptic, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(valuation_legitimacy__governance_skeptic, 'none', 1).
narrative_ontology:epsilon_provenance(valuation_legitimacy__governance_skeptic, 0.72, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(valuation_legitimacy__governance_skeptic_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(valuation_legitimacy__governance_skeptic, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(valuation_legitimacy__governance_skeptic_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is high (0.72) because the controller's economic interest is less than half of his voting power, which lets him set his own pay, allocate opportunities, and capitalize the control premium into the valuation. Suppression is 0.65: this is not physical coercion but vote arithmetic, controlled-company exemptions, board alignment, and jurisdiction shopping after adverse judgments; the minority can speak but cannot prevail. Theater is 0.5: the shareholder-approval apparatus, 'independent' directors, and compensation consultants do real work, but a large share of the activity exists to produce the appearance of an arm's-length process. Accessibility collapse is 0.6: voice and litigation alternatives largely close, while exit by sale remains. Resistance is 0.55: proxy-advisor recommendations against, institutional votes against, shareholder proposals, and the Delaware litigation are real but have not prevailed. Measurement points run on one shared 2018-2025 grid so all three tracked metrics are authored at every examined year; the series shows extraction and suppression rising as the control structure was rebuilt after the Delaware ruling.
 *
 * PERSPECTIVAL GAP:
 *   From the controller's and board's seats the arrangement is mission protection: a founder who has produced extraordinary returns is being insulated from short-term pressure, and the pay package is an incentive aligning him with holders. From the ordinary holders' seats the same arrangement is a wealth transfer: they fund the dilution, bear key-person risk, and cannot vote the arrangement down. The engine computes this divergence from the structural data (roles, power, exit options); the reading does not adjudicate it by assertion.
 *
 * DIRECTIONALITY LOGIC:
 *   The controller and the supervoting insiders sit at the beneficiary end: the arrangement subsidizes their control, pay, and optionality, and exit is cheap for them (jurisdiction change, time reallocation). Affiliated ventures also sit near the beneficiary end because opportunities flow to them. Ordinary holders, institutional and retail, sit at the target end: they pay the dilution and carry valuation risk with no effective voice; institutional holders have better exit than retail because they can rotate mandates, while retail holders are the most constrained. The board sits nearer the beneficiary end than a neutral institutional seat would, because its members' positions depend on the controller; the Delaware court sits analytically, with no stake. No power-atom-keyed override is authored: the two institutional seats (board, court) point in different directions, and an override keyed on 'institutional' would collapse them into one value.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether this is a rope (genuine coordination for all participants), a snare (pure extraction under a coordination cover), or a tangled rope (both through the same structure). It does not collapse to a snare because the coordination function is real: founder control did enable long-horizon, capital-intensive programs that dispersed shareholders could not have directed, and the affiliated ventures produce real products. It does not collapse to a rope because the control is not minimal-overhead coordination: the extraction is asymmetric, actively enforced, and capitalized into the price. The piton question is separate: the governance apparatus is not inert. The charter, the board, the reincorporation, and the re-run vote are functional enforcement rather than theater alone, which is why theater is authored at 0.5 rather than above it.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    private_benefit_share_of_premium,
    'How much of the cited $1.75T valuation is a control premium capitalizing the controller''s private benefits rather than cash flows or option value available to public holders?',
    'Decomposition of the dual-class vote premium across comparable founder-controlled firms; related-party transaction disclosures; capitalized value of the compensation packages and of opportunities diverted to affiliated ventures.',
    'A large private-benefit share supports this reading''s high extractiveness; a small share would make the dcf_fundamentalist or real_options_technologist readings the better account of the same referent.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(private_benefit_share_of_premium, empirical, 'Private-benefit share of the valuation premium.').

omega_variable(
    cross_venture_allocation_authority,
    'Who decides whether an opportunity belongs to the public company or to the controller''s affiliated ventures, given the charter''s renunciation of corporate opportunities?',
    'Board minutes and related-party committee records; disclosure of allocation decisions; comparison with arm''s-length allocation between unaffiliated firms.',
    'If allocation is unilateral, the affiliated-ventures seat is a substantial beneficiary and public holders'' extractiveness rises; if allocation is negotiated by independent directors, the extraction is bounded.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(cross_venture_allocation_authority, empirical, 'Allocation authority across the controller''s companies.').

omega_variable(
    sibling_reading_disagreement_location,
    'This constraint is the governance_skeptic reading of kernel valuation_legitimacy. Where is the disagreement with sibling readings located structurally?',
    'Per-reading constraint files compared on the same referent: each reading authors its own extractiveness, beneficiary and victim sets, and type; divergence is read from the compiled family and never averaged.',
    'The disagreement is located at the valuation basis and at the controller''s directionality: this reading assigns the controller the beneficiary seat of a transfer (public holders lose), while musk_cult_believer assigns him the source of value (public holders gain); dcf_fundamentalist and real_options_technologist differ on whether the premium is cash-flow-supported or option value. A sibling reading changes the beneficiary set, not the referent.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(sibling_reading_disagreement_location, conceptual, 'Location of the kernel disagreement across readings.').

omega_variable(
    suppression_mechanism_structural_or_internalized,
    'Is minority shareholders'' lack of effective opposition structural (vote arithmetic, controlled-company exemptions) or internalized (deference to the founder''s record, index-mandate passivity)?',
    'Vote tallies on contested packages split by holder type; participation rates in proxy contests; survey evidence of retail attitudes; behavior after the Delaware ruling.',
    'If internalized, effective suppression is higher than the structural measure and persists even if the vote arithmetic changed; if structural, a charter amendment would release the constraint.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_structural_or_internalized, empirical, 'Structural vs internalized suppression of minority voice.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(valuation_legitimacy__governance_skeptic, 2018, 2025).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(valuation_governance_skeptic_tr_t2018, valuation_legitimacy__governance_skeptic, theater_ratio, 2018, 0.3).
narrative_ontology:measurement(valuation_governance_skeptic_tr_t2019, valuation_legitimacy__governance_skeptic, theater_ratio, 2019, 0.32).
narrative_ontology:measurement(valuation_governance_skeptic_tr_t2020, valuation_legitimacy__governance_skeptic, theater_ratio, 2020, 0.35).
narrative_ontology:measurement(valuation_governance_skeptic_tr_t2021, valuation_legitimacy__governance_skeptic, theater_ratio, 2021, 0.37).
narrative_ontology:measurement(valuation_governance_skeptic_tr_t2022, valuation_legitimacy__governance_skeptic, theater_ratio, 2022, 0.39).
narrative_ontology:measurement(valuation_governance_skeptic_tr_t2023, valuation_legitimacy__governance_skeptic, theater_ratio, 2023, 0.41).
narrative_ontology:measurement(valuation_governance_skeptic_tr_t2024, valuation_legitimacy__governance_skeptic, theater_ratio, 2024, 0.46).
narrative_ontology:measurement(valuation_governance_skeptic_tr_t2025, valuation_legitimacy__governance_skeptic, theater_ratio, 2025, 0.5).

% Extraction over time
narrative_ontology:measurement(valuation_governance_skeptic_be_t2018, valuation_legitimacy__governance_skeptic, base_extractiveness, 2018, 0.55).
narrative_ontology:measurement(valuation_governance_skeptic_be_t2019, valuation_legitimacy__governance_skeptic, base_extractiveness, 2019, 0.57).
narrative_ontology:measurement(valuation_governance_skeptic_be_t2020, valuation_legitimacy__governance_skeptic, base_extractiveness, 2020, 0.6).
narrative_ontology:measurement(valuation_governance_skeptic_be_t2021, valuation_legitimacy__governance_skeptic, base_extractiveness, 2021, 0.64).
narrative_ontology:measurement(valuation_governance_skeptic_be_t2022, valuation_legitimacy__governance_skeptic, base_extractiveness, 2022, 0.67).
narrative_ontology:measurement(valuation_governance_skeptic_be_t2023, valuation_legitimacy__governance_skeptic, base_extractiveness, 2023, 0.69).
narrative_ontology:measurement(valuation_governance_skeptic_be_t2024, valuation_legitimacy__governance_skeptic, base_extractiveness, 2024, 0.71).
narrative_ontology:measurement(valuation_governance_skeptic_be_t2025, valuation_legitimacy__governance_skeptic, base_extractiveness, 2025, 0.72).

% Suppression requirement over time
narrative_ontology:measurement(valuation_governance_skeptic_su_t2018, valuation_legitimacy__governance_skeptic, suppression_requirement, 2018, 0.54).
narrative_ontology:measurement(valuation_governance_skeptic_su_t2019, valuation_legitimacy__governance_skeptic, suppression_requirement, 2019, 0.55).
narrative_ontology:measurement(valuation_governance_skeptic_su_t2020, valuation_legitimacy__governance_skeptic, suppression_requirement, 2020, 0.57).
narrative_ontology:measurement(valuation_governance_skeptic_su_t2021, valuation_legitimacy__governance_skeptic, suppression_requirement, 2021, 0.59).
narrative_ontology:measurement(valuation_governance_skeptic_su_t2022, valuation_legitimacy__governance_skeptic, suppression_requirement, 2022, 0.61).
narrative_ontology:measurement(valuation_governance_skeptic_su_t2023, valuation_legitimacy__governance_skeptic, suppression_requirement, 2023, 0.62).
narrative_ontology:measurement(valuation_governance_skeptic_su_t2024, valuation_legitimacy__governance_skeptic, suppression_requirement, 2024, 0.64).
narrative_ontology:measurement(valuation_governance_skeptic_su_t2025, valuation_legitimacy__governance_skeptic, suppression_requirement, 2025, 0.65).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(valuation_legitimacy__governance_skeptic, resource_allocation).
narrative_ontology:affects_constraint(valuation_legitimacy__governance_skeptic, valuation_legitimacy__dcf_fundamentalist).
narrative_ontology:affects_constraint(valuation_legitimacy__governance_skeptic, valuation_legitimacy__real_options_technologist).
narrative_ontology:affects_constraint(valuation_legitimacy__governance_skeptic, valuation_legitimacy__musk_cult_believer).

% DUAL FORMULATION NOTE:
% valuation_legitimacy is a kernel with four declared readings; each emits its own constraint on the same referent (the standing dual-class-controlled valuation). The readings differ in extractiveness, beneficiary/victim sets, and type, and are never averaged into one constraint.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
