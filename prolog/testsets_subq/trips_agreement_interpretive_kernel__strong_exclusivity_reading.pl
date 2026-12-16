% ============================================================================
% CONSTRAINT STORY: trips_agreement_interpretive_kernel__strong_exclusivity_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-10
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_trips_agreement_interpretive_kernel__strong_exclusivity_reading, []).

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
 *   constraint_id: trips_agreement_interpretive_kernel__strong_exclusivity_reading
 *   human_readable: TRIPS Pharmaceutical Patent Exclusivity Regime (Strong Exclusivity Reading)
 *   domain: international trade law / public health / intellectual property
 *
 * SUMMARY:
 *   The TRIPS Agreement requires every WTO member to provide pharmaceutical
 *   product patents, a twenty-year term, and exclusive rights over making,
 *   using, and selling the protected invention, while allowing limited
 *   exceptions and compulsory licensing subject to conditions. This story is
 *   one reading of that text, the strong exclusivity reading: it holds that
 *   Articles 27, 28, 31, and 33 establish a high uniform floor, that Article
 *   31's conditions are the exhaustive list of permissible limitations, that
 *   the Article 30 exception is narrow, and that the 2001 Doha Declaration
 *   clarified rather than expanded the text. Under this reading compulsory
 *   licensing is an exceptional remedy requiring individual merits review,
 *   case-by-case negotiation, adequate remuneration, and predominantly
 *   domestic use; paragraph 6 and Article 31bis are narrow accommodations;
 *   the LDC transition period is time-limited. It is ONE reading of a
 *   contested kernel, not the kernel itself. The sibling public health
 *   flexibility reading construes the same text as embedding broad compulsory
 *   licensing and parallel imports, and the dispute settlement authority
 *   reading locates the meaning in WTO adjudication. The record this reading
 *   has to explain includes the 1998-2001 South African litigation over
 *   medicines, the 2001 Doha Declaration, the 2003 paragraph 6 decision and
 *   2017 Article 31bis, India's 2005 reintroduction of product patents and
 *   the 2013 Novartis ruling, and the COVID-19 waiver debate that produced
 *   only a narrow vaccine waiver at MC12.
 *
 * KEY AGENTS:
 *   - originator_pharmaceutical_firms: Primary beneficiary (powerful/arbitrage) - hold the patent estates and collect the rents
 *   - patent_exporting_governments: Agenda setter (institutional/arbitrage) - negotiate and enforce the regime and benefit indirectly
 *   - national_patent_offices: Agenda setter (institutional/constrained) - administer grant and license decisions
 *   - wto_dispute_panels_and_appellate_body: Agenda setter and observer (institutional/constrained) - interpret and authorize retaliation
 *   - least_developed_country_governments: Primary target (moderate/constrained) - bound to extend protection without an R&D base or budget
 *   - generic_pharmaceutical_manufacturers: Primary target (organized/constrained) - the channel through which price competition reaches poor countries
 *   - patients_in_low_income_countries: Primary target (powerless/trapped) - bear the health cost with no forum and no exit
 *   - public_health_ngos: Excluded (organized/mobile) - would object, are not in the room
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(trips_agreement_interpretive_kernel__strong_exclusivity_reading, 0.7).
domain_priors:suppression_score(trips_agreement_interpretive_kernel__strong_exclusivity_reading, 0.62).
domain_priors:theater_ratio(trips_agreement_interpretive_kernel__strong_exclusivity_reading, 0.38).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(trips_agreement_interpretive_kernel__strong_exclusivity_reading, extractiveness, 0.7).
narrative_ontology:constraint_metric(trips_agreement_interpretive_kernel__strong_exclusivity_reading, suppression_requirement, 0.62).
narrative_ontology:constraint_metric(trips_agreement_interpretive_kernel__strong_exclusivity_reading, theater_ratio, 0.38).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(trips_agreement_interpretive_kernel__strong_exclusivity_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(trips_agreement_interpretive_kernel__strong_exclusivity_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(trips_agreement_interpretive_kernel__strong_exclusivity_reading, tangled_rope).
narrative_ontology:human_readable(trips_agreement_interpretive_kernel__strong_exclusivity_reading, "TRIPS Pharmaceutical Patent Exclusivity Regime (Strong Exclusivity Reading)").
narrative_ontology:topic_domain(trips_agreement_interpretive_kernel__strong_exclusivity_reading, "international trade law / public health / intellectual property").

domain_priors:requires_active_enforcement(trips_agreement_interpretive_kernel__strong_exclusivity_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(trips_agreement_interpretive_kernel__strong_exclusivity_reading, 'ff1582a4-7e3c-4063-82d5-93ab153d0b51').
narrative_ontology:cs_kernel_codification('ff1582a4-7e3c-4063-82d5-93ab153d0b51', formalized).
narrative_ontology:cs_authority_grounding('ff1582a4-7e3c-4063-82d5-93ab153d0b51', lineage).
narrative_ontology:cs_interpretation_layer_present('ff1582a4-7e3c-4063-82d5-93ab153d0b51').
narrative_ontology:cs_reading_relation('ff1582a4-7e3c-4063-82d5-93ab153d0b51', trips_agreement_interpretive_kernel__public_health_flexibility_reading, coexists_with).
narrative_ontology:cs_axiom('ff1582a4-7e3c-4063-82d5-93ab153d0b51', foundational, exclusivity_is_the_primary_innovation_incentive).
narrative_ontology:cs_axiom_status(exclusivity_is_the_primary_innovation_incentive, holdable).
narrative_ontology:cs_axiom_grounding('ff1582a4-7e3c-4063-82d5-93ab153d0b51', exclusivity_is_the_primary_innovation_incentive, instrumental).
narrative_ontology:cs_axiom('ff1582a4-7e3c-4063-82d5-93ab153d0b51', foundational, article_31_conditions_are_the_exhaustive_limits_of_flexibility).
narrative_ontology:cs_axiom_status(article_31_conditions_are_the_exhaustive_limits_of_flexibility, holdable).
narrative_ontology:cs_axiom_grounding('ff1582a4-7e3c-4063-82d5-93ab153d0b51', article_31_conditions_are_the_exhaustive_limits_of_flexibility, conventional).
narrative_ontology:cs_reference_frame('ff1582a4-7e3c-4063-82d5-93ab153d0b51', textual_exclusivity_baseline).
narrative_ontology:cs_drift_state('ff1582a4-7e3c-4063-82d5-93ab153d0b51', post_doha_post_31bis, gap(axiom_overriding, substantial, true)).
narrative_ontology:cs_created_at('ff1582a4-7e3c-4063-82d5-93ab153d0b51', '').
narrative_ontology:cs_kernel_id(trips_agreement_interpretive_kernel__strong_exclusivity_reading, trips_agreement_interpretive_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(trips_agreement_interpretive_kernel__strong_exclusivity_reading, originator_pharmaceutical_firms).
narrative_ontology:constraint_victim(trips_agreement_interpretive_kernel__strong_exclusivity_reading, least_developed_country_governments).
narrative_ontology:constraint_victim(trips_agreement_interpretive_kernel__strong_exclusivity_reading, generic_pharmaceutical_manufacturers).
narrative_ontology:constraint_victim(trips_agreement_interpretive_kernel__strong_exclusivity_reading, patients_in_low_income_countries).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hold the patent estates on most new chemical entities and biologics. Under this reading their twenty-year exclusive rights are enforceable in every WTO member, they can stop generic entry through courts and customs, and during the term they charge prices that are multiples of manufacturing cost. They litigate in national courts, lobby trade agencies for enforcement, and can choose where to file, manufacture, and license. What flows to them is rent; what they point to in return is the R&D pipeline they fund.
narrative_ontology:constraint_stakeholder(trips_agreement_interpretive_kernel__strong_exclusivity_reading, originator_pharmaceutical_firms, beneficiary,
    powerful, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(trips_agreement_interpretive_kernel__strong_exclusivity_reading, originator_pharmaceutical_firms, agenda_setter).

% The governments of the United States, the European Union, Japan, and Switzerland negotiate, staff, and enforce the regime through the TRIPS Council, WTO dispute settlement, and bilateral trade pressure such as Special 301 reports and TRIPS-plus free-trade chapters. Their pharmaceutical sectors generate exports, tax revenue, and employment, so they benefit indirectly from the rents even though they hold no patents themselves. They can route around a blocked multilateral forum by pursuing bilateral channels.
narrative_ontology:constraint_stakeholder(trips_agreement_interpretive_kernel__strong_exclusivity_reading, patent_exporting_governments, agenda_setter,
    institutional, generational, arbitrage, global).

% Examine applications and grant patents under national law implementing the treaty. They apply novelty and inventive-step rules, run pre- and post-grant opposition, decide whether to reject evergreening claims, and process compulsory-license petitions. Their examination capacity is limited and they are subject to political direction, but their decisions determine which products are actually excluded from a market. Their position is administrative rather than partisan, though under this reading the presumption runs toward grant.
narrative_ontology:constraint_stakeholder(trips_agreement_interpretive_kernel__strong_exclusivity_reading, national_patent_offices, agenda_setter,
    institutional, generational, constrained, national).

% Interpret the text when a member complains, with the possibility of authorizing trade retaliation. Under this reading Article 31's conditions are the exhaustive list of permissible limitations and the Article 30 exception is narrow. Panels are bound by the text and by member pressure and cannot easily expand flexibilities without provoking a backlash. The Appellate Body has been paralyzed since 2019, so in practice enforcement rests on bilateral power and ad hoc arrangements as much as on adjudication.
narrative_ontology:constraint_stakeholder(trips_agreement_interpretive_kernel__strong_exclusivity_reading, wto_dispute_panels_and_appellate_body, agenda_setter,
    institutional, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(trips_agreement_interpretive_kernel__strong_exclusivity_reading, wto_dispute_panels_and_appellate_body, observer).

% Bound to extend patent protection despite having almost no pharmaceutical R&D base. They rely on the LDC transition period and on compulsory licensing, but face trade pressure, thin legal capacity, and procurement budgets that cannot cover patented medicines. Health ministries bear the budget cost while their populations bear the health cost. Their constrained exit is real but narrow: they can issue licenses and import parallel goods, at diplomatic cost.
narrative_ontology:constraint_stakeholder(trips_agreement_interpretive_kernel__strong_exclusivity_reading, least_developed_country_governments, payer,
    moderate, generational, constrained, national).

% Manufacture a product only once it is off patent in their jurisdiction or under a compulsory license, and then subject to Article 31 conditions: individual merits review, adequate remuneration, and predominantly domestic use. They face patent litigation, injunctions, and customs seizures of in-transit shipments. Their exit is to other products, other markets, or voluntary licensing arrangements. They are the mechanism through which price competition actually reaches poor countries.
narrative_ontology:constraint_stakeholder(trips_agreement_interpretive_kernel__strong_exclusivity_reading, generic_pharmaceutical_manufacturers, payer,
    organized, biographical, constrained, global).

% Bear the health consequences of the price of medicines. They have no forum, no contractual relation with the patent holder, and no exit from their illness. In 2000, patented first-line antiretroviral therapy cost more than ten thousand dollars per person-year in many markets while generic combinations fell below a hundred dollars once they entered; the same gap recurs for hepatitis C, oncology, and insulin. Their interests are represented only indirectly, by states and by NGOs.
narrative_ontology:constraint_stakeholder(trips_agreement_interpretive_kernel__strong_exclusivity_reading, patients_in_low_income_countries, payer,
    powerless, biographical, trapped, local).

% Coalitions such as MÃ©decins Sans FrontiÃ¨res, the Treatment Action Campaign, and Knowledge Ecology International. They have no vote in the TRIPS Council, though they attend as observers, lobby national delegations, litigate, run treatment programmes, and produce economic analysis. They would argue for broad compulsory licensing and for delinking R&D finance from prices. Under this reading their interpretation of the flexibilities is the losing one, and their exclusion is part of what makes the reading enforceable.
narrative_ontology:constraint_stakeholder(trips_agreement_interpretive_kernel__strong_exclusivity_reading, public_health_ngos, excluded,
    organized, generational, mobile, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(trips_agreement_interpretive_kernel__strong_exclusivity_reading, originator_pharmaceutical_firms).
narrative_ontology:fixing_cost_class(trips_agreement_interpretive_kernel__strong_exclusivity_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Solves a cross-border public-goods and transaction-cost problem: knowledge is non-excludable once disclosed, so a time-limited exclusive right coordinates investment in R&D; and one set of patentability and exclusivity rules across members replaces country-by-country bargaining, giving applicants a single priority date, a predictable term, and mandatory disclosure of the invention.
% TRANSFER_FUNCTION: Moves rents from patients, insurers, and health budgets to originator firms and their shareholders, with smaller flows of licensing revenue and technology transfer. In exchange it transfers disclosed technical knowledge into the public record and finances the R&D pipeline.
% ABSENT_VOICES: Patients in low-income countries, generic manufacturers, and health ministries are not voting members of the TRIPS Council; NGOs sit as observers at best. They would argue that the innovation incentive is real but that exclusivity is a blunt instrument and that the price of medicines is set without their consent. The people most affected by the constraint have the least access to its forum.
% DISAPPEARANCE_RATIONALE: If the exclusivity obligations vanished overnight, generic manufacturers would supply most protected molecules within months, as antiretroviral prices collapsed once generics entered. Originator revenue would fall sharply, R&D financing would shift toward public funding, prizes, or delinkage, pharmaceutical trade and investment patterns would reorganize, and the budgets of health ministries would change on both sides.
% FOUNDING_PROBLEM: Pharmaceutical R&D is a fixed-cost, high-risk activity whose output is easily copied; without enforceable exclusivity in major markets, private investment in new medicines underprovides. In 1995 national patent systems were fragmented and weak in many countries, so the same molecule was protected unevenly and innovators faced uncertain returns.
% FOUNDING_PROBLEM_CORROBORATION: Originator firms and exporting governments attest the problem is live, citing R&D cost estimates and the thin antibiotic pipeline. Outside the beneficiary set, the WHO Consultative Expert Working Group on R&D Financing, MSF, and academic economists corroborate that the innovation problem is real but contest that patents are the necessary or efficient solution, and they attest that the access cost is substantial. No party outside industry disputes that R&D has large fixed costs; what is disputed is how much of the price is the price of innovation.
narrative_ontology:disappearance_verdict(trips_agreement_interpretive_kernel__strong_exclusivity_reading, world_rearranges).
narrative_ontology:founding_problem_status(trips_agreement_interpretive_kernel__strong_exclusivity_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(trips_agreement_interpretive_kernel__strong_exclusivity_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(trips_agreement_interpretive_kernel__strong_exclusivity_reading, 'none', 1).
narrative_ontology:epsilon_provenance(trips_agreement_interpretive_kernel__strong_exclusivity_reading, 0.7, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(trips_agreement_interpretive_kernel__strong_exclusivity_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(trips_agreement_interpretive_kernel__strong_exclusivity_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(trips_agreement_interpretive_kernel__strong_exclusivity_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The claimed type is tangled_rope because the arrangement has both a genuine coordination function (a harmonized, disclosed, time-limited property right addressing a public-goods underinvestment problem) and asymmetric extraction (the right-holder sets a price far above marginal cost for the term, and the parties who pay have no reciprocal say). The metrics are authored descriptively, independently of the claim. Extractiveness 0.70: during the term the price of a protected medicine is a multiple of manufacturing cost and the surplus is captured by the right-holder, though the R&D function is real. Suppression 0.62, not higher, because compulsory licenses have actually been issued (Thailand, Brazil, Ecuador, India's Nexavar license), the LDC carve-out exists, and parallel imports are permitted in some jurisdictions; it is high because enforcement runs through courts, customs, and trade pressure, and because a license requires legal capacity most affected states lack. Theater 0.38: the innovation-incentive narrative is partly real, and partly proxy maintenance (evergreening, product hopping, pay-for-delay, and secondary-use claims defended as innovation). Accessibility collapse 0.55: alternatives exist (voluntary licensing, tiered pricing, prize and delinkage proposals) but are legally or economically costly. Resistance 0.60: the access coalition actively contests this reading and has won declaratory victories. The three series share one seven-point grid over the interval so no metric inherits an end-state value at an earlier time.
 *
 * PERSPECTIVAL GAP:
 *   From the originator's seat the exclusive right is the return on a decade of expensive, high-failure work and the flexibilities are the balance that keeps the system legitimate. From the patient's seat the same text is a price with no counterparty relation, no forum, and no exit from illness. From the generic manufacturer's seat it is a legal minefield around every product. From the LDC government's seat it is a budget line and legal capacity it does not have. The engine computes these divergences from power and exit options, not from this prose; the authored situation text exists so the structural data can be checked against the narrative.
 *
 * DIRECTIONALITY LOGIC:
 *   The originator firms are declared beneficiaries, so their directionality sits near the beneficiary end: the constraint subsidizes them. Patients, LDC governments, and generic manufacturers are declared victims, so they sit toward the target end; patients are nearest full target because they are powerless and trapped, while LDC governments and generic manufacturers are damped toward the middle because their exit is constrained rather than trapped: they can issue or seek licenses, import parallel goods, or shift to other products. The exporting governments and patent offices are agenda setters rather than declared beneficiaries or victims, so they take the engine's fallback for their power atom; their benefit is indirect and their authority is real but not captured by the beneficiary set. No directionality override is declared. One granularity limit is worth recording: the organized atom bundles the generic manufacturers (genuine targets) with the health NGOs (excluded advocates who bear no price), so the engine gives both the same derived directionality, which overstates the NGOs' target position. That is a limit of the power-atom surface, not a claim that NGOs pay the extraction.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem, underprovided R&D due to copyability, is not dead; it is contested. What has atrophied is the claim that a uniform high-exclusivity regime is calibrated to it: the neglected-disease pipeline remains thin exactly where purchasing power is absent, which suggests the mechanism allocates R&D toward profitable diseases rather than toward the public good. This is not a piton: there is a concentrated beneficiary that actively maintains the regime, so the mandatrophy is partial and the R5 status is contested rather than dead. The classification prevents two errors: reading the regime as pure rope would ignore that the price payer and the right-holder are different parties with no reciprocal consent, and reading it as pure snare would ignore the real disclosure, harmonization, and innovation the arrangement produces.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_frame,
    'This constraint is one reading of the TRIPS interpretive kernel, the strong exclusivity reading. What changes structurally under the sibling public health flexibility reading?',
    'Compare against trips_agreement_interpretive_kernel__public_health_flexibility_reading: the readings differ on Article 31''s construction (individual merits, remuneration, domestic-market limitation), on whether Doha creates or merely clarifies flexibilities, and on who occupies the beneficiary and victim seats.',
    'Under the public health reading compulsory licensing becomes routine rather than exceptional, the domestic-market limitation is read narrowly, and the extraction borne by low-income patients and states falls substantially; the patent-holder seat moves from beneficiary toward a constrained participant.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_frame, conceptual, 'Kernel-reading frame: strong exclusivity versus public health flexibility.').

omega_variable(
    innovation_incentive_magnitude,
    'How much of the pharmaceutical R&D pipeline would be lost if the exclusivity term were shortened or compulsory licensing became routine?',
    'Comparative analysis of privately funded versus publicly funded development, patent-expiry behavior, and the neglected-disease pipeline, which receives almost no patent-driven R&D.',
    'If the elasticity of R&D to exclusivity rents is low, a large share of the measured extraction is rent rather than coordination cost and the tangled-rope classification moves toward snare; if high, the extraction is substantially the price of the innovation public good.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(innovation_incentive_magnitude, empirical, 'Whether exclusivity is the binding incentive for innovation.').

omega_variable(
    flexibility_real_vs_nominal,
    'Do the Article 31 flexibilities function in practice, or are they nominal because of trade pressure and limited legal capacity?',
    'Count issued compulsory licenses and their outcomes (Thailand, Brazil, Ecuador, India) against the number of requests made, and examine Special 301 listings and TRIPS-plus bilateral provisions for retaliation against users.',
    'If nominal, the effective suppression is higher than the structural measure suggests and the victims'' exit is closer to trapped than constrained; if real, the extraction is partly mitigated by the regime''s own design.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(flexibility_real_vs_nominal, empirical, 'Whether the treaty''s flexibilities are usable by the parties who need them.').

omega_variable(
    voluntary_licensing_substitution,
    'Would tiered pricing and voluntary licensing have delivered access comparable to generic competition in the absence of compulsory licensing?',
    'Compare access and price data from voluntary-license territories against markets with open generic competition for the same molecules.',
    'If voluntary licensing matches generic entry, the health cost of the extraction is lower than the price data suggest; if not, the extraction is the dominant driver of the access gap.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(voluntary_licensing_substitution, empirical, 'Whether voluntary licensing substitutes for compulsory entry.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(trips_agreement_interpretive_kernel__strong_exclusivity_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(trip_tr_t0, trips_agreement_interpretive_kernel__strong_exclusivity_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(trip_tr_t5, trips_agreement_interpretive_kernel__strong_exclusivity_reading, theater_ratio, 5, 0.24).
narrative_ontology:measurement(trip_tr_t10, trips_agreement_interpretive_kernel__strong_exclusivity_reading, theater_ratio, 10, 0.28).
narrative_ontology:measurement(trip_tr_t15, trips_agreement_interpretive_kernel__strong_exclusivity_reading, theater_ratio, 15, 0.3).
narrative_ontology:measurement(trip_tr_t20, trips_agreement_interpretive_kernel__strong_exclusivity_reading, theater_ratio, 20, 0.33).
narrative_ontology:measurement(trip_tr_t25, trips_agreement_interpretive_kernel__strong_exclusivity_reading, theater_ratio, 25, 0.36).
narrative_ontology:measurement(trip_tr_t30, trips_agreement_interpretive_kernel__strong_exclusivity_reading, theater_ratio, 30, 0.38).

% Extraction over time
narrative_ontology:measurement(trip_be_t0, trips_agreement_interpretive_kernel__strong_exclusivity_reading, base_extractiveness, 0, 0.52).
narrative_ontology:measurement(trip_be_t5, trips_agreement_interpretive_kernel__strong_exclusivity_reading, base_extractiveness, 5, 0.57).
narrative_ontology:measurement(trip_be_t10, trips_agreement_interpretive_kernel__strong_exclusivity_reading, base_extractiveness, 10, 0.61).
narrative_ontology:measurement(trip_be_t15, trips_agreement_interpretive_kernel__strong_exclusivity_reading, base_extractiveness, 15, 0.64).
narrative_ontology:measurement(trip_be_t20, trips_agreement_interpretive_kernel__strong_exclusivity_reading, base_extractiveness, 20, 0.66).
narrative_ontology:measurement(trip_be_t25, trips_agreement_interpretive_kernel__strong_exclusivity_reading, base_extractiveness, 25, 0.69).
narrative_ontology:measurement(trip_be_t30, trips_agreement_interpretive_kernel__strong_exclusivity_reading, base_extractiveness, 30, 0.7).

% Suppression requirement over time
narrative_ontology:measurement(trip_su_t0, trips_agreement_interpretive_kernel__strong_exclusivity_reading, suppression_requirement, 0, 0.52).
narrative_ontology:measurement(trip_su_t5, trips_agreement_interpretive_kernel__strong_exclusivity_reading, suppression_requirement, 5, 0.55).
narrative_ontology:measurement(trip_su_t10, trips_agreement_interpretive_kernel__strong_exclusivity_reading, suppression_requirement, 10, 0.58).
narrative_ontology:measurement(trip_su_t15, trips_agreement_interpretive_kernel__strong_exclusivity_reading, suppression_requirement, 15, 0.6).
narrative_ontology:measurement(trip_su_t20, trips_agreement_interpretive_kernel__strong_exclusivity_reading, suppression_requirement, 20, 0.61).
narrative_ontology:measurement(trip_su_t25, trips_agreement_interpretive_kernel__strong_exclusivity_reading, suppression_requirement, 25, 0.63).
narrative_ontology:measurement(trip_su_t30, trips_agreement_interpretive_kernel__strong_exclusivity_reading, suppression_requirement, 30, 0.62).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(trips_agreement_interpretive_kernel__strong_exclusivity_reading, resource_allocation).
narrative_ontology:affects_constraint(trips_agreement_interpretive_kernel__strong_exclusivity_reading, trips_agreement_interpretive_kernel__public_health_flexibility_reading).
narrative_ontology:affects_constraint(trips_agreement_interpretive_kernel__strong_exclusivity_reading, trips_agreement_interpretive_kernel__dispute_settlement_interpretive_authority).

% DUAL FORMULATION NOTE:
% Constraint family of one kernel: the TRIPS interpretive kernel decomposes into readings (strong exclusivity, public health flexibility, dispute settlement authority) that share a referent but differ in epsilon, beneficiary and victim sets, and classification. They are linked here rather than averaged into one story.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
