% ============================================================================
% CONSTRAINT STORY: one_country_two_systems_framework__sovereignty_primacy_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_one_country_two_systems_framework__sovereignty_primacy_reading, []).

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
 *   constraint_id: one_country_two_systems_framework__sovereignty_primacy_reading
 *   human_readable: One Country, Two Systems under PRC Sovereignty Primacy
 *   domain: constitutional/political/state sovereignty
 *
 * SUMMARY:
 *   The one country two systems framework governs Hong Kong as a Special
 *   Administrative Region of the PRC. Under the sovereignty-primacy reading,
 *   the territory's autonomy is a delegated competence of the central
 *   authorities, revocable when it conflicts with national security or
 *   territorial integrity. The reading is institutionalized in the Basic
 *   Law's grant subject to central interpretation, the NPCSC's power of final
 *   interpretation, the 2020 National Security Law legislated in Beijing and
 *   added to Annex III, the 2021 electoral overhaul, and the 2024 Article 23
 *   legislation, together with mainland security machinery operating in the
 *   territory. The framework also performs genuine coordination: it maintains
 *   a common-law commercial jurisdiction, a separate customs territory, a
 *   convertible currency, and a border regime that serve residents, mainland
 *   enterprises, and international capital. The authored metrics describe the
 *   reading's operation over the 1997-2024 interval, not the reading's
 *   self-description; the reading itself presents the arrangement as
 *   coordination under sovereignty rather than as a constraint on residents.
 *
 * KEY AGENTS:
 *   - PRC central authorities: agenda setter (institutional/arbitrage) - hold sovereignty, interpret the Basic Law, legislated the National Security Law
 *   - Hong Kong SAR government: agenda setter (organized/constrained) - administers the territory under central appointment
 *   - Pro-Beijing establishment: beneficiary (organized/mobile) - holds office after the 2021 electoral overhaul
 *   - Hong Kong business elite: beneficiary (powerful/arbitrage) - profits from stability and mainland capital flows
 *   - International financial firms: beneficiary (powerful/arbitrage) - use the common-law commercial system as an access point
 *   - Pro-democracy civil society: payer (powerless/trapped) - leaders imprisoned, organizations dissolved
 *   - Hong Kong journalists: payer (powerless/constrained) - outlets closed, editors charged
 *   - Hong Kong young residents: payer (powerless/constrained) - political channels closed, emigration the main exit
 *   - Common-law judiciary: payer (institutional/constrained) - final authority on national security lies outside the courts
 *   - Foreign governments and treaty bodies: excluded (institutional/analytical) - issue findings with no enforcement mechanism
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(one_country_two_systems_framework__sovereignty_primacy_reading, 0.72).
domain_priors:suppression_score(one_country_two_systems_framework__sovereignty_primacy_reading, 0.87).
domain_priors:theater_ratio(one_country_two_systems_framework__sovereignty_primacy_reading, 0.48).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(one_country_two_systems_framework__sovereignty_primacy_reading, extractiveness, 0.72).
narrative_ontology:constraint_metric(one_country_two_systems_framework__sovereignty_primacy_reading, suppression_requirement, 0.87).
narrative_ontology:constraint_metric(one_country_two_systems_framework__sovereignty_primacy_reading, theater_ratio, 0.48).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(one_country_two_systems_framework__sovereignty_primacy_reading, accessibility_collapse, 0.7).
narrative_ontology:constraint_metric(one_country_two_systems_framework__sovereignty_primacy_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(one_country_two_systems_framework__sovereignty_primacy_reading, tangled_rope).
narrative_ontology:human_readable(one_country_two_systems_framework__sovereignty_primacy_reading, "One Country, Two Systems under PRC Sovereignty Primacy").
narrative_ontology:topic_domain(one_country_two_systems_framework__sovereignty_primacy_reading, "constitutional/political/state sovereignty").

domain_priors:requires_active_enforcement(one_country_two_systems_framework__sovereignty_primacy_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(one_country_two_systems_framework__sovereignty_primacy_reading, 'd974dd00-60c9-46ae-a6a5-e253fd201a3f').
narrative_ontology:cs_kernel_codification('d974dd00-60c9-46ae-a6a5-e253fd201a3f', fixed_text).
narrative_ontology:cs_authority_grounding('d974dd00-60c9-46ae-a6a5-e253fd201a3f', extraction).
narrative_ontology:cs_interpretation_layer_present('d974dd00-60c9-46ae-a6a5-e253fd201a3f').
narrative_ontology:cs_reading_relation('d974dd00-60c9-46ae-a6a5-e253fd201a3f', one_country_two_systems_framework__autonomy_primacy_reading, forecloses).
narrative_ontology:cs_reading_relation('d974dd00-60c9-46ae-a6a5-e253fd201a3f', one_country_two_systems_framework__balanced_coexistence_reading, influences).
narrative_ontology:cs_axiom('d974dd00-60c9-46ae-a6a5-e253fd201a3f', foundational, autonomy_is_delegated_and_revocable).
narrative_ontology:cs_axiom_status(autonomy_is_delegated_and_revocable, holdable).
narrative_ontology:cs_axiom_grounding('d974dd00-60c9-46ae-a6a5-e253fd201a3f', autonomy_is_delegated_and_revocable, conventional).
narrative_ontology:cs_axiom('d974dd00-60c9-46ae-a6a5-e253fd201a3f', secondary, national_security_overrides_local_autonomy).
narrative_ontology:cs_axiom_status(national_security_overrides_local_autonomy, holdable).
narrative_ontology:cs_axiom_grounding('d974dd00-60c9-46ae-a6a5-e253fd201a3f', national_security_overrides_local_autonomy, deontological).
narrative_ontology:cs_reference_frame('d974dd00-60c9-46ae-a6a5-e253fd201a3f', unitary_sovereignty_delegated_autonomy).
narrative_ontology:cs_drift_state('d974dd00-60c9-46ae-a6a5-e253fd201a3f', post_national_security_legislation, gap(revival_pressure, substantial, true)).
narrative_ontology:cs_created_at('d974dd00-60c9-46ae-a6a5-e253fd201a3f', '').
narrative_ontology:cs_kernel_id(one_country_two_systems_framework__sovereignty_primacy_reading, one_country_two_systems_framework).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(one_country_two_systems_framework__sovereignty_primacy_reading, prc_central_authorities).
narrative_ontology:constraint_beneficiary(one_country_two_systems_framework__sovereignty_primacy_reading, pro_beijing_establishment).
narrative_ontology:constraint_beneficiary(one_country_two_systems_framework__sovereignty_primacy_reading, hong_kong_business_elite).
narrative_ontology:constraint_beneficiary(one_country_two_systems_framework__sovereignty_primacy_reading, international_financial_firms).
narrative_ontology:constraint_victim(one_country_two_systems_framework__sovereignty_primacy_reading, pro_democracy_civil_society).
narrative_ontology:constraint_victim(one_country_two_systems_framework__sovereignty_primacy_reading, hong_kong_journalists).
narrative_ontology:constraint_victim(one_country_two_systems_framework__sovereignty_primacy_reading, hong_kong_young_residents).
narrative_ontology:constraint_victim(one_country_two_systems_framework__sovereignty_primacy_reading, common_law_judiciary).
narrative_ontology:constraint_vindicates(one_country_two_systems_framework__sovereignty_primacy_reading, full_jurisdiction_doctrine).
narrative_ontology:constraint_vindicates(one_country_two_systems_framework__sovereignty_primacy_reading, national_security_primacy_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Holds sovereignty over Hong Kong under the Basic Law, interprets and amends that law through the NPCSC, and legislated the National Security Law in Beijing before adding it to Annex III. Maintains the Liaison Office and national security machinery in the territory, appoints the Chief Executive, and restructured the electoral system in 2021. Treats autonomy as a delegated competence that can be narrowed whenever it judges national security or territorial integrity to require it.
narrative_ontology:constraint_stakeholder(one_country_two_systems_framework__sovereignty_primacy_reading, prc_central_authorities, agenda_setter,
    institutional, civilizational, arbitrage, national).

% Administers the territory: police, prosecution, court administration, and the civil service. The Chief Executive is appointed by Beijing after selection by a committee whose composition was reshaped in 2021, and the government answers to the central authorities on national security matters. It carries real responsibility for housing, health, and the economy, but its room to maneuver on political questions is set elsewhere.
narrative_ontology:constraint_stakeholder(one_country_two_systems_framework__sovereignty_primacy_reading, hong_kong_sar_government, agenda_setter,
    organized, biographical, constrained, regional).

% Political parties, trade unions, and district figures aligned with the central authorities. After the 2021 electoral overhaul they hold most Legislative Council seats and the committees that select the Chief Executive. They collect office, patronage, and access from the arrangement, and they can move between Hong Kong and mainland positions.
narrative_ontology:constraint_stakeholder(one_country_two_systems_framework__sovereignty_primacy_reading, pro_beijing_establishment, beneficiary,
    organized, biographical, mobile, regional).

% Property developers, tycoons, and family conglomerates whose holdings depend on the territory's stability and on mainland capital flows. They benefit from the common law commercial system, low taxes, and the absence of political disruption, have largely accommodated the post-2020 changes, and hold capital mobile enough to relocate if returns deteriorate.
narrative_ontology:constraint_stakeholder(one_country_two_systems_framework__sovereignty_primacy_reading, hong_kong_business_elite, beneficiary,
    powerful, biographical, arbitrage, regional).

% Banks, asset managers, and law firms that use Hong Kong as an access point to mainland capital markets and as a listing and arbitration venue. They value the common law and the currency board, can move desks to Singapore or elsewhere at a cost, and treat political risk as a pricing input rather than a constraint they can change.
narrative_ontology:constraint_stakeholder(one_country_two_systems_framework__sovereignty_primacy_reading, international_financial_firms, beneficiary,
    powerful, biographical, arbitrage, global).

% Political parties, unions, student groups, and NGOs that sought universal suffrage and checks on mainland interference. After the National Security Law, the 2021 electoral changes, and Article 23, many leaders are imprisoned awaiting trial or serving sentences, many others have left, and organizations have dissolved. Legal political channels have closed, and leaving the territory is the only exit available to most.
narrative_ontology:constraint_stakeholder(one_country_two_systems_framework__sovereignty_primacy_reading, pro_democracy_civil_society, payer,
    powerless, biographical, trapped, regional).

% Reporters, editors, and publishers at independent outlets. Several papers and online outlets have closed, editors have been charged or detained, and the remaining press has narrowed its coverage of mainland and security topics. Those who stay adapt their work; those who leave lose their audience and sources.
narrative_ontology:constraint_stakeholder(one_country_two_systems_framework__sovereignty_primacy_reading, hong_kong_journalists, payer,
    powerless, biographical, constrained, regional).

% People in their twenties and thirties who experienced the 2014 and 2019 mobilizations and now face a political system with no opposition seats, national security education in schools, and travel and employment risk tied to political history. Many have emigrated to the UK, Canada, Taiwan, and Australia; those who remain weigh family, career, and housing against political silence.
narrative_ontology:constraint_stakeholder(one_country_two_systems_framework__sovereignty_primacy_reading, hong_kong_young_residents, payer,
    powerless, biographical, constrained, regional).

% Judges of the High Court and Court of Final Appeal who apply the Basic Law, the common law, and now the National Security Law. Designated judges hear security cases, the Chief Executive certifies national security questions that courts must accept, and NPCSC interpretations bind them. Several overseas judges have resigned from the Court of Final Appeal, while the courts retain substantial authority in commercial matters.
narrative_ontology:constraint_stakeholder(one_country_two_systems_framework__sovereignty_primacy_reading, common_law_judiciary, payer,
    institutional, generational, constrained, regional).

% The UK as Joint Declaration co-signatory, the UN human rights treaty bodies, and governments that review Hong Kong's compliance. They issue findings that the Joint Declaration's commitments and civil and political rights have been curtailed, but they have no enforcement mechanism and are not admitted to the domestic legal process.
narrative_ontology:constraint_stakeholder(one_country_two_systems_framework__sovereignty_primacy_reading, foreign_governments_and_treaty_bodies, excluded,
    institutional, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(one_country_two_systems_framework__sovereignty_primacy_reading, prc_central_authorities).
narrative_ontology:fixing_cost_class(one_country_two_systems_framework__sovereignty_primacy_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a single constitutional and legal framework that lets a capitalist common-law territory with its own currency, customs, and border operate within a socialist sovereign state, supporting international finance, arbitration, and cross-border family and commercial life without a full administrative merger.
% TRANSFER_FUNCTION: Moves political authority and compliance upward: electoral design, autonomy decisions, and national security enforcement flow from Hong Kong's institutions and residents toward the central authorities. Economically it channels capital through Hong Kong's markets, with listing and property gains accruing to mainland enterprises and a connected local elite.
% ABSENT_VOICES: Hong Kong's pro-democracy electorate, which has no representation after the 2021 electoral changes, and the UK as Joint Declaration co-signatory, which is not admitted to the domestic legal process. They would argue that autonomy is treaty-bound and that the post-2020 changes breach the framework; they are excluded from the institutions that interpret it.
% DISAPPEARANCE_RATIONALE: If PRC sovereign primacy over Hong Kong vanished overnight, the territory's legal status, border regime, currency, court system, and financial role would all be in question, and the residents' citizenship, property rights, and mobility would be reorganized; mainland capital access and the international firms dependent on it would relocate.
% FOUNDING_PROBLEM: The 1997 handover required reconciling PRC sovereignty over a capitalist city with its colonial-era common law, economy, and international role, while offering a model of peaceful reunification that could also be presented to Taiwan; the Basic Law promised a high degree of autonomy and an unchanged way of life for fifty years.
% FOUNDING_PROBLEM_CORROBORATION: The central authorities attest that the founding problem is live, citing secession, subversion, and foreign interference. The UK government, UN treaty bodies, and Hong Kong democracy advocates attest that reconciliation has been replaced by integration and that the founding bargain is being extinguished. Business elites and international firms attest to continued prosperity without attesting to autonomy. No party outside the central authorities attests that the arrangement still serves autonomy as originally promised.
narrative_ontology:disappearance_verdict(one_country_two_systems_framework__sovereignty_primacy_reading, world_rearranges).
narrative_ontology:founding_problem_status(one_country_two_systems_framework__sovereignty_primacy_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(one_country_two_systems_framework__sovereignty_primacy_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(one_country_two_systems_framework__sovereignty_primacy_reading, 'none', 1).
narrative_ontology:epsilon_provenance(one_country_two_systems_framework__sovereignty_primacy_reading, 0.72, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(one_country_two_systems_framework__sovereignty_primacy_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(one_country_two_systems_framework__sovereignty_primacy_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(one_country_two_systems_framework__sovereignty_primacy_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness rises from 0.35 at the 1997 handover to 0.72 in 2024, with the steepest step at 2020 (0.65) when the National Security Law took effect; suppression requirement tracks it from 0.20 to 0.87, because the arrangement's persistence in the political domain depends on prosecutions, pre-trial detention, electoral exclusion, and press closures rather than on consent. Theater ratio rises more slowly, from 0.12 to 0.48: the two-systems forms (Legislative Council, courts, Basic Law ceremony) remain while their decision content narrows, but enforcement is functional rather than performative, so theater stays below the substitution threshold. Accessibility collapse (0.70) reflects the closure of electoral and legal channels after 2021 with emigration as the remaining exit; resistance (0.55) reflects the 2019 mobilization and continuing diaspora opposition, muted inside the territory by legal risk. All three tracked metrics share one time grid (0, 5, 10, 15, 20, 23, 24, 27, corresponding to 1997-2024) so that no metric's end-state is substituted at earlier points; the series are secular trends with a break at 2020 rather than a cycle.
 *
 * PERSPECTIVAL GAP:
 *   From the central authorities' seat the arrangement is coordination: sovereignty is defended and the territory prospers. From the imprisoned activist's seat the same structure is enforced political control with closed exits. From the business elite's seat it is profitable stability requiring political accommodation. From the judiciary's seat it is a legal order whose final authority lies outside the courtroom. From the journalist's seat it is a narrowing space whose boundary is discovered case by case. The engine computes these differences from power, exit, and role; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   The central authorities set and enforce the arrangement and collect political compliance, so they sit near the center despite being the principal beneficiary. The pro-Beijing establishment, business elite, and international firms collect offices, stability, and market access, so their direction sits near the beneficiary end, though firms have arbitrage-grade exit. Pro-democracy civil society, journalists, young residents, and the common-law judiciary bear the costs and have constrained or trapped exits, so their direction sits near the target end. Foreign governments are analytical: they can speak but cannot act within the system.
 *
 * MANDATROPHY ANALYSIS:
 *   The one country two systems formula was built to manage a handover and to model reunification. Whether its mandate is live or has been replaced is contested: the central authorities treat security integration as the mandate's fulfillment, while the autonomy camp treats it as the mandate's death. Because the metrics show rising enforcement alongside preserved economic coordination, the classification as tangled rope rather than pure extraction depends on whether the financial and legal functions are real coordination or merely the cover under which control is exercised; the coordination_extraction_boundary omega records that this remains unresolved.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_sovereignty_primacy,
    'Is the one country two systems framework a delegation revocable at sovereign discretion, or a binding commitment reserving substantive autonomy to Hong Kong?',
    'No neutral adjudicator exists: the NPCSC is the final interpreter of the Basic Law, and international treaty bodies have no enforcement mechanism. Resolution would require the sovereign to accept an external interpreter, which it has not done.',
    'If autonomy is reserved and binding, the post-2020 legislation is a breach and the arrangement''s extraction is illegitimate; if delegated and revocable, the same legislation is the exercise of a retained competence and the extraction is the price of sovereignty.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_sovereignty_primacy, conceptual, 'Kernel under-determination: delegation versus reservation. This story instantiates the sovereignty_primacy_reading; sibling readings locate the same disagreement at the enforceability of the Joint Declaration and the finality of NPCSC interpretation.').

omega_variable(
    coordination_extraction_boundary,
    'Are Hong Kong''s common-law commercial system, currency board, customs territory, and border regime genuine coordination that benefits residents broadly, or administered differences that mainly serve the central authorities and a connected elite?',
    'Compare the incidence of benefits: what share of residents'' income, housing, and mobility depends on the distinct institutions versus on mainland capital access; and whether the same functions could be served by the mainland legal and financial system, as Shanghai''s development partially tests.',
    'If the coordination is genuine and broad, the constraint is a tangled rope whose extraction sits in the political domain; if the distinct institutions mainly serve a narrow set, the coordination story is cover and the classification moves toward snare.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(coordination_extraction_boundary, empirical, 'Whether the two-systems institutions are genuine coordination or extraction cover.').

omega_variable(
    security_threat_empirics,
    'Was there a substantial, legally cognizable threat of secession, subversion, terrorism, or collusion with foreign forces sufficient to justify the scope of the National Security Law and its enforcement pattern?',
    'Independent assessment of declassified evidence and of the prosecutorial record: what share of national security cases involve violence, weapons, or conspiracy versus speech, publishing, and political association.',
    'If the threat was grave and imminent, the enforcement is defensive coordination and lowers the effective extractiveness; if cases overwhelmingly target speech and association, the security framing is the cover under which political control is exercised.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(security_threat_empirics, empirical, 'Whether national security enforcement responds to a real threat or to political opposition.').

omega_variable(
    two_systems_residue,
    'Is the remaining distinctiveness of Hong Kong (common law, separate currency, customs, border, judicial personnel) substantive autonomy or administered difference that the sovereign may adjust at will?',
    'Observe what happens when the residue conflicts with central priorities: whether courts, currency, or border policy prevail against central preference in a contested case, or are adjusted by interpretation or legislation.',
    'If the residue survives because the central authorities tolerate it, this reading is confirmed and the arrangement is delegated autonomy; if it survives because it constrains them, the autonomy reading gains support and this reading''s extraction measure is overstated.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(two_systems_residue, conceptual, 'Whether the surviving two-systems institutions are autonomy or tolerated difference.').

omega_variable(
    scaffold_horizon_2047,
    'Is the framework a durable arrangement or a transitional scaffold whose unchanged-for-fifty-years horizon implies convergence after 2047?',
    'Official statements and legal instruments about the post-2047 order, plus the trajectory of legal and political integration before that date.',
    'If the framework is transitional, its coordination function is time-limited and its classification is scaffold-like; if durable, the remaining two-systems institutions are stable design features.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(scaffold_horizon_2047, conceptual, 'Whether the fifty-year horizon marks transition or durability.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(one_country_two_systems_framework__sovereignty_primacy_reading, 0, 27).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(one__tr_t0, one_country_two_systems_framework__sovereignty_primacy_reading, theater_ratio, 0, 0.12).
narrative_ontology:measurement(one__tr_t5, one_country_two_systems_framework__sovereignty_primacy_reading, theater_ratio, 5, 0.15).
narrative_ontology:measurement(one__tr_t10, one_country_two_systems_framework__sovereignty_primacy_reading, theater_ratio, 10, 0.19).
narrative_ontology:measurement(one__tr_t15, one_country_two_systems_framework__sovereignty_primacy_reading, theater_ratio, 15, 0.24).
narrative_ontology:measurement(one__tr_t20, one_country_two_systems_framework__sovereignty_primacy_reading, theater_ratio, 20, 0.31).
narrative_ontology:measurement(one__tr_t23, one_country_two_systems_framework__sovereignty_primacy_reading, theater_ratio, 23, 0.42).
narrative_ontology:measurement(one__tr_t24, one_country_two_systems_framework__sovereignty_primacy_reading, theater_ratio, 24, 0.45).
narrative_ontology:measurement(one__tr_t27, one_country_two_systems_framework__sovereignty_primacy_reading, theater_ratio, 27, 0.48).

% Extraction over time
narrative_ontology:measurement(one__be_t0, one_country_two_systems_framework__sovereignty_primacy_reading, base_extractiveness, 0, 0.35).
narrative_ontology:measurement(one__be_t5, one_country_two_systems_framework__sovereignty_primacy_reading, base_extractiveness, 5, 0.37).
narrative_ontology:measurement(one__be_t10, one_country_two_systems_framework__sovereignty_primacy_reading, base_extractiveness, 10, 0.39).
narrative_ontology:measurement(one__be_t15, one_country_two_systems_framework__sovereignty_primacy_reading, base_extractiveness, 15, 0.43).
narrative_ontology:measurement(one__be_t20, one_country_two_systems_framework__sovereignty_primacy_reading, base_extractiveness, 20, 0.49).
narrative_ontology:measurement(one__be_t23, one_country_two_systems_framework__sovereignty_primacy_reading, base_extractiveness, 23, 0.65).
narrative_ontology:measurement(one__be_t24, one_country_two_systems_framework__sovereignty_primacy_reading, base_extractiveness, 24, 0.69).
narrative_ontology:measurement(one__be_t27, one_country_two_systems_framework__sovereignty_primacy_reading, base_extractiveness, 27, 0.72).

% Suppression requirement over time
narrative_ontology:measurement(one__su_t0, one_country_two_systems_framework__sovereignty_primacy_reading, suppression_requirement, 0, 0.2).
narrative_ontology:measurement(one__su_t5, one_country_two_systems_framework__sovereignty_primacy_reading, suppression_requirement, 5, 0.22).
narrative_ontology:measurement(one__su_t10, one_country_two_systems_framework__sovereignty_primacy_reading, suppression_requirement, 10, 0.24).
narrative_ontology:measurement(one__su_t15, one_country_two_systems_framework__sovereignty_primacy_reading, suppression_requirement, 15, 0.32).
narrative_ontology:measurement(one__su_t20, one_country_two_systems_framework__sovereignty_primacy_reading, suppression_requirement, 20, 0.44).
narrative_ontology:measurement(one__su_t23, one_country_two_systems_framework__sovereignty_primacy_reading, suppression_requirement, 23, 0.78).
narrative_ontology:measurement(one__su_t24, one_country_two_systems_framework__sovereignty_primacy_reading, suppression_requirement, 24, 0.84).
narrative_ontology:measurement(one__su_t27, one_country_two_systems_framework__sovereignty_primacy_reading, suppression_requirement, 27, 0.87).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(one_country_two_systems_framework__sovereignty_primacy_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(one_country_two_systems_framework__sovereignty_primacy_reading, one_country_two_systems_framework__autonomy_primacy_reading).
narrative_ontology:affects_constraint(one_country_two_systems_framework__sovereignty_primacy_reading, one_country_two_systems_framework__balanced_coexistence_reading).

% DUAL FORMULATION NOTE:
% Family decomposition of the one_country_two_systems_framework kernel: the sovereignty primacy, autonomy primacy, and balanced coexistence readings are structurally distinct constraints over the same kernel. They share the referent (the standing Hong Kong arrangement) but differ in beneficiary/victim structure and in epsilon: the autonomy reading locates the extraction in the central authorities' post-2020 actions and treats residents as beneficiaries of protected autonomy; this reading locates extraction in the political domain while treating the economic coordination as genuine. Each reading is authored as its own epsilon-invariant story.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
