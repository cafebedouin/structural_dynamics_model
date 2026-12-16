% ============================================================================
% CONSTRAINT STORY: trips_agreement_interpretive_kernel__dispute_settlement_interpretive_authority
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_trips_agreement_interpretive_kernel__dispute_settlement_interpretive_authority, []).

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
 *   constraint_id: trips_agreement_interpretive_kernel__dispute_settlement_interpretive_authority
 *   human_readable: WTO Dispute Settlement Interpretive Authority over TRIPS
 *   domain: international_trade_law/intellectual_property/public_health
 *
 * SUMMARY:
 *   TRIPS is a short and ambiguous treaty, and the WTO dispute-settlement
 *   system is the institution that says what it means. Panels hear disputes
 *   and write interpretations; reports are adopted unless every member
 *   including the winner rejects them; a respondent that fails to comply can
 *   face authorized countermeasures. This reading treats that procedural
 *   authority as the kernel's operative content: TRIPS means what a panel has
 *   held, backed by the threat of retaliation. Since December 2019 the
 *   Appellate Body has been empty because the United States blocks
 *   appointments, so appellate review is unavailable, panel reports become
 *   final de facto, some members use the Multi-Party Interim Appeal
 *   Arrangement, and others appeal into the void to stall adoption. The claim
 *   is tangled rope: a genuine coordination service (one forum, predictable
 *   interpretation, weak members have won cases) delivered by a structure
 *   whose enforcement is proportional to market size and whose precedent
 *   locks in substantive readings that decide who pays for medicines. It is
 *   one reading of the trips_agreement_interpretive_kernel; the substantive
 *   readings contest what the text means, while this reading contests who
 *   decides and with what sanction.
 *
 * KEY AGENTS:
 *   - wto_dispute_settlement_body: Administrator (institutional/constrained) -- establishes panels, adopts reports by negative consensus, authorizes countermeasures
 *   - dispute_panel_interpreters: Interpreter (moderate/mobile) -- write the operative reading of TRIPS articles
 *   - appellate_body_review: Blocked reviewer (institutional/trapped) -- non-functional since 2019
 *   - pharmaceutical_ip_holders: Primary beneficiary (powerful/mobile) -- collects patent rents secured by interpretive authority
 *   - large_market_trade_powers: Beneficiary and enforcer (institutional/arbitrage) -- credible countermeasure threat
 *   - developing_member_governments: Target (organized/constrained) -- respond to complaints and cannot match retaliation
 *   - generic_drug_manufacturers: Target (organized/constrained) -- market bounded by interpretation
 *   - low_income_patent_dependent_patients: Terminal target (powerless/trapped) -- bear the price consequences
 *   - national_patent_offices_and_courts: Front-line implementer (organized/constrained) -- discretion bounded by panel rulings
 *   - access_to_medicines_ngos: Excluded voice (moderate/constrained) -- amicus only, no standing
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(trips_agreement_interpretive_kernel__dispute_settlement_interpretive_authority, 0.58).
domain_priors:suppression_score(trips_agreement_interpretive_kernel__dispute_settlement_interpretive_authority, 0.55).
domain_priors:theater_ratio(trips_agreement_interpretive_kernel__dispute_settlement_interpretive_authority, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(trips_agreement_interpretive_kernel__dispute_settlement_interpretive_authority, extractiveness, 0.58).
narrative_ontology:constraint_metric(trips_agreement_interpretive_kernel__dispute_settlement_interpretive_authority, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(trips_agreement_interpretive_kernel__dispute_settlement_interpretive_authority, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(trips_agreement_interpretive_kernel__dispute_settlement_interpretive_authority, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(trips_agreement_interpretive_kernel__dispute_settlement_interpretive_authority, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(trips_agreement_interpretive_kernel__dispute_settlement_interpretive_authority, tangled_rope).
narrative_ontology:human_readable(trips_agreement_interpretive_kernel__dispute_settlement_interpretive_authority, "WTO Dispute Settlement Interpretive Authority over TRIPS").
narrative_ontology:topic_domain(trips_agreement_interpretive_kernel__dispute_settlement_interpretive_authority, "international_trade_law/intellectual_property/public_health").

domain_priors:requires_active_enforcement(trips_agreement_interpretive_kernel__dispute_settlement_interpretive_authority).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(trips_agreement_interpretive_kernel__dispute_settlement_interpretive_authority, 'b1068c3b-279f-4c88-a24e-4ed16f467885').
narrative_ontology:cs_kernel_codification('b1068c3b-279f-4c88-a24e-4ed16f467885', fixed_text).
narrative_ontology:cs_authority_grounding('b1068c3b-279f-4c88-a24e-4ed16f467885', lineage).
narrative_ontology:cs_interpretation_layer_present('b1068c3b-279f-4c88-a24e-4ed16f467885').
narrative_ontology:cs_reading_relation('b1068c3b-279f-4c88-a24e-4ed16f467885', trips_agreement_interpretive_kernel__strong_exclusivity_reading, influences).
narrative_ontology:cs_reading_relation('b1068c3b-279f-4c88-a24e-4ed16f467885', trips_agreement_interpretive_kernel__public_health_flexibility_reading, influences).
narrative_ontology:cs_axiom('b1068c3b-279f-4c88-a24e-4ed16f467885', foundational, panel_reports_constitute_authoritative_interpretation).
narrative_ontology:cs_axiom_status(panel_reports_constitute_authoritative_interpretation, holdable).
narrative_ontology:cs_axiom_grounding('b1068c3b-279f-4c88-a24e-4ed16f467885', panel_reports_constitute_authoritative_interpretation, conventional).
narrative_ontology:cs_axiom('b1068c3b-279f-4c88-a24e-4ed16f467885', secondary, countermeasure_capacity_determines_compliance).
narrative_ontology:cs_axiom_status(countermeasure_capacity_determines_compliance, holdable).
narrative_ontology:cs_axiom_grounding('b1068c3b-279f-4c88-a24e-4ed16f467885', countermeasure_capacity_determines_compliance, empirically_contingent).
narrative_ontology:cs_reference_frame('b1068c3b-279f-4c88-a24e-4ed16f467885', binding_multilateral_adjudication).
narrative_ontology:cs_drift_state('b1068c3b-279f-4c88-a24e-4ed16f467885', post_appellate_body_collapse, gap(authority_erosion, substantial, true)).
narrative_ontology:cs_created_at('b1068c3b-279f-4c88-a24e-4ed16f467885', '').
narrative_ontology:cs_kernel_id(trips_agreement_interpretive_kernel__dispute_settlement_interpretive_authority, trips_agreement_interpretive_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(trips_agreement_interpretive_kernel__dispute_settlement_interpretive_authority, pharmaceutical_ip_holders).
narrative_ontology:constraint_beneficiary(trips_agreement_interpretive_kernel__dispute_settlement_interpretive_authority, large_market_trade_powers).
narrative_ontology:constraint_victim(trips_agreement_interpretive_kernel__dispute_settlement_interpretive_authority, low_income_patent_dependent_patients).
narrative_ontology:constraint_victim(trips_agreement_interpretive_kernel__dispute_settlement_interpretive_authority, generic_drug_manufacturers).
narrative_ontology:constraint_victim(trips_agreement_interpretive_kernel__dispute_settlement_interpretive_authority, developing_member_governments).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(trips_agreement_interpretive_kernel__dispute_settlement_interpretive_authority, national_patent_offices_and_courts).
narrative_ontology:constraint_vindicates(trips_agreement_interpretive_kernel__dispute_settlement_interpretive_authority, compulsory_multilateral_jurisdiction).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers consultations, panel establishment, and the adoption of reports by negative consensus. It converts a contested treaty text into operative rulings and authorizes countermeasures when a respondent fails to bring its measures into conformity. Its membership is the WTO's, so it cannot appoint judges or reverse a ruling without consensus.
narrative_ontology:constraint_stakeholder(trips_agreement_interpretive_kernel__dispute_settlement_interpretive_authority, wto_dispute_settlement_body, agenda_setter,
    institutional, generational, constrained, global).

% Sit three to a panel, selected from indicative lists for trade-law expertise, and write the reasoning that becomes the operative interpretation of TRIPS articles. They cite prior reports for predictability. Their professional formation, current practice, and future career options sit inside a trade-law community where IP-exporting governments and firms are major employers and repeat participants.
narrative_ontology:constraint_stakeholder(trips_agreement_interpretive_kernel__dispute_settlement_interpretive_authority, dispute_panel_interpreters, agenda_setter,
    moderate, biographical, mobile, global).

% Has not been replenished since December 2019 because the United States blocks appointments. Appeals therefore cannot be completed: panel reports become final de facto, some members participate in the Multi-Party Interim Appeal Arrangement, and a losing respondent can notify an appeal to keep a report from being adopted. The review tier exists on paper and is empty in practice.
narrative_ontology:constraint_stakeholder(trips_agreement_interpretive_kernel__dispute_settlement_interpretive_authority, appellate_body_review, agenda_setter,
    institutional, generational, trapped, global).

% Hold patents on medicines and vaccines whose market exclusivity is enforced through national offices and courts. They file amicus submissions in TRIPS disputes, fund trade-law advocacy, and gain when a panel reads TRIPS as mandating exclusivity. A ruling against them would not dissolve their patents, but it would weaken the multilateral cover and the negotiating position behind them.
narrative_ontology:constraint_stakeholder(trips_agreement_interpretive_kernel__dispute_settlement_interpretive_authority, pharmaceutical_ip_holders, beneficiary,
    powerful, generational, mobile, global).

% Bring most TRIPS-related complaints and can credibly authorize countermeasures because they are large export markets. They also block Appellate Body appointments while continuing to use panels and bilateral leverage such as statutory IP enforcement mechanisms and TRIPS-plus free-trade chapters. Compliance pressure flows from their market size at least as much as from the reasoning of the ruling.
narrative_ontology:constraint_stakeholder(trips_agreement_interpretive_kernel__dispute_settlement_interpretive_authority, large_market_trade_powers, beneficiary,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(trips_agreement_interpretive_kernel__dispute_settlement_interpretive_authority, large_market_trade_powers, agenda_setter).

% Implement TRIPS through domestic law revision and are frequent respondents in intellectual-property disputes. They can invoke flexibilities but face countermeasure threats they cannot match, because their markets are small for the complainant. They also absorb the legal cost of defending a panel, which can exceed the value of the patented goods in the dispute.
narrative_ontology:constraint_stakeholder(trips_agreement_interpretive_kernel__dispute_settlement_interpretive_authority, developing_member_governments, payer,
    organized, generational, constrained, global).

% Produce off-patent and compulsorily licensed medicines, so their market depends on what a patent office or court reads TRIPS to permit. A panel interpretation that narrows compulsory licensing or parallel imports shrinks their addressable market. They have no standing in WTO disputes; a member government must represent them, and often does not.
narrative_ontology:constraint_stakeholder(trips_agreement_interpretive_kernel__dispute_settlement_interpretive_authority, generic_drug_manufacturers, payer,
    organized, biographical, constrained, global).

% Depend on medicines whose price is set by patent exclusivity and on the compulsory-license decisions of their own governments. They are represented in no dispute; their interest appears only in amicus briefs or in the public-health arguments of member governments. Where a medicine is unaffordable their options are out-of-pocket purchase, rationing, or going without.
narrative_ontology:constraint_stakeholder(trips_agreement_interpretive_kernel__dispute_settlement_interpretive_authority, low_income_patent_dependent_patients, payer,
    powerless, biographical, trapped, local).

% Grant patents and issue compulsory licenses under domestic law, and their decisions are the site where TRIPS flexibilities become practice. A WTO ruling against a member's law disciplines them directly, so their interpretive discretion is bounded by what panels have already said. They bear the cost of defending those readings through their government.
narrative_ontology:constraint_stakeholder(trips_agreement_interpretive_kernel__dispute_settlement_interpretive_authority, national_patent_offices_and_courts, payer,
    organized, generational, constrained, national).

% Submit amicus briefs and document the access consequences of patent enforcement, but hold no party standing in WTO disputes. They argue that Article 7 objectives and the Doha Declaration on TRIPS and Public Health should govern interpretation. Their submissions are accepted at panel discretion and carry no weight in adoption.
narrative_ontology:constraint_stakeholder(trips_agreement_interpretive_kernel__dispute_settlement_interpretive_authority, access_to_medicines_ngos, excluded,
    moderate, biographical, constrained, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(trips_agreement_interpretive_kernel__dispute_settlement_interpretive_authority, pharmaceutical_ip_holders).
narrative_ontology:fixing_cost_class(trips_agreement_interpretive_kernel__dispute_settlement_interpretive_authority, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Supplies a single compulsory forum and a shared interpretive vocabulary for disputes over TRIPS obligations, so members do not resolve intellectual-property conflicts through unilateral tariffs, and so patent and licensing expectations are stable enough to support cross-border pharmaceutical trade and investment.
% TRANSFER_FUNCTION: Converts treaty ambiguity into enforceable obligations, and moves compliance pressure from complainants (usually IP-exporting economies with large markets) to respondents (usually net IP importers), while the patent rents secured by exclusivity-consistent interpretation flow to intellectual-property holders.
% ABSENT_VOICES: Patent-dependent patients in low-income countries, generic manufacturers, and public-health ministries have no standing as parties; they appear only through amicus briefs or through a member government that chooses to carry the case. They would argue that Article 7 and the Doha Declaration should govern interpretation, and that the dispute mechanism has quietly read the flexibilities down.
% DISAPPEARANCE_RATIONALE: If panel authority and countermeasure authorization vanished overnight, TRIPS meaning would fragment: IP-exporting members would revert to unilateral trade measures and bilateral TRIPS-plus agreements, IP-importing members would legislate broad compulsory licensing, and pharmaceutical holders would lose the multilateral enforcement channel they now rely on for cover. The post-2019 Appellate Body collapse is a partial natural experiment: appeals into the void and MPIA fragmentation already show the shape of the rearrangement.
% FOUNDING_PROBLEM: The Uruguay Round created enforceable intellectual-property obligations without an agreed method for deciding what they meant; the Dispute Settlement Understanding was meant to provide one adjudicating path with near-automatic adoption of reports.
% FOUNDING_PROBLEM_CORROBORATION: The WTO Secretariat, panels, and IP-exporting members attest that interpretive uniformity remains the working function and that panels still deliver it. Developing-country members, public-health NGOs, and the United States' own Appellate Body blocking statements attest that authoritative interpretation is no longer delivered multilaterally. No party outside the benefiting set attests that the mechanism still binds symmetrically.
narrative_ontology:disappearance_verdict(trips_agreement_interpretive_kernel__dispute_settlement_interpretive_authority, world_rearranges).
narrative_ontology:founding_problem_status(trips_agreement_interpretive_kernel__dispute_settlement_interpretive_authority, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(trips_agreement_interpretive_kernel__dispute_settlement_interpretive_authority, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(trips_agreement_interpretive_kernel__dispute_settlement_interpretive_authority, 'none', 1).
narrative_ontology:epsilon_provenance(trips_agreement_interpretive_kernel__dispute_settlement_interpretive_authority, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(trips_agreement_interpretive_kernel__dispute_settlement_interpretive_authority_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(trips_agreement_interpretive_kernel__dispute_settlement_interpretive_authority, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(trips_agreement_interpretive_kernel__dispute_settlement_interpretive_authority_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is substantial but not dominant (0.58): the dispute system delivers a real service -- one compulsory forum, reasoned reports, and a record in which small members have won against large ones -- while its enforcement is proportional to market size and its precedent determines who pays for medicines. Suppression (0.55) is the countermeasure authorization plus the procedural cost of defending a case, the Appellate Body appointment blockade, and the appeal-into-the-void tactic; it is not higher because a major member has simply ignored adverse rulings and because members retain legislative escape routes such as ministerial declarations, compulsory licensing, and the MPIA. Theater (0.42) reflects the gap between the claim of binding adjudication and the absence of appellate review since 2019: panels still decide, but bindingness increasingly describes habit rather than an enforceable hierarchy. Accessibility collapse (0.45) and resistance (0.55) describe a structure that narrows alternatives without closing them. The temporal series runs on one shared grid [0, 6, 12, 18, 24, 30]: extractiveness rises as precedent accumulates and as bilateral leverage substitutes for multilateral adjudication; theater rises with the post-2019 appellate paralysis; the suppression requirement rises because self-help countermeasures carry more of the enforcement burden as the multilateral layer weakens.
 *
 * PERSPECTIVAL GAP:
 *   From the complainant seat of an IP-exporting member, the system is coordination: it makes negotiated commitments enforceable and replaces unilateral tariffs with reasoned adjudication. From the respondent seat of a net IP-importing member, the same machinery is extraction: the ruling is made by interpreters drawn from a trade-law community, the sanction is one it cannot match, and the legal cost of defense can exceed the value of the disputed goods. From the patient's seat neither description is visible -- the constraint appears only as the price of a medicine and as a licensing decision made somewhere else. The engine computes these seat classifications from power and exit; the authored claim does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   Pharmaceutical IP holders and large-market trade powers are declared beneficiaries: they collect the rents and the leverage, and both have mobile or arbitrage-grade exit (holders can license, relocate, or arbitrate; large markets can go bilateral). Developing member governments, generic manufacturers, and patent-dependent patients are declared victims: they bear the compliance cost, the market restriction, and the price. Their directionality sits near the target end -- patients are trapped, so d approaches 1.0; generic manufacturers and developing governments are constrained rather than mobile, so d is high -- while the beneficiaries sit near the subsidy end. The excluded NGO seat and the panelist seat carry no beneficiary or victim declaration, so no override is authored; the derivation reads only the declared structural data.
 *
 * MANDATROPHY ANALYSIS:
 *   The risk this classification guards against is reading the dispute system as a pure rope because its self-description is coordination, or as a pure snare because its enforcement is asymmetric. Tangled rope keeps both: the coordination is real (predictable interpretation, a forum where weak members have prevailed, near-universal participation) and the extraction is real (market-size-proportional enforcement, precedent that locks in exclusivity, no standing for the people who bear the price). The R5 question is whether the founding problem of interpretive uniformity is dead: the appellate function is dead, but the panel function and the MPIA keep a version of it alive, which is why the status is contested rather than dead and why the disappearance verdict is world_rearranges rather than world_unchanged. A piton reading is not supported at theater 0.42: panels still do substantive work, and members still litigate rather than ignore the forum.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_identity_and_location,
    'How does this meta-reading''s beneficiary and victim structure change if the same kernel is read through the strong exclusivity or public health flexibility readings instead?',
    'Compare the three reading stories'' declared beneficiary and victim sets and their extractiveness values; the dispute-settlement reading''s structural data should be invariant across the substantive readings while the direction of the rent flips.',
    'If the machinery''s extraction is invariant across substantive readings, the dispositive kernel contest is procedural -- who interprets -- rather than substantive; if it varies, the procedural reading is derivative of the content dispute.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_identity_and_location, conceptual, 'Meta-constraint framing: procedural authority over substantive readings of the same kernel.').

omega_variable(
    appellate_body_collapse_terminal_state,
    'Does the post-2019 Appellate Body paralysis degrade the interpretive authority into bilateral power arbitration, or do panels plus the Multi-Party Interim Appeal Arrangement sustain stable multilateral interpretation?',
    'Track the share of appealed disputes that end in limbo, MPIA participation, and the incidence of unilateral countermeasures or bilateral settlements relative to adopted panel reports over the next several years.',
    'If bilateral settlement dominates, the coordination function atrophies toward a piton or snare; if panels and the MPIA hold, the tangled rope reading is confirmed.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(appellate_body_collapse_terminal_state, empirical, 'Whether the Appellate Body collapse is terminal for multilateral interpretation.').

omega_variable(
    countermeasure_credibility_asymmetry,
    'Is the retaliation sanction credible only for large-market complainants, and if so, how much observed compliance is attributable to the ruling rather than to market size?',
    'Compare compliance rates and time-to-compliance for complainants above and below a market-size threshold, controlling for the commercial value of the dispute.',
    'If compliance tracks market size rather than the ruling, the enforcement component is extraction rather than coordination, pushing small members'' directionality toward the target end.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(countermeasure_credibility_asymmetry, empirical, 'Market-size dependence of the enforcement mechanism.').

omega_variable(
    panelist_interpretive_formation,
    'Do the professional formation and career incentives of panelists bias TRIPS interpretation toward exclusivity?',
    'Code panelist backgrounds and the citation patterns of TRIPS-relevant reports, and compare outcomes in disputes where the respondent is a net IP importer against those where the complainant is a large IP exporter.',
    'If bias is established, the extraction attributed to the dispute system increases and the neutral-interpreter framing weakens; if not, the coordination reading of panel authority strengthens.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(panelist_interpretive_formation, empirical, 'Epistemic-community bias in panel interpretation.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(trips_agreement_interpretive_kernel__dispute_settlement_interpretive_authority, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(trip_tr_t0, trips_agreement_interpretive_kernel__dispute_settlement_interpretive_authority, theater_ratio, 0, 0.18).
narrative_ontology:measurement(trip_tr_t6, trips_agreement_interpretive_kernel__dispute_settlement_interpretive_authority, theater_ratio, 6, 0.22).
narrative_ontology:measurement(trip_tr_t12, trips_agreement_interpretive_kernel__dispute_settlement_interpretive_authority, theater_ratio, 12, 0.27).
narrative_ontology:measurement(trip_tr_t18, trips_agreement_interpretive_kernel__dispute_settlement_interpretive_authority, theater_ratio, 18, 0.32).
narrative_ontology:measurement(trip_tr_t24, trips_agreement_interpretive_kernel__dispute_settlement_interpretive_authority, theater_ratio, 24, 0.37).
narrative_ontology:measurement(trip_tr_t30, trips_agreement_interpretive_kernel__dispute_settlement_interpretive_authority, theater_ratio, 30, 0.42).

% Extraction over time
narrative_ontology:measurement(trip_be_t0, trips_agreement_interpretive_kernel__dispute_settlement_interpretive_authority, base_extractiveness, 0, 0.44).
narrative_ontology:measurement(trip_be_t6, trips_agreement_interpretive_kernel__dispute_settlement_interpretive_authority, base_extractiveness, 6, 0.47).
narrative_ontology:measurement(trip_be_t12, trips_agreement_interpretive_kernel__dispute_settlement_interpretive_authority, base_extractiveness, 12, 0.5).
narrative_ontology:measurement(trip_be_t18, trips_agreement_interpretive_kernel__dispute_settlement_interpretive_authority, base_extractiveness, 18, 0.53).
narrative_ontology:measurement(trip_be_t24, trips_agreement_interpretive_kernel__dispute_settlement_interpretive_authority, base_extractiveness, 24, 0.56).
narrative_ontology:measurement(trip_be_t30, trips_agreement_interpretive_kernel__dispute_settlement_interpretive_authority, base_extractiveness, 30, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(trip_su_t0, trips_agreement_interpretive_kernel__dispute_settlement_interpretive_authority, suppression_requirement, 0, 0.4).
narrative_ontology:measurement(trip_su_t6, trips_agreement_interpretive_kernel__dispute_settlement_interpretive_authority, suppression_requirement, 6, 0.44).
narrative_ontology:measurement(trip_su_t12, trips_agreement_interpretive_kernel__dispute_settlement_interpretive_authority, suppression_requirement, 12, 0.47).
narrative_ontology:measurement(trip_su_t18, trips_agreement_interpretive_kernel__dispute_settlement_interpretive_authority, suppression_requirement, 18, 0.5).
narrative_ontology:measurement(trip_su_t24, trips_agreement_interpretive_kernel__dispute_settlement_interpretive_authority, suppression_requirement, 24, 0.53).
narrative_ontology:measurement(trip_su_t30, trips_agreement_interpretive_kernel__dispute_settlement_interpretive_authority, suppression_requirement, 30, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(trips_agreement_interpretive_kernel__dispute_settlement_interpretive_authority, enforcement_mechanism).
narrative_ontology:affects_constraint(trips_agreement_interpretive_kernel__dispute_settlement_interpretive_authority, trips_agreement_interpretive_kernel__strong_exclusivity_reading).
narrative_ontology:affects_constraint(trips_agreement_interpretive_kernel__dispute_settlement_interpretive_authority, trips_agreement_interpretive_kernel__public_health_flexibility_reading).

% DUAL FORMULATION NOTE:
% Constraint family over one kernel: the TRIPS text plus the apparatus that interprets it. This member models the meta-constraint (who decides, with what sanction); the sibling readings model the substantive content (exclusivity-mandating versus flexibility-embedding). The three are separate constraints because their extractiveness values differ and their beneficiary/victim sets invert: under the exclusivity reading pharmaceutical holders collect and patients pay; under the public health reading the direction reverses for the licensing margin. Linking them lets contamination analysis propagate a legitimacy shock from the procedural member to both substantive members.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
