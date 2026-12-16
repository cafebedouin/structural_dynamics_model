% ============================================================================
% CONSTRAINT STORY: jcpoa_treaty_bindingness__transactional_provisional_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-10
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_jcpoa_treaty_bindingness__transactional_provisional_reading, []).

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
 *   constraint_id: jcpoa_treaty_bindingness__transactional_provisional_reading
 *   human_readable: JCPOA as Provisional Transactional Framework Voidable on Unilateral Bad-Faith Determination
 *   domain: international_law/nuclear_nonproliferation/treaty_compliance
 *
 * SUMMARY:
 *   The JCPOA is a text-plus-resolution arrangement: Iran accepted verified
 *   limits on its nuclear program, the negotiating states accepted defined
 *   relief, and Resolution 2231 wrote the arrangement into the Security
 *   Council's structure with a provision letting a participant restore the
 *   prior UN measures. This story instantiates the transactional-provisional
 *   reading of the bindingness kernel: the arrangement is a provisional
 *   transaction rather than a binding multilateral instrument, obligations
 *   are contingent on reciprocal performance, and each sovereign determines
 *   non-performance for itself and acts on that determination. The reading
 *   makes withdrawal a normal operation of the instrument rather than a
 *   breach, and treats sanctions restoration as following from a national
 *   determination rather than a collective judgment. It is one of three
 *   readings of the kernel; its extractiveness is authored for the standing
 *   arrangement under contest, not for an idealized treaty that does not
 *   exist.
 *
 * KEY AGENTS:
 *   - unilateral_withdrawal_state_executive: agenda_setter (institutional/mobile) â determines non-performance and administers reimposed sanctions
 *   - domestic_coalitions_opposing_deal: beneficiary (organized/mobile) â collect the political payoff of the arrangement's provisional status
 *   - iranian_state: primary target (powerful/constrained) â bears restored sanctions and loses the relief side of the exchange
 *   - iranian_civilian_population: primary target (powerless/trapped) â bears inflation, medicine shortages, and the welfare costs of pressure
 *   - european_jcpoa_signatories: secondary actor (institutional/constrained) â squeezed between secondary sanctions and Iranian escalation
 *   - european_commercial_investors: secondary target (moderate/constrained) â lose commercial access regardless of their governments' positions
 *   - iaea_verification_secretariat: excluded (institutional/constrained) â produces findings the determination structure does not treat as decisive
 *   - un_security_council_venue: analytical observer (institutional/analytical) â the venue where snapback's validity is contested
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(jcpoa_treaty_bindingness__transactional_provisional_reading, 0.72).
domain_priors:suppression_score(jcpoa_treaty_bindingness__transactional_provisional_reading, 0.82).
domain_priors:theater_ratio(jcpoa_treaty_bindingness__transactional_provisional_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(jcpoa_treaty_bindingness__transactional_provisional_reading, extractiveness, 0.72).
narrative_ontology:constraint_metric(jcpoa_treaty_bindingness__transactional_provisional_reading, suppression_requirement, 0.82).
narrative_ontology:constraint_metric(jcpoa_treaty_bindingness__transactional_provisional_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(jcpoa_treaty_bindingness__transactional_provisional_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(jcpoa_treaty_bindingness__transactional_provisional_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(jcpoa_treaty_bindingness__transactional_provisional_reading, tangled_rope).
narrative_ontology:human_readable(jcpoa_treaty_bindingness__transactional_provisional_reading, "JCPOA as Provisional Transactional Framework Voidable on Unilateral Bad-Faith Determination").
narrative_ontology:topic_domain(jcpoa_treaty_bindingness__transactional_provisional_reading, "international_law/nuclear_nonproliferation/treaty_compliance").

domain_priors:requires_active_enforcement(jcpoa_treaty_bindingness__transactional_provisional_reading).
narrative_ontology:has_sunset_clause(jcpoa_treaty_bindingness__transactional_provisional_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(jcpoa_treaty_bindingness__transactional_provisional_reading, '099b7272-4bfe-4c6e-9fe7-f990511442c4').
narrative_ontology:cs_kernel_codification('099b7272-4bfe-4c6e-9fe7-f990511442c4', fixed_text).
narrative_ontology:cs_authority_grounding('099b7272-4bfe-4c6e-9fe7-f990511442c4', distributed).
narrative_ontology:cs_reading_relation('099b7272-4bfe-4c6e-9fe7-f990511442c4', jcpoa_treaty_bindingness__binding_multilateral_reading, forecloses).
narrative_ontology:cs_reading_relation('099b7272-4bfe-4c6e-9fe7-f990511442c4', jcpoa_treaty_bindingness__graduated_compliance_reading, influences).
narrative_ontology:cs_axiom('099b7272-4bfe-4c6e-9fe7-f990511442c4', foundational, unilateral_nonperformance_determination).
narrative_ontology:cs_axiom_status(unilateral_nonperformance_determination, holdable).
narrative_ontology:cs_axiom_grounding('099b7272-4bfe-4c6e-9fe7-f990511442c4', unilateral_nonperformance_determination, conventional).
narrative_ontology:cs_axiom('099b7272-4bfe-4c6e-9fe7-f990511442c4', secondary, provisional_commitment_expires_with_performance).
narrative_ontology:cs_axiom_status(provisional_commitment_expires_with_performance, holdable).
narrative_ontology:cs_axiom_grounding('099b7272-4bfe-4c6e-9fe7-f990511442c4', provisional_commitment_expires_with_performance, instrumental).
narrative_ontology:cs_reference_frame('099b7272-4bfe-4c6e-9fe7-f990511442c4', reciprocal_transaction_with_sovereign_determination).
narrative_ontology:cs_drift_state('099b7272-4bfe-4c6e-9fe7-f990511442c4', post_snapback_era, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('099b7272-4bfe-4c6e-9fe7-f990511442c4', '').
narrative_ontology:cs_kernel_id(jcpoa_treaty_bindingness__transactional_provisional_reading, jcpoa_treaty_bindingness).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(jcpoa_treaty_bindingness__transactional_provisional_reading, domestic_coalitions_opposing_deal).
narrative_ontology:constraint_victim(jcpoa_treaty_bindingness__transactional_provisional_reading, iranian_state).
narrative_ontology:constraint_victim(jcpoa_treaty_bindingness__transactional_provisional_reading, iranian_civilian_population).
narrative_ontology:constraint_victim(jcpoa_treaty_bindingness__transactional_provisional_reading, european_jcpoa_signatories).
narrative_ontology:constraint_victim(jcpoa_treaty_bindingness__transactional_provisional_reading, european_commercial_investors).
narrative_ontology:constraint_vindicates(jcpoa_treaty_bindingness__transactional_provisional_reading, unilateral_determination_doctrine).
narrative_ontology:constraint_vindicates(jcpoa_treaty_bindingness__transactional_provisional_reading, sovereign_treaty_exit).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Asserts the right to judge whether the other parties are performing and acts on that judgment: it withdrew from the arrangement, reinstated national sanctions, and later backed the restoration of UN measures. Its cost of exiting is low because it retains the dominant financial clearing role; its gains are strategic leverage and domestic political credit. It presents the determination as a response to bad faith, not as a breach.
narrative_ontology:constraint_stakeholder(jcpoa_treaty_bindingness__transactional_provisional_reading, unilateral_withdrawal_state_executive, agenda_setter,
    institutional, biographical, mobile, global).

% Political coalitions that organized against the 2015 arrangement and collected from its provisional status: they pressed for withdrawal, staffed the pressure policy, and gained when the arrangement's collapse vindicated their opposition. They administer nothing and bear none of the sanctions' costs; they receive the political payoff.
narrative_ontology:constraint_stakeholder(jcpoa_treaty_bindingness__transactional_provisional_reading, domestic_coalitions_opposing_deal, beneficiary,
    organized, biographical, mobile, national).

% Was the counterparty exchanging nuclear restraint for relief. It lost the relief side after 2018 while the IAEA continued to certify compliance for a period; it then expanded enrichment and restricted inspections, arguing it exercised the same reciprocal right the other side had exercised. It bears the restored sanctions, including oil and banking exclusion, and its exit is constrained because no alternative financial system of comparable size exists.
narrative_ontology:constraint_stakeholder(jcpoa_treaty_bindingness__transactional_provisional_reading, iranian_state, payer,
    powerful, generational, constrained, national).

% Bears the currency collapse, inflation, and medicine and food-import costs that the sanctions architecture produces. Has no seat at any negotiation; its welfare is the substance being traded. Exit is effectively unavailable: emigration is costly and the constraints apply to the economy as a whole rather than to particular actors.
narrative_ontology:constraint_stakeholder(jcpoa_treaty_bindingness__transactional_provisional_reading, iranian_civilian_population, payer,
    powerless, biographical, trapped, national).

% Committed publicly to preserving the arrangement and litigated the snapback dispute at the Security Council while continuing to talk with Iran. They bear credibility costs whichever way they move: staying invites Iranian non-performance, triggering snapback invites escalation and the collapse of the trade channels they built. Their exit is constrained by alliance relations and by the instrument they signed.
narrative_ontology:constraint_stakeholder(jcpoa_treaty_bindingness__transactional_provisional_reading, european_jcpoa_signatories, payer,
    institutional, generational, constrained, continental).
narrative_ontology:stakeholder_secondary_role(jcpoa_treaty_bindingness__transactional_provisional_reading, european_jcpoa_signatories, agenda_setter).

% Had projects, contracts, and export channels contingent on relief. They are targets of secondary sanctions regardless of their own governments' positions, so their exposure is set by a determination made in another state. They can retreat to other markets, which caps their losses but also guarantees that the relief side of the exchange never fully materialized for Iran.
narrative_ontology:constraint_stakeholder(jcpoa_treaty_bindingness__transactional_provisional_reading, european_commercial_investors, payer,
    moderate, biographical, constrained, global).

% Produces the compliance findings that the arrangement's text treats as the factual basis for any determination. Its findings were certified for years after the withdrawal, and it then reported the escalation. It sets no sanctions and collects from none; its technical voice is not the operative determination in this reading, which subordinates it to national judgment.
narrative_ontology:constraint_stakeholder(jcpoa_treaty_bindingness__transactional_provisional_reading, iaea_verification_secretariat, excluded,
    institutional, generational, constrained, global).

% Is the procedural venue where snapback is validated or contested under Resolution 2231. It records the notifications, hosts the presidency's procedural rulings, and provides the stage on which parties dispute whether a determination is a legal act or a political claim. It administers no sanctions and collects nothing; it is the seat from which the contest can be observed.
narrative_ontology:constraint_stakeholder(jcpoa_treaty_bindingness__transactional_provisional_reading, un_security_council_venue, observer,
    institutional, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(jcpoa_treaty_bindingness__transactional_provisional_reading, unilateral_withdrawal_state_executive).
narrative_ontology:fixing_cost_class(jcpoa_treaty_bindingness__transactional_provisional_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a verified nuclear-limits-for-relief exchange: it coordinated the negotiating states and Iran on one instrument that capped enrichment, redesigned the Arak reactor, gave the IAEA access, and defined what relief would follow, reducing the risk of an unannounced breakout and giving both sides a channel for reciprocal performance.
% TRANSFER_FUNCTION: Moves economic access (oil exports, banking, frozen reserves) to Iran conditional on verified limits, and moves capability restraint to the other parties; once the transactional reading is exercised, it moves sanctions pressure back onto Iran and its civilian economy while the determining state bears little reciprocal cost.
% ABSENT_VOICES: Iranian civilians, whose welfare is the substance traded but who hold no seat; European commercial actors, whose exposure is set by another state's secondary-sanctions decision; and the IAEA's compliance findings, which the transactional reading subordinates to national determination. Russia and China object to snapback's operation but could not make their objection stick.
% DISAPPEARANCE_RATIONALE: If the unilateral-determination structure vanished overnight, the withdrawing state would need multilateral consent to reimpose UN measures, the IAEA would regain the operative adjudication role, and European firms would face a different legal exposure; the sanctions architecture of the last decade would have to be renegotiated rather than unilaterally reinstated.
% FOUNDING_PROBLEM: Iran's advancing nuclear program with no verified limits and no channel to exchange restraint for relief; the arrangement was built to cap enrichment, extend breakout time, and let both sides test intentions without a formal treaty.
% FOUNDING_PROBLEM_CORROBORATION: IAEA safeguards reporting, a source outside the benefiting parties, attests the state of Iran's program across the interval, including the post-2018 expansion to 60 percent enrichment; Iran, the US, and the European signatories each attest that the underlying nuclear problem persists while blaming different parties for the framework's failure. No party attests that the original exchange is functioning.
narrative_ontology:disappearance_verdict(jcpoa_treaty_bindingness__transactional_provisional_reading, world_rearranges).
narrative_ontology:founding_problem_status(jcpoa_treaty_bindingness__transactional_provisional_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(jcpoa_treaty_bindingness__transactional_provisional_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(jcpoa_treaty_bindingness__transactional_provisional_reading, 'none', 1).
narrative_ontology:epsilon_provenance(jcpoa_treaty_bindingness__transactional_provisional_reading, 0.72, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(jcpoa_treaty_bindingness__transactional_provisional_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(jcpoa_treaty_bindingness__transactional_provisional_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(jcpoa_treaty_bindingness__transactional_provisional_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness starts low (0.30 at T=0): relief was partially delivered and the limits were verified. It rises to 0.72 by T=10 as national reimposition hardened into maximum pressure and then UN snapback. Suppression is the sharpest series (0.25 to 0.82): after 2018 the enforcement machinery, not the reciprocal bargain, is what holds the arrangement in place. Theater rises more slowly (0.18 to 0.45): the joint-commission and Security Council language increasingly describes determinations already made unilaterally, while the verification function remained real, which is why theater stays well below 1. All three metrics share one time grid: 0 = 2015 (conclusion), 3 = 2018 (withdrawal), 5 = 2020 (maximum pressure), 7 = 2022 (talks stalled, 60 percent enrichment), 10 = 2025 (war, snapback, measures expiring October 2025). The claimed type is authored independently of the metrics: a real coordination function operated, and asymmetric extraction operated through the same structure.
 *
 * PERSPECTIVAL GAP:
 *   Seat divergence follows structure rather than rhetoric. From the determining executive's seat, the instrument is a sovereign bargain with no enforceable obligation and exit is legitimate. From the Iranian state's seat, the same text is a reciprocal commitment and reimposition was the first breach. From Iranian civilians' seat it is a pressure regime that prices their welfare. From the European investor's seat it is an externally set commercial exclusion. From the IAEA's seat it is a technical function whose findings are discounted. The engine computes these from power and exit options; the story does not reconcile them.
 *
 * DIRECTIONALITY LOGIC:
 *   The determining executive sits nearest the beneficiary end: it wields the determination, sets the sanctions, and can leave at low cost (mobile exit). Domestic coalitions also sit near the beneficiary end, collecting political payoff without administering anything. The Iranian state is a target with constrained exit: it can escalate but cannot exit the dominant clearing system. Iranian civilians sit furthest toward the full-target end (powerless, trapped). European signatories are intermediate: they pay and have constrained exit, but they hold institutional voice and chose to remain. European investors are targets whose ability to retreat to other markets caps their exposure. The IAEA is excluded rather than targeted: it neither collects nor pays the transfer, but it is not the operative voice.
 *
 * MANDATROPHY ANALYSIS:
 *   The reading prevents two mislabelings. Against a pure-coordination label: after 2018 the operations were predominantly sanctions administration, and suppression (0.82) exceeds extractiveness (0.72) at the end of the interval. Against a pure-extraction label: a verified coordination function genuinely operated and delivered certified compliance and extended breakout time for years. The hybrid claim, with theater rising toward mid-range and the sunset structure acknowledged, records both. The kernel decomposition prevents a third error: assigning one extractiveness value to the instrument as a whole and averaging the binding and transactional readings, which would erase the structural difference between a consensus-required obligation and a self-judged one.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    reading_underdetermination,
    'Is the JCPOA''s bindingness settled by its text and the constitutional processes of its parties, or is the transactional reading only one defensible reading of the same instrument?',
    'Comparative legal analysis of the instrument''s language and Resolution 2231''s incorporation, plus the parties'' post-snapback practice, read against the sibling readings.',
    'If the binding-multilateral reading is better supported, the beneficiary structure inverts: multilateral institutions and Iran become structural beneficiaries while the determining state becomes a target of the constraint rather than its administrator.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(reading_underdetermination, conceptual, 'Whether this reading is the correct reading of the kernel or one live option among three.').

omega_variable(
    unilateral_determination_justiciability,
    'Is a party''s determination of bad faith reviewable by any tribunal, joint commission, or arbitration, or is it conclusively self-judged?',
    'Analysis of the JCPOA dispute-resolution clauses and Resolution 2231''s procedure, plus the record of the 2025 snapback dispute over whether a Security Council presidency ruling was required.',
    'If reviewable, extraction is constrained by an adjudicative check and the arrangement moves toward a graduated-compliance structure; if not reviewable, the reading is self-validating and the determining state''s effective extraction stays near the beneficiary end.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(unilateral_determination_justiciability, empirical, 'Whether the unilateral bad-faith determination is legally reviewable.').

omega_variable(
    material_breach_attribution,
    'Which parties were in material non-performance at each point in the interval, and in what order?',
    'IAEA compliance findings against the instrument''s specific clauses, cross-checked with the sanctions measures each party adopted, read on a common timeline.',
    'If the determining state was in prior non-performance (reimposition), the reading''s own reciprocal logic would have entitled Iran to exit first, reversing who is the legitimate determiner; if Iran was first in material breach, the reading''s exercise is vindicated.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(material_breach_attribution, empirical, 'Attribution and ordering of material breach across the interval.').

omega_variable(
    economic_harm_attribution,
    'How much of the Iranian economy''s measured harm is attributable to the sanctions architecture rather than to oil markets, the pandemic, or domestic policy?',
    'Econometric decomposition of Iranian inflation, oil exports, and medicine access across the interval, comparing snapback periods with pandemic and price-shock periods.',
    'A high attributable share raises effective extraction on the target seats and supports the pressure-regime description; a low share lowers it and supports the reciprocal-transaction description.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(economic_harm_attribution, empirical, 'Attribution of economic harm to the constraint.').

omega_variable(
    sovereignty_benefit_distribution,
    'Does the unilateral-determination structure benefit states generally as a sovereignty good, or specifically those states with the largest sanctions capacity?',
    'Compare practical exercise of the determination right: which states could actually restore measures and which only faced them, including Iran''s own invocation of reciprocal exit.',
    'If only high-capacity states can exercise it, ''state sovereignty'' is a framing for capacity asymmetry and the beneficiary set narrows to the powerful state; if weaker states are protected too, the sovereignty framing is less ideological.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(sovereignty_benefit_distribution, conceptual, 'Whether sovereignty is a general benefit or a cover for sanctions-capacity asymmetry.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(jcpoa_treaty_bindingness__transactional_provisional_reading, 0, 10).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(jcpoa_transactional_tr_t0, jcpoa_treaty_bindingness__transactional_provisional_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement_basis(jcpoa_transactional_tr_t0, observed).
narrative_ontology:measurement(jcpoa_transactional_tr_t3, jcpoa_treaty_bindingness__transactional_provisional_reading, theater_ratio, 3, 0.28).
narrative_ontology:measurement_basis(jcpoa_transactional_tr_t3, observed).
narrative_ontology:measurement(jcpoa_transactional_tr_t5, jcpoa_treaty_bindingness__transactional_provisional_reading, theater_ratio, 5, 0.34).
narrative_ontology:measurement_basis(jcpoa_transactional_tr_t5, observed).
narrative_ontology:measurement(jcpoa_transactional_tr_t7, jcpoa_treaty_bindingness__transactional_provisional_reading, theater_ratio, 7, 0.4).
narrative_ontology:measurement_basis(jcpoa_transactional_tr_t7, observed).
narrative_ontology:measurement(jcpoa_transactional_tr_t10, jcpoa_treaty_bindingness__transactional_provisional_reading, theater_ratio, 10, 0.45).
narrative_ontology:measurement_basis(jcpoa_transactional_tr_t10, observed).

% Extraction over time
narrative_ontology:measurement(jcpoa_transactional_be_t0, jcpoa_treaty_bindingness__transactional_provisional_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement_basis(jcpoa_transactional_be_t0, observed).
narrative_ontology:measurement(jcpoa_transactional_be_t3, jcpoa_treaty_bindingness__transactional_provisional_reading, base_extractiveness, 3, 0.48).
narrative_ontology:measurement_basis(jcpoa_transactional_be_t3, observed).
narrative_ontology:measurement(jcpoa_transactional_be_t5, jcpoa_treaty_bindingness__transactional_provisional_reading, base_extractiveness, 5, 0.62).
narrative_ontology:measurement_basis(jcpoa_transactional_be_t5, observed).
narrative_ontology:measurement(jcpoa_transactional_be_t7, jcpoa_treaty_bindingness__transactional_provisional_reading, base_extractiveness, 7, 0.66).
narrative_ontology:measurement_basis(jcpoa_transactional_be_t7, observed).
narrative_ontology:measurement(jcpoa_transactional_be_t10, jcpoa_treaty_bindingness__transactional_provisional_reading, base_extractiveness, 10, 0.72).
narrative_ontology:measurement_basis(jcpoa_transactional_be_t10, observed).

% Suppression requirement over time
narrative_ontology:measurement(jcpoa_transactional_su_t0, jcpoa_treaty_bindingness__transactional_provisional_reading, suppression_requirement, 0, 0.25).
narrative_ontology:measurement_basis(jcpoa_transactional_su_t0, observed).
narrative_ontology:measurement(jcpoa_transactional_su_t3, jcpoa_treaty_bindingness__transactional_provisional_reading, suppression_requirement, 3, 0.55).
narrative_ontology:measurement_basis(jcpoa_transactional_su_t3, observed).
narrative_ontology:measurement(jcpoa_transactional_su_t5, jcpoa_treaty_bindingness__transactional_provisional_reading, suppression_requirement, 5, 0.72).
narrative_ontology:measurement_basis(jcpoa_transactional_su_t5, observed).
narrative_ontology:measurement(jcpoa_transactional_su_t7, jcpoa_treaty_bindingness__transactional_provisional_reading, suppression_requirement, 7, 0.75).
narrative_ontology:measurement_basis(jcpoa_transactional_su_t7, observed).
narrative_ontology:measurement(jcpoa_transactional_su_t10, jcpoa_treaty_bindingness__transactional_provisional_reading, suppression_requirement, 10, 0.82).
narrative_ontology:measurement_basis(jcpoa_transactional_su_t10, observed).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(jcpoa_treaty_bindingness__transactional_provisional_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(jcpoa_treaty_bindingness__transactional_provisional_reading, jcpoa_treaty_bindingness__binding_multilateral_reading).
narrative_ontology:affects_constraint(jcpoa_treaty_bindingness__transactional_provisional_reading, jcpoa_treaty_bindingness__graduated_compliance_reading).

% DUAL FORMULATION NOTE:
% Constraint family decomposition of the JCPOA bindingness kernel: this transactional-provisional reading is one of three readings emitted from the same instrument. Each reading has its own extractiveness, its own beneficiary structure, and its own classification; they are linked as a family rather than collapsed into one story with a measurement parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
