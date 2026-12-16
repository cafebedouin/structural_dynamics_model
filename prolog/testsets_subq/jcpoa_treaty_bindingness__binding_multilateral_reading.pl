% ============================================================================
% CONSTRAINT STORY: jcpoa_treaty_bindingness__binding_multilateral_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_jcpoa_treaty_bindingness__binding_multilateral_reading, []).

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
    constraint_indexing:directionality_override/3,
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
 *   constraint_id: jcpoa_treaty_bindingness__binding_multilateral_reading
 *   human_readable: JCPOA Multilateral Bindingness (Binding-Treaty Reading)
 *   domain: international_law/nuclear_nonproliferation/treaty_compliance
 *
 * SUMMARY:
 *   This story is the binding_multilateral_reading of the contested kernel
 *   jcpoa_treaty_bindingness. The kernel is the question of what kind of
 *   instrument the JCPOA is; this reading treats it, together with UN
 *   Security Council Resolution 2231, as a binding multilateral instrument
 *   whose modification or dissolution requires consensus of the participants,
 *   so that unilateral withdrawal is a material breach rather than an
 *   exercise of a reserved option, sanctions reimposition requires Security
 *   Council consensus or at minimum continuing participant standing, and
 *   Iranian enrichment steps trigger the Joint Commission's
 *   dispute-resolution track before any snapback. The arrangement under
 *   contest is the standing JCPOA structure as it exists, not the structure
 *   this reading would prefer. Claimed type and metrics are authored
 *   independently: claimed_type states what I take the arrangement
 *   structurally to be, while the scores describe how it has actually
 *   operated across 2015-2025, including the post-2018 erosion. Sibling
 *   readings are linked through network.affects_constraints.
 *
 * KEY AGENTS:
 *   - united_states_executive: agenda setter holding a Security Council veto and sanctions power (institutional/arbitrage) - left the agreement and claimed snapback standing
 *   - remaining_jcpoa_participants: agenda setters administering the Joint Commission (institutional/constrained)
 *   - united_nations_security_council: consensus forum for Resolution 2231 (institutional/constrained)
 *   - iaea_verification_authority: declared beneficiary receiving access and legal authority (institutional/constrained)
 *   - p5_plus_one_governments: declared beneficiary of verified restraint (institutional/mobile)
 *   - iranian_state: party under monitoring, declared payer (organized/constrained)
 *   - iranian_civilian_population: declared payer bearing sanctions hardship (powerless/trapped)
 *   - european_firms: declared payer exposed to secondary penalties (moderate/constrained)
 *   - regional_adversary_states: excluded from the agreement (powerful/mobile)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(jcpoa_treaty_bindingness__binding_multilateral_reading, 0.6).
domain_priors:suppression_score(jcpoa_treaty_bindingness__binding_multilateral_reading, 0.7).
domain_priors:theater_ratio(jcpoa_treaty_bindingness__binding_multilateral_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(jcpoa_treaty_bindingness__binding_multilateral_reading, extractiveness, 0.6).
narrative_ontology:constraint_metric(jcpoa_treaty_bindingness__binding_multilateral_reading, suppression_requirement, 0.7).
narrative_ontology:constraint_metric(jcpoa_treaty_bindingness__binding_multilateral_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(jcpoa_treaty_bindingness__binding_multilateral_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(jcpoa_treaty_bindingness__binding_multilateral_reading, resistance, 0.65).

% --- Constraint claim ---
narrative_ontology:constraint_claim(jcpoa_treaty_bindingness__binding_multilateral_reading, tangled_rope).
narrative_ontology:human_readable(jcpoa_treaty_bindingness__binding_multilateral_reading, "JCPOA Multilateral Bindingness (Binding-Treaty Reading)").
narrative_ontology:topic_domain(jcpoa_treaty_bindingness__binding_multilateral_reading, "international_law/nuclear_nonproliferation/treaty_compliance").

domain_priors:requires_active_enforcement(jcpoa_treaty_bindingness__binding_multilateral_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(jcpoa_treaty_bindingness__binding_multilateral_reading, 'dedd8115-7d88-4520-aaf6-ca67899803a8').
narrative_ontology:cs_kernel_codification('dedd8115-7d88-4520-aaf6-ca67899803a8', fixed_text).
narrative_ontology:cs_authority_grounding('dedd8115-7d88-4520-aaf6-ca67899803a8', lineage).
narrative_ontology:cs_interpretation_layer_present('dedd8115-7d88-4520-aaf6-ca67899803a8').
narrative_ontology:cs_reading_relation('dedd8115-7d88-4520-aaf6-ca67899803a8', jcpoa_treaty_bindingness__transactional_provisional_reading, forecloses).
narrative_ontology:cs_reading_relation('dedd8115-7d88-4520-aaf6-ca67899803a8', jcpoa_treaty_bindingness__graduated_compliance_reading, influences).
narrative_ontology:cs_axiom('dedd8115-7d88-4520-aaf6-ca67899803a8', foundational, multilateral_consensus_governs_modification_and_termination).
narrative_ontology:cs_axiom_status(multilateral_consensus_governs_modification_and_termination, holdable).
narrative_ontology:cs_axiom_grounding('dedd8115-7d88-4520-aaf6-ca67899803a8', multilateral_consensus_governs_modification_and_termination, conventional).
narrative_ontology:cs_axiom('dedd8115-7d88-4520-aaf6-ca67899803a8', secondary, collective_security_authority_outranks_unilateral_determination).
narrative_ontology:cs_axiom_status(collective_security_authority_outranks_unilateral_determination, holdable).
narrative_ontology:cs_axiom_grounding('dedd8115-7d88-4520-aaf6-ca67899803a8', collective_security_authority_outranks_unilateral_determination, deontological).
narrative_ontology:cs_reference_frame('dedd8115-7d88-4520-aaf6-ca67899803a8', jcpoa_as_binding_multilateral_treaty).
narrative_ontology:cs_drift_state('dedd8115-7d88-4520-aaf6-ca67899803a8', post_withdrawal_and_snapback_claim, gap(authority_erosion, substantial, false)).
narrative_ontology:cs_created_at('dedd8115-7d88-4520-aaf6-ca67899803a8', '').
narrative_ontology:cs_kernel_id(jcpoa_treaty_bindingness__binding_multilateral_reading, jcpoa_treaty_bindingness).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(jcpoa_treaty_bindingness__binding_multilateral_reading, p5_plus_one_governments).
narrative_ontology:constraint_beneficiary(jcpoa_treaty_bindingness__binding_multilateral_reading, iaea_verification_authority).
narrative_ontology:constraint_victim(jcpoa_treaty_bindingness__binding_multilateral_reading, iranian_state).
narrative_ontology:constraint_victim(jcpoa_treaty_bindingness__binding_multilateral_reading, iranian_civilian_population).
narrative_ontology:constraint_victim(jcpoa_treaty_bindingness__binding_multilateral_reading, european_firms).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(jcpoa_treaty_bindingness__binding_multilateral_reading, iranian_state).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Sits in every forum with a permanent Security Council veto and the largest financial sanctions machinery. It signed the agreement, left it in 2018, and reimposed penalties while asserting it remained a participant able to trigger the snapback provision. It bears no inspection burden of its own and can block any consensus-based modification. From where it stands, the other participants' insistence on consensus is a limit on its freedom of action rather than a protection.
narrative_ontology:constraint_stakeholder(jcpoa_treaty_bindingness__binding_multilateral_reading, united_states_executive, agenda_setter,
    institutional, generational, arbitrage, global).

% Coordinate through the Joint Commission and chair the dispute-resolution process, keeping the agreement's machinery alive after the United States left. They delivered limited economic relief through special-purpose vehicles that few banks or firms dared use, and they registered Iranian steps away from the deal as they came. Their alternatives are narrow: leaving gives up the diplomatic channel and the legal position they hold, while staying produces diminishing returns against a sanctions architecture they cannot override.
narrative_ontology:constraint_stakeholder(jcpoa_treaty_bindingness__binding_multilateral_reading, remaining_jcpoa_participants, agenda_setter,
    institutional, generational, constrained, global).

% Is the forum that endorsed the agreement in Resolution 2231 and where any reimposition of sanctions must be either recognized or refused. Members had to decide whether a notification from a state that had left the agreement counts; most held it did not, but the machinery has no way to enforce that view against a permanent member. It is bound by its own procedures and by the veto, so its authority rests on a consensus its members can withhold.
narrative_ontology:constraint_stakeholder(jcpoa_treaty_bindingness__binding_multilateral_reading, united_nations_security_council, agenda_setter,
    institutional, generational, constrained, global).

% Receives access to declared and undeclared sites, a legal basis for short-notice inspections, and a continuous stream of verified data. It sets no policy and sanctions no one; its standing depends on the accuracy of its reports and on parties continuing to fund it and admit its inspectors. Its position improves with every compliance report and deteriorates when access is withdrawn or when its findings are contested politically.
narrative_ontology:constraint_stakeholder(jcpoa_treaty_bindingness__binding_multilateral_reading, iaea_verification_authority, beneficiary,
    institutional, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(jcpoa_treaty_bindingness__binding_multilateral_reading, iaea_verification_authority, agenda_setter).

% Gain verified restraint on Iran's program without opening their own fuel-cycle facilities to comparable inspection. The security benefit is a public good they cannot be excluded from, so it survives individually even if the agreement dissolves. They bear diplomatic and financial costs of maintaining the arrangement, not verification costs, and each government can walk away from the negotiations while keeping the security externality.
narrative_ontology:constraint_stakeholder(jcpoa_treaty_bindingness__binding_multilateral_reading, p5_plus_one_governments, beneficiary,
    institutional, generational, mobile, global).

% Accepted intrusive monitoring and enrichment caps in exchange for relief, then resumed enrichment beyond the limits after the United States left. It argues that the remaining participants are bound, that snapback requires continued participation and Security Council consensus, and that its own steps answer material breach rather than create the crisis. It sits at the Joint Commission table while its economy is largely outside its control.
narrative_ontology:constraint_stakeholder(jcpoa_treaty_bindingness__binding_multilateral_reading, iranian_state, payer,
    organized, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(jcpoa_treaty_bindingness__binding_multilateral_reading, iranian_state, beneficiary).

% Absorbs the sanctions consequences: currency collapse, inflation, restricted banking, and shortages of medicines and spare parts. It has no seat at any negotiating table and cannot exit its own economy. Its hardship is the pressure point the sanctions machinery targets, whether or not the negotiators say so.
narrative_ontology:constraint_stakeholder(jcpoa_treaty_bindingness__binding_multilateral_reading, iranian_civilian_population, payer,
    powerless, biographical, trapped, national).

% Are caught between two legal orders: United States secondary penalties for trading with Iran and European blocking regulations that forbid complying with those penalties. Most chose the American market. Their departure from Iran was easy to take and hard to avoid, and their losses accrue to the sanctions architecture rather than to any Iranian party.
narrative_ontology:constraint_stakeholder(jcpoa_treaty_bindingness__binding_multilateral_reading, european_firms, payer,
    moderate, biographical, constrained, global).

% Are outside the agreement and were never in its negotiating room. They argue that the deal legitimizes enrichment, ignores missiles and regional activity, and that its expiries make it worse than no deal. They have their own security capacities and no obligation to the arrangement's consensus rule, so their objections can only be heard through other channels.
narrative_ontology:constraint_stakeholder(jcpoa_treaty_bindingness__binding_multilateral_reading, regional_adversary_states, excluded,
    powerful, generational, mobile, regional).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(jcpoa_treaty_bindingness__binding_multilateral_reading, diffuse).
narrative_ontology:fixing_cost_class(jcpoa_treaty_bindingness__binding_multilateral_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a single verified account of Iran's nuclear material and a standing multilateral channel for resolving compliance disputes, so that restraint can be monitored and relief delivered without each party acting on its own threat assessment.
% TRANSFER_FUNCTION: Moves verification access and enrichment restraint from Iran to the IAEA and the P5+1, and moves economic relief (oil exports, frozen assets, banking access) from the P5+1 to Iran. When sanctions are reimposed the flow reverses: cost lands on Iranian households and on European firms exposed to secondary penalties, while the security benefit stays with the P5+1.
% ABSENT_VOICES: Regional adversaries (Israel and the Gulf states) sit outside the agreement and would argue it legitimizes enrichment while ignoring missiles and regional conduct; the Iranian public is represented only through its government; IAEA findings reach decisions through political filters. None of these seats is in the negotiating room.
% DISAPPEARANCE_RATIONALE: Without the agreement, IAEA access reverts to ordinary safeguards and short-notice inspections lose their legal basis; the sanctions architecture fragments into unilateral national measures; and Security Council authority over reimposition reverts to veto politics. Each party's compliance decision would be driven by unilateral intelligence assessment rather than a shared verified record.
% FOUNDING_PROBLEM: Iran's expanding enrichment capacity through the 2000s and 2010s, the risk of a weapons breakout, and a sanctions regime that imposed heavy costs without producing either a verified ceiling or a diplomatic channel.
% FOUNDING_PROBLEM_CORROBORATION: IAEA director-general reports, which sit outside the beneficiary set, corroborate both that the agreement's monitoring was the most intrusive applied to Iran and that enrichment capacity expanded after the United States left. European participants attest that the dispute channel remains the only multilateral one; the United States executive attests that the expiries left the underlying problem live. No party outside the beneficiary set attests that the problem is fully resolved.
narrative_ontology:disappearance_verdict(jcpoa_treaty_bindingness__binding_multilateral_reading, world_rearranges).
narrative_ontology:founding_problem_status(jcpoa_treaty_bindingness__binding_multilateral_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(jcpoa_treaty_bindingness__binding_multilateral_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(jcpoa_treaty_bindingness__binding_multilateral_reading, 'none', 1).
narrative_ontology:epsilon_provenance(jcpoa_treaty_bindingness__binding_multilateral_reading, 0.6, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(jcpoa_treaty_bindingness__binding_multilateral_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(jcpoa_treaty_bindingness__binding_multilateral_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(jcpoa_treaty_bindingness__binding_multilateral_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.60: the arrangement imposes intrusive monitoring and enrichment caps on Iran and exposes European firms to secondary penalties while delivering only partial relief. Suppression is 0.70 because the sanctions machinery, not participant preference, keeps the arrangement standing; suppression is a raw structural property and is not scaled by scope. Theater is 0.45: after 2018 the Joint Commission kept meeting, European special-purpose vehicles traded almost nothing, and IAEA reporting continued while the substantive bargains lapsed, so a substantial share of activity is maintenance performance. Alternatives are only partly collapsed (0.50) because renegotiation, regional security framing, and unilateral pressure all remain live; resistance is 0.65 because both Iran (by exceeding limits) and the United States (by leaving) actively resist the arrangement. All three tracked metrics share one time grid at t = 0, 2, 4, 6, 8, 10: extractiveness rises as relief stalls and penalties return, theater rises as the machinery becomes performative, and suppression requirement peaks around maximum pressure and then declines slightly as enforcement capacity fragments. The gain_flow is authored as diffuse: non-proliferation is a non-excludable security good and no single seat captures the arrangement's product, even though the costs are concentrated.
 *
 * PERSPECTIVAL GAP:
 *   From the P5+1 and IAEA seats the arrangement reads as working coordination: a verified ceiling, a dispute channel, and a public good. From Iran's seat the same structure reads as a one-sided monitoring regime whose promised relief never arrived and whose protection against snapback was overridden by the state that left. From European firms' seat it reads as a legal trap in which compliance with one jurisdiction forfeits another's market. From the United States executive's seat it reads as a non-binding commitment whose expiries made continued participation irrational. The engine computes these per-seat differences from power, exit options, and the beneficiary/victim declarations; this story does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   p5_plus_one_governments and iaea_verification_authority are declared beneficiaries: the P5+1 receive the security externality of verified restraint without comparable monitoring of their own facilities, and the IAEA receives access and legal authority. They sit near the beneficiary end (low d), with the P5+1's mobile exit damping their effective extraction further. iranian_state, iranian_civilian_population, and european_firms are declared victims: Iran bears monitoring and penalties, Iranian households absorb the economic cost, and European firms are caught between two legal orders. They sit near the target end (high d), with the trapped civilian population nearest the full-target end, European firms constrained but mobile in principle, and Iran's seat overridden to d = 0.6 because it is simultaneously a party that received relief and a participant at the Joint Commission - declaring it a pure target would overstate one side of a genuinely dual position. The United States executive is in neither array; it holds an agenda-setting seat with arbitrage-grade exit, which the derivation should read as neither beneficiary nor target but as a defecting enforcer.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding mandate is non-proliferation and crisis de-escalation. Parts of it are still live: IAEA monitoring, the dispute channel, and the shared verified record continue to function and are not purely ceremonial. But the expiries (2025 and 2030) mean the arrangement was designed to hand off to a successor bargain that was never concluded, and the post-2018 record shows the enforcement clauses being turned by one party against the consensus reading that gives them meaning. The classification therefore does not reduce to pure extraction: calling it a snare would erase a verification function that still operates. Nor is it pure coordination: the asymmetric monitoring burden and the sanctions exposure of third-party firms are real transfers. Tangled Rope holds both facts at once, and the mandate's partial atrophy is recorded as drift rather than as a type change.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_identity,
    'Which reading of the JCPOA''s bindingness is operative: a binding multilateral treaty, a graduated reciprocal commitment, or a provisional transaction?',
    'Compare how each participant treats the dispute-resolution clauses and the snapback provision in practice: whether modification requires consensus, whether compliance is assessed proportionally, and whether unilateral voiding is accepted.',
    'If the transactional reading prevails, the arrangement''s bindingness dissolves and multilateral institutions lose authority; if the binding reading prevails, snapback requires continuing participant standing and Security Council consensus.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_identity, conceptual, 'Kernel-level under-determination: this story is one reading of jcpoa_treaty_bindingness, with two sibling readings.').

omega_variable(
    snapback_standing,
    'Does a state that has ceased performing under the JCPOA retain standing to invoke the Resolution 2231 snapback provision?',
    'Legal analysis of Resolution 2231''s language together with the practice of the Security Council''s president and members when the United States purported to notify in 2020.',
    'If standing survives withdrawal, any participant can trigger reimposition unilaterally and the consensus requirement is nominal; if standing requires continued performance, the multilateral structure holds.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(snapback_standing, conceptual, 'Whether snapback standing survives withdrawal from the agreement.').

omega_variable(
    sunset_provisions,
    'Do the time-limited provisions (2025 and 2030 expiries) make the arrangement a transitional support rather than a durable treaty?',
    'Examine whether the parties treat the expiries as negotiated endpoints requiring consensus extension or as automatic termination of the commitments.',
    'If transitional, the durable-coordination component is lower and the extraction component rises after 2030 regardless of which bindingness reading prevails.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(sunset_provisions, conceptual, 'Whether sunset clauses make the arrangement transitional by design.').

omega_variable(
    sanctions_relief_delivery,
    'Was the promised economic relief ever delivered, given that European banks and firms did not re-enter the Iranian market even before 2018?',
    'Trade and investment data for the 2016-2018 window, and the extent of residual United States secondary-sanctions exposure after the JCPOA.',
    'If relief was largely undelivered, Iranian compliance was a one-sided transfer and the arrangement''s extractiveness is higher than the treaty framing suggests.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(sanctions_relief_delivery, empirical, 'Whether sanctions relief was actually delivered to Iran.').

omega_variable(
    gain_capture,
    'Do the security gains accrue diffusely to the non-proliferation regime or concentrate in the P5+1 governments?',
    'Assess whether the security benefit is excludable: can any state be denied the benefit the agreement produces?',
    'If excludable, gain_flow names a single seat and the diffuse claim is wrong; if non-excludable, diffuse is confirmed and no capture verdict applies.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(gain_capture, conceptual, 'Diffuse versus concentrated receipt of the agreement''s product.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(jcpoa_treaty_bindingness__binding_multilateral_reading, 0, 10).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(jcpo_tr_t0, jcpoa_treaty_bindingness__binding_multilateral_reading, theater_ratio, 0, 0.15).
narrative_ontology:measurement(jcpo_tr_t2, jcpoa_treaty_bindingness__binding_multilateral_reading, theater_ratio, 2, 0.2).
narrative_ontology:measurement(jcpo_tr_t4, jcpoa_treaty_bindingness__binding_multilateral_reading, theater_ratio, 4, 0.3).
narrative_ontology:measurement(jcpo_tr_t6, jcpoa_treaty_bindingness__binding_multilateral_reading, theater_ratio, 6, 0.38).
narrative_ontology:measurement(jcpo_tr_t8, jcpoa_treaty_bindingness__binding_multilateral_reading, theater_ratio, 8, 0.42).
narrative_ontology:measurement(jcpo_tr_t10, jcpoa_treaty_bindingness__binding_multilateral_reading, theater_ratio, 10, 0.45).

% Extraction over time
narrative_ontology:measurement(jcpo_be_t0, jcpoa_treaty_bindingness__binding_multilateral_reading, base_extractiveness, 0, 0.44).
narrative_ontology:measurement(jcpo_be_t2, jcpoa_treaty_bindingness__binding_multilateral_reading, base_extractiveness, 2, 0.48).
narrative_ontology:measurement(jcpo_be_t4, jcpoa_treaty_bindingness__binding_multilateral_reading, base_extractiveness, 4, 0.55).
narrative_ontology:measurement(jcpo_be_t6, jcpoa_treaty_bindingness__binding_multilateral_reading, base_extractiveness, 6, 0.58).
narrative_ontology:measurement(jcpo_be_t8, jcpoa_treaty_bindingness__binding_multilateral_reading, base_extractiveness, 8, 0.59).
narrative_ontology:measurement(jcpo_be_t10, jcpoa_treaty_bindingness__binding_multilateral_reading, base_extractiveness, 10, 0.6).

% Suppression requirement over time
narrative_ontology:measurement(jcpo_su_t0, jcpoa_treaty_bindingness__binding_multilateral_reading, suppression_requirement, 0, 0.55).
narrative_ontology:measurement(jcpo_su_t2, jcpoa_treaty_bindingness__binding_multilateral_reading, suppression_requirement, 2, 0.6).
narrative_ontology:measurement(jcpo_su_t4, jcpoa_treaty_bindingness__binding_multilateral_reading, suppression_requirement, 4, 0.72).
narrative_ontology:measurement(jcpo_su_t6, jcpoa_treaty_bindingness__binding_multilateral_reading, suppression_requirement, 6, 0.75).
narrative_ontology:measurement(jcpo_su_t8, jcpoa_treaty_bindingness__binding_multilateral_reading, suppression_requirement, 8, 0.72).
narrative_ontology:measurement(jcpo_su_t10, jcpoa_treaty_bindingness__binding_multilateral_reading, suppression_requirement, 10, 0.7).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(jcpoa_treaty_bindingness__binding_multilateral_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(jcpoa_treaty_bindingness__binding_multilateral_reading, jcpoa_treaty_bindingness__transactional_provisional_reading).
narrative_ontology:affects_constraint(jcpoa_treaty_bindingness__binding_multilateral_reading, jcpoa_treaty_bindingness__graduated_compliance_reading).

% DUAL FORMULATION NOTE:
% The kernel jcpoa_treaty_bindingness decomposes into three readings that share a factual record and differ on the legal characterization of the same instrument: binding_multilateral_reading (this story; modification and dissolution require consensus), graduated_compliance_reading (enforcement scales with proportional compliance assessment), and transactional_provisional_reading (each party may void on its own determination of bad faith). Their epsilon values differ because the readings attribute the arrangement's costs differently: the binding reading treats unilateral withdrawal as the source of post-2018 extraction, the transactional reading treats Iranian non-compliance as the source, and the graduated reading spreads the assessment. Each reading is a separate constraint with its own epsilon, linked here rather than averaged into one story.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(jcpoa_treaty_bindingness__binding_multilateral_reading, organized, 0.6).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
