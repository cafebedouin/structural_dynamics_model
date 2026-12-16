% ============================================================================
% CONSTRAINT STORY: statutory_debt_ceiling__extraction_snare_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_statutory_debt_ceiling__extraction_snare_reading, []).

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
    narrative_ontology:cs_created_at/2,
    narrative_ontology:epsilon_provenance/5,
    narrative_ontology:human_readable/2,
    narrative_ontology:topic_domain/2.

/* ==========================================================================
   1. NARRATIVE CONTEXT
   ========================================================================== */

/**
 * CONSTRAINT IDENTIFICATION
 *   constraint_id: statutory_debt_ceiling__extraction_snare_reading
 *   human_readable: Statutory Debt Ceiling as Hostage Mechanism (Extraction Reading)
 *   domain: constitutional_law/political_economy/fiscal_governance
 *
 * SUMMARY:
 *   The statutory debt ceiling is a legislated maximum on outstanding federal
 *   debt. Because appropriations are enacted before the limit binds, Treasury
 *   can keep paying obligations already owed only by continuing to borrow,
 *   and Congress must vote to raise the limit. This story is the
 *   extraction-snare reading of that arrangement: the ceiling's operative
 *   function is a recurring hostage point at which a legislative bloc, unable
 *   to enact its preferences through the ordinary budget process, extracts
 *   concessions under the credible threat of a lapse. The coordination story
 *   is thin by this reading's lights, because the ceiling restrains payment
 *   rather than spending, and the costs of the standoff fall on parties who
 *   are not at the table. The metrics describe the standing arrangement as
 *   this reading sees it, not the alternative the reading's advocates would
 *   put in place. The claim and the metrics are authored independently; the
 *   engine computes per-seat classifications from the structural data.
 *
 * KEY AGENTS:
 *   - hostage_taking_faction: Primary beneficiary and agenda setter (organized/constrained) â withholds the limit vote and collects concessions
 *   - opposition_party_leadership: Beneficiary (powerful/constrained) â converts the standoff into leverage and campaign material
 *   - treasury_department: Administrator (institutional/constrained) â runs extraordinary measures under statutory compulsion
 *   - federal_transfer_recipients: Primary target (powerless/trapped) â payment continuity held hostage
 *   - federal_employees_and_contractors: Target (moderate/constrained) â furlough and back-pay risk
 *   - treasury_securities_holders: Target (powerful/constrained) â repricing and technical-lapse risk
 *   - future_taxpayers: Target (powerless/trapped) â higher debt service
 *   - credit_rating_agencies: Analytical observer (institutional/analytical) â ratings and outlooks
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(statutory_debt_ceiling__extraction_snare_reading, 0.82).
domain_priors:suppression_score(statutory_debt_ceiling__extraction_snare_reading, 0.8).
domain_priors:theater_ratio(statutory_debt_ceiling__extraction_snare_reading, 0.5).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(statutory_debt_ceiling__extraction_snare_reading, extractiveness, 0.82).
narrative_ontology:constraint_metric(statutory_debt_ceiling__extraction_snare_reading, suppression_requirement, 0.8).
narrative_ontology:constraint_metric(statutory_debt_ceiling__extraction_snare_reading, theater_ratio, 0.5).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(statutory_debt_ceiling__extraction_snare_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(statutory_debt_ceiling__extraction_snare_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(statutory_debt_ceiling__extraction_snare_reading, snare).
narrative_ontology:human_readable(statutory_debt_ceiling__extraction_snare_reading, "Statutory Debt Ceiling as Hostage Mechanism (Extraction Reading)").
narrative_ontology:topic_domain(statutory_debt_ceiling__extraction_snare_reading, "constitutional_law/political_economy/fiscal_governance").

domain_priors:requires_active_enforcement(statutory_debt_ceiling__extraction_snare_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(statutory_debt_ceiling__extraction_snare_reading, '023014f2-9f88-4240-aed3-baca7a403f67').
narrative_ontology:cs_kernel_codification('023014f2-9f88-4240-aed3-baca7a403f67', formalized).
narrative_ontology:cs_authority_grounding('023014f2-9f88-4240-aed3-baca7a403f67', extraction).
narrative_ontology:cs_interpretation_layer_present('023014f2-9f88-4240-aed3-baca7a403f67').
narrative_ontology:cs_reading_relation('023014f2-9f88-4240-aed3-baca7a403f67', statutory_debt_ceiling__coordination_scaffold_reading, influences).
narrative_ontology:cs_reading_relation('023014f2-9f88-4240-aed3-baca7a403f67', statutory_debt_ceiling__constitutional_nullity_reading, coexists_with).
narrative_ontology:cs_axiom('023014f2-9f88-4240-aed3-baca7a403f67', foundational, ceiling_cannot_control_spending_only_payment).
narrative_ontology:cs_axiom_status(ceiling_cannot_control_spending_only_payment, holdable).
narrative_ontology:cs_axiom_grounding('023014f2-9f88-4240-aed3-baca7a403f67', ceiling_cannot_control_spending_only_payment, empirically_contingent).
narrative_ontology:cs_axiom('023014f2-9f88-4240-aed3-baca7a403f67', foundational, default_threat_transfers_agenda_power_to_minority).
narrative_ontology:cs_axiom_status(default_threat_transfers_agenda_power_to_minority, holdable).
narrative_ontology:cs_axiom_grounding('023014f2-9f88-4240-aed3-baca7a403f67', default_threat_transfers_agenda_power_to_minority, empirically_contingent).
narrative_ontology:cs_axiom('023014f2-9f88-4240-aed3-baca7a403f67', secondary, hostage_bargaining_over_sovereign_credit_is_illegitimate).
narrative_ontology:cs_axiom_status(hostage_bargaining_over_sovereign_credit_is_illegitimate, holdable).
narrative_ontology:cs_axiom_grounding('023014f2-9f88-4240-aed3-baca7a403f67', hostage_bargaining_over_sovereign_credit_is_illegitimate, deontological).
narrative_ontology:cs_created_at('023014f2-9f88-4240-aed3-baca7a403f67', '').
narrative_ontology:cs_kernel_id(statutory_debt_ceiling__extraction_snare_reading, statutory_debt_ceiling).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(statutory_debt_ceiling__extraction_snare_reading, hostage_taking_faction).
narrative_ontology:constraint_beneficiary(statutory_debt_ceiling__extraction_snare_reading, opposition_party_leadership).
narrative_ontology:constraint_victim(statutory_debt_ceiling__extraction_snare_reading, federal_transfer_recipients).
narrative_ontology:constraint_victim(statutory_debt_ceiling__extraction_snare_reading, federal_employees_and_contractors).
narrative_ontology:constraint_victim(statutory_debt_ceiling__extraction_snare_reading, treasury_securities_holders).
narrative_ontology:constraint_victim(statutory_debt_ceiling__extraction_snare_reading, future_taxpayers).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% A bloc of legislators whose votes are needed to raise the statutory limit. It conditions its vote on spending cuts, program changes, or procedural concessions, and it signals through leadership and the chamber floor that a lapse is acceptable if its demands are not met. Its members face no direct payment interruption themselves, and its leverage lasts only as long as the limit binds.
narrative_ontology:constraint_stakeholder(statutory_debt_ceiling__extraction_snare_reading, hostage_taking_faction, beneficiary,
    organized, immediate, constrained, national).
narrative_ontology:stakeholder_secondary_role(statutory_debt_ceiling__extraction_snare_reading, hostage_taking_faction, agenda_setter).

% Sets the negotiating posture for the party aligned with the bloc withholding the limit vote. It converts the standoff into bargaining leverage, media attention, and campaign material, while managing the risk that a lapse is blamed on its side. It can end the standoff at any time by supplying votes for a clean increase, at the cost of the leverage.
narrative_ontology:constraint_stakeholder(statutory_debt_ceiling__extraction_snare_reading, opposition_party_leadership, beneficiary,
    powerful, biographical, constrained, national).

% Administers the statutory limit. It runs extraordinary measures to keep borrowing under the cap, publishes the projected exhaustion date, and prepares payment prioritization plans it has no clear authority to implement. It neither sets the limit nor profits from it, and it is legally bound to comply with it.
narrative_ontology:constraint_stakeholder(statutory_debt_ceiling__extraction_snare_reading, treasury_department, agenda_setter,
    institutional, generational, constrained, national).

% Rely on Social Security, Medicare, veterans' benefits, SNAP, or other federal payments. Their benefits are among the obligations at risk if the limit binds, and they have no vote in the limit increase, no legal claim heard in the standoff, and no alternative source of the payment. The threat alone does not stop their payments, but it puts their continuity in the hands of a negotiation they are not part of.
narrative_ontology:constraint_stakeholder(statutory_debt_ceiling__extraction_snare_reading, federal_transfer_recipients, payer,
    powerless, immediate, trapped, national).

% Work for agencies whose operations depend on appropriated funds. They face furlough, delayed pay, and back-pay uncertainty during a standoff, and contractors face delayed invoices and canceled work. They have some voice through unions and professional associations but are barred from striking and cannot compel a vote.
narrative_ontology:constraint_stakeholder(statutory_debt_ceiling__extraction_snare_reading, federal_employees_and_contractors, payer,
    moderate, immediate, constrained, national).

% Hold Treasury debt: pension funds, money market funds, insurers, foreign official holders, and individuals. A standoff raises the risk of a missed payment on some obligations, and even a technical lapse would reprice the securities they hold. They can sell individual securities, but they cannot exit the asset class that a lapse would reprice, and they do not negotiate the limit.
narrative_ontology:constraint_stakeholder(statutory_debt_ceiling__extraction_snare_reading, treasury_securities_holders, payer,
    powerful, biographical, constrained, global).

% Will service the debt issued after the standoff and will pay the higher interest costs that follow a risk premium or a downgrade. They have no seat at the negotiation and no way to refuse the obligation, and their horizon extends well beyond the political cycle that drives the standoff.
narrative_ontology:constraint_stakeholder(statutory_debt_ceiling__extraction_snare_reading, future_taxpayers, payer,
    powerless, generational, trapped, national).

% Assess the probability that the Treasury will miss a payment and publish ratings and outlooks that move borrowing costs. They take no side in the negotiation, but their assessments are inputs to the repricing that falls on securities holders and future taxpayers, and their horizon is longer than the election cycle.
narrative_ontology:constraint_stakeholder(statutory_debt_ceiling__extraction_snare_reading, credit_rating_agencies, observer,
    institutional, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(statutory_debt_ceiling__extraction_snare_reading, hostage_taking_faction).
narrative_ontology:fixing_cost_class(statutory_debt_ceiling__extraction_snare_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Consolidates federal borrowing authority under a single statutory limit, gives Congress a periodic checkpoint on Treasury issuance, and schedules a recurring occasion for fiscal negotiation between the branches.
% TRANSFER_FUNCTION: Moves policy concessions, agenda control, and political capital to the bloc that withholds the limit vote, and moves the costs of the default threat (repricing, delayed payments, higher debt service) onto Treasury holders, transfer recipients, federal employees, and future taxpayers, none of whom are party to the bargain.
% ABSENT_VOICES: The seats that would object are the ones bearing the threat: transfer recipients, federal employees and contractors, bondholders, and future taxpayers. They are absent because the limit vote is a closed procedural step in which only legislators vote, because bondholders speak only through prices, and because federal employees are barred from striking. Future taxpayers have no representative at all.
% DISAPPEARANCE_RATIONALE: If the limit vanished overnight, the hostage mechanism would vanish with it: the bloc would lose its scheduled leverage point, Treasury would issue debt under the appropriations already enacted, and the recurring brinksmanship and its repricing effects would end. Appropriations, the deficit, and the debt would remain; what would reorganize is the bargaining structure and the seats that live on it.
% FOUNDING_PROBLEM: Created in the World War I-era borrowing acts and consolidated in 1939-1941 to give Congress one legislative handle on federal borrowing instead of dozens of piecemeal bond authorizations, and to retain a legislative check on executive debt issuance.
% FOUNDING_PROBLEM_CORROBORATION: The hostage-taking faction and its allies attest that the check is live and that the limit enforces fiscal discipline. From outside the beneficiary set, Treasury officials, budget-process scholars, and Government Accountability Office analyses attest that the limit does not restrain spending, because appropriations are enacted before the limit binds and the real controls are the budget resolution and the appropriations process. Market repricing around standoffs corroborates the cost claim. The parties dispute whether the founding problem is dead or merely dormant.
narrative_ontology:disappearance_verdict(statutory_debt_ceiling__extraction_snare_reading, world_rearranges).
narrative_ontology:founding_problem_status(statutory_debt_ceiling__extraction_snare_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(statutory_debt_ceiling__extraction_snare_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(statutory_debt_ceiling__extraction_snare_reading, 'none', 1).
narrative_ontology:epsilon_provenance(statutory_debt_ceiling__extraction_snare_reading, 0.82, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(statutory_debt_ceiling__extraction_snare_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(statutory_debt_ceiling__extraction_snare_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(statutory_debt_ceiling__extraction_snare_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is high (0.82 at the end of the interval) because the standoff converts a routine financing vote into a bargaining chip that has repeatedly produced policy concessions, and because the costs of the threat are imposed on non-consenting third parties. Suppression is 0.80: the mechanism is coercive by construction, since the alternative to the vote is a lapse on sovereign obligations, and the procedural path is a single vote the bloc can withhold. Theater is 0.50: the ceiling vote is largely performative as budget control (the spending decisions were made earlier), yet the standoff is not theater, because the lapse threat is real and the concessions are real; the two components pull in opposite directions. Accessibility collapse is 0.55: technical alternatives (prioritization, premium coinage, invoking the Fourteenth Amendment, statutory repeal) exist, but each is politically or legally contested, so the alternative set is partly, not fully, collapsed. Resistance is 0.60: Treasury, market participants, some legislators, and legal commentators actively resist the mechanism, and the bloc itself must be actively recruited to hold the line. The measurement grid is shared across all three tracked metrics so every metric is authored at every examined time point; the drift shows extraction and suppression accumulating as the standoff became a routine instrument after the 2010-2011 cycle, with theater rising more slowly.
 *
 * PERSPECTIVAL GAP:
 *   Seats should compute differently. From the hostage-taking faction's seat the ceiling is a legitimate constitutional check and a rare source of leverage; from the transfer recipient's seat the same structure is an unaccountable threat to payments they have no power to protect. Treasury experiences it as an unadministrable statute that forces accounting improvisation, and the bondholder experiences it as a systemic risk that reprices assets regardless of the holder's own conduct. The engine computes each seat from power, exit options, and the beneficiary/victim declarations rather than from the reading's claim, so divergence across seats is expected and is the measurement.
 *
 * DIRECTIONALITY LOGIC:
 *   Two seats are declared beneficiaries. The hostage-taking faction collects policy concessions and agenda power while bearing little of the lapse risk, so its d sits near the beneficiary end; the opposition party leadership converts the standoff into negotiating leverage and campaign material and is a beneficiary for the same structural reason. Four seats are declared victims: federal transfer recipients, federal employees and contractors, Treasury securities holders, and future taxpayers. None negotiates the terms of the standoff, and their exit options are trapped or constrained (a bondholder can sell an individual security but cannot exit the asset class a lapse would reprice; a beneficiary cannot exit a statutory payment), so their d sits near the target end. Treasury is neither beneficiary nor victim: it administers the limit under statutory compulsion, which is why it is seated as agenda_setter rather than as a collector. The credit rating agencies observe and publish, and are seated as analysts.
 *
 * MANDATROPHY ANALYSIS:
 *   The ceiling's founding mandate was legislative control of federal borrowing. Because appropriations precede the limit, the ceiling cannot restrain spending; the actual controls live in the annual appropriations process and the budget resolution. What persists is the bargaining institution, and its exercise is valuable chiefly to the seats that wield it. Classifying the arrangement as coordination (rope) would mistake the procedural form for the function; classifying it as a fixed natural fact (mountain) would miss that the confrontation is a choice made by identifiable actors. The extraction reading marks persistence as a function of the beneficiaries' returns: the mechanism survives not because the mandate is live but because the stake is worth holding. Fixing is costly for whoever could fix it: repeal requires the votes the mechanism itself organizes against, and the executive route carries unresolved legal risk, so the cost class is prohibitive relative to the diffuse benefit.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This constraint is one reading of the statutory_debt_ceiling kernel: which structural element carries the disagreement between the extraction_snare_reading, the coordination_scaffold_reading, and the constitutional_nullity_reading?',
    'Compare the readings over the same referent (the standing ceiling arrangement): test whether the borrowing-authorization consolidation function can be measured independently of the binding-limit standoff, and whether the legal force of the limit is separable from its political use.',
    'If the coordination function is real and separable, this story''s extractiveness should fall and the arrangement is at least a tangled rope; if the limit has no legal force, the beneficiary/victim structure changes and the hostage mechanism is political only. If neither separability holds, the extraction reading stands.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Where the kernel contest is located: is the ceiling''s operative function coordination, nullity, or extraction?').

omega_variable(
    concession_receipt_attribution,
    'Do the concessions extracted at ceiling standoffs demonstrably accrue to the hostage-holding faction rather than to the broader party coalition or to deficit reduction generally?',
    'Trace enacted concessions after each standoff (spending caps, sequester terms, program changes) to the factions that demanded them, and compare with the faction''s stated demands and its subsequent fundraising and primary outcomes.',
    'If the concessions are diffuse or go to the broader party, gain_flow is diffuse and the beneficiary claim weakens; if they concentrate, the named-seat receipt stands.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(concession_receipt_attribution, empirical, 'Whether the gains from the standoff land on the faction that holds the limit vote.').

omega_variable(
    market_repricing_attribution,
    'How much of the observed increase in Treasury borrowing costs and the credit downgrades is attributable to ceiling standoffs rather than to fiscal trajectory, monetary policy, or global demand?',
    'Event-study estimates of term premia around standoff dates, controlling for deficit projections and monetary policy; compare with downgrade timing and with sovereigns that lack a comparable limit.',
    'If the repricing is mostly attributable, the costs borne by treasury_securities_holders and future_taxpayers are larger and the asymmetry sharpens; if not, the victim-side metrics are over-attributed.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(market_repricing_attribution, empirical, 'Attribution of the ceiling''s market costs.').

omega_variable(
    suppression_mechanism_ambiguity,
    'Is the coercion that holds the ceiling in place structural (statutory procedure, no alternative vote path) or internalized (participants treating a lapse as unthinkable and the limit as a legitimate check)?',
    'Post-crisis trajectory: if suppression persists after a legal or procedural alternative is established (statutory repeal or an executive-branch legal interpretation), reclassify as partially internalized.',
    'If internalized, effective suppression is higher than the structural measure suggests and persistence is partly self-enforced.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_ambiguity, conceptual, 'Structural versus internalized suppression.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(statutory_debt_ceiling__extraction_snare_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(stat_tr_t0, statutory_debt_ceiling__extraction_snare_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement(stat_tr_t5, statutory_debt_ceiling__extraction_snare_reading, theater_ratio, 5, 0.24).
narrative_ontology:measurement(stat_tr_t10, statutory_debt_ceiling__extraction_snare_reading, theater_ratio, 10, 0.3).
narrative_ontology:measurement(stat_tr_t15, statutory_debt_ceiling__extraction_snare_reading, theater_ratio, 15, 0.4).
narrative_ontology:measurement(stat_tr_t20, statutory_debt_ceiling__extraction_snare_reading, theater_ratio, 20, 0.48).
narrative_ontology:measurement(stat_tr_t25, statutory_debt_ceiling__extraction_snare_reading, theater_ratio, 25, 0.5).
narrative_ontology:measurement(stat_tr_t30, statutory_debt_ceiling__extraction_snare_reading, theater_ratio, 30, 0.5).

% Extraction over time
narrative_ontology:measurement(stat_be_t0, statutory_debt_ceiling__extraction_snare_reading, base_extractiveness, 0, 0.4).
narrative_ontology:measurement(stat_be_t5, statutory_debt_ceiling__extraction_snare_reading, base_extractiveness, 5, 0.46).
narrative_ontology:measurement(stat_be_t10, statutory_debt_ceiling__extraction_snare_reading, base_extractiveness, 10, 0.54).
narrative_ontology:measurement(stat_be_t15, statutory_debt_ceiling__extraction_snare_reading, base_extractiveness, 15, 0.66).
narrative_ontology:measurement(stat_be_t20, statutory_debt_ceiling__extraction_snare_reading, base_extractiveness, 20, 0.75).
narrative_ontology:measurement(stat_be_t25, statutory_debt_ceiling__extraction_snare_reading, base_extractiveness, 25, 0.8).
narrative_ontology:measurement(stat_be_t30, statutory_debt_ceiling__extraction_snare_reading, base_extractiveness, 30, 0.82).

% Suppression requirement over time
narrative_ontology:measurement(stat_su_t0, statutory_debt_ceiling__extraction_snare_reading, suppression_requirement, 0, 0.35).
narrative_ontology:measurement(stat_su_t5, statutory_debt_ceiling__extraction_snare_reading, suppression_requirement, 5, 0.44).
narrative_ontology:measurement(stat_su_t10, statutory_debt_ceiling__extraction_snare_reading, suppression_requirement, 10, 0.52).
narrative_ontology:measurement(stat_su_t15, statutory_debt_ceiling__extraction_snare_reading, suppression_requirement, 15, 0.64).
narrative_ontology:measurement(stat_su_t20, statutory_debt_ceiling__extraction_snare_reading, suppression_requirement, 20, 0.73).
narrative_ontology:measurement(stat_su_t25, statutory_debt_ceiling__extraction_snare_reading, suppression_requirement, 25, 0.78).
narrative_ontology:measurement(stat_su_t30, statutory_debt_ceiling__extraction_snare_reading, suppression_requirement, 30, 0.8).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(statutory_debt_ceiling__extraction_snare_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(statutory_debt_ceiling__extraction_snare_reading, statutory_debt_ceiling__coordination_scaffold_reading).
narrative_ontology:affects_constraint(statutory_debt_ceiling__extraction_snare_reading, statutory_debt_ceiling__constitutional_nullity_reading).

% DUAL FORMULATION NOTE:
% The statutory_debt_ceiling kernel decomposes into three readings sharing one referent (the standing ceiling arrangement) and differing in extractiveness, beneficiary/victim structure, and type: coordination_scaffold_reading, constitutional_nullity_reading, and extraction_snare_reading. Per the epsilon-invariance principle they are separate stories linked as a family, not one story with a measurement parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
