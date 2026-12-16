% ============================================================================
% CONSTRAINT STORY: hoa_covenant_scope__extraction_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_hoa_covenant_scope__extraction_reading, []).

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
 *   constraint_id: hoa_covenant_scope__extraction_reading
 *   human_readable: HOA Covenant Enforcement Regime (Extraction Reading)
 *   domain: property_law/collective_governance/urban_planning
 *
 * SUMMARY:
 *   Recorded covenants give a homeowners association board the power to fine,
 *   lien, and foreclose on owners for rule violations. This reading treats
 *   the fine schedule and the collection process as the operative core:
 *   violation categories that are cheap to detect and expensive to contest,
 *   hearing procedures run by the same board that brings the charge, and
 *   attorney fees that attach to the owner's debt. The association's
 *   maintenance function is real but is not what the enforcement machinery is
 *   calibrated to. Selective pursuit concentrates on owners least able to
 *   litigate, while management firms and counsel are paid from the process
 *   itself. Assumptions: a self-governed common-interest community of a few
 *   hundred to a few thousand units; state law granting lien and foreclosure
 *   authority; an elected board with low-turnout elections; professional
 *   management and outside counsel retained by the board.
 *
 * KEY AGENTS:
 *   - board_members: agenda setter and beneficiary (organized/mobile) â sets fine schedules, chooses targets, authorizes liens
 *   - property_management_firms: beneficiary and de facto administrator (organized/arbitrage) â runs inspections, notices, and hearings; paid from the process
 *   - legal_counsel: beneficiary (organized/arbitrage) â files liens and foreclosures; fees added to owner debt
 *   - financially_vulnerable_homeowners: primary target (powerless/trapped) â bears fines, fees, and lien foreclosure
 *   - renters_via_pass_through: target (powerless/constrained) â no vote or standing; costs passed into rent
 *   - owner_reform_coalitions: excluded (moderate/constrained) â would change the rules but lack supermajority
 *   - lien_foreclosure_courts: analytical observer (institutional/analytical) â adjudicate the debt the board has assembled
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(hoa_covenant_scope__extraction_reading, 0.62).
domain_priors:suppression_score(hoa_covenant_scope__extraction_reading, 0.58).
domain_priors:theater_ratio(hoa_covenant_scope__extraction_reading, 0.46).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(hoa_covenant_scope__extraction_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(hoa_covenant_scope__extraction_reading, suppression_requirement, 0.58).
narrative_ontology:constraint_metric(hoa_covenant_scope__extraction_reading, theater_ratio, 0.46).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(hoa_covenant_scope__extraction_reading, accessibility_collapse, 0.42).
narrative_ontology:constraint_metric(hoa_covenant_scope__extraction_reading, resistance, 0.38).

% --- Constraint claim ---
narrative_ontology:constraint_claim(hoa_covenant_scope__extraction_reading, tangled_rope).
narrative_ontology:human_readable(hoa_covenant_scope__extraction_reading, "HOA Covenant Enforcement Regime (Extraction Reading)").
narrative_ontology:topic_domain(hoa_covenant_scope__extraction_reading, "property_law/collective_governance/urban_planning").

domain_priors:requires_active_enforcement(hoa_covenant_scope__extraction_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(hoa_covenant_scope__extraction_reading, 'd7654468-47db-405a-9841-3a7e54605d8e').
narrative_ontology:cs_kernel_codification('d7654468-47db-405a-9841-3a7e54605d8e', fixed_text).
narrative_ontology:cs_authority_grounding('d7654468-47db-405a-9841-3a7e54605d8e', extraction).
narrative_ontology:cs_interpretation_layer_present('d7654468-47db-405a-9841-3a7e54605d8e').
narrative_ontology:cs_reading_relation('d7654468-47db-405a-9841-3a7e54605d8e', hoa_covenant_scope__coordination_reading, influences).
narrative_ontology:cs_reading_relation('d7654468-47db-405a-9841-3a7e54605d8e', hoa_covenant_scope__behavioral_control_reading, coexists_with).
narrative_ontology:cs_axiom('d7654468-47db-405a-9841-3a7e54605d8e', foundational, fine_and_lien_machinery_generates_association_revenue).
narrative_ontology:cs_axiom_status(fine_and_lien_machinery_generates_association_revenue, holdable).
narrative_ontology:cs_axiom_grounding('d7654468-47db-405a-9841-3a7e54605d8e', fine_and_lien_machinery_generates_association_revenue, empirically_contingent).
narrative_ontology:cs_axiom('d7654468-47db-405a-9841-3a7e54605d8e', secondary, board_discretion_over_enforcement_concentrates_authority).
narrative_ontology:cs_axiom_status(board_discretion_over_enforcement_concentrates_authority, holdable).
narrative_ontology:cs_axiom_grounding('d7654468-47db-405a-9841-3a7e54605d8e', board_discretion_over_enforcement_concentrates_authority, empirically_contingent).
narrative_ontology:cs_reference_frame('d7654468-47db-405a-9841-3a7e54605d8e', reciprocal_servitude_for_common_maintenance).
narrative_ontology:cs_drift_state('d7654468-47db-405a-9841-3a7e54605d8e', contemporary_fine_and_lien_regime, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('d7654468-47db-405a-9841-3a7e54605d8e', '').
narrative_ontology:cs_kernel_id(hoa_covenant_scope__extraction_reading, hoa_covenant_scope).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(hoa_covenant_scope__extraction_reading, board_members).
narrative_ontology:constraint_beneficiary(hoa_covenant_scope__extraction_reading, property_management_firms).
narrative_ontology:constraint_beneficiary(hoa_covenant_scope__extraction_reading, legal_counsel).
narrative_ontology:constraint_victim(hoa_covenant_scope__extraction_reading, financially_vulnerable_homeowners).
narrative_ontology:constraint_victim(hoa_covenant_scope__extraction_reading, renters_via_pass_through).
narrative_ontology:constraint_vindicates(hoa_covenant_scope__extraction_reading, covenant_lien_priority_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Volunteer directors who set the fine schedule, choose which violations to pursue, select counsel, and authorize liens. They control the association's budget and treasury, including fine and fee income, and their authority is renewed through low-turnout elections. They can resign or sell and move, and the role carries personal liability exposure and unpaid time along with control of the enforcement machinery.
narrative_ontology:constraint_stakeholder(hoa_covenant_scope__extraction_reading, board_members, agenda_setter,
    organized, biographical, mobile, local).
narrative_ontology:stakeholder_secondary_role(hoa_covenant_scope__extraction_reading, board_members, beneficiary).

% Contracted to run daily operations: property inspections, violation notices, hearing coordination, and delinquency referrals to counsel. They are paid from assessments and often from fees tied to each step of the violation process, and they can bid for other associations' contracts. Their interest is a busy, administratively defensible process.
narrative_ontology:constraint_stakeholder(hoa_covenant_scope__extraction_reading, property_management_firms, beneficiary,
    organized, biographical, arbitrage, regional).
narrative_ontology:stakeholder_secondary_role(hoa_covenant_scope__extraction_reading, property_management_firms, agenda_setter).

% Files liens, pursues collections, and litigates against owners; their fees are commonly added to the owner's debt. They advise the board on covenant interpretation and have a professional stake in aggressive enforcement. They can take other clients, while the association cannot easily replace them in the middle of a collection.
narrative_ontology:constraint_stakeholder(hoa_covenant_scope__extraction_reading, legal_counsel, beneficiary,
    organized, biographical, arbitrage, regional).

% Owners who fall behind on assessments or are cited for violations, then face escalating fines, interest, attorney fees, and possible lien foreclosure over debts that grow well beyond the original violation. Selling is difficult because the lien must be settled at closing, and they often cannot afford counsel to contest the association's claims. The covenant runs with the land, so moving does not end the obligation.
narrative_ontology:constraint_stakeholder(hoa_covenant_scope__extraction_reading, financially_vulnerable_homeowners, payer,
    powerless, biographical, trapped, local).

% Tenants who live under rules they cannot vote on and have no standing at hearings; landlords pass assessments and fine costs into rent, and violations noticed against the property can affect their tenancy. They can move, but only within a tight housing market, and moving changes nothing for anyone else.
narrative_ontology:constraint_stakeholder(hoa_covenant_scope__extraction_reading, renters_via_pass_through, payer,
    powerless, biographical, constrained, local).

% Owners who organize to challenge board practices or amend the covenants. They would argue for capped fines, independent hearings, and due-process limits, but they usually lack the votes: amendment thresholds are high, quorum rules favor the status quo, and litigation is expensive. Their exit is to sell or to keep organizing.
narrative_ontology:constraint_stakeholder(hoa_covenant_scope__extraction_reading, owner_reform_coalitions, excluded,
    moderate, biographical, constrained, local).

% Judges who hear lien foreclosure and collection actions. The recorded covenant and the association's records generally establish the debt, and owners contesting it carry the burden. Courts can review fee reasonableness and selective enforcement, but they act on what the parties bring, and the association brings paid counsel.
narrative_ontology:constraint_stakeholder(hoa_covenant_scope__extraction_reading, lien_foreclosure_courts, observer,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(hoa_covenant_scope__extraction_reading, board_members).
narrative_ontology:fixing_cost_class(hoa_covenant_scope__extraction_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains shared common areas and amenities and enforces reciprocal restrictions so that one owner's use of a lot does not impose costs on neighbors; supplies a private governance layer for services a municipality does not fund.
% TRANSFER_FUNCTION: Moves assessments, fines, interest, and attorney fees from owners (and, through rent, from tenants) into association funds controlled by the board and into the accounts of management firms and counsel; concentrates decision authority in the board.
% ABSENT_VOICES: Renters have no vote and no standing at hearings though they bear pass-through costs; owners facing liens usually appear without counsel; owners who want reform are outvoted under supermajority amendment thresholds; courts see only filed cases.
% DISAPPEARANCE_RATIONALE: Common areas, amenities, and reciprocal restrictions would need another custodian. Maintenance would not vanish, but the fine-and-lien machinery would: the revenue stream and the board's enforcement power would end, management contracts and counsel engagements would dissolve, and owners would fall back on municipal code enforcement and voluntary agreements.
% FOUNDING_PROBLEM: How to fund and govern shared infrastructure and reciprocal neighborhood norms in common-interest developments where no municipal body provides them and each owner could otherwise free-ride or externalize harms.
% FOUNDING_PROBLEM_CORROBORATION: The board and its counsel attest that maintenance and conformity problems remain live. Outside the benefiting parties, HOA scholars, state legislators who have enacted covenant-reform statutes, investigative journalists, and owner advocacy groups attest that the fine and lien machinery has outlived the maintenance function and operates as revenue and control. No seat inside the association has an incentive to certify the extraction account.
narrative_ontology:disappearance_verdict(hoa_covenant_scope__extraction_reading, world_rearranges).
narrative_ontology:founding_problem_status(hoa_covenant_scope__extraction_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(hoa_covenant_scope__extraction_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(hoa_covenant_scope__extraction_reading, 'none', 1).
narrative_ontology:epsilon_provenance(hoa_covenant_scope__extraction_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(hoa_covenant_scope__extraction_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(hoa_covenant_scope__extraction_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(hoa_covenant_scope__extraction_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.62: the fine, fee, and lien process takes far more from owners than the administrative cost of the violations it addresses, and the take is enforced rather than voluntarily paid. Suppression is 0.58 because exit does not end the obligation (the covenant runs with the land) and hearings are held before the same board that charges. Theater is 0.46: inspection and architectural review do real work, but a growing share of the process is collection activity whose function is the collection itself. Accessibility collapse (0.42) reflects that alternatives exist but are costly: state legislatures can reform, courts can scrutinize fees, and owners can vote, yet amendment thresholds and quorum rules make change rare. Resistance (0.38) reflects owner reform coalitions and consumer-protection litigation. The temporal series runs on one shared grid (0, 5, 10, 15, 20, 25, 30) and records rising extractiveness as fine schedules and lien powers expanded, with suppression requirement rising as enforcement capacity professionalized. The claim (tangled_rope) and the metrics are authored independently: the engine may compute a different per-seat type, and that divergence is data.
 *
 * PERSPECTIVAL GAP:
 *   From the board seat the process looks like governance: rules are published, hearings are held, and the money stays in the association. From the payer seat the same process looks like a debt engine: a violation notice becomes a fine, the fine becomes a lien, and the lien grows with interest and fees until the owner's equity is at stake. Management firms and counsel sit between: they are paid from the process regardless of which party prevails. Renters see only the rules and the rent increase, with no seat at any hearing. The engine computes these per-seat differences from the declared roles, power, and exit options.
 *
 * DIRECTIONALITY LOGIC:
 *   The board, management firms, and counsel are declared beneficiaries: the process directs money and discretion toward them and they hold organized power with mobile or arbitrage exits, so their derived d sits near the beneficiary end. Vulnerable homeowners and renters are declared victims: they bear the costs with powerless standing and trapped or constrained exits, so their d sits near the target end. Courts are analytical observers with no stake in the flow. No overrides are authored: the beneficiary/victim declarations plus exit modulation already capture the asymmetry.
 *
 * MANDATROPHY ANALYSIS:
 *   The association's maintenance mandate may be live, but the fine-and-lien apparatus has its own momentum. The tangled_rope claim keeps both facts in view: a real coordination function (common areas, reciprocal restrictions) and asymmetric extraction through the same machinery. Reading the regime as rope would credit the maintenance function with the whole apparatus; reading it as snare would deny the coordination that still exists. The R5 interview is marked contested because the maintenance problem is attested by the board while the extraction account is attested by outside scholars and legislators, and no internal seat has an incentive to certify the latter.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_locus_extraction_vs_coordination,
    'Within the hoa_covenant_scope kernel, is the association''s enforcement machinery principally sustaining shared infrastructure, or principally converting owner compliance into association revenue and board authority?',
    'Audit association budgets over several years: maintenance and reserve spending versus fine, fee, and collection revenue; match enforcement incidence to owner income, delinquency, and legal representation.',
    'If maintenance dominates, this reading collapses toward the coordination reading and extractiveness falls toward the low end; if fines and fees dominate, extractiveness holds high and the tangled_rope claim shifts toward snare.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_locus_extraction_vs_coordination, empirical, 'The disagreement locus for the kernel: what function the enforcement machinery serves.').

omega_variable(
    fine_revenue_versus_cost_recovery,
    'Are fine schedules calibrated to the cost of the violation, or to maximizing revenue?',
    'Compare fine schedules across associations and against the actual administrative cost of violation processing; examine reserve balances and budget lines funded by fines.',
    'Cost recovery supports the behavioral control reading; revenue maximization supports this reading and raises extractiveness.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(fine_revenue_versus_cost_recovery, empirical, 'Whether fines track violation costs or revenue.').

omega_variable(
    selective_enforcement_measurement,
    'Does enforcement incidence fall disproportionately on owners with the least capacity to contest?',
    'Match violation, lien, and foreclosure records to owner income, home value, and representation status; compare outcomes for similar violations.',
    'Selective incidence supports the extraction reading''s power-consolidation claim; uniform incidence weakens it and supports behavioral control.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(selective_enforcement_measurement, empirical, 'Whether enforcement is selective by owner capacity.').

omega_variable(
    consent_by_purchase_versus_adhesion,
    'Does purchase of a covenant-restricted home constitute consent to the enforcement regime, or is it adhesion given how little of the housing stock offers an alternative?',
    'Legal-conceptual analysis of covenant consent doctrines plus empirical measurement of covenant-free housing availability in the region.',
    'If adhesion, the board''s authority lacks the consent basis that would temper the extraction measure; if consent, part of the burden is a voluntarily assumed price.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(consent_by_purchase_versus_adhesion, conceptual, 'Whether covenant obligations are consented to or imposed by housing-market structure.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(hoa_covenant_scope__extraction_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(hoa__tr_t0, hoa_covenant_scope__extraction_reading, theater_ratio, 0, 0.16).
narrative_ontology:measurement(hoa__tr_t5, hoa_covenant_scope__extraction_reading, theater_ratio, 5, 0.21).
narrative_ontology:measurement(hoa__tr_t10, hoa_covenant_scope__extraction_reading, theater_ratio, 10, 0.27).
narrative_ontology:measurement(hoa__tr_t15, hoa_covenant_scope__extraction_reading, theater_ratio, 15, 0.33).
narrative_ontology:measurement(hoa__tr_t20, hoa_covenant_scope__extraction_reading, theater_ratio, 20, 0.38).
narrative_ontology:measurement(hoa__tr_t25, hoa_covenant_scope__extraction_reading, theater_ratio, 25, 0.43).
narrative_ontology:measurement(hoa__tr_t30, hoa_covenant_scope__extraction_reading, theater_ratio, 30, 0.46).

% Extraction over time
narrative_ontology:measurement(hoa__be_t0, hoa_covenant_scope__extraction_reading, base_extractiveness, 0, 0.4).
narrative_ontology:measurement(hoa__be_t5, hoa_covenant_scope__extraction_reading, base_extractiveness, 5, 0.46).
narrative_ontology:measurement(hoa__be_t10, hoa_covenant_scope__extraction_reading, base_extractiveness, 10, 0.51).
narrative_ontology:measurement(hoa__be_t15, hoa_covenant_scope__extraction_reading, base_extractiveness, 15, 0.55).
narrative_ontology:measurement(hoa__be_t20, hoa_covenant_scope__extraction_reading, base_extractiveness, 20, 0.58).
narrative_ontology:measurement(hoa__be_t25, hoa_covenant_scope__extraction_reading, base_extractiveness, 25, 0.61).
narrative_ontology:measurement(hoa__be_t30, hoa_covenant_scope__extraction_reading, base_extractiveness, 30, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(hoa__su_t0, hoa_covenant_scope__extraction_reading, suppression_requirement, 0, 0.32).
narrative_ontology:measurement(hoa__su_t5, hoa_covenant_scope__extraction_reading, suppression_requirement, 5, 0.38).
narrative_ontology:measurement(hoa__su_t10, hoa_covenant_scope__extraction_reading, suppression_requirement, 10, 0.43).
narrative_ontology:measurement(hoa__su_t15, hoa_covenant_scope__extraction_reading, suppression_requirement, 15, 0.48).
narrative_ontology:measurement(hoa__su_t20, hoa_covenant_scope__extraction_reading, suppression_requirement, 20, 0.52).
narrative_ontology:measurement(hoa__su_t25, hoa_covenant_scope__extraction_reading, suppression_requirement, 25, 0.56).
narrative_ontology:measurement(hoa__su_t30, hoa_covenant_scope__extraction_reading, suppression_requirement, 30, 0.58).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(hoa_covenant_scope__extraction_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(hoa_covenant_scope__extraction_reading, hoa_covenant_scope__coordination_reading).
narrative_ontology:affects_constraint(hoa_covenant_scope__extraction_reading, hoa_covenant_scope__behavioral_control_reading).

% DUAL FORMULATION NOTE:
% Kernel family hoa_covenant_scope: three readings of one recorded-covenant regime. The extraction reading shares the coordination reading's maintenance machinery and the behavioral control reading's enforcement surface; it is linked to both because the same fine-and-lien apparatus carries all three functions. The readings do not average: each carries its own extractiveness and beneficiary structure.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
