% ============================================================================
% CONSTRAINT STORY: border_control_legitimacy__sovereignty_primary
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_border_control_legitimacy__sovereignty_primary, []).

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
 *   constraint_id: border_control_legitimacy__sovereignty_primary
 *   human_readable: Territorial Exclusion Authority as Constitutive of Statehood
 *   domain: political_philosophy/international_law/migration
 *
 * SUMMARY:
 *   A territorial state claims the authority to decide who may cross its
 *   boundary, reside, and belong, and presents that authority as constitutive
 *   of statehood rather than as one policy among others: a polity that cannot
 *   control its membership is said not to be a polity at all. The claim is
 *   legal (territorial sovereignty and non-interference), political
 *   (democratic self-determination), and administrative (the apparatus that
 *   patrols, detains, and removes). Human rights obligations are acknowledged
 *   but positioned as external limits on an authority they do not constitute.
 *   This story is claimed as tangled_rope: a genuine membership-allocation
 *   function runs through the same structure that extracts from non-citizens,
 *   and the structure is held in place by active enforcement rather than by
 *   participant preference. The metrics are authored independently of that
 *   claim - the engine computes each seat's type from the structural data and
 *   the divergence is the measurement.
 *
 * KEY AGENTS:
 *   - territorial_states: agenda setter (institutional/arbitrage) - holds and exercises the exclusion authority
 *   - border_enforcement_apparatus: agenda setter and beneficiary (institutional/constrained) - operationalizes exclusion and grows with it
 *   - receiving_state_citizenries: beneficiary (organized/mobile) - collects membership rents, holds electoral voice
 *   - destination_state_employers: beneficiary (powerful/mobile) - consumes deportable labor
 *   - excluded_migrants: payer (powerless/trapped) - bears refusal, detention, and return
 *   - asylum_seekers: payer (powerless/constrained) - bears adjudication by the excluding apparatus
 *   - undocumented_residents: payer (powerless/trapped) - bears enforcement risk and the wage penalty of deportability
 *   - stateless_persons: payer (powerless/trapped) - the limiting case, protected by no membership anywhere
 *   - international_human_rights_bodies: excluded (institutional/constrained) - heard as external limit only
 *   - migration_law_scholars: analytical observer (analytical/analytical)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(border_control_legitimacy__sovereignty_primary, 0.66).
domain_priors:suppression_score(border_control_legitimacy__sovereignty_primary, 0.8).
domain_priors:theater_ratio(border_control_legitimacy__sovereignty_primary, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(border_control_legitimacy__sovereignty_primary, extractiveness, 0.66).
narrative_ontology:constraint_metric(border_control_legitimacy__sovereignty_primary, suppression_requirement, 0.8).
narrative_ontology:constraint_metric(border_control_legitimacy__sovereignty_primary, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(border_control_legitimacy__sovereignty_primary, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(border_control_legitimacy__sovereignty_primary, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(border_control_legitimacy__sovereignty_primary, tangled_rope).
narrative_ontology:human_readable(border_control_legitimacy__sovereignty_primary, "Territorial Exclusion Authority as Constitutive of Statehood").
narrative_ontology:topic_domain(border_control_legitimacy__sovereignty_primary, "political_philosophy/international_law/migration").

domain_priors:requires_active_enforcement(border_control_legitimacy__sovereignty_primary).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(border_control_legitimacy__sovereignty_primary, 'ca3ec3c2-e8d8-4f68-8587-944fc8d1cc32').
narrative_ontology:cs_kernel_codification('ca3ec3c2-e8d8-4f68-8587-944fc8d1cc32', formalized).
narrative_ontology:cs_authority_grounding('ca3ec3c2-e8d8-4f68-8587-944fc8d1cc32', practice).
narrative_ontology:cs_interpretation_layer_present('ca3ec3c2-e8d8-4f68-8587-944fc8d1cc32').
narrative_ontology:cs_reading_relation('ca3ec3c2-e8d8-4f68-8587-944fc8d1cc32', border_control_legitimacy__freedom_of_movement_primary, forecloses).
narrative_ontology:cs_reading_relation('ca3ec3c2-e8d8-4f68-8587-944fc8d1cc32', border_control_legitimacy__jurisdictional_sovereignty, influences).
narrative_ontology:cs_axiom('ca3ec3c2-e8d8-4f68-8587-944fc8d1cc32', foundational, exclusion_authority_constitutive_of_statehood).
narrative_ontology:cs_axiom_status(exclusion_authority_constitutive_of_statehood, holdable).
narrative_ontology:cs_axiom_grounding('ca3ec3c2-e8d8-4f68-8587-944fc8d1cc32', exclusion_authority_constitutive_of_statehood, conventional).
narrative_ontology:cs_axiom('ca3ec3c2-e8d8-4f68-8587-944fc8d1cc32', foundational, political_community_self_determination_grounds_admission_discretion).
narrative_ontology:cs_axiom_status(political_community_self_determination_grounds_admission_discretion, holdable).
narrative_ontology:cs_axiom_grounding('ca3ec3c2-e8d8-4f68-8587-944fc8d1cc32', political_community_self_determination_grounds_admission_discretion, deontological).
narrative_ontology:cs_axiom('ca3ec3c2-e8d8-4f68-8587-944fc8d1cc32', secondary, unlimited_admission_discretion_immune_to_legal_constraint).
narrative_ontology:cs_axiom_status(unlimited_admission_discretion_immune_to_legal_constraint, overridden).
narrative_ontology:cs_axiom_grounding('ca3ec3c2-e8d8-4f68-8587-944fc8d1cc32', unlimited_admission_discretion_immune_to_legal_constraint, conventional).
narrative_ontology:cs_reference_frame('ca3ec3c2-e8d8-4f68-8587-944fc8d1cc32', westphalian_territorial_discretion).
narrative_ontology:cs_drift_state('ca3ec3c2-e8d8-4f68-8587-944fc8d1cc32', contemporary_human_rights_and_labor_migration_era, gap(authority_erosion, substantial, true)).
narrative_ontology:cs_created_at('ca3ec3c2-e8d8-4f68-8587-944fc8d1cc32', '').
narrative_ontology:cs_kernel_id(border_control_legitimacy__sovereignty_primary, border_control_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(border_control_legitimacy__sovereignty_primary, receiving_state_citizenries).
narrative_ontology:constraint_beneficiary(border_control_legitimacy__sovereignty_primary, destination_state_employers).
narrative_ontology:constraint_beneficiary(border_control_legitimacy__sovereignty_primary, border_enforcement_apparatus).
narrative_ontology:constraint_victim(border_control_legitimacy__sovereignty_primary, excluded_migrants).
narrative_ontology:constraint_victim(border_control_legitimacy__sovereignty_primary, asylum_seekers).
narrative_ontology:constraint_victim(border_control_legitimacy__sovereignty_primary, undocumented_residents).
narrative_ontology:constraint_victim(border_control_legitimacy__sovereignty_primary, stateless_persons).
narrative_ontology:constraint_vindicates(border_control_legitimacy__sovereignty_primary, territorial_sovereignty_doctrine).
narrative_ontology:constraint_vindicates(border_control_legitimacy__sovereignty_primary, non_intervention_norm).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Holds and exercises the legal authority to decide who may enter, reside, and belong. The authority is presented as constitutive rather than instrumental: a polity that cannot control its membership is said not to be a polity. It converts the discretion into visa categories, removal powers, carrier sanctions, and bargaining chips in relations with other states, and it experiences the discretion as the precondition of every other legal power it holds, including the protection obligations it has assumed. Exit looks like policy adjustment relative to other states, not like leaving the arrangement.
narrative_ontology:constraint_stakeholder(border_control_legitimacy__sovereignty_primary, territorial_states, agenda_setter,
    institutional, generational, arbitrage, global).

% The agencies, coast guards, detention operators, and contractors that operationalize exclusion: patrolling, screening, fingerprinting, detaining, removing. It is administrator and beneficiary at once - its budget, personnel, and institutional standing grow with the intensity of enforcement, and it produces the records on which status decisions are made. Its continuation is tied to the persistence of the boundary rather than to any particular admission outcome, which makes restrictionist and expansionist policy swings both compatible with its growth.
narrative_ontology:constraint_stakeholder(border_control_legitimacy__sovereignty_primary, border_enforcement_apparatus, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(border_control_legitimacy__sovereignty_primary, border_enforcement_apparatus, beneficiary).

% Members of the political community in whose name exclusion is exercised. Citizens receive the membership rents the boundary makes scarce - labor protections, welfare eligibility, political voice, security of residence - and they are represented as the sovereign whose consent legitimates the policy. Their preferences are heterogeneous: some want wider admission for labor, family, or humanitarian reasons, others want restriction; all of them can change policy through elections in a way no non-citizen can. They also bear part of the cost, in surveillance, policing, and a state apparatus whose powers extend inward.
narrative_ontology:constraint_stakeholder(border_control_legitimacy__sovereignty_primary, receiving_state_citizenries, beneficiary,
    organized, biographical, mobile, national).

% Firms and households in receiving economies that consume migrant labor. They benefit from a workforce whose legal status can be made conditional on employment, which lowers turnover costs and bargaining power. They are simultaneously a constituency for restriction, in sectors facing competition, and for expansion, in sectors dependent on migrant labor. They do not administer the boundary, but their demand shapes visa categories, sponsorship rules, and enforcement priorities - which is why deportability, not exclusion at the line, is the mechanism they most directly consume.
narrative_ontology:constraint_stakeholder(border_control_legitimacy__sovereignty_primary, destination_state_employers, beneficiary,
    powerful, biographical, mobile, global).

% People outside a territory who wish to enter, or who entered without authorization. They bear the direct costs: refusal, detention, return, debt to smugglers, family separation, years spent in limbo. Their legal position is defined by others; they have no vote and no standing to contest the rules themselves, and their exit from the situation runs through the very power that excludes them. Their labor, when admitted, is what the regime allocates, and their status is the lever that keeps it cheap.
narrative_ontology:constraint_stakeholder(border_control_legitimacy__sovereignty_primary, excluded_migrants, payer,
    powerless, immediate, trapped, global).

% Non-citizens who invoke a protection claim and thereby enter a narrow channel the state recognizes but controls. They bear detention, processing delay, work prohibitions, and the risk that their claim is adjudicated by the same apparatus whose function is exclusion. Their presence is tolerated while status is pending, which makes them dependent on the state's own determination, and externalized processing regimes can place the determination physically beyond the territory that would have to hear it.
narrative_ontology:constraint_stakeholder(border_control_legitimacy__sovereignty_primary, asylum_seekers, payer,
    powerless, immediate, constrained, national).

% People present within a territory without legal status, often for years or decades, working, raising families, and paying taxes while exposed to removal at any moment. They carry the enforcement risk and the wage penalty of deportability, and they cannot exit without abandoning what they have built - which is precisely what makes them a deportable workforce rather than a free one.
narrative_ontology:constraint_stakeholder(border_control_legitimacy__sovereignty_primary, undocumented_residents, payer,
    powerless, biographical, trapped, national).

% People whom no state claims as a national. They experience the arrangement in its purest form: with no state whose membership protects them, every boundary is discretionary against them, because no state has an obligation to admit its own. They are the limiting case showing that the regime distributes protection through membership rather than through personhood, and they have no seat anywhere from which to contest it.
narrative_ontology:constraint_stakeholder(border_control_legitimacy__sovereignty_primary, stateless_persons, payer,
    powerless, biographical, trapped, global).

% Treaty bodies, regional courts, and rights agencies that would object to detention conditions, refoulement, and discriminatory admission rules. Their claims are heard as external limits on an authority they do not constitute: they can constrain the manner of exclusion but not the authority to exclude. They have no enforcement capacity against a state that declines to cooperate, and their access to the decision is granted or withheld by the same states whose discretion they review.
narrative_ontology:constraint_stakeholder(border_control_legitimacy__sovereignty_primary, international_human_rights_bodies, excluded,
    institutional, generational, constrained, global).

% Academics and jurists who reconstruct the structure: whether exclusion authority is entailed by sovereignty, whether it is a contingent construction of the modern state system, and what the empirical record shows about its effects. They neither collect from the arrangement nor bear its costs directly, which lets them compare the doctrine against state practice and against the historical record of how admission rules have actually operated.
narrative_ontology:constraint_stakeholder(border_control_legitimacy__sovereignty_primary, migration_law_scholars, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(border_control_legitimacy__sovereignty_primary, territorial_states).
narrative_ontology:fixing_cost_class(border_control_legitimacy__sovereignty_primary, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Allocates political membership and territorial jurisdiction: it defines who holds the rights, services, and voice of each political community, and it resolves overlapping claims to the same territory by assigning each polity a bounded roster of members and a determinate body of law applicable to persons within it.
% TRANSFER_FUNCTION: Moves admission, labor, and legal status from non-citizens to states and, through states, to the citizenries and employers of receiving countries: non-citizens supply labor, taxes, and care while the state retains the power to set and revoke the terms of their presence.
% ABSENT_VOICES: The excluded themselves are structurally absent from the process that sets admission rules - migrants, asylum seekers, undocumented residents, and stateless persons have no vote and no seat at the table, and human rights bodies are heard only as external critics with no binding access. They would argue for a presumptive right to enter, an end to detention and externalized processing, status decoupled from employer sponsorship, and protection attached to personhood rather than nationality. Also largely absent: residents of sending states bearing the costs of emigration.
% DISAPPEARANCE_RATIONALE: If territorial exclusion vanished overnight, citizenship would lose its primary operational content, welfare and labor systems keyed to residence would have to be rebuilt on some other boundary, and states would reassert control in a new form - the internal opening of the Schengen area is the instructive case, since it was accompanied by the construction of an external perimeter rather than by the disappearance of control. What would rearrange is the boundary; whether the political community's coordination function would survive intact is contested.
% FOUNDING_PROBLEM: Political communities needed stable, mutually recognized boundaries so that legal order, protection obligations, and democratic accountability could attach to determinate populations rather than shifting with every movement.
% FOUNDING_PROBLEM_CORROBORATION: States and their immigration authorities attest the problem is still live, citing security and democratic accountability. Open-borders theorists, migrant advocacy organizations, human rights treaty bodies, and employers who depend on migrant labor attest that the founding problem of determinate community could be met by residence-based membership, and that the regime now performs other functions - labor allocation, wage stratification, status production. The citizenries are split, and their polls are the weakest corroboration of all, since they change with composition and framing.
narrative_ontology:disappearance_verdict(border_control_legitimacy__sovereignty_primary, world_rearranges).
narrative_ontology:founding_problem_status(border_control_legitimacy__sovereignty_primary, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(border_control_legitimacy__sovereignty_primary, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(border_control_legitimacy__sovereignty_primary, 'none', 1).
narrative_ontology:epsilon_provenance(border_control_legitimacy__sovereignty_primary, 0.66, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(border_control_legitimacy__sovereignty_primary_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(border_control_legitimacy__sovereignty_primary, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(border_control_legitimacy__sovereignty_primary_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.66) is high because the exclusion regime's costs fall on non-citizens whose legal position is defined by the same power that benefits from their presence: detention, removal, status-conditioned labor, and the allocation of years to waiting are all transfers, not side effects. Suppression (0.80) is higher still because persistence does not rest on the migrants' consent - fences, carriers' liability, detention, criminalization, and externalized processing are coercion, and exit for the excluded runs through the excluder. Theater (0.30) is moderate: security screening does real work, but the modal enforcement encounter is status management rather than threat interdiction, and the 'sovereignty defense' vocabulary is doing justificatory work that the operational record does not fully carry. Accessibility collapse (0.50) and resistance (0.45) are mid-range: the open-borders alternative is not unthinkable (it has serious advocates and historical precedents in internal free-movement regimes), and there is real resistance from migrants, litigants, sanctuary jurisdictions, and human rights institutions, but neither is strong enough to move the arrangement. The temporal series runs on a single shared grid of six time points from 1951 to 2025 so that every metric is authored at every examined point: extractiveness and suppression rise as visa regimes, biometric control, detention capacity, and externalization have layered onto a regime that began the interval with far thinner administrative machinery, while theater rises more slowly as the security justification has expanded relative to the threat profile it addresses.
 *
 * PERSPECTIVAL GAP:
 *   The seats should compute very differently from the same structural data. From the institutional seat the arrangement is the precondition of legal order - it is what makes protection obligations, democratic accountability, and the rule of law attachable to anyone at all - and the costs it imposes are the price of there being a political community in the first place. From the powerless payer seats the identical structure is a set of barriers whose justification does not change the fact that they cannot vote on it, cannot exit it, and are the material the regime processes. The citizenry sits near symmetric: it collects membership rents and bears the inward-facing growth of the state's coercive capacity. The employers' seat is the sharpest asymmetry in the story - they neither administer nor bear the boundary, yet they consume the labor-status gradient the boundary produces. The human rights bodies sit at the far edge: institutionally powerful in the abstract, structurally excluded from the decision.
 *
 * DIRECTIONALITY LOGIC:
 *   The beneficiary declarations place the receiving citizenries, the employers, and the enforcement apparatus on the low-d side: the constraint subsidizes them, whether through membership rents, labor control, or institutional growth. The victim declarations place migrants, asylum seekers, undocumented residents, and stateless persons on the high-d side: the constraint extracts from them, and their exit options (trapped, constrained) push them toward the full-target end rather than damping the extraction, since trapped agents cannot carry their exit to the boundary. The states themselves are the agenda setter, and their arbitrage exit reflects that they can adjust terms relative to other states while remaining inside the state system. One aggregation caveat: the institutional power atom mixes the state, which sits near the beneficiary pole, with the human rights bodies, which are excluded participants. No override is authored, because any single d for the institutional atom would have to misdescribe one of the two, and the treaty bodies' structural exclusion is already carried by their role and situation rather than by a numeric correction.
 *
 * MANDATROPHY ANALYSIS:
 *   The interesting question is not whether border control has a function but whether the specific mandate is still the one the arrangement answers to. The coordination story - determinate membership, attachable protection obligations, accountable government - remains genuinely served. But the enforcement apparatus's growth is only loosely coupled to that function: it expands under restrictionist and expansionist governments alike, and much of its activity manages status rather than intercepting anything. That is the tangled-rope reading: real coordination and real extraction in one structure. If the citizenries were shown to be net payers across the whole regime, and no seat captured the gains, the same metrics would describe a piton - a theatrically maintained apparatus nobody profits enough from to keep and nobody is hurt enough to fix. The gain_flow declaration is what blocks that reading here: the state demonstrably converts the extraction into discretionary authority, which it then distributes to citizenries and employers. That is why the story is a rope with a snare inside it rather than an inertia artifact.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_contest_border_control,
    'This constraint is one reading (sovereignty_primary) of the kernel border_control_legitimacy. Do the sibling readings describe the same arrangement with a different epsilon, or a structurally different constraint?',
    'Compare the constraints authored for each reading: if their extractiveness, victim sets, and computed types diverge, the kernel is genuinely contested at the level of structure; if only the justification narrative differs, the contest is normative rather than structural.',
    'The sovereignty_primary reading places exclusion authority inside the constitution of statehood, so non-citizens enter the victim set through a legitimate exercise of authority. A freedom-of-movement reading would recast the same exclusion as a rights violation and raise extractiveness; a jurisdictional reading would relocate the disagreement to the balancing of protection obligations, labor needs, and consent, lowering the share of extraction attributed to the boundary itself.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(kernel_reading_contest_border_control, conceptual, 'Where the kernel readings structurally diverge: the location of exclusion authority (constitutive, rights-limited, or jurisdictional only).').

omega_variable(
    sovereignty_naturalness,
    'Is exclusion authority a structural feature of any territorial legal order, or a historically contingent construction of the modern state system that benefits identifiable parties?',
    'Historical comparison with polities that did not control membership (city-states, imperial systems, internal free-movement regimes) plus counterfactual analysis of residence-based alternatives.',
    'If contingent, the constitutive claim is a false summit: the coordination function is real but the extraction is a policy choice, and the enforcement apparatus''s seat would move toward pure extraction. If genuinely entailed by territorial legal order, part of the measured extraction is the price of coordination.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(sovereignty_naturalness, empirical, 'Whether exclusion authority is entailed by statehood or constructed and self-serving.').

omega_variable(
    coordination_extraction_separability,
    'Is the membership-allocation function of border control separable from the exclusion of non-citizens - could a political community determine membership, rights, and voice without the power to refuse entry?',
    'Examination of regimes that allocate membership without territorial exclusion (jus soli, residence-based status, internal free movement) and of whether their coordination functions degraded.',
    'If separable, the extraction is not the price of coordination and the tangled-rope claim weakens toward a snare; if inseparable, part of the authored extractiveness is coordination cost and belongs near the Boltzmann floor.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(coordination_extraction_separability, conceptual, 'Whether membership coordination can be had without exclusion.').

omega_variable(
    victim_set_scope,
    'Does the victim set extend beyond excluded non-citizens to the citizenries, who bear surveillance, state-power expansion, and labor-market distortions produced by the same apparatus?',
    'Incidence analysis of enforcement costs across resident populations, and comparison of citizen welfare under high- and low-enforcement regimes.',
    'If the citizenry is also a net payer, seat divergence narrows and the arrangement looks more like a piton - diffuse costs, concentrated beneficiaries - than a tangled rope.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(victim_set_scope, empirical, 'Whether the costs of the exclusion regime diffuse into the citizenry.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(border_control_legitimacy__sovereignty_primary, 1951, 2025).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(bord_tr_t1951, border_control_legitimacy__sovereignty_primary, theater_ratio, 1951, 0.1).
narrative_ontology:measurement(bord_tr_t1967, border_control_legitimacy__sovereignty_primary, theater_ratio, 1967, 0.14).
narrative_ontology:measurement(bord_tr_t1989, border_control_legitimacy__sovereignty_primary, theater_ratio, 1989, 0.18).
narrative_ontology:measurement(bord_tr_t2001, border_control_legitimacy__sovereignty_primary, theater_ratio, 2001, 0.22).
narrative_ontology:measurement(bord_tr_t2013, border_control_legitimacy__sovereignty_primary, theater_ratio, 2013, 0.26).
narrative_ontology:measurement(bord_tr_t2025, border_control_legitimacy__sovereignty_primary, theater_ratio, 2025, 0.3).

% Extraction over time
narrative_ontology:measurement(bord_be_t1951, border_control_legitimacy__sovereignty_primary, base_extractiveness, 1951, 0.4).
narrative_ontology:measurement(bord_be_t1967, border_control_legitimacy__sovereignty_primary, base_extractiveness, 1967, 0.46).
narrative_ontology:measurement(bord_be_t1989, border_control_legitimacy__sovereignty_primary, base_extractiveness, 1989, 0.52).
narrative_ontology:measurement(bord_be_t2001, border_control_legitimacy__sovereignty_primary, base_extractiveness, 2001, 0.58).
narrative_ontology:measurement(bord_be_t2013, border_control_legitimacy__sovereignty_primary, base_extractiveness, 2013, 0.62).
narrative_ontology:measurement(bord_be_t2025, border_control_legitimacy__sovereignty_primary, base_extractiveness, 2025, 0.66).

% Suppression requirement over time
narrative_ontology:measurement(bord_su_t1951, border_control_legitimacy__sovereignty_primary, suppression_requirement, 1951, 0.45).
narrative_ontology:measurement(bord_su_t1967, border_control_legitimacy__sovereignty_primary, suppression_requirement, 1967, 0.52).
narrative_ontology:measurement(bord_su_t1989, border_control_legitimacy__sovereignty_primary, suppression_requirement, 1989, 0.6).
narrative_ontology:measurement(bord_su_t2001, border_control_legitimacy__sovereignty_primary, suppression_requirement, 2001, 0.68).
narrative_ontology:measurement(bord_su_t2013, border_control_legitimacy__sovereignty_primary, suppression_requirement, 2013, 0.74).
narrative_ontology:measurement(bord_su_t2025, border_control_legitimacy__sovereignty_primary, suppression_requirement, 2025, 0.8).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(border_control_legitimacy__sovereignty_primary, identity_coordination).
narrative_ontology:affects_constraint(border_control_legitimacy__sovereignty_primary, border_control_legitimacy__freedom_of_movement_primary).
narrative_ontology:affects_constraint(border_control_legitimacy__sovereignty_primary, border_control_legitimacy__jurisdictional_sovereignty).

% DUAL FORMULATION NOTE:
% These three constraints are readings of one kernel, not two measurements of one constraint: each instantiates a different structural claim about what territorial sovereignty entails, with its own extractiveness, victim set, and authority grounding. They are linked so that contamination analysis can trace how shifts in the legitimacy of one reading propagate to the others.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
