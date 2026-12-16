% ============================================================================
% CONSTRAINT STORY: substance_control_authority__harm_reduction_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_substance_control_authority__harm_reduction_reading, []).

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
 *   constraint_id: substance_control_authority__harm_reduction_reading
 *   human_readable: State Harm Reduction Authority over Psychoactive Substance Use
 *   domain: public_health/criminal_justice/political_economy
 *
 * SUMMARY:
 *   This story is the harm_reduction_reading of the
 *   substance_control_authority kernel: the state accepts that people use
 *   psychoactive substances, removes criminal liability for possession (in
 *   law or in practice), and delivers health services (syringe exchange,
 *   naloxone, opioid agonist treatment, supervised consumption) while
 *   retaining criminal prohibition of supply. The epsilon referent is the
 *   standing arrangement under contest as this reading sees it, not an ideal
 *   harm-minimizing world: the state's harm reduction regime as it actually
 *   operates, with its licensing, funding, screening, policing, and
 *   unregulated supply. Users exit the criminal victim set for use but remain
 *   victims of health harms, of conditional access, and of enforcement around
 *   markets; third parties bear disease and crime risks; service
 *   organizations and pharmaceutical suppliers collect funding and revenue.
 *   The kernel is contested: the prohibition_reading reads the same authority
 *   as a mandate to criminalize use for third-party protection, and the
 *   legalization_reading reads it as a mandate to regulate markets as legal
 *   commerce. This file is one reading only; the committer structure is
 *   recorded in omegas, not in the standard fields.
 *
 * KEY AGENTS:
 *   - public_health_ministry: Agenda setter (institutional/constrained) â licenses and funds the service framework, defines the decriminalized/criminal boundary
 *   - harm_reduction_providers: Primary beneficiary (organized/constrained) â receives public funding and institutional standing from the framework
 *   - opioid_agonist_manufacturers: Beneficiary (powerful/mobile) â supplies the substitution medications the framework expands
 *   - people_who_use_drugs: Primary target and partial beneficiary (powerless/constrained) â exits criminal liability for possession in principle while bearing surveillance, toxic supply, and residual enforcement
 *   - unhoused_people_who_use_drugs: Target (powerless/trapped) â bears the most enforcement contact and the least service access
 *   - service_adjacent_residents: Target (moderate/constrained) â bears congestion and visible-use costs, receives some disease and litter benefits
 *   - law_enforcement_agencies: Agenda setter (institutional/constrained) â enforces the retained supply prohibition and manages public space
 *   - peer_mutual_aid_groups: Excluded voice (moderate/constrained) â provides unpaid peer care outside the licensed and funded framework
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(substance_control_authority__harm_reduction_reading, 0.55).
domain_priors:suppression_score(substance_control_authority__harm_reduction_reading, 0.6).
domain_priors:theater_ratio(substance_control_authority__harm_reduction_reading, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(substance_control_authority__harm_reduction_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(substance_control_authority__harm_reduction_reading, suppression_requirement, 0.6).
narrative_ontology:constraint_metric(substance_control_authority__harm_reduction_reading, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(substance_control_authority__harm_reduction_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(substance_control_authority__harm_reduction_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(substance_control_authority__harm_reduction_reading, tangled_rope).
narrative_ontology:human_readable(substance_control_authority__harm_reduction_reading, "State Harm Reduction Authority over Psychoactive Substance Use").
narrative_ontology:topic_domain(substance_control_authority__harm_reduction_reading, "public_health/criminal_justice/political_economy").

domain_priors:requires_active_enforcement(substance_control_authority__harm_reduction_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(substance_control_authority__harm_reduction_reading, '8a202f74-7aa5-40e3-90af-06da78e29780').
narrative_ontology:cs_kernel_codification('8a202f74-7aa5-40e3-90af-06da78e29780', formalized).
narrative_ontology:cs_authority_grounding('8a202f74-7aa5-40e3-90af-06da78e29780', expertise).
narrative_ontology:cs_interpretation_layer_present('8a202f74-7aa5-40e3-90af-06da78e29780').
narrative_ontology:cs_reading_relation('8a202f74-7aa5-40e3-90af-06da78e29780', substance_control_authority__prohibition_reading, influences).
narrative_ontology:cs_reading_relation('8a202f74-7aa5-40e3-90af-06da78e29780', substance_control_authority__legalization_reading, coexists_with).
narrative_ontology:cs_axiom('8a202f74-7aa5-40e3-90af-06da78e29780', foundational, low_threshold_services_outperform_penal_response).
narrative_ontology:cs_axiom_status(low_threshold_services_outperform_penal_response, holdable).
narrative_ontology:cs_axiom_grounding('8a202f74-7aa5-40e3-90af-06da78e29780', low_threshold_services_outperform_penal_response, empirically_contingent).
narrative_ontology:cs_axiom('8a202f74-7aa5-40e3-90af-06da78e29780', foundational, supply_remains_under_state_control_not_commercial_market).
narrative_ontology:cs_axiom_status(supply_remains_under_state_control_not_commercial_market, holdable).
narrative_ontology:cs_axiom_grounding('8a202f74-7aa5-40e3-90af-06da78e29780', supply_remains_under_state_control_not_commercial_market, instrumental).
narrative_ontology:cs_axiom('8a202f74-7aa5-40e3-90af-06da78e29780', secondary, abstinence_precondition_for_service).
narrative_ontology:cs_axiom_status(abstinence_precondition_for_service, overridden).
narrative_ontology:cs_axiom_grounding('8a202f74-7aa5-40e3-90af-06da78e29780', abstinence_precondition_for_service, conventional).
narrative_ontology:cs_reference_frame('8a202f74-7aa5-40e3-90af-06da78e29780', public_health_primacy_framework).
narrative_ontology:cs_drift_state('8a202f74-7aa5-40e3-90af-06da78e29780', contemporary_overdose_crisis, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('8a202f74-7aa5-40e3-90af-06da78e29780', '').
narrative_ontology:cs_kernel_id(substance_control_authority__harm_reduction_reading, substance_control_authority).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(substance_control_authority__harm_reduction_reading, harm_reduction_providers).
narrative_ontology:constraint_beneficiary(substance_control_authority__harm_reduction_reading, opioid_agonist_manufacturers).
narrative_ontology:constraint_victim(substance_control_authority__harm_reduction_reading, people_who_use_drugs).
narrative_ontology:constraint_victim(substance_control_authority__harm_reduction_reading, unhoused_people_who_use_drugs).
narrative_ontology:constraint_victim(substance_control_authority__harm_reduction_reading, service_adjacent_residents).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(substance_control_authority__harm_reduction_reading, people_who_use_drugs).
narrative_ontology:constraint_vindicates(substance_control_authority__harm_reduction_reading, public_health_primacy_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Licenses service sites, funds syringe exchange, naloxone, and medication treatment, and draws the line between possession it will not prosecute and supply it will. Its authority rests on international treaty obligations, statutory drug schedules, and health mandates, and it defends the framework on overdose and bloodborne disease grounds. It can expand, freeze, or decline to renew programs, but it answers to legislatures, courts, and local zoning as much as to its own evidence base.
narrative_ontology:constraint_stakeholder(substance_control_authority__harm_reduction_reading, public_health_ministry, agenda_setter,
    institutional, generational, constrained, national).

% Run the exchange, the consumption rooms, the naloxone distribution, and the treatment referral desks that the ministry funds. Their budgets, staff positions, and professional standing grow with the framework, and they are its most organized public advocate. They also carry the licensing burden: documentation, compliance reviews, and outcome reporting to keep operating, and they can lose funding faster than they can rebuild it.
narrative_ontology:constraint_stakeholder(substance_control_authority__harm_reduction_reading, harm_reduction_providers, beneficiary,
    organized, biographical, constrained, regional).

% Supply methadone, buprenorphine, and naltrexone to the treatment system the framework expands. Public purchasing, clinical guidelines, and patent terms create a demand they serve but do not administer; they set prices and product terms that the ministry, the providers, and the clients absorb.
narrative_ontology:constraint_stakeholder(substance_control_authority__harm_reduction_reading, opioid_agonist_manufacturers, beneficiary,
    powerful, generational, mobile, global).

% Are no longer prosecuted for possession in principle, and receive clean equipment, overdose reversal, and treatment options. In practice they are screened, recorded, referred, and expected to engage in order to be left alone; the supply they buy stays unregulated and toxic; and police contact continues around markets and public space. Their legal exposure shifts from use to supply offenses, and their health harms are reduced but not removed.
narrative_ontology:constraint_stakeholder(substance_control_authority__harm_reduction_reading, people_who_use_drugs, payer,
    powerless, biographical, constrained, local).
narrative_ontology:stakeholder_secondary_role(substance_control_authority__harm_reduction_reading, people_who_use_drugs, beneficiary).

% Live where use is visible and enforcement is concentrated. They are moved out of encampments, cited for public space violations, and pushed away from the sites that serve them, while getting the least access to housing-based treatment. They carry the highest overdose risk and the most police contact within the framework, and they have the fewest places to go.
narrative_ontology:constraint_stakeholder(substance_control_authority__harm_reduction_reading, unhoused_people_who_use_drugs, payer,
    powerless, immediate, trapped, local).

% Live near the sites and the open-air markets that cluster around them. They see visible use, congestion, and discarded equipment in some places, and fewer overdoses and less needle litter in others. They carry the noise and safety worries of arrangements decided elsewhere, and their options are to organize, to move, or to live with it.
narrative_ontology:constraint_stakeholder(substance_control_authority__harm_reduction_reading, service_adjacent_residents, payer,
    moderate, biographical, constrained, local).

% Enforce supply prohibitions, patrol around the sites, and decide in practice where possession is ignored and where it is booked. Their authority and budgets rest on the continued criminal status of supply, and they manage the street-level consequences of concentrating visible use in particular blocks. Individual officers range from treatment referrals to clearance operations.
narrative_ontology:constraint_stakeholder(substance_control_authority__harm_reduction_reading, law_enforcement_agencies, agenda_setter,
    institutional, immediate, constrained, national).

% Distribute naloxone and food, run informal overdose response, and hold the trust that many clients bring to formal sites, without licenses or state funding. They sit outside the funded framework: they would argue that professional services capture the budget, that peer labor stays unpaid and unrecognized, and that they cannot legally offer supervised consumption. Their exclusion is a choice of the licensing system, not of the people who use them.
narrative_ontology:constraint_stakeholder(substance_control_authority__harm_reduction_reading, peer_mutual_aid_groups, excluded,
    moderate, biographical, constrained, local).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(substance_control_authority__harm_reduction_reading, harm_reduction_providers).
narrative_ontology:fixing_cost_class(substance_control_authority__harm_reduction_reading, cheap).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Prevents overdose deaths and bloodborne disease transmission, offers low-threshold access for people who will not enter abstinence-based treatment, links people to medication and emergency care, and manages public consumption space so emergency services can respond. It coordinates health agencies, provider organizations, police, and users around a shared set of sites and rules.
% TRANSFER_FUNCTION: Public funds move from state budgets to provider organizations and pharmaceutical suppliers; criminal liability for possession moves partially away from users; disease risk shifts away from the general public toward those who inject; and the costs of visible use concentrate on residents and unhoused users while the criminal supply remains in the same hands.
% ABSENT_VOICES: Peer-run and unlicensed mutual aid groups, and users outside urban service areas, are not in the funded conversation. They would argue that care is professionalized, concentrated where infrastructure already exists, and silent about the criminal market and the policing that continues around the sites.
% DISAPPEARANCE_RATIONALE: Naloxone distribution, exchanges, supervised consumption, and treatment linkage would vanish with the framework; overdose deaths and needle sharing would rise within months; provider organizations would lose their budgets; and users would return wholly to the criminal system while the unregulated supply stayed exactly where it is.
% FOUNDING_PROBLEM: Injecting-related HIV and hepatitis transmission and overdose deaths, combined with the failure of abstinence-only treatment to reach people who use drugs: the framework was built to keep people alive and reduce disease while they continue to use.
% FOUNDING_PROBLEM_CORROBORATION: Epidemiological surveillance, HIV outbreak investigations, emergency departments, and coroners attest the problem from outside the benefiting parties, and people who use drugs attest it themselves. Provider organizations and manufacturers also attest it, but they collect from the framework, so their testimony is not independent corroboration.
narrative_ontology:disappearance_verdict(substance_control_authority__harm_reduction_reading, world_rearranges).
narrative_ontology:founding_problem_status(substance_control_authority__harm_reduction_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(substance_control_authority__harm_reduction_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(substance_control_authority__harm_reduction_reading, 'none', 1).
narrative_ontology:epsilon_provenance(substance_control_authority__harm_reduction_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(substance_control_authority__harm_reduction_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(substance_control_authority__harm_reduction_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(substance_control_authority__harm_reduction_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored for what the arrangement does, not for what its advocates claim. extractiveness 0.55: real health services are delivered (that is the coordination half), but access is conditional on engagement and documentation, the supply remains unregulated and toxic, and supply enforcement continues. suppression 0.60: the retained criminal supply regime, zoning and licensing limits, encampment clearance, and police presence around sites. theater_ratio 0.40: evidence-based consultation and public commitment run ahead of funding per user, site closures, and the absence of legal supervised consumption in most jurisdictions. accessibility_collapse 0.45: alternatives persist (the illicit market, mutual aid, abstention, private treatment) but are constrained by law and cost. resistance 0.60: from prohibitionist legislators, residents, and users who distrust the services. claimed_type tangled_rope: the arrangement genuinely coordinates disease prevention, overdose response, and treatment access while drawing costs from users and residents through the same structure, and it requires active enforcement to hold (licensing, supply prohibition, boundary maintenance). The claim is independent of the metrics: the engine computes per-seat types from the structural data, and divergence is the measurement. The temporal series run on one shared grid and track the arrangement's institutionalization over a thirty-year span, not a claim that every harm fell.
 *
 * PERSPECTIVAL GAP:
 *   From the ministry seat this is public health coordination under treaty and budget constraint. From the provider seat it is a mission with a budget line. From the street user seat the same structure is a conditional regime: to be left alone you must be enrolled, documented, and moved along, and the police are still present at the market. From the resident seat it is a concentration of visible disorder with some measurable benefits (fewer overdoses, less litter). From the manufacturer seat it is growing demand for a product. The engine should compute these seats differently from the same structural facts; this story does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries (low d, subsidy side): harm_reduction_providers collect public funding and institutional standing; opioid_agonist_manufacturers collect treatment revenue. Targets (high d): people_who_use_drugs pay with surveillance, conditionality, health harms, and residual enforcement; unhoused_people_who_use_drugs pay most and receive least; service_adjacent_residents bear congestion and safety costs. The ministry and law enforcement are agenda setters rather than beneficiaries or targets: they hold authority and budget without being declared on either side. No directionality overrides are authored: the beneficiary/victim declarations plus exit options already separate the seats (mobile and global for manufacturers, constrained and local for users), and an override keyed to a power atom would apply to every seat sharing that atom, which is exactly the distinction that needs to be preserved.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem (injecting-related disease and overdose death, with abstinence-only treatment failing to reach users) is live, so the arrangement is not a mandatrophied institution in the ordinary sense. The mandatrophy risk is narrower: the decriminalization mandate can outlive its function if the service layer becomes the therapeutic justification for retained supply enforcement, with services visibly present and coercion unchanged. That is exactly the tangled_rope/snare boundary this story leaves open (omegas retained_supply_prohibition and users_victim_or_beneficiary). Classifying the arrangement as tangled_rope rather than rope prevents reading the coordination half as the whole, and rather than snare prevents erasing the real health services. Theater_ratio 0.40 is authored as a symptom, not as the test: the test is the cost asymmetry between the ministry (which could expand low-threshold access) and the users who bear the consequences of its decisions. fixing_cost is authored cheap on the removal side: a ministry can decline to renew a license at low administrative cost, even though the health consequences of doing so would be large.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_decomposition,
    'This story is the harm_reduction_reading of the substance_control_authority kernel; which structural elements actually distinguish it from the prohibition_reading and legalization_reading siblings?',
    'Compare the three readings'' beneficiary and victim sets, epsilon values, and authority_grounding on the same referent (the standing state arrangement): if the readings share epsilon and the same victim set, they are one constraint with different rhetoric; if they diverge structurally, the family decomposition stands.',
    'If the readings do not differ structurally, this file should be merged with a sibling; if they do, the delta is the answer to what decriminalization-without-legalization is actually doing: removing users from the criminal victim set while retaining supply enforcement and third-party risk.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_decomposition, conceptual, 'Kernel-reading decomposition: what the sibling readings would change structurally.').

omega_variable(
    users_victim_or_beneficiary,
    'Are people who use drugs net victims of this arrangement or net beneficiaries of it?',
    'Track post-decriminalization enforcement contact, service conditionality (whether benefits depend on engagement), and health outcomes among users over the interval, compared against a prohibition baseline.',
    'If users are net beneficiaries, the arrangement leans toward rope and the claimed tangled_rope is too harsh; if users remain net targets, the service layer is cover and the seat computes toward snare.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(users_victim_or_beneficiary, empirical, 'Whether decriminalization of use moves users out of the victim set or only renames it.').

omega_variable(
    retained_supply_prohibition,
    'Is retaining criminal supply prohibition a coordination necessity for service delivery, or the extraction that the service layer legitimizes?',
    'Compare jurisdictions that legalized supply with jurisdictions that retained prohibition while funding services at similar levels: measure overdose deaths, market violence, and service uptake.',
    'If supply prohibition is separable from service delivery, the hybrid is extractive and the tangled_rope leans snare; if prohibition protects service delivery (for example by limiting commercial promotion), part of the extraction is the price of coordination.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(retained_supply_prohibition, empirical, 'Whether the retained criminal supply regime is coordination or extraction.').

omega_variable(
    provider_interest_capture,
    'Do provider organizations'' funding and institutional interests diverge from the interests of the people they serve?',
    'Compare peer-led, unfunded models with professional licensed models on access, trust, budget allocation, and client outcomes.',
    'If captured, the beneficiary weight should sit with providers rather than clients, the coordination function is overstated, and theater_ratio should be revised upward.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(provider_interest_capture, empirical, 'Whether professionalized service delivery captures the framework''s gains.').

omega_variable(
    third_party_risk_allocation,
    'Do service-adjacent residents bear real costs from the arrangement, or perceived ones?',
    'Compare objective indicators (needle litter counts, overdose response times, property crime rates) around sites with resident reports, before and after site opening.',
    'If the costs are perceived rather than measured, residents should move toward the beneficiary set; if they are measured and concentrated, the victim declaration stands and the arrangement is more extractive than the service narrative claims.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(third_party_risk_allocation, empirical, 'Whether third-party costs of concentrated services are real and concentrated.').

omega_variable(
    kernel_framing_underdetermination,
    'Is the commitment kernel best read as the statutory drug schedules and treaty text, or as administrative public health practice?',
    'Compare how the reading''s authority behaves under each framing: if legitimacy is claimed from the treaty and statute text, the fixed-text framing governs; if legitimacy is claimed from expert practice, the expertise framing governs.',
    'The framing changes kernel_codification and authority_grounding declarations (formalized plus expertise versus fixed_text plus lineage) and thus the commitment-system classification, without changing the beneficiary/victim structure or epsilon.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_framing_underdetermination, conceptual, 'Statutory text versus administrative practice as the kernel framing.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(substance_control_authority__harm_reduction_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(subs_tr_t0, substance_control_authority__harm_reduction_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement(subs_tr_t6, substance_control_authority__harm_reduction_reading, theater_ratio, 6, 0.24).
narrative_ontology:measurement(subs_tr_t12, substance_control_authority__harm_reduction_reading, theater_ratio, 12, 0.29).
narrative_ontology:measurement(subs_tr_t18, substance_control_authority__harm_reduction_reading, theater_ratio, 18, 0.33).
narrative_ontology:measurement(subs_tr_t24, substance_control_authority__harm_reduction_reading, theater_ratio, 24, 0.37).
narrative_ontology:measurement(subs_tr_t30, substance_control_authority__harm_reduction_reading, theater_ratio, 30, 0.4).

% Extraction over time
narrative_ontology:measurement(subs_be_t0, substance_control_authority__harm_reduction_reading, base_extractiveness, 0, 0.38).
narrative_ontology:measurement(subs_be_t6, substance_control_authority__harm_reduction_reading, base_extractiveness, 6, 0.44).
narrative_ontology:measurement(subs_be_t12, substance_control_authority__harm_reduction_reading, base_extractiveness, 12, 0.48).
narrative_ontology:measurement(subs_be_t18, substance_control_authority__harm_reduction_reading, base_extractiveness, 18, 0.51).
narrative_ontology:measurement(subs_be_t24, substance_control_authority__harm_reduction_reading, base_extractiveness, 24, 0.53).
narrative_ontology:measurement(subs_be_t30, substance_control_authority__harm_reduction_reading, base_extractiveness, 30, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(subs_su_t0, substance_control_authority__harm_reduction_reading, suppression_requirement, 0, 0.44).
narrative_ontology:measurement(subs_su_t6, substance_control_authority__harm_reduction_reading, suppression_requirement, 6, 0.49).
narrative_ontology:measurement(subs_su_t12, substance_control_authority__harm_reduction_reading, suppression_requirement, 12, 0.53).
narrative_ontology:measurement(subs_su_t18, substance_control_authority__harm_reduction_reading, suppression_requirement, 18, 0.56).
narrative_ontology:measurement(subs_su_t24, substance_control_authority__harm_reduction_reading, suppression_requirement, 24, 0.58).
narrative_ontology:measurement(subs_su_t30, substance_control_authority__harm_reduction_reading, suppression_requirement, 30, 0.6).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(substance_control_authority__harm_reduction_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(substance_control_authority__harm_reduction_reading, prohibition_reading).
narrative_ontology:affects_constraint(substance_control_authority__harm_reduction_reading, legalization_reading).

% DUAL FORMULATION NOTE:
% Constraint family for the substance_control_authority kernel. This reading (harm reduction) shares the referent with its siblings but not epsilon or the victim set: the prohibition reading keeps users in the criminal victim set, the legalization reading moves supply into the legal market. Edges: harm_reduction to prohibition (legitimacy pressure from demonstrated service outcomes), harm_reduction to legalization (the service layer a legal market would have to preserve or replace).

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
