% ============================================================================
% CONSTRAINT STORY: hoa_covenant_scope__coordination_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_hoa_covenant_scope__coordination_reading, []).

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
 *   constraint_id: hoa_covenant_scope__coordination_reading
 *   human_readable: Mutual-Benefit Covenant for Shared Infrastructure and Externality Coordination
 *   domain: property_law/collective_governance/urban_planning
 *
 * SUMMARY:
 *   A residential community is bound by a recorded declaration of covenants,
 *   conditions and restrictions administered by an owners' association that
 *   holds and maintains shared infrastructure: private roads, drainage, water
 *   and sewer lines, roofs and structural elements of attached housing, open
 *   space and reserve funds. This reading takes the covenant at its
 *   structural core: common elements are held for the mutual benefit of every
 *   lot, assessments are pro-rata cost recovery, and enforcement reaches only
 *   objective nuisances (drainage diversions, unmaintained structures) and
 *   unpaid cost shares. On this reading the covenant is a mutual-benefit
 *   servitude solving a collective-action problem no single owner could solve
 *   alone, not a disciplinary code. Metrics are authored independently of the
 *   claim: extractiveness is low but not zero (0.16) because administration,
 *   collection and litigation consume part of what is collected.
 *
 * KEY AGENTS:
 *   - all_homeowners: mutual receivers and pro-rata payers (organized/constrained) â hold common title, receive maintenance, pay assessments
 *   - hoa_board: agenda setter and administrator (organized/constrained) â sets budgets, lets contracts, sends notices, files liens
 *   - assessment_delinquent_owners: cost bearers under enforcement (moderate/constrained) â owe unpaid shares, carry late fees and lien risk
 *   - prospective_homebuyers: excluded (moderate/constrained) â bound by the declaration before they can vote on it
 *   - non_owner_residents: excluded (powerless/mobile) â live under the rules without a seat
 *   - municipal_service_providers: institutional receiver (institutional/mobile) â gets maintained infrastructure it does not own
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(hoa_covenant_scope__coordination_reading, 0.16).
domain_priors:suppression_score(hoa_covenant_scope__coordination_reading, 0.12).
domain_priors:theater_ratio(hoa_covenant_scope__coordination_reading, 0.15).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(hoa_covenant_scope__coordination_reading, extractiveness, 0.16).
narrative_ontology:constraint_metric(hoa_covenant_scope__coordination_reading, suppression_requirement, 0.12).
narrative_ontology:constraint_metric(hoa_covenant_scope__coordination_reading, theater_ratio, 0.15).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(hoa_covenant_scope__coordination_reading, accessibility_collapse, 0.35).
narrative_ontology:constraint_metric(hoa_covenant_scope__coordination_reading, resistance, 0.28).

% --- Constraint claim ---
narrative_ontology:constraint_claim(hoa_covenant_scope__coordination_reading, rope).
narrative_ontology:human_readable(hoa_covenant_scope__coordination_reading, "Mutual-Benefit Covenant for Shared Infrastructure and Externality Coordination").
narrative_ontology:topic_domain(hoa_covenant_scope__coordination_reading, "property_law/collective_governance/urban_planning").

domain_priors:requires_active_enforcement(hoa_covenant_scope__coordination_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(hoa_covenant_scope__coordination_reading, 'e24fc074-4946-425e-9b42-834aa15b3ba4').
narrative_ontology:cs_kernel_codification('e24fc074-4946-425e-9b42-834aa15b3ba4', formalized).
narrative_ontology:cs_authority_grounding('e24fc074-4946-425e-9b42-834aa15b3ba4', lineage).
narrative_ontology:cs_interpretation_layer_present('e24fc074-4946-425e-9b42-834aa15b3ba4').
narrative_ontology:cs_reading_relation('e24fc074-4946-425e-9b42-834aa15b3ba4', hoa_covenant_scope__behavioral_control_reading, coexists_with).
narrative_ontology:cs_reading_relation('e24fc074-4946-425e-9b42-834aa15b3ba4', hoa_covenant_scope__extraction_reading, influences).
narrative_ontology:cs_axiom('e24fc074-4946-425e-9b42-834aa15b3ba4', foundational, reciprocal_infrastructure_obligation).
narrative_ontology:cs_axiom_status(reciprocal_infrastructure_obligation, holdable).
narrative_ontology:cs_axiom_grounding('e24fc074-4946-425e-9b42-834aa15b3ba4', reciprocal_infrastructure_obligation, deontological).
narrative_ontology:cs_axiom('e24fc074-4946-425e-9b42-834aa15b3ba4', foundational, cost_matched_assessment_legitimacy).
narrative_ontology:cs_axiom_status(cost_matched_assessment_legitimacy, holdable).
narrative_ontology:cs_axiom_grounding('e24fc074-4946-425e-9b42-834aa15b3ba4', cost_matched_assessment_legitimacy, instrumental).
narrative_ontology:cs_reference_frame('e24fc074-4946-425e-9b42-834aa15b3ba4', mutual_benefit_infrastructure_servitude).
narrative_ontology:cs_drift_state('e24fc074-4946-425e-9b42-834aa15b3ba4', contemporary_owner_occupancy, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('e24fc074-4946-425e-9b42-834aa15b3ba4', '').
narrative_ontology:cs_kernel_id(hoa_covenant_scope__coordination_reading, hoa_covenant_scope).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(hoa_covenant_scope__coordination_reading, all_homeowners).
narrative_ontology:constraint_beneficiary(hoa_covenant_scope__coordination_reading, municipal_service_providers).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(hoa_covenant_scope__coordination_reading, all_homeowners).
narrative_ontology:constraint_victim(hoa_covenant_scope__coordination_reading, assessment_delinquent_owners).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hold common title to the roads, drainage, water and sewer lines, roofs of attached units, open space and reserves, and pay a pro-rata assessment for their upkeep. They receive maintenance whether or not they participate in governance, vote for the board, and can leave only by selling a lot that carries the covenant in its title.
narrative_ontology:constraint_stakeholder(hoa_covenant_scope__coordination_reading, all_homeowners, beneficiary,
    organized, biographical, constrained, local).
narrative_ontology:stakeholder_secondary_role(hoa_covenant_scope__coordination_reading, all_homeowners, payer).

% The volunteer owners who set the budget, let maintenance contracts, commission the reserve study, send violation notices and file liens for unpaid assessments. They hold no title to the common elements and draw no salary; their authority comes from the recorded declaration and state statute, and they are themselves subject to the same assessments.
narrative_ontology:constraint_stakeholder(hoa_covenant_scope__coordination_reading, hoa_board, agenda_setter,
    organized, biographical, constrained, local).

% Owners who have stopped paying assessments, usually after a job loss, a dispute over a fine, or a belief that the board is spending badly. They still receive shared maintenance while late fees, interest and a lien on their lot accumulate; the lien can ultimately lead to a sale of the property.
narrative_ontology:constraint_stakeholder(hoa_covenant_scope__coordination_reading, assessment_delinquent_owners, payer,
    moderate, biographical, constrained, local).

% Buyers who will be bound by the declaration at closing. They receive the budget, minutes, reserve study and litigation disclosures too late to negotiate terms, and cannot vote on amendments until they own; they would object to unfunded reserves or to enforcement beyond cost recovery, but their only voice is walking away.
narrative_ontology:constraint_stakeholder(hoa_covenant_scope__coordination_reading, prospective_homebuyers, excluded,
    moderate, biographical, constrained, local).

% Renters, family members and other occupants who live under parking, pet and nuisance rules enforced against the lot without holding a vote or a seat on the board. They can move when a lease ends, which is the only exit their position carries.
narrative_ontology:constraint_stakeholder(hoa_covenant_scope__coordination_reading, non_owner_residents, excluded,
    powerless, biographical, mobile, local).

% The city or county whose public works would otherwise own and maintain the roads, drainage and water lines. It receives maintained infrastructure it does not own, and it generally declines to accept the private roads, so its position is that of a receiver of upkeep without an administrative burden.
narrative_ontology:constraint_stakeholder(hoa_covenant_scope__coordination_reading, municipal_service_providers, beneficiary,
    institutional, generational, mobile, regional).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(hoa_covenant_scope__coordination_reading, diffuse).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains shared infrastructure that no single owner would supply at efficient scale (private roads, drainage, water and sewer lines, roofs and structural elements in attached housing, open space, reserves) and internalizes neighbor-to-neighbor externalities such as drainage runoff or unmaintained structures by pricing them through a common assessment instead of bilateral litigation.
% TRANSFER_FUNCTION: Pro-rata assessment payments move from every lot owner into the association treasury, then out to maintenance contractors, utilities, insurance and reserve funds; enforcement moves the cost of an unpaid share back onto the delinquent owner through late fees and liens, protecting the paying majority from free-riding.
% ABSENT_VOICES: Prospective buyers are bound by the declaration before they can vote on it, renters live under the rules without any seat, and future owners inherit the reserve obligations. All three would contest over-broad enforcement or underfunded reserves but sit outside the amendment process; their absence is why the association's own account of its function is corroborated from outside in the R5 field.
% DISAPPEARANCE_RATIONALE: If the covenant vanished overnight, no entity would be responsible for private roads, drainage, water and sewer lines, roofs in attached housing, or reserves. Each owner would have an incentive to under-maintain shared elements, the municipality would have to accept infrastructure it has generally declined, or the assets would decay. Owners would need to reconstitute an association or petition the city within the year.
% FOUNDING_PROBLEM: Subdivisions developed with private shared infrastructure and attached housing create a collective-action problem: each owner benefits from maintained roads, drainage and roofs while bearing only a fraction of the cost, so voluntary contributions under-provide and common elements decay; unrestricted externality (one owner's drainage alteration flooding a neighbor) has no efficient bilateral remedy.
% FOUNDING_PROBLEM_CORROBORATION: Attested from outside the benefiting parties by municipal public-works departments that decline to accept private roads, reserve-study engineers who document chronic reserve underfunding, and the case law of implied reciprocal servitudes. The association itself attests the same problem. A critic would answer that the problem is real but is solved at far lower cost than the assessments collected; that is a dispute about the cost ratio, not about whether the coordination problem exists.
narrative_ontology:disappearance_verdict(hoa_covenant_scope__coordination_reading, world_rearranges).
narrative_ontology:founding_problem_status(hoa_covenant_scope__coordination_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(hoa_covenant_scope__coordination_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(hoa_covenant_scope__coordination_reading, 'none', 1).
narrative_ontology:epsilon_provenance(hoa_covenant_scope__coordination_reading, 0.16, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(hoa_covenant_scope__coordination_reading_tests).
:- end_tests(hoa_covenant_scope__coordination_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness 0.16: assessments are largely recycled into shared maintenance, insurance and reserves, with a residual administrative and enforcement overhead. Suppression 0.12: compliance is mostly voluntary because owners want the roads plowed and the roofs repaired; coercion appears only against non-payment. Theater 0.15: board meetings, violation letters and annual inspections are partly performative but correspond to real budgets and contracts. Accessibility collapse 0.35: alternatives exist (non-association housing, renting) but once a lot is owned, exit means selling. Resistance 0.28: owners contest fines and assessment increases, which is friction rather than structural contradiction. The three tracked metrics share one six-point grid {0,6,12,18,24,30} so every metric is authored at every sampled time point; the series rise together as the association professionalized, expanded violation tracking and raised reserves. Claim and metrics are independent authored facts: the claim is rope, and the metrics describe a low-extraction, low-suppression arrangement consistent with it but not tuned to produce it.
 *
 * PERSPECTIVAL GAP:
 *   The board seat and the homeowner seats are the same people wearing different hats, and the engine computes them differently because their structural positions differ: the board administers the treasury while individual owners receive services and pay for them. From the board's position the work is budget-balancing, contractor management and collection; from a delinquent owner's position the same machinery is a lien and possible sale. The municipality receives upkeep without ownership, and renters receive the rules without a vote. These are seat divergences computed from power, exit and role declarations, not from any per-seat type authored here.
 *
 * DIRECTIONALITY LOGIC:
 *   all_homeowners are declared beneficiaries and also pay assessments; with constrained exit their position sits near symmetric-to-receiving. municipal_service_providers receive maintained infrastructure at no cost and sit near the receiving end, though this is a spillover of private upkeep rather than a transfer the covenant makes among owners. assessment_delinquent_owners sit toward the target end because the lien machinery is aimed at them, and their exit is constrained by the equity in their lot. prospective_homebuyers and non_owner_residents are bound without voice: the first constrained by closing, the second mobile by lease. No victims are declared, because this reading treats the enforcement surface as cost recovery against those who impose costs rather than as extraction from a class.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem is live: private shared infrastructure still has no alternative maintainer in most jurisdictions, so the coordination function has not atrophied and the piton path is not taken. If assessments were diverted into legal fees and fine revenue while reserves went unfunded, the same structure would read as a piton or a snare; that is precisely the question the kernel_reading_under_determination omega leaves open, and it is why the corroboration field names outside attestation rather than the board's own account.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_under_determination,
    'Is the covenant''s operative function coordination of shared infrastructure, behavioral conformity, or extraction through fine proliferation?',
    'Comparative institutional analysis of audited assessment-to-expenditure ratios, enforcement records disaggregated by violation type, and litigation outcomes across associations; each sibling reading of kernel hoa_covenant_scope would be tested against the same data.',
    'If behavioral or extractive use dominates, effective extraction rises well above this reading''s 0.16 and the constraint moves toward tangled rope or snare; if cost recovery dominates, this reading''s rope classification stands.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_under_determination, conceptual, 'This constraint is one reading (coordination_reading) of kernel hoa_covenant_scope; the disagreement with its siblings is located in enforcement scope and the assessment-to-cost ratio.').

omega_variable(
    assessment_cost_ratio,
    'Do assessments and fines track the actual cost of maintaining shared infrastructure and abating externalities, or do they exceed it?',
    'Independent reserve study plus audited financials comparing annual assessment revenue with maintenance, insurance and reserve contributions.',
    'A wide excess would establish rent extraction and raise extractiveness; a matched ratio would confirm cost-recovery coordination.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(assessment_cost_ratio, empirical, 'Whether the assessment is cost-matched coordination or rent.').

omega_variable(
    enforcement_targeting,
    'Is enforcement aimed at objective externalities and unpaid cost shares, or selectively at disfavored owners?',
    'Disaggregated violation and lien records by owner, violation type and outcome, compared with the objective externality each violation produced.',
    'Selective enforcement would convert a symmetric receiving structure into asymmetric extraction and raise the suppression measure.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(enforcement_targeting, empirical, 'Whether the enforcement surface is objective or selective.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(hoa_covenant_scope__coordination_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(hoa__tr_t0, hoa_covenant_scope__coordination_reading, theater_ratio, 0, 0.05).
narrative_ontology:measurement(hoa__tr_t6, hoa_covenant_scope__coordination_reading, theater_ratio, 6, 0.07).
narrative_ontology:measurement(hoa__tr_t12, hoa_covenant_scope__coordination_reading, theater_ratio, 12, 0.09).
narrative_ontology:measurement(hoa__tr_t18, hoa_covenant_scope__coordination_reading, theater_ratio, 18, 0.11).
narrative_ontology:measurement(hoa__tr_t24, hoa_covenant_scope__coordination_reading, theater_ratio, 24, 0.13).
narrative_ontology:measurement(hoa__tr_t30, hoa_covenant_scope__coordination_reading, theater_ratio, 30, 0.15).

% Extraction over time
narrative_ontology:measurement(hoa__be_t0, hoa_covenant_scope__coordination_reading, base_extractiveness, 0, 0.06).
narrative_ontology:measurement(hoa__be_t6, hoa_covenant_scope__coordination_reading, base_extractiveness, 6, 0.08).
narrative_ontology:measurement(hoa__be_t12, hoa_covenant_scope__coordination_reading, base_extractiveness, 12, 0.11).
narrative_ontology:measurement(hoa__be_t18, hoa_covenant_scope__coordination_reading, base_extractiveness, 18, 0.13).
narrative_ontology:measurement(hoa__be_t24, hoa_covenant_scope__coordination_reading, base_extractiveness, 24, 0.15).
narrative_ontology:measurement(hoa__be_t30, hoa_covenant_scope__coordination_reading, base_extractiveness, 30, 0.16).

% Suppression requirement over time
narrative_ontology:measurement(hoa__su_t0, hoa_covenant_scope__coordination_reading, suppression_requirement, 0, 0.04).
narrative_ontology:measurement(hoa__su_t6, hoa_covenant_scope__coordination_reading, suppression_requirement, 6, 0.05).
narrative_ontology:measurement(hoa__su_t12, hoa_covenant_scope__coordination_reading, suppression_requirement, 12, 0.07).
narrative_ontology:measurement(hoa__su_t18, hoa_covenant_scope__coordination_reading, suppression_requirement, 18, 0.09).
narrative_ontology:measurement(hoa__su_t24, hoa_covenant_scope__coordination_reading, suppression_requirement, 24, 0.11).
narrative_ontology:measurement(hoa__su_t30, hoa_covenant_scope__coordination_reading, suppression_requirement, 30, 0.12).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(hoa_covenant_scope__coordination_reading, resource_allocation).
narrative_ontology:affects_constraint(hoa_covenant_scope__coordination_reading, hoa_covenant_scope__behavioral_control_reading).
narrative_ontology:affects_constraint(hoa_covenant_scope__coordination_reading, hoa_covenant_scope__extraction_reading).

% DUAL FORMULATION NOTE:
% The hoa_covenant_scope kernel decomposes into three readings of one recorded instrument. This is the coordination reading (low extractiveness, symmetric homeowner benefit, narrow enforcement scope). The behavioral control reading locates the covenant's function in aesthetic conformity, and the extraction reading locates it in fine revenue and board power consolidation. They share the kernel text but differ structurally in beneficiary set, enforcement scope and extractiveness, so they are separate constraints rather than one constraint with a measurement parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
