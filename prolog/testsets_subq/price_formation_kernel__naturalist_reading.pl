% ============================================================================
% CONSTRAINT STORY: price_formation_kernel__naturalist_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_price_formation_kernel__naturalist_reading, []).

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
    narrative_ontology:suppression_profile/2,
    narrative_ontology:coordination_type/2,
    constraint_indexing:constraint_classification/3,
    narrative_ontology:disappearance_verdict/2,
    narrative_ontology:founding_problem_status/2,
    domain_priors:emerges_naturally/1,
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
 *   constraint_id: price_formation_kernel__naturalist_reading
 *   human_readable: Price Formation as Natural Equilibrium Discovery (Naturalist Reading)
 *   domain: economic/political
 *
 * SUMMARY:
 *   Housing prices are the paradigm case for this kernel: one observed
 *   transaction price can be read as the resolution of scarcity and
 *   preference, as the product of zoning and credit conditions, as
 *   capitalized location rent, or as an asset-price loop. This constraint
 *   instantiates the naturalist reading only: price formation is a discovery
 *   procedure that clears markets against objective scarcity and
 *   heterogeneous preference, and the observed price is the best available
 *   estimate of opportunity cost. Under this reading no party occupies a
 *   beneficiary or victim seat: exchange is mutually advantageous by
 *   construction, and the only residual cost is the ordinary search,
 *   matching, and intermediation expense of bringing buyers and sellers
 *   together. The story therefore authors no beneficiary or victim
 *   declarations and no stakeholder seats, which is the reading's structural
 *   claim rather than an omission of data.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(price_formation_kernel__naturalist_reading, 0.07).
domain_priors:suppression_score(price_formation_kernel__naturalist_reading, 0.04).
domain_priors:theater_ratio(price_formation_kernel__naturalist_reading, 0.06).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(price_formation_kernel__naturalist_reading, extractiveness, 0.07).
narrative_ontology:constraint_metric(price_formation_kernel__naturalist_reading, suppression_requirement, 0.04).
narrative_ontology:constraint_metric(price_formation_kernel__naturalist_reading, theater_ratio, 0.06).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(price_formation_kernel__naturalist_reading, accessibility_collapse, 0.9).
narrative_ontology:constraint_metric(price_formation_kernel__naturalist_reading, resistance, 0.12).

% --- Constraint claim ---
narrative_ontology:constraint_claim(price_formation_kernel__naturalist_reading, mountain).
narrative_ontology:human_readable(price_formation_kernel__naturalist_reading, "Price Formation as Natural Equilibrium Discovery (Naturalist Reading)").
narrative_ontology:topic_domain(price_formation_kernel__naturalist_reading, "economic/political").

domain_priors:emerges_naturally(price_formation_kernel__naturalist_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(price_formation_kernel__naturalist_reading, 'e3b7154e-062b-48c8-909e-8d19ae1fccb0').
narrative_ontology:cs_kernel_codification('e3b7154e-062b-48c8-909e-8d19ae1fccb0', implicit).
narrative_ontology:cs_authority_grounding('e3b7154e-062b-48c8-909e-8d19ae1fccb0', self_enforcing).
narrative_ontology:cs_reading_relation('e3b7154e-062b-48c8-909e-8d19ae1fccb0', price_formation_kernel__institutional_reading, coexists_with).
narrative_ontology:cs_reading_relation('e3b7154e-062b-48c8-909e-8d19ae1fccb0', price_formation_kernel__georgist_reading, coexists_with).
narrative_ontology:cs_reading_relation('e3b7154e-062b-48c8-909e-8d19ae1fccb0', price_formation_kernel__financialization_reading, influences).
narrative_ontology:cs_axiom('e3b7154e-062b-48c8-909e-8d19ae1fccb0', foundational, price_reflects_objective_scarcity_and_preference).
narrative_ontology:cs_axiom_status(price_reflects_objective_scarcity_and_preference, holdable).
narrative_ontology:cs_axiom_grounding('e3b7154e-062b-48c8-909e-8d19ae1fccb0', price_reflects_objective_scarcity_and_preference, empirically_contingent).
narrative_ontology:cs_axiom('e3b7154e-062b-48c8-909e-8d19ae1fccb0', secondary, interventions_create_deadweight_loss).
narrative_ontology:cs_axiom_status(interventions_create_deadweight_loss, holdable).
narrative_ontology:cs_axiom_grounding('e3b7154e-062b-48c8-909e-8d19ae1fccb0', interventions_create_deadweight_loss, instrumental).
narrative_ontology:cs_reference_frame('e3b7154e-062b-48c8-909e-8d19ae1fccb0', competitive_equilibrium_discovery).
narrative_ontology:cs_drift_state('e3b7154e-062b-48c8-909e-8d19ae1fccb0', contemporary_financialized_housing, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('e3b7154e-062b-48c8-909e-8d19ae1fccb0', '').
narrative_ontology:cs_kernel_id(price_formation_kernel__naturalist_reading, price_formation_kernel).

% --- Structural relationships ---
% No enrichment needed. As a Mountain (physical limit), this constraint does
% not have beneficiaries or victims in the structural sense.

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Allocates scarce housing among competing uses without a central director, compressing dispersed information about relative urgency into a single exchange ratio. Coordination succeeds because participants respond to the ratio without anyone needing to know the aggregate.
% TRANSFER_FUNCTION: Moves purchasing power from buyers to sellers in exchange for title and use rights (and from tenants to owners for temporary use). In this reading the transfer is mutual advantage rather than net extraction: both sides must expect to gain relative to their outside options or the trade does not happen.
% ABSENT_VOICES: Those with no bid high enough to enter: priced-out households, displaced tenants, and future demanders who are not yet born. From the naturalist seat their absence registers scarcity and the distribution of endowments, not a silenced extraction; they would object to what housing costs them, and the reading's answer is that no different price would make the scarcity disappear.
% DISAPPEARANCE_RATIONALE: If the price system vanished overnight, allocation would fall back to queues, lotteries, rationing, barter, and black markets. The naturalist reading holds that these arrangements generate implicit exchange ratios that restate the same equilibrium: scarcity and the preference ordering are unchanged, and only the institutional surface differs, with worse information and higher search costs. The world is therefore roughly the same in allocation terms.
% FOUNDING_PROBLEM: How to allocate scarce housing without a central director, using dispersed information about who values what, when, and where.
% FOUNDING_PROBLEM_CORROBORATION: No beneficiary party attests it in its own interest, because in this reading there is no beneficiary seat. Independent corroboration comes from outside: the rapid reappearance of market exchange and black-market pricing after price controls and in command economies, experimental markets converging to competitive predictions with no central auctioneer, and the cross-cultural ubiquity of bargaining over shelter.
narrative_ontology:disappearance_verdict(price_formation_kernel__naturalist_reading, world_unchanged).
narrative_ontology:founding_problem_status(price_formation_kernel__naturalist_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(price_formation_kernel__naturalist_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(price_formation_kernel__naturalist_reading, 'none', 1).
narrative_ontology:epsilon_provenance(price_formation_kernel__naturalist_reading, 0.07, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(price_formation_kernel__naturalist_reading_tests).

% OQ-194: diagnostic probe, NOT a gate. Failure here means the authored
% mountain claim diverges from the story's computed metrics (claim != actual
% is the DR core) -- contested/extractive territory, not a regression. Bars
% (E=<0.25, S=<0.05, AC>=0.85, R=<0.15) are hardcoded; recalibration -> OQ-48.
test(mountain_threshold_validation) :-
    config:param(extractiveness_metric_name, ExtMetricName),
    narrative_ontology:constraint_metric(price_formation_kernel__naturalist_reading, ExtMetricName, E),
    domain_priors:suppression_score(price_formation_kernel__naturalist_reading, S),
    E =< 0.25,
    S =< 0.05.

test(nl_profile_validation) :-
    domain_priors:emerges_naturally(price_formation_kernel__naturalist_reading),
    narrative_ontology:constraint_metric(price_formation_kernel__naturalist_reading, accessibility_collapse, AC),
    narrative_ontology:constraint_metric(price_formation_kernel__naturalist_reading, resistance, R),
    AC >= 0.85,
    R =< 0.15.

:- end_tests(price_formation_kernel__naturalist_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored from the naturalist seat and describe the constraint's actual operation, not the reading's preferred world. Extractiveness is low (0.07) because the constraint's operation is discovery rather than transfer: the residual covers search, matching, and intermediation costs, not rents. Suppression is near zero (0.04): price formation admits no exit (everyone faces prices) but applies no coercion beyond opportunity cost. Accessibility collapse is high (0.90) because the reading holds that alternatives to scarcity-based allocation do not survive contact with the constraint: rationing, queues, and prohibitions regenerate shadow prices. Resistance is low but not zero (0.12): price controls, boycotts, and rent strikes are recurrent, though they target outcomes rather than the mechanism. Theater ratio is low (0.06): the mechanism needs no ritual maintenance. The measurement series run on one shared grid (every decade from 1970 to 2020) so each tracked metric has an authored value at every point; both series are nearly flat with mild upward drift in transaction and intermediation costs.
 *
 * PERSPECTIVAL GAP:
 *   This reading seats no one, so the engine's per-seat divergence has no asymmetric input here, which is itself the reading's claim: from every seat directionality is symmetric. What does differ by seat is the bite of the budget constraint. A household seeking housing experiences the price as a limit; an owner experiences the same price as an asset; an intermediary experiences it as a fee base. Those differences are differences in endowment and position, not in the directionality of the constraint, and this reading does not convert them into an extraction claim.
 *
 * DIRECTIONALITY LOGIC:
 *   No directionality overrides are declared and none are needed: with no beneficiaries or victims the derivation has no asymmetric input. The reading's structural claim is that exchange is symmetric mutual advantage, so a participant's directionality sits near d = 0.5: the price a household pays is the price a seller receives, minus frictions. Where an extraction account would seat payers or beneficiaries, this reading seats none, because it treats observed distress as scarcity plus endowment rather than as extraction. The constraint subsidizes no one and targets no one; it clears.
 *
 * MANDATROPHY ANALYSIS:
 *   The naturalist mandate is to explain prices as discovery of opportunity cost. In housing that mandate is strained by the visible institutional and credit composition of the price, which is where the strain is documented. The classification does not resolve the strain: it records the reading's own claim (natural constraint, low extractiveness) alongside honest metrics and open omegas. If constructed and credit components were shown to dominate, the reading would not become an extraction story; it would become a partial account whose equilibrium residual is small. Conversely, if interventions were shown to produce large deadweight losses, the reading's policy corollary would gain, but that is a separate question from how the constraint classifies.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This constraint is one reading of price_formation_kernel (the naturalist reading). Where is the disagreement with the sibling readings structurally located?',
    'Author all four readings over the same referent (the standing housing price arrangement) and compare their epsilon and beneficiary/victim structures: the siblings locate the disagreement in institutional construction (zoning, credit, tax), land-rent capture, and financial feedback, while this reading locates it in scarcity and preference alone.',
    'If institutional, credit, and land components explain most observed housing price variation, this reading''s low epsilon is a claim about the equilibrium core only, not about the whole price arrangement; the kernel''s contested status would then be confirmed rather than resolved.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Where the naturalist reading diverges from its siblings on the shared kernel.').

omega_variable(
    equilibrium_vs_constructed_price,
    'Are observed housing prices better explained as equilibrium discovery over objective scarcity and preference, or as artifacts of zoning, lending standards, tax treatment, and intermediary platforms?',
    'Decomposition studies of price variation into land-use restriction, credit supply, tax treatment, intermediation fees, and fundamentals; natural experiments across jurisdictions with sharply different zoning and lending regimes.',
    'A large constructed share would raise this reading''s effective epsilon and support a different classification of the same referent; a small share would leave it a genuine natural constraint.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(equilibrium_vs_constructed_price, empirical, 'Whether housing prices are discovered or constructed.').

omega_variable(
    deadweight_loss_magnitude,
    'How large are the deadweight losses of housing-market interventions relative to their distributional gains?',
    'Welfare accounting of rent control, zoning, and mortgage subsidies using quasi-experimental incidence estimates.',
    'If net welfare losses are small while distributional gains are large, the naturalist policy corollary weakens even if the equilibrium core holds.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(deadweight_loss_magnitude, empirical, 'Size of intervention deadweight loss versus distributional benefit.').

omega_variable(
    land_rent_share,
    'What share of housing price is location rent rather than improvement value?',
    'Land-value estimation from vacant-lot sales, assessment ratios, and residual methods.',
    'A large rent share gives substance to the alternative view that the equilibrium price is largely a price for a fixed factor''s location rather than for produced housing.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(land_rent_share, empirical, 'Location-rent share of housing price.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(price_formation_kernel__naturalist_reading, 1970, 2020).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(pric_tr_t1970, price_formation_kernel__naturalist_reading, theater_ratio, 1970, 0.03).
narrative_ontology:measurement(pric_tr_t1980, price_formation_kernel__naturalist_reading, theater_ratio, 1980, 0.04).
narrative_ontology:measurement(pric_tr_t1990, price_formation_kernel__naturalist_reading, theater_ratio, 1990, 0.04).
narrative_ontology:measurement(pric_tr_t2000, price_formation_kernel__naturalist_reading, theater_ratio, 2000, 0.05).
narrative_ontology:measurement(pric_tr_t2010, price_formation_kernel__naturalist_reading, theater_ratio, 2010, 0.05).
narrative_ontology:measurement(pric_tr_t2020, price_formation_kernel__naturalist_reading, theater_ratio, 2020, 0.06).

% Extraction over time
narrative_ontology:measurement(pric_be_t1970, price_formation_kernel__naturalist_reading, base_extractiveness, 1970, 0.05).
narrative_ontology:measurement(pric_be_t1980, price_formation_kernel__naturalist_reading, base_extractiveness, 1980, 0.05).
narrative_ontology:measurement(pric_be_t1990, price_formation_kernel__naturalist_reading, base_extractiveness, 1990, 0.06).
narrative_ontology:measurement(pric_be_t2000, price_formation_kernel__naturalist_reading, base_extractiveness, 2000, 0.06).
narrative_ontology:measurement(pric_be_t2010, price_formation_kernel__naturalist_reading, base_extractiveness, 2010, 0.07).
narrative_ontology:measurement(pric_be_t2020, price_formation_kernel__naturalist_reading, base_extractiveness, 2020, 0.07).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(price_formation_kernel__naturalist_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(price_formation_kernel__naturalist_reading, resource_allocation).
narrative_ontology:affects_constraint(price_formation_kernel__naturalist_reading, price_formation_kernel__institutional_reading).
narrative_ontology:affects_constraint(price_formation_kernel__naturalist_reading, price_formation_kernel__georgist_reading).
narrative_ontology:affects_constraint(price_formation_kernel__naturalist_reading, price_formation_kernel__financialization_reading).

% DUAL FORMULATION NOTE:
% The price_formation_kernel decomposes into four structurally distinct constraints sharing one referent: naturalist (discovery), institutional (construction), georgist (rent versus improvement), financialization (credit and asset feedback). Their epsilon values differ widely, so they are separate stories linked in a family rather than one story with a measurement parameter. This story is the naturalist reading; its low epsilon describes the equilibrium core it claims, not the whole observed price.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
