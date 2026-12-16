% ============================================================================
% CONSTRAINT STORY: price_formation_kernel__georgist_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_price_formation_kernel__georgist_reading, []).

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
    constraint_indexing:directionality_override/3,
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
 *   constraint_id: price_formation_kernel__georgist_reading
 *   human_readable: Land Rent / Improvement Value Separation in Price Formation (Georgist Reading)
 *   domain: political_economy/housing_markets
 *
 * SUMMARY:
 *   This constraint is the georgist reading of price formation: property
 *   prices resolve into ground rent, determined by location and community
 *   production, and improvement value, determined by labor and capital
 *   applied to the site. The reading holds that the first component is
 *   unearned and the second earned, and that the standing arrangement lets
 *   title holders appropriate the first while taxing the second. The story
 *   assesses the standing arrangement (private appropriation of rent,
 *   improvement-weighted taxation) by this reading's own lights; the
 *   reading's endorsed alternative, public capture of rent, is not the
 *   referent and would carry a much lower extractiveness. The land component
 *   has a fixed-scarcity face (location is irreproducible) while rent capture
 *   is enforced by title; the improvement component is genuinely
 *   coordinative.
 *
 * KEY AGENTS:
 *   - landowners: beneficiary (powerful/arbitrage) -- hold title to location value they do not produce
 *   - tenant_households: payer (powerless/constrained) -- pay the location premium in rent
 *   - landless_workers: payer (moderate/constrained) -- wages set after the ground is paid for
 *   - improvement_investors: payer (moderate/constrained) -- taxed on what they build
 *   - municipal_tax_authority: agenda_setter (institutional/constrained) -- administers assessment and rates
 *   - land_value_appraisal_profession: observer (organized/analytical) -- supplies the technical separation
 *   - unhoused_people: excluded (powerless/trapped) -- priced out of every location
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(price_formation_kernel__georgist_reading, 0.62).
domain_priors:suppression_score(price_formation_kernel__georgist_reading, 0.6).
domain_priors:theater_ratio(price_formation_kernel__georgist_reading, 0.32).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(price_formation_kernel__georgist_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(price_formation_kernel__georgist_reading, suppression_requirement, 0.6).
narrative_ontology:constraint_metric(price_formation_kernel__georgist_reading, theater_ratio, 0.32).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(price_formation_kernel__georgist_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(price_formation_kernel__georgist_reading, resistance, 0.4).

% --- Constraint claim ---
narrative_ontology:constraint_claim(price_formation_kernel__georgist_reading, tangled_rope).
narrative_ontology:human_readable(price_formation_kernel__georgist_reading, "Land Rent / Improvement Value Separation in Price Formation (Georgist Reading)").
narrative_ontology:topic_domain(price_formation_kernel__georgist_reading, "political_economy/housing_markets").

domain_priors:requires_active_enforcement(price_formation_kernel__georgist_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(price_formation_kernel__georgist_reading, '547dbbd0-4c47-41d1-8552-27661cfd07bc').
narrative_ontology:cs_kernel_codification('547dbbd0-4c47-41d1-8552-27661cfd07bc', formalized).
narrative_ontology:cs_authority_grounding('547dbbd0-4c47-41d1-8552-27661cfd07bc', extraction).
narrative_ontology:cs_interpretation_layer_present('547dbbd0-4c47-41d1-8552-27661cfd07bc').
narrative_ontology:cs_reading_relation('547dbbd0-4c47-41d1-8552-27661cfd07bc', price_formation_kernel__naturalist_reading, coexists_with).
narrative_ontology:cs_reading_relation('547dbbd0-4c47-41d1-8552-27661cfd07bc', price_formation_kernel__institutional_reading, influences).
narrative_ontology:cs_reading_relation('547dbbd0-4c47-41d1-8552-27661cfd07bc', price_formation_kernel__financialization_reading, coexists_with).
narrative_ontology:cs_axiom('547dbbd0-4c47-41d1-8552-27661cfd07bc', foundational, location_rent_is_community_created).
narrative_ontology:cs_axiom_status(location_rent_is_community_created, holdable).
narrative_ontology:cs_axiom_grounding('547dbbd0-4c47-41d1-8552-27661cfd07bc', location_rent_is_community_created, empirically_contingent).
narrative_ontology:cs_axiom('547dbbd0-4c47-41d1-8552-27661cfd07bc', foundational, improvement_value_vests_in_producer).
narrative_ontology:cs_axiom_status(improvement_value_vests_in_producer, holdable).
narrative_ontology:cs_axiom_grounding('547dbbd0-4c47-41d1-8552-27661cfd07bc', improvement_value_vests_in_producer, deontological).
narrative_ontology:cs_reference_frame('547dbbd0-4c47-41d1-8552-27661cfd07bc', land_rent_distinct_from_improvement_value).
narrative_ontology:cs_drift_state('547dbbd0-4c47-41d1-8552-27661cfd07bc', contemporary_asset_price_regime, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('547dbbd0-4c47-41d1-8552-27661cfd07bc', '').
narrative_ontology:cs_kernel_id(price_formation_kernel__georgist_reading, price_formation_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(price_formation_kernel__georgist_reading, landowners).
narrative_ontology:constraint_victim(price_formation_kernel__georgist_reading, tenant_households).
narrative_ontology:constraint_victim(price_formation_kernel__georgist_reading, landless_workers).
narrative_ontology:constraint_victim(price_formation_kernel__georgist_reading, improvement_investors).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hold legal title to locations whose value is made by surrounding growth, public infrastructure, and neighbors' improvements rather than by anything they do on the site. Collect ground rent as it is capitalized into sale prices and leases, and can hold land out of use, sell, or borrow against it. The return arrives whether or not they produce anything.
narrative_ontology:constraint_stakeholder(price_formation_kernel__georgist_reading, landowners, beneficiary,
    powerful, generational, arbitrage, national).

% Pay rent every month for shelter, a large share of which is a location premium rather than payment for the dwelling's upkeep. Cannot avoid the payment while needing to live near work and school; moving trades one location premium for another, and the landlord's title, not their occupancy, carries the claim on the location's value.
narrative_ontology:constraint_stakeholder(price_formation_kernel__georgist_reading, tenant_households, payer,
    powerless, biographical, constrained, local).

% Sell labor for a wage while the cost of access to land is bid up by rent. The location premium is taken before wages are set, so what labor keeps is what remains after the ground has been paid for. Moving to cheaper places means leaving the labor market that pays.
narrative_ontology:constraint_stakeholder(price_formation_kernel__georgist_reading, landless_workers, payer,
    moderate, biographical, constrained, regional).

% Build, renovate, or buy structures and equipment on land. Their value is what gets taxed, while the land under it is comparatively spared, so improving a site raises their liability and idling land does not. They produce the value that the fiscal system treats as its reliable base.
narrative_ontology:constraint_stakeholder(price_formation_kernel__georgist_reading, improvement_investors, payer,
    moderate, biographical, constrained, local).

% Assesses property, sets the rate and the land/improvement ratio, and enforces collection. Depends on the values it administers and on the coalition that sets them. It could shift the rate onto land, but faces organized owner opposition and a tax-revolt electorate, and its revenue comes more reliably from improvements than from land it could tax.
narrative_ontology:constraint_stakeholder(price_formation_kernel__georgist_reading, municipal_tax_authority, agenda_setter,
    institutional, generational, constrained, national).

% Develops and applies the methods (sales comparison, allocation, residual, GIS mass appraisal) that separate land value from improvement value. Its standards are the technical authority for the distinction and its products feed assessors, lenders, and insurers. Individual appraisers can see the whole structure without bearing its costs.
narrative_ontology:constraint_stakeholder(price_formation_kernel__georgist_reading, land_value_appraisal_profession, observer,
    organized, biographical, analytical, national).

% Priced out of every location entirely: no title, no tenancy, no standing in the assessment or zoning process. Their exclusion is the limiting case of the same location premium they cannot pay.
narrative_ontology:constraint_stakeholder(price_formation_kernel__georgist_reading, unhoused_people, excluded,
    powerless, immediate, trapped, local).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(price_formation_kernel__georgist_reading, landowners).
narrative_ontology:fixing_cost_class(price_formation_kernel__georgist_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Price formation rations scarce locations among competing uses, signals where improvements and infrastructure are needed, and lets producers recover the value of what they build. Separating land from improvement lets the same price system do both jobs without conflating them.
% TRANSFER_FUNCTION: Moves location rent, which is made by community growth, public investment, and neighbors' improvements, from occupiers, tenants, and wage earners to title holders, capitalized into sale prices and leases; and moves a share of improvement value from builders and owners to the tax authority through improvement-weighted property taxes.
% ABSENT_VOICES: Unhoused people and landless laborers outside the formal market have the strongest objection and the least standing in assessment, zoning, or rate hearings; they appear in the story only as the limiting case of the rent they cannot pay.
% DISAPPEARANCE_RATIONALE: Assessment, mortgage underwriting, insurance, depreciation, and tax administration all run on the land/improvement split. If it vanished overnight, tax rolls and property records would collapse into a single asset value, lenders would lose the distinction between collateral and structure, and rent would still be paid but without a name or a measure.
% FOUNDING_PROBLEM: Property taxation and price administration needed a defensible basis for assessing holdings that differ in kind: what the holder produced versus what the surrounding community produced. The land/improvement distinction was developed to answer that question and to separate the earned from the unearned component of property value.
% FOUNDING_PROBLEM_CORROBORATION: Attested from outside the benefiting set by appraisal standards bodies and municipal assessment officers, who still administer the land/improvement split, and by academic land economists of several schools, who still dispute the size of the rent residual. Tenants' unions and housing advocates attest it from the losing side. The beneficiary class's own account, that the arrangement is a settled property right, is not independent corroboration.
narrative_ontology:disappearance_verdict(price_formation_kernel__georgist_reading, world_rearranges).
narrative_ontology:founding_problem_status(price_formation_kernel__georgist_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(price_formation_kernel__georgist_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(price_formation_kernel__georgist_reading, 'none', 1).
narrative_ontology:epsilon_provenance(price_formation_kernel__georgist_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(price_formation_kernel__georgist_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(price_formation_kernel__georgist_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(price_formation_kernel__georgist_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The constraint is claimed as a tangled rope because price formation genuinely coordinates land use and production while the same structure moves location rent to title holders under active legal enforcement. Extractiveness is high (0.62) because the land share of property value is large and is collected without production; suppression exceeds theater (0.60 versus 0.32) because the arrangement rests on title, eviction, and the absence of unowned land rather than on participant consent. Theater is moderate: assessors do separate land from improvements, but the separation is administered in a way that favors improvements as the tax base. Measurements run on one shared time grid (0, 6, 12, 18, 24, 30) so every tracked metric has a value at every point; extractiveness rises with land values and theater rises with the technical sophistication of an apparatus that measures what it does not tax. Values are descriptive judgments, not targets: the claim and the metrics are authored independently.
 *
 * PERSPECTIVAL GAP:
 *   From the landowner's seat the arrangement is ordinary ownership and the property tax is a burden on a legitimate asset. From tenant and worker seats the same price is a transfer enforced by title. The assessor's seat sees a technical distinction without a distribution. The unhoused seat sees only exclusion. The engine computes these divergences from role, power, and exit; the claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Landowners are the beneficiaries: they collect the rent and their exit is arbitrage-grade (they can sell or borrow at will), so their directionality sits near the beneficiary end. Tenants, landless workers, and improvement investors are targets: they pay the rent or the improvement tax and their exit is constrained by work, school, and the absence of unowned land, so they sit near the target end. The municipal tax authority is neither clean beneficiary nor clean target; the structural derivation would treat it as a free-standing institution, but in this reading it is a partially captured administrator that collects a fraction of rent and is sustained by the coalition benefiting from the land/improvement asymmetry, so an override moves institutional directionality to 0.35.
 *
 * MANDATROPHY ANALYSIS:
 *   No mandatrophy is claimed: the founding problem, distinguishing earned from unearned value, is live and the apparatus still functions effectively at protecting rent. The assessment layer can look ceremonial, since land is measured and then barely taxed, but that is capture rather than atrophy: the instrument works, for someone. If the land/improvement separation were genuinely unmeasurable, the story would shift toward a degraded, theatrical institution; the separability omega holds that question open.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    reading_commitment_georgist,
    'This constraint is one reading of price_formation_kernel; what changes structurally if a sibling reading is the better account of price formation?',
    'Compare the readings on a common observable: decompose sale prices into land and structure components across jurisdictions differing in tax treatment, zoning regime, and credit conditions (split-rate municipalities, rent-capture regimes, credit-boom episodes).',
    'If institutional or financialization factors dominate the land component, the georgist unearned-rent claim weakens toward those readings; if the land residual is stable across institutional and credit variation, the georgist separation survives as the better account.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(reading_commitment_georgist, conceptual, 'Committer-frame omega: the georgist reading against its sibling readings of the same kernel.').

omega_variable(
    land_improvement_separability,
    'Can land value be separated from improvement value with enough accuracy for the rent-capture claim to be actionable?',
    'Assessment-ratio studies comparing appraised land values with sales-decomposition estimates; cross-check with GIS mass appraisal and residual methods.',
    'If separable, the rent-capture claim is administratively tractable and the extraction is measurable; if inseparable in practice, the normative claim survives but the remedy collapses into general property taxation.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(land_improvement_separability, empirical, 'Practical separability of land and improvement value.').

omega_variable(
    rent_incidence,
    'Who ultimately bears the land rent: tenants through rent, buyers through capitalized price, or owners through lower returns?',
    'Incidence studies across tenure types and tax regimes; comparison of land-value capitalization in rents versus sale prices.',
    'If fully capitalized into asset prices, the current owner bears the cost and the victim set shifts to buyers and future owners; if shifted into rents, tenants and workers are the payers and the tenant seat moves further toward the target end.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(rent_incidence, empirical, 'Incidence of the land rent.').

omega_variable(
    location_scarcity_vs_title_extraction,
    'Is the land component a natural scarcity of location or an enforced title arrangement?',
    'Comparison with tenure regimes lacking exclusive alienable title (customary, leasehold, community land trusts) and with jurisdictions that capture a large share of rent publicly.',
    'If rent persists at similar magnitude without exclusive title, the land component is closer to a natural limit; if rent capture collapses under different title regimes, the extraction is a property of the title arrangement and the constraint is snare-flavored.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(location_scarcity_vs_title_extraction, conceptual, 'Whether the land component is scarcity or title enforcement.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(price_formation_kernel__georgist_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(pric_tr_t0, price_formation_kernel__georgist_reading, theater_ratio, 0, 0.12).
narrative_ontology:measurement(pric_tr_t6, price_formation_kernel__georgist_reading, theater_ratio, 6, 0.16).
narrative_ontology:measurement(pric_tr_t12, price_formation_kernel__georgist_reading, theater_ratio, 12, 0.2).
narrative_ontology:measurement(pric_tr_t18, price_formation_kernel__georgist_reading, theater_ratio, 18, 0.25).
narrative_ontology:measurement(pric_tr_t24, price_formation_kernel__georgist_reading, theater_ratio, 24, 0.29).
narrative_ontology:measurement(pric_tr_t30, price_formation_kernel__georgist_reading, theater_ratio, 30, 0.32).

% Extraction over time
narrative_ontology:measurement(pric_be_t0, price_formation_kernel__georgist_reading, base_extractiveness, 0, 0.44).
narrative_ontology:measurement(pric_be_t6, price_formation_kernel__georgist_reading, base_extractiveness, 6, 0.48).
narrative_ontology:measurement(pric_be_t12, price_formation_kernel__georgist_reading, base_extractiveness, 12, 0.52).
narrative_ontology:measurement(pric_be_t18, price_formation_kernel__georgist_reading, base_extractiveness, 18, 0.55).
narrative_ontology:measurement(pric_be_t24, price_formation_kernel__georgist_reading, base_extractiveness, 24, 0.59).
narrative_ontology:measurement(pric_be_t30, price_formation_kernel__georgist_reading, base_extractiveness, 30, 0.62).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(price_formation_kernel__georgist_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(price_formation_kernel__georgist_reading, resource_allocation).
narrative_ontology:affects_constraint(price_formation_kernel__georgist_reading, price_formation_kernel__naturalist_reading).
narrative_ontology:affects_constraint(price_formation_kernel__georgist_reading, price_formation_kernel__institutional_reading).
narrative_ontology:affects_constraint(price_formation_kernel__georgist_reading, price_formation_kernel__financialization_reading).

% DUAL FORMULATION NOTE:
% The price_formation_kernel decomposes into four readings, each a separate constraint with its own extractiveness and beneficiary structure: naturalist (equilibrium scarcity), institutional (constructed by zoning, lending, tax, platforms), financialization (credit and asset demand), and georgist (rent/improvement separation). They share an observable, the market price, but not a constraint: the readings differ on what the price is made of and who may claim it. The georgist reading is linked to all three siblings; it supplies the rent-capture question that the institutional and financialization readings re-specify, and it shares the naturalist reading's acceptance of market pricing while rejecting its distributional neutrality.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(price_formation_kernel__georgist_reading, institutional, 0.35).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
