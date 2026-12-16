% ============================================================================
% CONSTRAINT STORY: takings_clause_boundary__physical_appropriation_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_takings_clause_boundary__physical_appropriation_reading, []).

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
 *   constraint_id: takings_clause_boundary__physical_appropriation_reading
 *   human_readable: Physical-Appropriation Boundary of the Takings Clause
 *   domain: legal/constitutional/property
 *
 * SUMMARY:
 *   The Takings Clause says only that private property shall not 'be taken
 *   for public use, without just compensation.' This constraint is the
 *   physical-appropriation reading of that boundary: compensation is owed
 *   when the state directly seizes property or permanently occupies it, and
 *   is not owed when regulation merely diminishes value. The reading has deep
 *   roots in condemnation for roads, forts, and canals, and it is the
 *   baseline against which modern regulatory-takings doctrine developed. It
 *   is one reading of the contested kernel takings_clause_boundary; the
 *   sibling readings extend the compensation trigger to value-diminishing
 *   regulation and to per se categorical rules. The claim/metric split is
 *   deliberate: the arrangement is claimed as a genuinely coordinating rule
 *   (a clear trigger, stable expectations, workable sovereign capacity to
 *   regulate), while the authored metrics record the asymmetric burden it
 *   leaves on property owners. Claim and metrics were authored independently;
 *   the engine decides the classification.
 *
 * KEY AGENTS:
 *   - regulatory_agencies: boundary administrator (institutional/arbitrage) -- imposes restrictions and chooses legal form
 *   - appellate_courts: boundary drawer (institutional/constrained) -- adjudicates where the trigger sits
 *   - public_fisc: compensation saver (institutional/arbitrage) -- pays for seizures, not for regulation
 *   - regulated_property_owners: primary target (moderate/constrained) -- absorb regulatory losses
 *   - small_landowners: hardest-hit target (powerless/trapped) -- illiquid asset, no litigation budget
 *   - physically_dispossessed_owners: near-symmetric seat (moderate/constrained) -- lose the asset, receive the price
 *   - regulatory_beneficiaries_public: diffuse collector (organized/mobile) -- gains the regulation without its cost
 *   - unlitigated_claimants: excluded voice (powerless/trapped) -- real losses that never reach court
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(takings_clause_boundary__physical_appropriation_reading, 0.62).
domain_priors:suppression_score(takings_clause_boundary__physical_appropriation_reading, 0.56).
domain_priors:theater_ratio(takings_clause_boundary__physical_appropriation_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading, suppression_requirement, 0.56).
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(takings_clause_boundary__physical_appropriation_reading, tangled_rope).
narrative_ontology:human_readable(takings_clause_boundary__physical_appropriation_reading, "Physical-Appropriation Boundary of the Takings Clause").
narrative_ontology:topic_domain(takings_clause_boundary__physical_appropriation_reading, "legal/constitutional/property").

domain_priors:requires_active_enforcement(takings_clause_boundary__physical_appropriation_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(takings_clause_boundary__physical_appropriation_reading, 'b9757229-444d-4137-bb78-f21b82cd6594').
narrative_ontology:cs_kernel_codification('b9757229-444d-4137-bb78-f21b82cd6594', fixed_text).
narrative_ontology:cs_authority_grounding('b9757229-444d-4137-bb78-f21b82cd6594', lineage).
narrative_ontology:cs_interpretation_layer_present('b9757229-444d-4137-bb78-f21b82cd6594').
narrative_ontology:cs_reading_relation('b9757229-444d-4137-bb78-f21b82cd6594', takings_clause_boundary__regulatory_takings_reading, forecloses).
narrative_ontology:cs_reading_relation('b9757229-444d-4137-bb78-f21b82cd6594', takings_clause_boundary__categorical_takings_reading, influences).
narrative_ontology:cs_axiom('b9757229-444d-4137-bb78-f21b82cd6594', foundational, physical_appropriation_exhausts_compensation_trigger).
narrative_ontology:cs_axiom_status(physical_appropriation_exhausts_compensation_trigger, holdable).
narrative_ontology:cs_axiom_grounding('b9757229-444d-4137-bb78-f21b82cd6594', physical_appropriation_exhausts_compensation_trigger, conventional).
narrative_ontology:cs_axiom('b9757229-444d-4137-bb78-f21b82cd6594', foundational, no_compensation_for_use_restriction_without_physical_invasion).
narrative_ontology:cs_axiom_status(no_compensation_for_use_restriction_without_physical_invasion, holdable).
narrative_ontology:cs_axiom_grounding('b9757229-444d-4137-bb78-f21b82cd6594', no_compensation_for_use_restriction_without_physical_invasion, deontological).
narrative_ontology:cs_reference_frame('b9757229-444d-4137-bb78-f21b82cd6594', founding_era_physical_appropriation_baseline).
narrative_ontology:cs_drift_state('b9757229-444d-4137-bb78-f21b82cd6594', contemporary_regulatory_state_era, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('b9757229-444d-4137-bb78-f21b82cd6594', '').
narrative_ontology:cs_kernel_id(takings_clause_boundary__physical_appropriation_reading, takings_clause_boundary).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(takings_clause_boundary__physical_appropriation_reading, regulatory_agencies).
narrative_ontology:constraint_beneficiary(takings_clause_boundary__physical_appropriation_reading, public_fisc).
narrative_ontology:constraint_beneficiary(takings_clause_boundary__physical_appropriation_reading, regulatory_beneficiaries_public).
narrative_ontology:constraint_victim(takings_clause_boundary__physical_appropriation_reading, regulated_property_owners).
narrative_ontology:constraint_victim(takings_clause_boundary__physical_appropriation_reading, small_landowners).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(takings_clause_boundary__physical_appropriation_reading, physically_dispossessed_owners).
narrative_ontology:constraint_victim(takings_clause_boundary__physical_appropriation_reading, physically_dispossessed_owners).
narrative_ontology:constraint_vindicates(takings_clause_boundary__physical_appropriation_reading, physical_invasion_rule).
narrative_ontology:constraint_vindicates(takings_clause_boundary__physical_appropriation_reading, police_power_noncompensation_principle).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administer the statutes that restrict land use, water, habitat, and development, and decide how much burden to place on a parcel before a formal acquisition is even considered. Under the prevailing boundary most restrictions can be imposed without budgeting compensation, so programmatic reach is not capped by the size of a compensation fund. They can also choose the legal form of an action -- condition, regulation, or purchase -- and that choice determines whether an owner is paid. They litigate to defend the choice.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__physical_appropriation_reading, regulatory_agencies, agenda_setter,
    institutional, generational, arbitrage, national).

% Draw the line between a compensable taking and a non-compensable restriction case by case. Direct seizure and permanent occupation are compensated almost automatically; other losses must survive a multi-factor inquiry and rarely do. The courts are bound by the clause's text and their own precedent yet retain discretion to widen or narrow the categories, and they are the venue where the boundary is actually contested.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__physical_appropriation_reading, appellate_courts, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(takings_clause_boundary__physical_appropriation_reading, appellate_courts, observer).

% Pays when land is condemned or occupied, and does not pay when the same value is erased by regulation. That difference is a direct budget line: every widening of the compensation trigger is an expense, every narrowing is a saving. The treasury has a standing interest in the boundary staying narrow, and can settle, buy the parcel instead of regulating it, or absorb a judgment when litigation goes against it.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__physical_appropriation_reading, public_fisc, beneficiary,
    institutional, generational, arbitrage, national).

% Hold land subject to zoning, wetlands, endangered-species, and permit conditions that can cut market value sharply. Under the prevailing boundary they absorb those losses themselves unless the government physically takes or permanently occupies the land. Their practical options are to absorb the loss, file a claim that is usually dismissed, sell at the reduced value, or negotiate conditions; moving away does not help, because the restriction attaches to the land rather than to the person.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__physical_appropriation_reading, regulated_property_owners, payer,
    moderate, biographical, constrained, national).

% Hold a home, farm, or small parcel that is most of their wealth. One permit denial or designation can consume the asset, but they cannot fund a regulatory claim through years of proceedings, so the boundary protects them in doctrine and rarely in practice. Geography and the illiquidity of the asset keep them in place; the restriction is a condition of staying, not a cost of moving.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__physical_appropriation_reading, small_landowners, payer,
    powerless, biographical, trapped, local).

% Have property actually seized or permanently occupied for roads, pipelines, or public buildings. They are paid at fair market value, which makes their position the most nearly even of any owner's: they lose the asset and receive its price. They still bear relocation costs, subjective loss, and the risk that the valuation understates what was taken.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__physical_appropriation_reading, physically_dispossessed_owners, payer,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(takings_clause_boundary__physical_appropriation_reading, physically_dispossessed_owners, beneficiary).

% Receive the benefits of land-use, environmental, and safety regulation without the public purse having to compensate the people who bear its costs. Neighbors of a development, downstream water users, and future users of protected land all gain when restrictions are cheap to impose. They are not organized as a party to takings litigation and seldom appear in it, but the narrowness of the trigger is what keeps the regulation they benefit from affordable.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__physical_appropriation_reading, regulatory_beneficiaries_public, beneficiary,
    organized, generational, mobile, national).

% Bear regulatory losses too small to justify litigation, or too procedurally blocked (ripeness, exhaustion, no counsel, fear of retaliation in a permit process) to reach a court. They would testify that the compensation trigger is far narrower in practice than in doctrine, but they are absent from the proceedings in which the boundary is set.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__physical_appropriation_reading, unlitigated_claimants, excluded,
    powerless, biographical, trapped, local).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(takings_clause_boundary__physical_appropriation_reading, public_fisc).
narrative_ontology:fixing_cost_class(takings_clause_boundary__physical_appropriation_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a predictable point at which the state must pay for property it physically takes, so that owners can invest, lenders can lend, and governments can assemble land for roads, utilities, and public buildings without negotiating every parcel from a position of total discretion.
% TRANSFER_FUNCTION: Moves real wealth in two directions at once: it shifts the cost of regulatory restriction from the public purse onto property owners, and it shifts the cost of physical seizure from owners onto the public purse.
% ABSENT_VOICES: Owners whose losses are real but never reach court -- because of litigation cost, ripeness and exhaustion hurdles, or lack of counsel -- plus tenants and occupants who are affected by restrictions on land they do not own. They would argue for a broader trigger, but they are structurally outside the proceedings in which the boundary is fixed.
% DISAPPEARANCE_RATIONALE: If the physical-appropriation rule vanished overnight, either the government would face compensation exposure for ordinary regulation -- which would shrink the regulatory state dramatically -- or owners would lose the one compensation remedy that currently works reliably. Condemnation practice, infrastructure acquisition, and the lending and insurance markets that price a stable takings boundary would all reorganize around the new rule.
% FOUNDING_PROBLEM: The Fifth Amendment was adopted after the state conscripted private property for public works without paying: requisitioning, quartering, and land seizures for roads, forts, and canals were the concrete grievance, and the clause was meant to force the public to pay when it took something for its own use.
% FOUNDING_PROBLEM_CORROBORATION: Legal historians and the clause's text attest the physical-appropriation origin from outside the benefiting parties, and the adjudicating courts themselves describe the regulatory question as a later development layered onto that origin. The contest is about status, not origin: agencies and the treasury say the physical seizure problem is still the central one and regulation is a different matter, while owners' counsel, state-constitutional litigants, and some judges say the problem migrated to regulation decades ago and the old rule now protects the historical form while leaving the modern form unpaid.
narrative_ontology:disappearance_verdict(takings_clause_boundary__physical_appropriation_reading, world_rearranges).
narrative_ontology:founding_problem_status(takings_clause_boundary__physical_appropriation_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(takings_clause_boundary__physical_appropriation_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(takings_clause_boundary__physical_appropriation_reading, 'none', 1).
narrative_ontology:epsilon_provenance(takings_clause_boundary__physical_appropriation_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(takings_clause_boundary__physical_appropriation_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(takings_clause_boundary__physical_appropriation_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(takings_clause_boundary__physical_appropriation_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.62) records the uncompensated regulatory burden the boundary leaves with owners: the loss is real, concentrated on the titleholder, and not offset. Suppression (0.56) is doctrinal rather than coercive -- ripeness requirements, exhaustion, the multi-factor inquiry applied to any non-physical claim, and remedial limits mean most regulatory claims are dismissed before their merits are reached. Theater ratio (0.45) reflects that the compensation remedy for physical seizure is fully functional while the clause's public reputation as a general property shield outruns its reach under this reading. Accessibility collapse (0.55): the federal remedy is narrow, but state constitutional provisions, statutory compensation programs, political opposition, and exit from the regulated jurisdiction remain available. Resistance (0.55) is real and organized: property-rights litigants, some judges, and state-level reforms press against the boundary. The temporal series run on one shared grid (t = 0, 5, 10, 15, 20, 25, 30) so every tracked metric is authored at every point: extraction rises with the growth of the regulatory state, theater rises as the clause's reputation outruns its reach, and suppression requirement rises as the doctrinal filters hardened. Fixing cost is prohibitive because the alternative -- full compensation for value-diminishing regulation -- implies fiscal exposure on the scale of the entire regulatory apparatus, far beyond what any fixer would willingly bear.
 *
 * PERSPECTIVAL GAP:
 *   From the agency and treasury seats the boundary looks like ordinary constitutional allocation: a sovereign must be able to regulate harms and nuisances, and the clause guarantees payment only when the state actually takes something. From the owner seat the same boundary looks like a subsidy: the state chooses between seizing and regulating, and that choice determines whether the owner is paid for the same lost value. Owners who are physically dispossessed sit closest to even, because they receive a price; owners whose value is regulated away sit furthest, because they receive nothing. Courts see both framings in sequence and have never settled between them.
 *
 * DIRECTIONALITY LOGIC:
 *   The declared beneficiaries are the seats that collect or save: regulatory agencies (latitude without budget constraint), the treasury (compensation not paid), and the public that receives the regulation's benefits. Their relationship to the constraint sits near the beneficiary end. The declared victims are the titleholders who bear the loss: moderate owners with constrained exit, and small owners trapped by an illiquid asset and the cost of litigation; their relationship sits near the target end. Physically dispossessed owners are deliberately not listed as victims -- the compensation rule puts them near the midpoint, since they lose the asset and receive its price. No directionality overrides are declared because the structural derivation already separates these seats through declared position and exit options.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding mandate was to stop the state from conscripting property for public works without paying, and that mandate is still live for physical seizures, where the remedy still works. The contested question is whether the boundary has become a mandate that outlives its function: if the dominant contemporary form of governmental property loss is regulatory rather than physical, then a rule keyed to appropriation protects the historical form of the problem and leaves the modern form to the owner. The classification should not be read as pure extraction, though: nuisance prevention and the coordination value of the police power are genuine, and a rule requiring compensation for every value-reducing regulation would make ordinary governance impossible. The hybrid character lies exactly there -- the same structure that coordinates (predictable trigger, stable expectations, workable regulation) transfers cost onto a class of owners who have no seat in the decision.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_under_determination,
    'Which reading of the takings boundary is operative, given that the same text supports a physical-only trigger, a categorical per se package, and an ad hoc ''too far'' inquiry?',
    'Doctrinal provenance: identify which reading the adjudicating authority actually applies, cross-checked against the victim set each reading generates (physical-only: narrow; categorical: medium; regulatory: broad).',
    'The victim set and the burden borne by owners change materially across readings; under the regulatory reading the same government seats move toward the target end and owners move toward symmetry.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_under_determination, conceptual, 'The kernel is contested; this story is one reading and sibling readings would relocate the boundary.').

omega_variable(
    physical_regulatory_distinction_coherence,
    'Can a physical/regulatory line be held when regulation sometimes produces the functional equivalent of appropriation -- flooding, forced access, exaction conditions, or use restrictions that leave no economic value?',
    'Cross-jurisdictional case comparison: whether the appropriation categories survive as the regulated owner''s remaining economic use approaches zero, or whether courts quietly extend the per se rule in functional terms.',
    'If the line cannot be held, this reading collapses into the categorical or regulatory reading in practice, and the measured burden on owners falls even though the formal rule is unchanged.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(physical_regulatory_distinction_coherence, empirical, 'Whether the physical/regulatory distinction is stable under functional equivalence.').

omega_variable(
    background_risk_allocation_legitimacy,
    'Is bearing regulatory loss a legitimate incident of ownership, priced into acquisition, or a forced subsidy from owners to regulatory beneficiaries?',
    'Normative argument plus evidence on whether regulatory risk is actually priced into land values at acquisition and whether insurance markets treat it as an incident of ownership.',
    'If the loss is neither priced nor insurable, the reading''s justification shifts from ''background risk'' to ''distributed cost of public goods,'' which changes who is properly counted as a victim.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(background_risk_allocation_legitimacy, preference, 'Whether regulatory depreciation is background risk of ownership or forced subsidy.').

omega_variable(
    compensation_measure_adequacy,
    'For the physical seizures that do trigger compensation, does fair-market-value compensation actually make the dispossessed owner whole?',
    'Comparison of awards against replacement cost, relocation expense, and owner-assessed subjective value in condemnation data.',
    'If compensation systematically understates the loss, even the near-symmetric seat is a net target, and the narrow trigger covers fewer genuinely compensated cases than it appears to.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(compensation_measure_adequacy, empirical, 'Whether the one compensated path actually compensates.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(takings_clause_boundary__physical_appropriation_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(taki_tr_t0, takings_clause_boundary__physical_appropriation_reading, theater_ratio, 0, 0.28).
narrative_ontology:measurement(taki_tr_t5, takings_clause_boundary__physical_appropriation_reading, theater_ratio, 5, 0.31).
narrative_ontology:measurement(taki_tr_t10, takings_clause_boundary__physical_appropriation_reading, theater_ratio, 10, 0.35).
narrative_ontology:measurement(taki_tr_t15, takings_clause_boundary__physical_appropriation_reading, theater_ratio, 15, 0.38).
narrative_ontology:measurement(taki_tr_t20, takings_clause_boundary__physical_appropriation_reading, theater_ratio, 20, 0.41).
narrative_ontology:measurement(taki_tr_t25, takings_clause_boundary__physical_appropriation_reading, theater_ratio, 25, 0.43).
narrative_ontology:measurement(taki_tr_t30, takings_clause_boundary__physical_appropriation_reading, theater_ratio, 30, 0.45).

% Extraction over time
narrative_ontology:measurement(taki_be_t0, takings_clause_boundary__physical_appropriation_reading, base_extractiveness, 0, 0.44).
narrative_ontology:measurement(taki_be_t5, takings_clause_boundary__physical_appropriation_reading, base_extractiveness, 5, 0.48).
narrative_ontology:measurement(taki_be_t10, takings_clause_boundary__physical_appropriation_reading, base_extractiveness, 10, 0.52).
narrative_ontology:measurement(taki_be_t15, takings_clause_boundary__physical_appropriation_reading, base_extractiveness, 15, 0.55).
narrative_ontology:measurement(taki_be_t20, takings_clause_boundary__physical_appropriation_reading, base_extractiveness, 20, 0.58).
narrative_ontology:measurement(taki_be_t25, takings_clause_boundary__physical_appropriation_reading, base_extractiveness, 25, 0.6).
narrative_ontology:measurement(taki_be_t30, takings_clause_boundary__physical_appropriation_reading, base_extractiveness, 30, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(taki_su_t0, takings_clause_boundary__physical_appropriation_reading, suppression_requirement, 0, 0.44).
narrative_ontology:measurement(taki_su_t5, takings_clause_boundary__physical_appropriation_reading, suppression_requirement, 5, 0.47).
narrative_ontology:measurement(taki_su_t10, takings_clause_boundary__physical_appropriation_reading, suppression_requirement, 10, 0.5).
narrative_ontology:measurement(taki_su_t15, takings_clause_boundary__physical_appropriation_reading, suppression_requirement, 15, 0.52).
narrative_ontology:measurement(taki_su_t20, takings_clause_boundary__physical_appropriation_reading, suppression_requirement, 20, 0.54).
narrative_ontology:measurement(taki_su_t25, takings_clause_boundary__physical_appropriation_reading, suppression_requirement, 25, 0.55).
narrative_ontology:measurement(taki_su_t30, takings_clause_boundary__physical_appropriation_reading, suppression_requirement, 30, 0.56).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(takings_clause_boundary__physical_appropriation_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(takings_clause_boundary__physical_appropriation_reading, takings_clause_boundary__regulatory_takings_reading).
narrative_ontology:affects_constraint(takings_clause_boundary__physical_appropriation_reading, takings_clause_boundary__categorical_takings_reading).

% DUAL FORMULATION NOTE:
% The takings kernel decomposes into three readings that differ in where the compensation trigger sits. Each is epsilon-invariant internally but carries a different epsilon, different victim sets, and different directionality for the same government seats -- so they are separate stories rather than one story with a measurement parameter. This reading is the narrowest and the historical baseline from which the other two extend; it influences the categorical reading's per se structure while directly contradicting the regulatory reading's general compensation obligation.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
