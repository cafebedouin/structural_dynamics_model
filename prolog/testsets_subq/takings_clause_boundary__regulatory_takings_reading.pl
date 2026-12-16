% ============================================================================
% CONSTRAINT STORY: takings_clause_boundary__regulatory_takings_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_takings_clause_boundary__regulatory_takings_reading, []).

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
 *   constraint_id: takings_clause_boundary__regulatory_takings_reading
 *   human_readable: Regulatory Takings Boundary (Diminution Reading)
 *   domain: constitutional_law/property_rights
 *
 * SUMMARY:
 *   The Fifth Amendment's Takings Clause has been read to require
 *   compensation not only for physical seizure but for regulation that goes
 *   too far in diminishing the value of property. This story is the
 *   regulatory_takings reading of that boundary: it accepts that severe
 *   economic diminution without any physical invasion can be a taking, and it
 *   administers that promise through the ad hoc, multifactor balancing of
 *   Penn Central. The reading expands the class of potential claimants beyond
 *   possessory owners, but the same balancing structure that expands the
 *   class keeps most of them out: the claimant must prove magnitude of loss,
 *   distinct investment-backed expectations, and a character of government
 *   action that together almost never cross the threshold. The constraint is
 *   a legal-constitutional boundary administered by courts: it coordinates
 *   the allocation of regulatory costs between owners and the public, and it
 *   extracts from the owners who bear those costs without compensation.
 *
 * KEY AGENTS:
 *   - regulating_agencies (institutional/mobile) - set the regulations, restructure to manage exposure, win most cases
 *   - public_regulatory_beneficiaries (organized/mobile) - receive non-excludable regulatory goods without paying
 *   - severely_diminished_owners (moderate/constrained) - bear the regulatory burden, mostly uncompensated
 *   - small_owners_without_litigation_capacity (powerless/trapped) - same formal claim, no practical access to the forum
 *   - compensation_pool_taxpayers (organized/constrained) - pay on the rare success, otherwise benefit from non-payment
 *   - judiciary_applying_balancing (institutional/analytical) - administer the boundary and carry its legitimacy cost
 *   - tenants_and_landless_residents (powerless/trapped) - affected by regulation but unseated in the takings inquiry
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(takings_clause_boundary__regulatory_takings_reading, 0.66).
domain_priors:suppression_score(takings_clause_boundary__regulatory_takings_reading, 0.7).
domain_priors:theater_ratio(takings_clause_boundary__regulatory_takings_reading, 0.55).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(takings_clause_boundary__regulatory_takings_reading, extractiveness, 0.66).
narrative_ontology:constraint_metric(takings_clause_boundary__regulatory_takings_reading, suppression_requirement, 0.7).
narrative_ontology:constraint_metric(takings_clause_boundary__regulatory_takings_reading, theater_ratio, 0.55).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(takings_clause_boundary__regulatory_takings_reading, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(takings_clause_boundary__regulatory_takings_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(takings_clause_boundary__regulatory_takings_reading, tangled_rope).
narrative_ontology:human_readable(takings_clause_boundary__regulatory_takings_reading, "Regulatory Takings Boundary (Diminution Reading)").
narrative_ontology:topic_domain(takings_clause_boundary__regulatory_takings_reading, "constitutional_law/property_rights").

domain_priors:requires_active_enforcement(takings_clause_boundary__regulatory_takings_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(takings_clause_boundary__regulatory_takings_reading, '06733eb1-3438-48eb-95ab-325d6d1eb866').
narrative_ontology:cs_kernel_codification('06733eb1-3438-48eb-95ab-325d6d1eb866', fixed_text).
narrative_ontology:cs_authority_grounding('06733eb1-3438-48eb-95ab-325d6d1eb866', lineage).
narrative_ontology:cs_interpretation_layer_present('06733eb1-3438-48eb-95ab-325d6d1eb866').
narrative_ontology:cs_reading_relation('06733eb1-3438-48eb-95ab-325d6d1eb866', takings_clause_boundary__physical_appropriation_reading, forecloses).
narrative_ontology:cs_reading_relation('06733eb1-3438-48eb-95ab-325d6d1eb866', takings_clause_boundary__categorical_takings_reading, coexists_with).
narrative_ontology:cs_axiom('06733eb1-3438-48eb-95ab-325d6d1eb866', foundational, nonpossessory_diminution_can_constitute_taking).
narrative_ontology:cs_axiom_status(nonpossessory_diminution_can_constitute_taking, holdable).
narrative_ontology:cs_axiom_grounding('06733eb1-3438-48eb-95ab-325d6d1eb866', nonpossessory_diminution_can_constitute_taking, deontological).
narrative_ontology:cs_axiom('06733eb1-3438-48eb-95ab-325d6d1eb866', secondary, multifactor_balancing_is_legitimate_boundary_method).
narrative_ontology:cs_axiom_status(multifactor_balancing_is_legitimate_boundary_method, holdable).
narrative_ontology:cs_axiom_grounding('06733eb1-3438-48eb-95ab-325d6d1eb866', multifactor_balancing_is_legitimate_boundary_method, conventional).
narrative_ontology:cs_reference_frame('06733eb1-3438-48eb-95ab-325d6d1eb866', holmes_diminution_principle).
narrative_ontology:cs_drift_state('06733eb1-3438-48eb-95ab-325d6d1eb866', contemporary_balancing_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('06733eb1-3438-48eb-95ab-325d6d1eb866', '').
narrative_ontology:cs_kernel_id(takings_clause_boundary__regulatory_takings_reading, takings_clause_boundary).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(takings_clause_boundary__regulatory_takings_reading, regulating_agencies).
narrative_ontology:constraint_beneficiary(takings_clause_boundary__regulatory_takings_reading, public_regulatory_beneficiaries).
narrative_ontology:constraint_victim(takings_clause_boundary__regulatory_takings_reading, severely_diminished_owners).
narrative_ontology:constraint_victim(takings_clause_boundary__regulatory_takings_reading, small_owners_without_litigation_capacity).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(takings_clause_boundary__regulatory_takings_reading, severely_diminished_owners).
narrative_ontology:constraint_beneficiary(takings_clause_boundary__regulatory_takings_reading, compensation_pool_taxpayers).
narrative_ontology:constraint_victim(takings_clause_boundary__regulatory_takings_reading, compensation_pool_taxpayers).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Federal, state, and local bodies that impose the regulations at issue (wetland and species rules, zoning, historic preservation, permit conditions). They set the terms that diminish private value, and when compensation exposure appears they can restructure the rule, narrow its application, grant a variance, or recharacterize it as an exercise of the police power. They are repeat players in the litigation, represented at public expense, and they collect none of the diminished value themselves: what they obtain is the ability to pursue public goals without paying for the losses they impose.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__regulatory_takings_reading, regulating_agencies, agenda_setter,
    institutional, generational, mobile, national).

% Residents, downstream communities, workers, and firms that enjoy the environmental, safety, health, and aesthetic gains of the regulations. The benefit is non-excludable and spread thin: no member can be charged for it and no member controls it. They are represented in court only through the agencies, and most of the gain would disappear if compensation were routinely required.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__regulatory_takings_reading, public_regulatory_beneficiaries, beneficiary,
    organized, generational, mobile, national).

% Owners whose land or business value is substantially or almost entirely reduced by regulation without any invasion of the property. They hold a formal claim under this reading and must prove the magnitude of the loss, distinct investment-backed expectations, and the character of the government action. Most recover nothing after years of litigation; a few obtain a settlement adjustment or a remand. Their practical options are to keep litigating, absorb the loss, or sell at the regulated value.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__regulatory_takings_reading, severely_diminished_owners, payer,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(takings_clause_boundary__regulatory_takings_reading, severely_diminished_owners, beneficiary).

% Owners with the same formal claim but without the counsel, expert appraisal, or years of financing that a takings case consumes: heirs' property owners, small farmers, owners of modest homes in newly regulated districts. They usually do not file, and when they do they settle on the agency's terms. The protection exists on paper for them and is rarely reached in practice.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__regulatory_takings_reading, small_owners_without_litigation_capacity, payer,
    powerless, biographical, trapped, local).

% The general public as the source of any compensation awarded, at whichever level of government regulates. Each successful claim is paid from public funds, so the same public that receives the regulatory benefit also pays when the boundary is crossed. Because awards are rare, they mostly receive the fiscal relief of non-payment rather than bearing an actual cost.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__regulatory_takings_reading, compensation_pool_taxpayers, beneficiary,
    organized, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(takings_clause_boundary__regulatory_takings_reading, compensation_pool_taxpayers, payer).

% The federal and state courts that administer the boundary, from trial courts through the Supreme Court. They decide what counts as going too far, and their legitimacy depends on the appearance of principled and consistent adjudication rather than case-by-case result orientation. They neither pay nor collect; they carry the cost of appearing arbitrary when the test is perceived as ad hoc.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__regulatory_takings_reading, judiciary_applying_balancing, agenda_setter,
    institutional, generational, analytical, national).

% People who live in or depend on the regulated property but hold no ownership interest: tenants, farmworkers, unhoused residents of regulated districts. They receive the health and safety gains of regulation, but they have no standing to claim compensation and no seat in the balancing; their interests enter the analysis only as an undifferentiated public benefit weighing against the owner's claim.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__regulatory_takings_reading, tenants_and_landless_residents, excluded,
    powerless, biographical, trapped, local).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(takings_clause_boundary__regulatory_takings_reading, diffuse).
narrative_ontology:fixing_cost_class(takings_clause_boundary__regulatory_takings_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Allocates the incidence of regulatory costs between property owners and the public, and supplies a shared decision procedure so that government can produce public goods without bargaining with each affected owner while still preserving a floor of security against outright expropriation.
% TRANSFER_FUNCTION: Moves the cost of public regulation onto the owners of the regulated property as uncompensated diminution, and, in the rare case a claim crosses the threshold, moves money from the taxpayer pool to the winning owner.
% ABSENT_VOICES: Owners without litigation capacity would object that the protection is real only for those who can finance years of expert litigation, and non-owner residents would object that the balancing counts their gains as a generic public benefit while counting every owner loss in dollars. Neither is seated: the first is priced out of the forum, the second has no standing at all.
% DISAPPEARANCE_RATIONALE: If the compensation duty for regulatory diminution vanished, agencies could impose the whole cost of public goods on owners and the political economy of land use would shift toward heavier regulation; if it became fully compensatory, the regulatory state would contract sharply. Either way the arrangement reorganizes: claimant lawyers, agency risk-management, land values, and permit bargaining all depend on where this boundary sits.
% FOUNDING_PROBLEM: Regulation for public welfare concentrates its costs on the few owners whose property is regulated while spreading its benefits across the public. The founding problem is the Armstrong principle: to prevent the government from forcing some people alone to bear public burdens which, in all fairness, should be borne by the public as a whole.
% FOUNDING_PROBLEM_CORROBORATION: Property-rights litigants and the scholarship supporting them attest that the problem is live and unmet; state and local governments, environmental organizations, and the agencies attest that it is largely answered by a century of regulatory practice and that a broad compensation duty would make public goods impossible. No source outside the benefiting parties attests that the problem is dead: the dispute is over its status, not its existence.
narrative_ontology:disappearance_verdict(takings_clause_boundary__regulatory_takings_reading, world_rearranges).
narrative_ontology:founding_problem_status(takings_clause_boundary__regulatory_takings_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(takings_clause_boundary__regulatory_takings_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(takings_clause_boundary__regulatory_takings_reading, 'none', 1).
narrative_ontology:epsilon_provenance(takings_clause_boundary__regulatory_takings_reading, 0.66, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(takings_clause_boundary__regulatory_takings_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(takings_clause_boundary__regulatory_takings_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(takings_clause_boundary__regulatory_takings_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.66 because the arrangement places the cost of public regulation on the diminished owner while the compensation obligation almost never triggers: the reading promises more than it delivers. Suppression is 0.70 and is structural rather than violent: the owner has no alternative forum and must pass procedural gatekeeping (ripeness, exhaustion, finality) before the merits, and the measurement series tracks that enforcement capacity rising from the late 1970s to the 2000s and plateauing after the standing reforms. Theater ratio is 0.55: the multifactor test is widely criticized as performative, with the factors recited after the outcome is fixed by the government's characterization of its own action. Accessibility collapse is 0.60: once the doctrine is understood, a plain compensation claim collapses into the balancing framework, but political, legislative, and market alternatives persist. Resistance is 0.55, reflecting active property-rights litigation and legislative reform on one side and the agencies and regulatory beneficiaries on the other. All three tracked metrics are authored on one shared six-point grid so that no metric's end state is substituted into an earlier time point.
 *
 * PERSPECTIVAL GAP:
 *   From the severely diminished owner's seat the constraint computes as extraction: the burden of public goods is borne alone and the remedy is administered by the same institution that imposed the burden. From the agency's seat the same structure computes as coordination: it permits public goods to be produced without holdout or per-owner bargaining. From the taxpayer's seat it is nearly symmetric: the public receives the benefit and pays only rarely. The engine computes these divergences from the structural data; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are the regulating agencies, which achieve public goals without paying for the losses they impose, and the public regulatory beneficiaries, who receive non-excludable goods; both sit near the beneficiary end. The victims are the severely diminished owners and the small owners without litigation capacity, who pay in foregone value; the small owners sit nearer the target end because their exit is trapped rather than constrained. The taxpayer pool is dual: it benefits when claims fail and pays when they succeed, so it sits nearer symmetric. Tenants are excluded rather than coordinated: their gains have no seat in the analysis.
 *
 * MANDATROPHY ANALYSIS:
 *   The doctrine's mandate may have outlived its conditions: the regulatory state now produces goods that could not be compensated case by case, and the balancing test persists partly because any clear rule would force an explicit redistribution. The story claims tangled rope rather than snare because a genuine coordination function remains: the alternative to a boundary rule is either no regulation or per-owner bargaining, and the doctrine preserves a real floor against total elimination. It is not claimed as rope because the extraction is asymmetric and requires active enforcement by courts. The R5 interview is authored as contested rather than dead: declaring the founding problem dead while the disappearance verdict is world_rearranges would trip the capture/zombie mismatch, and that charge is genuinely disputed here rather than settled either way. The receipt surface is a separate fact: gains are diffuse and the cost of fixing is prohibitive, which is a piton-shaped receipt cell even though the structure is not a piton, because two organized coalitions, not inertia, hold the doctrine in place.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_identity,
    'Where does the takings boundary fall: at physical invasion (physical_appropriation_reading), at categorical per se rules plus balancing (categorical_takings_reading), or at ''too far'' diminution alone (this reading)?',
    'Doctrinal comparison holding facts fixed across the sibling readings: which boundary rule changes the outcome, in which cases, and for which owners.',
    'If the kernel resolves toward the physical reading, the victim set contracts to possessory owners and extractiveness falls; if it resolves toward this reading, the victim set expands to all severely diminished owners and the compensation duty grows.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(kernel_reading_identity, conceptual, 'Kernel contest: the location of the takings boundary among three readings.').

omega_variable(
    diminution_threshold,
    'What magnitude of economic diminution actually counts as going too far?',
    'Empirical coding of regulatory takings decisions by diminution magnitude, property type, and outcome, compared against compensation actually awarded.',
    'If the operative threshold is effectively total wipeout, this reading collapses into the categorical reading; if it is lower, the reading is genuinely distinct and more protective than it currently operates.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(diminution_threshold, empirical, 'The operative threshold for ''too far'' diminution.').

omega_variable(
    balancing_test_function,
    'Does the ad hoc balancing test provide genuine guidance, or does it rationalize outcomes chosen on other grounds?',
    'Prediction studies: whether the recited factors predict outcomes better than the government''s own characterization of its action; post-hoc factor coding of decided cases.',
    'If performative, theater_ratio rises and the coordination function is thinner than claimed; if genuine, the extraction measure overstates the doctrine''s asymmetry.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(balancing_test_function, empirical, 'Whether the multifactor balancing test does the work it claims.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(takings_clause_boundary__regulatory_takings_reading, 0, 50).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(taki_tr_t0, takings_clause_boundary__regulatory_takings_reading, theater_ratio, 0, 0.4).
narrative_ontology:measurement_basis(taki_tr_t0, observed).
narrative_ontology:measurement(taki_tr_t10, takings_clause_boundary__regulatory_takings_reading, theater_ratio, 10, 0.44).
narrative_ontology:measurement_basis(taki_tr_t10, observed).
narrative_ontology:measurement(taki_tr_t20, takings_clause_boundary__regulatory_takings_reading, theater_ratio, 20, 0.48).
narrative_ontology:measurement_basis(taki_tr_t20, observed).
narrative_ontology:measurement(taki_tr_t30, takings_clause_boundary__regulatory_takings_reading, theater_ratio, 30, 0.5).
narrative_ontology:measurement_basis(taki_tr_t30, observed).
narrative_ontology:measurement(taki_tr_t40, takings_clause_boundary__regulatory_takings_reading, theater_ratio, 40, 0.53).
narrative_ontology:measurement_basis(taki_tr_t40, observed).
narrative_ontology:measurement(taki_tr_t50, takings_clause_boundary__regulatory_takings_reading, theater_ratio, 50, 0.55).
narrative_ontology:measurement_basis(taki_tr_t50, projected).

% Extraction over time
narrative_ontology:measurement(taki_be_t0, takings_clause_boundary__regulatory_takings_reading, base_extractiveness, 0, 0.58).
narrative_ontology:measurement_basis(taki_be_t0, observed).
narrative_ontology:measurement(taki_be_t10, takings_clause_boundary__regulatory_takings_reading, base_extractiveness, 10, 0.62).
narrative_ontology:measurement_basis(taki_be_t10, observed).
narrative_ontology:measurement(taki_be_t20, takings_clause_boundary__regulatory_takings_reading, base_extractiveness, 20, 0.58).
narrative_ontology:measurement_basis(taki_be_t20, observed).
narrative_ontology:measurement(taki_be_t30, takings_clause_boundary__regulatory_takings_reading, base_extractiveness, 30, 0.63).
narrative_ontology:measurement_basis(taki_be_t30, observed).
narrative_ontology:measurement(taki_be_t40, takings_clause_boundary__regulatory_takings_reading, base_extractiveness, 40, 0.65).
narrative_ontology:measurement_basis(taki_be_t40, observed).
narrative_ontology:measurement(taki_be_t50, takings_clause_boundary__regulatory_takings_reading, base_extractiveness, 50, 0.66).
narrative_ontology:measurement_basis(taki_be_t50, projected).

% Suppression requirement over time
narrative_ontology:measurement(taki_su_t0, takings_clause_boundary__regulatory_takings_reading, suppression_requirement, 0, 0.55).
narrative_ontology:measurement_basis(taki_su_t0, observed).
narrative_ontology:measurement(taki_su_t10, takings_clause_boundary__regulatory_takings_reading, suppression_requirement, 10, 0.62).
narrative_ontology:measurement_basis(taki_su_t10, observed).
narrative_ontology:measurement(taki_su_t20, takings_clause_boundary__regulatory_takings_reading, suppression_requirement, 20, 0.68).
narrative_ontology:measurement_basis(taki_su_t20, observed).
narrative_ontology:measurement(taki_su_t30, takings_clause_boundary__regulatory_takings_reading, suppression_requirement, 30, 0.72).
narrative_ontology:measurement_basis(taki_su_t30, observed).
narrative_ontology:measurement(taki_su_t40, takings_clause_boundary__regulatory_takings_reading, suppression_requirement, 40, 0.71).
narrative_ontology:measurement_basis(taki_su_t40, observed).
narrative_ontology:measurement(taki_su_t50, takings_clause_boundary__regulatory_takings_reading, suppression_requirement, 50, 0.7).
narrative_ontology:measurement_basis(taki_su_t50, projected).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(takings_clause_boundary__regulatory_takings_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(takings_clause_boundary__regulatory_takings_reading, takings_clause_boundary__physical_appropriation_reading).
narrative_ontology:affects_constraint(takings_clause_boundary__regulatory_takings_reading, takings_clause_boundary__categorical_takings_reading).

% DUAL FORMULATION NOTE:
% The takings_clause_boundary kernel is decomposed into three readings (physical_appropriation, categorical_takings, regulatory_takings). They share the same constitutional text and the same compensation question but differ in where the boundary falls, and therefore in victim set and extractiveness. This story is the regulatory_takings reading; a doctrinal move in any one reading changes the operating environment of the others.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
