% ============================================================================
% CONSTRAINT STORY: irc_469_material_participation_kernel__strategic_shelter_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_irc_469_material_participation_kernel__strategic_shelter_reading, []).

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
 *   constraint_id: irc_469_material_participation_kernel__strategic_shelter_reading
 *   human_readable: IRC Â§469 Material Participation Gateway (strategic shelter reading)
 *   domain: tax law / real estate investment / regulatory interpretation
 *
 * SUMMARY:
 *   IRC Â§469 disallows losses from passive activities against wages and
 *   portfolio income unless the taxpayer materially participates. The tests
 *   of Â§1.469-5T are satisfiable by several routes â 500 hours, 100 hours
 *   where no one else is more involved, 'substantially all' participation,
 *   aggregation of a spouse's hours â and the regulations accept
 *   'reasonable means' of proof, including reconstructed logs. Grouping
 *   elections under Â§1.469-4 let a taxpayer set what the relevant activity
 *   is, and Â§469(c)(7) lets real estate professionals with 750 hours and
 *   more than half their services in real property treat rentals as
 *   non-passive. This story is the strategic-shelter reading of that kernel:
 *   the threshold is permissive, the qualifying population is broad,
 *   compliance friction is low, and the systematic consequence is passive
 *   loss deduction as a wealth-preservation mechanism. The sibling reading,
 *   the strict gatekeeper, would require verifiable substantial personal
 *   labor against a high documentation bar. Both readings are live positions
 *   held by different parties in an ongoing institutional dispute; the engine
 *   computes the divergence from structural data, not from the claim.
 *
 * KEY AGENTS:
 *   - high_income_rental_investors: Primary beneficiary (powerful/mobile) â converts passive losses into deductions against active income
 *   - tax_planning_professionals: Secondary beneficiary (organized/mobile) â sells the documentation, elections, and defense
 *   - unadvised_small_landlords: Target (moderate/constrained) â bears compliance cost and suspended losses without the advisory capacity to clear the gateway
 *   - general_tax_base_wage_earners: Target (powerless/constrained) â bears the shifted burden and never encounters the tests directly
 *   - internal_revenue_service: Agenda setter and enforcer (institutional/constrained) â administers and examines
 *   - treasury_office_of_tax_policy: Agenda setter (institutional/constrained) â writes the tests and could narrow the evidentiary standard
 *   - congress_tax_committees: Agenda setter (institutional/constrained) â statutory author, the only seat that can change the architecture
 *   - article_i_tax_courts: Analytical observer (institutional/analytical) â adjudicates which reading prevails
 *   - limited_partners: Excluded (moderate/constrained) â statutorily presumed not to participate
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(irc_469_material_participation_kernel__strategic_shelter_reading, 0.6).
domain_priors:suppression_score(irc_469_material_participation_kernel__strategic_shelter_reading, 0.35).
domain_priors:theater_ratio(irc_469_material_participation_kernel__strategic_shelter_reading, 0.55).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(irc_469_material_participation_kernel__strategic_shelter_reading, extractiveness, 0.6).
narrative_ontology:constraint_metric(irc_469_material_participation_kernel__strategic_shelter_reading, suppression_requirement, 0.35).
narrative_ontology:constraint_metric(irc_469_material_participation_kernel__strategic_shelter_reading, theater_ratio, 0.55).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(irc_469_material_participation_kernel__strategic_shelter_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(irc_469_material_participation_kernel__strategic_shelter_reading, resistance, 0.3).

% --- Constraint claim ---
narrative_ontology:constraint_claim(irc_469_material_participation_kernel__strategic_shelter_reading, tangled_rope).
narrative_ontology:human_readable(irc_469_material_participation_kernel__strategic_shelter_reading, "IRC Â§469 Material Participation Gateway (strategic shelter reading)").
narrative_ontology:topic_domain(irc_469_material_participation_kernel__strategic_shelter_reading, "tax law / real estate investment / regulatory interpretation").

domain_priors:requires_active_enforcement(irc_469_material_participation_kernel__strategic_shelter_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(irc_469_material_participation_kernel__strategic_shelter_reading, '220394ea-f256-4159-adc4-3bad9ba4243a').
narrative_ontology:cs_kernel_codification('220394ea-f256-4159-adc4-3bad9ba4243a', fixed_text).
narrative_ontology:cs_authority_grounding('220394ea-f256-4159-adc4-3bad9ba4243a', lineage).
narrative_ontology:cs_interpretation_layer_present('220394ea-f256-4159-adc4-3bad9ba4243a').
narrative_ontology:cs_reading_relation('220394ea-f256-4159-adc4-3bad9ba4243a', irc_469_material_participation_kernel__strict_gatekeeper_reading, coexists_with).
narrative_ontology:cs_axiom('220394ea-f256-4159-adc4-3bad9ba4243a', foundational, participation_threshold_is_administrative_not_labor_verifying).
narrative_ontology:cs_axiom_status(participation_threshold_is_administrative_not_labor_verifying, holdable).
narrative_ontology:cs_axiom_grounding('220394ea-f256-4159-adc4-3bad9ba4243a', participation_threshold_is_administrative_not_labor_verifying, conventional).
narrative_ontology:cs_axiom('220394ea-f256-4159-adc4-3bad9ba4243a', secondary, grouping_elections_are_substantive_character_choices).
narrative_ontology:cs_axiom_status(grouping_elections_are_substantive_character_choices, holdable).
narrative_ontology:cs_axiom_grounding('220394ea-f256-4159-adc4-3bad9ba4243a', grouping_elections_are_substantive_character_choices, instrumental).
narrative_ontology:cs_reference_frame('220394ea-f256-4159-adc4-3bad9ba4243a', permissive_hours_based_threshold).
narrative_ontology:cs_drift_state('220394ea-f256-4159-adc4-3bad9ba4243a', contemporary_planning_maturity, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('220394ea-f256-4159-adc4-3bad9ba4243a', '').
narrative_ontology:cs_kernel_id(irc_469_material_participation_kernel__strategic_shelter_reading, irc_469_material_participation_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(irc_469_material_participation_kernel__strategic_shelter_reading, high_income_rental_investors).
narrative_ontology:constraint_beneficiary(irc_469_material_participation_kernel__strategic_shelter_reading, tax_planning_professionals).
narrative_ontology:constraint_victim(irc_469_material_participation_kernel__strategic_shelter_reading, general_tax_base_wage_earners).
narrative_ontology:constraint_victim(irc_469_material_participation_kernel__strategic_shelter_reading, unadvised_small_landlords).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Own rental real estate and other passive holdings, often through LLCs. They assemble hour logs, elect grouping, and where possible qualify as real estate professionals so that losses offset wages and portfolio income. The advisory infrastructure that produces the documentation sits inside their cost structure, and they can restructure holdings or shift investments if a position is challenged.
narrative_ontology:constraint_stakeholder(irc_469_material_participation_kernel__strategic_shelter_reading, high_income_rental_investors, beneficiary,
    powerful, biographical, mobile, national).

% CPA and tax attorney firms that design participation documentation, grouping elections, cost segregation studies, and real estate professional elections. They collect fees for designing and defending positions whether or not the shelter is sustained, and their product is the evidentiary record itself.
narrative_ontology:constraint_stakeholder(irc_469_material_participation_kernel__strategic_shelter_reading, tax_planning_professionals, beneficiary,
    organized, biographical, mobile, national).

% Own one or two rental units and do the maintenance and management themselves. They lack contemporaneous records, entity structure, and advisory capacity, so their losses are suspended under the passive loss rules: the documentation burden is real while their access to the participation gateway is thin. The active-participation allowance phases out as income rises, and they cannot readily produce the logs an examination would demand.
narrative_ontology:constraint_stakeholder(irc_469_material_participation_kernel__strategic_shelter_reading, unadvised_small_landlords, payer,
    moderate, biographical, constrained, local).

% Earn wages and salaries that are fully taxable. They finance the revenue deferred by passive loss deductions through higher effective rates or public borrowing, and they never encounter the participation tests directly. They are not represented in rulemaking except through diffuse electoral channels.
narrative_ontology:constraint_stakeholder(irc_469_material_participation_kernel__strategic_shelter_reading, general_tax_base_wage_earners, payer,
    powerless, generational, constrained, national).

% Examines returns and challenges participation claims, demands substantiation, and litigates the reasonable-means standard. Its capacity determines whether the permissive reading is actually policed. It administers the statute and collects nothing from the shelter.
narrative_ontology:constraint_stakeholder(irc_469_material_participation_kernel__strategic_shelter_reading, internal_revenue_service, agenda_setter,
    institutional, generational, constrained, national).

% Drafts and revises the regulations defining the participation tests, grouping, and the real estate professional election. It could narrow the evidentiary standard without new legislation, but its rulemaking must survive comment, industry contest, and litigation.
narrative_ontology:constraint_stakeholder(irc_469_material_participation_kernel__strategic_shelter_reading, treasury_office_of_tax_policy, agenda_setter,
    institutional, generational, constrained, national).

% Wrote the passive loss rules and could amend them. Members weigh the real estate lobby, revenue estimates, and the diffuse tax base; statutory change is the only route to altering the foundational architecture, and any change must be scored for revenue.
narrative_ontology:constraint_stakeholder(irc_469_material_participation_kernel__strategic_shelter_reading, congress_tax_committees, agenda_setter,
    institutional, generational, constrained, national).

% Adjudicate whether reconstructed hours count, whether grouping was valid, and whether a real estate professional election is bona fide. Their opinions determine which reading prevails in practice, but they see only the cases the Service chooses to bring.
narrative_ontology:constraint_stakeholder(irc_469_material_participation_kernel__strategic_shelter_reading, article_i_tax_courts, observer,
    institutional, generational, analytical, national).

% Invest capital in partnerships but are statutorily presumed not to materially participate. They would argue their work is real, but the presumption keeps them outside the permissive gateway unless they fit an exception.
narrative_ontology:constraint_stakeholder(irc_469_material_participation_kernel__strategic_shelter_reading, limited_partners, excluded,
    moderate, biographical, constrained, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(irc_469_material_participation_kernel__strategic_shelter_reading, high_income_rental_investors).
narrative_ontology:fixing_cost_class(irc_469_material_participation_kernel__strategic_shelter_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Defines a shared, administrable boundary between passive and active income so that losses from investments a taxpayer does not work in cannot indiscriminately offset wages, and defines what counts as working in an activity so taxpayer and Service can apply the same test.
% TRANSFER_FUNCTION: Moves tax liability: passive losses, including depreciation, are released against non-passive income for taxpayers who can document participation, while the deferred tax is carried by the general revenue base and recaptured, if at all, on disposition; advisory fees move from investors to tax professionals.
% ABSENT_VOICES: Tenants whose rent funds the sheltered income, wage earners with no capital to shelter, limited partners statutorily presumed passive, and future taxpayers inheriting deferred depreciation. They are absent from the rulemaking conversation, which is organized around the advisory industry and real estate interests.
% DISAPPEARANCE_RATIONALE: Removing the material participation gateway would restore broad loss offset against wages, reprice rental real estate on an after-tax basis, eliminate a large advisory practice area, and force Congress to reenact some limitation almost immediately. The rental housing market and the planning industry would both reorganize, so the world does not continue unchanged.
% FOUNDING_PROBLEM: Before 1986, investors deducted losses from passive ventures against salaries, so the income tax base paid for tax-driven rather than productive investment.
% FOUNDING_PROBLEM_CORROBORATION: The Service and Congress attest that the problem is live and that the participation tests are the guardrail. The strategic-shelter reading is corroborated from outside the benefiting parties by revenue-estimate analysis of passive losses, published Tax Court opinions applying Â§1.469-5T(f)(4) to reconstructed logs, studies of the real estate professional election, and the Service's own compliance guidance. No party outside the beneficiary set attests that the permissive reading is a coordination success rather than a shelter.
narrative_ontology:disappearance_verdict(irc_469_material_participation_kernel__strategic_shelter_reading, world_rearranges).
narrative_ontology:founding_problem_status(irc_469_material_participation_kernel__strategic_shelter_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(irc_469_material_participation_kernel__strategic_shelter_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(irc_469_material_participation_kernel__strategic_shelter_reading, 'none', 1).
narrative_ontology:epsilon_provenance(irc_469_material_participation_kernel__strategic_shelter_reading, 0.6, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(irc_469_material_participation_kernel__strategic_shelter_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(irc_469_material_participation_kernel__strategic_shelter_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(irc_469_material_participation_kernel__strategic_shelter_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.60: the arrangement moves real value from the general revenue base to capital owners while retaining a genuine coordination core, since the passive/active boundary is not arbitrary. Suppression is 0.35: the enforcement apparatus is real (examinations, substantiation, the limited-partner presumption, the phased-out allowance) but thin relative to the planning surface, and the governed taxpayer's dominant experience is a documentation burden rather than an obstacle. Theater is 0.55: reconstructed hour logs, grouping elections that relabel, and 'substantially all' arguments are performative records of participation rather than measures of it. Accessibility collapse is 0.45: the rule is compulsory, but there are several structuring routes around it. Resistance is 0.30: the governed taxpayer mostly wants the constraint permissive, so sustained resistance comes from the Service and from courts. The interval 0â30 is a normalized span from the regulations' effective operation to the contemporary period, and every metric is authored on ONE shared six-point grid so no metric is sampled at a time point another metric omits. Extraction rises as planning technique matures while the suppressive requirement declines; the series endpoints equal the base_properties scalars.
 *
 * PERSPECTIVAL GAP:
 *   From the investor's seat the test is a checklist the advisory infrastructure satisfies; from the Service's seat the same test is an evidentiary standard it cannot verify without an examination; from the small landlord's seat it is a documentation wall; from the wage earner's seat it is invisible and yet borne; from the limited partner's seat it is a door that is closed by presumption rather than by fact. The engine computes these per-seat classifications from power, exit, and role; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Investors and the advisory industry are declared beneficiaries, so their directionality sits near the beneficiary end: the constraint subsidizes them. Wage earners and unadvised small landlords are declared victims, so their directionality sits toward the target end: they bear the shifted burden and the compliance cost. The Service, Treasury, Congress, and the courts administer rather than collect and sit nearer the symmetric middle; limited partners are excluded from the gateway rather than extracted from or subsidized by it. No directionality overrides are authored, because the beneficiary/victim declarations plus exit options already produce the correct ordering.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding function of Â§469 was to stop losses from passive ventures erasing wages. Under this reading the gateway meant to distinguish genuine participation from mere investment has become a document-production ritual: the tests can be satisfied by aggregation, election, and reconstruction rather than by verified labor. That is mandatrophy in the participation tests specifically. It is not a full piton classification, because the arrangement still coordinates something real (the passive/active boundary) and because beneficiaries profit enough to maintain it while the Service still enforces enough to keep it from becoming a nullity. Treating it as a pure snare would overstate extraction and miss the coordination still performed for wage earners; treating it as a pure rope would miss the asymmetric benefit. Tangled rope keeps both facts.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement between this reading and the strict-gatekeeper sibling located structurally?',
    'Compare the two readings as separate constraints on the same kernel: the sibling narrows the qualifying population by raising the evidentiary bar for hours, while this reading keeps the population broad by accepting reconstructed records and grouping elections. Locate the divergence at Â§1.469-5T(f)(4) (reasonable means of proof) and at Â§1.469-4 (grouping).',
    'If the sibling reading were adopted, measured extraction would fall for the sheltered class and rise as compliance cost for small landlords, and the beneficiary set would narrow to taxpayers who keep contemporaneous records.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Committer structure: this story is one reading of the Â§469 material participation kernel, and the disagreement is located at the evidentiary standard.').

omega_variable(
    hour_evidence_verifiability,
    'What share of qualifying hours are contemporaneously recorded rather than reconstructed after the return is filed?',
    'Audit samples plus published Tax Court opinions applying the reasonable-means standard; compare accepted and rejected logs across cases.',
    'If most hours are reconstructed, the permissive reading rests on an evidentiary convention rather than on verified labor, and the strict reading''s demand for verifiable substantial labor would reclassify many taxpayers.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(hour_evidence_verifiability, empirical, 'Whether broad qualification is produced by real labor or by the standard of proof.').

omega_variable(
    grouping_election_substance,
    'Do grouping elections change the economic substance of a taxpayer''s activities or only their labels for participation purposes?',
    'Compare pre- and post-grouping participation percentages against the underlying labor actually performed; examine whether grouping is ever used to manufacture participation that would not exist otherwise.',
    'If grouping is purely nominal, the shelter is an artifact of regulatory permission rather than of genuine participation, and the strategic-shelter reading is strengthened against the gatekeeper reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(grouping_election_substance, empirical, 'Whether grouping elections reflect real activity boundaries or relabeling.').

omega_variable(
    passive_loss_incidence,
    'Who ultimately bears the burden of the tax deferred or eliminated by passive loss deductions?',
    'Distributional incidence analysis using revenue estimates: compare the rate classes of shelter users against those financing the deferred revenue, and track recapture on disposition.',
    'If the burden falls on wage earners and future taxpayers, the extraction component of the tangled-rope classification is confirmed; if the deductions are largely recaptured on sale, the extraction is deferral rather than exclusion and Îµ should be revised downward.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(passive_loss_incidence, empirical, 'Whether the shelter is exclusion or deferral, and who pays for it.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(irc_469_material_participation_kernel__strategic_shelter_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(irc__tr_t0, irc_469_material_participation_kernel__strategic_shelter_reading, theater_ratio, 0, 0.3).
narrative_ontology:measurement(irc__tr_t6, irc_469_material_participation_kernel__strategic_shelter_reading, theater_ratio, 6, 0.35).
narrative_ontology:measurement(irc__tr_t12, irc_469_material_participation_kernel__strategic_shelter_reading, theater_ratio, 12, 0.42).
narrative_ontology:measurement(irc__tr_t18, irc_469_material_participation_kernel__strategic_shelter_reading, theater_ratio, 18, 0.48).
narrative_ontology:measurement(irc__tr_t24, irc_469_material_participation_kernel__strategic_shelter_reading, theater_ratio, 24, 0.52).
narrative_ontology:measurement(irc__tr_t30, irc_469_material_participation_kernel__strategic_shelter_reading, theater_ratio, 30, 0.55).

% Extraction over time
narrative_ontology:measurement(irc__be_t0, irc_469_material_participation_kernel__strategic_shelter_reading, base_extractiveness, 0, 0.38).
narrative_ontology:measurement(irc__be_t6, irc_469_material_participation_kernel__strategic_shelter_reading, base_extractiveness, 6, 0.44).
narrative_ontology:measurement(irc__be_t12, irc_469_material_participation_kernel__strategic_shelter_reading, base_extractiveness, 12, 0.5).
narrative_ontology:measurement(irc__be_t18, irc_469_material_participation_kernel__strategic_shelter_reading, base_extractiveness, 18, 0.55).
narrative_ontology:measurement(irc__be_t24, irc_469_material_participation_kernel__strategic_shelter_reading, base_extractiveness, 24, 0.58).
narrative_ontology:measurement(irc__be_t30, irc_469_material_participation_kernel__strategic_shelter_reading, base_extractiveness, 30, 0.6).

% Suppression requirement over time
narrative_ontology:measurement(irc__su_t0, irc_469_material_participation_kernel__strategic_shelter_reading, suppression_requirement, 0, 0.58).
narrative_ontology:measurement(irc__su_t6, irc_469_material_participation_kernel__strategic_shelter_reading, suppression_requirement, 6, 0.52).
narrative_ontology:measurement(irc__su_t12, irc_469_material_participation_kernel__strategic_shelter_reading, suppression_requirement, 12, 0.46).
narrative_ontology:measurement(irc__su_t18, irc_469_material_participation_kernel__strategic_shelter_reading, suppression_requirement, 18, 0.4).
narrative_ontology:measurement(irc__su_t24, irc_469_material_participation_kernel__strategic_shelter_reading, suppression_requirement, 24, 0.36).
narrative_ontology:measurement(irc__su_t30, irc_469_material_participation_kernel__strategic_shelter_reading, suppression_requirement, 30, 0.35).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(irc_469_material_participation_kernel__strategic_shelter_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(irc_469_material_participation_kernel__strategic_shelter_reading, irc_469_material_participation_kernel__strict_gatekeeper_reading).

% DUAL FORMULATION NOTE:
% This story and irc_469_material_participation_kernel__strict_gatekeeper_reading are two readings of one kernel (IRC Â§469 material participation). The permissive reading accepts reconstructed hours and grouping elections, producing broad qualification and low friction; the strict reading demands verifiable substantial labor, producing narrow qualification and high documentation cost. They are modeled as separate constraints with separate Îµ because the standing arrangement each describes differs, not because one arrangement is observed two ways.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
