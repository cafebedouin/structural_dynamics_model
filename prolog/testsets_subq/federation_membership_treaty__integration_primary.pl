% ============================================================================
% CONSTRAINT STORY: federation_membership_treaty__integration_primary
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_federation_membership_treaty__integration_primary, []).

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
 *   constraint_id: federation_membership_treaty__integration_primary
 *   human_readable: Free Movement as Constitutive of the Single Market (Integration-Primary Reading)
 *   domain: political_economy/federalism/migration
 *
 * SUMMARY:
 *   This is the integration_primary reading of the
 *   federation_membership_treaty kernel: the treaty's four freedoms are
 *   indivisible, worker mobility is constitutive of the single market rather
 *   than a concession to it, and national restrictions are presumptively
 *   illegitimate unless narrowly justified. The story's interval spans the
 *   union-citizenship era (0 to 30), during which mobility rose sharply with
 *   enlargement, the court's doctrine hardened, and political resistance to
 *   it also grew. The claimed type is tangled_rope: a genuine
 *   matching-and-portability coordination function operates through the same
 *   structure that transfers regulatory authority away from member states and
 *   concentrates adjustment costs on local labor markets and welfare
 *   administrations.
 *
 * KEY AGENTS:
 *   - court_of_justice_of_the_eu: agenda setter (institutional/arbitrage) â sets the justification standard and can strike or accept restrictions
 *   - european_commission: agenda setter (institutional/mobile) â enforcement, coordination regulations, fund transfers
 *   - mobile_workers: beneficiary (moderate/mobile) â hold the right and capture the wage differential
 *   - employers_in_receiving_sectors: beneficiary (organized/mobile) â capture labor-supply flexibility and wage-setting gains
 *   - sending_region_households: beneficiary and payer (powerless/constrained) â remittances against depopulation
 *   - local_low_wage_labor_markets: payer (moderate/constrained) â wage and housing pressure
 *   - welfare_systems_receiving_regions: payer (institutional/constrained) â concentrated fiscal and administrative burdens
 *   - non_mobile_workers_periphery: payer (powerless/trapped) â service contraction without any mobility benefit
 *   - member_state_labor_authorities: payer (institutional/constrained) â lose regulatory discretion to proportionality review
 *   - third_country_nationals: excluded (powerless/trapped) â bounded outside the mobility regime
 *   - migration_economists: observer (analytical/analytical) â measure incidence, no decision authority
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(federation_membership_treaty__integration_primary, 0.52).
domain_priors:suppression_score(federation_membership_treaty__integration_primary, 0.78).
domain_priors:theater_ratio(federation_membership_treaty__integration_primary, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(federation_membership_treaty__integration_primary, extractiveness, 0.52).
narrative_ontology:constraint_metric(federation_membership_treaty__integration_primary, suppression_requirement, 0.78).
narrative_ontology:constraint_metric(federation_membership_treaty__integration_primary, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(federation_membership_treaty__integration_primary, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(federation_membership_treaty__integration_primary, resistance, 0.62).

% --- Constraint claim ---
narrative_ontology:constraint_claim(federation_membership_treaty__integration_primary, tangled_rope).
narrative_ontology:human_readable(federation_membership_treaty__integration_primary, "Free Movement as Constitutive of the Single Market (Integration-Primary Reading)").
narrative_ontology:topic_domain(federation_membership_treaty__integration_primary, "political_economy/federalism/migration").

domain_priors:requires_active_enforcement(federation_membership_treaty__integration_primary).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(federation_membership_treaty__integration_primary, '2ca35293-ed3b-469b-9bb7-336ebbf6ad3f').
narrative_ontology:cs_kernel_codification('2ca35293-ed3b-469b-9bb7-336ebbf6ad3f', fixed_text).
narrative_ontology:cs_authority_grounding('2ca35293-ed3b-469b-9bb7-336ebbf6ad3f', lineage).
narrative_ontology:cs_interpretation_layer_present('2ca35293-ed3b-469b-9bb7-336ebbf6ad3f').
narrative_ontology:cs_reading_relation('2ca35293-ed3b-469b-9bb7-336ebbf6ad3f', federation_membership_treaty__sovereignty_primary, coexists_with).
narrative_ontology:cs_reading_relation('2ca35293-ed3b-469b-9bb7-336ebbf6ad3f', federation_membership_treaty__subsidiarity_balance, influences).
narrative_ontology:cs_axiom('2ca35293-ed3b-469b-9bb7-336ebbf6ad3f', foundational, mobility_right_fundamental_not_derivative).
narrative_ontology:cs_axiom_status(mobility_right_fundamental_not_derivative, holdable).
narrative_ontology:cs_axiom_grounding('2ca35293-ed3b-469b-9bb7-336ebbf6ad3f', mobility_right_fundamental_not_derivative, deontological).
narrative_ontology:cs_axiom('2ca35293-ed3b-469b-9bb7-336ebbf6ad3f', foundational, restriction_justification_burden_on_member_state).
narrative_ontology:cs_axiom_status(restriction_justification_burden_on_member_state, holdable).
narrative_ontology:cs_axiom_grounding('2ca35293-ed3b-469b-9bb7-336ebbf6ad3f', restriction_justification_burden_on_member_state, conventional).
narrative_ontology:cs_axiom('2ca35293-ed3b-469b-9bb7-336ebbf6ad3f', secondary, factor_mobility_constitutive_of_market_integration).
narrative_ontology:cs_axiom_status(factor_mobility_constitutive_of_market_integration, holdable).
narrative_ontology:cs_axiom_grounding('2ca35293-ed3b-469b-9bb7-336ebbf6ad3f', factor_mobility_constitutive_of_market_integration, instrumental).
narrative_ontology:cs_reference_frame('2ca35293-ed3b-469b-9bb7-336ebbf6ad3f', indivisible_four_freedoms).
narrative_ontology:cs_drift_state('2ca35293-ed3b-469b-9bb7-336ebbf6ad3f', contemporary_politicization_era, gap(repudiation_pressure, substantial, true)).
narrative_ontology:cs_created_at('2ca35293-ed3b-469b-9bb7-336ebbf6ad3f', '').
narrative_ontology:cs_kernel_id(federation_membership_treaty__integration_primary, federation_membership_treaty).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(federation_membership_treaty__integration_primary, mobile_workers).
narrative_ontology:constraint_beneficiary(federation_membership_treaty__integration_primary, employers_in_receiving_sectors).
narrative_ontology:constraint_beneficiary(federation_membership_treaty__integration_primary, sending_region_households).
narrative_ontology:constraint_victim(federation_membership_treaty__integration_primary, local_low_wage_labor_markets).
narrative_ontology:constraint_victim(federation_membership_treaty__integration_primary, welfare_systems_receiving_regions).
narrative_ontology:constraint_victim(federation_membership_treaty__integration_primary, non_mobile_workers_periphery).
narrative_ontology:constraint_victim(federation_membership_treaty__integration_primary, member_state_labor_authorities).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(federation_membership_treaty__integration_primary, sending_region_households).
narrative_ontology:constraint_vindicates(federation_membership_treaty__integration_primary, indivisible_four_freedoms_doctrine).
narrative_ontology:constraint_vindicates(federation_membership_treaty__integration_primary, direct_effect_of_mobility_rights).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Interprets the treaty articles on worker mobility and citizenship and decides whether a member state's restriction is narrowly justified. Its rulings set the burden of proof national measures must meet, and its doctrine of direct effect lets individuals invoke the freedom against their own state in national courts. It can strike a measure down, accept it with conditions, or abstain and leave the question to the political branches.
narrative_ontology:constraint_stakeholder(federation_membership_treaty__integration_primary, court_of_justice_of_the_eu, agenda_setter,
    institutional, generational, arbitrage, continental).

% Investigates complaints from individuals and member states, opens infringement proceedings, and can refer cases to the court. It drafts the coordination regulations on social security and posted work, runs the union-wide job-matching network, and administers structural funds that partly offset adjustment costs in sending regions. It chooses which national restrictions to challenge and which to tolerate.
narrative_ontology:constraint_stakeholder(federation_membership_treaty__integration_primary, european_commission, agenda_setter,
    institutional, generational, mobile, continental).

% Move between member states to take up employment, carrying pension and benefit entitlements with them. They gain access to a much larger labor market and often to higher wages than at home; they also pay housing costs in receiving areas and face language and credential barriers. They can invoke the freedom directly in national courts, but their legal position depends on continued employment status and on how the court defines worker.
narrative_ontology:constraint_stakeholder(federation_membership_treaty__integration_primary, mobile_workers, beneficiary,
    moderate, biographical, mobile, continental).

% Recruit from a union-wide labor pool without visa sponsorship or work permits, which lowers hiring costs and strengthens their bargaining position relative to local workers. They support the freedom publicly, lobby against restrictions, and would adapt to bilateral permit schemes if it narrowed. Their interest is labor-supply flexibility rather than mobility as such.
narrative_ontology:constraint_stakeholder(federation_membership_treaty__integration_primary, employers_in_receiving_sectors, beneficiary,
    organized, biographical, mobile, continental).

% Receive remittances and savings from relatives working abroad and rely on cross-border aggregation for pensions and family benefits. They also lose working-age relatives and face care gaps left by emigration. Their stake is household income weighed against local depopulation, and they rarely appear as a party in litigation.
narrative_ontology:constraint_stakeholder(federation_membership_treaty__integration_primary, sending_region_households, beneficiary,
    powerless, biographical, constrained, regional).
narrative_ontology:stakeholder_secondary_role(federation_membership_treaty__integration_primary, sending_region_households, payer).

% Compete with newly arrived workers in construction, hospitality, agriculture, logistics, and care. Wages in exposed occupational segments rise more slowly and housing costs in receiving municipalities rise faster than local wages. Their position surfaces mainly through municipal housing and school-budget pressure rather than through litigation.
narrative_ontology:constraint_stakeholder(federation_membership_treaty__integration_primary, local_low_wage_labor_markets, payer,
    moderate, biographical, constrained, regional).

% Administer unemployment, housing, child, and health benefits to all residents under nondiscrimination rules that constrain residence requirements. They absorb concentrated administrative and fiscal burdens in high-inflow municipalities even where national net contributions are positive. They must justify any restriction against proportionality review, and they lobby for emergency brakes and minimum-contribution conditions.
narrative_ontology:constraint_stakeholder(federation_membership_treaty__integration_primary, welfare_systems_receiving_regions, payer,
    institutional, generational, constrained, regional).

% Stay in regions that lose young and skilled workers. They see local services shrink and family networks thin, without facing direct competition from arrivals. Their interests are represented in the aggregate only as their governments' positions, and they have no practical route to litigate or to change the regime.
narrative_ontology:constraint_stakeholder(federation_membership_treaty__integration_primary, non_mobile_workers_periphery, payer,
    powerless, biographical, trapped, regional).

% Retain formal authority over admission, wage floors, and welfare eligibility but must exercise it within non-discrimination rules and proportionality review; measures can be struck down years after adoption. They coordinate social security with other states and process residence registrations. They bear the political cost of outcomes they cannot fully control, and their ministers negotiate in the council for derogations.
narrative_ontology:constraint_stakeholder(federation_membership_treaty__integration_primary, member_state_labor_authorities, payer,
    institutional, generational, constrained, national).

% Are outside the freedom: the same movement that is a right for union citizens is subject to visas, criminalization, and detention for them. Many live and work in the union for decades without the portable rights citizens carry. They have a claim about the moral basis of a mobility regime bounded by citizenship, but no standing in the treaty structure that allocates the rights.
narrative_ontology:constraint_stakeholder(federation_membership_treaty__integration_primary, third_country_nationals, excluded,
    powerless, biographical, trapped, global).

% Measure wage, fiscal, and housing effects of mobility using natural experiments, administrative tax data, and gravity models. Their estimates diverge sharply by outcome measured, comparison group, and level of aggregation. They hold no decision authority and supply the evidence the other seats selectively cite.
narrative_ontology:constraint_stakeholder(federation_membership_treaty__integration_primary, migration_economists, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(federation_membership_treaty__integration_primary, employers_in_receiving_sectors).
narrative_ontology:fixing_cost_class(federation_membership_treaty__integration_primary, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Matches labor supply to demand across member states and makes qualifications, social security entitlements, and residence portable, replacing many bilateral regimes with one; it also disciplines nationality discrimination in access to work and benefits.
% TRANSFER_FUNCTION: Moves labor, and with it wage-setting leverage, from lower-wage to higher-wage regions; and moves regulatory competence over admission, wage floors, and welfare eligibility from member-state legislatures into proportionality review.
% ABSENT_VOICES: Third-country nationals, who face criminalization for movement union citizens exercise as a right, are outside the regime and have no standing in it. Also absent are the local workforces whose wage effects are measured only ex post. Inside the room, member-state labor ministries are present but their objections are processed as derogation requests rather than as claims about the treaty's meaning.
% DISAPPEARANCE_RATIONALE: If the freedom vanished overnight, border controls would return within days, cross-border commuters and seasonal workers would be stranded, social-security portability and pension aggregation would collapse, and millions of residents would face status changes. The single market's factor allocation would reorganize around bilateral treaties and permit schemes.
% FOUNDING_PROBLEM: Postwar European labor markets were fragmented and nationality-discriminatory: workers crossing borders lost pension and social security rights, had qualifications refused, and could be deported. The Treaty of Rome made worker mobility one of four market freedoms, as both an economic matching mechanism and a peace project entangling member states' populations.
% FOUNDING_PROBLEM_CORROBORATION: The Commission and economic historians attest the labor-matching function remains live, citing persistent vacancies in receiving states and millions of cross-border workers. Member-state governments and trade unions attest the problem has shifted, arguing the arrangement now transmits wage and housing pressure and constrains welfare policy. No party outside the benefiting set settles the question: the academic estimates of wage and fiscal incidence are themselves split.
narrative_ontology:disappearance_verdict(federation_membership_treaty__integration_primary, world_rearranges).
narrative_ontology:founding_problem_status(federation_membership_treaty__integration_primary, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(federation_membership_treaty__integration_primary, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(federation_membership_treaty__integration_primary, 'none', 1).
narrative_ontology:epsilon_provenance(federation_membership_treaty__integration_primary, 0.52, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(federation_membership_treaty__integration_primary_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(federation_membership_treaty__integration_primary, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(federation_membership_treaty__integration_primary_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.52) is moderate: portability, matching, and non-discrimination are real services, but the same regime shifts wage-setting leverage and regulatory competence. Suppression (0.78) is high because the constraint's persistence depends on national restrictions being legally unavailable by default, enforced by courts and infringement proceedings rather than by participant preference. Theater (0.30) is moderate: the proportionality test still produces outcomes, but derogation review increasingly performs justification rather than constraining it. Accessibility collapse (0.50) is middling: derogations, emergency brakes, and residence conditions remain available, though narrow. Resistance (0.62) is high and rising, driven by member-state governments, unions, and housing-strained municipalities. The measurement series run on one shared grid (0, 6, 12, 18, 24, 30) so every metric is authored at every examined point; the final values equal the base scores.
 *
 * PERSPECTIVAL GAP:
 *   From the court's seat the arrangement is a constitutional commitment being defended against backsliding. From the worker's seat it is an expandable set of opportunities with real housing and credential costs. From a receiving municipality it is an unfunded obligation arriving without consultation. From a member-state labor ministry it is a competence that has been transferred and can only be reclaimed through justification it rarely wins. From the periphery it is a drain with no compensating inflow. The engine computes these divergences from the declared structure; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Mobile workers, receiving employers, and sending households are beneficiaries: the first two capture the returns of the freedom directly, the third through remittances and pension aggregation. Local low-wage labor markets, welfare administrations, peripheral non-movers, and member-state labor authorities are the declared victims: they bear wage, fiscal, demographic, and competence costs through the same structure. Member-state authorities are the analytically hardest seat because they simultaneously administer the regime and lose discretion under it; they are authored as payers because their regulatory authority is the object the constraint suppresses.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether this is coordination with extraction riding on it (tangled_rope), pure coordination (rope), or capture (snare). The matching and portability functions are documented and would be missed if the freedom vanished, which rules out a pure-snare reading. But the wage-setting transfer and the suppression of member-state discretion are equally documented, which rules out a pure-rope reading. Two drift paths are live: if the proportionality test became fully performative while restrictions were routinely rubber-stamped, the constraint would drift toward piton; if the matching function atrophied while employers' labor-supply interest kept the regime enforced, it would drift toward snare. The declared victims are aggregate seats, not individuals, so no coalition-power reading of their position is implied.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement between the readings of federation_membership_treaty located, and how would a sibling reading change this constraint''s structure?',
    'Compare against the sibling readings. sovereignty_primary locates the disagreement at the default rule (member-state consent versus presumptive illegitimacy); it would move member-state authorities and local labor markets into the beneficiary set and make mobile workers'' rights conditional. subsidiarity_balance locates it at the proportionality test, making both sets case-dependent. No adjudication between readings is attempted in this story.',
    'If the kernel''s authoritative reading shifted to sovereignty_primary, this constraint''s beneficiary and victim sets would invert and its suppression would fall sharply. If it shifted to subsidiarity_balance, the sets would become case-dependent and effective extraction would fall without changing direction.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Location of the kernel disagreement and the structural delta of the sibling readings.').

omega_variable(
    welfare_fiscal_incidence,
    'Is the net fiscal effect of free movement on receiving welfare systems positive or negative?',
    'Administrative tax-and-benefit microdata by country and municipality, disaggregating age structure, employment rate, and benefit receipt of movers versus natives over the full interval.',
    'If net incidence is positive, welfare_systems_receiving_regions is mis-declared as a victim and the constraint''s extractiveness falls toward the rope end; if negative, the declared victim set is confirmed and extraction rises.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(welfare_fiscal_incidence, empirical, 'Whether receiving welfare systems are net payers or net beneficiaries of mobility.').

omega_variable(
    native_wage_incidence,
    'Do local low-wage workers bear measurable wage losses from mobility, or does the cost concentrate in housing rather than wages?',
    'Occupational-level wage series combined with sudden-shock natural experiments (enlargement episodes, restrictions lifted at staggered dates) and housing-price data for the same municipalities.',
    'If wage losses are negligible but housing costs are large, local_low_wage_labor_markets remains a victim through housing rather than wages, which changes the mechanism but not the classification. If both are negligible, the victim declaration weakens substantially.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(native_wage_incidence, empirical, 'Mechanism and size of the adjustment cost borne by local labor markets.').

omega_variable(
    sending_region_net_effect,
    'Do sending regions net benefit from mobility through remittances and return migration, or net lose through brain drain?',
    'Household panel data on remittance flows and return-migrant skill composition, compared against local service provision and demographic projections in the same regions.',
    'If the net is negative, sending_region_households should carry payer as primary role rather than secondary, shifting the beneficiary set. If positive, the current dual role stands.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(sending_region_net_effect, empirical, 'Net incidence of mobility on the regions that lose workers.').

omega_variable(
    third_country_boundary,
    'Is the citizenship boundary of the mobility regime a structural necessity of the federation or an arbitrary privilege that the integration reading leaves unaddressed?',
    'Normative analysis of whether the same integration logic extends to third-country nationals, plus comparison with internal mobility rights granted to long-term residents and with the federation''s external border regime.',
    'If the boundary is arbitrary, third_country_nationals moves from excluded to a victim seat with standing, raising the constraint''s extractiveness and widening the victim set beyond what the reading acknowledges.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(third_country_boundary, preference, 'Whether the external boundary of the mobility regime is defensible under the reading''s own logic.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(federation_membership_treaty__integration_primary, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(fmt_integration_tr_t0, federation_membership_treaty__integration_primary, theater_ratio, 0, 0.16).
narrative_ontology:measurement(fmt_integration_tr_t6, federation_membership_treaty__integration_primary, theater_ratio, 6, 0.18).
narrative_ontology:measurement(fmt_integration_tr_t12, federation_membership_treaty__integration_primary, theater_ratio, 12, 0.21).
narrative_ontology:measurement(fmt_integration_tr_t18, federation_membership_treaty__integration_primary, theater_ratio, 18, 0.24).
narrative_ontology:measurement(fmt_integration_tr_t24, federation_membership_treaty__integration_primary, theater_ratio, 24, 0.27).
narrative_ontology:measurement(fmt_integration_tr_t30, federation_membership_treaty__integration_primary, theater_ratio, 30, 0.3).

% Extraction over time
narrative_ontology:measurement(fmt_integration_be_t0, federation_membership_treaty__integration_primary, base_extractiveness, 0, 0.38).
narrative_ontology:measurement(fmt_integration_be_t6, federation_membership_treaty__integration_primary, base_extractiveness, 6, 0.41).
narrative_ontology:measurement(fmt_integration_be_t12, federation_membership_treaty__integration_primary, base_extractiveness, 12, 0.44).
narrative_ontology:measurement(fmt_integration_be_t18, federation_membership_treaty__integration_primary, base_extractiveness, 18, 0.47).
narrative_ontology:measurement(fmt_integration_be_t24, federation_membership_treaty__integration_primary, base_extractiveness, 24, 0.5).
narrative_ontology:measurement(fmt_integration_be_t30, federation_membership_treaty__integration_primary, base_extractiveness, 30, 0.52).

% Suppression requirement over time
narrative_ontology:measurement(fmt_integration_su_t0, federation_membership_treaty__integration_primary, suppression_requirement, 0, 0.62).
narrative_ontology:measurement(fmt_integration_su_t6, federation_membership_treaty__integration_primary, suppression_requirement, 6, 0.66).
narrative_ontology:measurement(fmt_integration_su_t12, federation_membership_treaty__integration_primary, suppression_requirement, 12, 0.7).
narrative_ontology:measurement(fmt_integration_su_t18, federation_membership_treaty__integration_primary, suppression_requirement, 18, 0.73).
narrative_ontology:measurement(fmt_integration_su_t24, federation_membership_treaty__integration_primary, suppression_requirement, 24, 0.76).
narrative_ontology:measurement(fmt_integration_su_t30, federation_membership_treaty__integration_primary, suppression_requirement, 30, 0.78).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(federation_membership_treaty__integration_primary, resource_allocation).
narrative_ontology:affects_constraint(federation_membership_treaty__integration_primary, federation_membership_treaty__sovereignty_primary).
narrative_ontology:affects_constraint(federation_membership_treaty__integration_primary, federation_membership_treaty__subsidiarity_balance).
narrative_ontology:affects_constraint(federation_membership_treaty__integration_primary, social_security_coordination_regime).

% DUAL FORMULATION NOTE:
% The federation_membership_treaty kernel decomposes into three readings with distinct structural profiles. integration_primary (this story) treats mobility as constitutive and restrictions as presumptively illegitimate, producing a tangled_rope profile with mobile workers as beneficiaries and member-state authorities as payers. sovereignty_primary inverts the default and would put member-state labor authorities and local labor markets in the beneficiary set. subsidiarity_balance splits both sets by case. The readings share the kernel text but have different epsilon, different victim sets, and different suppression profiles; they are separate constraints linked by this network edge, not one constraint viewed from three angles.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
