% ============================================================================
% CONSTRAINT STORY: federation_membership_obligations__member_sovereignty_primary
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_federation_membership_obligations__member_sovereignty_primary, []).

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
 *   constraint_id: federation_membership_obligations__member_sovereignty_primary
 *   human_readable: Member State Welfare Closure Authority over Federated Free Movement
 *   domain: political_economy/federalism/migration_policy/welfare_state
 *
 * SUMMARY:
 *   A federation of welfare states permits free movement of persons but
 *   leaves the design, financing and beneficiary set of social provision with
 *   the member states. Free movement is therefore real but conditional:
 *   access to host-state benefits is gated by activity status, residence
 *   duration, habitual residence and minimum-resources requirements, and
 *   member state legislatures retain the political authority to tighten or
 *   loosen those gates. This story is one reading of the
 *   federation_membership_obligations kernel, namely member sovereignty
 *   primary. By this reading the arrangement is not failed integration but a
 *   constitutional settlement in which labor mobility is deliberate,
 *   coordinated (social security portability, no double contributions, no
 *   coverage gaps) and bounded by the fiscal and political sustainability of
 *   each national welfare state. Sibling readings treat the same settlement
 *   as integration's unfinished business (integration_primary) or as an
 *   arbitrary citizenship boundary that contribution-based rules should
 *   replace (selective_solidarity).
 *
 * KEY AGENTS:
 *   - member_state_legislatures: agenda setters (institutional/generational, arbitrage) - hold closure authority
 *   - receiving_state_incumbent_workers: beneficiaries (organized/biographical, constrained) - protected labor force and resident claimant majority
 *   - employers_of_mobile_labor: beneficiaries (organized/immediate, arbitrage) - flexible labor without full social cost
 *   - mobile_workers_from_other_member_states: primary targets (moderate/biographical, constrained) - pay contributions, gated benefits
 *   - economically_inactive_mobile_citizens: targets (powerless/biographical, constrained) - activity status bars access
 *   - local_hosting_authorities: payers (moderate/biographical, constrained) - absorb integration costs with no rule-making seat
 *   - third_country_nationals: excluded (powerless/biographical, trapped) - outside the free-movement settlement
 *   - eu_commission_and_court_of_justice: analytical observers (institutional/generational, analytical) - interpret and adjudicate without taxing or redistributing
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(federation_membership_obligations__member_sovereignty_primary, 0.58).
domain_priors:suppression_score(federation_membership_obligations__member_sovereignty_primary, 0.55).
domain_priors:theater_ratio(federation_membership_obligations__member_sovereignty_primary, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(federation_membership_obligations__member_sovereignty_primary, extractiveness, 0.58).
narrative_ontology:constraint_metric(federation_membership_obligations__member_sovereignty_primary, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(federation_membership_obligations__member_sovereignty_primary, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(federation_membership_obligations__member_sovereignty_primary, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(federation_membership_obligations__member_sovereignty_primary, resistance, 0.46).

% --- Constraint claim ---
narrative_ontology:constraint_claim(federation_membership_obligations__member_sovereignty_primary, tangled_rope).
narrative_ontology:human_readable(federation_membership_obligations__member_sovereignty_primary, "Member State Welfare Closure Authority over Federated Free Movement").
narrative_ontology:topic_domain(federation_membership_obligations__member_sovereignty_primary, "political_economy/federalism/migration_policy/welfare_state").

domain_priors:requires_active_enforcement(federation_membership_obligations__member_sovereignty_primary).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(federation_membership_obligations__member_sovereignty_primary, '9e5764d2-b4a4-4f03-9358-24285baa5ca7').
narrative_ontology:cs_kernel_codification('9e5764d2-b4a4-4f03-9358-24285baa5ca7', formalized).
narrative_ontology:cs_authority_grounding('9e5764d2-b4a4-4f03-9358-24285baa5ca7', practice).
narrative_ontology:cs_interpretation_layer_present('9e5764d2-b4a4-4f03-9358-24285baa5ca7').
narrative_ontology:cs_reading_relation('9e5764d2-b4a4-4f03-9358-24285baa5ca7', federation_membership_obligations__integration_primary, coexists_with).
narrative_ontology:cs_reading_relation('9e5764d2-b4a4-4f03-9358-24285baa5ca7', federation_membership_obligations__selective_solidarity, influences).
narrative_ontology:cs_axiom('9e5764d2-b4a4-4f03-9358-24285baa5ca7', foundational, welfare_closure_is_democratic_prerogative).
narrative_ontology:cs_axiom_status(welfare_closure_is_democratic_prerogative, holdable).
narrative_ontology:cs_axiom_grounding('9e5764d2-b4a4-4f03-9358-24285baa5ca7', welfare_closure_is_democratic_prerogative, conventional).
narrative_ontology:cs_axiom('9e5764d2-b4a4-4f03-9358-24285baa5ca7', foundational, mobility_rights_are_conditioned_on_social_sustainability).
narrative_ontology:cs_axiom_status(mobility_rights_are_conditioned_on_social_sustainability, holdable).
narrative_ontology:cs_axiom_grounding('9e5764d2-b4a4-4f03-9358-24285baa5ca7', mobility_rights_are_conditioned_on_social_sustainability, instrumental).
narrative_ontology:cs_reference_frame('9e5764d2-b4a4-4f03-9358-24285baa5ca7', national_welfare_competence_settlement).
narrative_ontology:cs_drift_state('9e5764d2-b4a4-4f03-9358-24285baa5ca7', post_enlargement_jurisprudence, gap(authority_erosion, substantial, true)).
narrative_ontology:cs_created_at('9e5764d2-b4a4-4f03-9358-24285baa5ca7', '').
narrative_ontology:cs_kernel_id(federation_membership_obligations__member_sovereignty_primary, federation_membership_obligations).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(federation_membership_obligations__member_sovereignty_primary, receiving_state_incumbent_workers).
narrative_ontology:constraint_beneficiary(federation_membership_obligations__member_sovereignty_primary, employers_of_mobile_labor).
narrative_ontology:constraint_victim(federation_membership_obligations__member_sovereignty_primary, mobile_workers_from_other_member_states).
narrative_ontology:constraint_victim(federation_membership_obligations__member_sovereignty_primary, economically_inactive_mobile_citizens).
narrative_ontology:constraint_victim(federation_membership_obligations__member_sovereignty_primary, local_hosting_authorities).
narrative_ontology:constraint_vindicates(federation_membership_obligations__member_sovereignty_primary, subsidiarity_principle).
narrative_ontology:constraint_vindicates(federation_membership_obligations__member_sovereignty_primary, democratic_legitimacy_of_redistribution).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hold primary competence over welfare design and retain the political authority to define who counts as a beneficiary. Through residency conditions, habitual residence tests, minimum-resources requirements and emergency-brake provisions they set the terms on which mobile citizens can claim, and can shift those terms within the margin left by the federation's legal framework. They answer to national electorates rather than to the mobile population, and they can exploit the discretion margin differently from one member state to the next.
narrative_ontology:constraint_stakeholder(federation_membership_obligations__member_sovereignty_primary, member_state_legislatures, agenda_setter,
    institutional, generational, arbitrage, national).

% Compete with incoming mobile labor in low-wage, construction and service sectors while depending on the same welfare state's benefits and collective bargaining. Closure rules limit the wage-floor competition and the fiscal draw they face as the resident claimant majority, but they cannot opt out of the single market's labor mobility, and how much protection they actually get depends on whether their national administration enforces the rules.
narrative_ontology:constraint_stakeholder(federation_membership_obligations__member_sovereignty_primary, receiving_state_incumbent_workers, beneficiary,
    organized, biographical, constrained, national).

% Recruit across the federation into shortage sectors and into sectors with weak enforcement. They obtain labor trained at another state's expense, and in posting arrangements they can pay social contributions in the home state while operating in the host state, capturing the difference. They bear neither the integration costs nor the political cost of closure, and can relocate hiring across member states faster than rules can follow.
narrative_ontology:constraint_stakeholder(federation_membership_obligations__member_sovereignty_primary, employers_of_mobile_labor, beneficiary,
    organized, immediate, arbitrage, continental).

% Move across the federation to work, paying social insurance contributions and taxes in the host state while often receiving fewer benefits than resident citizens: family benefits, unemployment assistance and housing support are gated by residence duration, activity status or habitual residence. Returning home is legally possible but means abandoning the wage they moved for, and contesting a refusal means years of administrative and judicial process.
narrative_ontology:constraint_stakeholder(federation_membership_obligations__member_sovereignty_primary, mobile_workers_from_other_member_states, payer,
    moderate, biographical, constrained, continental).

% Citizens of the federation who are not workers: students, caregivers, people searching for work, the retired, the sick. They hold formal citizenship but lack the activity status that unlocks social assistance; minimum-resources requirements can condition residence itself, and prolonged reliance on host-state support can ground an expulsion finding as an unreasonable burden. They carry the weakest claim in the whole settlement despite holding the federation's strongest legal status.
narrative_ontology:constraint_stakeholder(federation_membership_obligations__member_sovereignty_primary, economically_inactive_mobile_citizens, payer,
    powerless, biographical, constrained, continental).

% Cities and municipalities where mobile residents actually arrive: they run social housing, schools and emergency services and absorb integration costs while national governments set the access rules and collect the political benefit of closure. When national rules exclude a resident from benefits, the local authority usually handles the resulting homelessness or emergency care without reimbursement, and has no seat at the table where the rules are written.
narrative_ontology:constraint_stakeholder(federation_membership_obligations__member_sovereignty_primary, local_hosting_authorities, payer,
    moderate, biographical, constrained, local).

% Live and work inside the same territory but outside the free-movement regime entirely: portability of their social security depends on separate association agreements, residence is tied to employment or family status, and the closure authority exercised over them is not even framed as contestable in the welfare-state debate. Long-term residents hold partial rights that remain revocable in ways that federation citizens' rights are not.
narrative_ontology:constraint_stakeholder(federation_membership_obligations__member_sovereignty_primary, third_country_nationals, excluded,
    powerless, biographical, trapped, national).

% Interpret and enforce the treaty framework: the Commission monitors compliance and the Court adjudicates whether national closure rules violate non-discrimination and citizenship rights. Their doctrine has oscillated between expansive citizenship readings and deference to national budgets. They cannot tax or redistribute, so their authority rests entirely on how member states and their courts receive their judgments.
narrative_ontology:constraint_stakeholder(federation_membership_obligations__member_sovereignty_primary, eu_commission_and_court_of_justice, observer,
    institutional, generational, analytical, continental).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(federation_membership_obligations__member_sovereignty_primary, receiving_state_incumbent_workers).
narrative_ontology:fixing_cost_class(federation_membership_obligations__member_sovereignty_primary, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Coordinates social security across a federation of separately financed welfare states so that people can work in one member state while keeping entitlement continuity: it prevents double contributions, double benefits and coverage gaps, matches labor supply to demand across the single market, and preserves each member state's capacity to sustain redistribution by keeping the beneficiary pool bounded to those it can tax. The closure element is the price of the coordination: a transferable claim on a welfare pool requires someone to decide who belongs to the pool.
% TRANSFER_FUNCTION: Moves labor across member states toward higher wages and shortage sectors; moves social insurance contributions into host-state funds from mobile workers (and, in posting arrangements, into home-state funds); moves welfare entitlements selectively outward, gated by residence duration, activity status and habitual residence; and moves political authority over redistribution downward to member state legislatures. Money flows upward in wages while claims on collective funds flow selectively outward.
% ABSENT_VOICES: Third-country nationals and irregular workers inside the same territory, who bear the closure regime's harshest edges but are not party to the free-movement settlement; economically inactive mobile citizens, who are the object of the rules rather than participants in making them; local hosting authorities, which pay integration costs without a national seat; and the sending regions whose labor is drained. They would object that the debate over 'sustainability' presumes a beneficiary pool they are excluded from, and that the resident majority's fiscal comfort is being secured with their contributions.
% DISAPPEARANCE_RATIONALE: If closure authority vanished overnight, each welfare state would face an open claim pool with no common fiscal authority above it: member states would either harmonize benefits (a federalizing move), reintroduce restrictions under other names, or watch redistribution lose political consent and shrink. Labor markets would absorb more mobility, wages in protected sectors would move toward the federation average, and the coalitions sustaining the welfare state would reorganize. The arrangement is load-bearing: something would visibly rearrange, though not necessarily for the better or the worse.
% FOUNDING_PROBLEM: How to reconcile a single market's free movement of labor with nationally financed welfare states whose redistribution depends on a bounded, tax-paying solidarity community. Free movement without coordination produces double benefits and coverage gaps; coordination without closure produces claims on pools funded by others; harmonization requires a fiscal union the member states declined.
% FOUNDING_PROBLEM_CORROBORATION: Attested from outside the benefiting parties by the Court of Justice's own case law, which treats the tension as legally live rather than settled; by independent comparative political economy scholarship on welfare financing and migration; and by net-sending member state governments, which contest the labor-drain side while accepting the closure principle. The Commission attests it from the integration side. No party attests that the problem has been solved.
narrative_ontology:disappearance_verdict(federation_membership_obligations__member_sovereignty_primary, world_rearranges).
narrative_ontology:founding_problem_status(federation_membership_obligations__member_sovereignty_primary, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(federation_membership_obligations__member_sovereignty_primary, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(federation_membership_obligations__member_sovereignty_primary, 'none', 1).
narrative_ontology:epsilon_provenance(federation_membership_obligations__member_sovereignty_primary, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(federation_membership_obligations__member_sovereignty_primary_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(federation_membership_obligations__member_sovereignty_primary, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(federation_membership_obligations__member_sovereignty_primary_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.58) is rated from the accumulated burden on mobile claimants: contributions and taxes paid in the host state, benefits gated by tests settled citizens do not face, and residence itself contingent on resources. It is not rated at the maximum because the coordination machinery genuinely delivers portability, and many mobile workers draw pensions, health care and family benefits without controversy. Suppression (0.55) is the enforcement surface: residency administration, habitual residence tests, benefit suspensions, and burden-based expulsion findings. Theater (0.40) is the share of justification that is performative: the welfare-tourism narrative behind many tightening measures is weakly supported by fiscal research, while the sustainability argument is genuine for some member states and not others. Accessibility collapse (0.50) is moderate because exit from the host state remains legally available even where exit from the benefit category does not. Resistance (0.46) is real but dispersed: litigation, mobile workers' associations, sending-state governments and parts of the Commission push back, while the Court has largely deferred since the mid-2010s. The measurement series runs on one shared time grid so every metric is authored at every examined time point.
 *
 * PERSPECTIVAL GAP:
 *   The seats compute differently from the structural data. From the member state legislature's position the arrangement is a democratic mandate over a tax-financed pool with a legitimate boundary. From the mobile worker's position the same structure is a contribution obligation without a matching claim. From the incumbent worker's position it is protection against a wage and fiscal externality. From the local authority's position it is an unfunded mandate. From the third-country national's position it is a boundary that even the boundary debate does not mention. The engine derives these differences from power, exit options and the beneficiary/victim declarations; the authored claimed_type does not adjudicate among them.
 *
 * DIRECTIONALITY LOGIC:
 *   Receiving-state incumbent workers and employers are declared beneficiaries: the first collect labor-market protection and the fiscal savings of a narrower beneficiary set, the second collect flexible labor at less than full social cost. Mobile workers, inactive mobile citizens and local authorities are declared victims: the first two pay contributions and are gated from benefits, the third absorbs assigned costs without revenue. Member state legislatures are not declared beneficiaries, because they administer the arrangement rather than collect from it; they sit as agenda setters. Third-country nationals are excluded rather than targeted: they are outside the regime's addressable population. No directionality override is authored, because overrides are keyed to power atoms and the institutional atom covers both the member state legislatures (sovereignty direction) and the Commission/Court (integration direction) - an override at that granularity would push opposite-direction seats the same way.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether welfare closure is coordination or extraction. Pure rope would treat the residency tests as an incidental coordination cost and miss that the people funding the pool are the ones kept out. Pure snare would treat the portability machinery as cover and miss that cross-border social security coordination solves a collective-action problem no member state can solve alone. Tangled rope records both: the coordination function (portability, labor matching, fiscal sustainability) and the asymmetric extraction (activity-status gating, residence duration, burden-based expulsion) held by the same structure and requiring the same enforcement. The R5 status is live rather than dead: the founding problem has not been solved or superseded, which is why pressure is expressed as periodic tightening rather than institutional decay.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_contest,
    'Does the federation''s founding commitment locate final authority over welfare access in the member states'' political communities or in the mobility right itself?',
    'Constitutional settlement or doctrinal shift: a treaty amendment, a line of Court jurisprudence that fixes the priority, or a member state renegotiation that settles it politically.',
    'Under this reading the mobile worker is a target of closure and the member state legislature is the authority. Under the integration_primary reading the same institutional facts reverse: the mobile worker becomes the beneficiary of a right and the member state becomes the target of non-discrimination review. Measured extractiveness is not symmetric across readings, which is why they are separate constraints rather than one constraint with a parameter.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_contest, conceptual, 'Which reading of the federation_membership_obligations kernel governs.').

omega_variable(
    fiscal_incidence_of_mobile_workers,
    'Are mobile workers net fiscal contributors or net beneficiaries of receiving-state welfare systems?',
    'Administrative tax and benefit microdata linked across member states, comparing contributions paid with benefits and services consumed over the lifecycle rather than in a single year.',
    'If net contributors, exclusion from benefits is extraction from those who fund the pool and the closure framing is cover for it. If net beneficiaries, closure is protective coordination and the authored extractiveness is too high.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(fiscal_incidence_of_mobile_workers, empirical, 'Whether mobile workers subsidize or draw on host welfare systems.').

omega_variable(
    labor_market_displacement_magnitude,
    'Does mobile labor depress incumbent wages, or mainly fill complementary shortages?',
    'Sectoral wage and employment studies with credible identification, separating shortage occupations from low-enforcement sectors.',
    'Determines whether labor market protection is a genuine coordination benefit or a justification for exclusion. High displacement supports the tangling; low displacement suggests the protection narrative is largely theater.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(labor_market_displacement_magnitude, empirical, 'Whether labor market protection is real or rhetorical.').

omega_variable(
    welfare_closure_normative_basis,
    'Is bounded membership a fiscal necessity for redistribution, or a preference for solidarity restricted to co-nationals?',
    'Comparative analysis of welfare states with high migration and open access, to see whether redistribution survives without closure authority.',
    'If a preference, the suppression is normatively costly and the constraint is more extractive than the sustainability framing admits. If a necessity, closure belongs inside the coordination function and the extractiveness score should fall.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(welfare_closure_normative_basis, preference, 'Whether bounded membership is necessary for redistribution or a value choice.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(federation_membership_obligations__member_sovereignty_primary, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(fede_tr_t0, federation_membership_obligations__member_sovereignty_primary, theater_ratio, 0, 0.22).
narrative_ontology:measurement(fede_tr_t6, federation_membership_obligations__member_sovereignty_primary, theater_ratio, 6, 0.26).
narrative_ontology:measurement(fede_tr_t12, federation_membership_obligations__member_sovereignty_primary, theater_ratio, 12, 0.3).
narrative_ontology:measurement(fede_tr_t18, federation_membership_obligations__member_sovereignty_primary, theater_ratio, 18, 0.34).
narrative_ontology:measurement(fede_tr_t24, federation_membership_obligations__member_sovereignty_primary, theater_ratio, 24, 0.37).
narrative_ontology:measurement(fede_tr_t30, federation_membership_obligations__member_sovereignty_primary, theater_ratio, 30, 0.4).

% Extraction over time
narrative_ontology:measurement(fede_be_t0, federation_membership_obligations__member_sovereignty_primary, base_extractiveness, 0, 0.4).
narrative_ontology:measurement(fede_be_t6, federation_membership_obligations__member_sovereignty_primary, base_extractiveness, 6, 0.45).
narrative_ontology:measurement(fede_be_t12, federation_membership_obligations__member_sovereignty_primary, base_extractiveness, 12, 0.49).
narrative_ontology:measurement(fede_be_t18, federation_membership_obligations__member_sovereignty_primary, base_extractiveness, 18, 0.53).
narrative_ontology:measurement(fede_be_t24, federation_membership_obligations__member_sovereignty_primary, base_extractiveness, 24, 0.56).
narrative_ontology:measurement(fede_be_t30, federation_membership_obligations__member_sovereignty_primary, base_extractiveness, 30, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(fede_su_t0, federation_membership_obligations__member_sovereignty_primary, suppression_requirement, 0, 0.34).
narrative_ontology:measurement(fede_su_t6, federation_membership_obligations__member_sovereignty_primary, suppression_requirement, 6, 0.4).
narrative_ontology:measurement(fede_su_t12, federation_membership_obligations__member_sovereignty_primary, suppression_requirement, 12, 0.45).
narrative_ontology:measurement(fede_su_t18, federation_membership_obligations__member_sovereignty_primary, suppression_requirement, 18, 0.49).
narrative_ontology:measurement(fede_su_t24, federation_membership_obligations__member_sovereignty_primary, suppression_requirement, 24, 0.52).
narrative_ontology:measurement(fede_su_t30, federation_membership_obligations__member_sovereignty_primary, suppression_requirement, 30, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(federation_membership_obligations__member_sovereignty_primary, resource_allocation).
narrative_ontology:affects_constraint(federation_membership_obligations__member_sovereignty_primary, federation_membership_obligations__integration_primary).
narrative_ontology:affects_constraint(federation_membership_obligations__member_sovereignty_primary, federation_membership_obligations__selective_solidarity).

% DUAL FORMULATION NOTE:
% The federation_membership_obligations kernel decomposes into three linked constraints over the same institutional facts with different epsilon values: integration_primary (low extraction at the mobility-rights reading, directionality toward member states), member_sovereignty_primary (this story; moderate-high extraction, directionality toward mobile workers), selective_solidarity (extraction concentrated on those outside contribution history). They are not one constraint measured three ways: each reading assigns a different beneficiary set, so the measured extraction differs structurally. The upstream edge runs from the reading with stronger legal-formal support to the ones that argue against it, and all three are declared mutually here so contamination analysis can propagate across the family.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
