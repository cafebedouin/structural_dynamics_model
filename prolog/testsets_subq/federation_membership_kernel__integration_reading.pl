% ============================================================================
% CONSTRAINT STORY: federation_membership_kernel__integration_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_federation_membership_kernel__integration_reading, []).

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
 *   constraint_id: federation_membership_kernel__integration_reading
 *   human_readable: EU Free Movement as a Fundamental Citizenship Right (Integration Reading)
 *   domain: political_economy/federalism/migration_policy
 *
 * SUMMARY:
 *   The union's mobility regime began as a worker protection inside the
 *   common market and was reconstituted in 1993 as an incident of
 *   citizenship: a right held by persons, enforceable against member states,
 *   interpreted by a supranational court. The integration reading holds that
 *   free movement is constitutive of citizenship and that expansive
 *   interpretation maximizing labor mobility and equal treatment is the
 *   legitimate way to specify it. Structurally the arrangement is neither
 *   pure coordination nor pure extraction. It delivers a real product:
 *   recognized qualifications, coordinated social security, and
 *   administrations that no longer treat each other's nationals as aliens. It
 *   also distributes costs onto parties that do not consent to them and
 *   cannot exit: local labor facing wage competition, receiving-region
 *   welfare systems absorbing population without fiscal compensation,
 *   sending-state health systems losing trained staff, and collective
 *   bargaining institutions whose agreements can be preempted by treaty
 *   provisions with direct effect. This story authors the integration reading
 *   only; the committer structure is recorded in kernel_context and in the
 *   kernel_reading_location omega, not in this constraint's metrics.
 *
 * KEY AGENTS:
 *   - eu_supranational_authority: primary agenda setter (institutional/arbitrage) â interprets and expands the right
 *   - transnational_employers: primary beneficiary (powerful/arbitrage) â captures the labor-supply and wage-discipline surplus
 *   - mobile_workers_and_families: beneficiary (moderate/mobile) â holds the enforceable right and the wage differential
 *   - displaced_local_labor: target (moderate/constrained) â bears wage competition and rent pressure
 *   - receiving_state_welfare_systems: target (institutional/trapped) â bears unfunded service costs
 *   - sending_state_health_systems: target (institutional/trapped) â bears training costs and loses human capital
 *   - national_collective_bargaining_institutions: target (institutional/constrained) â bargaining autonomy preempted
 *   - non_eu_third_country_nationals: excluded (powerless/trapped) â outside the citizenship boundary
 *   - national_constitutional_courts: analytical observer (institutional/analytical) â adjudicates the right's reach
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(federation_membership_kernel__integration_reading, 0.57).
domain_priors:suppression_score(federation_membership_kernel__integration_reading, 0.6).
domain_priors:theater_ratio(federation_membership_kernel__integration_reading, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(federation_membership_kernel__integration_reading, extractiveness, 0.57).
narrative_ontology:constraint_metric(federation_membership_kernel__integration_reading, suppression_requirement, 0.6).
narrative_ontology:constraint_metric(federation_membership_kernel__integration_reading, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(federation_membership_kernel__integration_reading, accessibility_collapse, 0.62).
narrative_ontology:constraint_metric(federation_membership_kernel__integration_reading, resistance, 0.68).

% --- Constraint claim ---
narrative_ontology:constraint_claim(federation_membership_kernel__integration_reading, tangled_rope).
narrative_ontology:human_readable(federation_membership_kernel__integration_reading, "EU Free Movement as a Fundamental Citizenship Right (Integration Reading)").
narrative_ontology:topic_domain(federation_membership_kernel__integration_reading, "political_economy/federalism/migration_policy").

domain_priors:requires_active_enforcement(federation_membership_kernel__integration_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(federation_membership_kernel__integration_reading, '4b01bdae-0498-4d4f-99fa-814c0da15bd9').
narrative_ontology:cs_kernel_codification('4b01bdae-0498-4d4f-99fa-814c0da15bd9', fixed_text).
narrative_ontology:cs_authority_grounding('4b01bdae-0498-4d4f-99fa-814c0da15bd9', lineage).
narrative_ontology:cs_interpretation_layer_present('4b01bdae-0498-4d4f-99fa-814c0da15bd9').
narrative_ontology:cs_reading_relation('4b01bdae-0498-4d4f-99fa-814c0da15bd9', federation_membership_kernel__member_sovereignty_reading, coexists_with).
narrative_ontology:cs_reading_relation('4b01bdae-0498-4d4f-99fa-814c0da15bd9', federation_membership_kernel__welfare_coordination_reading, influences).
narrative_ontology:cs_axiom('4b01bdae-0498-4d4f-99fa-814c0da15bd9', foundational, free_movement_constitutive_of_union_citizenship).
narrative_ontology:cs_axiom_status(free_movement_constitutive_of_union_citizenship, holdable).
narrative_ontology:cs_axiom_grounding('4b01bdae-0498-4d4f-99fa-814c0da15bd9', free_movement_constitutive_of_union_citizenship, deontological).
narrative_ontology:cs_axiom('4b01bdae-0498-4d4f-99fa-814c0da15bd9', foundational, supranational_interpretation_sets_mobility_scope).
narrative_ontology:cs_axiom_status(supranational_interpretation_sets_mobility_scope, holdable).
narrative_ontology:cs_axiom_grounding('4b01bdae-0498-4d4f-99fa-814c0da15bd9', supranational_interpretation_sets_mobility_scope, conventional).
narrative_ontology:cs_axiom('4b01bdae-0498-4d4f-99fa-814c0da15bd9', secondary, unconditional_equal_treatment_for_inactive_migrants).
narrative_ontology:cs_axiom_status(unconditional_equal_treatment_for_inactive_migrants, overridden).
narrative_ontology:cs_axiom_grounding('4b01bdae-0498-4d4f-99fa-814c0da15bd9', unconditional_equal_treatment_for_inactive_migrants, deontological).
narrative_ontology:cs_reference_frame('4b01bdae-0498-4d4f-99fa-814c0da15bd9', unitary_citizenship_right_framework).
narrative_ontology:cs_drift_state('4b01bdae-0498-4d4f-99fa-814c0da15bd9', post_retrenchment_era, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('4b01bdae-0498-4d4f-99fa-814c0da15bd9', '').
narrative_ontology:cs_kernel_id(federation_membership_kernel__integration_reading, federation_membership_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(federation_membership_kernel__integration_reading, mobile_workers_and_families).
narrative_ontology:constraint_beneficiary(federation_membership_kernel__integration_reading, transnational_employers).
narrative_ontology:constraint_beneficiary(federation_membership_kernel__integration_reading, eu_supranational_authority).
narrative_ontology:constraint_victim(federation_membership_kernel__integration_reading, displaced_local_labor).
narrative_ontology:constraint_victim(federation_membership_kernel__integration_reading, receiving_state_welfare_systems).
narrative_ontology:constraint_victim(federation_membership_kernel__integration_reading, sending_state_health_systems).
narrative_ontology:constraint_victim(federation_membership_kernel__integration_reading, national_collective_bargaining_institutions).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(federation_membership_kernel__integration_reading, mobile_workers_and_families).
narrative_ontology:constraint_vindicates(federation_membership_kernel__integration_reading, direct_effect_of_treaty_rights).
narrative_ontology:constraint_vindicates(federation_membership_kernel__integration_reading, citizenship_as_autonomous_legal_status).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Interprets the treaty citizenship provisions and brings infringement actions against member states that restrict movement or deny equal treatment. Its jurisdiction expands with every expansive ruling, because national judges, administrations and constitutional courts must apply the interpretation. It bears none of the wage or fiscal consequences of the mobility it authorizes, and its institutional standing is bound up with how far the right is allowed to reach.
narrative_ontology:constraint_stakeholder(federation_membership_kernel__integration_reading, eu_supranational_authority, agenda_setter,
    institutional, generational, arbitrage, continental).

% Workers, job-seekers and their dependants move from lower-wage to higher-wage member states and gain higher pay, better public services and portable social security entitlements. The right is enforceable in national courts against host administrations. They also carry the risk of being reclassified as an unreasonable burden: those who lose work or cannot support themselves can have residence and benefits withdrawn, and their gains depend on continuing employment.
narrative_ontology:constraint_stakeholder(federation_membership_kernel__integration_reading, mobile_workers_and_families, beneficiary,
    moderate, biographical, mobile, continental).
narrative_ontology:stakeholder_secondary_role(federation_membership_kernel__integration_reading, mobile_workers_and_families, payer).

% Firms in construction, meat processing, agriculture, transport, hospitality and care recruit across member states and post workers where labor is cheapest or most flexible. They benefit from an enlarged labor pool and from the leverage that alternative labor sources give them in wage bargaining. They can relocate operations, choose among member states' regulatory regimes, and pass the resulting discipline on to local wage levels.
narrative_ontology:constraint_stakeholder(federation_membership_kernel__integration_reading, transnational_employers, beneficiary,
    powerful, biographical, arbitrage, continental).

% Workers in receiving states' low-wage sectors face an expanded labor supply, slower wage growth, and rent pressure in the towns where arrivals concentrate. Their political and legal channels run through national governments that cannot re-impose the protections the supranational interpretation removes. Leaving is costly: skills, family, social housing and networks are local.
narrative_ontology:constraint_stakeholder(federation_membership_kernel__integration_reading, displaced_local_labor, payer,
    moderate, biographical, constrained, regional).

% Local authorities, social housing providers, schools and health services in high-inflow regions absorb population growth without fiscal compensation from the union budget. They must apply equal treatment to new residents while their budgets are set domestically. They cannot restrict inflow; their only routes are political lobbying for treaty change and the narrow, slow unreasonable-burden exceptions the court has defined.
narrative_ontology:constraint_stakeholder(federation_membership_kernel__integration_reading, receiving_state_welfare_systems, payer,
    institutional, generational, trapped, national).

% Hospitals, universities and medical training systems in Romania, Bulgaria, Poland, the Baltics and elsewhere educate doctors, nurses and engineers who take better-paid posts abroad. Training costs are borne domestically while the productivity gain is captured by receiving states and by the migrants themselves. They cannot restrict emigration and receive no compensation; remittances flow to households, not to the health system.
narrative_ontology:constraint_stakeholder(federation_membership_kernel__integration_reading, sending_state_health_systems, payer,
    institutional, generational, trapped, national).

% Trade unions, works councils and sectoral bargaining bodies set wages and conditions through negotiated agreements. Supranational case law treats collective action to protect posted workers as a potential restriction on movement subject to proportionality review. Their bargaining autonomy is now conditional on not obstructing the mobility right, and treaty provisions with direct effect can preempt the enforcement of collective agreements.
narrative_ontology:constraint_stakeholder(federation_membership_kernel__integration_reading, national_collective_bargaining_institutions, payer,
    institutional, generational, constrained, national).

% Residents, workers and family members from outside the union hold no citizenship and therefore no free movement right; their mobility depends on permits, bilateral agreements and employer sponsorship. Their exclusion is the boundary that makes free movement a privilege of union citizenship. They share the labor markets the right reorganizes but are not parties to its interpretation.
narrative_ontology:constraint_stakeholder(federation_membership_kernel__integration_reading, non_eu_third_country_nationals, excluded,
    powerless, biographical, trapped, continental).

% Review whether supranational interpretation exceeds the powers transferred by the treaties and whether it intrudes on constitutionally protected social rights or labor protections. They apply the interpretation in ordinary cases while reserving ultra vires limits. They neither collect from the arrangement nor bear its costs; they adjudicate the boundary of the right's reach.
narrative_ontology:constraint_stakeholder(federation_membership_kernel__integration_reading, national_constitutional_courts, observer,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(federation_membership_kernel__integration_reading, transnational_employers).
narrative_ontology:fixing_cost_class(federation_membership_kernel__integration_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Operates a single labor market and a common legal status across twenty-seven systems: professional qualifications are recognized, social security entitlements are coordinated and exportable, and administrations no longer treat each other's nationals as aliens. It solves the problem of allocating labor across a heterogeneous economic area without requiring people to forfeit their rights when they cross a border.
% TRANSFER_FUNCTION: Moves labor, wages, remittances and social entitlements across borders. Wage differentials flow to mobile workers and their households; labor-supply expansion and wage discipline flow to employers; remittances flow to sending households; and the costs of housing demand, school and health capacity, wage competition and lost human capital fall on receiving-state workers and institutions and on sending-state health systems. Bargaining authority is transferred from national collective institutions to courts and treaty provisions.
% ABSENT_VOICES: Non-union nationals, who share the labor markets but hold none of the rights, are absent by construction; so are residents of receiving regions whose objections are voiced by national governments rather than by the institutions that interpret the right. Economically inactive migrants appear only as objects of the unreasonable-burden doctrine, never as parties. Local welfare authorities have no seat at the interpretive table where their costs are defined as exceptions.
% DISAPPEARANCE_RATIONALE: If the right vanished overnight, care, construction, agriculture, transport and hospitality labor markets in receiving states would tighten sharply, remittance flows would collapse in sending states, and millions of households would lose residence, work and portability rights. Employers, workers, welfare systems and the court's jurisprudence would all have to reorganize around border controls, and the citizenship status the interpretation constitutes would lose its distinctive content.
% FOUNDING_PROBLEM: Post-war European political economy needed to break the cycle of national rivalry and autarky by binding states together through market integration. The 1957 treaty's worker mobility provisions were extended in 1993 to a citizenship status whose founding problem was the democratic deficit: a market had been built without a people, and a rights-bearing citizenship was to supply the missing political legitimacy.
% FOUNDING_PROBLEM_CORROBORATION: The supranational authority attests that the founding problem is live, citing persistent cross-border labor demand and the popularity of mobility among younger workers. Member governments, receiving-region local authorities, sending-state health ministries and labor unions attest that the market-integration problem is substantially solved and that the arrangement now functions as labor-market liberalization with redistributive consequences; independent academic analysis and the court record from outside the benefiting set support the shifted-function reading. The demoicratic-citizenship purpose is attested mainly by the institutions whose jurisdiction it expands.
narrative_ontology:disappearance_verdict(federation_membership_kernel__integration_reading, world_rearranges).
narrative_ontology:founding_problem_status(federation_membership_kernel__integration_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(federation_membership_kernel__integration_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(federation_membership_kernel__integration_reading, 'none', 1).
narrative_ontology:epsilon_provenance(federation_membership_kernel__integration_reading, 0.57, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(federation_membership_kernel__integration_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(federation_membership_kernel__integration_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(federation_membership_kernel__integration_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.57) is substantial but not dominant: the arrangement delivers a genuine coordination product while distributing its costs onto non-consenting parties. Suppression (0.60) is legal-administrative rather than coercive: member states cannot re-impose the protections the interpretation removes short of treaty revision or exit, national courts must apply the interpretation, and individuals who lose status have narrow grounds to contest it. Theater (0.40) measures the gap between the citizenship-rights framing and the market-access operation: the rights language does real legal work, but it is increasingly asked to carry a mobility whose benefits and burdens are economic, and the equal-treatment promise coexists with posted-worker regimes, welfare conditionality and the unreasonable-burden standard. Accessibility collapse (0.62): for a member state the alternatives are exit, treaty amendment or narrow derogations; for an individual they are national welfare conditionality. Resistance (0.68) is high: Brexit, constitutional-court reservations, union opposition, welfare-chauvinist parties and the court's own post-2014 retrenchment all register. The measurement series share one time grid so every tracked metric is authored at every examined point. Extraction rises through enlargement and the expansive citizenship jurisprudence, peaks around 2014, and declines slightly as welfare access narrowed and the largest exiting member left; theater rises monotonically, since the rights framing carries more legitimating load as the distributive record becomes clearer. Coordination type is declared resource_allocation: the identity layer legitimates a labor-allocation function, and the failure of the latter would most directly break the arrangement.
 *
 * PERSPECTIVAL GAP:
 *   From the supranational authority's seat the arrangement is the completion of citizenship: a right held by persons and enforced against states. From receiving-state welfare institutions it is an unfunded mandate. From displaced local labor it is externally imposed wage competition that national politics cannot address. From sending-state health ministries it is a one-way transfer of trained human capital. From employers it is a labor pool. The seats do not disagree about the facts of mobility; they disagree about who is entitled to decide what mobility costs and who pays. The engine computes the divergence from the declared power and exit structure: institutional payers with trapped exit sit near the full-target end, while employers with arbitrage and mobile workers with mobility sit near the beneficiary end.
 *
 * DIRECTIONALITY LOGIC:
 *   Mobile workers and families are declared beneficiaries because the right's enforceability is theirs: they gain higher wages and portable entitlements, and their directionality is damped by mobility across destinations, though not without cost. Transnational employers are beneficiaries with arbitrage-grade exit: they capture the labor-supply and wage-discipline surplus and can relocate. The supranational authority is the agenda setter and an institutional beneficiary: its jurisdiction grows with the reach of the right and it bears none of the consequences. Displaced local labor, receiving-state welfare systems, sending-state health systems and collective bargaining institutions are declared victims and carry the payer role: they bear wage competition, unfunded service costs, human-capital loss and preempted bargaining autonomy, and none holds a mobility exit from the constraint. Non-union nationals are excluded rather than targeted: the right's boundary constitutes their exclusion. The derived directionality therefore runs from near zero for employers to near one for the trapped institutional payers.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification that matters is the separation of the coordination function from the extraction it carries. Reading the arrangement as pure coordination would misdescribe the distribution: the labor-market integration could survive under different welfare, wage and compensation rules, and the parties bearing the costs have no voice in the rules imposing them. Reading it as pure extraction would misdescribe the product: mobility and mutual recognition genuinely coordinate, and migrants are not deceived about the gains they receive. Tangled rope preserves both facts. The mandatrophy question is whether the citizenship framing has outlived its function: the founding problem (a market without a people) is at least partly solved, and the rights language now serves to insulate a distribution from political revision. The R5 mismatch check is deliberately left to the engine: the founding problem is attested as contested and the arrangement would rearrange the world if removed, so a dead status would be the flag rather than the finding.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where does the disagreement among the readings of the federation membership kernel structurally sit: in the scope of the mobility right, in the welfare-access conditions attached to it, or in which institution has authority to set either?',
    'Compare this constraint with the member sovereignty and welfare coordination readings along the four positional atoms and the beneficiary/victim sets. If the readings differ only in welfare-access conditions, the kernel is a solidarity dispute; if they differ in who decides scope, it is an authority-allocation dispute.',
    'If the disagreement is authority-allocation, this reading''s structure is stable and siblings would change only authority_grounding and reading_relations; if it is welfare conditions, the victim set and per-seat directionality would shift across readings and the family should be compared per seat rather than per constraint.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Where the federation membership kernel''s readings diverge structurally.').

omega_variable(
    wage_effect_sign,
    'Does the mobility regime raise or lower native wages on net, and for whom?',
    'Quasi-experimental estimates from the 2004 and 2007 enlargements, using country and skill-cell variation in inflow exposure; compare with the wage-differential gains to migrants themselves.',
    'If the net effect on native low-wage workers is near zero, the extraction is mostly fiscal and institutional and the extractiveness score should fall; if it is negative and concentrated, displaced local labor is the primary target and the directionality of the receiving-state seats rises.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(wage_effect_sign, empirical, 'The sign and incidence of the wage effect of labor mobility.').

omega_variable(
    fiscal_net_position,
    'Are mobile residents net fiscal contributors or net recipients in receiving states, and over what horizon?',
    'Age- and education-adjusted lifetime fiscal accounting per migrant cohort, separating the union budget (which has no compensation mechanism) from national and local budgets.',
    'A net positive position would undercut the unfunded-mandate claim of receiving-state welfare systems and lower their directionality; a net negative position concentrated on low-skilled inflows would raise it. Either way the absence of a compensation mechanism between budgets remains structural.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(fiscal_net_position, empirical, 'Whether the fiscal costs borne by receiving states are net.').

omega_variable(
    single_market_separability,
    'Is the labor-mobility component separable from the equal-treatment and wage-competition components: could market integration survive with bounded mobility or conditioned welfare access?',
    'Comparative analysis of regimes with mobility but different welfare and wage rules (transitional restrictions, posting regimes, social security coordination), and of the 2014-2024 court retrenchment, which narrowed access without collapsing the market.',
    'If separable, the extraction is a policy choice layered on a coordination function and the arrangement sits closer to the tangled-rope pole; if inseparable, much of the measured extraction is the price of the coordination itself and the case for pure extraction weakens.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(single_market_separability, conceptual, 'Whether the coordination and extraction components of the mobility regime are structurally separable.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(federation_membership_kernel__integration_reading, 1993, 2024).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(fede_tr_t1993, federation_membership_kernel__integration_reading, theater_ratio, 1993, 0.12).
narrative_ontology:measurement(fede_tr_t2000, federation_membership_kernel__integration_reading, theater_ratio, 2000, 0.18).
narrative_ontology:measurement(fede_tr_t2004, federation_membership_kernel__integration_reading, theater_ratio, 2004, 0.22).
narrative_ontology:measurement(fede_tr_t2008, federation_membership_kernel__integration_reading, theater_ratio, 2008, 0.28).
narrative_ontology:measurement(fede_tr_t2011, federation_membership_kernel__integration_reading, theater_ratio, 2011, 0.33).
narrative_ontology:measurement(fede_tr_t2014, federation_membership_kernel__integration_reading, theater_ratio, 2014, 0.36).
narrative_ontology:measurement(fede_tr_t2018, federation_membership_kernel__integration_reading, theater_ratio, 2018, 0.38).
narrative_ontology:measurement(fede_tr_t2024, federation_membership_kernel__integration_reading, theater_ratio, 2024, 0.4).

% Extraction over time
narrative_ontology:measurement(fede_be_t1993, federation_membership_kernel__integration_reading, base_extractiveness, 1993, 0.4).
narrative_ontology:measurement(fede_be_t2000, federation_membership_kernel__integration_reading, base_extractiveness, 2000, 0.45).
narrative_ontology:measurement(fede_be_t2004, federation_membership_kernel__integration_reading, base_extractiveness, 2004, 0.5).
narrative_ontology:measurement(fede_be_t2008, federation_membership_kernel__integration_reading, base_extractiveness, 2008, 0.55).
narrative_ontology:measurement(fede_be_t2011, federation_membership_kernel__integration_reading, base_extractiveness, 2011, 0.6).
narrative_ontology:measurement(fede_be_t2014, federation_membership_kernel__integration_reading, base_extractiveness, 2014, 0.61).
narrative_ontology:measurement(fede_be_t2018, federation_membership_kernel__integration_reading, base_extractiveness, 2018, 0.59).
narrative_ontology:measurement(fede_be_t2024, federation_membership_kernel__integration_reading, base_extractiveness, 2024, 0.57).

% Suppression requirement over time
narrative_ontology:measurement(fede_su_t1993, federation_membership_kernel__integration_reading, suppression_requirement, 1993, 0.35).
narrative_ontology:measurement(fede_su_t2000, federation_membership_kernel__integration_reading, suppression_requirement, 2000, 0.42).
narrative_ontology:measurement(fede_su_t2004, federation_membership_kernel__integration_reading, suppression_requirement, 2004, 0.5).
narrative_ontology:measurement(fede_su_t2008, federation_membership_kernel__integration_reading, suppression_requirement, 2008, 0.6).
narrative_ontology:measurement(fede_su_t2011, federation_membership_kernel__integration_reading, suppression_requirement, 2011, 0.66).
narrative_ontology:measurement(fede_su_t2014, federation_membership_kernel__integration_reading, suppression_requirement, 2014, 0.68).
narrative_ontology:measurement(fede_su_t2018, federation_membership_kernel__integration_reading, suppression_requirement, 2018, 0.62).
narrative_ontology:measurement(fede_su_t2024, federation_membership_kernel__integration_reading, suppression_requirement, 2024, 0.6).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(federation_membership_kernel__integration_reading, resource_allocation).
narrative_ontology:affects_constraint(federation_membership_kernel__integration_reading, federation_membership_kernel__member_sovereignty_reading).
narrative_ontology:affects_constraint(federation_membership_kernel__integration_reading, federation_membership_kernel__welfare_coordination_reading).

% DUAL FORMULATION NOTE:
% Family decomposition of the federation membership kernel. The integration reading (this story) holds free movement as a constitutive citizenship right interpreted expansively; the member sovereignty reading bounds it by welfare capacity and labor protection; the welfare coordination reading treats it as inter-system coordination governed by anti-social-dumping rules. The readings share one referent (the union's mobility regime) but carry different victim sets, different authority groundings and different epsilon: this reading's epsilon is measured on the standing arrangement as the integrationist sees it, never on the arrangement a sibling reading would substitute.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
