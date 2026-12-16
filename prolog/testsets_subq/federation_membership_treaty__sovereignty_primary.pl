% ============================================================================
% CONSTRAINT STORY: federation_membership_treaty__sovereignty_primary
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_federation_membership_treaty__sovereignty_primary, []).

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
 *   constraint_id: federation_membership_treaty__sovereignty_primary
 *   human_readable: Consent-Conditioned Free Movement in a Federal Membership Treaty
 *   domain: political_economy/federalism/migration_policy
 *
 * SUMMARY:
 *   This is the sovereignty_primary reading of the federation's membership
 *   treaty: free movement of persons exists because member states agreed to
 *   it, and the states keep authority over their labor markets and welfare
 *   systems. The reading is institutionally real -- it is written into the
 *   treaty's derogation clauses, it was strengthened by the welfare case law
 *   that let host states deny assistance to non-working movers, it drove the
 *   reintroduction of internal border controls after the migration crisis,
 *   and it contributed to one member state's withdrawal. The same text
 *   supports the integration_primary reading (mobility as a constitutive
 *   right) and the subsidiarity_balance reading (mobility bounded by
 *   proportionality); those are separate constraints, and this story
 *   instantiates only the sovereignty reading. The interval compresses
 *   roughly three decades from the establishment of federation citizenship to
 *   the contemporary settlement. Claimed type is tangled_rope: the
 *   arrangement coordinates a genuine labor market and social security system
 *   while distributing its costs asymmetrically. Metrics are authored for the
 *   arrangement's actual operation and are not tuned to the claim.
 *
 * KEY AGENTS:
 *   - - member_state_governments: agenda setter and beneficiary (institutional/constrained) -- negotiates the treaty, transposes it, administers derogations
 *   - - federal_court_of_justice: agenda setter (institutional/constrained) -- interprets the mobility charter and the citizenship directive
 *   - - host_state_welfare_administrations: beneficiary (institutional/constrained) -- screens residence, contribution, and habitual-residence conditions
 *   - - incumbent_host_workforce: beneficiary (moderate/constrained) -- the protected party in this reading
 *   - - employers_and_labor_recruiters: beneficiary (organized/arbitrage) -- collects labor supply while externalizing welfare and housing costs
 *   - - mobile_workers: payer (moderate/constrained) -- bears restricted access and status risk
 *   - - mobile_worker_family_members: payer (powerless/constrained) -- status derived from the worker
 *   - - third_country_nationals: excluded (powerless/trapped) -- outside the mobility charter's boundary
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(federation_membership_treaty__sovereignty_primary, 0.58).
domain_priors:suppression_score(federation_membership_treaty__sovereignty_primary, 0.55).
domain_priors:theater_ratio(federation_membership_treaty__sovereignty_primary, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(federation_membership_treaty__sovereignty_primary, extractiveness, 0.58).
narrative_ontology:constraint_metric(federation_membership_treaty__sovereignty_primary, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(federation_membership_treaty__sovereignty_primary, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(federation_membership_treaty__sovereignty_primary, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(federation_membership_treaty__sovereignty_primary, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(federation_membership_treaty__sovereignty_primary, tangled_rope).
narrative_ontology:human_readable(federation_membership_treaty__sovereignty_primary, "Consent-Conditioned Free Movement in a Federal Membership Treaty").
narrative_ontology:topic_domain(federation_membership_treaty__sovereignty_primary, "political_economy/federalism/migration_policy").

domain_priors:requires_active_enforcement(federation_membership_treaty__sovereignty_primary).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(federation_membership_treaty__sovereignty_primary, '8fd15461-fcbc-40c2-9524-46f782714d92').
narrative_ontology:cs_kernel_codification('8fd15461-fcbc-40c2-9524-46f782714d92', fixed_text).
narrative_ontology:cs_authority_grounding('8fd15461-fcbc-40c2-9524-46f782714d92', lineage).
narrative_ontology:cs_interpretation_layer_present('8fd15461-fcbc-40c2-9524-46f782714d92').
narrative_ontology:cs_reading_relation('8fd15461-fcbc-40c2-9524-46f782714d92', federation_membership_treaty__integration_primary, coexists_with).
narrative_ontology:cs_reading_relation('8fd15461-fcbc-40c2-9524-46f782714d92', federation_membership_treaty__subsidiarity_balance, influences).
narrative_ontology:cs_axiom('8fd15461-fcbc-40c2-9524-46f782714d92', foundational, consent_precedes_mobility).
narrative_ontology:cs_axiom_status(consent_precedes_mobility, holdable).
narrative_ontology:cs_axiom_grounding('8fd15461-fcbc-40c2-9524-46f782714d92', consent_precedes_mobility, conventional).
narrative_ontology:cs_axiom('8fd15461-fcbc-40c2-9524-46f782714d92', secondary, welfare_system_protection_is_a_legitimate_reservation).
narrative_ontology:cs_axiom_status(welfare_system_protection_is_a_legitimate_reservation, holdable).
narrative_ontology:cs_axiom_grounding('8fd15461-fcbc-40c2-9524-46f782714d92', welfare_system_protection_is_a_legitimate_reservation, empirically_contingent).
narrative_ontology:cs_reference_frame('8fd15461-fcbc-40c2-9524-46f782714d92', member_state_consent_framework).
narrative_ontology:cs_drift_state('8fd15461-fcbc-40c2-9524-46f782714d92', contemporary_post_crisis_settlement, gap(authority_erosion, substantial, false)).
narrative_ontology:cs_created_at('8fd15461-fcbc-40c2-9524-46f782714d92', '').
narrative_ontology:cs_kernel_id(federation_membership_treaty__sovereignty_primary, federation_membership_treaty).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(federation_membership_treaty__sovereignty_primary, member_state_governments).
narrative_ontology:constraint_beneficiary(federation_membership_treaty__sovereignty_primary, host_state_welfare_administrations).
narrative_ontology:constraint_beneficiary(federation_membership_treaty__sovereignty_primary, incumbent_host_workforce).
narrative_ontology:constraint_beneficiary(federation_membership_treaty__sovereignty_primary, employers_and_labor_recruiters).
narrative_ontology:constraint_victim(federation_membership_treaty__sovereignty_primary, mobile_workers).
narrative_ontology:constraint_victim(federation_membership_treaty__sovereignty_primary, mobile_worker_family_members).
narrative_ontology:constraint_vindicates(federation_membership_treaty__sovereignty_primary, member_state_consent_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Negotiate and ratify the treaty's mobility provisions, transpose them into national law, and administer the declared derogations for public policy, public security, and welfare access. They answer to national electorates and can reopen the treaty only collectively; unilateral withdrawal is legally available but economically and politically costly. They collect the legitimacy benefit of being seen to protect national labor and welfare systems while administering the same mobility regime their courts enforce.
narrative_ontology:constraint_stakeholder(federation_membership_treaty__sovereignty_primary, member_state_governments, agenda_setter,
    institutional, generational, constrained, continental).
narrative_ontology:stakeholder_secondary_role(federation_membership_treaty__sovereignty_primary, member_state_governments, beneficiary).

% Interprets the mobility clauses and the citizenship directive, deciding when national restrictions on residence and benefits are justified. Its case law has widened welfare exclusions for non-working movers in some periods and narrowed them in others; it depends on national courts and administrations to give its judgments effect and cannot enforce them alone.
narrative_ontology:constraint_stakeholder(federation_membership_treaty__sovereignty_primary, federal_court_of_justice, agenda_setter,
    institutional, generational, constrained, continental).

% Assess residence, contribution, and habitual-residence conditions for social assistance, housing support, and child benefits. They receive tax and contribution flows from employed movers and bear support costs for those who claim assistance; the conditional-access rules give them screening discretion that national courts review case by case.
narrative_ontology:constraint_stakeholder(federation_membership_treaty__sovereignty_primary, host_state_welfare_administrations, beneficiary,
    institutional, generational, constrained, national).

% Works in sectors where mobile labor is concentrated. In this reading they are the protected party: restrictions on access are justified as protection for wages, housing, and public services. Their actual incidence is contested -- they may gain from wage stabilization or lose from the same labor-market pressures that employers absorb -- and they can vote but cannot change the treaty individually.
narrative_ontology:constraint_stakeholder(federation_membership_treaty__sovereignty_primary, incumbent_host_workforce, beneficiary,
    moderate, biographical, constrained, national).

% Recruit across the federation for shortages in construction, agriculture, care, and logistics. They obtain a mobile workforce without bearing the welfare or housing costs that fall on host municipalities, and they can shift operations or recruit from another member state when one state restricts access, which leaves them relatively indifferent to the restriction side of this reading.
narrative_ontology:constraint_stakeholder(federation_membership_treaty__sovereignty_primary, employers_and_labor_recruiters, beneficiary,
    organized, biographical, arbitrage, continental).

% Move between member states for work. They can take jobs anywhere in the federation, but access to social assistance, housing, and family benefits depends on residence, contribution history, and administrative discretion in the host state. Returning home often means losing the job, and staying without work risks losing status; language and qualification-recognition barriers persist.
narrative_ontology:constraint_stakeholder(federation_membership_treaty__sovereignty_primary, mobile_workers, payer,
    moderate, biographical, constrained, continental).

% Accompany or join a worker across borders, with rights that depend on the worker's status and on the host state's interpretation of dependency and residence conditions. They have the least voice in the treaty's administration and the least ability to leave if the family's status is denied.
narrative_ontology:constraint_stakeholder(federation_membership_treaty__sovereignty_primary, mobile_worker_family_members, payer,
    powerless, biographical, constrained, continental).

% Live and work in the federation under national immigration law rather than the mobility charter. They would have things to say about why mobility rights attach to federation citizenship instead of residence or labor, but they are outside the treaty's discussion; their exclusion is what gives the mobility right its boundary.
narrative_ontology:constraint_stakeholder(federation_membership_treaty__sovereignty_primary, third_country_nationals, excluded,
    powerless, biographical, trapped, global).

narrative_ontology:fixing_cost_class(federation_membership_treaty__sovereignty_primary, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Coordinates the federation's labor market and social security systems: workers move to where the work is without needing a permit in each state, qualifications and pension entitlements travel with them, and host welfare systems get a common set of residence rules instead of a separate set per member state. It also coordinates the political settlement that makes mutual recognition ratifiable at all -- states must be able to see their labor and welfare systems as protected, or they would not have delegated mobility in the first place.
% TRANSFER_FUNCTION: Moves labor from high-unemployment to low-unemployment regions, wages and tax contributions from mobile workers into host systems, welfare entitlements between national social security systems, and regulatory authority from member states into the shared treaty framework. The restriction side of the same arrangement moves access rights away from recent arrivals and toward settled residents and host administrations.
% ABSENT_VOICES: Third-country nationals live in the same labor markets but outside the mobility charter and have no seat in it; home municipalities of sending regions bear the social costs of out-migration without a seat; mobile workers' families are present only through the worker whose status determines theirs. The strongest absent voice is the future migrant: the debate is conducted by settled populations about people not yet admitted.
% DISAPPEARANCE_RATIONALE: If the treaty's mobility provisions vanished overnight, member states would re-erect work permits, residence registrations, and separate social-security systems; millions of workers and families would face status changes; cross-border regions, health-care reciprocity, and pension portability would fragment; labor shortages in aging states would deepen while sending regions would lose remittance flows. The federation labor market is not a natural object that would re-form itself -- it is held together by the treaty's recognition machinery.
% FOUNDING_PROBLEM: How to build a common market in labor without dismantling the national welfare states and labor standards that give market integration political legitimacy -- the post-war compromise of liberalized exchange inside protected social systems, extended from goods and capital to people.
% FOUNDING_PROBLEM_CORROBORATION: Member-state governments and their electorates attest that the problem is live, citing welfare access, wage pressure, and housing. The federal court's welfare case law corroborates that the tension is legally real rather than invented. Independent fiscal research from outside the benefiting parties finds that employed mobile workers are net contributors, corroborating the opposite conclusion -- that the welfare-magnet problem is smaller than its political salience. Both sides have outside corroboration, which is why the status is contested rather than live or dead.
narrative_ontology:disappearance_verdict(federation_membership_treaty__sovereignty_primary, world_rearranges).
narrative_ontology:founding_problem_status(federation_membership_treaty__sovereignty_primary, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(federation_membership_treaty__sovereignty_primary, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(federation_membership_treaty__sovereignty_primary, 'none', 1).
narrative_ontology:epsilon_provenance(federation_membership_treaty__sovereignty_primary, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(federation_membership_treaty__sovereignty_primary_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(federation_membership_treaty__sovereignty_primary, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(federation_membership_treaty__sovereignty_primary_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.58: the arrangement moves real resources and rights -- labor, tax and social contributions, welfare entitlements, regulatory authority -- and the transfer is not symmetric. Suppression is 0.55 rather than higher because exits exist in law for both sides (a worker can return home or move again; a state can withdraw), but both are costly, and the day-to-day coercion is administrative: residence conditions, benefit exclusions, registration, and deportation. Theater is 0.40: welfare screening is a real function, but the welfare-magnet premise that justifies much of the machinery is contested by fiscal evidence, and the same restriction coexists with employers' continued access to labor, so part of the activity defends a claim rather than a system. Accessibility collapse is 0.50: once the regime is understood, alternatives for a worker (another member state, non-federation routes, informal work) persist but are narrowed by language, qualification recognition, and family status. Resistance is 0.60: the arrangement is contested from both directions -- movers' litigation and advocacy, sending states and employers on one side, sovereignty movements demanding more restriction on the other -- which is itself evidence that the arrangement is a compromise rather than a pure structure. Claim and metrics are independent authored facts: the claim is tangled_rope because coordination and asymmetric extraction share the same machinery, and the metrics are what they are. The temporal series run on one shared grid (0, 6, 12, 18, 24, 30) so every metric is authored at every point; suppression_requirement is tracked because the interval contains real enforcement-capacity change (welfare exclusions after the case law, internal border controls, pandemic restrictions, withdrawal).
 *
 * PERSPECTIVAL GAP:
 *   From the member-state and host-administration seats the arrangement looks like coordination that has been partially captured by mobility rights: states agreed to mutual recognition and now face claims they say they never consented to. From the mobile-worker seat the same arrangement is a status hierarchy -- the right to work is broad, the right to support is discretionary, and the sanction for losing work is losing residence. From the employer seat it is a labor-supply channel with welfare and housing costs externalized. Third-country nationals see the boundary from outside: a mobility right that attaches to federation citizenship rather than to residence or labor. The engine computes each seat's classification from power and exit; the authored claim does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   Member-state governments, welfare administrations, incumbent workers, and employers are declared beneficiaries; they get low d and damped (or inverted) effective extraction. Mobile workers and their families are declared victims; they get high d and amplified extraction, and their constrained exit keeps them nearer the full-target end than a mover with arbitrage-grade alternatives would be. Employers are beneficiaries with arbitrage exit, so their d sits at the far beneficiary end. Third-country nationals are outside the charter rather than governed by it -- they are listed as excluded so the boundary is visible -- and their position is shaped by national immigration law, not by this constraint. No directionality overrides are declared: the beneficiary and victim declarations already differentiate the seats, and an override keyed to a power atom would apply to agents holding opposite roles (both institutional seats, both moderate seats).
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem -- labor mobility inside protected welfare states -- is contested rather than dead. If the welfare-magnet premise is weak (as fiscal research suggests) while labor-shortage pressure in aging member states grows, the restriction machinery could drift toward a piton: maintained because fixing costs more than bearing, with theater rising and extraction falling. The evidence does not yet show that: the arrangement still coordinates a real labor market, the extraction is still actively defended, and concentrated seats still profit -- the tangled-rope signature rather than the piton signature (no concentrated beneficiary, diffuse costs). The classification keeps the arrangement as a tangled rope while recording the rising theater trajectory. The restriction-incidence omega is the observational key: if employers rather than incumbent workers capture the gains, the protective mandate is closer to a cover story than to a live function, and the piton reading of the restriction machinery gains support.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_position,
    'This constraint is one reading (sovereignty_primary) of the kernel federation_membership_treaty. Where exactly do the sibling readings (integration_primary, subsidiarity_balance) locate the disagreement, and how would the structure change under them?',
    'Generate the sibling stories and compare beneficiary and victim sets and epsilon. Integration_primary treats mobility as constitutive, which would move member states from beneficiary toward target and lower epsilon; subsidiarity_balance keeps both parties in play under proportionality review, which would split the beneficiary set and soften the consent premise.',
    'If the readings converge structurally, the kernel is a difference of emphasis. If they diverge in beneficiary and victim composition, the same treaty text instantiates genuinely different constraints depending on which reading the administrator holds.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_position, conceptual, 'Committer structure: one reading of the federation_membership_treaty kernel; the disagreement is located in the default rule (consent-first vs right-first vs proportionality).').

omega_variable(
    welfare_magnet_empirics,
    'Do mobile workers impose net fiscal costs on host welfare systems, or are they net contributors -- that is, is the protective premise of this reading empirically well grounded?',
    'Fiscal-incidence studies of mobile workers across member states; comparison of benefit claims by movers with their tax and contribution payments; natural experiments from states that tightened access.',
    'If movers are net contributors, host welfare administrations and governments are beneficiaries mainly of political legitimacy rather than of material transfers, and the extractive component shifts from host states toward movers. If they are net costs, the reading''s protective claim is materially grounded and the tangled-rope extraction runs the other way.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(welfare_magnet_empirics, empirical, 'Whether the welfare-protection premise is materially true.').

omega_variable(
    restriction_incidence,
    'Who actually captures the gains from restricting access to benefits and labor markets -- incumbent workers, employers, or host governments?',
    'Wage and employment data in high-mobility sectors; distributional analysis of enforcement and of benefit savings; comparison of states with and without restrictions.',
    'If employers capture the gains through labor-supply discipline rather than incumbent workers, the protective justification is partly a cover story and the receipt of gain moves toward the employer seat. If incumbent workers capture, the reading''s beneficiary framing holds.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(restriction_incidence, empirical, 'Which seat the restriction''s gains accrue to.').

omega_variable(
    consent_vs_right_characterization,
    'Is member-state consent a genuine treaty reservation (a sovereign precondition) or an administrative discretion that erodes a citizenship right -- that is, is the arrangement a tangled rope or a snare from the mobile worker''s seat?',
    'Doctrinal analysis of the mobility charter and the court''s welfare case law; comparison with other federal systems where mobility is constitutionalized differently.',
    'If consent is a genuine reservation, the worker''s position is a bounded right with legitimate conditions (tangled rope). If it is discretion dressed as consent, the worker''s seat is closer to a snare, with exits suppressed and the coordination story as cover.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(consent_vs_right_characterization, conceptual, 'Whether consent is a structural reservation or discretionary erosion of a right.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(federation_membership_treaty__sovereignty_primary, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(federation_membership_sovereignty_tr_t0, federation_membership_treaty__sovereignty_primary, theater_ratio, 0, 0.2).
narrative_ontology:measurement(federation_membership_sovereignty_tr_t6, federation_membership_treaty__sovereignty_primary, theater_ratio, 6, 0.26).
narrative_ontology:measurement(federation_membership_sovereignty_tr_t12, federation_membership_treaty__sovereignty_primary, theater_ratio, 12, 0.31).
narrative_ontology:measurement(federation_membership_sovereignty_tr_t18, federation_membership_treaty__sovereignty_primary, theater_ratio, 18, 0.36).
narrative_ontology:measurement(federation_membership_sovereignty_tr_t24, federation_membership_treaty__sovereignty_primary, theater_ratio, 24, 0.39).
narrative_ontology:measurement(federation_membership_sovereignty_tr_t30, federation_membership_treaty__sovereignty_primary, theater_ratio, 30, 0.4).

% Extraction over time
narrative_ontology:measurement(federation_membership_sovereignty_be_t0, federation_membership_treaty__sovereignty_primary, base_extractiveness, 0, 0.42).
narrative_ontology:measurement(federation_membership_sovereignty_be_t6, federation_membership_treaty__sovereignty_primary, base_extractiveness, 6, 0.47).
narrative_ontology:measurement(federation_membership_sovereignty_be_t12, federation_membership_treaty__sovereignty_primary, base_extractiveness, 12, 0.51).
narrative_ontology:measurement(federation_membership_sovereignty_be_t18, federation_membership_treaty__sovereignty_primary, base_extractiveness, 18, 0.55).
narrative_ontology:measurement(federation_membership_sovereignty_be_t24, federation_membership_treaty__sovereignty_primary, base_extractiveness, 24, 0.57).
narrative_ontology:measurement(federation_membership_sovereignty_be_t30, federation_membership_treaty__sovereignty_primary, base_extractiveness, 30, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(federation_membership_sovereignty_su_t0, federation_membership_treaty__sovereignty_primary, suppression_requirement, 0, 0.32).
narrative_ontology:measurement(federation_membership_sovereignty_su_t6, federation_membership_treaty__sovereignty_primary, suppression_requirement, 6, 0.38).
narrative_ontology:measurement(federation_membership_sovereignty_su_t12, federation_membership_treaty__sovereignty_primary, suppression_requirement, 12, 0.44).
narrative_ontology:measurement(federation_membership_sovereignty_su_t18, federation_membership_treaty__sovereignty_primary, suppression_requirement, 18, 0.5).
narrative_ontology:measurement(federation_membership_sovereignty_su_t24, federation_membership_treaty__sovereignty_primary, suppression_requirement, 24, 0.53).
narrative_ontology:measurement(federation_membership_sovereignty_su_t30, federation_membership_treaty__sovereignty_primary, suppression_requirement, 30, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(federation_membership_treaty__sovereignty_primary, resource_allocation).
narrative_ontology:affects_constraint(federation_membership_treaty__sovereignty_primary, federation_membership_treaty__integration_primary).
narrative_ontology:affects_constraint(federation_membership_treaty__sovereignty_primary, federation_membership_treaty__subsidiarity_balance).

% DUAL FORMULATION NOTE:
% The three stories are readings of one treaty kernel. They share the text and the institutional actors but differ in the default rule: right-first (integration_primary), consent-first (sovereignty_primary), proportionality (subsidiarity_balance). Their epsilon values differ because the same referent arrangement is assessed from different seats -- what is coordination to an integrationist is extraction from the sovereignist's seat. They are linked rather than merged because each reading has a stable, different beneficiary and victim structure.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
