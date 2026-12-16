% ============================================================================
% CONSTRAINT STORY: manifesto_revolutionary_method__democratic_gradualism_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_manifesto_revolutionary_method__democratic_gradualism_reading, []).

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
    narrative_ontology:suppression_profile/2,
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
 *   constraint_id: manifesto_revolutionary_method__democratic_gradualism_reading
 *   human_readable: Democratic Gradualist Road to Socialism (electoral majority and incremental institutional reform)
 *   domain: political philosophy / revolutionary theory / historical materialism
 *
 * SUMMARY:
 *   The democratic-gradualist reading of the Manifesto's revolutionary method
 *   holds that the working class can win power through the institutions of
 *   liberal democracy: an electoral majority, unions, and incremental
 *   legislation that transforms ownership and governance step by step. Its
 *   warrant is the Manifesto's own recognition of the English, American and
 *   Dutch paths and its enthusiasm for the suffrage gains of the 1860s-80s;
 *   its practice is the mass party plus the union federation rather than the
 *   barricade. The constraint this reading instantiates is the standing
 *   arrangement it actually operates: a parliamentary-labor settlement in
 *   which working-class votes and dues sustain party and union institutions,
 *   welfare provisions and labor rights flow back, and the pace of change is
 *   bounded by what organized capital tolerates and by the discipline the
 *   apparatus applies to its own left. Following the epsilon-referent rule
 *   for kernel readings, epsilon is assessed for that arrangement as it
 *   operated, not for the socialist society it promises.
 *
 * KEY AGENTS:
 *   - social_democratic_party_apparatus: agenda setter and beneficiary (institutional/constrained) - administers the electoral road and collects its offices
 *   - trade_union_federations: beneficiary (organized/constrained) - bargains within the property order the road preserves
 *   - organized_capital: beneficiary (powerful/arbitrage) - retains property and sets the reform ceiling by investment decision
 *   - industrial_wage_earners: payer and beneficiary (moderate/constrained) - receives welfare provisions, bears the pace and the discipline
 *   - revolutionary_militants: payer (organized/constrained) - organized as 'adventurists' and suppressed
 *   - colonial_labor_subjects: excluded (powerless/trapped) - outside the franchise and the settlement
 *   - marxist_critics: observer (analytical/analytical) - reads the arrangement from outside its beneficiary set
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(manifesto_revolutionary_method__democratic_gradualism_reading, 0.4).
domain_priors:suppression_score(manifesto_revolutionary_method__democratic_gradualism_reading, 0.55).
domain_priors:theater_ratio(manifesto_revolutionary_method__democratic_gradualism_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(manifesto_revolutionary_method__democratic_gradualism_reading, extractiveness, 0.4).
narrative_ontology:constraint_metric(manifesto_revolutionary_method__democratic_gradualism_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(manifesto_revolutionary_method__democratic_gradualism_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(manifesto_revolutionary_method__democratic_gradualism_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(manifesto_revolutionary_method__democratic_gradualism_reading, resistance, 0.5).

% --- Constraint claim ---
narrative_ontology:constraint_claim(manifesto_revolutionary_method__democratic_gradualism_reading, tangled_rope).
narrative_ontology:human_readable(manifesto_revolutionary_method__democratic_gradualism_reading, "Democratic Gradualist Road to Socialism (electoral majority and incremental institutional reform)").
narrative_ontology:topic_domain(manifesto_revolutionary_method__democratic_gradualism_reading, "political philosophy / revolutionary theory / historical materialism").

domain_priors:requires_active_enforcement(manifesto_revolutionary_method__democratic_gradualism_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(manifesto_revolutionary_method__democratic_gradualism_reading, '80a97dbf-c865-4b38-8d5e-d21c58930668').
narrative_ontology:cs_kernel_codification('80a97dbf-c865-4b38-8d5e-d21c58930668', fixed_text).
narrative_ontology:cs_authority_grounding('80a97dbf-c865-4b38-8d5e-d21c58930668', practice).
narrative_ontology:cs_interpretation_layer_present('80a97dbf-c865-4b38-8d5e-d21c58930668').
narrative_ontology:cs_reading_relation('80a97dbf-c865-4b38-8d5e-d21c58930668', manifesto_revolutionary_method__vanguard_rupture_reading, coexists_with).
narrative_ontology:cs_reading_relation('80a97dbf-c865-4b38-8d5e-d21c58930668', manifesto_revolutionary_method__council_communist_reading, influences).
narrative_ontology:cs_axiom('80a97dbf-c865-4b38-8d5e-d21c58930668', foundational, existing_democratic_state_usable_vehicle).
narrative_ontology:cs_axiom_status(existing_democratic_state_usable_vehicle, holdable).
narrative_ontology:cs_axiom_grounding('80a97dbf-c865-4b38-8d5e-d21c58930668', existing_democratic_state_usable_vehicle, instrumental).
narrative_ontology:cs_axiom('80a97dbf-c865-4b38-8d5e-d21c58930668', foundational, electoral_majority_confers_legitimate_mandate).
narrative_ontology:cs_axiom_status(electoral_majority_confers_legitimate_mandate, holdable).
narrative_ontology:cs_axiom_grounding('80a97dbf-c865-4b38-8d5e-d21c58930668', electoral_majority_confers_legitimate_mandate, conventional).
narrative_ontology:cs_axiom('80a97dbf-c865-4b38-8d5e-d21c58930668', secondary, proletarianization_yields_socialist_majority).
narrative_ontology:cs_axiom_status(proletarianization_yields_socialist_majority, overridden).
narrative_ontology:cs_axiom_grounding('80a97dbf-c865-4b38-8d5e-d21c58930668', proletarianization_yields_socialist_majority, empirically_contingent).
narrative_ontology:cs_reference_frame('80a97dbf-c865-4b38-8d5e-d21c58930668', electoral_road_to_socialism).
narrative_ontology:cs_drift_state('80a97dbf-c865-4b38-8d5e-d21c58930668', contemporary_social_democracy, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('80a97dbf-c865-4b38-8d5e-d21c58930668', '').
narrative_ontology:cs_kernel_id(manifesto_revolutionary_method__democratic_gradualism_reading, manifesto_revolutionary_method).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(manifesto_revolutionary_method__democratic_gradualism_reading, social_democratic_party_apparatus).
narrative_ontology:constraint_beneficiary(manifesto_revolutionary_method__democratic_gradualism_reading, trade_union_federations).
narrative_ontology:constraint_beneficiary(manifesto_revolutionary_method__democratic_gradualism_reading, organized_capital).
narrative_ontology:constraint_victim(manifesto_revolutionary_method__democratic_gradualism_reading, revolutionary_militants).
narrative_ontology:constraint_victim(manifesto_revolutionary_method__democratic_gradualism_reading, industrial_wage_earners).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(manifesto_revolutionary_method__democratic_gradualism_reading, industrial_wage_earners).
narrative_ontology:constraint_vindicates(manifesto_revolutionary_method__democratic_gradualism_reading, parliamentary_mandate_legitimacy).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Runs the gradualist strategy: contests elections, drafts and administers reform legislation, negotiates with employers and the state, holds ministerial office, and disciplines the party's left wing. Dues, offices, patronage and agenda control flow to it from the arrangement. Exit is constrained because its staff, career structure and institutional standing are bound to the parliamentary road; abandoning the road would dissolve the organization it has built.
narrative_ontology:constraint_stakeholder(manifesto_revolutionary_method__democratic_gradualism_reading, social_democratic_party_apparatus, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(manifesto_revolutionary_method__democratic_gradualism_reading, social_democratic_party_apparatus, beneficiary).

% Bargains collectively over wages, hours and social insurance with employer associations, relying on the legal protections the party secures and on members' dues. Recognition, stable revenue and bargaining authority flow to it. Its leverage depends on the survival of the property order it bargains within, which gives it a stake in the gradualist pace. Members can leave, but the federation's position is tied to the legal framework it helped build.
narrative_ontology:constraint_stakeholder(manifesto_revolutionary_method__democratic_gradualism_reading, trade_union_federations, beneficiary,
    organized, biographical, constrained, national).

% Retains ownership and managerial control throughout the reformist period. Can invest, disinvest, relocate or withhold credit, and so sets the effective ceiling on redistribution. Property law, market order and constitutional continuity work in its favor, and it can exit or refuse when reform exceeds its tolerance, though it also pays taxes and bears regulation.
narrative_ontology:constraint_stakeholder(manifesto_revolutionary_method__democratic_gradualism_reading, organized_capital, beneficiary,
    powerful, generational, arbitrage, national).

% Vote the reformist ticket, pay dues, and receive pensions, insurance and labor protections in return. They experience the pace as slow and the terms as set elsewhere, have little direct control over the bargaining that distributes the gains, and can be disciplined for wildcat action. Leaving the labor market or the party is costly, and no rival vehicle offers a comparably funded welfare apparatus.
narrative_ontology:constraint_stakeholder(manifesto_revolutionary_method__democratic_gradualism_reading, industrial_wage_earners, payer,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(manifesto_revolutionary_method__democratic_gradualism_reading, industrial_wage_earners, beneficiary).

% Organize strikes, workplace councils and anti-war agitation that the party and unions treat as 'adventurism'. They face expulsion, police action and, at the extreme, paramilitary violence; the organizational capacity they build is what the arrangement's enforcement exists to contain. Leaving the party is possible but costs them their networks, platforms and sometimes their safety.
narrative_ontology:constraint_stakeholder(manifesto_revolutionary_method__democratic_gradualism_reading, revolutionary_militants, payer,
    organized, biographical, constrained, national).

% Were outside the franchise, the social insurance system and the union bargaining that constituted the reformist majority; their surplus helped fund the metropolitan settlement. They had no voice in the institutions through which that majority was exercised and would object that the democratic mandate rested on their exclusion. There is no exit from the imperial economy that structured their lives.
narrative_ontology:constraint_stakeholder(manifesto_revolutionary_method__democratic_gradualism_reading, colonial_labor_subjects, excluded,
    powerless, generational, trapped, global).

% Analyze the arrangement from outside: the critique of the parliamentary road, the oligarchy thesis, and comparative evidence on reformist governments. They neither collect its gains nor bear its costs directly, but their analysis shapes how militants and workers perceive the road.
narrative_ontology:constraint_stakeholder(manifesto_revolutionary_method__democratic_gradualism_reading, marxist_critics, observer,
    analytical, civilizational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(manifesto_revolutionary_method__democratic_gradualism_reading, social_democratic_party_apparatus).
narrative_ontology:fixing_cost_class(manifesto_revolutionary_method__democratic_gradualism_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Aggregates dispersed working-class interests into a single electoral and organizational vehicle, provides social insurance and legal protection, enables orderly transfer of office, and sustains collective bargaining institutions.
% TRANSFER_FUNCTION: Moves votes, dues and organizational loyalty from wage earners into party and union institutions, and moves welfare benefits, pensions and legal protections back to workers; also routes radical dissent into legislative channels and transfers militants' organizational capacity into disciplinary apparatus.
% ABSENT_VOICES: Colonial labor subjects outside the franchise, unorganized workers in domestic and informal economies, and revolutionary militants expelled from the party. They would object that the democratic majority was constituted by exclusion and that the road's ceiling is set by capital's veto rather than by the mandate; they are absent because the institutions that exercised the majority were built without them.
% DISAPPEARANCE_RATIONALE: Without the arrangement, the welfare-state settlements, union recognition regimes and parliamentary parties of labor would not exist in their current form; the workers' movement would reorganize around other vehicles (councils, unions, insurrectionary parties) and the constitutional labor settlement would be renegotiated from scratch.
% FOUNDING_PROBLEM: How can the working class achieve political power in states where it lacks arms and administrative control, when insurrection invites annihilation but universal suffrage offers a legal path?
% FOUNDING_PROBLEM_CORROBORATION: The party and union apparatus attest the problem is live and the road is working, but that is the beneficiary's own testimony. Outside the beneficiary set: Marxist critics and comparative political economists attest that the road delivers redistribution without ownership transformation; labor historians attest the 1914 war-credits vote and the 1933 Enabling Act as the road's failures under pressure; colonial subjects attest the founding problem never included them. No one outside the beneficiary set attests that the road has achieved its stated goal.
narrative_ontology:disappearance_verdict(manifesto_revolutionary_method__democratic_gradualism_reading, world_rearranges).
narrative_ontology:founding_problem_status(manifesto_revolutionary_method__democratic_gradualism_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(manifesto_revolutionary_method__democratic_gradualism_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(manifesto_revolutionary_method__democratic_gradualism_reading, 'none', 1).
narrative_ontology:epsilon_provenance(manifesto_revolutionary_method__democratic_gradualism_reading, 0.4, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(manifesto_revolutionary_method__democratic_gradualism_reading_tests).
:- end_tests(manifesto_revolutionary_method__democratic_gradualism_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.40) is moderate because the arrangement both transfers and extracts: real pensions, insurance and labor law flow to workers, while dues and votes flow to the apparatus and organizational capacity is taken from the militant left. Suppression (0.55) is a raw structural property and is not scaled: expulsions, police action, paramilitary collaboration in 1919, union discipline of wildcats and postwar anti-communist purges are all coercion applied to alternatives. Theater (0.45) is substantial but not dominant: congress resolutions on socialism increasingly decouple from the administered practice, which is why the constraint reads as a hybrid rather than an inertia case. Accessibility collapse (0.45) is middling: council and insurrectionary alternatives were foreclosed inside this framework but survived outside it. Resistance (0.50) comes from two directions at once, militants on the left and capital on the right. The two series share one time grid (1891, 1914, 1919, 1933, 1945, 1959, 1999, 2024) so each metric is authored at every examined point, and the 2024 values equal the base properties. Claim and metrics are authored independently: the claim is tangled rope, and the metrics are what I believe the historical record shows.
 *
 * PERSPECTIVAL GAP:
 *   Seats should diverge sharply. From the party apparatus, the road is a vehicle it built and maintains. From the union federation, it is a stable bargaining order. From organized capital, it is a manageable constitutional arrangement whose exit option does most of the work. From revolutionary militants, it is an enforced exclusion backed by the same democratic legitimacy that expelled them. From wage earners, it is partial gain at a pace set elsewhere. From colonial subjects, the democratic majority that legitimates the whole arrangement was constituted by their exclusion. The engine computes each seat's type from power and exit options; the authored claim does not adjudicate between these perspectives.
 *
 * DIRECTIONALITY LOGIC:
 *   The beneficiaries are the seats that collect without bearing the road's coercive costs: the party apparatus (offices, dues, agenda control), the union federations (recognition, stable revenue) and organized capital (property continuity, investment veto); they should derive near the beneficiary end, with capital lowest because its arbitrage exit lets it leave. The targets are the seats that bear the cost: revolutionary militants are victims with constrained exit, so they should derive near the full-target end; industrial wage earners are declared in both arrays (they receive welfare and pay the pace and the discipline), so they should derive near the middle; colonial labor subjects sit outside the settlement altogether and their exclusion is one of the arrangement's externalized costs. The asymmetry between capital's formal outsider position and its low effective d is the point: it does not administer the road but it bounds it.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate question is whether the electoral road still serves its founding problem or has atrophied into administration. If the road cannot reach ownership transformation against capital's veto, the mandate is dead while the coordination functions (pensions, bargaining, peaceful transfer) remain, which is exactly the case where a careless reading would flip between rope and snare. Claiming tangled rope keeps both facts: the coordination is genuine (world_rearranges on disappearance) and the extraction is genuine (militants suppressed, pace bounded by capital). The R5 mismatch test does not flag a zombie here because founding_problem_status is contested, not dead; if the evidence showed the founding problem dead while the arrangement persisted, the same verdict would flag capture and cross-check against the theater ratio.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    reading_frame_under_determination,
    'Is this reading the only defensible reading of the Manifesto''s method, or does the kernel under-determine its readings?',
    'Close reading of the text''s suffrage passages alongside its forcible-overthrow passages, compared with the practices of the movements that claimed the text.',
    'If the kernel under-determines the readings, this constraint''s classification is a property of the reading''s practice rather than of the text, and the sibling readings would be equally faithful instantiations rather than misreadings.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(reading_frame_under_determination, conceptual, 'Framing under-determination: one reading of manifesto_revolutionary_method among siblings that disagree about the vehicle for working-class power.').

omega_variable(
    transformation_vs_redistribution,
    'Can an electoral majority carry through ownership transformation against capital''s investment veto, or does the road deliver only redistribution inside the existing property order?',
    'Comparative cases of reformist governments under capital flight (Chile 1973, France 1981, Sweden''s wage-earner funds) against the durable gains of the settlement (pensions, labor law, insurance).',
    'If only redistribution is achievable, the coordination function is real but bounded and the extraction from militants buys an administration that cannot reach its stated goal; if transformation is achievable, the same extraction buys a genuine transition.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(transformation_vs_redistribution, empirical, 'Whether the electoral road can transform ownership or only redistribute within it.').

omega_variable(
    suppression_necessity,
    'Is the suppression of revolutionary militants intrinsic to the gradualist method, or contingent on war and anti-communist alignment?',
    'Compare high-suppression moments (1919, 1933, 1945-50) with united-front cooperation and with parties that retained a revolutionary wing; examine whether the apparatus''s discipline tracks doctrinal necessity or external pressure.',
    'If intrinsic, the constraint moves toward snare; if contingent, the authored suppression overstates the method''s coerciveness and the constraint moves toward rope.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(suppression_necessity, empirical, 'Whether the coercion applied to alternatives is intrinsic to the method or historically contingent.').

omega_variable(
    apparatus_capture,
    'Is the party and union apparatus a vehicle for working-class power, or has it become the arrangement''s chief collector at the members'' expense?',
    'Compare membership composition, leadership turnover and policy responsiveness across social democratic parties and union federations; audit where dues and offices actually go.',
    'If captured, the gain flow is the apparatus rather than the workers and the constraint is snare-flavored; if a vehicle, the coordination function extends to the members and the extraction is transitional.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(apparatus_capture, empirical, 'Whether the apparatus carrying the road is a vehicle for its members or a collector in its own right.').

omega_variable(
    drift_direction_ambiguity,
    'Is the contemporary gap between the electoral road and its practice best described as practice drift, authority erosion, or revival pressure?',
    'Track party programs, membership and policy outcomes over the last three decades; distinguish administration from renewed socialist mobilization within the same parties.',
    'The drift state''s direction and magnitude feed the foreclosure computation; a different reading of the evidence would change whether the road''s axioms are treated as challenged or intact.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(drift_direction_ambiguity, conceptual, 'Under-determination of the drift_state direction for the contemporary moment.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(manifesto_revolutionary_method__democratic_gradualism_reading, 1891, 2024).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(mani_tr_t1891, manifesto_revolutionary_method__democratic_gradualism_reading, theater_ratio, 1891, 0.2).
narrative_ontology:measurement(mani_tr_t1914, manifesto_revolutionary_method__democratic_gradualism_reading, theater_ratio, 1914, 0.35).
narrative_ontology:measurement(mani_tr_t1919, manifesto_revolutionary_method__democratic_gradualism_reading, theater_ratio, 1919, 0.4).
narrative_ontology:measurement(mani_tr_t1933, manifesto_revolutionary_method__democratic_gradualism_reading, theater_ratio, 1933, 0.48).
narrative_ontology:measurement(mani_tr_t1945, manifesto_revolutionary_method__democratic_gradualism_reading, theater_ratio, 1945, 0.28).
narrative_ontology:measurement(mani_tr_t1959, manifesto_revolutionary_method__democratic_gradualism_reading, theater_ratio, 1959, 0.45).
narrative_ontology:measurement(mani_tr_t1999, manifesto_revolutionary_method__democratic_gradualism_reading, theater_ratio, 1999, 0.5).
narrative_ontology:measurement(mani_tr_t2024, manifesto_revolutionary_method__democratic_gradualism_reading, theater_ratio, 2024, 0.45).

% Extraction over time
narrative_ontology:measurement(mani_be_t1891, manifesto_revolutionary_method__democratic_gradualism_reading, base_extractiveness, 1891, 0.3).
narrative_ontology:measurement(mani_be_t1914, manifesto_revolutionary_method__democratic_gradualism_reading, base_extractiveness, 1914, 0.45).
narrative_ontology:measurement(mani_be_t1919, manifesto_revolutionary_method__democratic_gradualism_reading, base_extractiveness, 1919, 0.55).
narrative_ontology:measurement(mani_be_t1933, manifesto_revolutionary_method__democratic_gradualism_reading, base_extractiveness, 1933, 0.5).
narrative_ontology:measurement(mani_be_t1945, manifesto_revolutionary_method__democratic_gradualism_reading, base_extractiveness, 1945, 0.35).
narrative_ontology:measurement(mani_be_t1959, manifesto_revolutionary_method__democratic_gradualism_reading, base_extractiveness, 1959, 0.42).
narrative_ontology:measurement(mani_be_t1999, manifesto_revolutionary_method__democratic_gradualism_reading, base_extractiveness, 1999, 0.46).
narrative_ontology:measurement(mani_be_t2024, manifesto_revolutionary_method__democratic_gradualism_reading, base_extractiveness, 2024, 0.4).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(manifesto_revolutionary_method__democratic_gradualism_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(manifesto_revolutionary_method__democratic_gradualism_reading, identity_coordination).
narrative_ontology:affects_constraint(manifesto_revolutionary_method__democratic_gradualism_reading, manifesto_revolutionary_method__vanguard_rupture_reading).
narrative_ontology:affects_constraint(manifesto_revolutionary_method__democratic_gradualism_reading, manifesto_revolutionary_method__council_communist_reading).

% DUAL FORMULATION NOTE:
% Constraint family manifesto_revolutionary_method: one kernel (how the working class takes power), three readings emitted as separate epsilon-invariant constraints. This reading has moderate extractiveness because it preserves the existing state form and disciplines its own left; the vanguard reading places power in a party that replaces the state; the council reading places it in federated workplace assemblies. The family is linked so contamination analysis can trace how the failure of one reading changes the legitimacy conditions of the others.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
