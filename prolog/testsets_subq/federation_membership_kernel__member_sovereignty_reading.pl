% ============================================================================
% CONSTRAINT STORY: federation_membership_kernel__member_sovereignty_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_federation_membership_kernel__member_sovereignty_reading, []).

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
 *   constraint_id: federation_membership_kernel__member_sovereignty_reading
 *   human_readable: Member-State Bounded Free Movement Regime
 *   domain: political_economy/federalism/migration_policy/welfare_state
 *
 * SUMMARY:
 *   This is one reading of the federation-membership kernel. In this reading,
 *   movement rights inside a federation are not freestanding rights but
 *   bounded claims: they operate within the fiscal and labour-market capacity
 *   of the receiving member state, and member states keep authority to
 *   exclude persons who are not economically active and to protect the
 *   institutions of social solidarity their welfare settlements rest on. The
 *   arrangement under contest is the federation's free-movement regime as
 *   actually administered: residence registration, habitual-residence tests,
 *   benefit eligibility, and return decisions. Read from the
 *   member-sovereignty seat it is an external discipline imposed on national
 *   welfare states by a supranational interpreter; read from the integration
 *   seat it is a fundamental right of citizenship. This file authors only the
 *   first reading, with its own extractiveness, beneficiary and victim
 *   structure, and type. It is claimed as a tangled rope: a genuine
 *   burden-sharing and labour-matching coordination that also shifts costs
 *   onto mobile individuals, especially those not economically active, and
 *   onto sending states.
 *
 * KEY AGENTS:
 *   - receiving_member_state_administrations: agenda setter (institutional/constrained) - administers residence and benefit access
 *   - receiving_state_welfare_institutions: primary beneficiary (organized/constrained) - protected solidarity budget
 *   - incumbent_low_wage_workers: beneficiary (moderate/constrained) - labour-market protection
 *   - economically_inactive_migrants: primary target (powerless/trapped) - bears exclusion and removal risk
 *   - mobile_eu_workers: secondary target (moderate/constrained) - constrained mobility, reclassification risk
 *   - sending_member_states: institutional target (institutional/constrained) - bears human-capital loss, cannot restrict exit
 *   - court_of_justice: rival agenda setter (institutional/arbitrage) - interprets the scope of movement rights
 *   - receiving_municipal_authorities: excluded (organized/constrained) - bears settlement costs, outside the balancing
 *   - labour_shortage_firms: excluded (organized/mobile) - bears labour rigidity, outside the welfare frame
 *   - comparative_welfare_state_researchers: analytical observer (analytical/analytical) - supplies contested evidence
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(federation_membership_kernel__member_sovereignty_reading, 0.55).
domain_priors:suppression_score(federation_membership_kernel__member_sovereignty_reading, 0.6).
domain_priors:theater_ratio(federation_membership_kernel__member_sovereignty_reading, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(federation_membership_kernel__member_sovereignty_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(federation_membership_kernel__member_sovereignty_reading, suppression_requirement, 0.6).
narrative_ontology:constraint_metric(federation_membership_kernel__member_sovereignty_reading, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(federation_membership_kernel__member_sovereignty_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(federation_membership_kernel__member_sovereignty_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(federation_membership_kernel__member_sovereignty_reading, tangled_rope).
narrative_ontology:human_readable(federation_membership_kernel__member_sovereignty_reading, "Member-State Bounded Free Movement Regime").
narrative_ontology:topic_domain(federation_membership_kernel__member_sovereignty_reading, "political_economy/federalism/migration_policy/welfare_state").

domain_priors:requires_active_enforcement(federation_membership_kernel__member_sovereignty_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(federation_membership_kernel__member_sovereignty_reading, '95ef79da-7deb-4dd0-819e-ba39b0dc48b4').
narrative_ontology:cs_kernel_codification('95ef79da-7deb-4dd0-819e-ba39b0dc48b4', fixed_text).
narrative_ontology:cs_authority_grounding('95ef79da-7deb-4dd0-819e-ba39b0dc48b4', lineage).
narrative_ontology:cs_interpretation_layer_present('95ef79da-7deb-4dd0-819e-ba39b0dc48b4').
narrative_ontology:cs_reading_relation('95ef79da-7deb-4dd0-819e-ba39b0dc48b4', federation_membership_kernel__integration_reading, influences).
narrative_ontology:cs_reading_relation('95ef79da-7deb-4dd0-819e-ba39b0dc48b4', federation_membership_kernel__welfare_coordination_reading, coexists_with).
narrative_ontology:cs_axiom('95ef79da-7deb-4dd0-819e-ba39b0dc48b4', foundational, member_state_welfare_competence_primacy).
narrative_ontology:cs_axiom_status(member_state_welfare_competence_primacy, holdable).
narrative_ontology:cs_axiom_grounding('95ef79da-7deb-4dd0-819e-ba39b0dc48b4', member_state_welfare_competence_primacy, conventional).
narrative_ontology:cs_axiom('95ef79da-7deb-4dd0-819e-ba39b0dc48b4', foundational, bounded_access_required_for_solidarity_sustainability).
narrative_ontology:cs_axiom_status(bounded_access_required_for_solidarity_sustainability, holdable).
narrative_ontology:cs_axiom_grounding('95ef79da-7deb-4dd0-819e-ba39b0dc48b4', bounded_access_required_for_solidarity_sustainability, empirically_contingent).
narrative_ontology:cs_reference_frame('95ef79da-7deb-4dd0-819e-ba39b0dc48b4', member_state_social_competence).
narrative_ontology:cs_drift_state('95ef79da-7deb-4dd0-819e-ba39b0dc48b4', contemporary_citizenship_jurisprudence, gap(authority_erosion, substantial, false)).
narrative_ontology:cs_created_at('95ef79da-7deb-4dd0-819e-ba39b0dc48b4', '').
narrative_ontology:cs_kernel_id(federation_membership_kernel__member_sovereignty_reading, federation_membership_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(federation_membership_kernel__member_sovereignty_reading, receiving_state_welfare_institutions).
narrative_ontology:constraint_beneficiary(federation_membership_kernel__member_sovereignty_reading, incumbent_low_wage_workers).
narrative_ontology:constraint_victim(federation_membership_kernel__member_sovereignty_reading, economically_inactive_migrants).
narrative_ontology:constraint_victim(federation_membership_kernel__member_sovereignty_reading, mobile_eu_workers).
narrative_ontology:constraint_victim(federation_membership_kernel__member_sovereignty_reading, sending_member_states).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(federation_membership_kernel__member_sovereignty_reading, mobile_eu_workers).
narrative_ontology:constraint_vindicates(federation_membership_kernel__member_sovereignty_reading, member_state_competence_over_social_policy).
narrative_ontology:constraint_vindicates(federation_membership_kernel__member_sovereignty_reading, masters_of_the_treaties_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the boundary: registers residence, applies sufficient-resources and habitual-residence tests, decides benefit eligibility, issues return decisions, and defends those decisions in litigation. Bears the welfare costs and the electoral consequences of openness, and has spent decades seeking discretion it says the treaty promised it. Exit from the arrangement is constrained by treaty law and by the court that reviews it.
narrative_ontology:constraint_stakeholder(federation_membership_kernel__member_sovereignty_reading, receiving_member_state_administrations, agenda_setter,
    institutional, generational, constrained, national).

% Collects the protection: budget and eligibility rules are shielded when inactive movers are excluded, and political sustainability depends on the perception that access is bounded. Does not set the rules and cannot leave the arrangement; receives the fiscal and legitimating benefit of the boundary, however small the fiscal benefit turns out to be.
narrative_ontology:constraint_stakeholder(federation_membership_kernel__member_sovereignty_reading, receiving_state_welfare_institutions, beneficiary,
    organized, generational, constrained, national).

% Bears the wage competition mobility creates in low-wage sectors and supports the boundary as protection. Cannot pursue higher wages elsewhere without leaving the community it lives in, and does not control the rules; benefits from a labour-market protection it did not design.
narrative_ontology:constraint_stakeholder(federation_membership_kernel__member_sovereignty_reading, incumbent_low_wage_workers, beneficiary,
    moderate, biographical, constrained, national).

% Persons who have moved and are not in work: carers, persons with disabilities, jobseekers, family members, pensioners with thin incomes. They may reside in the receiving state yet have no claim on subsistence support, and may face a return decision. Returning is often not a real option: ties, children's schooling, and a poorer home welfare system make exit costly or impossible. Bears the sharpest end of the arrangement with almost no voice in it.
narrative_ontology:constraint_stakeholder(federation_membership_kernel__member_sovereignty_reading, economically_inactive_migrants, payer,
    powerless, biographical, trapped, national).

% Move for work and contribute through employment and social contributions. They gain from mobility as labour-market matching, but carry documentation burdens, waiting periods for benefits, and the risk of reclassification as inactive if they lose their jobs, which strips entitlement. Exit is constrained: they can return home or move on, but each move costs ties and residence rights accumulated.
narrative_ontology:constraint_stakeholder(federation_membership_kernel__member_sovereignty_reading, mobile_eu_workers, payer,
    moderate, biographical, constrained, continental).
narrative_ontology:stakeholder_secondary_role(federation_membership_kernel__member_sovereignty_reading, mobile_eu_workers, beneficiary).

% Lose young and skilled residents to receiving states and cannot restrict the outflow, since exit is a right their residents hold against them. They receive remittances and gain from diaspora networks, but the human capital does not return. Institutional power on paper, structurally weak on this constraint: the boundary is set by receiving states and interpreted by the court.
narrative_ontology:constraint_stakeholder(federation_membership_kernel__member_sovereignty_reading, sending_member_states, payer,
    institutional, generational, constrained, national).

% Interprets the treaty provisions and the residence directive, and has progressively read movement as a citizenship-based right with broad equal treatment before retrenching in welfare cases. Sets the terms member states must work within; this reading contests that authority, arguing the court has converted a bounded liberty into an unbounded claim. Moves the boundary by interpretation without bearing the fiscal consequences.
narrative_ontology:constraint_stakeholder(federation_membership_kernel__member_sovereignty_reading, court_of_justice, agenda_setter,
    institutional, generational, arbitrage, continental).

% Host the arrivals: housing, schools, social services, and integration programmes are delivered locally while the boundary is set nationally and interpreted supranationally. Bears the settlement costs and is not party to the balancing between welfare capacity and labour-market protection, which is negotiated between national governments and the court.
narrative_ontology:constraint_stakeholder(federation_membership_kernel__member_sovereignty_reading, receiving_municipal_authorities, excluded,
    organized, biographical, constrained, local).

% Need workers they cannot find locally. Their interest in openness sits structurally outside the frame this reading establishes, in which mobility is weighed against welfare capacity and incumbent protection rather than against labour supply. They can relocate part of their production, which is why their objection is voiced but not decisive.
narrative_ontology:constraint_stakeholder(federation_membership_kernel__member_sovereignty_reading, labour_shortage_firms, excluded,
    organized, biographical, mobile, continental).

% Neither collect nor pay. They measure the fiscal magnitude of mobile claimants, the labour-market effects of mobility, and the human-capital flows out of sending states. Every seat cites their evidence and no seat is bound by it.
narrative_ontology:constraint_stakeholder(federation_membership_kernel__member_sovereignty_reading, comparative_welfare_state_researchers, observer,
    analytical, generational, analytical, continental).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(federation_membership_kernel__member_sovereignty_reading, receiving_state_welfare_institutions).
narrative_ontology:fixing_cost_class(federation_membership_kernel__member_sovereignty_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Coordinates welfare burden-sharing and labour-market matching across a federation of unequal social systems: it defines who pays when a person moves, preserves the political consent that keeps movement open at all, and maintains portability of social security entitlements and qualifications.
% TRANSFER_FUNCTION: Moves the cost of mobility downward onto mobile individuals: inactive movers lose subsistence entitlement and may be removed, while active workers accept documentation, waiting periods, and the risk of reclassification when they lose work. Moves human capital from sending states to receiving states, and moves discretionary authority to member-state administrations. Fiscal savings and labour-market protection accrue to receiving welfare systems and incumbent workers.
% ABSENT_VOICES: Those who bear the cost are largely absent from the balancing: economically inactive movers (carers, persons with disabilities, jobseekers, family members) have no seat where welfare capacity is weighed against labour-market protection; sending states are represented by governments that also collect remittances; receiving municipalities carry housing and service costs but sit outside the national balancing; firms needing labour are heard as an interest rather than as a party to the welfare question. Candidate-state workers have no voice at all.
% DISAPPEARANCE_RATIONALE: Residence registration, benefit coordination, and the entire administrative apparatus of intra-federation migration are organized around this boundary. If member-state bounding authority vanished overnight, receiving welfare systems would face immediate legal claims from inactive movers and national politics would likely turn sharply against openness, threatening the mobility regime itself; if the mobility regime vanished, labour markets would tighten and the federation's central promise would be lost. Either disappearance rearranges the arrangements of every seat.
% FOUNDING_PROBLEM: How to keep movement open across a federation whose member states have unequal wage levels, welfare systems, and labour markets, without dissolving the solidarity that funds those systems and without treating the federation as a single welfare state.
% FOUNDING_PROBLEM_CORROBORATION: No party inside the beneficiary set can serve as sole witness. Administrative statistics and independent migration research attest that claims by economically inactive intra-federation movers are a small fraction of social expenditure in receiving states, which undercuts the burden rationale; demographic and finance-ministry analyses from the sending states attest the human-capital loss, which supports it; the court's own retrenchment in welfare cases corroborates that the concern registered legally. Member-state governments attest the problem is still live; the integration reading's parties attest it is solved.
narrative_ontology:disappearance_verdict(federation_membership_kernel__member_sovereignty_reading, world_rearranges).
narrative_ontology:founding_problem_status(federation_membership_kernel__member_sovereignty_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(federation_membership_kernel__member_sovereignty_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(federation_membership_kernel__member_sovereignty_reading, 'none', 1).
narrative_ontology:epsilon_provenance(federation_membership_kernel__member_sovereignty_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(federation_membership_kernel__member_sovereignty_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(federation_membership_kernel__member_sovereignty_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(federation_membership_kernel__member_sovereignty_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction (0.55) is moderate because the regime is asymmetric rather than uniformly harsh: an inactive mover can lose subsistence support and face removal, while an employed mover mostly meets documentation and waiting-period costs, and the receiving welfare system gains protection. Suppression (0.6) exceeds extraction because persistence runs through administrative coercion rather than consent: registration, habitual-residence tests, benefit withdrawal, return decisions. Theater (0.3) is non-trivial but not dominant: comparative research consistently finds inactive intra-federation claimants to be a small fraction of social spending, so much of the enforcement apparatus answers to political salience rather than fiscal magnitude, while the burden-sharing function it performs is real. Accessibility collapse (0.5): alternatives persist (permanent residence after five years, worker status, family routes, return) but are slow and conditional, so understanding the constraint opens no quick exit. Resistance (0.55): the regime is actively contested by courts following the integration reading, by migrants and advocates, by sending states, and by employers facing labour shortage. Temporal series run on a single shared grid; the suppression series is authored because the interval is precisely one of enforcement-capacity build-up (registration infrastructure, benefit conditionality, return machinery).
 *
 * PERSPECTIVAL GAP:
 *   From the receiving welfare institution and the incumbent worker the same structure is protective: it keeps the solidarity budget and the wage floor from being set by the poorest member state's wage level. From the inactive migrant it is denial of the means of subsistence tied to a status she cannot change quickly; from the sending state it is a one-way valve it cannot close. The engine should compute these seats differently: beneficiary seats near the subsidy end, the inactive migrant near the full-target end with trapped exit, and sending states caught between institutional power and structural inability to restrain outflow.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are the seats that collect protection without running the regime: receiving welfare institutions and incumbent low-wage workers. Targets are the seats that bear the costs: economically inactive migrants (highest, trapped), mobile workers (above the midpoint, constrained), and sending member states (above the midpoint despite institutional power, because they cannot restrict exit and lose human capital). Receiving administrations and the court are opposed agenda setters: the administrations exercise the discretion the reading defends, while the court's interpretive authority is what the reading contests; neither is derived from the beneficiary/victim lists. No directionality override is authored: the seats sharing a power atom are structurally opposed (institutional administrations, institutional sending states, institutional court), so a single per-atom override would misstate two of the three; the differentiation is carried by role and exit options instead.
 *
 * MANDATROPHY ANALYSIS:
 *   The question is whether the welfare-capacity justification still tracks the function it was built for. The founding problem (reconciling open movement with nationally funded solidarity) is live; the burden evidence is thin. The classification as tangled rope rather than snare depends on the coordination half remaining real: if the welfare-capacity story is purely cover for incumbent protection, the type should move toward snare. That is recorded as an omega rather than resolved here, and the claim is not tuned to the metrics.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This constraint is one reading of federation_membership_kernel, the member_sovereignty_reading. Where do the sibling readings differ structurally?',
    'Compare against federation_membership_kernel__integration_reading and federation_membership_kernel__welfare_coordination_reading: the integration reading locates authority in the supranational interpreter and treats mobility as a fundamental right; the welfare coordination reading keeps coordination but adds an EU anti-dumping enforcement role. The disputed element is who holds competence over the welfare-access boundary.',
    'Under the integration reading the victim set shrinks (mobility is a right) and beneficiaries shift toward mobile workers; under welfare coordination the beneficiary set gains EU-level enforcement bodies. Under this reading the victim set includes constrained mobility and sending states.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Allocation of competence over the welfare-access boundary is where the kernel readings diverge.').

omega_variable(
    welfare_burden_magnitude,
    'Is the fiscal burden of economically inactive intra-federation migrants on receiving welfare systems material enough to justify exclusion, or negligible?',
    'Administrative benefit data across member states disaggregated by nationality and activity status, plus independent migration research.',
    'If negligible, the welfare-capacity rationale is largely cover for labour-market protectionism and political positioning, strengthening the snare reading; if material, the tangled-rope classification is confirmed and the beneficiary seat is genuine.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(welfare_burden_magnitude, empirical, 'Magnitude of the welfare burden attributed to inactive movers.').

omega_variable(
    sending_state_brain_drain_effect,
    'Does restricting receiving-state access reduce or intensify brain drain from sending states?',
    'Cohort analysis of sending-state human capital before and after access restrictions, and comparison of flows across restriction regimes.',
    'If restriction selects for the most skilled and mobile, the sending-state victim is worsened by the very constraint that claims to protect members; if it reduces outflow, the sending state benefits and drops from the victim set.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(sending_state_brain_drain_effect, empirical, 'Whether bounding access reduces or intensifies human-capital loss from sending states.').

omega_variable(
    solidarity_closure_legitimacy,
    'Is the solidarity protected by bounded access a genuine democratic achievement, or a closure mechanism that defines the community against newcomers?',
    'Comparative analysis of welfare generosity and openness across federations, asking whether solidarity is sustained or undermined by closure.',
    'If closure is constitutive of solidarity, the beneficiary seat is genuine and the constraint is coordination-weighted; if solidarity is sustained by openness and closure merely encloses it, the snare reading strengthens.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(solidarity_closure_legitimacy, conceptual, 'Whether bounded membership sustains or merely encloses welfare solidarity.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(federation_membership_kernel__member_sovereignty_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(fede_tr_t0, federation_membership_kernel__member_sovereignty_reading, theater_ratio, 0, 0.16).
narrative_ontology:measurement(fede_tr_t6, federation_membership_kernel__member_sovereignty_reading, theater_ratio, 6, 0.2).
narrative_ontology:measurement(fede_tr_t12, federation_membership_kernel__member_sovereignty_reading, theater_ratio, 12, 0.24).
narrative_ontology:measurement(fede_tr_t18, federation_membership_kernel__member_sovereignty_reading, theater_ratio, 18, 0.27).
narrative_ontology:measurement(fede_tr_t24, federation_membership_kernel__member_sovereignty_reading, theater_ratio, 24, 0.29).
narrative_ontology:measurement(fede_tr_t30, federation_membership_kernel__member_sovereignty_reading, theater_ratio, 30, 0.3).

% Extraction over time
narrative_ontology:measurement(fede_be_t0, federation_membership_kernel__member_sovereignty_reading, base_extractiveness, 0, 0.42).
narrative_ontology:measurement(fede_be_t6, federation_membership_kernel__member_sovereignty_reading, base_extractiveness, 6, 0.46).
narrative_ontology:measurement(fede_be_t12, federation_membership_kernel__member_sovereignty_reading, base_extractiveness, 12, 0.49).
narrative_ontology:measurement(fede_be_t18, federation_membership_kernel__member_sovereignty_reading, base_extractiveness, 18, 0.53).
narrative_ontology:measurement(fede_be_t24, federation_membership_kernel__member_sovereignty_reading, base_extractiveness, 24, 0.55).
narrative_ontology:measurement(fede_be_t30, federation_membership_kernel__member_sovereignty_reading, base_extractiveness, 30, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(fede_su_t0, federation_membership_kernel__member_sovereignty_reading, suppression_requirement, 0, 0.34).
narrative_ontology:measurement(fede_su_t6, federation_membership_kernel__member_sovereignty_reading, suppression_requirement, 6, 0.42).
narrative_ontology:measurement(fede_su_t12, federation_membership_kernel__member_sovereignty_reading, suppression_requirement, 12, 0.49).
narrative_ontology:measurement(fede_su_t18, federation_membership_kernel__member_sovereignty_reading, suppression_requirement, 18, 0.56).
narrative_ontology:measurement(fede_su_t24, federation_membership_kernel__member_sovereignty_reading, suppression_requirement, 24, 0.6).
narrative_ontology:measurement(fede_su_t30, federation_membership_kernel__member_sovereignty_reading, suppression_requirement, 30, 0.6).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(federation_membership_kernel__member_sovereignty_reading, resource_allocation).
narrative_ontology:affects_constraint(federation_membership_kernel__member_sovereignty_reading, federation_membership_kernel__integration_reading).
narrative_ontology:affects_constraint(federation_membership_kernel__member_sovereignty_reading, federation_membership_kernel__welfare_coordination_reading).

% DUAL FORMULATION NOTE:
% The federation-membership kernel decomposes into three readings of the same treaty commitment. Each is authored as a separate constraint because the readings locate competence differently and therefore carry different beneficiary and victim sets: integration (mobility as right), member sovereignty (bounded by welfare capacity and labour protection), welfare coordination (coordinated systems with anti-dumping enforcement). This reading exerts structural pressure on both siblings by changing the legitimacy conditions under which expansive interpretation or coordination can operate.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
