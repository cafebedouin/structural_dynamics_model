% ============================================================================
% CONSTRAINT STORY: wto_dsb_authority__binding_referee_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_wto_dsb_authority__binding_referee_reading, []).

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
 *   constraint_id: wto_dsb_authority__binding_referee_reading
 *   human_readable: WTO Dispute Settlement Binding Referee Authority
 *   domain: international_law/trade_governance
 *
 * SUMMARY:
 *   The WTO Dispute Settlement Body hears claims that a member has nullified
 *   or impaired benefits under the covered agreements, adopts panel and
 *   appellate reports, and authorizes retaliation when a member fails to
 *   comply. This story is ONLY the binding-referee reading of the
 *   wto_dsb_authority kernel: rulings are legal obligations grounded in
 *   treaty consent, members surrendered policy discretion within covered
 *   domains, and non-compliance is a treaty violation rather than a policy
 *   choice. The sibling readings (advisory coordination; judicial activism)
 *   are separate constraints in the same family and are not folded in here.
 *   The referent for extractiveness is the standing arrangement under
 *   contest, the binding adjudicative authority as it actually operates, not
 *   the reformed system this reading might prefer.
 *
 * KEY AGENTS:
 *   - dsb_adjudicators: administrative seat (organized / biographical / constrained) â panels and Appellate Body members applying the covered agreements
 *   - retaliation_capable_members: primary beneficiary and secondary payer (powerful / generational / constrained) â members that can both litigate and enforce
 *   - export_oriented_firms: economic beneficiary (organized / biographical / mobile) â exporters whose market access the rulings secure
 *   - mid_size_respondent_members: payer and secondary beneficiary (moderate / generational / constrained) â respondents whose policy is disciplined, with limited enforcement leverage
 *   - small_and_developing_members: payer (powerless / generational / constrained) â bound without litigation or retaliation capacity
 *   - appellate_review_blocking_members: agenda-setter faction and secondary payer (powerful / generational / constrained) â halts appellate appointments by consensus refusal
 *   - amici_civil_society: excluded (powerless / biographical / constrained) â no standing before panels
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(wto_dsb_authority__binding_referee_reading, 0.55).
domain_priors:suppression_score(wto_dsb_authority__binding_referee_reading, 0.4).
domain_priors:theater_ratio(wto_dsb_authority__binding_referee_reading, 0.32).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(wto_dsb_authority__binding_referee_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(wto_dsb_authority__binding_referee_reading, suppression_requirement, 0.4).
narrative_ontology:constraint_metric(wto_dsb_authority__binding_referee_reading, theater_ratio, 0.32).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(wto_dsb_authority__binding_referee_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(wto_dsb_authority__binding_referee_reading, resistance, 0.58).

% --- Constraint claim ---
narrative_ontology:constraint_claim(wto_dsb_authority__binding_referee_reading, tangled_rope).
narrative_ontology:human_readable(wto_dsb_authority__binding_referee_reading, "WTO Dispute Settlement Binding Referee Authority").
narrative_ontology:topic_domain(wto_dsb_authority__binding_referee_reading, "international_law/trade_governance").

domain_priors:requires_active_enforcement(wto_dsb_authority__binding_referee_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(wto_dsb_authority__binding_referee_reading, '802cddec-1ef4-4727-8d0f-c6db340610f0').
narrative_ontology:cs_kernel_codification('802cddec-1ef4-4727-8d0f-c6db340610f0', fixed_text).
narrative_ontology:cs_authority_grounding('802cddec-1ef4-4727-8d0f-c6db340610f0', lineage).
narrative_ontology:cs_interpretation_layer_present('802cddec-1ef4-4727-8d0f-c6db340610f0').
narrative_ontology:cs_reading_relation('802cddec-1ef4-4727-8d0f-c6db340610f0', wto_dsb_authority__advisory_coordination_reading, forecloses).
narrative_ontology:cs_reading_relation('802cddec-1ef4-4727-8d0f-c6db340610f0', wto_dsb_authority__judicial_activism_reading, coexists_with).
narrative_ontology:cs_axiom('802cddec-1ef4-4727-8d0f-c6db340610f0', foundational, binding_legal_obligation_from_treaty_consent).
narrative_ontology:cs_axiom_status(binding_legal_obligation_from_treaty_consent, holdable).
narrative_ontology:cs_axiom_grounding('802cddec-1ef4-4727-8d0f-c6db340610f0', binding_legal_obligation_from_treaty_consent, conventional).
narrative_ontology:cs_axiom('802cddec-1ef4-4727-8d0f-c6db340610f0', foundational, policy_discretion_surrendered_within_covered_domains).
narrative_ontology:cs_axiom_status(policy_discretion_surrendered_within_covered_domains, holdable).
narrative_ontology:cs_axiom_grounding('802cddec-1ef4-4727-8d0f-c6db340610f0', policy_discretion_surrendered_within_covered_domains, conventional).
narrative_ontology:cs_reference_frame('802cddec-1ef4-4727-8d0f-c6db340610f0', consented_legal_discipline).
narrative_ontology:cs_drift_state('802cddec-1ef4-4727-8d0f-c6db340610f0', post_appellate_body_blockage, gap(authority_erosion, substantial, true)).
narrative_ontology:cs_created_at('802cddec-1ef4-4727-8d0f-c6db340610f0', '').
narrative_ontology:cs_kernel_id(wto_dsb_authority__binding_referee_reading, wto_dsb_authority).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(wto_dsb_authority__binding_referee_reading, retaliation_capable_members).
narrative_ontology:constraint_beneficiary(wto_dsb_authority__binding_referee_reading, export_oriented_firms).
narrative_ontology:constraint_victim(wto_dsb_authority__binding_referee_reading, mid_size_respondent_members).
narrative_ontology:constraint_victim(wto_dsb_authority__binding_referee_reading, small_and_developing_members).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(wto_dsb_authority__binding_referee_reading, mid_size_respondent_members).
narrative_ontology:constraint_victim(wto_dsb_authority__binding_referee_reading, retaliation_capable_members).
narrative_ontology:constraint_victim(wto_dsb_authority__binding_referee_reading, appellate_review_blocking_members).
narrative_ontology:constraint_vindicates(wto_dsb_authority__binding_referee_reading, pacta_sunt_servanda).
narrative_ontology:constraint_vindicates(wto_dsb_authority__binding_referee_reading, rule_of_law_in_trade_relations).
narrative_ontology:constraint_vindicates(wto_dsb_authority__binding_referee_reading, treaty_based_dispute_settlement).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Sit on ad hoc panels and, where appellate review exists, on the Appellate Body. They read the covered agreements, hear written and oral submissions, and issue reports that the Dispute Settlement Body adopts unless every member reverses consensus. Their interpretive latitude is real but bounded by the text and by the expectation that members will accept the outcome. Since 2019 appellate appointments have been blocked, so they work under a cloud about whether their findings will be reviewed or left standing.
narrative_ontology:constraint_stakeholder(wto_dsb_authority__binding_referee_reading, dsb_adjudicators, agenda_setter,
    organized, biographical, constrained, global).

% Have the market size both to bring cases and to make a retaliation threat credible, and they are also frequent respondents. They gain market access when they win, face compliance obligations when they lose, and can absorb or impose countermeasures. Their governments choose which cases to pursue, so the system's discipline is applied where their trade interests are at stake and left dormant where they are not.
narrative_ontology:constraint_stakeholder(wto_dsb_authority__binding_referee_reading, retaliation_capable_members, beneficiary,
    powerful, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(wto_dsb_authority__binding_referee_reading, retaliation_capable_members, payer).

% Exporters and their trade associations in complaining members. They press governments to file cases, supply the evidence of nullified benefits, and capture most of the market-access gain when a finding lands. They can shift production and sourcing, but their commercial planning depends on the predictability of tariff bindings and on the expectation that a ruling will actually be honored.
narrative_ontology:constraint_stakeholder(wto_dsb_authority__binding_referee_reading, export_oriented_firms, beneficiary,
    organized, biographical, mobile, global).

% Frequently named as respondents on agriculture, subsidies, and industrial policy, and also users of the system as complainants. They must comply, negotiate compensation, or accept authorized retaliation. They have legal capacity but limited leverage to enforce a win against much larger members, and their domestic policy space is what gets disciplined most directly.
narrative_ontology:constraint_stakeholder(wto_dsb_authority__binding_referee_reading, mid_size_respondent_members, payer,
    moderate, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(wto_dsb_authority__binding_referee_reading, mid_size_respondent_members, beneficiary).

% Bound by the same covered agreements but rarely able to litigate at scale; they depend on advisory support and on alignment with larger complainants. As respondents they must absorb adverse findings with no credible option of retaliating. As complainants a win they cannot enforce buys little. Their participation is real; their leverage is not.
narrative_ontology:constraint_stakeholder(wto_dsb_authority__binding_referee_reading, small_and_developing_members, payer,
    powerless, generational, constrained, global).

% A member or group of members, currently led by the United States, that refuse to appoint Appellate Body members, citing judicial overreach. Because appointments are by consensus, that refusal is enough to halt appellate review. They keep using panels as complainants, remain subject to them as respondents, and propose reforms of the system they are stalling.
narrative_ontology:constraint_stakeholder(wto_dsb_authority__binding_referee_reading, appellate_review_blocking_members, agenda_setter,
    powerful, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(wto_dsb_authority__binding_referee_reading, appellate_review_blocking_members, payer).

% Labor, environmental, consumer and public-health organizations and trade-justice researchers. They have no standing to bring or join a case, amicus submissions are contested and often refused, and their concerns enter only if a member government raises them. They follow the proceedings through public reports and would argue for broader participation if admitted.
narrative_ontology:constraint_stakeholder(wto_dsb_authority__binding_referee_reading, amici_civil_society, excluded,
    powerless, biographical, constrained, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(wto_dsb_authority__binding_referee_reading, retaliation_capable_members).
narrative_ontology:fixing_cost_class(wto_dsb_authority__binding_referee_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides third-party adjudication of treaty claims among members, replacing unilateral self-help and terms-of-trade retaliation with a common legal procedure. It produces shared information about whether members are honoring negotiated market-access commitments and makes those commitments credible enough to be traded in the first place.
% TRANSFER_FUNCTION: Moves policy discretion inside WTO-covered domains from respondent members to the collective discipline of the covered agreements, and moves market-access benefits and enforcement leverage toward complaining members and their export industries. Compliance, compensation, or authorized retaliation are the channels through which the transfer settles.
% ABSENT_VOICES: Non-state interests have no standing: labor, environmental, consumer and public-health groups cannot bring or join a case, and amicus participation remains contested. Also effectively absent are small and least-developed members without litigation capacity or retaliation leverage, who would say that a system they cannot use enforces obligations they cannot bargain over.
% DISAPPEARANCE_RATIONALE: Without binding adjudication, members would return to unilateral determinations and bilateral leverage, tariff concessions would be far less credible, and retaliation spirals or bilateral deals would replace the legal procedure. The litigating governments, the firms that plan around access, and the secretariat infrastructure supporting panels would all reorganize.
% FOUNDING_PROBLEM: Post-war trading fragmentation and beggar-thy-neighbor unilateralism: without a neutral referee, members could not credibly lock in tariff reductions, and disputes escalated into self-judged retaliation spirals.
% FOUNDING_PROBLEM_CORROBORATION: The WTO Secretariat and adjudicators attest the problem is live, pointing to case load and compliance records. From outside the benefiting parties, trade-law scholarship and the statements of members blocking Appellate Body appointments attest something different: the blocking member argues the crisis is judicial overreach rather than a solved founding problem, while small and developing members argue the founding problem was solved only for members with retaliation capacity.
narrative_ontology:disappearance_verdict(wto_dsb_authority__binding_referee_reading, world_rearranges).
narrative_ontology:founding_problem_status(wto_dsb_authority__binding_referee_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(wto_dsb_authority__binding_referee_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(wto_dsb_authority__binding_referee_reading, 'none', 1).
narrative_ontology:epsilon_provenance(wto_dsb_authority__binding_referee_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(wto_dsb_authority__binding_referee_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(wto_dsb_authority__binding_referee_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(wto_dsb_authority__binding_referee_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.55) is high-moderate because the arrangement really does remove policy discretion inside covered domains, and because case selection concentrates its discipline where powerful complainants have interests. Suppression (0.40) is moderate: the coercive edge is authorized retaliation, but compliance is also carried by legitimacy and reputation, and exit is legally possible though costly. Theater (0.32) is well below the level at which the institution would be mostly performance: panels still hear and decide cases, but appellate review is now largely formal since appointments are blocked. Accessibility collapse (0.50) reflects that members can leave or turn to regional alternatives, at high cost. Resistance (0.58) reflects the blocking member's refusal, unilateral tariff action outside the system, and sovereignty objections. The measurement series run on one shared time grid; suppression rises as enforcement matures through the 2000s and 2010s and then falls after appellate appointments are blocked, while theater drifts upward as the appellate stage becomes formal. The claimed type and the metrics are authored independently: the claim is what I judge structurally true, the metrics are what I judge descriptively true of the operation.
 *
 * PERSPECTIVAL GAP:
 *   From the seat of retaliation_capable_members the same structure reads as a usable instrument that converts legal findings into leverage. From small_and_developing_members it reads as externally imposed discipline with no enforcement return. From dsb_adjudicators it reads as authority without a reliable enforcement chain, since their rulings depend on member acceptance. From amici_civil_society it reads as a closed club. The engine computes per-seat classifications from power, exit and declared role; the authored claim does not adjudicate among them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries sit near the low-d end. Retaliation-capable members collect market access and hold the enforcement leverage, while export-oriented firms capture the commercial gain. Victims sit near the high-d end. Mid-size respondent members carry the compliance obligation with limited ability to enforce their own wins, and small and developing members carry it with no retaliation option at all, which makes their exit constrained in practice even though withdrawal is legally available. Adjudicators are agenda setters with constrained exit: their influence rests on member acceptance rather than on independent enforcement capacity.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem (credible commitment against unilateralism) is contested, not dead. If it were dead while the arrangement persisted, the status-by-verdict mismatch would flag a zombie institution; it is authored as contested because the blocking member says the problem is now judicial overreach rather than fragmentation, while other members and outside scholars say the referee function is being dismantled. Keeping the classification as a hybrid rather than collapsing it prevents two misreads: treating the DSB as pure coordination would ignore the asymmetric capacity to use it, and treating it as pure extraction would ignore the real market-access coordination and dispute-avoidance it delivers. Theater at 0.32 is the honest read: the panel stage still functions, the appellate stage is partly performative.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where do the sibling readings of the wto_dsb_authority kernel (advisory_coordination_reading, judicial_activism_reading) locate their disagreement with the binding-referee reading?',
    'Cross-reading comparison within the kernel family: compile each reading as its own constraint and compare the delegated-discretion premise, beneficiary/victim structure and claimed type against the same case record (panel reports, appellate decisions, compliance proceedings).',
    'If the advisory reading is right, the arrangement is coordination with retained member discretion and the extractiveness authored here is overstated. If the activism reading is right, interpretive expansion is the extraction mechanism and every member bound by judge-made obligations belongs in the victim set.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Kernel-reading location: this is the binding-referee reading of wto_dsb_authority; the siblings differ on whether discretion was surrendered.').

omega_variable(
    compliance_motivation,
    'Is member compliance driven by the coercion of authorized retaliation, or by legitimacy, reputation and internal bureaucratic process?',
    'Disaggregate the compliance record by respondent: compare cases where retaliation was authorized and used against cases involving members with no retaliation capacity, controlling for the market at stake.',
    'If compliance is legitimacy-driven, suppression is overstated and the authority is normative; if it is retaliation-driven, the small-developing-member victim set is decisive and the arrangement is closer to pure extraction for those seats.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(compliance_motivation, empirical, 'Whether compliance runs on the retaliation threat or on legitimacy.').

omega_variable(
    appellate_review_degradation,
    'Does the binding character of rulings survive the blockage of Appellate Body appointments and appeals into the void, or has the referee decayed into a panel-only regime with de facto finality?',
    'Track post-2019 case dispositions: appeals filed into the void, use of the MPIA, panel-only adoption, compliance proceedings, and compliance rates before and after the blockage.',
    'If bindingness has decayed, the claimed type drifts toward a mostly performative institution, extractiveness falls for respondents who can appeal into the void and rises for those who cannot.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(appellate_review_degradation, empirical, 'Whether binding adjudication survives without appellate review.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(wto_dsb_authority__binding_referee_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(wto__tr_t0, wto_dsb_authority__binding_referee_reading, theater_ratio, 0, 0.16).
narrative_ontology:measurement(wto__tr_t5, wto_dsb_authority__binding_referee_reading, theater_ratio, 5, 0.19).
narrative_ontology:measurement(wto__tr_t10, wto_dsb_authority__binding_referee_reading, theater_ratio, 10, 0.23).
narrative_ontology:measurement(wto__tr_t15, wto_dsb_authority__binding_referee_reading, theater_ratio, 15, 0.26).
narrative_ontology:measurement(wto__tr_t20, wto_dsb_authority__binding_referee_reading, theater_ratio, 20, 0.29).
narrative_ontology:measurement(wto__tr_t25, wto_dsb_authority__binding_referee_reading, theater_ratio, 25, 0.33).
narrative_ontology:measurement(wto__tr_t30, wto_dsb_authority__binding_referee_reading, theater_ratio, 30, 0.32).

% Extraction over time
narrative_ontology:measurement(wto__be_t0, wto_dsb_authority__binding_referee_reading, base_extractiveness, 0, 0.38).
narrative_ontology:measurement(wto__be_t5, wto_dsb_authority__binding_referee_reading, base_extractiveness, 5, 0.44).
narrative_ontology:measurement(wto__be_t10, wto_dsb_authority__binding_referee_reading, base_extractiveness, 10, 0.48).
narrative_ontology:measurement(wto__be_t15, wto_dsb_authority__binding_referee_reading, base_extractiveness, 15, 0.51).
narrative_ontology:measurement(wto__be_t20, wto_dsb_authority__binding_referee_reading, base_extractiveness, 20, 0.53).
narrative_ontology:measurement(wto__be_t25, wto_dsb_authority__binding_referee_reading, base_extractiveness, 25, 0.55).
narrative_ontology:measurement(wto__be_t30, wto_dsb_authority__binding_referee_reading, base_extractiveness, 30, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(wto__su_t0, wto_dsb_authority__binding_referee_reading, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(wto__su_t5, wto_dsb_authority__binding_referee_reading, suppression_requirement, 5, 0.38).
narrative_ontology:measurement(wto__su_t10, wto_dsb_authority__binding_referee_reading, suppression_requirement, 10, 0.45).
narrative_ontology:measurement(wto__su_t15, wto_dsb_authority__binding_referee_reading, suppression_requirement, 15, 0.5).
narrative_ontology:measurement(wto__su_t20, wto_dsb_authority__binding_referee_reading, suppression_requirement, 20, 0.55).
narrative_ontology:measurement(wto__su_t25, wto_dsb_authority__binding_referee_reading, suppression_requirement, 25, 0.42).
narrative_ontology:measurement(wto__su_t30, wto_dsb_authority__binding_referee_reading, suppression_requirement, 30, 0.4).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(wto_dsb_authority__binding_referee_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(wto_dsb_authority__binding_referee_reading, wto_dsb_authority__advisory_coordination_reading).
narrative_ontology:affects_constraint(wto_dsb_authority__binding_referee_reading, wto_dsb_authority__judicial_activism_reading).

% DUAL FORMULATION NOTE:
% Constraint family for the wto_dsb_authority kernel. This story is the binding-referee reading; the advisory-coordination and judicial-activism readings are separate constraints with their own extractiveness, beneficiary/victim structure and claimed type. They are linked here rather than merged, because the readings diverge on a structural premise (whether policy discretion was surrendered) and would produce unstable extractiveness if forced into one story.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
