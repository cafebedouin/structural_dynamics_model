% ============================================================================
% CONSTRAINT STORY: rbio_practice_norm_complex__liberal_institutional_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_rbio_practice_norm_complex__liberal_institutional_reading, []).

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
 *   constraint_id: rbio_practice_norm_complex__liberal_institutional_reading
 *   human_readable: Rules-Based International Order as Consent-Based Multilateral Process (Liberal Institutionalist Reading)
 *   domain: international_relations/international_law/political_economy
 *
 * SUMMARY:
 *   The RBIO practice-norm complex is the standing arrangement by which
 *   states coordinate through the UN Charter system: collective security,
 *   treaty regimes, dispute settlement, sanctions, and humanitarian response.
 *   This story is the liberal institutionalist reading of that complex. The
 *   reading holds that the norms are universal, consent-based, and revisable
 *   through legitimate multilateral processes, that enforcement selectivity
 *   is a capacity shortfall rather than a legitimacy defect, that
 *   intervention is justified when the Security Council authorizes or grave
 *   atrocities occur, and that economic conditionality is acceptable as
 *   contract terms. The referent is the same standing arrangement across all
 *   readings of the kernel; this reading's distinctive claims are located in
 *   cs_structure.axioms and in the kernel-reading omega. Interval 0-35
 *   corresponds to 1990-2025: the post-Cold War expansion of sanctions and
 *   peace operations, the Iraq, Kosovo, and Libya interventions, and the
 *   return of great-power contestation.
 *
 * KEY AGENTS:
 *   - un_security_council_p5: authorization gate and veto holder (institutional/constrained)
 *   - intervening_states: strategic and material beneficiary (powerful/constrained)
 *   - defense_and_stabilization_contractors: contract beneficiary (organized/mobile)
 *   - targeted_sanctioned_states: designated target (organized/constrained)
 *   - civilian_populations_under_sanctions: humanitarian cost bearer (powerless/trapped)
 *   - multilateral_secretariat_and_treaty_bodies: mandate administrator (institutional/constrained)
 *   - non_p5_member_states: excluded majority (moderate/constrained)
 *   - humanitarian_aid_organizations: excluded relief operator (organized/constrained)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(rbio_practice_norm_complex__liberal_institutional_reading, 0.48).
domain_priors:suppression_score(rbio_practice_norm_complex__liberal_institutional_reading, 0.45).
domain_priors:theater_ratio(rbio_practice_norm_complex__liberal_institutional_reading, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(rbio_practice_norm_complex__liberal_institutional_reading, extractiveness, 0.48).
narrative_ontology:constraint_metric(rbio_practice_norm_complex__liberal_institutional_reading, suppression_requirement, 0.45).
narrative_ontology:constraint_metric(rbio_practice_norm_complex__liberal_institutional_reading, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(rbio_practice_norm_complex__liberal_institutional_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(rbio_practice_norm_complex__liberal_institutional_reading, resistance, 0.52).

% --- Constraint claim ---
narrative_ontology:constraint_claim(rbio_practice_norm_complex__liberal_institutional_reading, tangled_rope).
narrative_ontology:human_readable(rbio_practice_norm_complex__liberal_institutional_reading, "Rules-Based International Order as Consent-Based Multilateral Process (Liberal Institutionalist Reading)").
narrative_ontology:topic_domain(rbio_practice_norm_complex__liberal_institutional_reading, "international_relations/international_law/political_economy").

domain_priors:requires_active_enforcement(rbio_practice_norm_complex__liberal_institutional_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(rbio_practice_norm_complex__liberal_institutional_reading, 'ac837827-4e3c-4b70-9434-5a58e34f4bae').
narrative_ontology:cs_kernel_codification('ac837827-4e3c-4b70-9434-5a58e34f4bae', fixed_text).
narrative_ontology:cs_authority_grounding('ac837827-4e3c-4b70-9434-5a58e34f4bae', distributed).
narrative_ontology:cs_reading_relation('ac837827-4e3c-4b70-9434-5a58e34f4bae', rbio_practice_norm_complex__hegemonic_extraction_reading, coexists_with).
narrative_ontology:cs_reading_relation('ac837827-4e3c-4b70-9434-5a58e34f4bae', rbio_practice_norm_complex__sovereignty_maximalist_reading, influences).
narrative_ontology:cs_axiom('ac837827-4e3c-4b70-9434-5a58e34f4bae', foundational, multilateral_authorization_confers_legitimacy).
narrative_ontology:cs_axiom_status(multilateral_authorization_confers_legitimacy, holdable).
narrative_ontology:cs_axiom_grounding('ac837827-4e3c-4b70-9434-5a58e34f4bae', multilateral_authorization_confers_legitimacy, conventional).
narrative_ontology:cs_axiom('ac837827-4e3c-4b70-9434-5a58e34f4bae', foundational, selectivity_is_capacity_not_legitimacy).
narrative_ontology:cs_axiom_status(selectivity_is_capacity_not_legitimacy, holdable).
narrative_ontology:cs_axiom_grounding('ac837827-4e3c-4b70-9434-5a58e34f4bae', selectivity_is_capacity_not_legitimacy, empirically_contingent).
narrative_ontology:cs_reference_frame('ac837827-4e3c-4b70-9434-5a58e34f4bae', consent_based_multilateral_legal_order).
narrative_ontology:cs_drift_state('ac837827-4e3c-4b70-9434-5a58e34f4bae', contemporary_great_power_contest, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('ac837827-4e3c-4b70-9434-5a58e34f4bae', '').
narrative_ontology:cs_kernel_id(rbio_practice_norm_complex__liberal_institutional_reading, rbio_practice_norm_complex).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(rbio_practice_norm_complex__liberal_institutional_reading, intervening_states).
narrative_ontology:constraint_beneficiary(rbio_practice_norm_complex__liberal_institutional_reading, defense_and_stabilization_contractors).
narrative_ontology:constraint_victim(rbio_practice_norm_complex__liberal_institutional_reading, targeted_sanctioned_states).
narrative_ontology:constraint_victim(rbio_practice_norm_complex__liberal_institutional_reading, civilian_populations_under_sanctions).
narrative_ontology:constraint_vindicates(rbio_practice_norm_complex__liberal_institutional_reading, sovereign_equality_doctrine).
narrative_ontology:constraint_vindicates(rbio_practice_norm_complex__liberal_institutional_reading, multilateral_authorization_norm).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Five permanent members hold veto power over authorizations, sanctions, and tribunal referrals. They decide what counts as a threat to the peace and which governments are designated. Each is bound by the charter's procedures yet privileged inside them: leaving is formally possible and practically never in their interest. Any mandate requires their concurrence, so the agenda is whatever they can jointly accept.
narrative_ontology:constraint_stakeholder(rbio_practice_norm_complex__liberal_institutional_reading, un_security_council_p5, agenda_setter,
    institutional, generational, constrained, global).

% States that lead or join authorized interventions and sanctions coalitions. They obtain authority to act, leverage over targeted governments, and access to post-conflict reconstruction and security markets, and they pay for it with treasury, troops, and reputation. They need Council recognition for an operation to read as collective security rather than aggression, and they absorb the political cost when it fails. The strategic and material returns of the arrangement land here first, and contractor payments flow out of the budgets they direct.
narrative_ontology:constraint_stakeholder(rbio_practice_norm_complex__liberal_institutional_reading, intervening_states, beneficiary,
    powerful, biographical, constrained, global).
narrative_ontology:stakeholder_secondary_role(rbio_practice_norm_complex__liberal_institutional_reading, intervening_states, agenda_setter).

% Firms providing logistics, security, training, and reconstruction services to interventions and to the neighbors of sanctioned economies. They are paid from the same budgets the interveners direct, and they can shift to other markets, so they carry little of the risk they are paid to manage. Their interest is in operations continuing and expanding, not in any particular target government.
narrative_ontology:constraint_stakeholder(rbio_practice_norm_complex__liberal_institutional_reading, defense_and_stabilization_contractors, beneficiary,
    organized, biographical, mobile, global).

% Governments designated by the Council or by coalitions. They face asset freezes, trade restrictions, and conditioned finance, and their populations absorb much of the resulting economic damage. They can negotiate, evade, or comply. Leaving the framework is not available, since every other state is a party to the same charter system. Their elites frequently retain external access while the broader population loses it.
narrative_ontology:constraint_stakeholder(rbio_practice_norm_complex__liberal_institutional_reading, targeted_sanctioned_states, payer,
    organized, biographical, constrained, national).

% Ordinary residents of designated states, facing shortages, currency collapse, and thinner health and education services. They hold no seat in the decision to sanction them and no practical route out of the country or the system. Humanitarian exemptions exist on paper but are slow and uncertain in operation. Their losses are described as collateral by the authorizing body and as deliberate by their own governments.
narrative_ontology:constraint_stakeholder(rbio_practice_norm_complex__liberal_institutional_reading, civilian_populations_under_sanctions, payer,
    powerless, immediate, trapped, national).

% UN staff, treaty-body experts, and humanitarian coordinators who administer mandates, publish reports, and run exemption processes. They depend on member states for mandates and budget, so their interpretation of the norms is bounded by what the permanent members will fund and accept. They coordinate the paperwork of the order and advocate within it.
narrative_ontology:constraint_stakeholder(rbio_practice_norm_complex__liberal_institutional_reading, multilateral_secretariat_and_treaty_bodies, agenda_setter,
    institutional, generational, constrained, global).

% The great majority of states, which vote in the General Assembly and hold rotating Council seats but cannot block a permanent member's decision. They receive mediation, peacekeeping, development finance, and a standing forum, and they carry the costs of selective enforcement when they are the ones left unprotected. Many would restructure the veto if they could.
narrative_ontology:constraint_stakeholder(rbio_practice_norm_complex__liberal_institutional_reading, non_p5_member_states, excluded,
    moderate, biographical, constrained, global).

% International and local relief groups working in sanctioned and intervened states. They document civilian harm, file exemption requests, and negotiate access. They are heard in briefings but do not write the mandates, and they must often choose between working with a designated government and leaving a population unserved.
narrative_ontology:constraint_stakeholder(rbio_practice_norm_complex__liberal_institutional_reading, humanitarian_aid_organizations, excluded,
    organized, biographical, constrained, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(rbio_practice_norm_complex__liberal_institutional_reading, intervening_states).
narrative_ontology:fixing_cost_class(rbio_practice_norm_complex__liberal_institutional_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Supplies shared expectations and procedures through which states coordinate collective security, treaty-making, dispute settlement, diplomatic immunity, humanitarian access, and economic cooperation, substituting one charter-based framework for ad hoc bilateral arrangements.
% TRANSFER_FUNCTION: Moves authority from member states, including those outside the permanent membership, to Council-authorized decisions; moves material goods and contracts from sanctioned economies and civilian populations toward sanctioning states and their contractors; moves aid and reconstruction conditioned on governance and economic terms.
% ABSENT_VOICES: Civilian populations of sanctioned states have no seat in the decision to sanction them; non-permanent member states hold votes but not vetoes; humanitarian organizations brief the Council but do not set mandates. All of them would contest the claim that selectivity is a capacity problem rather than an interest problem.
% DISAPPEARANCE_RATIONALE: If the norm complex vanished overnight, treaty interpretation, maritime and aviation coordination, diplomatic immunity, collective security, and sanctions authorization would revert to bilateral or regional arrangements, and great-power competition would lose its main procedural channel. The rearrangement would be large and disordering, which is why both the coordination and the asymmetric transfer persist together.
% FOUNDING_PROBLEM: The post-1945 problem: two world wars and a failed League showed that without a standing charter-based forum that includes the great powers, collective security and economic cooperation collapse into alliances and autarky.
% FOUNDING_PROBLEM_CORROBORATION: The Secretariat and the permanent members attest that the founding problem, great-power war and the absence of a forum, remains live. Historians of the United Nations and General Assembly records attest that collective security against aggression has been substantially displaced by selective sanction and intervention practice, and humanitarian organizations plus sanctions-impact studies document the costs borne outside the beneficiary set. No single source adjudicates the status.
narrative_ontology:disappearance_verdict(rbio_practice_norm_complex__liberal_institutional_reading, world_rearranges).
narrative_ontology:founding_problem_status(rbio_practice_norm_complex__liberal_institutional_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(rbio_practice_norm_complex__liberal_institutional_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(rbio_practice_norm_complex__liberal_institutional_reading, 'none', 1).
narrative_ontology:epsilon_provenance(rbio_practice_norm_complex__liberal_institutional_reading, 0.48, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(rbio_practice_norm_complex__liberal_institutional_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(rbio_practice_norm_complex__liberal_institutional_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(rbio_practice_norm_complex__liberal_institutional_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored independently of the claimed type. Extractiveness is moderate (0.48): the arrangement genuinely coordinates through charter channels, treaty interpretation, and diplomatic immunity, while it also transfers authority and material goods asymmetrically from sanctioned states and their populations toward authorizing states and contractors. Suppression is 0.45: there is no exit from the system and designations plus enforcement machinery apply, though evasion and resistance are also substantial. Theater is 0.40: the formal process of debates, resolutions, and reports is partly functional and partly performance around decisions the permanent members make for their own reasons. Accessibility collapse is 0.45: alternatives such as regional orders, bilateral security, or withdrawal exist but are costly. Resistance is 0.52: revisionist states, sovereignty maximalists, and humanitarian critics all contest the order. All three series share one time grid; suppression_requirement rises with the post-1990 build-up of designations, secondary sanctions, and peace-operation mandates.
 *
 * PERSPECTIVAL GAP:
 *   Seats diverge. From the permanent members' and intervening states' position the arrangement appears as a legitimate coordination mechanism whose failures are capacity problems. From the sanctioned states' and civilian populations' position the same procedures appear as administered pressure with no exit and no voice. The reading's axiom predicts the first experience; the metrics record the second. Contractors sit nearest the beneficiary end regardless of which narrative is true, because they are paid either way.
 *
 * DIRECTIONALITY LOGIC:
 *   Intervening states and contractors are declared beneficiaries: they receive authority, leverage, and contracts. Targeted states and civilian populations are declared victims: they bear designation, conditionality, and humanitarian harm. The permanent members are not declared beneficiaries but hold the authorization gate, which places them near the beneficiary end by structural position alone. Non-permanent states and aid organizations sit in between: they obtain forum, finance, and access while bearing the costs of selective enforcement and exclusion from decisions. Derivation from these declarations plus exit options yields a beneficiary-to-target spread that seat-level classification should reflect.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate of the complex was collective security against interstate aggression. That function is not dead, since the charter still channels disputes and authorizes peace operations, but it has been partly displaced by sanctions and intervention practice aimed at internal governance and at strategic rivals. This is why the story claims tangled_rope rather than rope: the coordination function is real and the asymmetric transfer is real, and the same machinery carries both. If the atrocity exception were shown to be purely pretext, the profile would move toward snare; if selectivity were shown to be purely capability-driven, it would move toward rope. The mandate's status is contested rather than dead, so founding_problem_status is contested.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This constraint is one reading of the rbio_practice_norm_complex kernel: which structural element do the sibling readings actually diverge on?',
    'Compare the three readings'' beneficiary and victim declarations, exit options, and cs_structure.drift_state against the shared referent; a shared referent with divergent extractiveness localizes the contest.',
    'If the readings differ mainly in beneficiary structure, the kernel is a distribution contest; if mainly in drift_state, it is a question of institutional decay; if mainly in axioms, it is a normative contest about what the order is for.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Kernel-reading location: which structural element the RBIO contest turns on.').

omega_variable(
    capacity_versus_legitimacy,
    'Is enforcement selectivity a capacity shortfall, as this reading holds, or a legitimacy defect, as the hegemonic reading holds?',
    'Counterfactual on capacity: compare cases where capability was ample but action was vetoed or declined with cases blocked by capability alone, and track whether designations track strategic interest or atrocity severity.',
    'If selectivity tracks interests and vetoes rather than capability, extractiveness should be scored higher and the reading''s core axiom fails; if it tracks capability, the coordination function dominates.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(capacity_versus_legitimacy, empirical, 'Whether selectivity reflects capacity limits or ordered interests.').

omega_variable(
    consent_and_revisability,
    'Is consent to the norm complex genuine and revisable, given that exit is practically unavailable and amendment requires great-power concurrence?',
    'Track actual amendment and exit outcomes over the interval: charter-reform attempts, treaty withdrawals, and the share of General Assembly positions blocked by veto.',
    'If amendment is practically blocked, the universality and consent claims are nominal and suppression should be scored higher; if reforms and exits occur, consent is operative.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(consent_and_revisability, conceptual, 'Whether the consent and revisability claims are operative or nominal.').

omega_variable(
    civilian_harm_attribution,
    'How much of the humanitarian harm in sanctioned states is attributable to sanctions rather than to the sanctioned government''s own choices and to unrelated conflict?',
    'Humanitarian impact studies using food-security data and excess-mortality estimates with counterfactuals, compared against unsanctioned states in comparable conflict settings.',
    'If attributable harm is high, the victim declaration is validated and extractiveness rises; if low, the civilian seat sits closer to symmetric.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(civilian_harm_attribution, empirical, 'Attribution of humanitarian harm under sanctions.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(rbio_practice_norm_complex__liberal_institutional_reading, 0, 35).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(rbio_tr_t0, rbio_practice_norm_complex__liberal_institutional_reading, theater_ratio, 0, 0.22).
narrative_ontology:measurement(rbio_tr_t7, rbio_practice_norm_complex__liberal_institutional_reading, theater_ratio, 7, 0.26).
narrative_ontology:measurement(rbio_tr_t14, rbio_practice_norm_complex__liberal_institutional_reading, theater_ratio, 14, 0.3).
narrative_ontology:measurement(rbio_tr_t21, rbio_practice_norm_complex__liberal_institutional_reading, theater_ratio, 21, 0.34).
narrative_ontology:measurement(rbio_tr_t28, rbio_practice_norm_complex__liberal_institutional_reading, theater_ratio, 28, 0.37).
narrative_ontology:measurement(rbio_tr_t35, rbio_practice_norm_complex__liberal_institutional_reading, theater_ratio, 35, 0.4).

% Extraction over time
narrative_ontology:measurement(rbio_be_t0, rbio_practice_norm_complex__liberal_institutional_reading, base_extractiveness, 0, 0.34).
narrative_ontology:measurement(rbio_be_t7, rbio_practice_norm_complex__liberal_institutional_reading, base_extractiveness, 7, 0.38).
narrative_ontology:measurement(rbio_be_t14, rbio_practice_norm_complex__liberal_institutional_reading, base_extractiveness, 14, 0.43).
narrative_ontology:measurement(rbio_be_t21, rbio_practice_norm_complex__liberal_institutional_reading, base_extractiveness, 21, 0.47).
narrative_ontology:measurement(rbio_be_t28, rbio_practice_norm_complex__liberal_institutional_reading, base_extractiveness, 28, 0.49).
narrative_ontology:measurement(rbio_be_t35, rbio_practice_norm_complex__liberal_institutional_reading, base_extractiveness, 35, 0.48).

% Suppression requirement over time
narrative_ontology:measurement(rbio_su_t0, rbio_practice_norm_complex__liberal_institutional_reading, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(rbio_su_t7, rbio_practice_norm_complex__liberal_institutional_reading, suppression_requirement, 7, 0.33).
narrative_ontology:measurement(rbio_su_t14, rbio_practice_norm_complex__liberal_institutional_reading, suppression_requirement, 14, 0.36).
narrative_ontology:measurement(rbio_su_t21, rbio_practice_norm_complex__liberal_institutional_reading, suppression_requirement, 21, 0.4).
narrative_ontology:measurement(rbio_su_t28, rbio_practice_norm_complex__liberal_institutional_reading, suppression_requirement, 28, 0.43).
narrative_ontology:measurement(rbio_su_t35, rbio_practice_norm_complex__liberal_institutional_reading, suppression_requirement, 35, 0.45).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(rbio_practice_norm_complex__liberal_institutional_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(rbio_practice_norm_complex__liberal_institutional_reading, rbio_practice_norm_complex__hegemonic_extraction_reading).
narrative_ontology:affects_constraint(rbio_practice_norm_complex__liberal_institutional_reading, rbio_practice_norm_complex__sovereignty_maximalist_reading).

% DUAL FORMULATION NOTE:
% The RBIO practice-norm complex is decomposed into three readings of one kernel. The referent is the same standing arrangement; the readings differ on whether the norms are consent-based and revisable, on the source of enforcement selectivity, and on the legitimacy of intervention. This file instantiates the liberal institutionalist reading; the sibling ids are linked here and in cs_structure.reading_relations.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
