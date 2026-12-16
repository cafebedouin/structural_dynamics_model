% ============================================================================
% CONSTRAINT STORY: beta_designation_doctrine__narrow_warning_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_beta_designation_doctrine__narrow_warning_reading, []).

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
    constraint_indexing:directionality_override/3,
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
 *   constraint_id: beta_designation_doctrine__narrow_warning_reading
 *   human_readable: Beta Designation as Time-Bounded Testing Disclosure with Preserved Base Liability
 *   domain: technology_law/software_liability/consumer_protection
 *
 * SUMMARY:
 *   The beta designation is a legal-informational convention: software
 *   released under a beta label is presented as pre-release, under active
 *   testing, and not yet fit for production, and the label is used in license
 *   terms, storefronts, and courtrooms. This story instantiates the narrow
 *   warning reading of that kernel: the designation is a time-bounded testing
 *   disclosure, the base product liability that attaches to a defective
 *   product survives the label, and the shield lasts only as long as the
 *   testing phase is genuine. The arrangement described is the standing beta
 *   practice the reading is about, assessed from the reading's own seat.
 *   Structurally it is a real coordination mechanism (a shared maturity
 *   vocabulary, an opt-in channel for field testing, a recognizable signal
 *   for courts) that simultaneously transfers defect risk and testing labor
 *   from vendors and channel operators to users and small developers. The
 *   reading does not deny the coordination function; it denies that the label
 *   can be a comprehensive or indefinite shield, and it holds the disclosure
 *   to a standard of real testing with a real end.
 *
 * KEY AGENTS:
 *   - software_vendors: agenda setter and primary beneficiary (powerful/mobile) - apply the beta label, draft the terms, decide when testing ends, capture the liability discount and field telemetry
 *   - platform_beta_channel_operators: institutional beneficiary (institutional/arbitrage) - run the beta distribution channels, set admission terms, take platform fees, receive testing data
 *   - beta_end_users: primary target (powerless/constrained) - install beta builds, absorb defects and data loss, supply bug reports, face economic-loss disclaimers
 *   - independent_developers: secondary target (moderate/constrained) - depend on platform channels and carry documentation burdens without legal resources
 *   - early_access_purchasers: paying target (organized/mobile) - buy unfinished software with consumer expectations and fund its development
 *   - non_user_third_parties: excluded seat (powerless/trapped) - harmed without notice or privity
 *   - courts_and_regulators: analytical observer (institutional/analytical) - adjudicate what counts as genuine testing and which liability survives
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(beta_designation_doctrine__narrow_warning_reading, 0.52).
domain_priors:suppression_score(beta_designation_doctrine__narrow_warning_reading, 0.38).
domain_priors:theater_ratio(beta_designation_doctrine__narrow_warning_reading, 0.48).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(beta_designation_doctrine__narrow_warning_reading, extractiveness, 0.52).
narrative_ontology:constraint_metric(beta_designation_doctrine__narrow_warning_reading, suppression_requirement, 0.38).
narrative_ontology:constraint_metric(beta_designation_doctrine__narrow_warning_reading, theater_ratio, 0.48).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(beta_designation_doctrine__narrow_warning_reading, accessibility_collapse, 0.35).
narrative_ontology:constraint_metric(beta_designation_doctrine__narrow_warning_reading, resistance, 0.4).

% --- Constraint claim ---
narrative_ontology:constraint_claim(beta_designation_doctrine__narrow_warning_reading, tangled_rope).
narrative_ontology:human_readable(beta_designation_doctrine__narrow_warning_reading, "Beta Designation as Time-Bounded Testing Disclosure with Preserved Base Liability").
narrative_ontology:topic_domain(beta_designation_doctrine__narrow_warning_reading, "technology_law/software_liability/consumer_protection").

domain_priors:requires_active_enforcement(beta_designation_doctrine__narrow_warning_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(beta_designation_doctrine__narrow_warning_reading, '9422bf5d-cc27-41c7-b12c-14298b26bcb9').
narrative_ontology:cs_kernel_codification('9422bf5d-cc27-41c7-b12c-14298b26bcb9', distributed).
narrative_ontology:cs_authority_grounding('9422bf5d-cc27-41c7-b12c-14298b26bcb9', practice).
narrative_ontology:cs_interpretation_layer_present('9422bf5d-cc27-41c7-b12c-14298b26bcb9').
narrative_ontology:cs_reading_relation('9422bf5d-cc27-41c7-b12c-14298b26bcb9', beta_designation_doctrine__expansive_shield_reading, forecloses).
narrative_ontology:cs_reading_relation('9422bf5d-cc27-41c7-b12c-14298b26bcb9', beta_designation_doctrine__severity_carve_out_reading, influences).
narrative_ontology:cs_axiom('9422bf5d-cc27-41c7-b12c-14298b26bcb9', foundational, base_liability_survives_beta_label).
narrative_ontology:cs_axiom_status(base_liability_survives_beta_label, holdable).
narrative_ontology:cs_axiom_grounding('9422bf5d-cc27-41c7-b12c-14298b26bcb9', base_liability_survives_beta_label, deontological).
narrative_ontology:cs_axiom('9422bf5d-cc27-41c7-b12c-14298b26bcb9', foundational, shield_lapses_with_genuine_testing_phase).
narrative_ontology:cs_axiom_status(shield_lapses_with_genuine_testing_phase, holdable).
narrative_ontology:cs_axiom_grounding('9422bf5d-cc27-41c7-b12c-14298b26bcb9', shield_lapses_with_genuine_testing_phase, instrumental).
narrative_ontology:cs_reference_frame('9422bf5d-cc27-41c7-b12c-14298b26bcb9', time_bounded_testing_disclosure_with_preserved_liability).
narrative_ontology:cs_drift_state('9422bf5d-cc27-41c7-b12c-14298b26bcb9', platformized_perpetual_beta_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('9422bf5d-cc27-41c7-b12c-14298b26bcb9', '').
narrative_ontology:cs_kernel_id(beta_designation_doctrine__narrow_warning_reading, beta_designation_doctrine).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(beta_designation_doctrine__narrow_warning_reading, software_vendors).
narrative_ontology:constraint_beneficiary(beta_designation_doctrine__narrow_warning_reading, platform_beta_channel_operators).
narrative_ontology:constraint_victim(beta_designation_doctrine__narrow_warning_reading, beta_end_users).
narrative_ontology:constraint_victim(beta_designation_doctrine__narrow_warning_reading, independent_developers).
narrative_ontology:constraint_victim(beta_designation_doctrine__narrow_warning_reading, early_access_purchasers).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(beta_designation_doctrine__narrow_warning_reading, early_access_purchasers).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Apply the beta label to releases, draft the license terms that accompany it, and decide when a testing phase ends (often when a business goal is met rather than when an exit criterion is satisfied). They receive field telemetry, bug reports, and reduced exposure to defect claims while the label holds. Under this reading the shield is conditional: they must be able to show real testing, and they cannot disclaim the base liability that survives the label.
narrative_ontology:constraint_stakeholder(beta_designation_doctrine__narrow_warning_reading, software_vendors, agenda_setter,
    powerful, biographical, mobile, global).
narrative_ontology:stakeholder_secondary_role(beta_designation_doctrine__narrow_warning_reading, software_vendors, beneficiary).

% Run the beta tracks through which most testing is distributed (mobile test channels, storefront early-access programs), set admission terms developers must accept, collect a platform share on any paid beta, and receive testing telemetry at no cost. Intermediary liability rules and channel terms buffer them from product-defect claims. They can rewrite channel rules at will; developers and users cannot.
narrative_ontology:constraint_stakeholder(beta_designation_doctrine__narrow_warning_reading, platform_beta_channel_operators, beneficiary,
    institutional, generational, arbitrage, global).

% Install beta builds, often to reach a feature available nowhere else or because an employer, school, or family account sits on the beta track. They lose data, hit crashes, and file the bug reports that make the testing phase 'genuine'. Personal-injury claims survive the label, but the harms they actually suffer are mostly data loss and wasted time, which the license terms disclaim. Declining usually means losing access, not merely losing stability.
narrative_ontology:constraint_stakeholder(beta_designation_doctrine__narrow_warning_reading, beta_end_users, payer,
    powerless, biographical, constrained, global).

% Ship through the same channels without the legal staff of a large vendor. They must document a genuine testing phase to keep their own shield, pay channel fees on paid betas, and absorb the support burden of users recruited by the platform's discovery surface. Leaving the channel means losing distribution entirely.
narrative_ontology:constraint_stakeholder(beta_designation_doctrine__narrow_warning_reading, independent_developers, payer,
    moderate, biographical, constrained, global).

% Pay for software advertised as unfinished, expecting the consumer protections that attach to a purchase, and receive roadmap influence and early features in return. They carry the product's defect risk while also funding its development, and they can usually stop buying. Their organized complaints and refund demands are the main pressure that keeps a paid beta from running forever.
narrative_ontology:constraint_stakeholder(beta_designation_doctrine__narrow_warning_reading, early_access_purchasers, payer,
    organized, biographical, mobile, national).
narrative_ontology:stakeholder_secondary_role(beta_designation_doctrine__narrow_warning_reading, early_access_purchasers, beneficiary).

% Share data, devices, or infrastructure with beta software they never installed and received no notice of: a partner's synced calendar, a client's corrupted file format, a household device on an automatic update channel. They have no contractual relationship with the vendor and no seat in the beta conversation; their only avenue is a post-hoc liability claim, which the label is used to complicate. They would object that the tester's consent is not their consent.
narrative_ontology:constraint_stakeholder(beta_designation_doctrine__narrow_warning_reading, non_user_third_parties, excluded,
    powerless, biographical, trapped, regional).

% Adjudicate warranty and consumer-protection disputes in which 'beta' is offered as a defense, review the terms platforms and vendors impose, and decide case by case what counts as genuine testing and which liabilities survive. They depend on records the vendor produces, see only the disputes that are litigated, and can impose remedies that would change channel terms across a jurisdiction.
narrative_ontology:constraint_stakeholder(beta_designation_doctrine__narrow_warning_reading, courts_and_regulators, observer,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(beta_designation_doctrine__narrow_warning_reading, software_vendors).
narrative_ontology:fixing_cost_class(beta_designation_doctrine__narrow_warning_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared vocabulary for software maturity and a voluntary channel for real-world testing: users calibrate expectations and opt in, vendors stage rollouts and collect defect data, and courts get a recognizable signal to interpret when a defect claim arrives.
% TRANSFER_FUNCTION: Moves defect risk, testing labor, and bug-report data from vendors and channel operators to beta users, early-access buyers, and small developers; moves a liability discount, a maturity signal, and telemetry in the other direction; and takes a channel fee on paid beta transactions to platform operators.
% ABSENT_VOICES: People harmed by beta software they never installed have no seat: they would object that the tester's informed consent does not bind them. Users in mandatory-update or platform-locked environments also cannot decline the beta track, so their 'consent' is not audible as refusal. Both are excluded seats; neither the vendor nor the platform represents them.
% DISAPPEARANCE_RATIONALE: If the beta designation vanished overnight, testing would not stop but would be relabeled (early access, preview, insider build, developer channel), and the liability allocation now argued through the label would migrate into warranty terms, fitness-for-purpose claims, and ordinary negligence. Vendors would lose a cheap maturity signal, users a warning, and courts a recognizable status. Channel operators would reorganize their track names and terms, and excluded third parties would gain a slightly clearer path to ordinary liability.
% FOUNDING_PROBLEM: Software is defective when it ships and cannot be fully validated before release; early release needs a way to be honest about maturity while obtaining real-world testing and feedback, without either pretending the software is finished or letting the vendor escape responsibility altogether.
% FOUNDING_PROBLEM_CORROBORATION: Vendors attest the problem is live, citing staged rollouts, crash telemetry, and developer-preview programs where testing is real. Outside the benefiting set, consumer-protection regulators, HCI researchers who study beta programs, and plaintiffs' counsel attest that much consumer-facing beta is marketing plus a liability device: releases run for years without exit criteria and users rarely see the defect data. Courts have split, treating the label as relevant context in some disputes and as ordinary marketing in others. No single authority resolves it, which is why the status is contested rather than live or dead.
narrative_ontology:disappearance_verdict(beta_designation_doctrine__narrow_warning_reading, world_rearranges).
narrative_ontology:founding_problem_status(beta_designation_doctrine__narrow_warning_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(beta_designation_doctrine__narrow_warning_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(beta_designation_doctrine__narrow_warning_reading, 'none', 1).
narrative_ontology:epsilon_provenance(beta_designation_doctrine__narrow_warning_reading, 0.52, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(beta_designation_doctrine__narrow_warning_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(beta_designation_doctrine__narrow_warning_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(beta_designation_doctrine__narrow_warning_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The interval (0-30) models roughly three decades of commercial beta practice, 1995-2025. Base extractiveness ends at 0.52: the transfer of defect risk and testing labor is real, but this reading's preservation of base liability bounds it well below the pure-extraction range. Suppression is 0.38: clickwrap terms, arbitration clauses, and platform lock-in narrow exit without eliminating it, and stable releases usually remain available, which is why accessibility collapse is only 0.35. Theater is 0.48 and rises fastest of the three series, because a growing share of beta-labeled consumer releases have no exit criteria and no defect-discovery function - the label performs maturity while delivering marketing and legal cover. Resistance at 0.40 reflects consumer-advocacy, regulatory, and class-action pressure against indefinite beta shields. The three series share one time grid so every metric is authored at every examined time point; the final values are the base_properties values.
 *
 * PERSPECTIVAL GAP:
 *   The same doctrine looks different from each seat. From the vendor's seat beta is a voluntary testing convention with informed participants and a bounded shield; from the platform seat it is a distribution feature with neutral-looking track names; from the user seat it is the only route to a feature, carrying data loss and an arbitration clause; from the small developer's seat it is a compliance burden plus a channel fee; from the excluded third party's seat it is a warning addressed to someone else entirely. The engine computes these differences from power and exit data rather than from authored classification: constrained payer seats land near the target end, mobile beneficiary seats near the beneficiary end, and early-access purchasers land closer to symmetric than other payers because they can walk away from a purchase.
 *
 * DIRECTIONALITY LOGIC:
 *   Declared beneficiaries are the seats that collect from the arrangement: software vendors (liability discount, telemetry, testing labor) and platform channel operators (channel fees, data). Declared victims are the seats that bear its costs: beta end users (defect risk, data loss, unpaid testing labor), independent developers (documentation burden, channel fees, support load), and early-access purchasers (defect risk while funding development). Exit modulates the derived directionality: end users and independent developers have constrained exit and sit nearest the full-target end; early-access purchasers can decline to buy, which pulls them toward the middle. The vendor seat would derive as nearly a pure beneficiary, so it carries an override (power atom powerful, d = 0.20) reflecting that this reading imposes genuine compliance costs on vendors - they must show a real testing phase and cannot disclaim base liability. The platform seat needs no override: arbitrage-grade exit and an intermediary position already produce a near-zero d. The receipt surface names software_vendors as gain_flow, since the liability discount and testing labor accrue to the vendor that applies the label, while platform operators capture a separate channel rent.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate behind the beta designation is a testing disclosure: the label exists to be honest about maturity while testing happens and to expire when it stops. Under the narrow reading whether the mandate is alive is a per-program factual question, not a global one, and the evidence is genuinely split: security and platform developer previews have real exit criteria and defect flows, while consumer-facing betas routinely run for years and end on a marketing decision. The tangled_rope classification keeps both halves visible. A default to snare would mislabel the real coordination function (shared maturity vocabulary, opt-in testing, telemetry) as pure extraction; a default to rope would hide the asymmetric transfer of defect risk and the enforcement machinery required to keep the expiry real. The R5 check is the diagnostic: founding_problem_status is contested and the disappearance verdict is world_rearranges, so no capture or zombie flag is raised. Fixing cost is authored prohibitive for the dispersed payers - terms are adhesive, disputes are typically arbitrated, and the seat capturing the gains has the legal resources to litigate each boundary - even though a single jurisdiction's statutory clarification would be administratively cheap; the effective cost of dislodging the arrangement system-wide is what the field records.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This constraint is the narrow_warning_reading of the kernel beta_designation_doctrine; where is the disagreement with sibling readings structurally located?',
    'Compare the readings'' structural elements: the duration condition (bounded vs indefinite), the liability element (base liability preserved vs comprehensive waiver vs categorical unavailability), and the scope element (all software contexts vs critical-systems carve-out). Identify which element each pair differs on.',
    'If the disagreement sits at the duration condition, the narrow reading is a boundary dispute inside one testing framework; if it sits at the liability element, the readings are different constraints with different victim sets and different epsilon, and family decomposition rather than a single averaged story is the correct representation.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Where the contested kernel''s readings structurally diverge from this one.').

omega_variable(
    genuine_testing_measurability,
    'What operational test distinguishes a genuine testing phase from a marketing label that persists indefinitely?',
    'Pre-registered exit criteria, defect-discovery rate per unit time, rollback frequency, telemetry review cadence, and whether fixes reach the beta cohort before general release. An external audit of a sample of beta programs could measure these.',
    'If no test is administrable, the narrow reading collapses into the expansive one in practice: the duration condition becomes unenforceable, the shield is indefinite by default, and effective extractiveness rises substantially.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(genuine_testing_measurability, empirical, 'Whether ''genuine testing phase'' can be operationalized and audited.').

omega_variable(
    consent_vs_adhesive_risk_transfer,
    'Does a beta disclosure convert risk-bearing into informed consent, given that users cannot evaluate defect probability from the label?',
    'Compare comprehension studies of beta notices against actual defect rates, and examine whether opt-in is meaningful where the feature is beta-only. Survey data on why users join beta tracks.',
    'If the label does not produce comprehension, the ''informed'' half of the warning reading does less work than it appears, and the user seat''s directionality moves toward the full-target end even under the narrow reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(consent_vs_adhesive_risk_transfer, conceptual, 'Whether disclosure is consent or adhesive risk transfer.').

omega_variable(
    base_liability_boundary,
    'Where does ''base product liability'' end and disclaimable economic loss begin for beta software harms (data loss, device corruption, downstream business loss)?',
    'Map the actual distribution of beta-related harms in warranty and consumer-protection adjudication against the liability categories that survive disclaimers in each jurisdiction.',
    'If most real beta harms fall on the disclaimable side, the narrow reading''s promise of preserved liability protects a small share of the experienced cost, and the arrangement''s effective extraction is higher than the reading''s self-description implies.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(base_liability_boundary, empirical, 'The boundary between non-waivable base liability and disclaimable economic loss.').

omega_variable(
    kernel_referent_ambiguity,
    'Is the kernel beta_designation_doctrine best framed as the contractual text of beta terms, the industry practice of beta programs, or the judicial doctrine interpreting both?',
    'Check which framing the structural data (kernel_codification, authority_grounding) actually describes, and whether a different framing would change the commitment-system classification.',
    'Under a contract-text framing the kernel is fixed_text with lineage authority; under the practice framing used here it is distributed with practice authority. The relative force of the readings changes with the framing: a text framing tends to favor the expansive reading, a practice framing tends to favor the narrow reading.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(kernel_referent_ambiguity, conceptual, 'Framing under-determination for the kernel''s referent.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(beta_designation_doctrine__narrow_warning_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(beta_tr_t0, beta_designation_doctrine__narrow_warning_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement(beta_tr_t6, beta_designation_doctrine__narrow_warning_reading, theater_ratio, 6, 0.24).
narrative_ontology:measurement(beta_tr_t12, beta_designation_doctrine__narrow_warning_reading, theater_ratio, 12, 0.31).
narrative_ontology:measurement(beta_tr_t18, beta_designation_doctrine__narrow_warning_reading, theater_ratio, 18, 0.38).
narrative_ontology:measurement(beta_tr_t24, beta_designation_doctrine__narrow_warning_reading, theater_ratio, 24, 0.44).
narrative_ontology:measurement(beta_tr_t30, beta_designation_doctrine__narrow_warning_reading, theater_ratio, 30, 0.48).

% Extraction over time
narrative_ontology:measurement(beta_be_t0, beta_designation_doctrine__narrow_warning_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(beta_be_t6, beta_designation_doctrine__narrow_warning_reading, base_extractiveness, 6, 0.36).
narrative_ontology:measurement(beta_be_t12, beta_designation_doctrine__narrow_warning_reading, base_extractiveness, 12, 0.42).
narrative_ontology:measurement(beta_be_t18, beta_designation_doctrine__narrow_warning_reading, base_extractiveness, 18, 0.47).
narrative_ontology:measurement(beta_be_t24, beta_designation_doctrine__narrow_warning_reading, base_extractiveness, 24, 0.5).
narrative_ontology:measurement(beta_be_t30, beta_designation_doctrine__narrow_warning_reading, base_extractiveness, 30, 0.52).

% Suppression requirement over time
narrative_ontology:measurement(beta_su_t0, beta_designation_doctrine__narrow_warning_reading, suppression_requirement, 0, 0.2).
narrative_ontology:measurement(beta_su_t6, beta_designation_doctrine__narrow_warning_reading, suppression_requirement, 6, 0.25).
narrative_ontology:measurement(beta_su_t12, beta_designation_doctrine__narrow_warning_reading, suppression_requirement, 12, 0.29).
narrative_ontology:measurement(beta_su_t18, beta_designation_doctrine__narrow_warning_reading, suppression_requirement, 18, 0.33).
narrative_ontology:measurement(beta_su_t24, beta_designation_doctrine__narrow_warning_reading, suppression_requirement, 24, 0.36).
narrative_ontology:measurement(beta_su_t30, beta_designation_doctrine__narrow_warning_reading, suppression_requirement, 30, 0.38).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(beta_designation_doctrine__narrow_warning_reading, information_standard).
narrative_ontology:affects_constraint(beta_designation_doctrine__narrow_warning_reading, beta_designation_doctrine__expansive_shield_reading).
narrative_ontology:affects_constraint(beta_designation_doctrine__narrow_warning_reading, beta_designation_doctrine__severity_carve_out_reading).

% DUAL FORMULATION NOTE:
% Kernel-family decomposition: the same beta-designation commitment emits structurally distinct constraints under different readings. This file is the narrow warning reading; the edges point to the other readings of the same kernel. Each member carries its own epsilon, beneficiary/victim set, and classification; nothing is averaged across the family.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(beta_designation_doctrine__narrow_warning_reading, powerful, 0.2).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
