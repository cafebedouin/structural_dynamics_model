% ============================================================================
% CONSTRAINT STORY: udhr_authority__aspirational_sovereignty_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_udhr_authority__aspirational_sovereignty_reading, []).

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
 *   constraint_id: udhr_authority__aspirational_sovereignty_reading
 *   human_readable: UDHR Authority as Consent-Gated Moral Guidance
 *   domain: international_law/political_philosophy/human_rights_doctrine
 *
 * SUMMARY:
 *   The United Nations General Assembly proclaimed the Universal Declaration
 *   of Human Rights as a common standard of achievement, not as a treaty. In
 *   this reading its authority is moral and its legal force runs through
 *   state consent: a state becomes bound only by ratifying an instrument or
 *   by accepting a customary rule as law, and international tribunals have
 *   jurisdiction only where states have accepted it. Treaty bodies receive
 *   reports and issue non-binding views; the International Court of Justice
 *   hears interstate disputes only with consent; the Security Council's human
 *   rights role is selective and political. States therefore keep a veto over
 *   every obligation, while individuals hold rights that no international
 *   forum can enforce for them without their government's agreement.
 *
 * KEY AGENTS:
 *   - consent_holding_states: Primary beneficiary (institutional/arbitrage) â negotiate, ratify, reserve, and decline obligations; retain veto
 *   - rights_claimants_without_remedy: Primary target (powerless/trapped) â bear the cost of unenforceability
 *   - human_rights_treaty_bodies: Secondary actor (institutional/analytical) â interpret the instruments without coercive power
 *   - civil_society_ngos: Excluded advocate (organized/constrained) â push for binding enforcement but are absent from consent decisions
 *   - un_general_assembly: Standard-setter (institutional/constrained) â proclaims norms it cannot bind members to
 *   - international_court_of_justice: Consent-bound adjudicator (institutional/analytical) â has no compulsory jurisdiction
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(udhr_authority__aspirational_sovereignty_reading, 0.3).
domain_priors:suppression_score(udhr_authority__aspirational_sovereignty_reading, 0.4).
domain_priors:theater_ratio(udhr_authority__aspirational_sovereignty_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(udhr_authority__aspirational_sovereignty_reading, extractiveness, 0.3).
narrative_ontology:constraint_metric(udhr_authority__aspirational_sovereignty_reading, suppression_requirement, 0.4).
narrative_ontology:constraint_metric(udhr_authority__aspirational_sovereignty_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(udhr_authority__aspirational_sovereignty_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(udhr_authority__aspirational_sovereignty_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(udhr_authority__aspirational_sovereignty_reading, tangled_rope).
narrative_ontology:human_readable(udhr_authority__aspirational_sovereignty_reading, "UDHR Authority as Consent-Gated Moral Guidance").
narrative_ontology:topic_domain(udhr_authority__aspirational_sovereignty_reading, "international_law/political_philosophy/human_rights_doctrine").

domain_priors:requires_active_enforcement(udhr_authority__aspirational_sovereignty_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(udhr_authority__aspirational_sovereignty_reading, '82bee9ec-4a96-47fd-a2b5-1646bc6d6b0f').
narrative_ontology:cs_kernel_codification('82bee9ec-4a96-47fd-a2b5-1646bc6d6b0f', fixed_text).
narrative_ontology:cs_authority_grounding('82bee9ec-4a96-47fd-a2b5-1646bc6d6b0f', practice).
narrative_ontology:cs_interpretation_layer_present('82bee9ec-4a96-47fd-a2b5-1646bc6d6b0f').
narrative_ontology:cs_reading_relation('82bee9ec-4a96-47fd-a2b5-1646bc6d6b0f', udhr_authority__binding_universalism_reading, forecloses).
narrative_ontology:cs_reading_relation('82bee9ec-4a96-47fd-a2b5-1646bc6d6b0f', udhr_authority__customary_emergence_reading, influences).
narrative_ontology:cs_axiom('82bee9ec-4a96-47fd-a2b5-1646bc6d6b0f', foundational, state_consent_gates_binding_obligation).
narrative_ontology:cs_axiom_status(state_consent_gates_binding_obligation, holdable).
narrative_ontology:cs_axiom_grounding('82bee9ec-4a96-47fd-a2b5-1646bc6d6b0f', state_consent_gates_binding_obligation, conventional).
narrative_ontology:cs_axiom('82bee9ec-4a96-47fd-a2b5-1646bc6d6b0f', foundational, udhr_authority_is_moral_persuasion).
narrative_ontology:cs_axiom_status(udhr_authority_is_moral_persuasion, holdable).
narrative_ontology:cs_axiom_grounding('82bee9ec-4a96-47fd-a2b5-1646bc6d6b0f', udhr_authority_is_moral_persuasion, deontological).
narrative_ontology:cs_reference_frame('82bee9ec-4a96-47fd-a2b5-1646bc6d6b0f', charter_sovereignty_framework).
narrative_ontology:cs_drift_state('82bee9ec-4a96-47fd-a2b5-1646bc6d6b0f', contemporary_human_rights_regime, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('82bee9ec-4a96-47fd-a2b5-1646bc6d6b0f', '').
narrative_ontology:cs_kernel_id(udhr_authority__aspirational_sovereignty_reading, udhr_authority).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(udhr_authority__aspirational_sovereignty_reading, consent_holding_states).
narrative_ontology:constraint_victim(udhr_authority__aspirational_sovereignty_reading, rights_claimants_without_remedy).
narrative_ontology:constraint_vindicates(udhr_authority__aspirational_sovereignty_reading, sovereign_equality_of_states).
narrative_ontology:constraint_vindicates(udhr_authority__aspirational_sovereignty_reading, consent_based_legitimacy).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Negotiate and adopt human rights instruments, decide ratification, attach reservations, and opt out of protocols. They invoke sovereign equality to reject jurisdiction they have not accepted. The Declaration gives them a shared moral vocabulary and legitimacy cover while obligations remain voluntary. Exit is easy: they can decline, reserve, or denounce.
narrative_ontology:constraint_stakeholder(udhr_authority__aspirational_sovereignty_reading, consent_holding_states, agenda_setter,
    institutional, generational, arbitrage, global).

% Individuals and groups whose rights are violated by their own state or by others. The Declaration names their claims, but without their state's consent to a treaty and a protocol no tribunal will hear them; they carry the burden of persuasion and wait on the same governments that violate them. Leaving is not an option because the violation is in their home jurisdiction.
narrative_ontology:constraint_stakeholder(udhr_authority__aspirational_sovereignty_reading, rights_claimants_without_remedy, payer,
    powerless, biographical, trapped, national).

% Receive state reports, issue concluding observations and general comments, and hear individual communications only where states have accepted the procedure. They interpret the Declaration-derived instruments but cannot order remedies or compel compliance; their authority depends on states continuing to submit reports and fund them.
narrative_ontology:constraint_stakeholder(udhr_authority__aspirational_sovereignty_reading, human_rights_treaty_bodies, agenda_setter,
    institutional, generational, analytical, global).
narrative_ontology:stakeholder_secondary_role(udhr_authority__aspirational_sovereignty_reading, human_rights_treaty_bodies, observer).

% Document violations and submit shadow reports, advocating for binding enforcement and universal jurisdiction. They have standing in review processes but not at the consent table; their proposals for compulsory jurisdiction are rejected as sovereignty violations. They speak for claimants who cannot appear.
narrative_ontology:constraint_stakeholder(udhr_authority__aspirational_sovereignty_reading, civil_society_ngos, excluded,
    organized, biographical, constrained, global).

% Proclaims the Declaration as a common standard, hosts treaty negotiations and adoption, and cannot bind member states to the standards it proclaims. Its resolutions carry moral weight but no legal obligation, and its authority depends on member states' continued participation.
narrative_ontology:constraint_stakeholder(udhr_authority__aspirational_sovereignty_reading, un_general_assembly, agenda_setter,
    institutional, generational, constrained, global).

% Adjudicates disputes between states only where both have consented to jurisdiction; human rights claims reach it as interstate disputes, not individual petitions. It has no bailiff and no compulsory jurisdiction; its authority rests on states' willingness to be bound by its judgments.
narrative_ontology:constraint_stakeholder(udhr_authority__aspirational_sovereignty_reading, international_court_of_justice, observer,
    institutional, civilizational, analytical, universal).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(udhr_authority__aspirational_sovereignty_reading, consent_holding_states).
narrative_ontology:fixing_cost_class(udhr_authority__aspirational_sovereignty_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: The arrangement supplies a single shared normative vocabulary (the Declaration's rights catalog) plus a legitimate procedure by which states can assume obligations at the pace and scope they accept. It coordinates cross-tradition agreement on moral standards without overriding any state's legal autonomy: the standard is uniform in language and voluntary in incidence.
% TRANSFER_FUNCTION: Moves moral authority from the declaratory text into states' consent processes, and shifts the burden of realizing rights from duty-bearers with enforceable obligations to rights-holders who must persuade their own governments to accept jurisdiction. States receive legitimacy; claimants receive recognition without remedy.
% ABSENT_VOICES: Individuals and groups whose rights are violated but who hold no standing to enforce them. They are absent from the consent table and represented only indirectly by NGOs and by treaty bodies that lack coercive power. They would object that consent makes protection optional.
% DISAPPEARANCE_RATIONALE: If the consent requirement vanished overnight, treaty bodies and courts would acquire compulsory jurisdiction, and ratification strategies, reservations, the ICJ's docket, and the Declaration's function as a shared standard would all reorganize. The named stakeholders exist because real arrangements depend on the consent gate.
% FOUNDING_PROBLEM: After the Second World War, states needed a universal normative standard that could be proclaimed across different legal and moral traditions without overriding sovereignty; the drafting problem was to articulate rights all could affirm while binding only the governments that chose to be bound.
% FOUNDING_PROBLEM_CORROBORATION: States themselves attest that consent remains necessary. Outside the beneficiary set, the ICJ's consensual jurisdiction and the non-binding character of treaty-body views attest that the consent gate is still operative. Rights advocates and some scholars contest whether the founding problem is still the relevant one, arguing that it has been superseded by the demand for enforceable protection.
narrative_ontology:disappearance_verdict(udhr_authority__aspirational_sovereignty_reading, world_rearranges).
narrative_ontology:founding_problem_status(udhr_authority__aspirational_sovereignty_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(udhr_authority__aspirational_sovereignty_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(udhr_authority__aspirational_sovereignty_reading, 'none', 1).
narrative_ontology:epsilon_provenance(udhr_authority__aspirational_sovereignty_reading, 0.3, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(udhr_authority__aspirational_sovereignty_reading_tests).
:- end_tests(udhr_authority__aspirational_sovereignty_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.30: the arrangement imposes real costs (reporting, monitoring, reputational exposure, and the burden of unrealized rights) but does not coerce states into substantive compliance. Suppression is 0.40 because the consent gate closes off compulsory adjudication for claimants; it operates on alternatives rather than on persons. Theater is 0.42: the interpretive and reporting machinery does genuine work, but a substantial share of activity is declaratory ritual and periodic review whose outputs are non-binding. The measurement series share one time grid (1948, 1966, 1976, 1993, 2006, 2020, 2026) for every tracked metric, so no metric is sampled at a point another metric does not cover. Extraction rises as the machinery thickens while remaining formally consent-based; suppression rises as interpretive bodies and review mechanisms accumulate, then plateaus under state pushback. Claim and metrics are independent: the claimed tangled_rope records the coordination-plus-asymmetry structure, while the metrics record the actual moderate extraction.
 *
 * PERSPECTIVAL GAP:
 *   From the consent-holding state seat the constraint is a legitimate coordination framework: it confers a common normative language and preserves legal autonomy, so its directionality sits near the beneficiary end. From the rights-claimant seat the same structure is extractive: recognition without remedy, with costs borne by the violated, so its directionality sits near the target end. Treaty bodies sit between them, deriving authority from the states they interpret and from the text they apply. The engine computes per-seat classifications from this structural data; the divergence between the state seat and the claimant seat is the measurement, not a contradiction to resolve.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are consent_holding_states: they set and administer the consent rules and collect the legitimacy the arrangement produces, so their d is low and their effective extraction is damped or inverted into subsidy. Victims are rights_claimants_without_remedy: they bear the cost of unenforceability, so their d is high and their effective extraction is amplified. Exit modulation sharpens both ends: states have arbitrage-grade exit (they can decline, reserve, or withdraw), which pulls them toward the beneficiary end; claimants are trapped in their home jurisdiction, which pulls them toward the full-target end. Treaty bodies, NGOs, the General Assembly, and the ICJ are declared neither beneficiary nor victim, so they take the engine's structural fallback.
 *
 * MANDATROPHY ANALYSIS:
 *   The arrangement's founding mandate was to proclaim universal rights; whether that mandate has atrophied into consent administration is exactly what classification separates. Claiming tangled_rope rather than snare keeps the genuine coordination function in view: the shared standard coordinates expectations and states really are net beneficiaries. Claiming it rather than rope keeps the asymmetric cost allocation in view: the same structure that coordinates assigns unenforceability to claimants. The omega on cost incidence records what evidence would move the boundary in either direction.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_locus,
    'This story instantiates one reading of the udhr_authority kernel; which structural element do the sibling readings actually contest?',
    'Compare sibling constraints'' authored extractiveness, beneficiary sets, and power atoms against this reading''s.',
    'If the contest is located in the bindingness premise rather than in beneficiary structure, a consent-preserving variant would classify nearer rope, and this reading''s tangled_rope claim would narrow to the enforcement asymmetry.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_locus, conceptual, 'Committer-frame uncertainty about where the kernel readings diverge.').

omega_variable(
    consent_gate_natural_or_constructed,
    'Is the state-consent requirement a structural feature of the international legal order or a constructed privilege that states maintain?',
    'Institutional comparison with supranational courts that exercise compulsory jurisdiction (e.g. the European Court of Human Rights after states accepted compulsory jurisdiction), and with historical moments when states accepted binding adjudication.',
    'If constructed, low extraction on states is captured benefit rather than a structural floor, and the arrangement sits nearer snare from the claimant seat.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(consent_gate_natural_or_constructed, conceptual, 'Natural feature versus constructed privilege in the consent gate.').

omega_variable(
    unenforceability_cost_incidence,
    'Do the costs of non-enforceability fall primarily on rights claimants or on states?',
    'Outcome data comparing individual communications under optional protocols with domestic remedies: remedy rates, time to remedy, and costs borne during delay.',
    'If claimants bear most of the cost, effective extraction is higher than the state-autonomy measure suggests and the tangled_rope claim moves toward snare at the claimant seat.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(unenforceability_cost_incidence, empirical, 'Incidence of the cost of unenforceability.').

omega_variable(
    moral_authority_independence,
    'Does the Declaration''s moral authority do independent work, or is it fully derivative of state consent?',
    'Trace instances where Declaration norms shaped domestic constitutions, courts, or state behavior without treaty obligation (constitutional borrowing, norm diffusion, social mobilization).',
    'If independent, the consent gate is one of several authority channels and the constraint is less extractive; if derivative, the sovereignty reading fully describes the authority structure.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(moral_authority_independence, empirical, 'Whether moral guidance is an independent authority channel.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(udhr_authority__aspirational_sovereignty_reading, 1948, 2026).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(udhr_tr_t1948, udhr_authority__aspirational_sovereignty_reading, theater_ratio, 1948, 0.18).
narrative_ontology:measurement(udhr_tr_t1966, udhr_authority__aspirational_sovereignty_reading, theater_ratio, 1966, 0.22).
narrative_ontology:measurement(udhr_tr_t1976, udhr_authority__aspirational_sovereignty_reading, theater_ratio, 1976, 0.26).
narrative_ontology:measurement(udhr_tr_t1993, udhr_authority__aspirational_sovereignty_reading, theater_ratio, 1993, 0.31).
narrative_ontology:measurement(udhr_tr_t2006, udhr_authority__aspirational_sovereignty_reading, theater_ratio, 2006, 0.36).
narrative_ontology:measurement(udhr_tr_t2020, udhr_authority__aspirational_sovereignty_reading, theater_ratio, 2020, 0.4).
narrative_ontology:measurement(udhr_tr_t2026, udhr_authority__aspirational_sovereignty_reading, theater_ratio, 2026, 0.42).

% Extraction over time
narrative_ontology:measurement(udhr_be_t1948, udhr_authority__aspirational_sovereignty_reading, base_extractiveness, 1948, 0.12).
narrative_ontology:measurement(udhr_be_t1966, udhr_authority__aspirational_sovereignty_reading, base_extractiveness, 1966, 0.18).
narrative_ontology:measurement(udhr_be_t1976, udhr_authority__aspirational_sovereignty_reading, base_extractiveness, 1976, 0.22).
narrative_ontology:measurement(udhr_be_t1993, udhr_authority__aspirational_sovereignty_reading, base_extractiveness, 1993, 0.26).
narrative_ontology:measurement(udhr_be_t2006, udhr_authority__aspirational_sovereignty_reading, base_extractiveness, 2006, 0.29).
narrative_ontology:measurement(udhr_be_t2020, udhr_authority__aspirational_sovereignty_reading, base_extractiveness, 2020, 0.3).
narrative_ontology:measurement(udhr_be_t2026, udhr_authority__aspirational_sovereignty_reading, base_extractiveness, 2026, 0.3).

% Suppression requirement over time
narrative_ontology:measurement(udhr_su_t1948, udhr_authority__aspirational_sovereignty_reading, suppression_requirement, 1948, 0.1).
narrative_ontology:measurement(udhr_su_t1966, udhr_authority__aspirational_sovereignty_reading, suppression_requirement, 1966, 0.16).
narrative_ontology:measurement(udhr_su_t1976, udhr_authority__aspirational_sovereignty_reading, suppression_requirement, 1976, 0.23).
narrative_ontology:measurement(udhr_su_t1993, udhr_authority__aspirational_sovereignty_reading, suppression_requirement, 1993, 0.3).
narrative_ontology:measurement(udhr_su_t2006, udhr_authority__aspirational_sovereignty_reading, suppression_requirement, 2006, 0.36).
narrative_ontology:measurement(udhr_su_t2020, udhr_authority__aspirational_sovereignty_reading, suppression_requirement, 2020, 0.39).
narrative_ontology:measurement(udhr_su_t2026, udhr_authority__aspirational_sovereignty_reading, suppression_requirement, 2026, 0.4).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(udhr_authority__aspirational_sovereignty_reading, information_standard).
narrative_ontology:affects_constraint(udhr_authority__aspirational_sovereignty_reading, udhr_authority__binding_universalism_reading).
narrative_ontology:affects_constraint(udhr_authority__aspirational_sovereignty_reading, udhr_authority__customary_emergence_reading).

% DUAL FORMULATION NOTE:
% The udhr_authority kernel is decomposed into three readings because the same Declaration supports structurally distinct constraints: consent-gated moral guidance (this story), universally binding rights (binding_universalism_reading), and binding custom through state practice (customary_emergence_reading). Their extractiveness differs because the referent arrangement is assessed differently by each reading: this reading measures low extraction on state autonomy; the others measure higher extraction from states' claims of non-obligation. Each story is epsilon-invariant on its own; the family is linked here.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
