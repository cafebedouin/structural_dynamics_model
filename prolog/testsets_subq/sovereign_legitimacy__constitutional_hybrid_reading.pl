% ============================================================================
% CONSTRAINT STORY: sovereign_legitimacy__constitutional_hybrid_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_sovereign_legitimacy__constitutional_hybrid_reading, []).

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
 *   constraint_id: sovereign_legitimacy__constitutional_hybrid_reading
 *   human_readable: Dual-Sourced Sovereignty: Inherited Symbol and Delegated Power under Constitutional Mediation
 *   domain: political/constitutional
 *
 * SUMMARY:
 *   Constitutional monarchies split sovereign authority across two sources: a
 *   hereditary head of state who holds ceremonial and symbolic authority, and
 *   elected officials who exercise political authority, with constitutional
 *   law (written constitutions, statutory settlements, conventions, judicial
 *   review) mediating where one ends and the other begins. The arrangement
 *   covers very different legal orders: the United Kingdom (conventions plus
 *   statute, no codified constitution), Japan (the 1947 Constitution, Article
 *   1 grounding the Emperor in the will of the people), Spain (the 1978
 *   Constitution, Title II), the Netherlands, Belgium, Denmark, Sweden,
 *   Norway, and the Commonwealth realms sharing one Crown under the Statute
 *   of Westminster. The interval maps one unit to roughly one decade: t=0 is
 *   c. 1720, the consolidation after the 1688-1715 settlement, and t=30 is
 *   the 2020s, by which the political half had grown and the hereditary half
 *   had contracted to ceremony. The claim and the metrics are authored
 *   independently: the claim is my structural judgment that the arrangement
 *   is coordination with asymmetric distribution riding on it, while the
 *   metrics describe its measured operation, which is now modest in
 *   extraction and low in coercion but still actively enforced at the
 *   boundary.
 *
 * KEY AGENTS:
 *   - hereditary_monarch: Primary beneficiary of the inherited half (powerful / identity_locked) - collects status, income, and symbolic authority
 *   - elected_officials: Beneficiary of the delegated half (institutional / constrained) - collects policy power sheltered by ceremonial cover
 *   - constitutional_interpreters: Agenda-setter of the boundary rule (institutional / constrained) - draws where ceremony ends
 *   - voting_citizenry: Beneficiary and payer (organized / constrained) - receives symbolic services, funds the household, holds the ballot
 *   - republican_movement: Payer (moderate / constrained) - bears the constitutional closure of the pure popular-sovereignty form
 *   - absolutist_monarchists: Payer (powerless / constrained) - bears the constitutional closure of the pure royal form
 *   - non_citizen_residents: Excluded (powerless / constrained) - governed by both halves, standing in neither
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(sovereign_legitimacy__constitutional_hybrid_reading, 0.3).
domain_priors:suppression_score(sovereign_legitimacy__constitutional_hybrid_reading, 0.2).
domain_priors:theater_ratio(sovereign_legitimacy__constitutional_hybrid_reading, 0.35).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(sovereign_legitimacy__constitutional_hybrid_reading, extractiveness, 0.3).
narrative_ontology:constraint_metric(sovereign_legitimacy__constitutional_hybrid_reading, suppression_requirement, 0.2).
narrative_ontology:constraint_metric(sovereign_legitimacy__constitutional_hybrid_reading, theater_ratio, 0.35).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(sovereign_legitimacy__constitutional_hybrid_reading, accessibility_collapse, 0.25).
narrative_ontology:constraint_metric(sovereign_legitimacy__constitutional_hybrid_reading, resistance, 0.35).

% --- Constraint claim ---
narrative_ontology:constraint_claim(sovereign_legitimacy__constitutional_hybrid_reading, tangled_rope).
narrative_ontology:human_readable(sovereign_legitimacy__constitutional_hybrid_reading, "Dual-Sourced Sovereignty: Inherited Symbol and Delegated Power under Constitutional Mediation").
narrative_ontology:topic_domain(sovereign_legitimacy__constitutional_hybrid_reading, "political/constitutional").

domain_priors:requires_active_enforcement(sovereign_legitimacy__constitutional_hybrid_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(sovereign_legitimacy__constitutional_hybrid_reading, '867a1cc2-1a5d-4bb2-9403-5e1ba01fc241').
narrative_ontology:cs_kernel_codification('867a1cc2-1a5d-4bb2-9403-5e1ba01fc241', formalized).
narrative_ontology:cs_authority_grounding('867a1cc2-1a5d-4bb2-9403-5e1ba01fc241', practice).
narrative_ontology:cs_interpretation_layer_present('867a1cc2-1a5d-4bb2-9403-5e1ba01fc241').
narrative_ontology:cs_reading_relation('867a1cc2-1a5d-4bb2-9403-5e1ba01fc241', sovereign_legitimacy__monarchical_reading, forecloses).
narrative_ontology:cs_reading_relation('867a1cc2-1a5d-4bb2-9403-5e1ba01fc241', sovereign_legitimacy__republican_reading, coexists_with).
narrative_ontology:cs_axiom('867a1cc2-1a5d-4bb2-9403-5e1ba01fc241', foundational, dual_source_authority_co_legitimate).
narrative_ontology:cs_axiom_status(dual_source_authority_co_legitimate, holdable).
narrative_ontology:cs_axiom_grounding('867a1cc2-1a5d-4bb2-9403-5e1ba01fc241', dual_source_authority_co_legitimate, conventional).
narrative_ontology:cs_axiom('867a1cc2-1a5d-4bb2-9403-5e1ba01fc241', foundational, constitutional_mediation_binds_both_sources).
narrative_ontology:cs_axiom_status(constitutional_mediation_binds_both_sources, holdable).
narrative_ontology:cs_axiom_grounding('867a1cc2-1a5d-4bb2-9403-5e1ba01fc241', constitutional_mediation_binds_both_sources, deontological).
narrative_ontology:cs_axiom('867a1cc2-1a5d-4bb2-9403-5e1ba01fc241', secondary, personal_prerogative_operative).
narrative_ontology:cs_axiom_status(personal_prerogative_operative, overridden).
narrative_ontology:cs_axiom_grounding('867a1cc2-1a5d-4bb2-9403-5e1ba01fc241', personal_prerogative_operative, conventional).
narrative_ontology:cs_reference_frame('867a1cc2-1a5d-4bb2-9403-5e1ba01fc241', dual_source_balanced_settlement).
narrative_ontology:cs_drift_state('867a1cc2-1a5d-4bb2-9403-5e1ba01fc241', contemporary_judicialization_and_personalization, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('867a1cc2-1a5d-4bb2-9403-5e1ba01fc241', '').
narrative_ontology:cs_kernel_id(sovereign_legitimacy__constitutional_hybrid_reading, sovereign_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(sovereign_legitimacy__constitutional_hybrid_reading, hereditary_monarch).
narrative_ontology:constraint_beneficiary(sovereign_legitimacy__constitutional_hybrid_reading, elected_officials).
narrative_ontology:constraint_beneficiary(sovereign_legitimacy__constitutional_hybrid_reading, constitutional_interpreters).
narrative_ontology:constraint_beneficiary(sovereign_legitimacy__constitutional_hybrid_reading, voting_citizenry).
narrative_ontology:constraint_victim(sovereign_legitimacy__constitutional_hybrid_reading, republican_movement).
narrative_ontology:constraint_victim(sovereign_legitimacy__constitutional_hybrid_reading, absolutist_monarchists).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(sovereign_legitimacy__constitutional_hybrid_reading, voting_citizenry).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Inherits the headship of state by bloodline and performs the ceremonial and symbolic work of the office: opening parliaments, accrediting ambassadors, receiving ministers, embodying the state's continuity across elections. Receives public funding and retains substantial private wealth, and the office constitutes the person's identity: leaving would mean dissolving who they are. Holds formal prerogative powers that are in practice exercised on ministerial advice.
narrative_ontology:constraint_stakeholder(sovereign_legitimacy__constitutional_hybrid_reading, hereditary_monarch, beneficiary,
    powerful, generational, identity_locked, national).
narrative_ontology:stakeholder_secondary_role(sovereign_legitimacy__constitutional_hybrid_reading, hereditary_monarch, agenda_setter).

% Hold and exercise the political authority of the state: legislating, forming governments, directing the prerogative in the monarch's name. Gain from a non-partisan head of state absorbing the ceremonial and legitimacy work while they wield policy power, and from a succession that never becomes an electoral contest. Are bounded by the constitutional boundary: they cannot remove the hereditary half by ordinary means without a legitimacy crisis, and must defer to conventions and courts in reading the line.
narrative_ontology:constraint_stakeholder(sovereign_legitimacy__constitutional_hybrid_reading, elected_officials, beneficiary,
    institutional, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(sovereign_legitimacy__constitutional_hybrid_reading, elected_officials, agenda_setter).

% Vote for the political half of sovereignty and receive the symbolic services of the hereditary half: representation, national identity, continuity across governments. Fund the household through taxes and carry the costs of boundary disputes when the two halves collide. Their exit is the ballot, which changes officials but not the form of state.
narrative_ontology:constraint_stakeholder(sovereign_legitimacy__constitutional_hybrid_reading, voting_citizenry, beneficiary,
    organized, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(sovereign_legitimacy__constitutional_hybrid_reading, voting_citizenry, payer).

% Judges, constitutional lawyers, and custodians of convention who decide where ceremony ends and politics begins: royal assent, the scope of prerogative, sovereign immunity, ministerial advice. Hold the pen on the boundary rule and are themselves bound by text, precedent, and the political reaction to their rulings.
narrative_ontology:constraint_stakeholder(sovereign_legitimacy__constitutional_hybrid_reading, constitutional_interpreters, agenda_setter,
    institutional, generational, constrained, national).

% Advocates replacing the hereditary head of state with an elected or appointed one. Lives under an order that enshrines bloodline succession, contributes to the household it opposes, and is treated as a live but never agenda-setting voice: the form of state is not put to a binding vote. Its preferred outcome has no route to decision while the boundary is treated as settled law rather than a political question.
narrative_ontology:constraint_stakeholder(sovereign_legitimacy__constitutional_hybrid_reading, republican_movement, payer,
    moderate, biographical, constrained, national).

% Hold that the sovereign should reign as well as rule, that authority descends from the Crown rather than being delegated to it. Live under a settlement that confines the monarch to ceremony and that many of them regard as a usurpation; their position is treated publicly as archaic. Bear the cost of a constitutionally closed-off view, though they lose little materially.
narrative_ontology:constraint_stakeholder(sovereign_legitimacy__constitutional_hybrid_reading, absolutist_monarchists, payer,
    powerless, generational, constrained, national).

% Live under the Crown's authority without standing in either source of legitimacy: they cannot inherit the throne and cannot vote for the political half. Any objection they have to the form of state has no channel. They may naturalize or leave, but the constitutional boundary is drawn without them.
narrative_ontology:constraint_stakeholder(sovereign_legitimacy__constitutional_hybrid_reading, non_citizen_residents, excluded,
    powerless, biographical, constrained, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(sovereign_legitimacy__constitutional_hybrid_reading, hereditary_monarch).
narrative_ontology:fixing_cost_class(sovereign_legitimacy__constitutional_hybrid_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Reconciles two problems that pure forms solve badly: succession (a hereditary head needs no election, coalition, or campaign) and consent (political decisions need the governed's authorization). The hybrid assigns succession to the symbolic office and consent to the political one, with constitutional law holding the line between them.
% TRANSFER_FUNCTION: Moves symbolic authority and public revenue to the hereditary office, and moves governing power from the Crown to elected officials; the constitutional interpretation layer moves boundary decisions to courts and convention custodians. Legitimacy is transferred in both directions: the elected half borrows the Crown's continuity, the Crown borrows the elected half's democratic warrant.
% ABSENT_VOICES: Those who want the form of state itself put to a constituent decision: republican citizens are present as critics but never as agenda-setters. Non-citizen residents live under both halves without standing in either. Future generations are bound by an entrenched boundary they never consented to.
% DISAPPEARANCE_RATIONALE: If the dual-sourcing vanished overnight, both halves would have to be replaced: a republic would invent a presidency or a parliamentary headship, or an absolutist restoration would return power to the Crown, and some arbiter (a constituent assembly, a court, a new convention) would have to redraw the boundary. The functions are load-bearing enough that disappearance forces rearrangement, even though critics argue the rearrangement could preserve the coordination at lower cost.
% FOUNDING_PROBLEM: How to reconcile hereditary succession with popular government after the wars of religion and dynastic conflict: keep the continuity of the state out of the electoral contest while subordinating the sovereign to law.
% FOUNDING_PROBLEM_CORROBORATION: Constitutional historians and comparativists outside the royal household attest that the settlement solved succession and civil-conflict problems (the 1688-1701 British settlement, the Spanish 1978 transition, the Japanese 1947 constitution). Republicans outside the beneficiary set attest the problem is dead and the symbolic function could be carried by a non-hereditary office, while the monarchy itself attests the symbolic function remains live. No party outside the debate corroborates the extraction question, which is where the disagreement actually sits.
narrative_ontology:disappearance_verdict(sovereign_legitimacy__constitutional_hybrid_reading, world_rearranges).
narrative_ontology:founding_problem_status(sovereign_legitimacy__constitutional_hybrid_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(sovereign_legitimacy__constitutional_hybrid_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(sovereign_legitimacy__constitutional_hybrid_reading, 'none', 1).
narrative_ontology:epsilon_provenance(sovereign_legitimacy__constitutional_hybrid_reading, 0.3, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(sovereign_legitimacy__constitutional_hybrid_reading_tests).
:- end_tests(sovereign_legitimacy__constitutional_hybrid_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is modest (0.30 at interval end): the hereditary office's material claim on the governed is small relative to output, though its status and symbolic claim is large. Suppression is low (0.20): republican parties are legal and the form of state has been abolished elsewhere, though lese-majesty law, inviolability provisions, and social sanction still impose costs. Theater is moderate (0.35): the ceremonial work is the office's acknowledged function, but much ritual is surplus to it. Accessibility collapse is low (0.25): alternatives are highly visible (parliamentary republics everywhere), so understanding the arrangement does not make a republic unthinkable. Resistance is moderate (0.35): republicans, reformists, and occasional monarchist purists actively contest it. The measurement grid is shared: every tracked metric is authored at 0, 6, 12, 18, 24, and 30, mapping one unit to roughly a decade from the post-1688 consolidation to the present. The series show the documented trajectory: falling extraction and coercion as the Crown's patronage and repressive apparatus shrank, with theater rising as ceremony became a larger share of what the office does. Suppression_requirement is tracked because the story specifically tracks enforcement-capacity change, not because a static picture needed a series. Claim and metrics are independent authored facts: the claim is my structural judgment (tangled_rope: coordination plus asymmetric distribution), and the metrics describe the arrangement's operation; neither was tuned to the other.
 *
 * PERSPECTIVAL GAP:
 *   From the monarch's seat the arrangement is a demanding service under identity-lock; from the republican's seat it is an unearned subsidy protected by the difficulty of changing the form of state; from the elected official's seat it is a legitimacy subsidy that makes their power look continuous and non-partisan; from the interpreter's seat it is a rule-of-law boundary that must be maintained against political pressure. These are structural asymmetries the engine computes from power and exit rather than from these descriptions; the gap between the monarch's and the republican's accounts of the same transfer is the perspectival divergence the arrangement generates.
 *
 * DIRECTIONALITY LOGIC:
 *   The monarch's seat would derive a middling d because identity_locked exit is normally a target-amplifier; but the monarch is the arrangement's clearest beneficiary (status, income, protected prerogative), so a directionality override corrects the exit signal: identity-lock here protects the beneficiary rather than trapping them. Elected officials and interpreters are beneficiaries with constrained exits; their d stays where the derivation puts it. The citizenry is a beneficiary with a payer's secondary role: the derivation reads their beneficiary declaration, and the per-capita cost is genuinely small. Republicans and absolutists are targets: they bear the constitutional order's closure of their preferred form and have no exit from the symbolic order.
 *
 * MANDATROPHY ANALYSIS:
 *   The naive classifications bracket the truth: read only the coordination (state continuity, non-partisan headship, identity representation) and the arrangement looks like net-beneficial coordination; read only hereditary privilege, public funding, and the closure of the form-of-state question and it looks like pure extraction under a legitimacy cover story. The hybrid reading holds both at once: a genuine coordination function with asymmetric distribution riding on it, which is the tangled_rope signature and neither of the pure types. The R5 mismatch consumer reads founding_problem_status (contested) times disappearance_verdict (world_rearranges): no capture flag fires, because the founding problem is not declared dead while the arrangement persists by inertia. If the ceremonial half were shown to be pure theater, the rising theater_ratio would push the same metrics toward the piton signature; the claim does not presume that outcome. The receipt surface: extraction accrues to the hereditary seat, while policy power accrues to the elected one; fixing is prohibitive relative to the modest per-capita benefit because the Crown is woven into oaths, courts, military commissions, and a succession shared across fifteen realms.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_contest_location,
    'This constraint is one reading (constitutional_hybrid_reading) of the sovereign_legitimacy kernel; the sibling readings locate legitimacy entirely in inherited right (monarchical_reading) or entirely in delegated consent (republican_reading). Where is the disagreement actually located: in the source of authority, or in the arbiter of the boundary between the two sources?',
    'Compare constitutional orders where the boundary has been adjudicated (Belgium''s royal resignation crisis, Spain''s inviolability prosecutions, Japan''s constitutional Articles 1-7 disputes) against orders where it is conventional (the UK). If disputes cluster at the boundary rather than at the source, the hybrid reading''s distinctive element is the arbiter, not the dual source.',
    'If the disagreement is at the boundary, then the pure readings'' assessments of the arrangement are mis-aimed: the extractive element is the ambiguity of the arbiter, not the hereditary office as such. If the disagreement is at the source, the hybrid is a temporary truce between the two pure readings and its modest extraction is fragile.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_contest_location, conceptual, 'Whether the kernel contest is about the source of authority or the boundary between sources.').

omega_variable(
    ceremonial_function_real_vs_theatrical,
    'Does the ceremonial half perform a real coordination service (non-partisan head of state, continuity of state identity, diplomatic representation) or is it theatrical surplus that a cheaper appointed office could supply?',
    'Compare parliamentary republics (Ireland, Germany, India) with constitutional monarchies on the functions in question: state continuity, ceremonial neutrality, diplomatic reception, national identity. If equivalent functions are supplied at lower cost, the hereditary element is surplus; if hereditary continuity supplies an identity function that rotating presidencies cannot, it is real coordination.',
    'Determines whether the measured extraction is overhead on top of a real coordination function (tangled_rope) or extraction sustaining a largely theatrical office (piton drift).',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(ceremonial_function_real_vs_theatrical, empirical, 'Whether the ceremonial half is coordination or theater.').

omega_variable(
    boundary_ambiguity_arbiter,
    'Who legitimately decides whether a given act of the sovereign is ceremonial or political, and does the answer change who benefits?',
    'Trace specific boundary cases (refusal of royal assent, dissolution, appointment of ministers, royal advocacy on policy) and record who decided: the monarch, a minister, a court, or a convention. Cross-realm comparison shows different arbiters answering the same question.',
    'If the arbiter is the political half, the monarch''s residual powers are already empty and the extraction is purely symbolic; if the arbiter is the monarch or a court protective of the Crown, the boundary is a real source of power.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(boundary_ambiguity_arbiter, empirical, 'Who arbitrates the ceremonial/political boundary.').

omega_variable(
    foreclosure_as_victimization,
    'Is the cost to those seeking a pure form (republicans, absolutists) a genuine victimization, or the ordinary cost of losing a political contest?',
    'Check whether the pure forms have any available channel (binding referendum, constituent assembly, constitutional amendment) and whether their advocates bear material costs (public funds, legal exposure, social sanction) beyond losing votes.',
    'If genuine victimization, the victims declaration is warranted and the arrangement''s extraction is higher than a purely per-capita calculation suggests. If ordinary political loss, the victim set should shrink to symbolically foreclosed actors and extraction should fall.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(foreclosure_as_victimization, preference, 'Whether pure-form foreclosure counts as victimization.').

omega_variable(
    net_fiscal_incidence,
    'Is the hereditary office a net fiscal cost or net revenue to the public, once the Crown Estate and sovereign grant are netted?',
    'Independent audit netting all transfers (sovereign grant, security, tax exemptions, Crown Estate surplus, tourism effects) across realms.',
    'If net revenue, the material extraction claim weakens and the receipt seat is the treasury rather than the household; if net cost, the household is the receipt seat. The symbolic extraction is unaffected either way.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(net_fiscal_incidence, empirical, 'Whether the hereditary household is net fiscally supported or supporting.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(sovereign_legitimacy__constitutional_hybrid_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(sove_tr_t0, sovereign_legitimacy__constitutional_hybrid_reading, theater_ratio, 0, 0.15).
narrative_ontology:measurement(sove_tr_t6, sovereign_legitimacy__constitutional_hybrid_reading, theater_ratio, 6, 0.19).
narrative_ontology:measurement(sove_tr_t12, sovereign_legitimacy__constitutional_hybrid_reading, theater_ratio, 12, 0.23).
narrative_ontology:measurement(sove_tr_t18, sovereign_legitimacy__constitutional_hybrid_reading, theater_ratio, 18, 0.27).
narrative_ontology:measurement(sove_tr_t24, sovereign_legitimacy__constitutional_hybrid_reading, theater_ratio, 24, 0.31).
narrative_ontology:measurement(sove_tr_t30, sovereign_legitimacy__constitutional_hybrid_reading, theater_ratio, 30, 0.35).

% Extraction over time
narrative_ontology:measurement(sove_be_t0, sovereign_legitimacy__constitutional_hybrid_reading, base_extractiveness, 0, 0.62).
narrative_ontology:measurement(sove_be_t6, sovereign_legitimacy__constitutional_hybrid_reading, base_extractiveness, 6, 0.55).
narrative_ontology:measurement(sove_be_t12, sovereign_legitimacy__constitutional_hybrid_reading, base_extractiveness, 12, 0.48).
narrative_ontology:measurement(sove_be_t18, sovereign_legitimacy__constitutional_hybrid_reading, base_extractiveness, 18, 0.42).
narrative_ontology:measurement(sove_be_t24, sovereign_legitimacy__constitutional_hybrid_reading, base_extractiveness, 24, 0.36).
narrative_ontology:measurement(sove_be_t30, sovereign_legitimacy__constitutional_hybrid_reading, base_extractiveness, 30, 0.3).

% Suppression requirement over time
narrative_ontology:measurement(sove_su_t0, sovereign_legitimacy__constitutional_hybrid_reading, suppression_requirement, 0, 0.5).
narrative_ontology:measurement(sove_su_t6, sovereign_legitimacy__constitutional_hybrid_reading, suppression_requirement, 6, 0.45).
narrative_ontology:measurement(sove_su_t12, sovereign_legitimacy__constitutional_hybrid_reading, suppression_requirement, 12, 0.38).
narrative_ontology:measurement(sove_su_t18, sovereign_legitimacy__constitutional_hybrid_reading, suppression_requirement, 18, 0.3).
narrative_ontology:measurement(sove_su_t24, sovereign_legitimacy__constitutional_hybrid_reading, suppression_requirement, 24, 0.24).
narrative_ontology:measurement(sove_su_t30, sovereign_legitimacy__constitutional_hybrid_reading, suppression_requirement, 30, 0.2).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(sovereign_legitimacy__constitutional_hybrid_reading, identity_coordination).
narrative_ontology:affects_constraint(sovereign_legitimacy__constitutional_hybrid_reading, sovereign_legitimacy__monarchical_reading).
narrative_ontology:affects_constraint(sovereign_legitimacy__constitutional_hybrid_reading, sovereign_legitimacy__republican_reading).

% DUAL FORMULATION NOTE:
% The sovereign_legitimacy kernel decomposes into three readings of one standing arrangement (the constitutional order that distributes authority between an inherited office and a delegated one). Each member is epsilon-invariant on its own: the monarchical reading assesses the arrangement by inherited-right lights, the republican reading by popular-sovereignty lights, and the hybrid reading by constitutional-mediation lights. They share the referent but differ in the reading's lights, so their extraction values legitimately diverge; the hybrid expects the middle value because compromise reduces both pure forms' extraction while adding ambiguity costs. The family links exist so contamination analysis can propagate between readings.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(sovereign_legitimacy__constitutional_hybrid_reading, powerful, 0.12).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
