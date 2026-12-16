% ============================================================================
% CONSTRAINT STORY: npt_treaty_text__nnws_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_npt_treaty_text__nnws_reading, []).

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
 *   constraint_id: npt_treaty_text__nnws_reading
 *   human_readable: NPT Article VI as Binding Disarmament Obligation (Non-Nuclear-Weapon-State Reading)
 *   domain: international_law/arms_control
 *
 * SUMMARY:
 *   The Treaty on the Non-Proliferation of Nuclear Weapons is a single text
 *   that different parties read as different constraints. This story is the
 *   non-nuclear-weapon-state reading: Articles I-II restrain NNWS, Article IV
 *   compensates them with technology access, and Article VI is the binding
 *   consideration for that restraint, so non-proliferation is a conditional
 *   purchase of nuclear-weapon-state compliance rather than an unconditional
 *   duty. On this reading the standing arrangement is a reciprocal bargain
 *   whose disarmament half has never been enforced: IAEA safeguards verify
 *   NNWS compliance while no comparable machinery touches NWS arsenals,
 *   Review Conference commitments are hortatory, and the only legal
 *   alternative (the TPNW) binds no nuclear-armed state. Sibling readings
 *   instantiate the same kernel differently: nws_reading treats
 *   non-proliferation as the binding enforceable constraint on NNWS and
 *   Article VI as aspirational; withdrawal_threshold_reading contests what
 *   Article X permits when the bargain is seen to fail. Each reading produces
 *   its own epsilon over the same text; this story generates only the NNWS
 *   reading.
 *
 * KEY AGENTS:
 *   - non_nuclear_weapon_states: primary target (organized/constrained) - bear safeguards and the foregone nuclear option; assert conditional restraint
 *   - nuclear_weapon_states: primary beneficiary (powerful/mobile) - retain arsenals, face no verification, are not enforced against
 *   - iaea_secretariat: verification administrator (institutional/constrained) - mandate covers NNWS only
 *   - un_security_council: enforcement venue (institutional/constrained) - NWS hold vetoes, no measures on Article VI
 *   - tpnw_states_parties: alternative-regime payers (organized/constrained) - prohibition treaty binds no nuclear-armed state
 *   - non_party_nuclear_states: excluded possessors (powerful/constrained) - outside obligations and conferences, inside strategic effects
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(npt_treaty_text__nnws_reading, 0.55).
domain_priors:suppression_score(npt_treaty_text__nnws_reading, 0.42).
domain_priors:theater_ratio(npt_treaty_text__nnws_reading, 0.6).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(npt_treaty_text__nnws_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(npt_treaty_text__nnws_reading, suppression_requirement, 0.42).
narrative_ontology:constraint_metric(npt_treaty_text__nnws_reading, theater_ratio, 0.6).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(npt_treaty_text__nnws_reading, accessibility_collapse, 0.42).
narrative_ontology:constraint_metric(npt_treaty_text__nnws_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(npt_treaty_text__nnws_reading, tangled_rope).
narrative_ontology:human_readable(npt_treaty_text__nnws_reading, "NPT Article VI as Binding Disarmament Obligation (Non-Nuclear-Weapon-State Reading)").
narrative_ontology:topic_domain(npt_treaty_text__nnws_reading, "international_law/arms_control").

domain_priors:requires_active_enforcement(npt_treaty_text__nnws_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(npt_treaty_text__nnws_reading, '6380bfc1-dd0c-4de9-b997-58730a20da5a').
narrative_ontology:cs_kernel_codification('6380bfc1-dd0c-4de9-b997-58730a20da5a', fixed_text).
narrative_ontology:cs_authority_grounding('6380bfc1-dd0c-4de9-b997-58730a20da5a', distributed).
narrative_ontology:cs_reading_relation('6380bfc1-dd0c-4de9-b997-58730a20da5a', npt_treaty_text__nws_reading, coexists_with).
narrative_ontology:cs_reading_relation('6380bfc1-dd0c-4de9-b997-58730a20da5a', npt_treaty_text__withdrawal_threshold_reading, influences).
narrative_ontology:cs_axiom('6380bfc1-dd0c-4de9-b997-58730a20da5a', foundational, article_vi_binding_disarmament_obligation).
narrative_ontology:cs_axiom_status(article_vi_binding_disarmament_obligation, holdable).
narrative_ontology:cs_axiom_grounding('6380bfc1-dd0c-4de9-b997-58730a20da5a', article_vi_binding_disarmament_obligation, conventional).
narrative_ontology:cs_axiom('6380bfc1-dd0c-4de9-b997-58730a20da5a', foundational, nnws_restraint_conditioned_on_nws_disarmament).
narrative_ontology:cs_axiom_status(nnws_restraint_conditioned_on_nws_disarmament, holdable).
narrative_ontology:cs_axiom_grounding('6380bfc1-dd0c-4de9-b997-58730a20da5a', nnws_restraint_conditioned_on_nws_disarmament, deontological).
narrative_ontology:cs_reference_frame('6380bfc1-dd0c-4de9-b997-58730a20da5a', reciprocal_disarmament_bargain).
narrative_ontology:cs_drift_state('6380bfc1-dd0c-4de9-b997-58730a20da5a', post_tpnw_entry_into_force, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('6380bfc1-dd0c-4de9-b997-58730a20da5a', '').
narrative_ontology:cs_kernel_id(npt_treaty_text__nnws_reading, npt_treaty_text).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(npt_treaty_text__nnws_reading, nuclear_weapon_states).
narrative_ontology:constraint_victim(npt_treaty_text__nnws_reading, non_nuclear_weapon_states).
narrative_ontology:constraint_victim(npt_treaty_text__nnws_reading, tpnw_states_parties).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(npt_treaty_text__nnws_reading, non_nuclear_weapon_states).
narrative_ontology:constraint_vindicates(npt_treaty_text__nnws_reading, article_vi_good_faith_obligation).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Forgo nuclear weapons under Articles I-II, open their nuclear facilities to IAEA safeguards and inspections, and accept export-control limits on sensitive technology. They read Article VI as the consideration for that restraint: the nuclear-weapon states owe disarmament negotiations in good faith, and non-proliferation is conditional on their compliance. They receive real security and civilian-technology benefits from the regime, but no consequence has ever attached to nuclear-weapon-state non-compliance. Leaving under Article X is legal yet forfeits technology cooperation, security assurances, and standing; the TPNW offers a separate legal venue that binds no nuclear-armed state.
narrative_ontology:constraint_stakeholder(npt_treaty_text__nnws_reading, non_nuclear_weapon_states, payer,
    organized, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(npt_treaty_text__nnws_reading, non_nuclear_weapon_states, beneficiary).

% Hold and modernize nuclear arsenals while the universalized norm against acquisition legitimizes their monopoly. No verification comparable to NNWS safeguards applies to their disarmament obligations, and Article VI negotiations have produced bilateral reductions and no multilateral framework. They are criticized at Review Conferences but face no material consequence, and their Security Council vetoes shelter them from enforcement. They do not need to exit: non-compliance with the disarmament pledge carries no institutional cost.
narrative_ontology:constraint_stakeholder(npt_treaty_text__nnws_reading, nuclear_weapon_states, beneficiary,
    powerful, generational, mobile, global).

% Administers comprehensive safeguards agreements and the Additional Protocol, the regime's only operating verification machinery. Its mandate covers non-nuclear-weapon states; no counterpart mandate exists for nuclear-weapon-state disarmament. Its budget, Board, and authority depend on member states that include the nuclear-weapon states, which limits how far it can press the verification asymmetry.
narrative_ontology:constraint_stakeholder(npt_treaty_text__nnws_reading, iaea_secretariat, agenda_setter,
    institutional, generational, constrained, global).

% Handles enforcement consequences for non-compliance and withdrawal, and has imposed sanctions on North Korea and measures on Iran. Its permanent members are all nuclear-weapon states holding vetoes, and it has never adopted measures addressing their Article VI compliance. Non-nuclear-weapon states see its enforcement as one-directional.
narrative_ontology:constraint_stakeholder(npt_treaty_text__nnws_reading, un_security_council, agenda_setter,
    institutional, generational, constrained, global).

% Non-nuclear-weapon states that concluded the NPT's disarmament half would not be delivered through NPT machinery and negotiated a separate prohibition treaty in 2017. They remain NPT parties and press their reading at Review Conferences, but the prohibition regime binds no nuclear-armed state and has no verification against them. Their alternative lowers the cost of leaving the NPT's disarmament framework while leaving the practical structure unchanged.
narrative_ontology:constraint_stakeholder(npt_treaty_text__nnws_reading, tpnw_states_parties, payer,
    organized, generational, constrained, global).

% Remain outside the treaty while holding nuclear arsenals (India and Pakistan openly, Israel opaquely). They bear none of its obligations and receive little of its technology cooperation, though India obtained a supplier waiver without NPT safeguards. They are absent from Review Conferences and would object that the regime's obligations bind only signatories while its security benefits accrue to their rivals.
narrative_ontology:constraint_stakeholder(npt_treaty_text__nnws_reading, non_party_nuclear_states, excluded,
    powerful, generational, constrained, regional).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(npt_treaty_text__nnws_reading, nuclear_weapon_states).
narrative_ontology:fixing_cost_class(npt_treaty_text__nnws_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Establishes a verifiable norm against further nuclear acquisition and a legal framework for peaceful nuclear cooperation. Roughly 190 states coordinate expectations: acquisition is illegitimate, nuclear materials are tracked, civilian technology flows under safeguards, and Review Conferences give parties a standing venue to check one another's compliance.
% TRANSFER_FUNCTION: Moves restraint one way and legitimacy the other: non-nuclear-weapon states surrender the nuclear option, accept inspections, and give up fuel-cycle freedom; nuclear-weapon states keep their arsenals and collect the security dividend of universalized non-proliferation plus the diplomatic credit of the disarmament pledge. Technology access and security assurances flow back to the non-nuclear states as the stated consideration.
% ABSENT_VOICES: States that inherited nuclear weapons and gave them up (Ukraine, Kazakhstan, Belarus, South Africa) bear the consequences of the bargain but have little voice in the disarmament debate; non-parties India, Pakistan, and Israel declined the obligations entirely; populations exposed to nuclear deterrence and future generations have no seat. TPNW states are present but their agenda is excluded from binding outcomes by consensus rule and nuclear-weapon-state vetoes.
% DISAPPEARANCE_RATIONALE: If the NPT vanished overnight, comprehensive safeguards obligations would lose their legal basis, the norm against acquisition would fragment, and some non-nuclear-weapon states would reconsider their options within years. Nuclear-weapon states would lose the legitimacy cover for their arsenals, and the IAEA verification and export-control architecture built on the treaty would have to be re-founded. The disarmament half cuts the other way: the arsenals would remain, but the restraint of others would not.
% FOUNDING_PROBLEM: In the 1960s five states had nuclear weapons, several more had active programs, and projections ran to twenty or thirty nuclear-armed states within a generation. The treaty was built to halt the spread and to bind the possessors to negotiate disarmament so that no state could claim a permanent advantage.
% FOUNDING_PROBLEM_CORROBORATION: Nuclear-weapon states attest that non-proliferation is still live (North Korea, Iran) and that disarmament proceeds step by step. Non-nuclear-weapon states and independent analysts attest that the non-proliferation half succeeded while the disarmament half is dead: SIPRI and Federation of American Scientists arsenal data show modernization rather than reduction, the 2022 Review Conference produced no final document, and the ICJ's 1996 advisory opinion affirmed an Article VI obligation to pursue negotiations. Declassified records of the 1968 negotiations corroborate the bargain structure from outside the benefiting parties.
narrative_ontology:disappearance_verdict(npt_treaty_text__nnws_reading, world_rearranges).
narrative_ontology:founding_problem_status(npt_treaty_text__nnws_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(npt_treaty_text__nnws_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(npt_treaty_text__nnws_reading, 'none', 1).
narrative_ontology:epsilon_provenance(npt_treaty_text__nnws_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(npt_treaty_text__nnws_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(npt_treaty_text__nnws_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(npt_treaty_text__nnws_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate (0.55) rather than high because the regime delivers genuine goods to the states it restrains: security, technology access, and a verification system that has kept the number of nuclear-armed states in single digits. What it extracts is the option value of nuclear weapons plus the cost of inspection, and it can extract no more than NNWS voluntarily accept, since enforcement against them is the only strong enforcement in the system. Suppression is moderate (0.42): Article X withdrawal is legal and was used by North Korea, so the constraint holds through technology dependence, security dependence, and sanctions risk rather than formal prohibition. Theater is high (0.60) because the Review Conference process generates commitments (the 2000 thirteen steps, the 2010 action plan) that no machinery implements, and the consensus rule converts disarmament into paper; the 2022 conference produced no final document at all. Accessibility collapse is moderate (0.42): TPNW, withdrawal, bilateral diplomacy, and non-alignment are all available alternatives, though none moves a nuclear-weapon state. Resistance is substantial (0.55): NNWS organized the humanitarian initiative and the TPNW, but remain institutionally weak against vetoes. All three tracked metrics share one six-point grid (1970, 1985, 1995, 2005, 2015, 2025); suppression_requirement is tracked because the interval records a real enforcement-capacity change - Additional Protocol (1997), export controls and the PSI (2003), and sanctions on North Korea and Iran - concentrated on NNWS while NWS disarmament enforcement stayed at zero. The claimed type is a hybrid of coordination and asymmetric extraction because both are structurally present.
 *
 * PERSPECTIVAL GAP:
 *   The seat divergence is the story. From the nuclear-weapon-state seat the treaty is a functioning security regime they sustain: Article VI progress is real (arsenals far below Cold War peaks), step-by-step is the responsible path, and faster movement would be destabilizing. From the non-nuclear-weapon-state seat the same structure is a one-way ratchet: their obligations are verified and their restraint is enforceable, while the disarmament pledge is verified nowhere and enforced by no one. The IAEA seat sees daily compliance by NNWS and has no mandate touching NWS. The Security Council seat enforces against the powerless and is silent about the powerful. Each seat's directionality follows from where the flows go; the engine computes them from the declared data rather than from the treaty's own language.
 *
 * DIRECTIONALITY LOGIC:
 *   Non-nuclear-weapon states are the primary targets: listed as victims, bearing the inspections and the foregone option, with constrained but real exit - near the target end without being trapped. TPNW states share that position and add the cost of an alternative that binds no one. Nuclear-weapon states sit at the beneficiary end: they collect the non-proliferation dividend, face no verification, and are mobile because ignoring Article VI carries no institutional price. IAEA and Security Council are institutional seats whose formal authority is real but bounded by member-state control; neither collects the extraction nor bears it, placing them near symmetric. Non-party nuclear states are outside the flows and sit near the beneficiary end by default. No directionality overrides are needed: beneficiary/victim declarations plus exit options already distinguish the seats.
 *
 * MANDATROPHY ANALYSIS:
 *   The non-proliferation function is live: the founding problem (spread) is still being solved and still exists. The disarmament mandate is the contested half. If its founding problem were judged dead while the arrangement persists, the engine's mismatch consumer would flag capture - exactly the structure this reading alleges: the disarmament mandate no longer functions, yet the regime persists because nuclear-weapon states benefit from it. The reading's own answer is contested rather than dead, because NNWS and NWS dispute whether the problem is gone or merely unsolved, so classification does not auto-flag capture; the gain-capture omega carries that open question instead. This is also why the claimed type is not pure extraction: the coordination function is not a cover story, it is real and it works, and the asymmetry rides on top of it.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_nnws,
    'This constraint is one reading of the npt_treaty_text kernel: how would the sibling readings classify the same text, and where is the disagreement located?',
    'Generate and compare nws_reading and withdrawal_threshold_reading as separate constraints under the same engine; locate the difference in the Article VI force premise and the Article X threshold premise.',
    'nws_reading locates the binding constraint on NNWS non-proliferation and treats Article VI as aspirational, which would lower NWS directionality and raise NNWS suppression; withdrawal_threshold_reading contests Article X, which changes exit_options for every seat. This reading''s epsilon stays fixed to its own premise.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_nnws, conceptual, 'One reading of the NPT treaty-text kernel; siblings instantiate different epsilon over the same text.').

omega_variable(
    article_vi_determinate_content,
    'Does Article VI''s obligation have determinate legal content (a duty to achieve elimination, or to negotiate), or is it a pledge without enforceable content?',
    'The ICJ''s 1996 advisory opinion reads it as an obligation to pursue negotiations in good faith; further adjudication, state practice, or a Review Conference interpretive document would specify content.',
    'If determinate and unmet, NWS non-compliance is a material breach and the conditionality argument strengthens; if indeterminate, the NPT reduces to a non-proliferation-only regime and the extraction borne by NNWS rises.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(article_vi_determinate_content, conceptual, 'Whether Article VI has enforceable content.').

omega_variable(
    conditionality_legal_force,
    'Is the NNWS non-proliferation obligation legally conditional on NWS Article VI compliance, or unconditional?',
    'Textual reading of Articles II, VI, and X (no explicit conditionality clause); state practice (no NNWS has claimed legal release from Article II); treaty-law analysis under the Vienna Convention.',
    'If conditional, the arrangement is a reciprocal contract whose NWS breach releases NNWS restraint; if unconditional, the asymmetry is one-sided and the structure moves toward pure extraction.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(conditionality_legal_force, conceptual, 'Whether the NNWS reading''s conditionality claim has legal force.').

omega_variable(
    nws_gain_capture,
    'Do NWS capture the gains of NNWS restraint, or is the non-proliferation benefit diffuse across all states, including NNWS?',
    'Counterfactual proliferation analysis and distributional accounting of security benefits; comparison of NNWS security outcomes under extended deterrence versus non-alignment.',
    'If diffuse, NWS directionality moves toward symmetric and the coordination component dominates; if captured, NWS sit at the beneficiary end and the extraction account dominates.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(nws_gain_capture, empirical, 'Whether the gains of restraint accrue to NWS or are diffuse.').

omega_variable(
    tpnw_displacement,
    'Does the TPNW constitute a real exit that lowers the constraint''s suppression, or an expressive alternative that leaves the practical structure unchanged?',
    'Measure whether TPNW membership changes NNWS behavior (nuclear cooperation, security alignments, withdrawal rates) or NWS disarmament behavior; NWS do not participate.',
    'If a real alternative, accessibility collapse is lower and theater rises (expressive only); if it changes NWS behavior, extraction falls.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(tpnw_displacement, empirical, 'Whether the TPNW is a real alternative or expressive resistance.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(npt_treaty_text__nnws_reading, 1970, 2025).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(npt__tr_t1970, npt_treaty_text__nnws_reading, theater_ratio, 1970, 0.28).
narrative_ontology:measurement(npt__tr_t1985, npt_treaty_text__nnws_reading, theater_ratio, 1985, 0.38).
narrative_ontology:measurement(npt__tr_t1995, npt_treaty_text__nnws_reading, theater_ratio, 1995, 0.42).
narrative_ontology:measurement(npt__tr_t2005, npt_treaty_text__nnws_reading, theater_ratio, 2005, 0.5).
narrative_ontology:measurement(npt__tr_t2015, npt_treaty_text__nnws_reading, theater_ratio, 2015, 0.56).
narrative_ontology:measurement(npt__tr_t2025, npt_treaty_text__nnws_reading, theater_ratio, 2025, 0.6).

% Extraction over time
narrative_ontology:measurement(npt__be_t1970, npt_treaty_text__nnws_reading, base_extractiveness, 1970, 0.38).
narrative_ontology:measurement(npt__be_t1985, npt_treaty_text__nnws_reading, base_extractiveness, 1985, 0.45).
narrative_ontology:measurement(npt__be_t1995, npt_treaty_text__nnws_reading, base_extractiveness, 1995, 0.44).
narrative_ontology:measurement(npt__be_t2005, npt_treaty_text__nnws_reading, base_extractiveness, 2005, 0.48).
narrative_ontology:measurement(npt__be_t2015, npt_treaty_text__nnws_reading, base_extractiveness, 2015, 0.52).
narrative_ontology:measurement(npt__be_t2025, npt_treaty_text__nnws_reading, base_extractiveness, 2025, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(npt__su_t1970, npt_treaty_text__nnws_reading, suppression_requirement, 1970, 0.25).
narrative_ontology:measurement(npt__su_t1985, npt_treaty_text__nnws_reading, suppression_requirement, 1985, 0.3).
narrative_ontology:measurement(npt__su_t1995, npt_treaty_text__nnws_reading, suppression_requirement, 1995, 0.34).
narrative_ontology:measurement(npt__su_t2005, npt_treaty_text__nnws_reading, suppression_requirement, 2005, 0.38).
narrative_ontology:measurement(npt__su_t2015, npt_treaty_text__nnws_reading, suppression_requirement, 2015, 0.4).
narrative_ontology:measurement(npt__su_t2025, npt_treaty_text__nnws_reading, suppression_requirement, 2025, 0.42).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(npt_treaty_text__nnws_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(npt_treaty_text__nnws_reading, npt_treaty_text__nws_reading).
narrative_ontology:affects_constraint(npt_treaty_text__nnws_reading, npt_treaty_text__withdrawal_threshold_reading).

% DUAL FORMULATION NOTE:
% The NPT text is a kernel; nnws_reading (Article VI binding, restraint conditional), nws_reading (non-proliferation binding on NNWS, Article VI aspirational), and withdrawal_threshold_reading (Article X high vs low threshold) instantiate different constraints over the same text. Their epsilon differ: this reading assesses the standing arrangement as moderately extractive (0.55) because the disarmament consideration is unenforced, while nws_reading finds lower extraction because the regime delivers security. They are linked as a family; each is generated separately.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
