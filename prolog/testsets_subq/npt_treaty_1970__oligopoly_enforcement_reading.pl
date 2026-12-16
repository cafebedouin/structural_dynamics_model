% ============================================================================
% CONSTRAINT STORY: npt_treaty_1970__oligopoly_enforcement_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_npt_treaty_1970__oligopoly_enforcement_reading, []).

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
 *   constraint_id: npt_treaty_1970__oligopoly_enforcement_reading
 *   human_readable: NPT Enforcement Oligopoly (Articles I-II binding, Article VI contingent)
 *   domain: international_law/nuclear_nonproliferation/regime_theory
 *
 * SUMMARY:
 *   The Nuclear Non-Proliferation Treaty, in force since 1970, fixes a legal
 *   boundary at the five states that had exploded a nuclear device before 1
 *   January 1967. This story reads the treaty as an enforcement regime whose
 *   binding core is the horizontal obligation (Articles I-II: no transfer, no
 *   acquisition) and whose Article VI disarmament commitment is contingent
 *   and aspirational. Under that reading the operative machinery is
 *   asymmetric: every non-nuclear-weapon party accepts comprehensive
 *   safeguards, declarations, and the foreclosure of a deterrent, while the
 *   five recognized possessors accept no comparable inspection and continue
 *   to modernize. The possessors are beneficiaries of a status hierarchy the
 *   treaty universalizes; non-nuclear parties and threshold states bear its
 *   costs; the disarmament coalition objects without effect. Extractiveness
 *   is assessed for the standing arrangement as enforced, not for the
 *   arrangement the reading would prefer.
 *
 * KEY AGENTS:
 *   - - p5_nuclear_weapon_states: Primary beneficiary (institutional/arbitrage) - collects status and security without comprehensive safeguards
 *   - - iaea_secretariat: Enforcement administrator (institutional/constrained) - runs safeguards, cannot inspect possessor arsenals
 *   - - nnws_under_comprehensive_safeguards: Primary target (organized/constrained) - bears inspection and forswearance
 *   - - threshold_nuclear_states: Excluded possessors (moderate/constrained) - denied the status the five hold
 *   - - disarmament_coalition_states: Excluded objector (organized/constrained) - in the room, outside the enforcement structure
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(npt_treaty_1970__oligopoly_enforcement_reading, 0.58).
domain_priors:suppression_score(npt_treaty_1970__oligopoly_enforcement_reading, 0.55).
domain_priors:theater_ratio(npt_treaty_1970__oligopoly_enforcement_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(npt_treaty_1970__oligopoly_enforcement_reading, extractiveness, 0.58).
narrative_ontology:constraint_metric(npt_treaty_1970__oligopoly_enforcement_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(npt_treaty_1970__oligopoly_enforcement_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(npt_treaty_1970__oligopoly_enforcement_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(npt_treaty_1970__oligopoly_enforcement_reading, resistance, 0.52).

% --- Constraint claim ---
narrative_ontology:constraint_claim(npt_treaty_1970__oligopoly_enforcement_reading, tangled_rope).
narrative_ontology:human_readable(npt_treaty_1970__oligopoly_enforcement_reading, "NPT Enforcement Oligopoly (Articles I-II binding, Article VI contingent)").
narrative_ontology:topic_domain(npt_treaty_1970__oligopoly_enforcement_reading, "international_law/nuclear_nonproliferation/regime_theory").

domain_priors:requires_active_enforcement(npt_treaty_1970__oligopoly_enforcement_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(npt_treaty_1970__oligopoly_enforcement_reading, 'da964b96-4700-475f-b8d1-f5e322598b01').
narrative_ontology:cs_kernel_codification('da964b96-4700-475f-b8d1-f5e322598b01', fixed_text).
narrative_ontology:cs_authority_grounding('da964b96-4700-475f-b8d1-f5e322598b01', extraction).
narrative_ontology:cs_interpretation_layer_present('da964b96-4700-475f-b8d1-f5e322598b01').
narrative_ontology:cs_reading_relation('da964b96-4700-475f-b8d1-f5e322598b01', npt_treaty_1970__reciprocal_disarmament_reading, coexists_with).
narrative_ontology:cs_reading_relation('da964b96-4700-475f-b8d1-f5e322598b01', npt_treaty_1970__withdrawal_sovereignty_reading, influences).
narrative_ontology:cs_axiom('da964b96-4700-475f-b8d1-f5e322598b01', foundational, horizontal_restraint_binds_independently_of_disarmament_progress).
narrative_ontology:cs_axiom_status(horizontal_restraint_binds_independently_of_disarmament_progress, holdable).
narrative_ontology:cs_axiom_grounding('da964b96-4700-475f-b8d1-f5e322598b01', horizontal_restraint_binds_independently_of_disarmament_progress, deontological).
narrative_ontology:cs_axiom('da964b96-4700-475f-b8d1-f5e322598b01', foundational, disarmament_obligation_is_security_contingent).
narrative_ontology:cs_axiom_status(disarmament_obligation_is_security_contingent, holdable).
narrative_ontology:cs_axiom_grounding('da964b96-4700-475f-b8d1-f5e322598b01', disarmament_obligation_is_security_contingent, instrumental).
narrative_ontology:cs_reference_frame('da964b96-4700-475f-b8d1-f5e322598b01', horizontal_nonproliferation_primacy).
narrative_ontology:cs_drift_state('da964b96-4700-475f-b8d1-f5e322598b01', contemporary_post_tpnw, gap(authority_erosion, substantial, false)).
narrative_ontology:cs_created_at('da964b96-4700-475f-b8d1-f5e322598b01', '').
narrative_ontology:cs_kernel_id(npt_treaty_1970__oligopoly_enforcement_reading, npt_treaty_1970).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(npt_treaty_1970__oligopoly_enforcement_reading, p5_nuclear_weapon_states).
narrative_ontology:constraint_victim(npt_treaty_1970__oligopoly_enforcement_reading, nnws_under_comprehensive_safeguards).
narrative_ontology:constraint_victim(npt_treaty_1970__oligopoly_enforcement_reading, threshold_nuclear_states).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hold permanent Security Council seats and legal nuclear-weapon status under Article IX's 1 January 1967 cutoff. They bear no comprehensive safeguards obligation, modernize their arsenals, and read Article VI as a good-faith commitment paced by the security environment. Status, deterrence, and the assurance benefits of the regime flow to them while the verification burden flows away from them; Article X withdrawal remains formally available to them at low cost.
narrative_ontology:constraint_stakeholder(npt_treaty_1970__oligopoly_enforcement_reading, p5_nuclear_weapon_states, beneficiary,
    institutional, civilizational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(npt_treaty_1970__oligopoly_enforcement_reading, p5_nuclear_weapon_states, agenda_setter).

% Administers comprehensive safeguards for non-nuclear-weapon parties under INFCIRC/153, conducts inspections and material accounting, and reports noncompliance to its Board of Governors and the Security Council. Its budget and mandate depend on member-state contributions, including those of the nuclear-weapon states, and its authority stops at their arsenal gates, where safeguards agreements are voluntary and partial.
narrative_ontology:constraint_stakeholder(npt_treaty_1970__oligopoly_enforcement_reading, iaea_secretariat, agenda_setter,
    institutional, generational, constrained, global).

% Accept full-scope safeguards, declarations, inspections, and supplier restrictions on their civilian programs in exchange for peaceful-use access and negative security assurances. They forswear any nuclear option while the five recognized possessors retain theirs. Withdrawal is legally available on three months' notice but carries severe penalties, as North Korea's experience demonstrates, so exit exists on paper and is costly in practice.
narrative_ontology:constraint_stakeholder(npt_treaty_1970__oligopoly_enforcement_reading, nnws_under_comprehensive_safeguards, payer,
    organized, generational, constrained, global).

% States that acquired or approached nuclear capability outside the recognized status: India, Pakistan, and Israel never joined; North Korea withdrew; Iran is a party under safeguards whose program is treated as a threat. They are denied supplier cooperation, subjected to export-control denial, sanctions, and non-recognition, and excluded from the treaty's governance. Their regional power is real but the rules that deny them legitimacy were written by the rivals they are denied parity with.
narrative_ontology:constraint_stakeholder(npt_treaty_1970__oligopoly_enforcement_reading, threshold_nuclear_states, payer,
    moderate, generational, constrained, regional).

% Non-aligned and humanitarian-initiative states that press for time-bound disarmament and negotiated the Treaty on the Prohibition of Nuclear Weapons. They are present at review conferences and recorded in final-document disputes, but they hold no seat in the enforcement decisions that shape safeguards, export controls, or Security Council referrals. Their objection is registered and not acted upon.
narrative_ontology:constraint_stakeholder(npt_treaty_1970__oligopoly_enforcement_reading, disarmament_coalition_states, excluded,
    organized, generational, constrained, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(npt_treaty_1970__oligopoly_enforcement_reading, p5_nuclear_weapon_states).
narrative_ontology:fixing_cost_class(npt_treaty_1970__oligopoly_enforcement_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a common verification standard that makes nuclear acquisition visible and costly, plus the assurance that lets states pursue civilian nuclear energy without each hedging toward weapons; it also coordinates the expectations of the five recognized possessors about who may hold what.
% TRANSFER_FUNCTION: Moves the nuclear-deterrent option away from new entrants and concentrates it among the five recognized possessors; moves inspection, declaration, and forswearance burdens from the possessors to non-nuclear-weapon parties; distributes status, Security Council authority, and security guarantees upward.
% ABSENT_VOICES: Threshold states are outside the treaty and outside the room where its rules are made; the prohibition-coalition states are in the room but not in the enforcement structure; the future non-nuclear parties whose civilian programs will carry safeguards costs have no seat at all.
% DISAPPEARANCE_RATIONALE: If the treaty, its safeguards machinery, and the supplier controls vanished overnight, the assurance that makes civilian nuclear trade safe would vanish with them, several states would move toward weapons within months, and the five possessors' legal status would lose its only universalizing frame.
% FOUNDING_PROBLEM: Prevent the spread of nuclear weapons to more states while enabling peaceful nuclear uses, in exchange for a commitment to pursue disarmament.
% FOUNDING_PROBLEM_CORROBORATION: The IAEA's safeguards reports independently corroborate continuing horizontal proliferation pressure, which the P5 also attest (citing Iran and North Korea). The disarmament half is attested as unfulfilled or dead by the prohibition-coalition states and the non-aligned movement, and non-parties (India, Pakistan, Israel) attest that the founding bargain amounted to a status freeze. No source outside the beneficiary set attests that the enforcement asymmetry is justified by the founding problem.
narrative_ontology:disappearance_verdict(npt_treaty_1970__oligopoly_enforcement_reading, world_rearranges).
narrative_ontology:founding_problem_status(npt_treaty_1970__oligopoly_enforcement_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(npt_treaty_1970__oligopoly_enforcement_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(npt_treaty_1970__oligopoly_enforcement_reading, 'none', 1).
narrative_ontology:epsilon_provenance(npt_treaty_1970__oligopoly_enforcement_reading, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(npt_treaty_1970__oligopoly_enforcement_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(npt_treaty_1970__oligopoly_enforcement_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(npt_treaty_1970__oligopoly_enforcement_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The claimed type is tangled_rope because both functions are structurally present: the safeguards and assurance system solves a real collective-action problem (no state can verify others' restraint without a shared inspection standard, and civilian nuclear commerce needs that assurance), while the same machinery freezes a status hierarchy at the 1967 line and places the verification burden only on states that gave up the option. Extractiveness 0.58 at the end of the interval: the burdens are real but bounded (declarations, inspections, export denials, foreclosed deterrent) and the security benefits are real too. Suppression 0.55: exit is legal but costly - Article X withdrawal on three months' notice exists, yet the North Korean case shows the price, and supplier-cartel restrictions operate outside the treaty text. Theater 0.45: the Article VI side is largely ritual (five-year review conferences, action plans, final documents that fail) while the horizontal side is functional. Accessibility collapse 0.5: the weapons option is legally foreclosed for parties but demonstrably available outside the treaty. Resistance 0.52: the prohibition treaty and the non-aligned caucus are organized opposition that has not changed the enforcement structure. The measurement series run on one shared seven-point grid spanning 1970-2026 so no metric is sampled on a different time base.
 *
 * PERSPECTIVAL GAP:
 *   From the possessor seat the regime is coordination: it makes proliferation visible and gives everyone a stake in restraint. From the non-nuclear party seat the same regime is a one-way inspection relationship whose burdens are individualized while the possessors' arsenals sit outside the verification system. From the threshold seat it is exclusion: they hold the weapon but not the status, and the rules denying them legitimacy were written by the states they are denied parity with. The engine computes these seat differences from power, exit, and role; the claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   p5_nuclear_weapon_states collects the status and security benefits while bearing none of the comprehensive safeguards burden and holds arbitrage-grade freedom (legal possession plus a formally available exit), placing it nearest the beneficiary end. nnws_under_comprehensive_safeguards and threshold_nuclear_states carry the costs - inspection, forswearance or illegitimacy, sanctions - with constrained exit, placing them nearest the target end; threshold states are more mobile than parties since they are outside the treaty and already armed, but are subject to supplier denial and non-recognition. The IAEA secretariat is an agenda-setter, neither beneficiary nor victim, so its directionality falls to the structural fallback. disarmament_coalition_states is excluded rather than targeted: it objects without being able to change the enforcement structure. No overrides are declared because the beneficiary/victim declarations plus exit options already distinguish these seats.
 *
 * MANDATROPHY ANALYSIS:
 *   The horizontal function is not atrophied: safeguards inspections, supplier controls, and Security Council referrals still operate and still shape state behavior. The disarmament mandate is a different matter - Article VI's function has become largely ceremonial while the arrangement persists on the strength of the horizontal function. The founding-problem interview answers accordingly: the horizontal founding problem is live (the world rearranges if the regime vanished), while the disarmament half is contested between the possessors, who treat it as a contextual commitment, and the prohibition-coalition states, who treat it as breached. The classification prevents both errors: reading the whole regime as pure extraction would ignore the real assurance function, and reading it as pure coordination would ignore the frozen status hierarchy and the one-sided inspection burden.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where does bindingness live in the NPT kernel: in Articles I-II (horizontal restraint), in Article VI (reciprocal disarmament), or in Article X (sovereign withdrawal)?',
    'Compare the three readings'' predictions against state practice: enforcement action taken against non-nuclear parties versus possessors, treaty-body jurisprudence, and the effect of withdrawal threats.',
    'If the reciprocal-disarmament reading is the better reconstruction, the same arrangement''s extractiveness rises sharply (Article VI non-performance becomes breach) and the possessor seats shift from beneficiary toward target; if the withdrawal reading governs, obligations are contingent and the suppression value falls.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'This story is one reading of kernel npt_treaty_1970; sibling readings locate bindingness elsewhere.').

omega_variable(
    horizontal_vertical_separability,
    'Is horizontal nonproliferation enforcement structurally separable from vertical disarmament progress, as this reading assumes?',
    'Historical test: whether possessor arsenal reductions changed proliferation incentives, and whether proliferation surges (India and Pakistan 1998, North Korea) followed vertical modernization or were independent of it.',
    'If inseparable, Article VI is not an aspirational add-on but a load-bearing part of the coordination function, and the measured extractiveness of the arrangement is substantially understated.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(horizontal_vertical_separability, empirical, 'Whether the treaty''s horizontal and vertical halves are structurally separable.').

omega_variable(
    threshold_state_victim_or_free_rider,
    'Are threshold states victims of the status hierarchy or free riders who gained security without treaty membership?',
    'Comparative security analysis of deterrent effects against the costs imposed by export controls, sanctions, and non-recognition.',
    'If they are net beneficiaries, the victim set narrows to non-nuclear parties and the moderate-power seat shifts toward the beneficiary end; if victims, the arrangement''s extractiveness rises.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(threshold_state_victim_or_free_rider, preference, 'Whether threshold states are harmed or advantaged by the NPT status hierarchy.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(npt_treaty_1970__oligopoly_enforcement_reading, 0, 56).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(npt__tr_t0, npt_treaty_1970__oligopoly_enforcement_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement(npt__tr_t10, npt_treaty_1970__oligopoly_enforcement_reading, theater_ratio, 10, 0.22).
narrative_ontology:measurement(npt__tr_t20, npt_treaty_1970__oligopoly_enforcement_reading, theater_ratio, 20, 0.28).
narrative_ontology:measurement(npt__tr_t30, npt_treaty_1970__oligopoly_enforcement_reading, theater_ratio, 30, 0.32).
narrative_ontology:measurement(npt__tr_t40, npt_treaty_1970__oligopoly_enforcement_reading, theater_ratio, 40, 0.36).
narrative_ontology:measurement(npt__tr_t50, npt_treaty_1970__oligopoly_enforcement_reading, theater_ratio, 50, 0.41).
narrative_ontology:measurement(npt__tr_t56, npt_treaty_1970__oligopoly_enforcement_reading, theater_ratio, 56, 0.45).

% Extraction over time
narrative_ontology:measurement(npt__be_t0, npt_treaty_1970__oligopoly_enforcement_reading, base_extractiveness, 0, 0.4).
narrative_ontology:measurement(npt__be_t10, npt_treaty_1970__oligopoly_enforcement_reading, base_extractiveness, 10, 0.44).
narrative_ontology:measurement(npt__be_t20, npt_treaty_1970__oligopoly_enforcement_reading, base_extractiveness, 20, 0.48).
narrative_ontology:measurement(npt__be_t30, npt_treaty_1970__oligopoly_enforcement_reading, base_extractiveness, 30, 0.5).
narrative_ontology:measurement(npt__be_t40, npt_treaty_1970__oligopoly_enforcement_reading, base_extractiveness, 40, 0.52).
narrative_ontology:measurement(npt__be_t50, npt_treaty_1970__oligopoly_enforcement_reading, base_extractiveness, 50, 0.55).
narrative_ontology:measurement(npt__be_t56, npt_treaty_1970__oligopoly_enforcement_reading, base_extractiveness, 56, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(npt__su_t0, npt_treaty_1970__oligopoly_enforcement_reading, suppression_requirement, 0, 0.28).
narrative_ontology:measurement(npt__su_t10, npt_treaty_1970__oligopoly_enforcement_reading, suppression_requirement, 10, 0.34).
narrative_ontology:measurement(npt__su_t20, npt_treaty_1970__oligopoly_enforcement_reading, suppression_requirement, 20, 0.44).
narrative_ontology:measurement(npt__su_t30, npt_treaty_1970__oligopoly_enforcement_reading, suppression_requirement, 30, 0.49).
narrative_ontology:measurement(npt__su_t40, npt_treaty_1970__oligopoly_enforcement_reading, suppression_requirement, 40, 0.52).
narrative_ontology:measurement(npt__su_t50, npt_treaty_1970__oligopoly_enforcement_reading, suppression_requirement, 50, 0.54).
narrative_ontology:measurement(npt__su_t56, npt_treaty_1970__oligopoly_enforcement_reading, suppression_requirement, 56, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(npt_treaty_1970__oligopoly_enforcement_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(npt_treaty_1970__oligopoly_enforcement_reading, npt_treaty_1970__reciprocal_disarmament_reading).
narrative_ontology:affects_constraint(npt_treaty_1970__oligopoly_enforcement_reading, npt_treaty_1970__withdrawal_sovereignty_reading).

% DUAL FORMULATION NOTE:
% Constraint family npt_treaty_1970: three readings of one text emit three constraints - oligopoly_enforcement_reading (this story), reciprocal_disarmament_reading, and withdrawal_sovereignty_reading. They share the kernel but not the extractiveness: the reciprocal-disarmament reading treats Article VI non-performance as breach and therefore measures higher extraction from the same standing arrangement, while the withdrawal reading treats obligations as contingent on the security environment and measures lower suppression. Each is authored as its own epsilon-invariant constraint; none averages over the others.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
