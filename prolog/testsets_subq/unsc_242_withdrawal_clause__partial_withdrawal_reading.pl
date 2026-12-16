% ============================================================================
% CONSTRAINT STORY: unsc_242_withdrawal_clause__partial_withdrawal_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-10
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_unsc_242_withdrawal_clause__partial_withdrawal_reading, []).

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
 *   constraint_id: unsc_242_withdrawal_clause__partial_withdrawal_reading
 *   human_readable: UNSC 242 Withdrawal Clause (Partial Withdrawal Reading)
 *   domain: international_law/diplomatic_history/treaty_interpretation
 *
 * SUMMARY:
 *   Resolution 242's operative withdrawal sentence reads 'Withdrawal of
 *   Israeli armed forces from territories occupied in the recent conflict':
 *   the English text omits both 'all' and 'the'. This constraint is the
 *   reading that treats the omission as deliberate scope-indeterminacy, so
 *   withdrawal extent is discretionary and worked out in negotiation against
 *   the same resolution's demand for 'secure and recognized boundaries'. The
 *   reading is what has actually governed diplomacy: it converts textual
 *   indefiniteness into leverage for the parties that administer the phases
 *   and for the occupying power that retains strategic territory pending
 *   agreement. The arrangement has a genuine coordination function (it
 *   terminated the war posture and produced the Egypt and Jordan treaties)
 *   and an asymmetric transfer through the same text (retained territory,
 *   controlled phasing, no enforcement line). The authored metrics describe
 *   substantial extraction; the claimed type records that the coordination
 *   component is real, not cover.
 *
 * KEY AGENTS:
 *   - israeli_government: Primary beneficiary and administrator (powerful/arbitrage) - retains territory under the discretion model and controls facts on the ground
 *   - mediating_powers: Secondary beneficiary (institutional/mobile) - sponsors the text and controls the phasing and veto channel
 *   - arab_claimant_states: Primary target (moderate/constrained) - hold a claim without a fixed enforcement line
 *   - palestinian_population: Target and excluded (powerless/trapped) - named only as a refugee problem, bears the arrangement with no seat
 *   - international_law_scholars: Analytical observer (analytical/analytical) - produce the interpretive materials all other seats cite
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(unsc_242_withdrawal_clause__partial_withdrawal_reading, 0.55).
domain_priors:suppression_score(unsc_242_withdrawal_clause__partial_withdrawal_reading, 0.62).
domain_priors:theater_ratio(unsc_242_withdrawal_clause__partial_withdrawal_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(unsc_242_withdrawal_clause__partial_withdrawal_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(unsc_242_withdrawal_clause__partial_withdrawal_reading, suppression_requirement, 0.62).
narrative_ontology:constraint_metric(unsc_242_withdrawal_clause__partial_withdrawal_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(unsc_242_withdrawal_clause__partial_withdrawal_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(unsc_242_withdrawal_clause__partial_withdrawal_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(unsc_242_withdrawal_clause__partial_withdrawal_reading, tangled_rope).
narrative_ontology:human_readable(unsc_242_withdrawal_clause__partial_withdrawal_reading, "UNSC 242 Withdrawal Clause (Partial Withdrawal Reading)").
narrative_ontology:topic_domain(unsc_242_withdrawal_clause__partial_withdrawal_reading, "international_law/diplomatic_history/treaty_interpretation").

domain_priors:requires_active_enforcement(unsc_242_withdrawal_clause__partial_withdrawal_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(unsc_242_withdrawal_clause__partial_withdrawal_reading, '60467f7c-bdcc-44a1-be3d-85b99d1e9b36').
narrative_ontology:cs_kernel_codification('60467f7c-bdcc-44a1-be3d-85b99d1e9b36', fixed_text).
narrative_ontology:cs_authority_grounding('60467f7c-bdcc-44a1-be3d-85b99d1e9b36', lineage).
narrative_ontology:cs_interpretation_layer_present('60467f7c-bdcc-44a1-be3d-85b99d1e9b36').
narrative_ontology:cs_reading_relation('60467f7c-bdcc-44a1-be3d-85b99d1e9b36', unsc_242_withdrawal_clause__maximal_withdrawal_reading, coexists_with).
narrative_ontology:cs_reading_relation('60467f7c-bdcc-44a1-be3d-85b99d1e9b36', unsc_242_withdrawal_clause__interpretive_authority_structure, influences).
narrative_ontology:cs_axiom('60467f7c-bdcc-44a1-be3d-85b99d1e9b36', foundational, indefinite_article_encodes_deliberate_scope_discretion).
narrative_ontology:cs_axiom_status(indefinite_article_encodes_deliberate_scope_discretion, holdable).
narrative_ontology:cs_axiom_grounding('60467f7c-bdcc-44a1-be3d-85b99d1e9b36', indefinite_article_encodes_deliberate_scope_discretion, empirically_contingent).
narrative_ontology:cs_axiom('60467f7c-bdcc-44a1-be3d-85b99d1e9b36', foundational, secure_boundaries_may_justify_strategic_retention).
narrative_ontology:cs_axiom_status(secure_boundaries_may_justify_strategic_retention, holdable).
narrative_ontology:cs_axiom_grounding('60467f7c-bdcc-44a1-be3d-85b99d1e9b36', secure_boundaries_may_justify_strategic_retention, instrumental).
narrative_ontology:cs_reference_frame('60467f7c-bdcc-44a1-be3d-85b99d1e9b36', drafting_record_discretionary_scope).
narrative_ontology:cs_drift_state('60467f7c-bdcc-44a1-be3d-85b99d1e9b36', post_icj_advisory_opinion_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('60467f7c-bdcc-44a1-be3d-85b99d1e9b36', '').
narrative_ontology:cs_kernel_id(unsc_242_withdrawal_clause__partial_withdrawal_reading, unsc_242_withdrawal_clause).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(unsc_242_withdrawal_clause__partial_withdrawal_reading, israeli_government).
narrative_ontology:constraint_beneficiary(unsc_242_withdrawal_clause__partial_withdrawal_reading, mediating_powers).
narrative_ontology:constraint_victim(unsc_242_withdrawal_clause__partial_withdrawal_reading, arab_claimant_states).
narrative_ontology:constraint_victim(unsc_242_withdrawal_clause__partial_withdrawal_reading, palestinian_population).
narrative_ontology:constraint_vindicates(unsc_242_withdrawal_clause__partial_withdrawal_reading, land_for_peace_formula).
narrative_ontology:constraint_vindicates(unsc_242_withdrawal_clause__partial_withdrawal_reading, secure_and_recognized_boundaries_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the occupied territories and the settlement enterprise, and is the party whose armed forces the withdrawal clause addresses. It can invoke the text's indefinite scope in negotiations, invoke security needs before domestic audiences, and rely on its patron's veto against enforcement. What flows to it is retained strategic depth, settlement land, and the ability to create facts that define the baseline for any later negotiation; what flows from it is the security burden of administration and the diplomatic cost of non-compliance.
narrative_ontology:constraint_stakeholder(unsc_242_withdrawal_clause__partial_withdrawal_reading, israeli_government, agenda_setter,
    powerful, generational, arbitrage, regional).
narrative_ontology:stakeholder_secondary_role(unsc_242_withdrawal_clause__partial_withdrawal_reading, israeli_government, beneficiary).

% The United States, Britain, and the Soviet Union drafted and sponsored the text; the United States has since administered the phasing channel, vetoed enforcement resolutions, and brokered the Madrid, Oslo, and bilateral treaty tracks. They collect diplomatic leverage from being the indispensable interpreters: the ambiguity makes their good offices necessary and their role durable. Exit is mobile in the sense that they can reframe the issue in other forums or withdraw, but their credibility is invested in the framework's continuation.
narrative_ontology:constraint_stakeholder(unsc_242_withdrawal_clause__partial_withdrawal_reading, mediating_powers, beneficiary,
    institutional, biographical, mobile, global).

% Egypt, Jordan, and Syria hold territorial claims under the resolution and accepted the framework at different times and on different terms (Egypt and Jordan eventually treating with Israel; Syria's Golan remains retained). They bear the cost of a claim without a fixed enforcement line: they can demand compliance but cannot compel it, and their own acceptance of the text legitimized the discretion they now contest. Exiting the framework would forfeit the only diplomatic channel they hold.
narrative_ontology:constraint_stakeholder(unsc_242_withdrawal_clause__partial_withdrawal_reading, arab_claimant_states, payer,
    moderate, generational, constrained, regional).

% Named in the resolution only inside 'the refugee problem', with no seat in the withdrawal question. Bears military administration, settlement expansion, displacement, and the absence of any recognized boundary or recognized status. Exit from the governed space is unavailable to most and exit from the constraint's terms is unavailable to all without a state that the framework does not provide.
narrative_ontology:constraint_stakeholder(unsc_242_withdrawal_clause__partial_withdrawal_reading, palestinian_population, payer,
    powerless, generational, trapped, local).
narrative_ontology:stakeholder_secondary_role(unsc_242_withdrawal_clause__partial_withdrawal_reading, palestinian_population, excluded).

% Analyze the drafting record, the English/French textual divergence, and the parties' practice, and produce the interpretive materials that both the beneficiaries and the claimants cite. They neither collect from nor bear the arrangement's costs, but their readings move legitimacy conditions and can change which seat's interpretation is treated as authoritative.
narrative_ontology:constraint_stakeholder(unsc_242_withdrawal_clause__partial_withdrawal_reading, international_law_scholars, observer,
    analytical, biographical, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(unsc_242_withdrawal_clause__partial_withdrawal_reading, israeli_government).
narrative_ontology:fixing_cost_class(unsc_242_withdrawal_clause__partial_withdrawal_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a single textual formula that ended the 1967 war posture and gave mutually incompatible claimants something they could all sign: a framework exchanging recognition, secure boundaries, freedom of navigation, and a refugee settlement for territorial arrangements. Its discretion model is what lets parties who agree on nothing else adopt the same text.
% TRANSFER_FUNCTION: Moves territorial control and strategic depth from the claimant states and the Palestinian population toward the occupying power, and moves process leverage toward the mediating powers. It distributes recognition in the other direction: the claimants' acceptance legitimizes the framework, and the occupying power receives a path to negotiated recognition without a fixed territorial price.
% ABSENT_VOICES: The Palestinian population, named only inside 'the refugee problem', has no seat in the withdrawal question and would object that territorial scope is settled among states while its status is treated as humanitarian; 1948 and 1967 refugees bear displacement without representation. Also absent from the enforcement structure: the General Assembly majority and the ICJ, whose positions on the clause's scope are not represented in the phasing channel.
% DISAPPEARANCE_RATIONALE: If the withdrawal clause vanished overnight, the land-for-peace formula, the Madrid-Oslo lineage, the legal references of the Egypt and Jordan treaties, and the Security Council's central role would lose their shared textual anchor. The parties would have to renegotiate a basis for recognition and boundary claims, and the mediators would lose their standing instrument; the military and administrative facts on the ground would continue, but the diplomatic architecture that frames them would reorganize.
% FOUNDING_PROBLEM: After June 1967 four states were in a war posture with no agreed formula for exchanging occupied territory for peace, and no common text acceptable both to the defeated states and to the occupying state.
% FOUNDING_PROBLEM_CORROBORATION: The drafters and sponsoring powers attest that the problem was a war-to-peace transition, and historians working from UN archives and diplomats' memoirs corroborate the deliberate ambiguity. Arab claimant states and Palestinian representatives attest that the founding problem (territorial integrity and self-determination) is unresolved, while the occupying government attests it remains live as a security problem. The ICJ's advisory opinions attest the continued legal salience from outside the benefiting set; the mediators are not disinterested attestants.
narrative_ontology:disappearance_verdict(unsc_242_withdrawal_clause__partial_withdrawal_reading, world_rearranges).
narrative_ontology:founding_problem_status(unsc_242_withdrawal_clause__partial_withdrawal_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(unsc_242_withdrawal_clause__partial_withdrawal_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(unsc_242_withdrawal_clause__partial_withdrawal_reading, 'none', 1).
narrative_ontology:epsilon_provenance(unsc_242_withdrawal_clause__partial_withdrawal_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(unsc_242_withdrawal_clause__partial_withdrawal_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(unsc_242_withdrawal_clause__partial_withdrawal_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(unsc_242_withdrawal_clause__partial_withdrawal_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.55 because the clause is conditional and phased: it transfers nothing directly but realizes its extraction through retained territory and the absence of an enforcement line. Suppression is 0.62 because persistence depends on active enforcement (military administration, veto-protected diplomatic cover, exclusion of claimants from the phasing channel) rather than on participant preference. Theater is 0.45: the process delivers more negotiation performance than settlement, but not mere performance (Sinai was returned; two treaties exist). Accessibility collapse is 0.55 - alternatives (enforced complete withdrawal, unilateral annexation, alternative mediators) remain reachable but expensive. Resistance is 0.60 - claimant states, the Palestinian population, legal interpreters, and General Assembly majorities contest the reading continuously. The measurement series runs on one shared grid (0, 11, 23, 34, 45, 57, approximately 1967, 1978, 1990, 2001, 2012, 2024) so every metric is authored at every point.
 *
 * PERSPECTIVAL GAP:
 *   From the mediating seat and the occupying seat the arrangement is a working peace architecture that produced treaties and survived repeated wars; from the claimant seats the same structure is a claim with no mechanism. The engine should compute these as different seat types from the structural data (beneficiary versus payer, arbitrage or mobile versus constrained or trapped exit), not from the authored claim.
 *
 * DIRECTIONALITY LOGIC:
 *   The occupying government sits nearest the beneficiary pole: it retains territory, controls daily facts, and can shift between the security reading and the settlement reading in different forums (arbitrage exit). Mediating powers are beneficiaries with mobile exit - the ambiguity is their instrument, so they sit near but not at the beneficiary pole. Arab claimant states are targets with constrained exit: they accepted the framework to regain diplomacy, and rejecting it costs them their only channel. The Palestinian population is furthest toward the target end: powerless, trapped, and named only as a refugee problem, so it bears the arrangement without any seat in the phasing. Legal scholars sit at the analytical pole, moving legitimacy but not cost.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate was a war-to-peace settlement, and whether it is dead or live is contested. A pure-snare classification would over-read: 242 ended the 1967 war posture and generated the Egypt and Jordan treaties. A pure-rope classification would under-read: the withdrawal clause has never been enforced against the occupying power, and the discretion model is precisely what makes enforcement structurally unnecessary. Tangled rope is the honest middle - a real coordination function and asymmetric transfer through one text. On the R5 mismatch rule: founding_problem_status is contested, so the zombie/capture flag should not fire from the mismatch alone; if evidence later showed the founding problem dead while the world would still rearrange on disappearance, that would be the capture signature, cross-checked against the theater path.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_instantiation,
    'This constraint is one reading of the kernel unsc_242_withdrawal_clause (reading: partial_withdrawal_reading). Where is the disagreement with its siblings located, and what would a sibling reading change structurally?',
    'Comparative classification across the kernel family: generate maximal_withdrawal_reading and interpretive_authority_structure as separate stories and diff their beneficiary/victim sets, extractiveness, and seat classifications against this one.',
    'Under the maximal reading the occupying power becomes a target rather than the principal beneficiary and extractiveness rises with the coercion needed to hold all territory; under the interpretive-authority reading the transfer relocates to whichever body wins the right to interpret. If the family classifies identically, the kernel is not doing structural work for this constraint.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_instantiation, conceptual, 'Kernel-reading commitment: which sibling reading would change what.').

omega_variable(
    drafting_record_indeterminacy,
    'Does the drafting record show the omission of ''all'' and ''the'' was deliberate scope-indeterminacy, or an accident of negotiation that later interpreters converted into discretion?',
    'Close reading of the UN drafting archives, the English and French texts (equally authentic), the drafters'' recorded statements, and contemporaneous delegations'' understandings.',
    'If deliberate, the discretion model is the text''s authorized content and the transfer is the price of a real coordination design; if accidental, the discretion is manufactured interpretive rent and the constraint moves toward snare. The beneficiary structure is unchanged either way, which is why this omega does not by itself flip the claimed type.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(drafting_record_indeterminacy, empirical, 'Whether the indefinite article encodes intent or accident.').

omega_variable(
    security_retention_vs_annexation,
    'Is retained territory actually held for defensible-boundary security, or is the security principle a cover for settlement and annexation?',
    'Compare the withdrawal record where security was satisfied (Sinai) against territories where retention persisted while settlements expanded; use independent assessments of the marginal contribution of the West Bank and Golan to defensibility.',
    'If retention tracks security need, the arrangement keeps a genuine coordination component and the tangled-rope claim holds. If it tracks annexation, the coordination story is cover, the claimant seats harden toward snare, and the authored suppression is an understatement. It also determines whether the mediators'' leverage is a service or a protection racket.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(security_retention_vs_annexation, empirical, 'Whether the secure-boundaries principle is descriptive or cover.').

omega_variable(
    palestinian_seat_absence,
    'What is the structural magnitude of the Palestinians'' exclusion from the withdrawal clause, given that the resolution names them only inside ''the refugee problem''?',
    'Trace whether later instruments (Oslo, the Quartet roadmap, the ICJ opinions) gave the excluded population a seat in the withdrawal question or only a humanitarian channel.',
    'If the exclusion is structural rather than incidental, the victim set is larger than the claimant states and the beneficiary set narrower than the resolution''s universalist language suggests; the excluded seat then carries a directionality that should not be averaged away.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(palestinian_seat_absence, conceptual, 'How much the unnamed population changes the victim set.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(unsc_242_withdrawal_clause__partial_withdrawal_reading, 0, 57).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(unsc_tr_t0, unsc_242_withdrawal_clause__partial_withdrawal_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(unsc_tr_t11, unsc_242_withdrawal_clause__partial_withdrawal_reading, theater_ratio, 11, 0.28).
narrative_ontology:measurement(unsc_tr_t23, unsc_242_withdrawal_clause__partial_withdrawal_reading, theater_ratio, 23, 0.32).
narrative_ontology:measurement(unsc_tr_t34, unsc_242_withdrawal_clause__partial_withdrawal_reading, theater_ratio, 34, 0.37).
narrative_ontology:measurement(unsc_tr_t45, unsc_242_withdrawal_clause__partial_withdrawal_reading, theater_ratio, 45, 0.41).
narrative_ontology:measurement(unsc_tr_t57, unsc_242_withdrawal_clause__partial_withdrawal_reading, theater_ratio, 57, 0.45).

% Extraction over time
narrative_ontology:measurement(unsc_be_t0, unsc_242_withdrawal_clause__partial_withdrawal_reading, base_extractiveness, 0, 0.4).
narrative_ontology:measurement(unsc_be_t11, unsc_242_withdrawal_clause__partial_withdrawal_reading, base_extractiveness, 11, 0.42).
narrative_ontology:measurement(unsc_be_t23, unsc_242_withdrawal_clause__partial_withdrawal_reading, base_extractiveness, 23, 0.47).
narrative_ontology:measurement(unsc_be_t34, unsc_242_withdrawal_clause__partial_withdrawal_reading, base_extractiveness, 34, 0.51).
narrative_ontology:measurement(unsc_be_t45, unsc_242_withdrawal_clause__partial_withdrawal_reading, base_extractiveness, 45, 0.53).
narrative_ontology:measurement(unsc_be_t57, unsc_242_withdrawal_clause__partial_withdrawal_reading, base_extractiveness, 57, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(unsc_su_t0, unsc_242_withdrawal_clause__partial_withdrawal_reading, suppression_requirement, 0, 0.35).
narrative_ontology:measurement(unsc_su_t11, unsc_242_withdrawal_clause__partial_withdrawal_reading, suppression_requirement, 11, 0.42).
narrative_ontology:measurement(unsc_su_t23, unsc_242_withdrawal_clause__partial_withdrawal_reading, suppression_requirement, 23, 0.5).
narrative_ontology:measurement(unsc_su_t34, unsc_242_withdrawal_clause__partial_withdrawal_reading, suppression_requirement, 34, 0.58).
narrative_ontology:measurement(unsc_su_t45, unsc_242_withdrawal_clause__partial_withdrawal_reading, suppression_requirement, 45, 0.6).
narrative_ontology:measurement(unsc_su_t57, unsc_242_withdrawal_clause__partial_withdrawal_reading, suppression_requirement, 57, 0.62).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(unsc_242_withdrawal_clause__partial_withdrawal_reading, resource_allocation).
narrative_ontology:affects_constraint(unsc_242_withdrawal_clause__partial_withdrawal_reading, unsc_242_withdrawal_clause__maximal_withdrawal_reading).
narrative_ontology:affects_constraint(unsc_242_withdrawal_clause__partial_withdrawal_reading, unsc_242_withdrawal_clause__interpretive_authority_structure).

% DUAL FORMULATION NOTE:
% Constraint family decomposition of the Resolution 242 withdrawal clause. The three stories share the same kernel and the same standing arrangement but differ in extractiveness and beneficiary structure: this reading treats scope as discretionary (moderate extractiveness; beneficiaries are the occupying power and the mediators); the maximal reading treats scope as total; the interpretive-authority reading concerns who resolves the ambiguity, relocating the transfer to the interpreter. They are linked rather than merged because changing the observable from scope to authority changes extractiveness, which under the invariance principle means it is a different constraint.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
