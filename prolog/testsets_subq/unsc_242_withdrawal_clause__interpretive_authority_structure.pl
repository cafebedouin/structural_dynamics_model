% ============================================================================
% CONSTRAINT STORY: unsc_242_withdrawal_clause__interpretive_authority_structure
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_unsc_242_withdrawal_clause__interpretive_authority_structure, []).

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
 *   constraint_id: unsc_242_withdrawal_clause__interpretive_authority_structure
 *   human_readable: UNSC 242 Withdrawal Clause: Contested Interpretive Authority
 *   domain: international_law/diplomatic_history/treaty_interpretation
 *
 * SUMMARY:
 *   Security Council Resolution 242 (1967) calls for 'withdrawal of Israeli
 *   armed forces from territories occupied in the recent conflict' without
 *   saying whether all or some territories are meant, and pairs withdrawal
 *   with 'secure and recognized boundaries'. This story is one reading of
 *   that kernel: the reading that asks who is authorized to settle the text's
 *   meaning. Three claimants press incompatible authorities - the ICJ
 *   (judicial interpretation), the drafting states (authorial intent recorded
 *   in the drafting history), and the occupying state (subsequent practice,
 *   its own conduct plus the negotiated agreements). Because no claimant can
 *   bind the others, both substantive readings remain live and the parties
 *   able to block a definitive interpretation keep the status quo. Claimed
 *   type is snare: the authority structure presents itself as a shared legal
 *   framework while its operation transfers interpretive control to parties
 *   with veto or non-cooperation capacity. Metrics are authored independently
 *   of that claim. The interval abstracts 1967-2025 as 0-58.
 *
 * KEY AGENTS:
 *   - occupying_state_administration: primary beneficiary with agenda-setting capacity (powerful/arbitrage) - administers the facts that a practice-based authority would ratify
 *   - drafting_state_custodians: agenda setter and beneficiary (powerful/mobile) - holds the drafting record and the veto
 *   - icj_judicial_bench: agenda setter (institutional/constrained) - claims judicial interpretation without enforcement
 *   - palestinian_population: primary payer and excluded subject (powerless/trapped) - bears the material consequences and has no interpretive seat
 *   - arab_states_seeking_closure: payer (moderate/constrained) - accepted the text as a basis and received partial returns without a definitive interpretation
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(unsc_242_withdrawal_clause__interpretive_authority_structure, 0.72).
domain_priors:suppression_score(unsc_242_withdrawal_clause__interpretive_authority_structure, 0.8).
domain_priors:theater_ratio(unsc_242_withdrawal_clause__interpretive_authority_structure, 0.55).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(unsc_242_withdrawal_clause__interpretive_authority_structure, extractiveness, 0.72).
narrative_ontology:constraint_metric(unsc_242_withdrawal_clause__interpretive_authority_structure, suppression_requirement, 0.8).
narrative_ontology:constraint_metric(unsc_242_withdrawal_clause__interpretive_authority_structure, theater_ratio, 0.55).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(unsc_242_withdrawal_clause__interpretive_authority_structure, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(unsc_242_withdrawal_clause__interpretive_authority_structure, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(unsc_242_withdrawal_clause__interpretive_authority_structure, snare).
narrative_ontology:human_readable(unsc_242_withdrawal_clause__interpretive_authority_structure, "UNSC 242 Withdrawal Clause: Contested Interpretive Authority").
narrative_ontology:topic_domain(unsc_242_withdrawal_clause__interpretive_authority_structure, "international_law/diplomatic_history/treaty_interpretation").

domain_priors:requires_active_enforcement(unsc_242_withdrawal_clause__interpretive_authority_structure).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(unsc_242_withdrawal_clause__interpretive_authority_structure, '6a7278fe-9e87-4a35-9456-89653e555d19').
narrative_ontology:cs_kernel_codification('6a7278fe-9e87-4a35-9456-89653e555d19', fixed_text).
narrative_ontology:cs_authority_grounding('6a7278fe-9e87-4a35-9456-89653e555d19', distributed).
narrative_ontology:cs_reading_relation('6a7278fe-9e87-4a35-9456-89653e555d19', unsc_242_withdrawal_clause__maximal_withdrawal_reading, coexists_with).
narrative_ontology:cs_reading_relation('6a7278fe-9e87-4a35-9456-89653e555d19', unsc_242_withdrawal_clause__partial_withdrawal_reading, coexists_with).
narrative_ontology:cs_axiom('6a7278fe-9e87-4a35-9456-89653e555d19', foundational, interpretive_authority_requires_justification).
narrative_ontology:cs_axiom_status(interpretive_authority_requires_justification, holdable).
narrative_ontology:cs_axiom_grounding('6a7278fe-9e87-4a35-9456-89653e555d19', interpretive_authority_requires_justification, conventional).
narrative_ontology:cs_axiom('6a7278fe-9e87-4a35-9456-89653e555d19', secondary, substantive_resolution_presupposes_settled_interpretive_forum).
narrative_ontology:cs_axiom_status(substantive_resolution_presupposes_settled_interpretive_forum, holdable).
narrative_ontology:cs_axiom_grounding('6a7278fe-9e87-4a35-9456-89653e555d19', substantive_resolution_presupposes_settled_interpretive_forum, instrumental).
narrative_ontology:cs_reference_frame('6a7278fe-9e87-4a35-9456-89653e555d19', charter_collective_interpretation_framework).
narrative_ontology:cs_drift_state('6a7278fe-9e87-4a35-9456-89653e555d19', contemporary_fragmented_interpretive_landscape, gap(authority_erosion, substantial, false)).
narrative_ontology:cs_created_at('6a7278fe-9e87-4a35-9456-89653e555d19', '').
narrative_ontology:cs_kernel_id(unsc_242_withdrawal_clause__interpretive_authority_structure, unsc_242_withdrawal_clause).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(unsc_242_withdrawal_clause__interpretive_authority_structure, occupying_state_administration).
narrative_ontology:constraint_beneficiary(unsc_242_withdrawal_clause__interpretive_authority_structure, drafting_state_custodians).
narrative_ontology:constraint_victim(unsc_242_withdrawal_clause__interpretive_authority_structure, palestinian_population).
narrative_ontology:constraint_victim(unsc_242_withdrawal_clause__interpretive_authority_structure, arab_states_seeking_closure).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the occupied territories and argues that the authoritative interpretive source is subsequent practice: its own conduct, the Council resolutions adopted after 1967, and the bilateral agreements that cite 242 without specifying withdrawal lines. Its capacity to refuse cooperation means any interpretation it rejects is difficult to apply against it, and it can move among the Council, bilateral negotiation, and its own administrative practice, treating whichever forum is least adverse as the relevant one.
narrative_ontology:constraint_stakeholder(unsc_242_withdrawal_clause__interpretive_authority_structure, occupying_state_administration, beneficiary,
    powerful, generational, arbitrage, regional).
narrative_ontology:stakeholder_secondary_role(unsc_242_withdrawal_clause__interpretive_authority_structure, occupying_state_administration, agenda_setter).

% The states that drafted and adopted 242 (United Kingdom, United States, France, Soviet Union) and their successors hold the drafting record and the claim that authorial intent governs. The record, which dropped the definite article before 'territories' in English while the French text retained it, is their interpretive asset. As permanent members they can also block any Council action that would impose a contrary interpretation, so their reading rests on both archival custody and the veto.
narrative_ontology:constraint_stakeholder(unsc_242_withdrawal_clause__interpretive_authority_structure, drafting_state_custodians, agenda_setter,
    powerful, generational, mobile, global).
narrative_ontology:stakeholder_secondary_role(unsc_242_withdrawal_clause__interpretive_authority_structure, drafting_state_custodians, beneficiary).

% Claims judicial interpretation: advisory opinions at the request of authorized organs, and contentious jurisdiction only where parties consent. Its readings of the Charter and of 242 in the Namibia (1971), Wall (2004), and 2024 occupation opinions are reasoned and public, but it commands no enforcement and cannot compel either the occupying state or the Council; its authority is accepted or rejected seat by seat.
narrative_ontology:constraint_stakeholder(unsc_242_withdrawal_clause__interpretive_authority_structure, icj_judicial_bench, agenda_setter,
    institutional, generational, constrained, global).

% The principal human subject of both the territories clause and the refugee clause, with no seat in the drafting of 242, no membership in the Council, and no party status in the bilateral negotiations that invoke it. Bears the material consequences of the unresolved reading (military administration, settlement, displacement) while seeking a definitive interpretation through the General Assembly and the Court. The same authority structure that governs interpretation also bounds its movement and legal options.
narrative_ontology:constraint_stakeholder(unsc_242_withdrawal_clause__interpretive_authority_structure, palestinian_population, payer,
    powerless, generational, trapped, regional).
narrative_ontology:stakeholder_secondary_role(unsc_242_withdrawal_clause__interpretive_authority_structure, palestinian_population, excluded).

% Egypt, Jordan, Syria, Lebanon and the wider Arab group accepted 242 as a basis for negotiation and treaty, reading it as requiring withdrawal from the territories occupied in 1967. They obtained partial returns (Sinai; peace with Jordan) while the territories clause stayed unresolved. They keep pressing for a binding interpretation, but their leverage is limited by the Council's veto structure and by bilateral dependencies.
narrative_ontology:constraint_stakeholder(unsc_242_withdrawal_clause__interpretive_authority_structure, arab_states_seeking_closure, payer,
    moderate, generational, constrained, regional).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(unsc_242_withdrawal_clause__interpretive_authority_structure, occupying_state_administration).
narrative_ontology:fixing_cost_class(unsc_242_withdrawal_clause__interpretive_authority_structure, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a single shared text and a plurality of recognized interpretive sources (judicial opinion, drafting record, state practice) that let parties with incompatible readings remain inside one diplomatic process and sign agreements citing the resolution without agreeing on what it requires.
% TRANSFER_FUNCTION: Moves interpretive authority, and with it the practical power to dispose of occupied territory, from the parties subject to the clause toward the parties able to claim an authoritative source or to block a binding decision: the occupying state's practice, the drafting states' record and veto, and the Court's unenforceable advisory voice.
% ABSENT_VOICES: The Palestinian population, the principal subject of the territories and refugee clauses, is absent from the drafting, holds no Council seat, and has no party status in the bilateral negotiations that invoke 242; it would argue for a definitive reading and has repeatedly sought one through the General Assembly. Refugee communities asserting claims under the second operative clause have no interpretive forum at all.
% DISAPPEARANCE_RATIONALE: If the authority contest vanished overnight, either one claimant would bind the others and the maximal or partial reading would be settled one way, or the parties would have to negotiate an explicit territorial settlement. The treaties citing 242, the Council's resolutions, the ICJ's advisory practice, the occupation's legal justification, and the diplomatic position of the excluded population would all reorganize around that change.
% FOUNDING_PROBLEM: After the June 1967 war, a divided Security Council and the parties needed a formula both the Arab states and Israel could accept: withdrawal, secure and recognized boundaries, sovereignty, and a refugee settlement in one text.
% FOUNDING_PROBLEM_CORROBORATION: The drafting record (UK mission archives, Lord Caradon's public statements, the competing Soviet and US drafts) attests the formula's purpose from inside the drafting states; Egypt and Jordan attest it by citing 242 in their treaties; the ICJ and the General Assembly attest it in advisory practice; diplomatic historians reconstruct it from outside the benefiting parties. No source outside the claimants attests that the interpretive-authority contest was intended by the drafters; that is this reading's inference, and the parties dispute it.
narrative_ontology:disappearance_verdict(unsc_242_withdrawal_clause__interpretive_authority_structure, world_rearranges).
narrative_ontology:founding_problem_status(unsc_242_withdrawal_clause__interpretive_authority_structure, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(unsc_242_withdrawal_clause__interpretive_authority_structure, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(unsc_242_withdrawal_clause__interpretive_authority_structure, 'none', 1).
narrative_ontology:epsilon_provenance(unsc_242_withdrawal_clause__interpretive_authority_structure, 0.72, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(unsc_242_withdrawal_clause__interpretive_authority_structure_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(unsc_242_withdrawal_clause__interpretive_authority_structure, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(unsc_242_withdrawal_clause__interpretive_authority_structure_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is high (0.72 at the end of the interval) because the authority ambiguity is institutionalized and each claimant's preferred authority conveniently matches its substantive interest, so no claimant has reason to accept another's forum. Suppression is higher (0.80) because the excluded population lives under military administration and the veto blocks binding action. Theater is 0.55: Council debates, advisory proceedings, and drafting-record scholarship recur without producing resolution, while the functional outputs (Sinai withdrawal, the Egypt and Jordan treaties) came from bilateral processes. Accessibility collapse is 0.55 - alternatives such as a special agreement, arbitration, or a Chapter VI settlement are obstructed but not closed. Resistance is 0.55, sustained by General Assembly referrals, litigation, and diplomatic campaigns. All three series share one time grid (0, 15, 29, 43, 58) and their final values coincide with the base properties.
 *
 * PERSPECTIVAL GAP:
 *   From the occupying state's seat the structure looks like a legitimate plurality of sources in which its practice is simply one recognized input; from the Palestinian seat the same structure is a machine for non-decision that converts exclusion into legal propriety; from the Court's seat the defect is the absence of compulsory jurisdiction; from the drafting states' seat the text is doing what it was written to do - remain open enough to be accepted. The engine computes these divergences from the structural data; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Occupying state administration and drafting state custodians are declared beneficiaries: the first retains control over territory without accepting an interpretation, the second retains custodial authority and veto power; both sit toward the beneficiary end (low d). The Palestinian population and the closure-seeking Arab states are declared victims and are the seats bearing the costs of non-resolution; they sit toward the target end (high d), the Palestinian population nearer the pole because its exit is trapped rather than constrained. The ICJ is neither beneficiary nor victim: it gains citation authority from being one source among several while its opinions remain unenforced, so it sits near symmetric. No directionality overrides are declared; the declared beneficiary/victim structure plus exit options carries the derivation.
 *
 * MANDATROPHY ANALYSIS:
 *   242's coordination mandate - a formula both sides could accept - was genuine, and whether it has outlived its function is disputed. The R5 status is recorded as contested, not dead: the parties still invoke 242 as a live basis, so asserting its death would overstate the case, while asserting it is fully live would ignore that the text now mostly licenses non-decision. Note the classification guard: read only for its peace-making function the arrangement resembles a rope; read for who captures the benefits of non-resolution, the asymmetric structure appears. Declaring beneficiaries and victims, rather than relying on the text's stated purpose, is what keeps the two from being conflated.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This story is the interpretive_authority_structure reading of kernel unsc_242_withdrawal_clause. Where is the disagreement located relative to maximal_withdrawal_reading and partial_withdrawal_reading?',
    'Compare the three readings'' constraint stories: if the siblings differ over the scope of withdrawal while this reading differs over which source decides, the disagreement is second-order (authority) layered above a first-order (scope) dispute.',
    'If the authority contest is independent of the scope contest, a party can hold this reading together with either sibling; if it is downstream, settling authority would settle scope and this story would be the family''s upstream constraint.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Location of this reading''s disagreement inside the kernel.').

omega_variable(
    sibling_structural_delta,
    'What changes structurally if a party adopts maximal_withdrawal_reading or partial_withdrawal_reading instead of this reading?',
    'Re-read the same kernel under each sibling: the maximal reading collapses the interpretive contest into one controlling source (Charter territorial-integrity default plus the French definite article); the partial reading collapses it into another (drafter intent plus secure-boundaries practice). Each sibling assigns a single authoritative interpreter; this reading denies that any is authoritative.',
    'Under either sibling the beneficiary set narrows toward the party whose preferred authority controls and the victim set narrows toward the parties subject to that interpretation; under this reading both sets persist at once, which is why extractiveness is authored higher here.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(sibling_structural_delta, conceptual, 'Structural delta between this reading and its siblings.').

omega_variable(
    single_forum_would_settle_substance,
    'Would a single authoritative forum actually settle the substantive dispute, or would the losing party''s non-cooperation capacity preserve the ambiguity regardless?',
    'Compare comparable territorial disputes that received third-party decisions with party consent (the Taba arbitration, ICJ boundary judgments complied with by consenting states) against this case, where the occupying state does not accept compulsory jurisdiction.',
    'If non-cooperation capacity dominates, the authority contest is not the binding obstacle and the characterization should shift weight from the interpretive structure to the enforcement structure; if authority is decisive, resolving the forum would materially change the substantive outcome.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(single_forum_would_settle_substance, empirical, 'Whether interpretive authority or non-cooperation is the binding constraint.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(unsc_242_withdrawal_clause__interpretive_authority_structure, 0, 58).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(unsc_tr_t0, unsc_242_withdrawal_clause__interpretive_authority_structure, theater_ratio, 0, 0.3).
narrative_ontology:measurement(unsc_tr_t15, unsc_242_withdrawal_clause__interpretive_authority_structure, theater_ratio, 15, 0.38).
narrative_ontology:measurement(unsc_tr_t29, unsc_242_withdrawal_clause__interpretive_authority_structure, theater_ratio, 29, 0.45).
narrative_ontology:measurement(unsc_tr_t43, unsc_242_withdrawal_clause__interpretive_authority_structure, theater_ratio, 43, 0.5).
narrative_ontology:measurement(unsc_tr_t58, unsc_242_withdrawal_clause__interpretive_authority_structure, theater_ratio, 58, 0.55).

% Extraction over time
narrative_ontology:measurement(unsc_be_t0, unsc_242_withdrawal_clause__interpretive_authority_structure, base_extractiveness, 0, 0.55).
narrative_ontology:measurement(unsc_be_t15, unsc_242_withdrawal_clause__interpretive_authority_structure, base_extractiveness, 15, 0.6).
narrative_ontology:measurement(unsc_be_t29, unsc_242_withdrawal_clause__interpretive_authority_structure, base_extractiveness, 29, 0.66).
narrative_ontology:measurement(unsc_be_t43, unsc_242_withdrawal_clause__interpretive_authority_structure, base_extractiveness, 43, 0.7).
narrative_ontology:measurement(unsc_be_t58, unsc_242_withdrawal_clause__interpretive_authority_structure, base_extractiveness, 58, 0.72).

% Suppression requirement over time
narrative_ontology:measurement(unsc_su_t0, unsc_242_withdrawal_clause__interpretive_authority_structure, suppression_requirement, 0, 0.62).
narrative_ontology:measurement(unsc_su_t15, unsc_242_withdrawal_clause__interpretive_authority_structure, suppression_requirement, 15, 0.68).
narrative_ontology:measurement(unsc_su_t29, unsc_242_withdrawal_clause__interpretive_authority_structure, suppression_requirement, 29, 0.72).
narrative_ontology:measurement(unsc_su_t43, unsc_242_withdrawal_clause__interpretive_authority_structure, suppression_requirement, 43, 0.77).
narrative_ontology:measurement(unsc_su_t58, unsc_242_withdrawal_clause__interpretive_authority_structure, suppression_requirement, 58, 0.8).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(unsc_242_withdrawal_clause__interpretive_authority_structure, enforcement_mechanism).
narrative_ontology:affects_constraint(unsc_242_withdrawal_clause__interpretive_authority_structure, unsc_242_withdrawal_clause__maximal_withdrawal_reading).
narrative_ontology:affects_constraint(unsc_242_withdrawal_clause__interpretive_authority_structure, unsc_242_withdrawal_clause__partial_withdrawal_reading).

% DUAL FORMULATION NOTE:
% Constraint family decomposition of kernel unsc_242_withdrawal_clause. The two substantive readings are first-order claims about the scope of withdrawal; this reading is the second-order claim about who may decide scope. It is linked to both because whichever authority is accepted determines which substantive reading can claim binding force, and because the persistence of the authority contest is what keeps both substantive readings live.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
