% ============================================================================
% CONSTRAINT STORY: all_men_created_equal__textualist_paradox_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_all_men_created_equal__textualist_paradox_reading, []).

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
    narrative_ontology:suppression_profile/2,
    narrative_ontology:coordination_type/2,
    constraint_indexing:constraint_classification/3,
    constraint_indexing:directionality_override/3,
    narrative_ontology:constraint_stakeholder/7,
    narrative_ontology:stakeholder_secondary_role/3,
    narrative_ontology:stakeholder_non_agent/2,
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
 *   constraint_id: all_men_created_equal__textualist_paradox_reading
 *   human_readable: All Men Created Equal â Textualist Paradox Reading
 *   domain: constitutional_law/political_philosophy/american_studies
 *
 * SUMMARY:
 *   The Declaration's equality sentence is a fixed text whose universal
 *   quantifier sits above a founding practice of bounded inclusion. This
 *   reading takes the text at its word: a party cannot claim the sentence's
 *   authority while denying what the sentence says, so any restricted
 *   application is a performative contradiction. The constraint is the
 *   interpretive reading itself. It coordinates a shared account of the
 *   commitment and, in the same operation, extracts legitimacy from the
 *   framework whose authority depends on the founders' bounded intent. The Îµ
 *   referent is the standing arrangement under contest, assessed by this
 *   reading's own lights: the constitutional order that invokes universal
 *   equality while administering bounded inclusion.
 *
 * KEY AGENTS:
 *   - textualist_paradox_interpreters: agenda setter and beneficiary (organized/mobile) â advance the reading and collect interpretive authority when it lands
 *   - civil_rights_litigants: beneficiary (moderate/constrained) â collect the textual resource without controlling the interpretive agenda
 *   - originalist_jurists: payer (powerful/identity_locked) â bear the delegitimation of the framework they inhabit
 *   - originalist_interpretive_framework: payer, non-agent (analytical) â the doctrine itself loses authority
 *   - excluded_at_founding: excluded (powerless/trapped) â had no voice in the settlement that fixed the sentence's meaning
 *   - constitutional_historians: observer (organized/analytical) â document the gap between what was written and what was practiced
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(all_men_created_equal__textualist_paradox_reading, 0.46).
domain_priors:suppression_score(all_men_created_equal__textualist_paradox_reading, 0.35).
domain_priors:theater_ratio(all_men_created_equal__textualist_paradox_reading, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(all_men_created_equal__textualist_paradox_reading, extractiveness, 0.46).
narrative_ontology:constraint_metric(all_men_created_equal__textualist_paradox_reading, suppression_requirement, 0.35).
narrative_ontology:constraint_metric(all_men_created_equal__textualist_paradox_reading, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(all_men_created_equal__textualist_paradox_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(all_men_created_equal__textualist_paradox_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(all_men_created_equal__textualist_paradox_reading, tangled_rope).
narrative_ontology:human_readable(all_men_created_equal__textualist_paradox_reading, "All Men Created Equal â Textualist Paradox Reading").
narrative_ontology:topic_domain(all_men_created_equal__textualist_paradox_reading, "constitutional_law/political_philosophy/american_studies").

domain_priors:requires_active_enforcement(all_men_created_equal__textualist_paradox_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(all_men_created_equal__textualist_paradox_reading, '01ed9cfe-2475-4d21-9969-5003a66449b8').
narrative_ontology:cs_kernel_codification('01ed9cfe-2475-4d21-9969-5003a66449b8', fixed_text).
narrative_ontology:cs_authority_grounding('01ed9cfe-2475-4d21-9969-5003a66449b8', practice).
narrative_ontology:cs_interpretation_layer_present('01ed9cfe-2475-4d21-9969-5003a66449b8').
narrative_ontology:cs_reading_relation('01ed9cfe-2475-4d21-9969-5003a66449b8', all_men_created_equal__originalist_reading, influences).
narrative_ontology:cs_reading_relation('01ed9cfe-2475-4d21-9969-5003a66449b8', all_men_created_equal__universalist_reading, coexists_with).
narrative_ontology:cs_axiom('01ed9cfe-2475-4d21-9969-5003a66449b8', foundational, universal_quantifier_admits_no_bounded_application).
narrative_ontology:cs_axiom_status(universal_quantifier_admits_no_bounded_application, holdable).
narrative_ontology:cs_axiom_grounding('01ed9cfe-2475-4d21-9969-5003a66449b8', universal_quantifier_admits_no_bounded_application, conventional).
narrative_ontology:cs_axiom('01ed9cfe-2475-4d21-9969-5003a66449b8', secondary, performative_contradiction_forfeits_textual_authority).
narrative_ontology:cs_axiom_status(performative_contradiction_forfeits_textual_authority, holdable).
narrative_ontology:cs_axiom_grounding('01ed9cfe-2475-4d21-9969-5003a66449b8', performative_contradiction_forfeits_textual_authority, conventional).
narrative_ontology:cs_reference_frame('01ed9cfe-2475-4d21-9969-5003a66449b8', universal_text_plain_meaning).
narrative_ontology:cs_drift_state('01ed9cfe-2475-4d21-9969-5003a66449b8', contemporary_bounded_application_order, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('01ed9cfe-2475-4d21-9969-5003a66449b8', '').
narrative_ontology:cs_kernel_id(all_men_created_equal__textualist_paradox_reading, all_men_created_equal).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(all_men_created_equal__textualist_paradox_reading, textualist_paradox_interpreters).
narrative_ontology:constraint_beneficiary(all_men_created_equal__textualist_paradox_reading, civil_rights_litigants).
narrative_ontology:constraint_victim(all_men_created_equal__textualist_paradox_reading, originalist_jurists).
narrative_ontology:constraint_victim(all_men_created_equal__textualist_paradox_reading, originalist_interpretive_framework).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Constitutional scholars, litigators, and judges who press the sentence's universal language against its bounded application. They set the interpretive agenda by framing the founders' restriction as a performative contradiction, and they collect authority when the framing lands. Their exit is relatively open: they can move to other interpretive frameworks without losing professional standing, though the argument's success is their capital.
narrative_ontology:constraint_stakeholder(all_men_created_equal__textualist_paradox_reading, textualist_paradox_interpreters, agenda_setter,
    organized, generational, mobile, national).
narrative_ontology:stakeholder_secondary_role(all_men_created_equal__textualist_paradox_reading, textualist_paradox_interpreters, beneficiary).

% Claimants who invoke the founding sentence in equal-protection arguments. They collect a textual resource from the reading but do not control the interpretive agenda; they must accept the courts' framing and cannot exit the constitutional system whose meaning they contest.
narrative_ontology:constraint_stakeholder(all_men_created_equal__textualist_paradox_reading, civil_rights_litigants, beneficiary,
    moderate, biographical, constrained, national).

% Judges and scholars whose authority rests on the founders' bounded understanding. The reading converts their fidelity claim into a contradiction, so they bear the delegitimizing cost. Their professional identity is fused with the framework, which makes abandoning it nearly unthinkable even as the critique lands.
narrative_ontology:constraint_stakeholder(all_men_created_equal__textualist_paradox_reading, originalist_jurists, payer,
    powerful, generational, identity_locked, national).

% Not an agent: the body of interpretive commitments that locates the equality sentence's meaning in the founders' bounded intent. It bears the structural cost of the reading because the universal language it claims to honor is the language that contradicts it.
narrative_ontology:constraint_stakeholder(all_men_created_equal__textualist_paradox_reading, originalist_interpretive_framework, payer,
    analytical, generational, analytical, national).
narrative_ontology:stakeholder_non_agent(all_men_created_equal__textualist_paradox_reading, originalist_interpretive_framework).

% Enslaved people, women, and the propertyless whose claims fell outside the sentence's application at the founding. They had no voice in the settlement that fixed its meaning; the universal language named them in the abstract while the practice excluded them, and their successors still contest the settlement's authority.
narrative_ontology:constraint_stakeholder(all_men_created_equal__textualist_paradox_reading, excluded_at_founding, excluded,
    powerless, civilizational, trapped, national).

% Scholars who document what the founders wrote, what they practiced, and how later interpreters reconciled the two. They neither collect the reading's authority nor bear its costs; their evidence is cited by every seat in the dispute.
narrative_ontology:constraint_stakeholder(all_men_created_equal__textualist_paradox_reading, constitutional_historians, observer,
    organized, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(all_men_created_equal__textualist_paradox_reading, textualist_paradox_interpreters).
narrative_ontology:fixing_cost_class(all_men_created_equal__textualist_paradox_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Supplies a shared account of what the founding sentence commits its inheritors to, so that constitutional argument can proceed without pretending the universal language and the bounded application are consistent. It coordinates interpretation by naming the instability rather than suppressing it.
% TRANSFER_FUNCTION: Moves interpretive authority from the founders' bounded intent to the sentence's universal language and its later readers: legitimacy is transferred from originalist authority to those who read the text literally, and the prestige of the founding is converted into a liability for those who restrict its application.
% ABSENT_VOICES: The people excluded from the sentence's application at the founding were not parties to the interpretive settlement that fixed its meaning; they would say the universal language was their claim all along. They appear in the record as objects of the application, not as interlocutors, and their successors enter the argument only through seats that claim to speak for the text.
% DISAPPEARANCE_RATIONALE: If the reading vanished overnight, originalist arguments would lose a standing internal critique, litigants would lose a textual resource, and the constitutional culture's account of the founding would shift toward either bounded intent or open aspiration. The rearrangement is argumentative and doctrinal rather than physical, but the burden of justification would move.
% FOUNDING_PROBLEM: The sentence declares a universal equality while its authors and early interpreters practiced bounded inclusion; later claimants needed an account of the commitment that neither repudiated the text nor canonized the practice.
% FOUNDING_PROBLEM_CORROBORATION: Frederick Douglass's 1852 address, Lincoln's Gettysburg reframing, Martin Luther King Jr.'s 'promissory note' language, and the Supreme Court's equal-protection jurisprudence all attest the problem from outside the originalist beneficiary set; the founders' own record (the three-fifths clause, slaveholding drafters, coverture) corroborates the bounded application and is attested by historians outside that set.
narrative_ontology:disappearance_verdict(all_men_created_equal__textualist_paradox_reading, world_rearranges).
narrative_ontology:founding_problem_status(all_men_created_equal__textualist_paradox_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(all_men_created_equal__textualist_paradox_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(all_men_created_equal__textualist_paradox_reading, 'none', 1).
narrative_ontology:epsilon_provenance(all_men_created_equal__textualist_paradox_reading, 0.46, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(all_men_created_equal__textualist_paradox_reading_tests).
:- end_tests(all_men_created_equal__textualist_paradox_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is moderate (0.46) because the reading's operation is the transfer of interpretive legitimacy, not the capture of material rents: authority moves from one interpretive framework to another. Suppression is moderate-low (0.35) because the pressure is discursive: bounded readings are argued against, not legally barred. Theater is moderate (0.30) because the paradox is often recited ritually (the sentence quoted in speeches) while the interpretive work of resolving it is left undone. Accessibility collapse is partial (0.45): originalist and aspirational readings remain available; the paradox does not close them. Resistance is substantial (0.60) because originalists actively defend bounded reading and some textualists resist the paradox by historicizing meaning. Claim and metrics are authored independently: the claim is tangled rope from the structural data (a real coordination function plus asymmetric extraction), and the metrics are what the record shows.
 *
 * PERSPECTIVAL GAP:
 *   From the textualist seat, the reading is fidelity itself: the text means what it says, and restriction requires an argument the text does not supply. From the originalist seat, the same reading is a rhetorical trap that ignores the founders' world and converts their compromises into a refutation of their authority. From the excluded seat, both are late: the sentence's universality was the claim of people the settlement excluded, and the paradox is what their successors had already lived. The engine computes these per-seat divergences from the declared power and exit atoms.
 *
 * DIRECTIONALITY LOGIC:
 *   The textualist interpreters and civil rights litigants are beneficiaries: they collect authority and textual resources, and their exit options are relatively open or at least not identity-bound to the framework, so their derived directionality sits near the beneficiary end. Originalist jurists are targets: they bear the delegitimizing cost, and their identity-locked exit keeps them near the full-target end rather than allowing them to arbitrage away. The originalist framework itself is a non-agent and is excluded from directionality by the agent-hood gate. A powerless override is authored because the excluded-at-founding seat has no beneficiary or victim declaration: the canonical powerless fallback would treat it as a target, but relative to THIS constraint (a reading that validates its claim to the universal language while still speaking over it) the relationship is closer to symmetric with slight net benefit, hence d = 0.4.
 *
 * MANDATROPHY ANALYSIS:
 *   The reading prevents a mislabeling in both directions. If the paradox were treated as pure coordination, the asymmetric cost it imposes on originalist authority would disappear from the account; if it were treated as pure extraction, the genuine interpretive work of reconciling text and practice would be dismissed as cover. The tangled rope classification keeps both: the reading solves a real coordination problem (what the commitment means for argument across a plural polity) while shifting legitimacy from one interpretive community to another. The mandate of bounded application has outlived its stated function, but the institution that carries it persists; the reading names that mandatrophy without resolving it. Fixing the contradiction would require abandoning either the text's plain meaning or the founders' authority; that cost is prohibitive relative to any benefit of fixing, which is why the arrangement persists.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_commitment,
    'This constraint is one reading of the all_men_created_equal kernel; where exactly does the textualist paradox reading locate the kernel''s instability, and what would a sibling reading change?',
    'Compare this reading''s structural data (beneficiaries, victims, Îµ) against sibling readings generated from the same kernel entry; a difference in who bears the cost and in how the Îµ referent is assessed confirms the readings are distinct constraints rather than one constraint viewed differently.',
    'If a sibling reading produces the same beneficiary/victim structure and Îµ, the decomposition is not Îµ-invariant and the family should be merged; if it differs, the family is correctly decomposed.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_commitment, conceptual, 'Commits the story as one reading of a kernel and records where readings differ.').

omega_variable(
    performative_contradiction_resolution,
    'Can the contradiction between the universal language and the restricted application be resolved by interpretation (for example, reading ''all men'' as a bounded term of art), by amendment, or only by acknowledging the text as aspirational?',
    'Track how courts and scholars have handled the sentence: if bounded readings survive textual scrutiny, the contradiction is resolvable within interpretation; if every bounded reading requires abandoning textual fidelity, only amendment or an aspirational account remains.',
    'If resolvable by interpretation, the extractive force on originalism is damped and the constraint is closer to coordination; if not, the paradox is structural and the extraction is real.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(performative_contradiction_resolution, conceptual, 'Whether the performative contradiction is a permanent structural feature or a resolvable interpretive problem.').

omega_variable(
    victim_scope_ambiguity,
    'Does the reading''s extractive force land on the originalist interpretive framework, on the excluded classes whose claims the text named but did not include, or on the kernel''s authority itself?',
    'Measure who changes behavior when the reading is invoked: if originalist authority claims weaken, the framework is the victim; if excluded claimants gain standing, they are beneficiaries; if all parties lose faith in the kernel, the kernel''s authority is the victim.',
    'A different victim set changes the directionality derivation and could move the constraint toward snare or rope.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(victim_scope_ambiguity, empirical, 'Which seat bears the reading''s cost.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(all_men_created_equal__textualist_paradox_reading, 1776, 2026).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(all__tr_t1776, all_men_created_equal__textualist_paradox_reading, theater_ratio, 1776, 0.04).
narrative_ontology:measurement(all__tr_t1852, all_men_created_equal__textualist_paradox_reading, theater_ratio, 1852, 0.1).
narrative_ontology:measurement(all__tr_t1863, all_men_created_equal__textualist_paradox_reading, theater_ratio, 1863, 0.16).
narrative_ontology:measurement(all__tr_t1868, all_men_created_equal__textualist_paradox_reading, theater_ratio, 1868, 0.18).
narrative_ontology:measurement(all__tr_t1954, all_men_created_equal__textualist_paradox_reading, theater_ratio, 1954, 0.22).
narrative_ontology:measurement(all__tr_t2026, all_men_created_equal__textualist_paradox_reading, theater_ratio, 2026, 0.3).

% Extraction over time
narrative_ontology:measurement(all__be_t1776, all_men_created_equal__textualist_paradox_reading, base_extractiveness, 1776, 0.18).
narrative_ontology:measurement(all__be_t1852, all_men_created_equal__textualist_paradox_reading, base_extractiveness, 1852, 0.34).
narrative_ontology:measurement(all__be_t1863, all_men_created_equal__textualist_paradox_reading, base_extractiveness, 1863, 0.38).
narrative_ontology:measurement(all__be_t1868, all_men_created_equal__textualist_paradox_reading, base_extractiveness, 1868, 0.41).
narrative_ontology:measurement(all__be_t1954, all_men_created_equal__textualist_paradox_reading, base_extractiveness, 1954, 0.44).
narrative_ontology:measurement(all__be_t2026, all_men_created_equal__textualist_paradox_reading, base_extractiveness, 2026, 0.46).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(all_men_created_equal__textualist_paradox_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(all_men_created_equal__textualist_paradox_reading, identity_coordination).
narrative_ontology:affects_constraint(all_men_created_equal__textualist_paradox_reading, all_men_created_equal__originalist_reading).
narrative_ontology:affects_constraint(all_men_created_equal__textualist_paradox_reading, all_men_created_equal__universalist_reading).

% DUAL FORMULATION NOTE:
% Kernel-family decomposition of the equality sentence into per-reading constraints: each reading fixes its own referent for 'equal' and carries its own Îµ, beneficiary/victim structure, and stakeholder surface. This reading is one member; the family edges record structural influence, not shared metrics.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(all_men_created_equal__textualist_paradox_reading, powerless, 0.4).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
