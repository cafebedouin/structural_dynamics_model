% ============================================================================
% CONSTRAINT STORY: all_men_created_equal__universalist_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_all_men_created_equal__universalist_reading, []).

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
    narrative_ontology:suppression_profile/2,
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
 *   constraint_id: all_men_created_equal__universalist_reading
 *   human_readable: Universal Equal Standing with Iterative Extension
 *   domain: constitutional_law/political_philosophy/american_studies
 *
 * SUMMARY:
 *   This story is the universalist reading of the kernel 'all men are created
 *   equal'. It holds that the proposition commits its inheritors to equal
 *   standing whose extension is iterative: each exclusion exposed by the
 *   principle's own universality becomes the next inclusion contest, and the
 *   founders' social taxonomy has no authority to bound the result. The
 *   reading is authored as a single epsilon-invariant constraint: genuine
 *   coordination (a shared, public idiom in which status claims can be made
 *   and answered) combined with moderate asymmetric extraction (the
 *   coordination costs of expansion, borne by claimants and by those priced
 *   out of the interpretive process, and the institutional authority accruing
 *   to those who administer the expansion). The claimed type and the authored
 *   metrics are independent authored facts; no value is tuned to an expected
 *   engine output.
 *
 * KEY AGENTS:
 *   - subordinated_claimant_groups: primary beneficiary of extension and secondary bearer of its costs (moderate/constrained)
 *   - interpretive_authority_class: agenda setter and institutional beneficiary (institutional/constrained)
 *   - unrepresented_excluded: target of the operating arrangement, priced out of the interpretive process (powerless/trapped)
 *   - future_claimants: excluded seat, not yet intelligible to doctrine (powerless/trapped)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(all_men_created_equal__universalist_reading, 0.38).
domain_priors:suppression_score(all_men_created_equal__universalist_reading, 0.3).
domain_priors:theater_ratio(all_men_created_equal__universalist_reading, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(all_men_created_equal__universalist_reading, extractiveness, 0.38).
narrative_ontology:constraint_metric(all_men_created_equal__universalist_reading, suppression_requirement, 0.3).
narrative_ontology:constraint_metric(all_men_created_equal__universalist_reading, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(all_men_created_equal__universalist_reading, accessibility_collapse, 0.35).
narrative_ontology:constraint_metric(all_men_created_equal__universalist_reading, resistance, 0.58).

% --- Constraint claim ---
narrative_ontology:constraint_claim(all_men_created_equal__universalist_reading, tangled_rope).
narrative_ontology:human_readable(all_men_created_equal__universalist_reading, "Universal Equal Standing with Iterative Extension").
narrative_ontology:topic_domain(all_men_created_equal__universalist_reading, "constitutional_law/political_philosophy/american_studies").

domain_priors:requires_active_enforcement(all_men_created_equal__universalist_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(all_men_created_equal__universalist_reading, '8662b234-8ac6-4e5e-9454-871a5fde038c').
narrative_ontology:cs_kernel_codification('8662b234-8ac6-4e5e-9454-871a5fde038c', fixed_text).
narrative_ontology:cs_authority_grounding('8662b234-8ac6-4e5e-9454-871a5fde038c', practice).
narrative_ontology:cs_interpretation_layer_present('8662b234-8ac6-4e5e-9454-871a5fde038c').
narrative_ontology:cs_reading_relation('8662b234-8ac6-4e5e-9454-871a5fde038c', all_men_created_equal__originalist_reading, forecloses).
narrative_ontology:cs_reading_relation('8662b234-8ac6-4e5e-9454-871a5fde038c', all_men_created_equal__textualist_paradox_reading, coexists_with).
narrative_ontology:cs_axiom('8662b234-8ac6-4e5e-9454-871a5fde038c', foundational, equal_moral_status_admits_no_fixed_exclusion).
narrative_ontology:cs_axiom_status(equal_moral_status_admits_no_fixed_exclusion, holdable).
narrative_ontology:cs_axiom_grounding('8662b234-8ac6-4e5e-9454-871a5fde038c', equal_moral_status_admits_no_fixed_exclusion, deontological).
narrative_ontology:cs_axiom('8662b234-8ac6-4e5e-9454-871a5fde038c', foundational, interpretive_extension_outruns_founding_settlement).
narrative_ontology:cs_axiom_status(interpretive_extension_outruns_founding_settlement, holdable).
narrative_ontology:cs_axiom_grounding('8662b234-8ac6-4e5e-9454-871a5fde038c', interpretive_extension_outruns_founding_settlement, conventional).
narrative_ontology:cs_reference_frame('8662b234-8ac6-4e5e-9454-871a5fde038c', open_extension_equal_standing).
narrative_ontology:cs_drift_state('8662b234-8ac6-4e5e-9454-871a5fde038c', contemporary_retrenchment_era, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('8662b234-8ac6-4e5e-9454-871a5fde038c', '').
narrative_ontology:cs_kernel_id(all_men_created_equal__universalist_reading, all_men_created_equal).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(all_men_created_equal__universalist_reading, subordinated_claimant_groups).
narrative_ontology:constraint_beneficiary(all_men_created_equal__universalist_reading, interpretive_authority_class).
narrative_ontology:constraint_victim(all_men_created_equal__universalist_reading, unrepresented_excluded).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(all_men_created_equal__universalist_reading, subordinated_claimant_groups).
narrative_ontology:constraint_vindicates(all_men_created_equal__universalist_reading, equal_moral_status_principle).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Women, enslaved and freed Black Americans, Native nations, disabled people, LGBTQ+ Americans, and immigrants who assert equal standing under the founding proposition. Each extension gives them a public idiom and legal standing they did not have, while the contest itself costs them decades of litigation, backlash, and the burden of proving a status claim against a default presumption. Exit is constrained: leaving the constitutional order means abandoning the only shared language in which their claim can be heard.
narrative_ontology:constraint_stakeholder(all_men_created_equal__universalist_reading, subordinated_claimant_groups, beneficiary,
    moderate, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(all_men_created_equal__universalist_reading, subordinated_claimant_groups, payer).

% Courts, law schools, and the rights bar that decide what equality means, which claims are ripe, and at what pace extension proceeds. Every inclusion round adds to their institutional authority, doctrinal capital, and professional standing; the pace of expansion is set by what the institutions can absorb and legitimate rather than by what claimants need. They cannot exit the role: the legitimacy of the interpretive institutions is bound to the principle they administer.
narrative_ontology:constraint_stakeholder(all_men_created_equal__universalist_reading, interpretive_authority_class, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(all_men_created_equal__universalist_reading, interpretive_authority_class, beneficiary).

% Incarcerated, undocumented, and poor people whose status claims never reach the interpretive process. They bear the operating costs of an equality regime that extends standing through litigation and advocacy capacity they do not have; the principle names them, but the machinery that gives it effect is priced out of their reach, and their exit options are effectively zero.
narrative_ontology:constraint_stakeholder(all_men_created_equal__universalist_reading, unrepresented_excluded, payer,
    powerless, biographical, trapped, national).

% People whose equal-status claim is not yet intelligible under current doctrine. They cannot present a claim, cannot be cross-examined, and have no seat where the boundary of extension is drawn; they are the standing evidence that the iterative process has a frontier set by the present rather than by the principle.
narrative_ontology:constraint_stakeholder(all_men_created_equal__universalist_reading, future_claimants, excluded,
    powerless, generational, trapped, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(all_men_created_equal__universalist_reading, interpretive_authority_class).
narrative_ontology:fixing_cost_class(all_men_created_equal__universalist_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a single public standard of equal moral and legal standing that lets excluded groups articulate status claims in a shared idiom and lets a plural polity resolve rank conflicts through law rather than force.
% TRANSFER_FUNCTION: Moves legal standing, rights, and public status toward previously excluded groups, and moves the authority to define equality, together with the costs of contestation, toward the interpretive institutions that administer the extension.
% ABSENT_VOICES: The unrepresented excluded (incarcerated, undocumented, poor) and future claimants are absent from the conversation; they would object that the pace and boundary of extension are set by litigants and courts rather than by those who bear the delay. The dead excluded generations cannot testify at all.
% DISAPPEARANCE_RATIONALE: If the principle and its interpretive machinery vanished overnight, status hierarchy would not vanish with them: the constitutional order would lose its central legitimacy claim, excluded groups would lose the shared idiom in which their claims are legible, and the interpretive institutions would lose their authority. Arrangements built around the principle would reorganize, though the underlying inequalities would persist in other forms.
% FOUNDING_PROBLEM: Ascriptive hierarchy: political and moral standing assigned by birth, inherited status, sex, race, and property, in a polity that needed a secular ground for equal standing to justify independence from monarchical authority.
% FOUNDING_PROBLEM_CORROBORATION: Historians of the founding attest the ascriptive order that coexisted with the Declaration's language from outside the benefiting parties, and human-rights monitoring and comparative inequality data attest the persistence of status hierarchy in new forms. The interpretive class's own account is not accepted as self-evident; the sibling readings attest the same founding problem while disputing its status, and the unrepresented excluded attest it from the payer seat.
narrative_ontology:disappearance_verdict(all_men_created_equal__universalist_reading, world_rearranges).
narrative_ontology:founding_problem_status(all_men_created_equal__universalist_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(all_men_created_equal__universalist_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(all_men_created_equal__universalist_reading, 'none', 1).
narrative_ontology:epsilon_provenance(all_men_created_equal__universalist_reading, 0.38, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(all_men_created_equal__universalist_reading_tests).
:- end_tests(all_men_created_equal__universalist_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate (0.38): the principle coordinates real status claims, but the cost of each expansion falls unevenly and the machinery that administers it accumulates authority. Suppression is lower (0.30) because the principle's own logic forbids permanent exclusion and the coercion it licenses runs mostly against resistance to inclusion; accessibility collapse is low (0.35) because hierarchical alternatives remain imaginable and politically available; resistance is substantial (0.58) because expansion has always met organized counter-pressure. Theater is moderate-low (0.30): ceremonial invocation is ubiquitous, but a substantial share of the activity is functional adjudication rather than ritual. Claim and metrics are independent: tangled_rope is the structurally true type (coordination plus asymmetric extraction, requiring active enforcement), while the metrics describe how much of each. Temporal series run on one shared grid (0, 50, 100, 150, 200, 250) for both tracked metrics so no value is backfilled from the story-level scalar.
 *
 * PERSPECTIVAL GAP:
 *   From the claimant seat the principle is a promise partially kept and a cost fully borne; from the interpretive seat it is a trust administered under institutional constraint, with the pace of extension set by what can be legitimated; from the unrepresented seat it is a name without a mechanism. These are the same structure seen from different positions, and the engine computes the per-seat divergence from power, exit, and the beneficiary/victim declarations rather than from this prose.
 *
 * DIRECTIONALITY LOGIC:
 *   Subordinated claimant groups are declared beneficiaries, which drives their directionality toward the beneficiary end, but constrained exit and a secondary payer role keep them off the extreme. The unrepresented excluded are declared victims with trapped exit, which drives them to the target end. The interpretive authority class sits near the beneficiary end as the seat that administers the extension and accrues institutional authority from it, damped by the constraint that its legitimacy depends on the principle it cannot abandon. Future claimants are authored as an excluded seat only; they are not a beneficiary or victim declaration, so they do not feed directionality.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate question is whether the founding problem (ascriptive hierarchy) is dead while the machinery built for it persists. It is authored as contested with a world_rearranges disappearance verdict, so the mismatch consumer should not flag capture: the principle's removal would rearrange real arrangements, and the problem is not established as dead. If a later reading established that the ascriptive hierarchy is gone, the same machinery would be a zombie maintained by professional and ceremonial interest, and the dead-plus-rearranges mismatch should fire. The moderate extraction measured here is consistent with a live but imperfectly targeted mandate, not with a purely theatrical one.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This constraint is one reading of the kernel ''all_men_created_equal'': where exactly do the sibling readings diverge, and would adopting a sibling''s framing change the structural profile?',
    'Compare the readings'' treatment of the extension rule: the originalist reading fixes extension by the founding social taxonomy and makes founder intent determinative; the textualist paradox reading keeps the universal language and treats its restricted application as a performative contradiction; this universalist reading makes extension iterative and founder intent non-determinative. The disagreement is located at the extension rule, not at the text.',
    'If the originalist framing were correct, the beneficiary set would shrink to those admitted by the founding taxonomy and measured extractiveness against the excluded would rise sharply; if the paradox framing were correct, the same structure would classify as a legitimacy failure rather than as coordination.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Kernel-reading location: extension rule (fixed by founding settlement vs. iteratively open).').

omega_variable(
    iteration_terminus,
    'Does iterative extension have a principled stopping point, or is equality an unbounded standard whose content is only whatever the next contest asserts?',
    'Test candidate stopping criteria (equal moral status, equal concern and respect, anti-subordination) against historical expansions and reversals; examine whether any expansion has been coherently reversed as a category error rather than a political defeat.',
    'If unbounded, the coordination benefit erodes into an unfalsifiable standard and the measured extraction is transitional noise; if principled, the extraction measured here is the cost of a determinate good.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(iteration_terminus, conceptual, 'Whether universal equality has a principled terminus or is open-ended.').

omega_variable(
    interpretive_capture_degree,
    'How much of this constraint''s moderate extraction accrues to the interpretive institutions rather than being borne by the excluded?',
    'Compare resources committed to equality litigation with remedies obtained by claimants; track the growth of institutional authority (jurisdiction, doctrinal capital, professional standing) across expansion episodes.',
    'High capture would move the receipt reading toward the agenda-setter seat and the classification toward extraction-dominated; low capture would support the coordination reading and shift gains toward the claimant seat.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(interpretive_capture_degree, empirical, 'Split of extraction between interpretive institutions and excluded claimants.').

omega_variable(
    founder_intent_relevance,
    'Even if founder intent is not determinative of equality''s scope, is it evidentially relevant to what the principle commits its inheritors to?',
    'Normative argument about constitutional authority plus inspection of the founding generation''s own acknowledged inconsistency (declaring equality while holding slaves).',
    'If intent is evidentially relevant, this reading''s relation to the originalist sibling is tension rather than foreclosure; if irrelevant, the foreclosure stands.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(founder_intent_relevance, preference, 'Evidential vs. determinative role of founder intent.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(all_men_created_equal__universalist_reading, 0, 250).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(all__tr_t0, all_men_created_equal__universalist_reading, theater_ratio, 0, 0.6).
narrative_ontology:measurement(all__tr_t50, all_men_created_equal__universalist_reading, theater_ratio, 50, 0.55).
narrative_ontology:measurement(all__tr_t100, all_men_created_equal__universalist_reading, theater_ratio, 100, 0.48).
narrative_ontology:measurement(all__tr_t150, all_men_created_equal__universalist_reading, theater_ratio, 150, 0.4).
narrative_ontology:measurement(all__tr_t200, all_men_created_equal__universalist_reading, theater_ratio, 200, 0.34).
narrative_ontology:measurement(all__tr_t250, all_men_created_equal__universalist_reading, theater_ratio, 250, 0.3).

% Extraction over time
narrative_ontology:measurement(all__be_t0, all_men_created_equal__universalist_reading, base_extractiveness, 0, 0.7).
narrative_ontology:measurement(all__be_t50, all_men_created_equal__universalist_reading, base_extractiveness, 50, 0.64).
narrative_ontology:measurement(all__be_t100, all_men_created_equal__universalist_reading, base_extractiveness, 100, 0.58).
narrative_ontology:measurement(all__be_t150, all_men_created_equal__universalist_reading, base_extractiveness, 150, 0.52).
narrative_ontology:measurement(all__be_t200, all_men_created_equal__universalist_reading, base_extractiveness, 200, 0.44).
narrative_ontology:measurement(all__be_t250, all_men_created_equal__universalist_reading, base_extractiveness, 250, 0.38).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(all_men_created_equal__universalist_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(all_men_created_equal__universalist_reading, identity_coordination).
narrative_ontology:affects_constraint(all_men_created_equal__universalist_reading, all_men_created_equal__originalist_reading).
narrative_ontology:affects_constraint(all_men_created_equal__universalist_reading, all_men_created_equal__textualist_paradox_reading).

% DUAL FORMULATION NOTE:
% Kernel family decomposition: the single natural-language proposition 'all men are created equal' covers structurally distinct commitments. This file is the universalist reading; the originalist reading bounds extension by the founding taxonomy and the textualist paradox reading treats the universal language as contradicted by its application. The epsilon values differ because the readings assign different beneficiary sets and different extraction to the same founding text.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
