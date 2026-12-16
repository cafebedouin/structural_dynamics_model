% ============================================================================
% CONSTRAINT STORY: church_turing_thesis__mathematical_definition_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_church_turing_thesis__mathematical_definition_reading, []).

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
 *   constraint_id: church_turing_thesis__mathematical_definition_reading
 *   human_readable: Church-Turing Thesis as Stipulative Definition of Effective Computability
 *   domain: philosophy of mathematics / foundations of computer science
 *
 * SUMMARY:
 *   This constraint is the mathematical-definition reading of the
 *   Church-Turing thesis: 'effectively computable' means computable by a
 *   Turing machine (equivalently lambda-definable, mu-recursive), and the
 *   thesis is the stipulation that fixes this meaning rather than a
 *   hypothesis about the world. On this reading the 1936 equivalence proofs
 *   are mathematical theorems and the thesis itself is true by convention:
 *   there is nothing in nature it could fail to match, and no empirical
 *   finding could refute it; an apparent counterexample would be a different
 *   notion under the same word. The constraint's function is coordination: it
 *   aligns the vocabulary of logicians, computer scientists, and philosophers
 *   so that results about computation transfer across formalisms. It has no
 *   victims, because a definition cannot be violated, only used or replaced;
 *   its beneficiaries are the communities that share the terminology.
 *
 * KEY AGENTS:
 *   - computability_theorists: agenda setter and primary beneficiary (organized/mobile) - formulates, teaches, and uses the definition
 *   - theoretical_computer_scientists: beneficiary (organized/mobile) - relies on model equivalence for decidability and complexity results
 *   - non_standard_computing_researchers: beneficiary (moderate/mobile) - uses the Turing class as the benchmark for alternative models
 *   - hypercomputation_advocates: excluded voice (moderate/constrained) - argues the thesis is an empirical claim; kept outside the definition's maintenance
 *   - philosophers_of_computation: analytical observer (moderate/analytical) - interprets the thesis's status without setting or paying
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(church_turing_thesis__mathematical_definition_reading, 0.06).
domain_priors:suppression_score(church_turing_thesis__mathematical_definition_reading, 0.04).
domain_priors:theater_ratio(church_turing_thesis__mathematical_definition_reading, 0.18).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(church_turing_thesis__mathematical_definition_reading, extractiveness, 0.06).
narrative_ontology:constraint_metric(church_turing_thesis__mathematical_definition_reading, suppression_requirement, 0.04).
narrative_ontology:constraint_metric(church_turing_thesis__mathematical_definition_reading, theater_ratio, 0.18).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(church_turing_thesis__mathematical_definition_reading, accessibility_collapse, 0.3).
narrative_ontology:constraint_metric(church_turing_thesis__mathematical_definition_reading, resistance, 0.25).

% --- Constraint claim ---
narrative_ontology:constraint_claim(church_turing_thesis__mathematical_definition_reading, rope).
narrative_ontology:human_readable(church_turing_thesis__mathematical_definition_reading, "Church-Turing Thesis as Stipulative Definition of Effective Computability").
narrative_ontology:topic_domain(church_turing_thesis__mathematical_definition_reading, "philosophy of mathematics / foundations of computer science").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(church_turing_thesis__mathematical_definition_reading, 'd4920c52-5e56-4bdd-9048-747143a86aaf').
narrative_ontology:cs_kernel_codification('d4920c52-5e56-4bdd-9048-747143a86aaf', formalized).
narrative_ontology:cs_authority_grounding('d4920c52-5e56-4bdd-9048-747143a86aaf', expertise).
narrative_ontology:cs_interpretation_layer_present('d4920c52-5e56-4bdd-9048-747143a86aaf').
narrative_ontology:cs_reading_relation('d4920c52-5e56-4bdd-9048-747143a86aaf', church_turing_thesis__physical_claim_reading, influences).
narrative_ontology:cs_reading_relation('d4920c52-5e56-4bdd-9048-747143a86aaf', church_turing_thesis__epistemological_boundary_reading, coexists_with).
narrative_ontology:cs_axiom('d4920c52-5e56-4bdd-9048-747143a86aaf', foundational, effective_computability_is_fixed_by_stipulation).
narrative_ontology:cs_axiom_status(effective_computability_is_fixed_by_stipulation, holdable).
narrative_ontology:cs_axiom_grounding('d4920c52-5e56-4bdd-9048-747143a86aaf', effective_computability_is_fixed_by_stipulation, conventional).
narrative_ontology:cs_axiom('d4920c52-5e56-4bdd-9048-747143a86aaf', secondary, thesis_has_no_empirical_content).
narrative_ontology:cs_axiom_status(thesis_has_no_empirical_content, holdable).
narrative_ontology:cs_axiom_grounding('d4920c52-5e56-4bdd-9048-747143a86aaf', thesis_has_no_empirical_content, conventional).
narrative_ontology:cs_reference_frame('d4920c52-5e56-4bdd-9048-747143a86aaf', stipulative_definition_framework).
narrative_ontology:cs_drift_state('d4920c52-5e56-4bdd-9048-747143a86aaf', contemporary_hypercomputation_debate, gap(practice_drift, minor, false)).
narrative_ontology:cs_created_at('d4920c52-5e56-4bdd-9048-747143a86aaf', '').
narrative_ontology:cs_kernel_id(church_turing_thesis__mathematical_definition_reading, church_turing_thesis).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(church_turing_thesis__mathematical_definition_reading, computability_theorists).
narrative_ontology:constraint_beneficiary(church_turing_thesis__mathematical_definition_reading, theoretical_computer_scientists).
narrative_ontology:constraint_beneficiary(church_turing_thesis__mathematical_definition_reading, non_standard_computing_researchers).
narrative_ontology:constraint_vindicates(church_turing_thesis__mathematical_definition_reading, effective_computability_is_model_invariant).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Formulate the standard definition of effective computability, prove the equivalence of formal models, and teach the canon. The shared definition is what makes their theorems comparable across formalisms, so they both administer the terminology and rely on it. Leaving is easy in principle: any of them could adopt a rival notion, but the coordination benefit disappears for whoever leaves, so they stay.
narrative_ontology:constraint_stakeholder(church_turing_thesis__mathematical_definition_reading, computability_theorists, agenda_setter,
    organized, generational, mobile, global).
narrative_ontology:stakeholder_secondary_role(church_turing_thesis__mathematical_definition_reading, computability_theorists, beneficiary).

% State decidability and complexity results about algorithms. Because every reasonable model of computation is identified by the definition, an algorithm specified in one model is automatically a statement about computation as such; they collect this alignment without maintaining it. Their exit is easy: they could work inside a single formalism, at the cost of losing cross-model transfer.
narrative_ontology:constraint_stakeholder(church_turing_thesis__mathematical_definition_reading, theoretical_computer_scientists, beneficiary,
    organized, biographical, mobile, global).

% Work in alternative models (analog, quantum, neural, membrane). The definition supplies the benchmark against which a new model's power is stated: proving a model equivalent to Turing machines is what licenses it as a model of computation, and proving it stronger (as with real-number models) is what makes its status disputed. They rely on the benchmark and can move between models freely.
narrative_ontology:constraint_stakeholder(church_turing_thesis__mathematical_definition_reading, non_standard_computing_researchers, beneficiary,
    moderate, biographical, mobile, global).

% Argue that the thesis is an empirical claim about what the universe can compute, and that physical processes (relativistic spacetimes, analog systems) might exceed Turing machines. In the definitional conversation their objection is treated as a category error or as a question about a different word, so their voice does not enter the maintenance of the definition. They can publish in physics and philosophy venues but cannot alter the mathematical standard.
narrative_ontology:constraint_stakeholder(church_turing_thesis__mathematical_definition_reading, hypercomputation_advocates, excluded,
    moderate, biographical, constrained, global).

% Analyze what kind of statement the thesis is, distinguish its definitional, epistemic, and empirical versions, and document how the mathematical community uses it. They neither set the definition nor bear its costs; their seat is interpretive, and they can study the practice without depending on it.
narrative_ontology:constraint_stakeholder(church_turing_thesis__mathematical_definition_reading, philosophers_of_computation, observer,
    moderate, biographical, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(church_turing_thesis__mathematical_definition_reading, diffuse).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Fixes one meaning for 'effectively computable' by identifying it with Turing-machine computability (equivalently lambda-definability and mu-recursiveness), so that a theorem proved in one formalism is a theorem about computation as such and the word 'computable' has a definite extension across subfields.
% TRANSFER_FUNCTION: Moves meaning rather than goods: the informal notion is transferred into a formal definition, and results are transferred freely between formalisms. The coordination benefit is distributed to everyone who uses the term; nothing is transferred away from a paying seat.
% ABSENT_VOICES: Hypercomputation advocates and physical-computation theorists would object that the thesis is an empirical claim and that the definitional reading makes their question vanish by renaming it; they are outside the maintenance of the definition and publish mainly in physics and philosophy venues.
% DISAPPEARANCE_RATIONALE: If the stipulation vanished overnight, the equivalence theorems would remain true, but the shared reference of 'effectively computable' would be gone: results stated in different formalisms would no longer transfer automatically, textbooks and curricula would need to re-coordinate, and the word 'computable' would fragment across subfields. The community would almost certainly re-stipulate an equivalent definition, so the rearrangement would be a re-coordination rather than a change in mathematical content.
% FOUNDING_PROBLEM: In the 1930s several formalizations of computability (recursive functions, lambda calculus, Turing machines) were proved equivalent, but it was unclear what they were all formalizing; Goedel doubted that any formalism had captured the informal notion of effective computability. The founding problem was to give 'effectively computable' a definite meaning so that the equivalence results could be understood as results about one notion, and so that undecidability could be stated as a property of the notion rather than of a formalism.
% FOUNDING_PROBLEM_CORROBORATION: The historical problem is attested from outside the beneficiary communities by historians of logic (Davis, Soare) and by the primary sources themselves (Goedel's 1934 remark, Turing's and Church's 1936 papers). The status is contested: hypercomputation advocates (Copeland, Siegelmann) attest that the question of what can be computed in principle is not settled by stipulation. Within computability theory the coordination problem recurs with each new model of computation, so the arrangement is maintained rather than vestigial.
narrative_ontology:disappearance_verdict(church_turing_thesis__mathematical_definition_reading, world_rearranges).
narrative_ontology:founding_problem_status(church_turing_thesis__mathematical_definition_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(church_turing_thesis__mathematical_definition_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(church_turing_thesis__mathematical_definition_reading, 'none', 1).
narrative_ontology:epsilon_provenance(church_turing_thesis__mathematical_definition_reading, 0.06, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(church_turing_thesis__mathematical_definition_reading_tests).
:- end_tests(church_turing_thesis__mathematical_definition_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The metrics are authored from what a definition does, not from what a debate about it feels like. Extractiveness is very low (0.06): the stipulation transfers no material resource and cannot extract from anyone, since anyone may define a different notion; the residual value is the maintenance cost of shared terminology. Suppression is near zero (0.04): nothing is enforced; the definition holds because it is useful, not because exit is blocked. Theater is modest (0.18): the definition is genuinely operated in proofs, but a share of its citation in textbooks and philosophical discussion is ceremonial repetition of 'the Church-Turing thesis' with no operative content. Accessibility collapse is low (0.30): alternative notions (oracle, real-number, hyper-) remain definable; the definition organizes the default, it does not exhaust the space. Resistance is low (0.25), coming from those who treat the thesis as an empirical claim. The claimed type (rope) is my structural judgment, authored independently of these numbers; the measurement series run on one shared grid (1936-2026) so the stable, very low extraction is visible across the interval rather than asserted at a single point.
 *
 * PERSPECTIVAL GAP:
 *   From the mathematical seat the thesis is not a claim at all: it is the definition that makes 'computable' a word with a referent, and challenges to it look like challenges to a definition, which cannot be refuted, only replaced. From the excluded seat it looks like a substantive assertion about the limits of the physical world, one that could be false and that is being protected from testing by a verbal maneuver. The gap is not a disagreement about facts but about what kind of thing the thesis is; per-seat types should diverge because the seats have different exits and different flows.
 *
 * DIRECTIONALITY LOGIC:
 *   The beneficiary seats (computability theorists, computer scientists, non-standard model researchers) sit near the full-beneficiary end: the definition subsidizes their work by making results portable, and their exit is mobile, so nothing traps them in it. The excluded hypercomputation advocates are not victims of extraction: the definition imposes no cost on them; their position is simply outside the maintenance of the terminology, which is why they are excluded rather than paying. Philosophers of computation are analytical: they study the arrangement without collecting from it or bearing it. No overrides are needed because the beneficiary/excluded/observer structure already separates the seats.
 *
 * MANDATROPHY ANALYSIS:
 *   The coordination function is live, not atrophied: every new model of computation (quantum, analog, distributed, interactive) raises the question of whether it is equivalent to the Turing class, and the definition is the benchmark that answers it. There is no concentrated capturer: no seat collects rents from the definition, so it is not a snare wearing coordination's clothes, and the low theater ratio keeps it from being a piton. The classification matters because the thesis's rhetorical use in empirical disputes ('computers cannot do X, by Church-Turing') could be mistaken for extraction by a community that benefits from a claim it polices; the definitional reading shows the benefit is shared coordination rather than extraction, and the correct remedy for misuse is disambiguation, not abolition.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_identity,
    'Which reading of the church_turing_thesis kernel does this constraint instantiate, and where is the disagreement with sibling readings located?',
    'Compare the structural profiles authored by each reading of the kernel. This reading treats the thesis as a stipulation: no victim set, very low extractiveness, coordination type. A physical-claim reading would author an empirical-claim structure with a different extractiveness and beneficiary set; an epistemological-boundary reading would treat it as a limit on formal knowledge.',
    'If the definitional reading is adopted, the thesis is analytic and cannot be refuted by any finding; if a sibling reading is adopted, the same kernel statement becomes empirically contingent or epistemically substantive, and this constraint''s extractiveness and type would change.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_identity, conceptual, 'This story is the mathematical_definition_reading of the church_turing_thesis kernel; the omega records where sibling readings would diverge structurally.').

omega_variable(
    stipulation_vs_discovery,
    'Does the identification of effective computability with Turing computability stipulate a meaning, or capture a pre-existing informal notion?',
    'Examine the pre-1936 content of ''effectively computable''. Goedel''s 1934 remark doubted that any formalism had captured it, suggesting the informal notion was not yet determinate; contrary evidence would be a demonstration that the notion already had a fixed extension before the formalisms.',
    'If stipulative, the thesis cannot be refuted and the constraint is pure coordination; if it captures a prior notion, the thesis is a substantive claim that could in principle be wrong, and the constraint''s extractiveness rises because the claim would need defending.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(stipulation_vs_discovery, conceptual, 'Whether the definition fixes a meaning or formalizes one already fixed.').

omega_variable(
    scope_of_the_stipulation,
    'Over what domain does the stipulation govern: number-theoretic functions computed by an ideal human computor, or also interactive, infinitary, and physical computations?',
    'Track how the community extends the definition to new model classes (oracles, interactive and distributed computation, analog and quantum models) and whether each extension preserves the Turing-equivalence class or requires a new notion.',
    'If the stipulation is narrower than the uses of ''computable'', the coordination is incomplete and cross-subfield confusion persists; if it is broader, the definition absorbs distinctions it was not designed for.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(scope_of_the_stipulation, conceptual, 'The domain over which the stipulation governs the word ''computable''.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(church_turing_thesis__mathematical_definition_reading, 1936, 2026).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(chur_tr_t1936, church_turing_thesis__mathematical_definition_reading, theater_ratio, 1936, 0.05).
narrative_ontology:measurement(chur_tr_t1950, church_turing_thesis__mathematical_definition_reading, theater_ratio, 1950, 0.08).
narrative_ontology:measurement(chur_tr_t1965, church_turing_thesis__mathematical_definition_reading, theater_ratio, 1965, 0.1).
narrative_ontology:measurement(chur_tr_t1980, church_turing_thesis__mathematical_definition_reading, theater_ratio, 1980, 0.12).
narrative_ontology:measurement(chur_tr_t1995, church_turing_thesis__mathematical_definition_reading, theater_ratio, 1995, 0.14).
narrative_ontology:measurement(chur_tr_t2010, church_turing_thesis__mathematical_definition_reading, theater_ratio, 2010, 0.16).
narrative_ontology:measurement(chur_tr_t2026, church_turing_thesis__mathematical_definition_reading, theater_ratio, 2026, 0.18).

% Extraction over time
narrative_ontology:measurement(chur_be_t1936, church_turing_thesis__mathematical_definition_reading, base_extractiveness, 1936, 0.03).
narrative_ontology:measurement(chur_be_t1950, church_turing_thesis__mathematical_definition_reading, base_extractiveness, 1950, 0.04).
narrative_ontology:measurement(chur_be_t1965, church_turing_thesis__mathematical_definition_reading, base_extractiveness, 1965, 0.05).
narrative_ontology:measurement(chur_be_t1980, church_turing_thesis__mathematical_definition_reading, base_extractiveness, 1980, 0.05).
narrative_ontology:measurement(chur_be_t1995, church_turing_thesis__mathematical_definition_reading, base_extractiveness, 1995, 0.06).
narrative_ontology:measurement(chur_be_t2010, church_turing_thesis__mathematical_definition_reading, base_extractiveness, 2010, 0.06).
narrative_ontology:measurement(chur_be_t2026, church_turing_thesis__mathematical_definition_reading, base_extractiveness, 2026, 0.06).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(church_turing_thesis__mathematical_definition_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(church_turing_thesis__mathematical_definition_reading, information_standard).
narrative_ontology:affects_constraint(church_turing_thesis__mathematical_definition_reading, church_turing_thesis__physical_claim_reading).
narrative_ontology:affects_constraint(church_turing_thesis__mathematical_definition_reading, church_turing_thesis__epistemological_boundary_reading).

% DUAL FORMULATION NOTE:
% One member of the church_turing_thesis family: the same kernel statement decomposed into structurally distinct readings, each with its own extractiveness, beneficiary structure, and classification.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
