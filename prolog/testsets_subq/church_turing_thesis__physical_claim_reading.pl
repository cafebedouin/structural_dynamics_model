% ============================================================================
% CONSTRAINT STORY: church_turing_thesis__physical_claim_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_church_turing_thesis__physical_claim_reading, []).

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
 *   constraint_id: church_turing_thesis__physical_claim_reading
 *   human_readable: Physical Church-Turing Thesis (the Turing limit as a law of physics)
 *   domain: philosophy/mathematics/computation
 *
 * SUMMARY:
 *   The physical Church-Turing thesis holds that no physical process can
 *   compute a function that no Turing machine can compute. This constraint
 *   story follows that claim as a working commitment in the sciences of
 *   computation: it is asserted as a law-like limit on physical information
 *   processing, enforced through the standards of what counts as a computer,
 *   and it distributes costs to research programs that propose physical
 *   models exceeding the Turing bound. The claim is empirical in form but has
 *   never been tested in the regime where it could fail (quantum gravity);
 *   its principal support is that all known physics is Turing-simulable. The
 *   story tracks the thesis from its formulation through the consolidation of
 *   computability theory to the present, where relativistic and
 *   analog-computation results keep the empirical question open while
 *   everyday practice treats it as settled. Assumption stated: the provenance
 *   commit hashes are recorded as 'unknown' because the governing file
 *   commits were not available at generation time.
 *
 * KEY AGENTS:
 *   - computability_theory_community: agenda setter and beneficiary (institutional/constrained) â administers the standard and inherits its stability
 *   - hypercomputation_researchers: primary target (moderate/constrained) â bears the burden of proof for models exceeding the Turing bound
 *   - analog_computation_theorists: target (moderate/constrained) â exact-analog idealizations are discounted as non-effective
 *   - complexity_based_cryptography_sector: beneficiary (organized/mobile) â collects a background guarantee it does not administer
 *   - relativistic_computation_theorists: excluded (moderate/constrained) â Malament-Hogarth results are not admitted into the computability conversation
 *   - philosophy_of_computation_scholars: analytical observer (analytical/analytical) â neither collects nor pays
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(church_turing_thesis__physical_claim_reading, 0.42).
domain_priors:suppression_score(church_turing_thesis__physical_claim_reading, 0.4).
domain_priors:theater_ratio(church_turing_thesis__physical_claim_reading, 0.22).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(church_turing_thesis__physical_claim_reading, extractiveness, 0.42).
narrative_ontology:constraint_metric(church_turing_thesis__physical_claim_reading, suppression_requirement, 0.4).
narrative_ontology:constraint_metric(church_turing_thesis__physical_claim_reading, theater_ratio, 0.22).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(church_turing_thesis__physical_claim_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(church_turing_thesis__physical_claim_reading, resistance, 0.35).

% --- Constraint claim ---
narrative_ontology:constraint_claim(church_turing_thesis__physical_claim_reading, tangled_rope).
narrative_ontology:human_readable(church_turing_thesis__physical_claim_reading, "Physical Church-Turing Thesis (the Turing limit as a law of physics)").
narrative_ontology:topic_domain(church_turing_thesis__physical_claim_reading, "philosophy/mathematics/computation").

domain_priors:requires_active_enforcement(church_turing_thesis__physical_claim_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(church_turing_thesis__physical_claim_reading, 'bb63e1b4-f96a-4dd1-8f79-058431e82d05').
narrative_ontology:cs_kernel_codification('bb63e1b4-f96a-4dd1-8f79-058431e82d05', distributed).
narrative_ontology:cs_authority_grounding('bb63e1b4-f96a-4dd1-8f79-058431e82d05', expertise).
narrative_ontology:cs_interpretation_layer_present('bb63e1b4-f96a-4dd1-8f79-058431e82d05').
narrative_ontology:cs_reading_relation('bb63e1b4-f96a-4dd1-8f79-058431e82d05', church_turing_thesis__mathematical_definition_reading, coexists_with).
narrative_ontology:cs_reading_relation('bb63e1b4-f96a-4dd1-8f79-058431e82d05', church_turing_thesis__epistemological_boundary_reading, influences).
narrative_ontology:cs_axiom('bb63e1b4-f96a-4dd1-8f79-058431e82d05', foundational, turing_limit_is_an_empirical_constraint).
narrative_ontology:cs_axiom_status(turing_limit_is_an_empirical_constraint, holdable).
narrative_ontology:cs_axiom_grounding('bb63e1b4-f96a-4dd1-8f79-058431e82d05', turing_limit_is_an_empirical_constraint, empirically_contingent).
narrative_ontology:cs_axiom('bb63e1b4-f96a-4dd1-8f79-058431e82d05', secondary, hypercomputation_would_falsify_not_redefine).
narrative_ontology:cs_axiom_status(hypercomputation_would_falsify_not_redefine, holdable).
narrative_ontology:cs_axiom_grounding('bb63e1b4-f96a-4dd1-8f79-058431e82d05', hypercomputation_would_falsify_not_redefine, empirically_contingent).
narrative_ontology:cs_reference_frame('bb63e1b4-f96a-4dd1-8f79-058431e82d05', turing_limit_as_physical_law).
narrative_ontology:cs_drift_state('bb63e1b4-f96a-4dd1-8f79-058431e82d05', contemporary_quantum_gravity_era, gap(axiom_overriding, substantial, true)).
narrative_ontology:cs_created_at('bb63e1b4-f96a-4dd1-8f79-058431e82d05', '').
narrative_ontology:cs_kernel_id(church_turing_thesis__physical_claim_reading, church_turing_thesis).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(church_turing_thesis__physical_claim_reading, computability_theory_community).
narrative_ontology:constraint_beneficiary(church_turing_thesis__physical_claim_reading, complexity_based_cryptography_sector).
narrative_ontology:constraint_victim(church_turing_thesis__physical_claim_reading, hypercomputation_researchers).
narrative_ontology:constraint_victim(church_turing_thesis__physical_claim_reading, analog_computation_theorists).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Sits as the authoritative interpreter of what counts as an effective procedure: it writes the textbooks, referees the papers, and staffs the hiring committees that decide whether a proposed computational model is a computer or a curiosity. It inherits a shared standard that makes its results cumulative, and it can admit a new model only by redescribing it as Turing-simulable. Exit from the thesis would mean rebuilding the field's foundations, so it mostly defends the thesis by not questioning it.
narrative_ontology:constraint_stakeholder(church_turing_thesis__physical_claim_reading, computability_theory_community, agenda_setter,
    institutional, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(church_turing_thesis__physical_claim_reading, computability_theory_community, beneficiary).

% Propose physical or idealized systems that decide sets no Turing machine can decide, and argue the thesis is an empirical conjecture rather than a theorem. Their work is published, but often in fringe venues or framed as philosophy; referees demand a concrete physical mechanism and funders treat the program as speculative. Their exits are to reframe within mainstream models, to publish in philosophy venues, or to accept marginalization.
narrative_ontology:constraint_stakeholder(church_turing_thesis__physical_claim_reading, hypercomputation_researchers, payer,
    moderate, biographical, constrained, global).

% Study computation over the reals (Blum-Shub-Smale machines, continuous-time dynamical systems, exact-weight neural networks), where an exact real-valued state can encode a non-Turing-decidable set in a single step. They do not claim the universe is hypercomputational; they claim the idealization of exact analog values exceeds the Turing model, which puts them at odds with the standard reading. Their exit is to add noise or effectivity constraints, which collapses the model back to Turing equivalence.
narrative_ontology:constraint_stakeholder(church_turing_thesis__physical_claim_reading, analog_computation_theorists, payer,
    moderate, biographical, constrained, global).

% Builds security on the assumption that some functions are hard for any physically realizable computer. If a physical process could compute beyond the Turing limit, the hardness assumptions underpinning their products would collapse, so the thesis's stability is part of the background their business rests on. They do not administer the thesis and have little reason to test it; they can adapt if it falls.
narrative_ontology:constraint_stakeholder(church_turing_thesis__physical_claim_reading, complexity_based_cryptography_sector, beneficiary,
    organized, generational, mobile, global).

% Work in general relativity on spacetimes (Malament-Hogarth) where an observer can complete infinitely many computational steps and still be at a finite point to read the result. Their results show that the physical claim is not a theorem of our best spacetime theory, but they have no seat at the computability-theory table where the thesis is formulated; their arguments are treated as exotic idealizations rather than as evidence.
narrative_ontology:constraint_stakeholder(church_turing_thesis__physical_claim_reading, relativistic_computation_theorists, excluded,
    moderate, biographical, constrained, global).

% Analyze whether the thesis is a definition, an empirical hypothesis, or a boundary of knowability, and reconstruct what would count as evidence for each. They neither collect from the thesis nor bear its costs; they can hold any reading without penalty, which is why their seat is analytical.
narrative_ontology:constraint_stakeholder(church_turing_thesis__physical_claim_reading, philosophy_of_computation_scholars, observer,
    analytical, biographical, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(church_turing_thesis__physical_claim_reading, computability_theory_community).
narrative_ontology:fixing_cost_class(church_turing_thesis__physical_claim_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Fixes a single notion of effective computability so that Turing machines, lambda calculus, recursive functions, quantum circuits, and analog devices can be compared on one scale, and so that any claim about what a physical device computes has a well-defined meaning. Without a shared standard, 'this device computes X' would fragment into model-relative claims.
% TRANSFER_FUNCTION: Moves epistemic authority and career capital: it shifts the burden of proof onto anyone claiming physical computation beyond the Turing limit, and it transfers the benefits of a stable foundation to the fields whose theories assume the limit (computability theory, complexity-based cryptography, the quantum-computing narrative). It also moves scarce attention away from hypercomputation and exact-analog programs.
% ABSENT_VOICES: The physical evidence itself is absent: no experiment probes computation in the quantum-gravity regime, so the thesis is defended by the absence of counterexamples rather than by a test. Relativistic computation theorists have results that bear on the claim but are not seated at the computability table; hypercomputation researchers are present but marginal.
% DISAPPEARANCE_RATIONALE: If the thesis stopped functioning as a shared standard overnight, computability theory's model comparison would fragment into model-relative claims; hypercomputation and exact-analog programs would become mainstream research lines; complexity-based cryptography's hardness assumptions would be openly in question; and the quantum-computing narrative would lose its 'most powerful physical computer' frame. The mathematics would survive, but the coordination of what counts as a computer would have to be rebuilt.
% FOUNDING_PROBLEM: How to make 'effectively computable' precise for all possible physical devices, and whether the universe's physics imposes a limit at the Turing boundary.
% FOUNDING_PROBLEM_CORROBORATION: Computability theorists attest the mathematical core (equivalent formalisms); physicists attest that the empirical question is open (no quantum-gravity computation experiment exists); philosophers of physics attest the Malament-Hogarth tension within general relativity. No beneficiary attests that the empirical question is settled.
narrative_ontology:disappearance_verdict(church_turing_thesis__physical_claim_reading, world_rearranges).
narrative_ontology:founding_problem_status(church_turing_thesis__physical_claim_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(church_turing_thesis__physical_claim_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(church_turing_thesis__physical_claim_reading, 'none', 1).
narrative_ontology:epsilon_provenance(church_turing_thesis__physical_claim_reading, 0.42, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(church_turing_thesis__physical_claim_reading_tests).
:- end_tests(church_turing_thesis__physical_claim_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Claimed type is tangled_rope: the thesis does genuine coordination work (a single scale for comparing computational models) while the same structure allocates costs asymmetrically (hypercomputation and exact-analog programs must clear a higher burden of proof and receive less funding and prestige). Extractiveness is moderate (0.42) rather than high because the coordination benefit is real and widespread and no concentrated party captures rents from it; suppression (0.40) is exercised through refereeing, curriculum, and the requirement that a proposed model be redescribed as Turing-simulable. Theater (0.22) is low but rising: the thesis is increasingly invoked ritually as a dismissal rather than argued. Accessibility collapse (0.50) is middling: alternatives remain conceivable but are hard to pursue; resistance (0.35) comes from hypercomputation, exact-analog, and relativistic-computation programs.
 *
 * PERSPECTIVAL GAP:
 *   From the computability-theory seat, the thesis is a hard-won clarification that made the field possible; from the hypercomputation seat, the same structure is a gate that converts an open empirical question into a settled premise, with the burden of proof running one way only. The cryptography seat experiences it as a background guarantee it never has to defend. The engine should compute these seats differently from the same structural data; the authored claim does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   The computability-theory community sets and administers the standard and also benefits from its stability (low d, beneficiary side). The cryptography sector collects a guarantee without administering anything (low d). Hypercomputation researchers and analog-computation theorists pay: their programs are discounted, their models must be redescribed, their funding is thin (high d, target side). Relativistic computation theorists are excluded rather than paying directly: their results are not admitted into the conversation that would use them. The philosophy of computation seat is analytical, neither collecting nor paying.
 *
 * MANDATROPHY ANALYSIS:
 *   The thesis's mandate has not atrophied: it still does the work it was built for, coordinating a notion of computability across models. The piton mislabel is the risk here: because the thesis is often invoked ritually, one might read it as a degraded constraint maintained only by theater. The theater ratio (0.22) does not support that: functional use in complexity theory, cryptography, and quantum computing is ongoing. Conversely, the snare mislabel would treat the coordination as pure cover, but the shared standard is real and its benefits are not captured by one seat. The tangled_rope reading keeps both facts: real coordination and real asymmetric costs.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_contest_physical_claim,
    'Is the Church-Turing thesis an empirical claim about the universe, a stipulative definition of effective computability, or a boundary of knowability?',
    'No resolution from within a single reading: the physical_claim_reading counts a hypercomputational physical process as falsification, the mathematical_definition_reading counts it as a different notion of computability, and the epistemological_boundary_reading counts it as a revision of what is knowable. The disagreement is located at the thesis''s truth-aptness, so it is resolved (if at all) by fixing what ''the Church-Turing thesis'' is to mean, not by evidence.',
    'If the definitional reading is correct, this constraint''s extractiveness describes a social fact about research norms rather than a physical limit; if the physical reading is correct, the constraint is a candidate mountain of physics whose empirical status is open.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_contest_physical_claim, conceptual, 'Committer structure: this is one reading of kernel church_turing_thesis (physical_claim_reading); sibling readings are mathematical_definition_reading and epistemological_boundary_reading.').

omega_variable(
    empirical_testability_of_physical_ct,
    'Is the physical Church-Turing thesis empirically testable, and what evidence would count for or against it?',
    'A theory of quantum gravity with experimental access to Planck-scale causal structure, or a demonstrated physical process that decides a non-Turing-computable set.',
    'If untestable in principle, this reading collapses toward the epistemological_boundary_reading; if testable and false, the constraint becomes a scaffold for new physics rather than a limit.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(empirical_testability_of_physical_ct, empirical, 'Whether the physical claim admits of evidence at all.').

omega_variable(
    malament_hogarth_realizability,
    'Do Malament-Hogarth spacetimes, in which an observer completes infinitely many steps and reads the result at a finite point, constitute a physical process that computes beyond the Turing limit?',
    'Analysis of physical realizability of the required causal structure (whether such spacetimes can be constructed with finite resources or arise from reasonable matter sources), plus a decision on whether idealized solutions of general relativity count as ''physical processes''.',
    'If yes, the physical claim is false as a statement about general relativity and the constraint''s discounting of relativistic computation results is extraction; if no, those results are merely a boundary case and the thesis survives as a physical conjecture.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(malament_hogarth_realizability, empirical, 'Whether relativistic hypercomputation models count as physical processes.').

omega_variable(
    victim_set_boundary_quantum_supremacy,
    'Are quantum supremacy claims victims of the thesis or beneficiaries of it?',
    'Analysis of whether quantum circuit models exceed the Turing bound (they do not: quantum circuits are Turing-simulable) and of how the thesis frames ''supremacy'' claims.',
    'If they exceeded the bound, the quantum-computing seat would move from beneficiary to target and the victim set would grow; since they do not, that seat remains a beneficiary of the Turing frame.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(victim_set_boundary_quantum_supremacy, conceptual, 'Where the quantum-computing seat sits relative to the thesis.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(church_turing_thesis__physical_claim_reading, 0, 90).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(chur_tr_t0, church_turing_thesis__physical_claim_reading, theater_ratio, 0, 0.08).
narrative_ontology:measurement(chur_tr_t15, church_turing_thesis__physical_claim_reading, theater_ratio, 15, 0.1).
narrative_ontology:measurement(chur_tr_t30, church_turing_thesis__physical_claim_reading, theater_ratio, 30, 0.13).
narrative_ontology:measurement(chur_tr_t45, church_turing_thesis__physical_claim_reading, theater_ratio, 45, 0.15).
narrative_ontology:measurement(chur_tr_t60, church_turing_thesis__physical_claim_reading, theater_ratio, 60, 0.18).
narrative_ontology:measurement(chur_tr_t75, church_turing_thesis__physical_claim_reading, theater_ratio, 75, 0.2).
narrative_ontology:measurement(chur_tr_t90, church_turing_thesis__physical_claim_reading, theater_ratio, 90, 0.22).

% Extraction over time
narrative_ontology:measurement(chur_be_t0, church_turing_thesis__physical_claim_reading, base_extractiveness, 0, 0.22).
narrative_ontology:measurement(chur_be_t15, church_turing_thesis__physical_claim_reading, base_extractiveness, 15, 0.26).
narrative_ontology:measurement(chur_be_t30, church_turing_thesis__physical_claim_reading, base_extractiveness, 30, 0.3).
narrative_ontology:measurement(chur_be_t45, church_turing_thesis__physical_claim_reading, base_extractiveness, 45, 0.33).
narrative_ontology:measurement(chur_be_t60, church_turing_thesis__physical_claim_reading, base_extractiveness, 60, 0.36).
narrative_ontology:measurement(chur_be_t75, church_turing_thesis__physical_claim_reading, base_extractiveness, 75, 0.39).
narrative_ontology:measurement(chur_be_t90, church_turing_thesis__physical_claim_reading, base_extractiveness, 90, 0.42).

% Suppression requirement over time
narrative_ontology:measurement(chur_su_t0, church_turing_thesis__physical_claim_reading, suppression_requirement, 0, 0.12).
narrative_ontology:measurement(chur_su_t15, church_turing_thesis__physical_claim_reading, suppression_requirement, 15, 0.2).
narrative_ontology:measurement(chur_su_t30, church_turing_thesis__physical_claim_reading, suppression_requirement, 30, 0.28).
narrative_ontology:measurement(chur_su_t45, church_turing_thesis__physical_claim_reading, suppression_requirement, 45, 0.35).
narrative_ontology:measurement(chur_su_t60, church_turing_thesis__physical_claim_reading, suppression_requirement, 60, 0.4).
narrative_ontology:measurement(chur_su_t75, church_turing_thesis__physical_claim_reading, suppression_requirement, 75, 0.42).
narrative_ontology:measurement(chur_su_t90, church_turing_thesis__physical_claim_reading, suppression_requirement, 90, 0.4).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(church_turing_thesis__physical_claim_reading, information_standard).
narrative_ontology:affects_constraint(church_turing_thesis__physical_claim_reading, church_turing_thesis__mathematical_definition_reading).
narrative_ontology:affects_constraint(church_turing_thesis__physical_claim_reading, church_turing_thesis__epistemological_boundary_reading).

% DUAL FORMULATION NOTE:
% The three readings share the kernel church_turing_thesis but instantiate structurally distinct constraints: this reading treats the thesis as an empirical physical claim (moderate, contestable extractiveness), the definitional reading makes it true by convention (near-zero extractiveness), and the epistemic reading locates it at the boundary of knowability. Each has its own extractiveness, beneficiary/victim structure, and classification; they are linked, not merged.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
