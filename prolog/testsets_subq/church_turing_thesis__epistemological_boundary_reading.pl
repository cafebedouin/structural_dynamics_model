% ============================================================================
% CONSTRAINT STORY: church_turing_thesis__epistemological_boundary_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_church_turing_thesis__epistemological_boundary_reading, []).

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
 *   constraint_id: church_turing_thesis__epistemological_boundary_reading
 *   human_readable: Church-Turing Thesis as the Epistemic Boundary of Effective Computability
 *   domain: philosophy/mathematics/foundations_of_computation
 *
 * SUMMARY:
 *   The Church-Turing thesis operates here as a methodological boundary
 *   rather than a theorem: a function counts as computable when a
 *   Turing-machine procedure, or an equivalent formal derivation, witnesses
 *   it, and physical possibility is declared irrelevant to that judgment. The
 *   boundary has no formal statement and no single adjudicating text; it is
 *   administered through refereeing, textbook canon, curriculum, and the
 *   proof obligations of formal verification. Its coordination payoff is
 *   genuine - Turing machines, the lambda calculus, recursive functions, and
 *   register machines define the same function class, so 'algorithm' has a
 *   model-independent meaning - and so is its exclusionary payoff:
 *   super-Turing claims and computability results resting on non-constructive
 *   existence proofs are not refuted but reclassified as non-standard
 *   computation, physics, or incomplete. Extraction is low-to-moderate: no
 *   coercion, but credit, publication, and the authority to adjudicate flow
 *   to the community that maintains the criterion.
 *
 * KEY AGENTS:
 *   - recursion_theory_establishment: agenda setter (institutional/arbitrage) - administers the boundary, decides which presentations count as computability results
 *   - algorithmic_complexity_community: primary beneficiary (organized/mobile) - inherits a well-defined function class to measure resources over
 *   - formal_verification_community: secondary beneficiary (organized/mobile) - makes the boundary operational by machine-checking witness constructions
 *   - hypercomputation_researchers: primary target (moderate/constrained) - their super-Turing models are reclassified rather than refuted
 *   - non_constructive_mathematicians: target (moderate/constrained) - existence-proof computability results are held incomplete until a witness is exhibited
 *   - physics_of_computation_community: excluded seat (organized/constrained) - argues physical realizability bears on the notion, with no seat where it is settled
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(church_turing_thesis__epistemological_boundary_reading, 0.35).
domain_priors:suppression_score(church_turing_thesis__epistemological_boundary_reading, 0.38).
domain_priors:theater_ratio(church_turing_thesis__epistemological_boundary_reading, 0.32).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(church_turing_thesis__epistemological_boundary_reading, extractiveness, 0.35).
narrative_ontology:constraint_metric(church_turing_thesis__epistemological_boundary_reading, suppression_requirement, 0.38).
narrative_ontology:constraint_metric(church_turing_thesis__epistemological_boundary_reading, theater_ratio, 0.32).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(church_turing_thesis__epistemological_boundary_reading, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(church_turing_thesis__epistemological_boundary_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(church_turing_thesis__epistemological_boundary_reading, tangled_rope).
narrative_ontology:human_readable(church_turing_thesis__epistemological_boundary_reading, "Church-Turing Thesis as the Epistemic Boundary of Effective Computability").
narrative_ontology:topic_domain(church_turing_thesis__epistemological_boundary_reading, "philosophy/mathematics/foundations_of_computation").

domain_priors:requires_active_enforcement(church_turing_thesis__epistemological_boundary_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(church_turing_thesis__epistemological_boundary_reading, 'eb9cd0b1-6dec-44ed-8e36-da257662facf').
narrative_ontology:cs_kernel_codification('eb9cd0b1-6dec-44ed-8e36-da257662facf', distributed).
narrative_ontology:cs_authority_grounding('eb9cd0b1-6dec-44ed-8e36-da257662facf', expertise).
narrative_ontology:cs_interpretation_layer_present('eb9cd0b1-6dec-44ed-8e36-da257662facf').
narrative_ontology:cs_reading_relation('eb9cd0b1-6dec-44ed-8e36-da257662facf', church_turing_thesis__mathematical_definition_reading, influences).
narrative_ontology:cs_reading_relation('eb9cd0b1-6dec-44ed-8e36-da257662facf', church_turing_thesis__physical_claim_reading, coexists_with).
narrative_ontology:cs_axiom('eb9cd0b1-6dec-44ed-8e36-da257662facf', foundational, provability_is_the_criterion_of_effective_computability).
narrative_ontology:cs_axiom_status(provability_is_the_criterion_of_effective_computability, holdable).
narrative_ontology:cs_axiom_grounding('eb9cd0b1-6dec-44ed-8e36-da257662facf', provability_is_the_criterion_of_effective_computability, conventional).
narrative_ontology:cs_axiom('eb9cd0b1-6dec-44ed-8e36-da257662facf', foundational, physical_realizability_is_not_a_computability_witness).
narrative_ontology:cs_axiom_status(physical_realizability_is_not_a_computability_witness, holdable).
narrative_ontology:cs_axiom_grounding('eb9cd0b1-6dec-44ed-8e36-da257662facf', physical_realizability_is_not_a_computability_witness, instrumental).
narrative_ontology:cs_reference_frame('eb9cd0b1-6dec-44ed-8e36-da257662facf', proof_witness_standard_for_effectivity).
narrative_ontology:cs_drift_state('eb9cd0b1-6dec-44ed-8e36-da257662facf', contemporary_physical_computation_era, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('eb9cd0b1-6dec-44ed-8e36-da257662facf', '').
narrative_ontology:cs_kernel_id(church_turing_thesis__epistemological_boundary_reading, church_turing_thesis).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(church_turing_thesis__epistemological_boundary_reading, recursion_theory_establishment).
narrative_ontology:constraint_beneficiary(church_turing_thesis__epistemological_boundary_reading, algorithmic_complexity_community).
narrative_ontology:constraint_beneficiary(church_turing_thesis__epistemological_boundary_reading, formal_verification_community).
narrative_ontology:constraint_victim(church_turing_thesis__epistemological_boundary_reading, hypercomputation_researchers).
narrative_ontology:constraint_victim(church_turing_thesis__epistemological_boundary_reading, non_constructive_mathematicians).
narrative_ontology:constraint_vindicates(church_turing_thesis__epistemological_boundary_reading, effective_computability_model_invariance).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the boundary through refereeing, textbook canon, curriculum, and the equivalence proofs among models. Decides which presentations count as computability results and which are reclassified as physics, philosophy, or non-standard computation. It can revise the canon at low cost to itself, having already absorbed the equivalence theorems once, which is why its position is optionality rather than entrapment.
narrative_ontology:constraint_stakeholder(church_turing_thesis__epistemological_boundary_reading, recursion_theory_establishment, agenda_setter,
    institutional, generational, arbitrage, global).

% Inherits a well-defined function class to measure time and space over. Its results presuppose the boundary without ever arguing for it; if the boundary moved, the corpus would need restatement. Individual researchers are mobile across subfields, but the community's object of study is not.
narrative_ontology:constraint_stakeholder(church_turing_thesis__epistemological_boundary_reading, algorithmic_complexity_community, beneficiary,
    organized, biographical, mobile, global).

% Makes the boundary operational: a computability claim inside a proof assistant is a machine-checked construction of a Turing-equivalent procedure. Benefits from the boundary being sharp, since sharpness is what makes formalization possible, and bears the cost of formalizing any excluded claim someone wants admitted.
narrative_ontology:constraint_stakeholder(church_turing_thesis__epistemological_boundary_reading, formal_verification_community, beneficiary,
    organized, biographical, mobile, global).

% Produce models - analog networks, infinite-time machines, relativistic computers, trial-and-error learners - that compute functions outside the Turing class. Their work is publishable but is not counted as a computability result; it is reclassified as non-standard computation or as physics. Exit means relabelling the work as something other than computability, which is available but forfeits the claim they wanted to make.
narrative_ontology:constraint_stakeholder(church_turing_thesis__epistemological_boundary_reading, hypercomputation_researchers, payer,
    moderate, biographical, constrained, global).

% Establish computability by classical existence arguments - compactness, choice, case distinction on an undecidable predicate - and are asked for an explicit witness before the result enters the canon. Their results are not refuted; they are held incomplete. Exit is to re-prove constructively, which is often possible, sometimes not, and always costs the original argument its generality.
narrative_ontology:constraint_stakeholder(church_turing_thesis__epistemological_boundary_reading, non_constructive_mathematicians, payer,
    moderate, biographical, constrained, global).

% Argues that what physical systems can compute bears on what 'computable' should mean. Has no seat in the venues that settle the notion; its arguments are classified as being about physics rather than about computability. It would object that the boundary is drawn by stipulation and then defended as though it had been discovered.
narrative_ontology:constraint_stakeholder(church_turing_thesis__epistemological_boundary_reading, physics_of_computation_community, excluded,
    organized, generational, constrained, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(church_turing_thesis__epistemological_boundary_reading, recursion_theory_establishment).
narrative_ontology:fixing_cost_class(church_turing_thesis__epistemological_boundary_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides one model-independent criterion of an effective procedure. Because Turing machines, the lambda calculus, recursive functions, register machines, and Markov algorithms all define the same function class, a result proved in any of them is a result about all of them; the criterion is what makes 'algorithm' a public, checkable object rather than a formalism-relative one.
% TRANSFER_FUNCTION: Moves epistemic authority and the credit that follows it: from a claimed physical realization or a non-constructive existence proof to an exhibited formal witness, and the publication, funding, and disciplinary standing that come with being counted as a computability result - from the excluded programs to the community that administers the criterion.
% ABSENT_VOICES: Analog-device engineers and physicists of computation who claim super-Turing power, and mathematicians who establish computability by classical existence arguments, are not seated where the notion is settled. They would argue that the boundary is a stipulation defended by referees rather than a proved limit, and that 'non-standard' is a label applied after the decision rather than a finding. Their absence is structural: the venues that settle what 'computable' means are the venues their claims would have to be admitted by.
% DISAPPEARANCE_RATIONALE: Without the boundary the equivalence class of 'effective procedure' fragments: computability results would need per-model restatement, complexity theory would lose the object it measures resources over, and super-Turing claims would compete on equal footing with Turing-machine results instead of being reclassified in advance. Textbooks, curricula, refereeing standards, and the proof obligations of formal verification would all have to be rebuilt around a new criterion.
% FOUNDING_PROBLEM: By the mid-1930s several independent formalizations of effective calculability existed - recursive functions, lambda-definability, Turing machines - with no argument that they captured the same pre-formal notion, and no criterion at all for when a mathematical claim establishes that something is computable.
% FOUNDING_PROBLEM_CORROBORATION: The equivalence theorems corroborate the mathematical core from outside any single formalism, and Turing's 1936 analysis of a human computer corroborates the identification's motivation. Whether the founding problem is still live is contested: the recursion-theory establishment attests it is settled for practice, while the philosophy-of-computation and hypercomputation literatures, outside the benefiting set, attest that the pre-formal notion is still open and that the boundary now does administrative rather than justificatory work.
narrative_ontology:disappearance_verdict(church_turing_thesis__epistemological_boundary_reading, world_rearranges).
narrative_ontology:founding_problem_status(church_turing_thesis__epistemological_boundary_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(church_turing_thesis__epistemological_boundary_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(church_turing_thesis__epistemological_boundary_reading, 'none', 1).
narrative_ontology:epsilon_provenance(church_turing_thesis__epistemological_boundary_reading, 0.35, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(church_turing_thesis__epistemological_boundary_reading_tests).
:- end_tests(church_turing_thesis__epistemological_boundary_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate (0.35) because the boundary does no coercion and delivers a real coordination good, yet it routes credit and authority away from claims it declines to count. Suppression is moderate (0.38) and rises over the interval as the criterion is baked into curriculum, refereeing, and tooling rather than argued case by case. Theater is moderate (0.32): part of the boundary's maintenance is ritual restatement of the thesis as settled in textbooks while the live questions - proof-relativity, physical realizability - are handled elsewhere. Accessibility collapse (0.60) is partial: inside the formal framework there is effectively no alternative, but outside it alternatives remain visible and studiable. Resistance (0.45) comes from the excluded programs, which can publish but cannot enter the canon. All three series run on one shared grid (0, 15, 30, 45, 60, 75, 90 years from 1936) so every metric is authored at every examined point; suppression flattens at the end because hypercomputation acquired its own venues without acquiring authority over the notion.
 *
 * PERSPECTIVAL GAP:
 *   From the agenda setter's seat the boundary is a solved foundational problem administered competently: the equivalence theorems are proved, the notion is stable, and boundary disputes are handled by classifying them as other fields. From the payer seats the same structure is a gate that decides in advance that their claims are not computability claims, with the decision made by the parties whose authority depends on the boundary holding. The engine computes this divergence from role, power, and exit data; the authored claim does not adjudicate it.
 *
 * DIRECTIONALITY LOGIC:
 *   The establishment and the two canon-using communities are beneficiaries: they inherit a sharp, model-independent notion and the authority to apply it, so their directionality sits near the beneficiary end. Hypercomputation researchers and non-constructive provers are targets: they carry the cost of the boundary in reclassified work and forced re-proof, have constrained exit (relabel or re-prove), and hold no leverage over the criterion, so their directionality sits near the target end. The physics-of-computation community is excluded rather than targeted or coordinated - its exclusion is one of the things the boundary maintains - which places it between target and observer.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem had two halves: a mathematical half (do the formalizations agree?) and a justificatory half (do they capture effective calculability?). The mathematical half is dead - the equivalence theorems settled it. The justificatory half is not, and the boundary's administration now substitutes classification for argument: super-Turing claims are labelled non-standard, non-constructive proofs are labelled incomplete. Reading this as pure extraction would mislabel a genuinely useful coordination standard as a snare; reading it as pure coordination would miss that the classification decisions are made by the parties they benefit. Tangled rope records both: real coordination, real asymmetric cost, active enforcement.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement between readings of the Church-Turing thesis located: in the status of the thesis (stipulation, epistemic boundary, or empirical claim about physics), or in its mathematical content?',
    'Run a single test case - a claimed super-Turing computation - through each reading and observe whether the readings disagree about whether the claim is a computability claim at all (structural disagreement) or only about how to describe the same settled practice (verbal disagreement).',
    'If structural, the readings instantiate different constraints with different beneficiary/victim sets and different epsilon and must be kept as separate stories; if verbal, one constraint is being described three ways and only the description changes.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Committer structure: this story is the epistemological_boundary_reading of the church_turing_thesis kernel; siblings mathematical_definition_reading and physical_claim_reading locate the thesis''s content elsewhere, and the disagreement sits at the question of what makes a computability claim legitimate.').

omega_variable(
    provability_relativity,
    'Is ''provably computable'' well-defined independently of a formal system? For any effective axiom system there are Turing-computable functions whose computability is not provable in it, so the equation ''provably computable = Turing computable'' holds only under an idealized notion of proof.',
    'Proof-theoretic comparison: characterize the provably total computable functions of PA, HA, and stronger systems and compare each with the Turing-computable functions.',
    'If the equation fails for every formal system, the boundary is normative (what the community will accept as a proof) rather than descriptive (what is provable), which shifts the constraint toward the agenda setter''s authority and raises the cost borne by excluded provers.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(provability_relativity, conceptual, 'Whether ''provably computable'' is system-relative, and what that does to the reading.').

omega_variable(
    non_constructive_claims_genuinely_excluded,
    'Are non-constructive computability claims actually excluded by the boundary, or are they routinely accommodated by extracting a witness from a classical existence proof after the fact?',
    'Survey whether classical existence proofs of computability have entered the canon without an explicit algorithm, and how they were classified when they did.',
    'If they are accommodated, the victim set shrinks and the constraint approaches pure coordination; if they are systematically re-proved constructively, the exclusion is real and the extraction measurable.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(non_constructive_claims_genuinely_excluded, empirical, 'Whether the non-constructive victim class is real or nominal.').

omega_variable(
    exclusion_necessity_vs_rent,
    'Is excluding super-Turing claims a necessary condition for having any formal notion of computability, or a boundary maintained because the administering community''s authority depends on it?',
    'Compare fields that admit extended notions as clearly labelled extensions (alpha-recursion, infinite-time Turing machines, trial-and-error computability) while reserving ''computable'' for the Turing class. If extension-by-labelling works without exclusion, the boundary is not necessary.',
    'If necessary, the measured extraction is the price of the coordination and the constraint is rope-like; if not, the boundary protects the establishment''s authority and the constraint is snare-like.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(exclusion_necessity_vs_rent, conceptual, 'Whether the methodological exclusion is a coordination cost or a rent.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(church_turing_thesis__epistemological_boundary_reading, 0, 90).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(chur_tr_t0, church_turing_thesis__epistemological_boundary_reading, theater_ratio, 0, 0.1).
narrative_ontology:measurement(chur_tr_t15, church_turing_thesis__epistemological_boundary_reading, theater_ratio, 15, 0.12).
narrative_ontology:measurement(chur_tr_t30, church_turing_thesis__epistemological_boundary_reading, theater_ratio, 30, 0.18).
narrative_ontology:measurement(chur_tr_t45, church_turing_thesis__epistemological_boundary_reading, theater_ratio, 45, 0.24).
narrative_ontology:measurement(chur_tr_t60, church_turing_thesis__epistemological_boundary_reading, theater_ratio, 60, 0.28).
narrative_ontology:measurement(chur_tr_t75, church_turing_thesis__epistemological_boundary_reading, theater_ratio, 75, 0.3).
narrative_ontology:measurement(chur_tr_t90, church_turing_thesis__epistemological_boundary_reading, theater_ratio, 90, 0.32).

% Extraction over time
narrative_ontology:measurement(chur_be_t0, church_turing_thesis__epistemological_boundary_reading, base_extractiveness, 0, 0.15).
narrative_ontology:measurement(chur_be_t15, church_turing_thesis__epistemological_boundary_reading, base_extractiveness, 15, 0.18).
narrative_ontology:measurement(chur_be_t30, church_turing_thesis__epistemological_boundary_reading, base_extractiveness, 30, 0.22).
narrative_ontology:measurement(chur_be_t45, church_turing_thesis__epistemological_boundary_reading, base_extractiveness, 45, 0.26).
narrative_ontology:measurement(chur_be_t60, church_turing_thesis__epistemological_boundary_reading, base_extractiveness, 60, 0.3).
narrative_ontology:measurement(chur_be_t75, church_turing_thesis__epistemological_boundary_reading, base_extractiveness, 75, 0.33).
narrative_ontology:measurement(chur_be_t90, church_turing_thesis__epistemological_boundary_reading, base_extractiveness, 90, 0.35).

% Suppression requirement over time
narrative_ontology:measurement(chur_su_t0, church_turing_thesis__epistemological_boundary_reading, suppression_requirement, 0, 0.2).
narrative_ontology:measurement(chur_su_t15, church_turing_thesis__epistemological_boundary_reading, suppression_requirement, 15, 0.24).
narrative_ontology:measurement(chur_su_t30, church_turing_thesis__epistemological_boundary_reading, suppression_requirement, 30, 0.3).
narrative_ontology:measurement(chur_su_t45, church_turing_thesis__epistemological_boundary_reading, suppression_requirement, 45, 0.34).
narrative_ontology:measurement(chur_su_t60, church_turing_thesis__epistemological_boundary_reading, suppression_requirement, 60, 0.37).
narrative_ontology:measurement(chur_su_t75, church_turing_thesis__epistemological_boundary_reading, suppression_requirement, 75, 0.38).
narrative_ontology:measurement(chur_su_t90, church_turing_thesis__epistemological_boundary_reading, suppression_requirement, 90, 0.38).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(church_turing_thesis__epistemological_boundary_reading, information_standard).
narrative_ontology:affects_constraint(church_turing_thesis__epistemological_boundary_reading, church_turing_thesis__mathematical_definition_reading).
narrative_ontology:affects_constraint(church_turing_thesis__epistemological_boundary_reading, church_turing_thesis__physical_claim_reading).

% DUAL FORMULATION NOTE:
% Constraint family for the church_turing_thesis kernel: the definitional reading (thesis as stipulation), the epistemological boundary reading (this story: thesis as criterion of provable computability), and the physical claim reading (thesis as empirical constraint on physical computation). The stories share a referent but differ in what the thesis is asserted to be about, and epsilon differs across them because the extraction borne by excluded claims differs across the three.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
