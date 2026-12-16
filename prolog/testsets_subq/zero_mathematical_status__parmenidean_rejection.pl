% ============================================================================
% CONSTRAINT STORY: zero_mathematical_status__parmenidean_rejection
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_zero_mathematical_status__parmenidean_rejection, []).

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
 *   constraint_id: zero_mathematical_status__parmenidean_rejection
 *   human_readable: Parmenidean rejection of zero as a number
 *   domain: history_of_mathematics/philosophy_of_mathematics
 *
 * SUMMARY:
 *   This is the parmenidean_rejection reading of the zero_mathematical_status
 *   kernel: nothing cannot exist, so a numeral for nothing cannot name a
 *   number. The reading runs from Parmenides' argument that what-is-not
 *   cannot be thought, through Euclid's definition of number as a multitude
 *   of units and the Aristotelian rejection of the void, through the
 *   scholastic curriculum that administered it, to its mathematical defeat by
 *   Indian zero arithmetic and the set-theoretic construction of zero as the
 *   empty set. It is one reading only: the placeholder_reading (zero as
 *   notation) and the number_reading (zero as a number with rules) are
 *   separate constraints in the same family, linked through
 *   network.affects_constraints. Interval units are centuries from Parmenides
 *   (t=0 is about 500 BCE); base_properties record the mature-enforcement
 *   state at t=16 (about 1100 CE) and the measurement series records the rise
 *   and collapse around it.
 *
 * KEY AGENTS:
 *   - eleatic_ontologists: agenda setter (organized/identity_locked) - administers the ontological exclusion
 *   - pythagorean_number_theorists: primary beneficiary (organized/constrained) - the framework the exclusion preserves
 *   - greek_geometers: beneficiary (organized/mobile) - magnitudes-only mathematics
 *   - hellenistic_astronomers: target (moderate/constrained) - bears the placeholder cost
 *   - merchant_accountants: target (moderate/constrained) - bears the ledger cost
 *   - european_algorists: target (moderate/constrained) - bears the adoption cost
 *   - indian_algebraists: excluded (organized/mobile) - already have zero arithmetic, outside the conversation
 *   - medieval_scholastic_authorities: agenda setter (institutional/constrained) - administers the curriculum
 *   - historians_of_mathematics: analytical observer (analytical/analytical)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(zero_mathematical_status__parmenidean_rejection, 0.65).
domain_priors:suppression_score(zero_mathematical_status__parmenidean_rejection, 0.55).
domain_priors:theater_ratio(zero_mathematical_status__parmenidean_rejection, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(zero_mathematical_status__parmenidean_rejection, extractiveness, 0.65).
narrative_ontology:constraint_metric(zero_mathematical_status__parmenidean_rejection, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(zero_mathematical_status__parmenidean_rejection, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(zero_mathematical_status__parmenidean_rejection, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(zero_mathematical_status__parmenidean_rejection, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(zero_mathematical_status__parmenidean_rejection, tangled_rope).
narrative_ontology:human_readable(zero_mathematical_status__parmenidean_rejection, "Parmenidean rejection of zero as a number").
narrative_ontology:topic_domain(zero_mathematical_status__parmenidean_rejection, "history_of_mathematics/philosophy_of_mathematics").

domain_priors:requires_active_enforcement(zero_mathematical_status__parmenidean_rejection).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(zero_mathematical_status__parmenidean_rejection, '1c18f221-e020-4376-b504-c2471896992f').
narrative_ontology:cs_kernel_codification('1c18f221-e020-4376-b504-c2471896992f', fixed_text).
narrative_ontology:cs_authority_grounding('1c18f221-e020-4376-b504-c2471896992f', lineage).
narrative_ontology:cs_interpretation_layer_present('1c18f221-e020-4376-b504-c2471896992f').
narrative_ontology:cs_reading_relation('1c18f221-e020-4376-b504-c2471896992f', zero_mathematical_status__number_reading, forecloses).
narrative_ontology:cs_reading_relation('1c18f221-e020-4376-b504-c2471896992f', zero_mathematical_status__placeholder_reading, coexists_with).
narrative_ontology:cs_axiom('1c18f221-e020-4376-b504-c2471896992f', foundational, nonbeing_cannot_be).
narrative_ontology:cs_axiom_status(nonbeing_cannot_be, holdable).
narrative_ontology:cs_axiom_grounding('1c18f221-e020-4376-b504-c2471896992f', nonbeing_cannot_be, empirically_contingent).
narrative_ontology:cs_axiom('1c18f221-e020-4376-b504-c2471896992f', secondary, number_is_multitude_of_units).
narrative_ontology:cs_axiom_status(number_is_multitude_of_units, holdable).
narrative_ontology:cs_axiom_grounding('1c18f221-e020-4376-b504-c2471896992f', number_is_multitude_of_units, conventional).
narrative_ontology:cs_reference_frame('1c18f221-e020-4376-b504-c2471896992f', unit_multitude_ontology).
narrative_ontology:cs_drift_state('1c18f221-e020-4376-b504-c2471896992f', post_set_theoretic_era, gap(axiom_overriding, severe, true)).
narrative_ontology:cs_created_at('1c18f221-e020-4376-b504-c2471896992f', '').
narrative_ontology:cs_kernel_id(zero_mathematical_status__parmenidean_rejection, zero_mathematical_status).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(zero_mathematical_status__parmenidean_rejection, pythagorean_number_theorists).
narrative_ontology:constraint_beneficiary(zero_mathematical_status__parmenidean_rejection, greek_geometers).
narrative_ontology:constraint_victim(zero_mathematical_status__parmenidean_rejection, hellenistic_astronomers).
narrative_ontology:constraint_victim(zero_mathematical_status__parmenidean_rejection, merchant_accountants).
narrative_ontology:constraint_victim(zero_mathematical_status__parmenidean_rejection, european_algorists).
narrative_ontology:constraint_vindicates(zero_mathematical_status__parmenidean_rejection, ex_nihilo_nihil_fit).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Argue from Parmenides' poem that what-is is and what-is-not cannot be thought or named; on this account a numeral for nothing would name what cannot be, so zero is excluded from the domain of number. The doctrine is the school's identity: a member who admitted non-being would cease to be Eleatic.
narrative_ontology:constraint_stakeholder(zero_mathematical_status__parmenidean_rejection, eleatic_ontologists, agenda_setter,
    organized, generational, identity_locked, regional).

% Hold that number is a multitude of units and that ratio and harmony are the substance of the cosmos; zero, having no unit to be a multitude of, would dissolve the distinction between number and nothing. The prohibition keeps their ontology canonical, and they bear none of the computational costs it imposes.
narrative_ontology:constraint_stakeholder(zero_mathematical_status__parmenidean_rejection, pythagorean_number_theorists, beneficiary,
    organized, generational, constrained, regional).

% Work in magnitudes and proportions, where every ratio is a ratio of positive magnitudes and the theory of proportion is closed without zero. The exclusion costs them little and keeps the magnitudes-only framework consistent; they can move to other frameworks but have no reason to.
narrative_ontology:constraint_stakeholder(zero_mathematical_status__parmenidean_rejection, greek_geometers, beneficiary,
    organized, civilizational, mobile, continental).

% Compute ephemerides in sexagesimal place-value tables where empty positions occur constantly; they may mark an empty place (Ptolemy's omicron) but may not treat it as a number, so the mark stays notation and never enters arithmetic. The cost is permanent circumlocution in calculation.
narrative_ontology:constraint_stakeholder(zero_mathematical_status__parmenidean_rejection, hellenistic_astronomers, payer,
    moderate, biographical, constrained, continental).

% Balance ledgers with surpluses and deficits but no zero numeral: they use the abacus, counting boards, or Roman numerals and written-out amounts. The empty place that positional arithmetic would make routine must be written around, so the cost is paid in slower and more error-prone accounting.
narrative_ontology:constraint_stakeholder(zero_mathematical_status__parmenidean_rejection, merchant_accountants, payer,
    moderate, biographical, constrained, regional).

% Advocate the Indian-Arabic numerals and the zero that makes them work (Fibonacci's Liber Abaci, the algorist schools). They face curricular resistance, guild bookkeeping rules, and the charge of trafficking in nothing; adoption is slow and they bear the cost of arguing for a numeral the dominant ontology rejects.
narrative_ontology:constraint_stakeholder(zero_mathematical_status__parmenidean_rejection, european_algorists, payer,
    moderate, biographical, constrained, regional).

% Already operate with zero as a number and give it arithmetic rules (Brahmagupta, 628 CE: a+0=a, a-0=a, a multiplied by 0 is 0, plus rules for negatives). They are outside the Greek-Latin conversation, so their rules are not admitted into the European curriculum for centuries: they would contest the exclusion but are not in the room where it is administered.
narrative_ontology:constraint_stakeholder(zero_mathematical_status__parmenidean_rejection, indian_algebraists, excluded,
    organized, generational, mobile, regional).

% Administer the university curriculum and the Aristotelian ontology of number and magnitude; they transmit the doctrine, license what may be taught, and absorb the practical need for place-holding by treating it as mere notation. Their authority is tied to the framework's stability.
narrative_ontology:constraint_stakeholder(zero_mathematical_status__parmenidean_rejection, medieval_scholastic_authorities, agenda_setter,
    institutional, generational, constrained, continental).

% Reconstruct the constraint from fragments, definitions, table notations, and transmission records; they can compare the Greek, Indian, and European trajectories and see the exclusion's costs and its coordination function at once.
narrative_ontology:constraint_stakeholder(zero_mathematical_status__parmenidean_rejection, historians_of_mathematics, observer,
    analytical, civilizational, analytical, global).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a single account of number and magnitude in which every number is a multitude of units and every ratio a ratio of positives, so that arithmetic, proportion theory, and geometry share one ontology without admitting the void.
% TRANSFER_FUNCTION: Blocks the transfer of the concept of nothing into the number domain; the cost of computing without zero falls on astronomers, accountants, and algorists, while the stability of the unit-multitude framework accrues to the number-theoretic and scholastic traditions that administer it.
% ABSENT_VOICES: Indian algebraists, who by the seventh century gave zero arithmetic rules, and the astronomers and algorists who needed place-holding, are outside the Greek-Latin conversation; they would argue that a numeral for nothing is a tool rather than an ontology, but they are not present where the exclusion is decided.
% DISAPPEARANCE_RATIONALE: If the exclusion vanished overnight, positional arithmetic, algebra, and the infinitesimal calculus would reorganize around a number zero already present: merchants would keep positional ledgers, astronomers would compute with a numeral rather than a placeholder, and the magnitudes-only theory of proportion would lose its ontological monopoly. Historically this is what happened once the Indian rules reached Europe.
% FOUNDING_PROBLEM: How to give an account of number and being that does not require non-being: Parmenides' argument that what is not cannot be thought, Zeno's paradoxes of divisibility, and the Pythagorean discovery of incommensurable magnitudes all pressed the question of the void.
% FOUNDING_PROBLEM_CORROBORATION: Aristotle's testimony about the Eleatics reports the doctrine from outside the Eleatic school; Ptolemy's omicron placeholder and Brahmagupta's zero rules show the excluded numeral in use; the algorists' practice and modern histories of mathematics attest both that the exclusion was administered and that zero is usable. No party outside the benefiting tradition attests that zero is ontologically incoherent.
narrative_ontology:disappearance_verdict(zero_mathematical_status__parmenidean_rejection, world_rearranges).
narrative_ontology:founding_problem_status(zero_mathematical_status__parmenidean_rejection, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(zero_mathematical_status__parmenidean_rejection, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(zero_mathematical_status__parmenidean_rejection, 'none', 1).
narrative_ontology:epsilon_provenance(zero_mathematical_status__parmenidean_rejection, 0.65, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(zero_mathematical_status__parmenidean_rejection_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(zero_mathematical_status__parmenidean_rejection, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(zero_mathematical_status__parmenidean_rejection_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The claimed type is tangled_rope: the exclusion did genuine coordination work (one consistent account of number, magnitude, and proportion without the void, which also blunted Zeno-style paradoxes) while imposing asymmetric costs on the practitioners who needed place-holding, ledger balancing, and algebra, and it required active doctrinal and institutional enforcement. The metrics are authored independently of the claim, from what the record shows: extractiveness 0.65 at the mature snapshot, suppression 0.55, theater 0.40, accessibility_collapse 0.55, resistance 0.45. Theater_ratio rises across the interval because the ontological arguments stay fixed while the mathematical need for zero grows, so an increasing share of the constraint's activity is repetition rather than function. Suppression_requirement rises to the scholastic period and then collapses; extractiveness peaks when commercial and astronomical demand is highest and falls once positional notation is adopted. All three series share one grid (0, 4, 8, 12, 16, 20, 24) so no metric is sampled on a different time base. Claim and metrics are not reconciled to each other; if the engine computes a different type, that divergence is the measurement.
 *
 * PERSPECTIVAL GAP:
 *   From the Eleatic or scholastic seat the constraint is a feature of being itself: there is no alternative to be had and the question of cost does not arise. From the astronomer's or accountant's seat the same structure is a daily tax: the empty place must be written around rather than computed with. From the algorist's seat it is an institutional wall with a doctrinal justification. The engine computes these per-seat differences from power, exit options, and directionality; this file only declares the structural positions.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are the Pythagorean number theorists and the Greek geometers: the constraint preserves the unit-multitude ontology and the magnitudes-only theory of proportion in which their methods are canonical, and neither bears the computational cost. Victims are the hellenistic astronomers, merchant accountants, and European algorists: each needs place-holding or positional arithmetic, each is constrained in exit by the available notation and by the institutions that license it, and each pays in circumlocution, slower computation, or professional risk. The Indian algebraists are not victims of this constraint in the same sense: they are excluded from the conversation where it is administered, having already developed zero arithmetic outside it.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate was to keep number coextensive with being: no number for nothing. Its function was real while the void was paradoxical and proportion theory was the only rigorous mathematics. It outlived that function once place-value computation made the numeral indispensable and once set theory gave zero a foundation as the empty set. The classification prevents mislabeling: reading the constraint as pure extraction (snare) would erase the genuine coordination it performed in antiquity; reading it as pure coordination (rope) would erase the costs it imposed and the enforcement it required. The mandatrophy is real but partial: the mathematical mandate is dead, the metaphysical question is still contested.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_commitment_parmenidean_reading,
    'This constraint is one reading (parmenidean_rejection) of the zero_mathematical_status kernel. Is zero''s exclusion located in ontology (nothing cannot be) or in the definition of number (a number is a multitude of units)?',
    'Compare the sibling readings: the number_reading locates zero''s status in arithmetic rules (a+0=a, a times 0 is 0), the placeholder_reading in positional notation. If the parmenidean reading reduces to the definitional claim, it converges with the placeholder reading; if it remains an ontological claim, it is a distinct constraint with its own epsilon.',
    'If definitional, the victim set (astronomers, accountants, algorists) unifies with the placeholder reading''s; if ontological, the reading also implicates physics (the void) and set theory (the empty set), widening the beneficiary set to ontological schools and changing the seat classification.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_commitment_parmenidean_reading, conceptual, 'Where the parmenidean reading locates zero''s incoherence: ontology or definition.').

omega_variable(
    natural_law_vs_doctrine,
    'Is the impossibility of zero a constraint of logic and being (a mountain) or a human doctrine that could be otherwise (a constructed constraint)?',
    'Set theory constructs the empty set and derives zero as a number without contradiction; physics describes a vacuum state. If nothing can coherently exist, the parmenidean premise is a doctrine rather than a law of being.',
    'If a mountain, extraction is illusory and the correct classification is mountain with negligible epsilon; if doctrine, the extraction from positional-notation users is real and the constraint is tangled_rope or snare.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(natural_law_vs_doctrine, empirical, 'Whether the exclusion of zero is a logical limit or an enforced doctrine.').

omega_variable(
    coordination_vs_ontological_cover,
    'Was the parmenidean exclusion a genuine solution to the paradoxes of non-being and divisibility, or a doctrinal cover for the authority of the schools that administered number?',
    'Counterfactual history: whether Greek proportion theory and geometry required the exclusion of zero, or whether a zero-inclusive arithmetic could have been built on the same magnitudes. Comparison with the Indian tradition, which developed zero arithmetic without abandoning rigorous geometry.',
    'If genuine coordination, the constraint is tangled_rope; if cover, it is snare with the schools as beneficiaries and practitioners as victims.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(coordination_vs_ontological_cover, conceptual, 'Whether the exclusion did real coordination work or only doctrinal work.').

omega_variable(
    victim_counterfactual_positional_efficiency,
    'How much of the cost borne by astronomers, accountants, and algorists is attributable to the parmenidean rejection rather than to separate institutional constraints (abacus practice, guild bookkeeping rules, manuscript transmission)?',
    'Compare the adoption speed of positional notation in contexts where no ontological prohibition applied (Indian, Islamic, and later Italian commercial practice) with contexts where it did; separate the 1299 Florentine guild statute, whose motives included fraud control, from the ontological prohibition.',
    'The extractiveness attributed to this constraint falls if most of the cost was carried by adjacent constraints; the victim set remains but the epsilon is lower.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(victim_counterfactual_positional_efficiency, empirical, 'Attribution of the computational cost between the ontological prohibition and adjacent institutional constraints.').

omega_variable(
    reading_foreclosure_relation,
    'Does the parmenidean reading logically foreclose the number reading, or do they coexist as live philosophical positions in the modern framework?',
    'Check whether a party can hold both: modern mathematics treats zero as a number while philosophers of mathematics continue to debate the ontological standing of the empty set; the parmenidean premise survives as a philosophical position, not as a mathematical constraint.',
    'If they coexist rather than foreclose, the reading_relations edge should be coexists_with and the modern constraint''s extractiveness is near zero; if foreclosure holds, the number reading cannot be held by anyone who accepts the parmenidean premise.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(reading_foreclosure_relation, conceptual, 'Whether the parmenidean reading and the number reading are logically incompatible or coexist.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(zero_mathematical_status__parmenidean_rejection, 0, 24).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(zero_tr_t0, zero_mathematical_status__parmenidean_rejection, theater_ratio, 0, 0.1).
narrative_ontology:measurement(zero_tr_t4, zero_mathematical_status__parmenidean_rejection, theater_ratio, 4, 0.14).
narrative_ontology:measurement(zero_tr_t8, zero_mathematical_status__parmenidean_rejection, theater_ratio, 8, 0.2).
narrative_ontology:measurement(zero_tr_t12, zero_mathematical_status__parmenidean_rejection, theater_ratio, 12, 0.28).
narrative_ontology:measurement(zero_tr_t16, zero_mathematical_status__parmenidean_rejection, theater_ratio, 16, 0.4).
narrative_ontology:measurement(zero_tr_t20, zero_mathematical_status__parmenidean_rejection, theater_ratio, 20, 0.6).
narrative_ontology:measurement(zero_tr_t24, zero_mathematical_status__parmenidean_rejection, theater_ratio, 24, 0.8).

% Extraction over time
narrative_ontology:measurement(zero_be_t0, zero_mathematical_status__parmenidean_rejection, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(zero_be_t4, zero_mathematical_status__parmenidean_rejection, base_extractiveness, 4, 0.42).
narrative_ontology:measurement(zero_be_t8, zero_mathematical_status__parmenidean_rejection, base_extractiveness, 8, 0.5).
narrative_ontology:measurement(zero_be_t12, zero_mathematical_status__parmenidean_rejection, base_extractiveness, 12, 0.56).
narrative_ontology:measurement(zero_be_t16, zero_mathematical_status__parmenidean_rejection, base_extractiveness, 16, 0.65).
narrative_ontology:measurement(zero_be_t20, zero_mathematical_status__parmenidean_rejection, base_extractiveness, 20, 0.45).
narrative_ontology:measurement(zero_be_t24, zero_mathematical_status__parmenidean_rejection, base_extractiveness, 24, 0.12).

% Suppression requirement over time
narrative_ontology:measurement(zero_su_t0, zero_mathematical_status__parmenidean_rejection, suppression_requirement, 0, 0.18).
narrative_ontology:measurement(zero_su_t4, zero_mathematical_status__parmenidean_rejection, suppression_requirement, 4, 0.28).
narrative_ontology:measurement(zero_su_t8, zero_mathematical_status__parmenidean_rejection, suppression_requirement, 8, 0.34).
narrative_ontology:measurement(zero_su_t12, zero_mathematical_status__parmenidean_rejection, suppression_requirement, 12, 0.44).
narrative_ontology:measurement(zero_su_t16, zero_mathematical_status__parmenidean_rejection, suppression_requirement, 16, 0.55).
narrative_ontology:measurement(zero_su_t20, zero_mathematical_status__parmenidean_rejection, suppression_requirement, 20, 0.32).
narrative_ontology:measurement(zero_su_t24, zero_mathematical_status__parmenidean_rejection, suppression_requirement, 24, 0.06).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(zero_mathematical_status__parmenidean_rejection, information_standard).
narrative_ontology:affects_constraint(zero_mathematical_status__parmenidean_rejection, zero_mathematical_status__number_reading).
narrative_ontology:affects_constraint(zero_mathematical_status__parmenidean_rejection, zero_mathematical_status__placeholder_reading).

% DUAL FORMULATION NOTE:
% The zero_mathematical_status kernel decomposes into three readings: parmenidean_rejection (zero excluded from number), placeholder_reading (zero is notation only), and number_reading (zero is a number with arithmetic rules). The parmenidean reading has the highest epsilon of the three because it excludes zero from the number domain entirely; the placeholder reading is intermediate (notation permitted, numberhood denied); the number reading is lowest (zero admitted with rules). They share the referent (zero's status) but instantiate different constraints, per the epsilon-invariance principle.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
