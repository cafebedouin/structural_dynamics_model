% ============================================================================
% CONSTRAINT STORY: qwerty_persistence_inevitability__strategic_lock_in_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-08
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_qwerty_persistence_inevitability__strategic_lock_in_reading, []).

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
 *   constraint_id: qwerty_persistence_inevitability__strategic_lock_in_reading
 *   human_readable: QWERTY Layout Lock-In via Cartel Standardization and Training Alignment
 *   domain: technology_history/political_economy/institutional
 *
 * SUMMARY:
 *   QWERTY's dominance is a coordination standard with a manufacturing
 *   history. This story is one reading of the kernel
 *   qwerty_persistence_inevitability: the strategic_lock_in_reading, which
 *   holds that the arrangement's persistence was manufactured rather than
 *   selected on merit, through the 1893 consolidation of typewriter
 *   manufacturers into the Union Typewriter Company and through the alignment
 *   of commercial typing schools with the machines those manufacturers sold.
 *   The standing arrangement under contest is QWERTY's position as the
 *   default for touch-typing instruction, keyboard hardware, and software
 *   input. Its sibling reading (path_dependency_reading) attributes the same
 *   persistence to accident-driven network effects without strategic
 *   beneficiaries. The disagreement is located at the counterfactual: whether
 *   an alternative arrangement would have won absent cartel standardization
 *   and training alignment. This story does not adjudicate that
 *   counterfactual; it authors the structural data the reading implies (a
 *   populated beneficiary set, a typist victim set, active enforcement) and
 *   the metrics it believes descriptively true.
 *
 * KEY AGENTS:
 *   - typewriter_trust_members: Primary beneficiary (organized/arbitrage) - sets the standard, collects machine-price rents and curriculum authority
 *   - commercial_typing_schools: Secondary beneficiary and curriculum setter (moderate/constrained) - collects tuition from teaching the standard and is bound to it
 *   - touch_typists: Primary target (powerless/constrained) - bears ergonomic cost and the retraining barrier
 *   - alternative_layout_vendors: Target and excluded competitor (moderate/constrained) - bears the cost of a market that will not buy
 *   - ergonomics_researchers: Analytical observer (analytical/analytical) - measures the costs and audits the origin story
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(qwerty_persistence_inevitability__strategic_lock_in_reading, 0.42).
domain_priors:suppression_score(qwerty_persistence_inevitability__strategic_lock_in_reading, 0.3).
domain_priors:theater_ratio(qwerty_persistence_inevitability__strategic_lock_in_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(qwerty_persistence_inevitability__strategic_lock_in_reading, extractiveness, 0.42).
narrative_ontology:constraint_metric(qwerty_persistence_inevitability__strategic_lock_in_reading, suppression_requirement, 0.3).
narrative_ontology:constraint_metric(qwerty_persistence_inevitability__strategic_lock_in_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(qwerty_persistence_inevitability__strategic_lock_in_reading, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(qwerty_persistence_inevitability__strategic_lock_in_reading, resistance, 0.2).

% --- Constraint claim ---
narrative_ontology:constraint_claim(qwerty_persistence_inevitability__strategic_lock_in_reading, tangled_rope).
narrative_ontology:human_readable(qwerty_persistence_inevitability__strategic_lock_in_reading, "QWERTY Layout Lock-In via Cartel Standardization and Training Alignment").
narrative_ontology:topic_domain(qwerty_persistence_inevitability__strategic_lock_in_reading, "technology_history/political_economy/institutional").

domain_priors:requires_active_enforcement(qwerty_persistence_inevitability__strategic_lock_in_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(qwerty_persistence_inevitability__strategic_lock_in_reading, '2a6f7923-bb6d-41e3-b520-533062843487').
narrative_ontology:cs_kernel_codification('2a6f7923-bb6d-41e3-b520-533062843487', formalized).
narrative_ontology:cs_authority_grounding('2a6f7923-bb6d-41e3-b520-533062843487', extraction).
narrative_ontology:cs_interpretation_layer_present('2a6f7923-bb6d-41e3-b520-533062843487').
narrative_ontology:cs_reading_relation('2a6f7923-bb6d-41e3-b520-533062843487', qwerty_persistence_inevitability__path_dependency_reading, coexists_with).
narrative_ontology:cs_axiom('2a6f7923-bb6d-41e3-b520-533062843487', foundational, cartel_standardization_authored_the_dominant_layout).
narrative_ontology:cs_axiom_status(cartel_standardization_authored_the_dominant_layout, holdable).
narrative_ontology:cs_axiom_grounding('2a6f7923-bb6d-41e3-b520-533062843487', cartel_standardization_authored_the_dominant_layout, empirically_contingent).
narrative_ontology:cs_axiom('2a6f7923-bb6d-41e3-b520-533062843487', secondary, typist_retraining_barrier_is_institutionally_manufactured).
narrative_ontology:cs_axiom_status(typist_retraining_barrier_is_institutionally_manufactured, holdable).
narrative_ontology:cs_axiom_grounding('2a6f7923-bb6d-41e3-b520-533062843487', typist_retraining_barrier_is_institutionally_manufactured, conventional).
narrative_ontology:cs_reference_frame('2a6f7923-bb6d-41e3-b520-533062843487', manufacturer_set_standard_regime).
narrative_ontology:cs_drift_state('2a6f7923-bb6d-41e3-b520-533062843487', contemporary_ergonomics_and_software_era, gap(authority_erosion, substantial, false)).
narrative_ontology:cs_created_at('2a6f7923-bb6d-41e3-b520-533062843487', '').
narrative_ontology:cs_kernel_id(qwerty_persistence_inevitability__strategic_lock_in_reading, qwerty_persistence_inevitability).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(qwerty_persistence_inevitability__strategic_lock_in_reading, typewriter_trust_members).
narrative_ontology:constraint_beneficiary(qwerty_persistence_inevitability__strategic_lock_in_reading, commercial_typing_schools).
narrative_ontology:constraint_victim(qwerty_persistence_inevitability__strategic_lock_in_reading, touch_typists).
narrative_ontology:constraint_victim(qwerty_persistence_inevitability__strategic_lock_in_reading, alternative_layout_vendors).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% The manufacturers who consolidated in 1893 into the Union Typewriter Company and fixed a common keyboard arrangement across their brands. They priced machines under a shared structure and benefited when typing schools taught the arrangement their machines carried. They could have produced any layout; they held the standard, and with it the machine-price premium and the curriculum authority that came from being the standard. Underwood stayed outside the combination and still prospered with visible writing, which is why this seat describes collection from the standard rather than control of every firm.
narrative_ontology:constraint_stakeholder(qwerty_persistence_inevitability__strategic_lock_in_reading, typewriter_trust_members, beneficiary,
    organized, generational, arbitrage, national).
narrative_ontology:stakeholder_secondary_role(qwerty_persistence_inevitability__strategic_lock_in_reading, typewriter_trust_members, agenda_setter).

% Business colleges and typing schools that taught QWERTY touch-typing because employers bought QWERTY machines. Their graduates' market value depended on conformity with installed equipment, so the curriculum followed the manufacturers' standard rather than ergonomic evidence. They collect tuition and placement value from teaching the standard layout, and a school that taught an alternative would strand its typewriters and its graduates' employability. They benefit from the standard and are simultaneously bound to it.
narrative_ontology:constraint_stakeholder(qwerty_persistence_inevitability__strategic_lock_in_reading, commercial_typing_schools, beneficiary,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(qwerty_persistence_inevitability__strategic_lock_in_reading, commercial_typing_schools, agenda_setter).

% The millions of people who learned QWERTY touch-typing as clerical workers, stenographers, writers, and later software users. They bear the finger travel, the uneven hand load, and the awkward same-finger sequences the arrangement imposes, plus the cost of retraining if they want to change. Retraining is possible in principle but resets speed and certification, and employers, schools, and software all assume the standard. Their investment in the skill is what makes the standard expensive to leave.
narrative_ontology:constraint_stakeholder(qwerty_persistence_inevitability__strategic_lock_in_reading, touch_typists, payer,
    powerless, biographical, constrained, global).

% Firms and licensees selling Dvorak, Colemak, or ergonomic keyboards. They bear the cost of a market that will not buy: employers, schools, and software default to the standard arrangement, so their product remains a niche accessory. Dvorak's patent was contested and its Navy trials disputed, and no distribution channel would stock an alternative as a primary keyboard. They would compete on measured typing performance if a buyer could evaluate it, but buyers evaluate compatibility.
narrative_ontology:constraint_stakeholder(qwerty_persistence_inevitability__strategic_lock_in_reading, alternative_layout_vendors, payer,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(qwerty_persistence_inevitability__strategic_lock_in_reading, alternative_layout_vendors, excluded).

% Ergonomists, human-computer-interaction researchers, and historians of technology who measure the arrangement's costs and audit its origin story. They have shown the anti-jamming account to be thinly evidenced and have contested the Dvorak superiority studies on methodological grounds; they can publish but cannot change the standard. Their findings feed standards bodies and the occasional product decision.
narrative_ontology:constraint_stakeholder(qwerty_persistence_inevitability__strategic_lock_in_reading, ergonomics_researchers, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(qwerty_persistence_inevitability__strategic_lock_in_reading, typewriter_trust_members).
narrative_ontology:fixing_cost_class(qwerty_persistence_inevitability__strategic_lock_in_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: A keyboard arrangement is a coordination standard: it lets a machine, a curriculum, and a trained workforce interoperate. Any single arrangement solves the problem of matching fingers to letters consistently, so that typing instruction, hardware manufacture, and clerical labor are transferable across employers and machines.
% TRANSFER_FUNCTION: Moves ergonomic surplus and retraining cost from typists toward manufacturers and training institutions, and moves rents (machine price premiums, tuition, curriculum authority) from typists and employers to the trust members and the schools. In the other direction it moves interoperability benefit from the standard to everyone who types.
% ABSENT_VOICES: Typists were never represented in the layout decision; ergonomists and alternative-layout vendors were kept out of the standards process; users of non-Latin scripts, whose layouts were grafted onto the arrangement afterward, and typists with small hands or repetitive strain have no seat at all. They would object that the standard's costs are borne by people who never chose it.
% DISAPPEARANCE_RATIONALE: If the standard vanished overnight, typing instruction, certification, keyboard manufacture, software defaults, and clerical workflow would all have to reorganize, with no ready replacement curriculum or hardware. The coordination function is real, which is why the world rearranges rather than staying unchanged.
% FOUNDING_PROBLEM: Mechanical typebar jamming in the 1870s, combined with incompatible layouts among competing manufacturers, which made typing instruction and machine service non-transferable.
% FOUNDING_PROBLEM_CORROBORATION: The trust members and the typing schools attest that layout standardization still solves a live interoperability problem. Ergonomics researchers and historians of technology attest that the jamming rationale is thinly evidenced and that a different arrangement could serve the same coordination function, so the specific founding problem is dead while the coordination need is live. No typist organization ever adjudicated the question.
narrative_ontology:disappearance_verdict(qwerty_persistence_inevitability__strategic_lock_in_reading, world_rearranges).
narrative_ontology:founding_problem_status(qwerty_persistence_inevitability__strategic_lock_in_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(qwerty_persistence_inevitability__strategic_lock_in_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(qwerty_persistence_inevitability__strategic_lock_in_reading, 'none', 1).
narrative_ontology:epsilon_provenance(qwerty_persistence_inevitability__strategic_lock_in_reading, 0.42, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(qwerty_persistence_inevitability__strategic_lock_in_reading_tests).
:- end_tests(qwerty_persistence_inevitability__strategic_lock_in_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.42 at the interval end. The 1893 peak of 0.52 reflects the cartel's standardization control and the price structure it sustained; the modern value reflects ergonomic cost and the retraining barrier rather than manufacturer rents, which have largely dissipated. Suppression is 0.30 now, against 0.55 at the cartel peak: coercion has decayed into network cost and default settings, though the 1938 point of 0.50 marks the era in which the alternative arrangement was trialed by the Navy on its own terms and still did not change procurement (the trial's methodology is separately contested). Theater is 0.45: the anti-jamming rationale is thinly evidenced, and the efficiency claims made on both sides (the standard's defenders and the Dvorak promoters) have performative elements. All three metrics are authored on one shared grid (1873, 1893, 1923, 1938, 1983, 2023) so that no metric is silently filled from its end-state at earlier times. The claimed type (tangled_rope) and these metrics are authored independently: the claim follows from the structural gates (coordination plus asymmetric cost plus enforcement), not from the numbers.
 *
 * PERSPECTIVAL GAP:
 *   From the trust's seat and the schools' seat the arrangement is a genuine standard they built and maintain, and its persistence reads as service. From the typists' seat the same structure is an unchosen cost plus a retraining barrier, and from the alternative vendors' seat it is a closed distribution channel. The engine computes this divergence from the structural data; the authored claim does not adjudicate it.
 *
 * DIRECTIONALITY LOGIC:
 *   The trust members are structural beneficiaries: they collect the rents and hold the standard (d near the beneficiary end). The typing schools are beneficiaries with constrained exit, so they sit partway toward symmetric: they gain from the standard but cannot leave it. Typists and alternative-layout vendors are targets: they bear the costs with constrained exit (d near the target end). Researchers sit at the analytical midpoint, neither collecting nor paying.
 *
 * MANDATROPHY ANALYSIS:
 *   The mislabel this reading must avoid runs in two directions. If the cartel's rents are gone and the standard is maintained only by inertia, the constraint is closer to a piton: many pay, no one profits enough to maintain it, no one is hurt enough to fix it. This reading holds that the training network and software defaults still reproduce the standard with identifiable beneficiaries, and therefore authors a tangled_rope claim with active enforcement. The opposite mislabel is treating the coordination function as pure extraction: a keyboard standard really does coordinate instruction, hardware, and labor, so the cost rides on a real function rather than replacing it. The metrics are authored to show both facts at once: a moderate extractiveness alongside a genuine coordination function and a genuine victim set.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement between this reading (strategic_lock_in_reading) and the sibling path_dependency_reading of kernel qwerty_persistence_inevitability located, and what would the sibling change structurally?',
    'Market-share, price, and curriculum-adoption data for 1890-1910 comparing Trust members with non-Trust manufacturers such as Underwood; if QWERTY was already dominant before the 1893 consolidation, the sibling''s accidental/competitive account gains support.',
    'If the sibling reading holds, the strategic beneficiary seat empties, the victim set reverts to typists bearing an unavoidable standard''s costs with no capturing party, and the constraint would move toward rope or piton rather than tangled_rope.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'This constraint is one reading of kernel qwerty_persistence_inevitability; the sibling relocates the persistence from manufacturer strategy to accident.').

omega_variable(
    anti_jamming_origin_myth,
    'Did the QWERTY arrangement emerge from deliberate typebar-jamming avoidance, or from telegraph-operator practice, sales-demo convenience (TYPEWRITER from the top row), and incremental trial?',
    'Archival comparison of Sholes''s prototype layouts (1868-1873) against the jamming hypothesis, plus measurement of whether the arrangement actually reduces adjacent-typebar collisions relative to its alternatives.',
    'If jamming avoidance was not the design driver, the arrangement''s efficiency justification is theater, raising theater_ratio and supporting the manufactured-inevitability claim; if it was, the design rationale is genuine engineering and part of the cost is a real coordination price.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(anti_jamming_origin_myth, empirical, 'Whether the arrangement''s origin story is engineering or myth.').

omega_variable(
    ergonomic_cost_magnitude,
    'What is the actual performance and strain cost of QWERTY relative to optimized alternatives, and how much of the Dvorak-superiority evidence survives methodological critique?',
    'Matched training studies (the Navy study retrained QWERTY typists on Dvorak and compared them with untrained QWERTY controls); keystroke-level modeling of finger travel, same-finger bigrams, and hand alternation; strain epidemiology that separates layout from posture and force.',
    'If the cost is small, the burden is mostly a retraining barrier and historical rent rather than ergonomic harm, and the victim''s burden is lower; if it is large, the case for tangible cost rises and the standard''s persistence is harder to justify.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(ergonomic_cost_magnitude, empirical, 'The magnitude of the ergonomic cost borne by typists.').

omega_variable(
    modern_persistence_mechanism,
    'Is contemporary persistence still driven by manufacturer action, or has the mechanism shifted to software defaults, certification, and trained habit?',
    'Adoption data for alternative layouts and ergonomic keyboards; measurement of switching costs at the operating-system, employer, and social levels; documentation of who currently sets layout defaults.',
    'If the mechanism shifted, the agenda_setter seat has moved from typewriter manufacturers to software vendors and training institutions, and the identity of the capturing seat changes even though the victim set does not.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(modern_persistence_mechanism, empirical, 'Who maintains the standard now.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(qwerty_persistence_inevitability__strategic_lock_in_reading, 1873, 2023).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(qwer_tr_t1873, qwerty_persistence_inevitability__strategic_lock_in_reading, theater_ratio, 1873, 0.2).
narrative_ontology:measurement(qwer_tr_t1893, qwerty_persistence_inevitability__strategic_lock_in_reading, theater_ratio, 1893, 0.35).
narrative_ontology:measurement(qwer_tr_t1923, qwerty_persistence_inevitability__strategic_lock_in_reading, theater_ratio, 1923, 0.45).
narrative_ontology:measurement(qwer_tr_t1938, qwerty_persistence_inevitability__strategic_lock_in_reading, theater_ratio, 1938, 0.55).
narrative_ontology:measurement(qwer_tr_t1983, qwerty_persistence_inevitability__strategic_lock_in_reading, theater_ratio, 1983, 0.5).
narrative_ontology:measurement(qwer_tr_t2023, qwerty_persistence_inevitability__strategic_lock_in_reading, theater_ratio, 2023, 0.45).

% Extraction over time
narrative_ontology:measurement(qwer_be_t1873, qwerty_persistence_inevitability__strategic_lock_in_reading, base_extractiveness, 1873, 0.25).
narrative_ontology:measurement(qwer_be_t1893, qwerty_persistence_inevitability__strategic_lock_in_reading, base_extractiveness, 1893, 0.52).
narrative_ontology:measurement(qwer_be_t1923, qwerty_persistence_inevitability__strategic_lock_in_reading, base_extractiveness, 1923, 0.49).
narrative_ontology:measurement(qwer_be_t1938, qwerty_persistence_inevitability__strategic_lock_in_reading, base_extractiveness, 1938, 0.45).
narrative_ontology:measurement(qwer_be_t1983, qwerty_persistence_inevitability__strategic_lock_in_reading, base_extractiveness, 1983, 0.38).
narrative_ontology:measurement(qwer_be_t2023, qwerty_persistence_inevitability__strategic_lock_in_reading, base_extractiveness, 2023, 0.42).

% Suppression requirement over time
narrative_ontology:measurement(qwer_su_t1873, qwerty_persistence_inevitability__strategic_lock_in_reading, suppression_requirement, 1873, 0.1).
narrative_ontology:measurement(qwer_su_t1893, qwerty_persistence_inevitability__strategic_lock_in_reading, suppression_requirement, 1893, 0.55).
narrative_ontology:measurement(qwer_su_t1923, qwerty_persistence_inevitability__strategic_lock_in_reading, suppression_requirement, 1923, 0.45).
narrative_ontology:measurement(qwer_su_t1938, qwerty_persistence_inevitability__strategic_lock_in_reading, suppression_requirement, 1938, 0.5).
narrative_ontology:measurement(qwer_su_t1983, qwerty_persistence_inevitability__strategic_lock_in_reading, suppression_requirement, 1983, 0.35).
narrative_ontology:measurement(qwer_su_t2023, qwerty_persistence_inevitability__strategic_lock_in_reading, suppression_requirement, 2023, 0.3).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(qwerty_persistence_inevitability__strategic_lock_in_reading, information_standard).
narrative_ontology:affects_constraint(qwerty_persistence_inevitability__strategic_lock_in_reading, qwerty_persistence_inevitability__path_dependency_reading).

% DUAL FORMULATION NOTE:
% The kernel qwerty_persistence_inevitability is decomposed into two readings that describe the same standing arrangement (QWERTY's dominance) with different attributions. This story is the strategic_lock_in_reading: it authors a populated beneficiary set (typewriter_trust_members, commercial_typing_schools), a victim set (touch_typists, alternative_layout_vendors), active enforcement, and epsilon 0.42. The sibling path_dependency_reading authors an empty strategic-beneficiary set and locates persistence in accident and network effects. Per DP-001 (epsilon-invariance) these are two constraints, not one constraint with a measurement parameter: their epsilon values, beneficiary structures, and failure modes differ. The upstream (better-documented) strategic claim is often cited as evidence when the path-dependency claim is defended, which is why the edge runs from this story to the sibling.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
