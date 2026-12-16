% ============================================================================
% CONSTRAINT STORY: qwerty_persistence__incumbent_preservation_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_qwerty_persistence__incumbent_preservation_reading, []).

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
 *   constraint_id: qwerty_persistence__incumbent_preservation_reading
 *   human_readable: QWERTY Keyboard Standard Persistence (Incumbent-Preservation Reading)
 *   domain: technology/history/industrial_standards
 *
 * SUMMARY:
 *   The QWERTY keyboard standard is a de facto industrial standard that
 *   outlived the mechanical problem it was built for. This story is one
 *   reading of the qwerty_persistence kernel: the incumbent-preservation
 *   reading, which holds that the standard persists because the beneficiaries
 *   of its dominance defend it actively, not merely because it coordinates.
 *   Incumbent manufacturers, training institutions, and trained typists have
 *   sunk capital into the layout; alternative-layout adopters and efficiency
 *   seekers bear the costs of a closed market. The sibling reading
 *   (lapsed_alternatives_reading) explains the same persistence as
 *   coordination value plus failed critical mass, and would author a lower
 *   epsilon for the same standing arrangement because it treats the
 *   alternative's failure as spontaneous adoption dynamics rather than
 *   defensive suppression. This story's epsilon (0.56) includes the defensive
 *   suppression costs the incumbent-preservation reading claims are real. The
 *   readings are separate constraints linked by network.affects_constraints,
 *   not one story with a measurement parameter.
 *
 * KEY AGENTS:
 *   - keyboard_manufacturers: primary beneficiary and agenda setter (organized/constrained) - production capital calibrated to the standard
 *   - typing_training_institutions: beneficiary (organized/constrained) - curriculum and certification invested in the standard
 *   - trained_typists: beneficiary (moderate/constrained) - portable but embodied skill
 *   - alternative_keyboard_adopters: primary target (moderate/trapped) - bears conversion and non-transferability costs
 *   - efficiency_seekers: target (powerless/constrained) - diffuse productivity and strain costs
 *   - alternative_layout_manufacturers: excluded (moderate/trapped) - kept out of distribution and procurement
 *   - economic_historians: analytical observer (analytical/analytical) - reconstructs the record from outside the coalition
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(qwerty_persistence__incumbent_preservation_reading, 0.56).
domain_priors:suppression_score(qwerty_persistence__incumbent_preservation_reading, 0.5).
domain_priors:theater_ratio(qwerty_persistence__incumbent_preservation_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(qwerty_persistence__incumbent_preservation_reading, extractiveness, 0.56).
narrative_ontology:constraint_metric(qwerty_persistence__incumbent_preservation_reading, suppression_requirement, 0.5).
narrative_ontology:constraint_metric(qwerty_persistence__incumbent_preservation_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(qwerty_persistence__incumbent_preservation_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(qwerty_persistence__incumbent_preservation_reading, resistance, 0.5).

% --- Constraint claim ---
narrative_ontology:constraint_claim(qwerty_persistence__incumbent_preservation_reading, tangled_rope).
narrative_ontology:human_readable(qwerty_persistence__incumbent_preservation_reading, "QWERTY Keyboard Standard Persistence (Incumbent-Preservation Reading)").
narrative_ontology:topic_domain(qwerty_persistence__incumbent_preservation_reading, "technology/history/industrial_standards").

domain_priors:requires_active_enforcement(qwerty_persistence__incumbent_preservation_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(qwerty_persistence__incumbent_preservation_reading, '4b31d029-1959-4f56-b5d1-d261b8663486').
narrative_ontology:cs_kernel_codification('4b31d029-1959-4f56-b5d1-d261b8663486', implicit).
narrative_ontology:cs_authority_grounding('4b31d029-1959-4f56-b5d1-d261b8663486', extraction).
narrative_ontology:cs_interpretation_layer_present('4b31d029-1959-4f56-b5d1-d261b8663486').
narrative_ontology:cs_reading_relation('4b31d029-1959-4f56-b5d1-d261b8663486', qwerty_persistence__lapsed_alternatives_reading, influences).
narrative_ontology:cs_axiom('4b31d029-1959-4f56-b5d1-d261b8663486', foundational, incumbent_capital_defense_explains_persistence).
narrative_ontology:cs_axiom_status(incumbent_capital_defense_explains_persistence, holdable).
narrative_ontology:cs_axiom_grounding('4b31d029-1959-4f56-b5d1-d261b8663486', incumbent_capital_defense_explains_persistence, empirically_contingent).
narrative_ontology:cs_axiom('4b31d029-1959-4f56-b5d1-d261b8663486', secondary, training_infrastructure_locks_in_typist_human_capital).
narrative_ontology:cs_axiom_status(training_infrastructure_locks_in_typist_human_capital, holdable).
narrative_ontology:cs_axiom_grounding('4b31d029-1959-4f56-b5d1-d261b8663486', training_infrastructure_locks_in_typist_human_capital, empirically_contingent).
narrative_ontology:cs_reference_frame('4b31d029-1959-4f56-b5d1-d261b8663486', incumbent_defended_standard_equilibrium).
narrative_ontology:cs_drift_state('4b31d029-1959-4f56-b5d1-d261b8663486', digital_remapping_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('4b31d029-1959-4f56-b5d1-d261b8663486', '').
narrative_ontology:cs_kernel_id(qwerty_persistence__incumbent_preservation_reading, qwerty_persistence).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(qwerty_persistence__incumbent_preservation_reading, keyboard_manufacturers).
narrative_ontology:constraint_beneficiary(qwerty_persistence__incumbent_preservation_reading, typing_training_institutions).
narrative_ontology:constraint_beneficiary(qwerty_persistence__incumbent_preservation_reading, trained_typists).
narrative_ontology:constraint_victim(qwerty_persistence__incumbent_preservation_reading, alternative_keyboard_adopters).
narrative_ontology:constraint_victim(qwerty_persistence__incumbent_preservation_reading, efficiency_seekers).
narrative_ontology:constraint_vindicates(qwerty_persistence__incumbent_preservation_reading, layout_interoperability_norm).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Design, tool, and distribute the physical keyboards and typewriter mechanisms built around the established layout. Production capital, patents, and dealer networks are calibrated to the standard, so a layout shift strands tooling and inventory. They fund trade promotion, sit on standards committees, and historically controlled which layouts reached the market.
narrative_ontology:constraint_stakeholder(qwerty_persistence__incumbent_preservation_reading, keyboard_manufacturers, agenda_setter,
    organized, generational, constrained, national).

% Business schools, secretarial academies, and corporate training programs teach the standard layout and certify competence against it. Curricula, textbooks, instructor corps, and reputations are invested in the standard; a shift would obsolete materials and reopen the certification market to entrants.
narrative_ontology:constraint_stakeholder(qwerty_persistence__incumbent_preservation_reading, typing_training_institutions, beneficiary,
    organized, generational, constrained, national).

% Carry a portable, employer-recognized skill earned through long practice on the standard. Its universality is what makes the skill valuable across offices, but competence is defined against the layout, so any change imposes a re-training burden on them.
narrative_ontology:constraint_stakeholder(qwerty_persistence__incumbent_preservation_reading, trained_typists, beneficiary,
    moderate, biographical, constrained, national).

% Individuals, agencies, and firms that adopted a different layout for speed or strain reasons. They pay conversion and re-training costs, then find their skill does not transfer to most equipment, employers, or shared machines; they maintain a dual competence or bear a productivity loss, and procurement rules keep pushing them back to the standard.
narrative_ontology:constraint_stakeholder(qwerty_persistence__incumbent_preservation_reading, alternative_keyboard_adopters, payer,
    moderate, biographical, trapped, national).

% High-volume typists, transcription workers, and data-entry staff who would gain most from a faster or less strainful layout. The gain is real but diffuse, and none of them controls equipment, training, or procurement decisions; they bear strain and speed ceilings largely silently.
narrative_ontology:constraint_stakeholder(qwerty_persistence__incumbent_preservation_reading, efficiency_seekers, payer,
    powerless, biographical, constrained, local).

% Produce or license non-standard layouts. They are kept out of mainstream distribution channels, corporate procurement lists, and typing curricula; they would compete if given comparable shelf space, and their exclusion is what the incumbents' defense actually accomplishes.
narrative_ontology:constraint_stakeholder(qwerty_persistence__incumbent_preservation_reading, alternative_layout_manufacturers, excluded,
    moderate, biographical, trapped, national).

% Reconstruct the record and argue over whether the standard's persistence was efficient lock-in or incumbent capture. They hold no operational power over the arrangement, but their readings of the archive become the evidence the other seats cite.
narrative_ontology:constraint_stakeholder(qwerty_persistence__incumbent_preservation_reading, economic_historians, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(qwerty_persistence__incumbent_preservation_reading, keyboard_manufacturers).
narrative_ontology:fixing_cost_class(qwerty_persistence__incumbent_preservation_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Solves the interoperability problem for typing: one layout lets a single trained motor skill transfer across every machine, employer, and training program, and lets manufacturers amortize one physical design across the market.
% TRANSFER_FUNCTION: Moves protected market position and a share of potential productivity from alternative adopters and efficiency seekers to incumbent manufacturers, training institutions, and trained typists, in exchange for a universally interoperable typing standard.
% ABSENT_VOICES: Alternative-layout manufacturers and would-be adopters are kept out of procurement, distribution, and training channels. They would argue that the standard's persistence reflects closed channels rather than demonstrated superiority; their absence is produced by the same defense the story describes.
% DISAPPEARANCE_RATIONALE: Every typist's motor skill, every training curriculum, every production line, and every shortcut convention is built on the layout. If it vanished, training and manufacturing would reorganize around whichever alternative could demonstrate merit, and the incumbent coalition would lose its protected position; that rearrangement is exactly what the incumbents' defense exists to prevent.
% FOUNDING_PROBLEM: Mechanical typebar collisions: the layout dispersed frequent letter pairs so adjacent typebars would not jam, and touch-typing training consolidated the arrangement into a market-wide standard.
% FOUNDING_PROBLEM_CORROBORATION: Outside the beneficiary set, economic historians and ergonomics researchers attest that the anti-jamming rationale is obsolete on electronic keyboards while disagreeing about whether the standard is now efficient or captured; the mid-century Navy speed trials and their later reanalyses are the contested evidence. No party outside the incumbent coalition attests that the standard remains optimal on the strength of the original rationale.
narrative_ontology:disappearance_verdict(qwerty_persistence__incumbent_preservation_reading, world_rearranges).
narrative_ontology:founding_problem_status(qwerty_persistence__incumbent_preservation_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(qwerty_persistence__incumbent_preservation_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(qwerty_persistence__incumbent_preservation_reading, 'none', 1).
narrative_ontology:epsilon_provenance(qwerty_persistence__incumbent_preservation_reading, 0.56, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(qwerty_persistence__incumbent_preservation_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(qwerty_persistence__incumbent_preservation_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(qwerty_persistence__incumbent_preservation_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.56) is the transfer from adopters and efficiency seekers plus the cost of defensive activity, but not near-maximal because the standard genuinely delivers interoperability: a typist's skill transfers across employers and machines and manufacturers amortize one layout. Suppression (0.50) is real but bounded - alternative layouts were never illegal; exclusion operated through procurement, distribution, training channels, and disparagement. Accessibility collapse (0.55) reflects that alternatives remain technically possible but socially and commercially hard to reach. Resistance (0.50) is substantial (adopters, ergonomics researchers, dissenting economists) but never decisive. Theater (0.45) is high because a significant share of the defense is promotional and ergonomic justification rather than functional maintenance, especially the contested speed trials. The temporal series run on one shared grid: extraction rises as the standard consolidates, peaks mid-interval when the alternative challenge is strongest, and declines slightly as digital remapping lowers physical lock-in; suppression tracks the same arc; theater peaks with the contested efficiency campaigns.
 *
 * PERSPECTIVAL GAP:
 *   The manufacturer seat experiences a fragile standard it must maintain; the training institution experiences a valuable certification; the trained typist experiences portable skill with a re-training risk; the alternative adopter experiences a closed market; the efficiency seeker experiences a ceiling they cannot lift. Because directionality derives from role plus exit options, these seats compute differently: the adopter with trapped exit sits near the full-target end, the manufacturer near the beneficiary end, and the typist in between - beneficiary by portability, constrained by embodied skill.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: keyboard_manufacturers (protected market position, unstranded capital), typing_training_institutions (curriculum and certification rents), trained_typists (portable skill premium). Victims: alternative_keyboard_adopters (conversion costs plus non-transferable skill), efficiency_seekers (diffuse productivity and strain costs with no equipment control). Excluded: alternative_layout_manufacturers, whose exclusion is the object of the defense. The derivation from role declarations plus exit options should be accurate without overrides: trapped adopters and constrained seekers separate on their own structural data.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate - a layout tuned to mechanical typebars - outlived its function once the jamming problem disappeared on electric and electronic keyboards. The tangled_rope claim is the disciplined middle: a pure snare classification would ignore the genuine coordination the standard provides, while a rope classification would ignore that the beneficiaries actively defend a position whose founding rationale is gone. The suppression_or_nonpromotion omega is the hinge: if the archive shows only ordinary non-promotion, the extraction reading weakens toward coordination; if it shows procurement exclusion and disparagement, it strengthens.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_contest,
    'Does QWERTY persist because incumbents defended capital investments, or because the alternative lacked coordination value and failed to reach critical mass?',
    'Comparative historical case studies of layouts that did reach critical mass (regional QWERTZ/AZERTY splits, the Selectric era, digital remapping) and archival evidence of incumbent marketing and procurement behavior, weighted against measured productivity differences.',
    'If incumbent defense dominates, the standard is a tangled rope with a real extraction component and the sibling reading''s ''lapse'' is engineered rather than spontaneous; if coordination value dominates, extraction collapses toward rope levels.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_contest, conceptual, 'Which reading of the kernel explains persistence.').

omega_variable(
    efficiency_gap_actual,
    'Is the alternative layout actually more efficient for trained typists, and by how much?',
    'Well-controlled, pre-registered speed and error studies with equal training time on each layout, plus longitudinal strain data.',
    'A large demonstrated gap raises the extraction measured by this reading (a superior alternative suppressed); a negligible gap lowers it toward coordination cost.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(efficiency_gap_actual, empirical, 'The contested magnitude of the alternative''s advantage.').

omega_variable(
    sunk_capital_vs_training_lock_in,
    'How much of the persistence is manufacturer production capital versus typist human capital and training infrastructure?',
    'Historical cost accounting of typewriter production tooling compared with the size of the trained-typist stock and the training industry''s revenue at each time point.',
    'If human capital dominates, the beneficiary set shifts from manufacturers toward training institutions and typists, changing who the extraction targets and who defends the standard.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(sunk_capital_vs_training_lock_in, empirical, 'Composition of the incumbent coalition.').

omega_variable(
    suppression_or_nonpromotion,
    'Was the alternative''s failure produced by active suppression (procurement exclusion, disparagement, patent control) or by ordinary non-promotion and switching costs?',
    'Archival records of procurement decisions, marketing expenditures, licensing refusals, and comparative advertising.',
    'Active suppression supports the extraction-side reading; mere non-promotion supports the coordination-side reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_or_nonpromotion, empirical, 'Whether incumbent defense was coercive or merely inertial.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(qwerty_persistence__incumbent_preservation_reading, 0, 120).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(qwer_tr_t0, qwerty_persistence__incumbent_preservation_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(qwer_tr_t20, qwerty_persistence__incumbent_preservation_reading, theater_ratio, 20, 0.28).
narrative_ontology:measurement(qwer_tr_t40, qwerty_persistence__incumbent_preservation_reading, theater_ratio, 40, 0.38).
narrative_ontology:measurement(qwer_tr_t60, qwerty_persistence__incumbent_preservation_reading, theater_ratio, 60, 0.52).
narrative_ontology:measurement(qwer_tr_t80, qwerty_persistence__incumbent_preservation_reading, theater_ratio, 80, 0.55).
narrative_ontology:measurement(qwer_tr_t100, qwerty_persistence__incumbent_preservation_reading, theater_ratio, 100, 0.48).
narrative_ontology:measurement(qwer_tr_t120, qwerty_persistence__incumbent_preservation_reading, theater_ratio, 120, 0.45).

% Extraction over time
narrative_ontology:measurement(qwer_be_t0, qwerty_persistence__incumbent_preservation_reading, base_extractiveness, 0, 0.28).
narrative_ontology:measurement(qwer_be_t20, qwerty_persistence__incumbent_preservation_reading, base_extractiveness, 20, 0.4).
narrative_ontology:measurement(qwer_be_t40, qwerty_persistence__incumbent_preservation_reading, base_extractiveness, 40, 0.5).
narrative_ontology:measurement(qwer_be_t60, qwerty_persistence__incumbent_preservation_reading, base_extractiveness, 60, 0.58).
narrative_ontology:measurement(qwer_be_t80, qwerty_persistence__incumbent_preservation_reading, base_extractiveness, 80, 0.6).
narrative_ontology:measurement(qwer_be_t100, qwerty_persistence__incumbent_preservation_reading, base_extractiveness, 100, 0.58).
narrative_ontology:measurement(qwer_be_t120, qwerty_persistence__incumbent_preservation_reading, base_extractiveness, 120, 0.56).

% Suppression requirement over time
narrative_ontology:measurement(qwer_su_t0, qwerty_persistence__incumbent_preservation_reading, suppression_requirement, 0, 0.38).
narrative_ontology:measurement(qwer_su_t20, qwerty_persistence__incumbent_preservation_reading, suppression_requirement, 20, 0.45).
narrative_ontology:measurement(qwer_su_t40, qwerty_persistence__incumbent_preservation_reading, suppression_requirement, 40, 0.52).
narrative_ontology:measurement(qwer_su_t60, qwerty_persistence__incumbent_preservation_reading, suppression_requirement, 60, 0.62).
narrative_ontology:measurement(qwer_su_t80, qwerty_persistence__incumbent_preservation_reading, suppression_requirement, 80, 0.64).
narrative_ontology:measurement(qwer_su_t100, qwerty_persistence__incumbent_preservation_reading, suppression_requirement, 100, 0.55).
narrative_ontology:measurement(qwer_su_t120, qwerty_persistence__incumbent_preservation_reading, suppression_requirement, 120, 0.5).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(qwerty_persistence__incumbent_preservation_reading, information_standard).
narrative_ontology:affects_constraint(qwerty_persistence__incumbent_preservation_reading, qwerty_persistence__lapsed_alternatives_reading).

% DUAL FORMULATION NOTE:
% qwerty_persistence decomposes into two readings with different epsilon: incumbent_preservation_reading (this story; epsilon includes defensive suppression costs) and lapsed_alternatives_reading (coordination value; lower epsilon). They share the standing arrangement but not the explanation, and per the epsilon-invariance principle they are separate constraints linked here rather than one story with a measurement parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
