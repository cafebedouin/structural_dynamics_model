% ============================================================================
% CONSTRAINT STORY: literacy_acquisition_kernel__phonics_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_literacy_acquisition_kernel__phonics_reading, []).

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
 *   constraint_id: literacy_acquisition_kernel__phonics_reading
 *   human_readable: Mandated Systematic Phonics-First Literacy Instruction
 *   domain: educational/psychological
 *
 * SUMMARY:
 *   This is one reading of the literacy_acquisition_kernel: the phonics
 *   reading, which holds that reading acquisition requires explicit,
 *   systematic instruction in phoneme-grapheme correspondence before
 *   connected text exposure, because decoding precedes and enables
 *   comprehension. The constraint is the institutionalized form of that claim
 *   in schools: standards prescribing a code-first sequence, approved core
 *   programs with scripted lessons, benchmark assessments of decoding
 *   fluency, and accountability attached to both. It is not a bare scientific
 *   hypothesis; it is a curriculum mandate with a purchasing market attached.
 *   The seat structure is asymmetric in a way the reading's own framing tends
 *   to flatten: the children who gain most from the sequence have the least
 *   voice in its design, while the adults who deliver it lose discretion over
 *   pacing, grouping, and text selection. The sibling readings are separate
 *   constraints with their own extractiveness and are not folded into this
 *   file.
 *
 * KEY AGENTS:
 *   - curriculum_adoption_authorities: sets and enforces the mandate (institutional/constrained) â writes standards and approved lists
 *   - commercial_curriculum_publishers: primary beneficiary (organized/mobile) â receives adoption revenue and much of the instructional authority displaced from teachers
 *   - classroom_teachers: primary payer (moderate/constrained) â delivers scripted instruction, loses pacing and text-selection discretion
 *   - students_with_weak_phonological_awareness: primary beneficiary (powerless/trapped) â gains a decoding pathway that incidental exposure did not provide
 *   - advanced_early_readers: secondary payer (powerless/trapped) â absorbs pacing and interest costs
 *   - whole_language_educators: excluded (moderate/constrained) â holds the losing reading, absent from adoption panels
 *   - dyslexia_clinicians_and_reading_researchers: analytical observer (moderate/analytical) â measures outcomes and testifies
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(literacy_acquisition_kernel__phonics_reading, 0.45).
domain_priors:suppression_score(literacy_acquisition_kernel__phonics_reading, 0.55).
domain_priors:theater_ratio(literacy_acquisition_kernel__phonics_reading, 0.32).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(literacy_acquisition_kernel__phonics_reading, extractiveness, 0.45).
narrative_ontology:constraint_metric(literacy_acquisition_kernel__phonics_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(literacy_acquisition_kernel__phonics_reading, theater_ratio, 0.32).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(literacy_acquisition_kernel__phonics_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(literacy_acquisition_kernel__phonics_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(literacy_acquisition_kernel__phonics_reading, tangled_rope).
narrative_ontology:human_readable(literacy_acquisition_kernel__phonics_reading, "Mandated Systematic Phonics-First Literacy Instruction").
narrative_ontology:topic_domain(literacy_acquisition_kernel__phonics_reading, "educational/psychological").

domain_priors:requires_active_enforcement(literacy_acquisition_kernel__phonics_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(literacy_acquisition_kernel__phonics_reading, '1a7a74c3-d34f-429f-82a9-485a7db38d76').
narrative_ontology:cs_kernel_codification('1a7a74c3-d34f-429f-82a9-485a7db38d76', formalized).
narrative_ontology:cs_authority_grounding('1a7a74c3-d34f-429f-82a9-485a7db38d76', expertise).
narrative_ontology:cs_interpretation_layer_present('1a7a74c3-d34f-429f-82a9-485a7db38d76').
narrative_ontology:cs_reading_relation('1a7a74c3-d34f-429f-82a9-485a7db38d76', literacy_acquisition_kernel__whole_language_reading, forecloses).
narrative_ontology:cs_reading_relation('1a7a74c3-d34f-429f-82a9-485a7db38d76', literacy_acquisition_kernel__balanced_literacy_reading, influences).
narrative_ontology:cs_reading_relation('1a7a74c3-d34f-429f-82a9-485a7db38d76', literacy_acquisition_kernel__structured_literacy_reading, coexists_with).
narrative_ontology:cs_axiom('1a7a74c3-d34f-429f-82a9-485a7db38d76', foundational, decoding_precedes_comprehension).
narrative_ontology:cs_axiom_status(decoding_precedes_comprehension, holdable).
narrative_ontology:cs_axiom_grounding('1a7a74c3-d34f-429f-82a9-485a7db38d76', decoding_precedes_comprehension, empirically_contingent).
narrative_ontology:cs_axiom('1a7a74c3-d34f-429f-82a9-485a7db38d76', foundational, explicit_systematic_instruction_superior_to_incidental_acquisition).
narrative_ontology:cs_axiom_status(explicit_systematic_instruction_superior_to_incidental_acquisition, holdable).
narrative_ontology:cs_axiom_grounding('1a7a74c3-d34f-429f-82a9-485a7db38d76', explicit_systematic_instruction_superior_to_incidental_acquisition, instrumental).
narrative_ontology:cs_axiom('1a7a74c3-d34f-429f-82a9-485a7db38d76', secondary, program_fidelity_grounds_instructional_legitimacy).
narrative_ontology:cs_axiom_status(program_fidelity_grounds_instructional_legitimacy, holdable).
narrative_ontology:cs_axiom_grounding('1a7a74c3-d34f-429f-82a9-485a7db38d76', program_fidelity_grounds_instructional_legitimacy, conventional).
narrative_ontology:cs_reference_frame('1a7a74c3-d34f-429f-82a9-485a7db38d76', code_first_instructional_sequence).
narrative_ontology:cs_drift_state('1a7a74c3-d34f-429f-82a9-485a7db38d76', contemporary_mandated_implementation, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('1a7a74c3-d34f-429f-82a9-485a7db38d76', '').
narrative_ontology:cs_kernel_id(literacy_acquisition_kernel__phonics_reading, literacy_acquisition_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(literacy_acquisition_kernel__phonics_reading, students_with_weak_phonological_awareness).
narrative_ontology:constraint_beneficiary(literacy_acquisition_kernel__phonics_reading, commercial_curriculum_publishers).
narrative_ontology:constraint_victim(literacy_acquisition_kernel__phonics_reading, classroom_teachers).
narrative_ontology:constraint_victim(literacy_acquisition_kernel__phonics_reading, advanced_early_readers).
narrative_ontology:constraint_vindicates(literacy_acquisition_kernel__phonics_reading, simple_view_of_reading).
narrative_ontology:constraint_vindicates(literacy_acquisition_kernel__phonics_reading, phonemic_awareness_causal_hypothesis).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% State boards and literacy policy offices write the standards, approve the core-program lists, and tie funding and accountability to what is on those lists. They answer to legislatures and to public reading scores. They can revise the list, but only by reopening a politically charged fight with publishers, advocacy groups, and the research community, so the list tends to harden once adopted.
narrative_ontology:constraint_stakeholder(literacy_acquisition_kernel__phonics_reading, curriculum_adoption_authorities, agenda_setter,
    institutional, generational, constrained, national).

% Sell the core programs, decodable-text libraries, benchmark assessment suites, and professional-development packages that appear on approved lists. A favorable standard converts into multi-year district contracts, so the mandate's form directly shapes their product lines. They can shift markets and product portfolios, and they sit well outside the classroom where the day-to-day costs land.
narrative_ontology:constraint_stakeholder(literacy_acquisition_kernel__phonics_reading, commercial_curriculum_publishers, beneficiary,
    organized, generational, mobile, global).

% Deliver the mandated sequence, often from scripts with fixed pacing and prescribed wording, and are evaluated on fidelity and on student benchmark scores. Their discretion over pacing, grouping, and text selection shrinks with each layer of the mandate. They can comply, absorb the unpaid labor of adapting, transfer schools or districts, or leave the profession; the children in front of them are the reason most stay.
narrative_ontology:constraint_stakeholder(literacy_acquisition_kernel__phonics_reading, classroom_teachers, payer,
    moderate, biographical, constrained, local).

% Children who begin reading without reliable sound-letter mapping, many of them with language or hearing differences or with less print exposure at home. The systematic sequence gives them a pathway that incidental exposure did not. They are also the children least able to protest the drill-heavy schedule or a program that moves on before they are ready; they attend school by law and cannot opt out of the instructional design.
narrative_ontology:constraint_stakeholder(literacy_acquisition_kernel__phonics_reading, students_with_weak_phonological_awareness, beneficiary,
    powerless, biographical, trapped, local).

% Children already decoding fluently who sit through the same scripted sequence and the same decodable-only text diet. Their cost is measured in instructional minutes and in interest, and they have no formal voice in placement or pacing decisions; a parent may advocate for them, but they themselves cannot exit the design.
narrative_ontology:constraint_stakeholder(literacy_acquisition_kernel__phonics_reading, advanced_early_readers, payer,
    powerless, biographical, trapped, local).

% Teacher educators, literacy specialists, and classroom teachers trained in meaning-first approaches. They sit on the losing side of adoption hearings and are rarely appointed to the panels that set approved lists. They would argue that the before-connected-text ordering narrows comprehension and motivation and that many children learn to read through rich text; they are heard in professional journals and in district pushback, not at the adoption table.
narrative_ontology:constraint_stakeholder(literacy_acquisition_kernel__phonics_reading, whole_language_educators, excluded,
    moderate, biographical, constrained, regional).

% Researchers and clinicians who measure decoding outcomes, diagnose word-level reading disability, and testify in adoption proceedings. They benefit professionally when policy aligns with their evidence, but they hold no adoption authority and their testimony is filtered through the same political process as everyone else's.
narrative_ontology:constraint_stakeholder(literacy_acquisition_kernel__phonics_reading, dyslexia_clinicians_and_reading_researchers, observer,
    moderate, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(literacy_acquisition_kernel__phonics_reading, commercial_curriculum_publishers).
narrative_ontology:fixing_cost_class(literacy_acquisition_kernel__phonics_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Establishes a shared instructional sequence and shared vocabulary for early reading, so that the same sound-letter mapping is taught in the same order across classrooms and a child who changes schools or teachers does not accumulate gaps or contradictory methods. It also gives teachers without specialist training a usable entry point into decoding instruction.
% TRANSFER_FUNCTION: Moves instructional authority and instructional minutes: from teachers' discretionary judgment into adopted programs and their prescribed scripts; from broad text engagement into decodable text; and district purchasing dollars into the publishers on approved lists. It also moves decoding skill toward children who would otherwise not acquire it.
% ABSENT_VOICES: Whole-language educators and teacher educators are largely absent from the adoption panels that write the lists. The children themselves have no seat, especially advanced readers and children with rich home text culture; librarians, special educators, and families are typically consulted late or not at all. The strongest objection not heard at the table is that a strict before-connected-text ordering may trade comprehension and motivation for decoding accuracy in the earliest grades.
% DISAPPEARANCE_RATIONALE: If the mandate vanished overnight, districts would revert to whatever their teachers and already-purchased programs do, publishers would lose multi-year contracts, and the children who decode reliably only because of the explicit sequence would lose the structure. Classroom instruction would reorganize within a year; the underlying cognitive facts about phoneme-grapheme mapping would not change.
% FOUNDING_PROBLEM: Large and unequal failure of early reading: many children left the earliest grades without reliable print-to-sound mapping, and the failure was concentrated among children with weak phonological awareness, language differences, or limited print exposure. Instruction varied enormously between classrooms, so which children learned depended substantially on the method and skill of the teacher they happened to get.
% FOUNDING_PROBLEM_CORROBORATION: Corroborated from outside the beneficiary set by longitudinal reading research linking phonemic awareness to later word reading, by dyslexia clinicians who see word-level deficits in referred children, and by national assessment data showing persistent decoding gaps. The publishers also attest it, but their attestation is discounted because they profit from the mandate; whole-language educators contest the diagnosis, arguing the founding problem was comprehension and motivation rather than decoding.
narrative_ontology:disappearance_verdict(literacy_acquisition_kernel__phonics_reading, world_rearranges).
narrative_ontology:founding_problem_status(literacy_acquisition_kernel__phonics_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(literacy_acquisition_kernel__phonics_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(literacy_acquisition_kernel__phonics_reading, 'none', 1).
narrative_ontology:epsilon_provenance(literacy_acquisition_kernel__phonics_reading, 0.45, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(literacy_acquisition_kernel__phonics_reading_tests).
:- end_tests(literacy_acquisition_kernel__phonics_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction (0.45) is moderate because the constraint genuinely produces decoding skill for children who would otherwise fail, while also transferring instructional authority and purchasing dollars to a concentrated set of programs and publishers. Suppression (0.55) is higher than extraction because persistence depends on active enforcement: approved-list funding, fidelity monitoring, and benchmark accountability, not on teachers choosing the method. Theater (0.32) is moderate: the assessments and fidelity walkthroughs measure something real, but a growing share of compliance activity defends the program's form rather than children's reading. Accessibility collapse (0.50) reflects that a teacher inside a mandated school has few method alternatives, while families with resources still have exits. Resistance (0.55) is substantial and comes mostly from the payer seats. The measurement series share one time grid at 0, 6, 12, 18, 24, and 30 so every tracked metric is authored at every examined point; the trajectory models a voluntary adoption phase hardening into a legal mandate with an enforcement apparatus. The claimed type and the metric values are authored independently: the claim is tangled rope because the coordination function is real and the extraction is real, and the metrics are what I believe is descriptively true rather than values chosen to produce that type.
 *
 * PERSPECTIVAL GAP:
 *   From the adoption authority and publisher seats the mandate is a standard: a shared sequence, measurable outcomes, and a defensible answer to public failure. From the teacher seat the same structure is a script that arrives with an evaluation attached. From the struggling-reader seat it is often the first instruction that made print make sense, and from the advanced-reader seat it is time spent waiting. The engine computes these per-seat classifications from the authored structural data; the divergence is the point, not an inconsistency.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: students with weak phonological awareness receive the sequence's skill benefit, with directionality toward the beneficiary end but damped by their trapped exit, since the constraint reaches them regardless of their preference; commercial publishers receive adoption revenue and much of the displaced instructional authority and sit nearest the beneficiary end. Targets: classroom teachers pay in autonomy and labor while holding constrained exit, since moving districts rarely changes the mandate, so their directionality sits toward the target end; advanced early readers pay in pacing and interest with trapped exit. Whole-language educators are excluded rather than coordinated or extracted: they are not in the adoption conversation. The clinician/researcher seat is analytical. No directionality overrides are authored: the structural derivation from beneficiary and victim declarations plus exit options already separates these seats, and an override keyed to a power atom would apply to both powerless seats, which have opposite relationships to the constraint.
 *
 * MANDATROPHY ANALYSIS:
 *   The risk here is mislabeling in both directions. Reading the mandate as pure coordination would ignore that its persistence depends on approved-list funding and fidelity enforcement, and that a concentrated set of publishers collects from it. Reading it as pure extraction would ignore that the decoding benefit is real and that the children it serves would on average read worse without it. Tangled rope keeps both requirements: the coordination story must be true, which the beneficiary declarations assert, and the extraction must be structurally present, which the victim declarations and the active-enforcement flag assert. The founding problem is contested rather than dead, which is why this is not a piton: the arrangement is not merely theatrical maintenance of an atrophied function.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    sibling_reading_structural_delta,
    'This constraint is one reading, phonics_reading, of the literacy_acquisition_kernel. What would the sibling readings change structurally if instantiated as their own constraints?',
    'Generate whole_language_reading, balanced_literacy_reading, and structured_literacy_reading as separate constraint stories and compare extractiveness, beneficiary and victim sets, and stakeholder directionality across the family.',
    'Instantiating whole_language_reading would likely invert the victim set: teachers become beneficiaries of professional discretion and the struggling-reader seat becomes a payer of decoding failure. Balanced_literacy_reading would split the difference, and structured_literacy_reading would widen the beneficiary set toward all students with dyslexia-adjacent profiles.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(sibling_reading_structural_delta, conceptual, 'Committer-axis uncertainty: this file is one reading of a kernel, and sibling readings would produce different structural data.').

omega_variable(
    ordering_claim_vs_explicitness,
    'Is the contestable element the necessity of explicit phonics instruction, or specifically the ordering claim that decoding instruction must precede connected text?',
    'Instructional studies that isolate sequence effects, code-first versus code-embedded in meaningful text, while holding the amount of explicit phonics constant.',
    'If ordering is not load-bearing, this reading converges toward balanced_literacy_reading and the forecloses relation to whole language softens into influence. If ordering is load-bearing, the strong reading stands and the foreclosure is genuine.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(ordering_claim_vs_explicitness, empirical, 'Where the disagreement with the siblings is actually located: necessity or sequence.').

omega_variable(
    scripted_fidelity_necessity,
    'How much of the scripted-lesson and fidelity-monitoring apparatus is required for the decoding benefit, and how much serves institutional legibility instead?',
    'Randomized or quasi-experimental comparison of scripted implementation against teacher-adaptive implementation, holding phonics content and dosage constant, with teacher autonomy measured as a separate outcome.',
    'If the benefit survives teacher-adaptive delivery, a large share of the extraction on teacher autonomy is separable from the coordination function and the teacher seat moves toward the pure-target end. If scripted delivery is necessary, that cost is part of the coordination itself.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(scripted_fidelity_necessity, empirical, 'Coordination versus extraction in the teacher-autonomy component.').

omega_variable(
    publisher_capture_in_adoption,
    'Does the mandate persist partly because approved-list adoption concentrates purchasing in a small set of publishers, rather than solely because it improves reading outcomes?',
    'Trace adoption-list composition, lobbying expenditure, and program price inflation against measured reading gains across states with and without mandated lists.',
    'Material capture would strengthen the case that the arrangement''s persistence is over-determined by its beneficiaries, and would support treating the mandate as a tangled rope whose extraction component is larger than the reading''s own framing admits.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(publisher_capture_in_adoption, empirical, 'Whether commercial beneficiaries drive persistence beyond measured efficacy.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(literacy_acquisition_kernel__phonics_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(lite_tr_t0, literacy_acquisition_kernel__phonics_reading, theater_ratio, 0, 0.15).
narrative_ontology:measurement(lite_tr_t6, literacy_acquisition_kernel__phonics_reading, theater_ratio, 6, 0.18).
narrative_ontology:measurement(lite_tr_t12, literacy_acquisition_kernel__phonics_reading, theater_ratio, 12, 0.22).
narrative_ontology:measurement(lite_tr_t18, literacy_acquisition_kernel__phonics_reading, theater_ratio, 18, 0.25).
narrative_ontology:measurement(lite_tr_t24, literacy_acquisition_kernel__phonics_reading, theater_ratio, 24, 0.29).
narrative_ontology:measurement(lite_tr_t30, literacy_acquisition_kernel__phonics_reading, theater_ratio, 30, 0.32).

% Extraction over time
narrative_ontology:measurement(lite_be_t0, literacy_acquisition_kernel__phonics_reading, base_extractiveness, 0, 0.28).
narrative_ontology:measurement(lite_be_t6, literacy_acquisition_kernel__phonics_reading, base_extractiveness, 6, 0.31).
narrative_ontology:measurement(lite_be_t12, literacy_acquisition_kernel__phonics_reading, base_extractiveness, 12, 0.35).
narrative_ontology:measurement(lite_be_t18, literacy_acquisition_kernel__phonics_reading, base_extractiveness, 18, 0.39).
narrative_ontology:measurement(lite_be_t24, literacy_acquisition_kernel__phonics_reading, base_extractiveness, 24, 0.43).
narrative_ontology:measurement(lite_be_t30, literacy_acquisition_kernel__phonics_reading, base_extractiveness, 30, 0.45).

% Suppression requirement over time
narrative_ontology:measurement(lite_su_t0, literacy_acquisition_kernel__phonics_reading, suppression_requirement, 0, 0.2).
narrative_ontology:measurement(lite_su_t6, literacy_acquisition_kernel__phonics_reading, suppression_requirement, 6, 0.28).
narrative_ontology:measurement(lite_su_t12, literacy_acquisition_kernel__phonics_reading, suppression_requirement, 12, 0.36).
narrative_ontology:measurement(lite_su_t18, literacy_acquisition_kernel__phonics_reading, suppression_requirement, 18, 0.44).
narrative_ontology:measurement(lite_su_t24, literacy_acquisition_kernel__phonics_reading, suppression_requirement, 24, 0.5).
narrative_ontology:measurement(lite_su_t30, literacy_acquisition_kernel__phonics_reading, suppression_requirement, 30, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(literacy_acquisition_kernel__phonics_reading, information_standard).
narrative_ontology:affects_constraint(literacy_acquisition_kernel__phonics_reading, literacy_acquisition_kernel__whole_language_reading).
narrative_ontology:affects_constraint(literacy_acquisition_kernel__phonics_reading, literacy_acquisition_kernel__balanced_literacy_reading).
narrative_ontology:affects_constraint(literacy_acquisition_kernel__phonics_reading, literacy_acquisition_kernel__structured_literacy_reading).

% DUAL FORMULATION NOTE:
% The literacy acquisition kernel decomposes into four readings that are structurally distinct constraints, not one constraint with a measurement parameter: phonics-first (this file), whole language (connected text first), balanced literacy (complementary), and structured literacy (cumulative, multi-component). Each has its own extractiveness, beneficiary and victim structure, and stakeholder directionality; they share a kernel and are linked here for contamination propagation, not because they are the same constraint.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
