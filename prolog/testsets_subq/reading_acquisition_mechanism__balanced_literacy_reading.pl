% ============================================================================
% CONSTRAINT STORY: reading_acquisition_mechanism__balanced_literacy_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-26
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_reading_acquisition_mechanism__balanced_literacy_reading, []).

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
    constraint_indexing:directionality_override/3,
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
 *   constraint_id: reading_acquisition_mechanism__balanced_literacy_reading
 *   human_readable: Balanced Literacy Reading Instruction Regime
 *   domain: education/literacy_pedagogy/cognitive_science
 *
 * SUMMARY:
 *   Balanced literacy is the institutional middle of elementary reading
 *   instruction: a framework in which explicit code instruction and rich
 *   engagement with authentic texts are both present in the school day, with
 *   their proportion allocated by responsive teacher judgment rather than
 *   fixed sequence. It is presented as research-based professional practice
 *   and is instantiated across a family of commercial programs, assessment
 *   systems, and teacher-education curricula. Its stated design is genuinely
 *   integrative; its observed operation is uneven, and the common failure
 *   mode is that the code component becomes incidental word work inside a
 *   meaning-first day. The story treats the framework as the standing
 *   arrangement under contest and authors its metrics from what the
 *   arrangement actually does, independently of the type claimed.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(reading_acquisition_mechanism__balanced_literacy_reading, 0.55).
domain_priors:suppression_score(reading_acquisition_mechanism__balanced_literacy_reading, 0.45).
domain_priors:theater_ratio(reading_acquisition_mechanism__balanced_literacy_reading, 0.55).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(reading_acquisition_mechanism__balanced_literacy_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(reading_acquisition_mechanism__balanced_literacy_reading, suppression_requirement, 0.45).
narrative_ontology:constraint_metric(reading_acquisition_mechanism__balanced_literacy_reading, theater_ratio, 0.55).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(reading_acquisition_mechanism__balanced_literacy_reading, accessibility_collapse, 0.4).
narrative_ontology:constraint_metric(reading_acquisition_mechanism__balanced_literacy_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(reading_acquisition_mechanism__balanced_literacy_reading, tangled_rope).
narrative_ontology:human_readable(reading_acquisition_mechanism__balanced_literacy_reading, "Balanced Literacy Reading Instruction Regime").
narrative_ontology:topic_domain(reading_acquisition_mechanism__balanced_literacy_reading, "education/literacy_pedagogy/cognitive_science").

domain_priors:requires_active_enforcement(reading_acquisition_mechanism__balanced_literacy_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(reading_acquisition_mechanism__balanced_literacy_reading, '8376e1df-3063-4f59-bb89-d11b3e9742a8').
narrative_ontology:cs_kernel_codification('8376e1df-3063-4f59-bb89-d11b3e9742a8', distributed).
narrative_ontology:cs_authority_grounding('8376e1df-3063-4f59-bb89-d11b3e9742a8', extraction).
narrative_ontology:cs_interpretation_layer_present('8376e1df-3063-4f59-bb89-d11b3e9742a8').
narrative_ontology:cs_reading_relation('8376e1df-3063-4f59-bb89-d11b3e9742a8', reading_acquisition_mechanism__phonics_reading, influences).
narrative_ontology:cs_reading_relation('8376e1df-3063-4f59-bb89-d11b3e9742a8', reading_acquisition_mechanism__whole_language_reading, forecloses).
narrative_ontology:cs_axiom('8376e1df-3063-4f59-bb89-d11b3e9742a8', foundational, integration_of_code_and_meaning_required).
narrative_ontology:cs_axiom_status(integration_of_code_and_meaning_required, holdable).
narrative_ontology:cs_axiom_grounding('8376e1df-3063-4f59-bb89-d11b3e9742a8', integration_of_code_and_meaning_required, empirically_contingent).
narrative_ontology:cs_axiom('8376e1df-3063-4f59-bb89-d11b3e9742a8', foundational, responsive_teacher_judgment_allocates_instruction).
narrative_ontology:cs_axiom_status(responsive_teacher_judgment_allocates_instruction, holdable).
narrative_ontology:cs_axiom_grounding('8376e1df-3063-4f59-bb89-d11b3e9742a8', responsive_teacher_judgment_allocates_instruction, conventional).
narrative_ontology:cs_reference_frame('8376e1df-3063-4f59-bb89-d11b3e9742a8', constructivist_meaning_first_integration).
narrative_ontology:cs_drift_state('8376e1df-3063-4f59-bb89-d11b3e9742a8', contemporary_science_of_reading_era, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('8376e1df-3063-4f59-bb89-d11b3e9742a8', '').
narrative_ontology:cs_kernel_id(reading_acquisition_mechanism__balanced_literacy_reading, reading_acquisition_mechanism).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(reading_acquisition_mechanism__balanced_literacy_reading, balanced_literacy_publishers).
narrative_ontology:constraint_beneficiary(reading_acquisition_mechanism__balanced_literacy_reading, literacy_pd_providers).
narrative_ontology:constraint_beneficiary(reading_acquisition_mechanism__balanced_literacy_reading, teacher_preparation_programs).
narrative_ontology:constraint_victim(reading_acquisition_mechanism__balanced_literacy_reading, struggling_decoders).
narrative_ontology:constraint_victim(reading_acquisition_mechanism__balanced_literacy_reading, classroom_teachers).
narrative_ontology:constraint_victim(reading_acquisition_mechanism__balanced_literacy_reading, families_of_dyslexic_children).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(reading_acquisition_mechanism__balanced_literacy_reading, classroom_teachers).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Sells leveled-text libraries, basal programs, benchmark assessments, and running-record materials into district adoptions that assume the balanced framework. Collects adoption and assessment revenue and shapes the vocabulary teachers use to describe reading. Its exit is comparatively easy: product lines can be relabeled and phonics units added without abandoning the market.
narrative_ontology:constraint_stakeholder(reading_acquisition_mechanism__balanced_literacy_reading, balanced_literacy_publishers, beneficiary,
    institutional, generational, mobile, national).

% Trains and certifies teachers and coaches in the balanced framework, often through multi-year institutes and summer workshops. Its revenue and professional standing depend on the framework remaining the standard of good practice, and it can resell services under a new label if the standard shifts.
narrative_ontology:constraint_stakeholder(reading_acquisition_mechanism__balanced_literacy_reading, literacy_pd_providers, beneficiary,
    organized, biographical, mobile, national).

% Sets coursework requirements for reading-teacher certification and accredits the programs that produce the workforce. Collects tuition and credentialing authority from the arrangement while its faculty, trained in the framework, teach it as settled. Exit is constrained: changing coursework means retraining its own faculty and conceding that prior graduates were misprepared.
narrative_ontology:constraint_stakeholder(reading_acquisition_mechanism__balanced_literacy_reading, teacher_preparation_programs, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(reading_acquisition_mechanism__balanced_literacy_reading, teacher_preparation_programs, beneficiary).

% Selects curricula and assessments, buys materials, and sets implementation expectations for their schools. They need a defensible choice that satisfies teachers, parents, and boards, and balanced literacy has long been the low-conflict default. They are now hemmed in by purchased materials, union agreements, sunk professional development, and state mandates that may contradict all of the above.
narrative_ontology:constraint_stakeholder(reading_acquisition_mechanism__balanced_literacy_reading, district_curriculum_adoption_committees, agenda_setter,
    institutional, generational, constrained, regional).

% Deliver the instruction, allocate the minutes, and are held accountable for reading outcomes. They gain a workable routine, professional belonging, and employment; they bear the cost when children fail, including unpaid intervention work, blame, and out-of-pocket training. Deviating from the adopted program means retraining and often conflict with their school's expectations.
narrative_ontology:constraint_stakeholder(reading_acquisition_mechanism__balanced_literacy_reading, classroom_teachers, payer,
    moderate, biographical, constrained, local).
narrative_ontology:stakeholder_secondary_role(reading_acquisition_mechanism__balanced_literacy_reading, classroom_teachers, beneficiary).

% Children who need explicit, systematic code instruction and are not getting enough of it. They fall behind in guided reading groups, are assigned to intervention tiers that run on the same framework that failed them, and carry the consequences: eroding self-concept, referral to special education, and a literacy gap that outlasts school. They have no exit of their own and no voice in the adoption decisions that shape their instruction.
narrative_ontology:constraint_stakeholder(reading_acquisition_mechanism__balanced_literacy_reading, struggling_decoders, payer,
    powerless, biographical, trapped, local).

% Recognize the failure early, often pay privately for testing and structured tutoring, and advocate through organized parent networks. They can move districts or pay for alternatives at real cost, but cannot change the classroom method directly; their pressure becomes visible only after years of struggle.
narrative_ontology:constraint_stakeholder(reading_acquisition_mechanism__balanced_literacy_reading, families_of_dyslexic_children, payer,
    organized, biographical, constrained, regional).

% Study how children acquire decoding skill and which interventions work. Their findings have challenged the framework for decades while they held no authority over adoption, credentialing, or purchasing; they observe the arrangement and testify into it when invited.
narrative_ontology:constraint_stakeholder(reading_acquisition_mechanism__balanced_literacy_reading, cognitive_reading_researchers, observer,
    analytical, generational, analytical, national).

% Set licensure requirements, approve curricula, and increasingly mandate structured-literacy compliance, while still operating teacher-preparation pipelines and assessment contracts built around balanced practice. They hold real authority but are constrained by teacher supply, vendor contracts, and the implementation capacity of the districts they regulate.
narrative_ontology:constraint_stakeholder(reading_acquisition_mechanism__balanced_literacy_reading, state_education_agencies, agenda_setter,
    institutional, generational, constrained, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(reading_acquisition_mechanism__balanced_literacy_reading, balanced_literacy_publishers).
narrative_ontology:fixing_cost_class(reading_acquisition_mechanism__balanced_literacy_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a single workable classroom framework that attends to both meaning and code for a heterogeneous class of children, and coordinates a shared professional vocabulary, leveled assessment system, and curricular sequence across a decentralized workforce of teachers trained in vastly uneven ways.
% TRANSFER_FUNCTION: Moves instructional time, district adoption budgets, professional-development dollars, and certification authority from public classrooms toward curriculum publishers, PD vendors, and teacher-education programs; and transfers the cost of method failure onto the children whose code instruction is thinnest, typically those without home supplementation.
% ABSENT_VOICES: Children who fail to decode are not in the room when curricula are adopted or credentialing requirements are set; their interests arrive late and mediated by parents, and only parents with resources and organizational capacity can press them effectively. Cognitive-science reading researchers were largely excluded from teacher-education and adoption circles for decades. Vendor competitive interests are voiced only through procurement, never as testimony about children.
% DISAPPEARANCE_RATIONALE: If the framework and its institutional apparatus vanished overnight, districts would need a new default, thousands of teachers would need retraining, published materials and assessments would be obsolete, and teacher-preparation curricula would be rewritten. The underlying learning problem would be unchanged, but the entire organization of elementary reading instruction would have to be rebuilt around something else.
% FOUNDING_PROBLEM: In the 1990s the reading wars left schools caught between phonics-first mandates and whole-language orthodoxy, with poor and unequal outcomes, especially for disadvantaged children. Balanced literacy was built as a negotiated synthesis that would keep authentic literature and meaning central while embedding explicit code instruction in context, and would give teachers a responsive, judgment-based framework rather than a fixed sequence.
% FOUNDING_PROBLEM_CORROBORATION: The framework's own institutions (teacher-education bodies, publishers, professional literacy associations) attest that the reconciliation problem is still live and the compromise still necessary. From outside the beneficiary set, the National Reading Panel (2000) and later cognitive-science literature attested that embedded, non-systematic phonics is not equivalent to systematic instruction; parent advocacy organizations and state legislatures attested the practical failure; NAEP subgroup results corroborate persistent decoding gaps. No source outside the benefiting parties attests that the founding problem was solved as designed.
narrative_ontology:disappearance_verdict(reading_acquisition_mechanism__balanced_literacy_reading, world_rearranges).
narrative_ontology:founding_problem_status(reading_acquisition_mechanism__balanced_literacy_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(reading_acquisition_mechanism__balanced_literacy_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(reading_acquisition_mechanism__balanced_literacy_reading, 'none', 1).
narrative_ontology:epsilon_provenance(reading_acquisition_mechanism__balanced_literacy_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(reading_acquisition_mechanism__balanced_literacy_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(reading_acquisition_mechanism__balanced_literacy_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(reading_acquisition_mechanism__balanced_literacy_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The framework is claimed as tangled_rope because it does deliver a real coordination service (a workable integrated routine, shared professional vocabulary, leveled assessment) while collecting asymmetric benefit from a captive adoption market and shifting the cost of method failure onto the children whose code instruction is thinnest. Metrics are authored independently of that claim. Extractiveness 0.55: substantial transfer of public and family resources to publishers, PD vendors, and teacher-education programs, plus real instructional harm, bounded by the fact that most children do learn to read in these classrooms and the materials are not worthless. Suppression 0.45: no strong coercion, but credentialing, curriculum lock-in, purchased materials, and professional norms make teacher deviation costly, while families with money can exit. Theater ratio 0.55: above the substitution line because the 'balanced' label is often carried by practice that is predominantly meaning-first with incidental phonics; it is an average over a wide fidelity distribution, and the low-fidelity tail is where the label does the most work. Accessibility collapse 0.40: understanding the constraint does not remove alternatives - structured-literacy methods are widely available and legislatively mandated in many jurisdictions - but they remain expensive to implement. Resistance 0.60: sustained and increasingly effective pressure from parent advocates, cognitive scientists, and legislators. The temporal series runs on one shared grid (0/6/12/18/24/30 of a normalized thirty-year span) and records extractiveness and theater rising as the framework matured and its phonics component became more incidental, suppression hardening through the adoption and PD expansion of the 2000s and easing slightly after structured-literacy legislation. All values are authored judgments from the historical record, not instrument readings; no measurement basis is claimed.
 *
 * PERSPECTIVAL GAP:
 *   From the publisher, PD, and teacher-education seats this is professional infrastructure that solves a real classroom problem and is validated by its own research tradition. From the child's seat it is a slow denial of the one component they need most, delivered in a system where the same framework owns the intervention tiers, so there is no internal escape. From the teacher's seat it is simultaneously livelihood and trap: measured on outcomes they lack training and materials to produce. A further gap runs between the framework's defenders, who locate failure in implementation fidelity, and external observers, who locate it in the design's subordination of code to meaning. The engine computes these divergences from power and exit structure; the authored claim does not adjudicate among them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiary seats: publishers, PD providers, and teacher-education programs collect revenue, status, and credentialing authority; their d sits near the beneficiary end, and publishers face mobile exits because products can be relabeled. Target seats: struggling decoders (powerless, trapped) sit nearest the full-target end; families of dyslexic children carry costs with constrained exit and organized voice. Classroom teachers are the mixed case - they bear accountability, training expense, and blame while gaining employment, belonging, and a routine that works for many children - which is why the moderate-power seat is overridden from the payer-derived target value toward symmetry (0.55). Agenda setters (teacher-education programs, adoption committees, state agencies) administer the arrangement but are themselves constrained by the apparatus; researchers are analytical observers with no operational stake.
 *
 * MANDATROPHY ANALYSIS:
 *   Mislabeling is a risk in both directions. Treating this as pure extraction would erase a genuine coordination service: a synthesis that keeps literature and meaning central is not nothing, and many children do learn under it. Treating it as pure coordination would erase the asymmetric benefit structure: the framework's vagueness about phonics is functional for the institutions whose products and authority depend on it, because a vague standard is both unfalsifiable and salable. The question that decides the classification is separability - whether a systematic code component could be added without dismantling the literature-rich classroom. If it could, the extraction is riding on coordination that would survive without it; if it could not, part of the measured extraction is the price of the coordination itself.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    balanced_label_vs_practice_fidelity,
    'Does the balanced framework''s phonics component remain systematic under ordinary implementation, or does it collapse into incidental code instruction?',
    'Classroom observation audits measuring minutes and sequence of explicit code instruction in balanced-labeled classrooms, compared against the framework''s stated design.',
    'If phonics is incidental in practice, the coordination claim is largely cover and the structural data should move toward the pure-extraction end; if systematic, the hybrid is genuine and extraction is bounded by a real coordination service.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(balanced_label_vs_practice_fidelity, empirical, 'Whether the balanced synthesis survives implementation or collapses to meaning-first practice.').

omega_variable(
    kernel_reading_location,
    'Where is the disagreement among readings of this kernel located: in the necessity of code instruction, in its sufficiency, or in how code and meaning are sequenced?',
    'Compare the readings'' structural data: if they differ mainly in the allocation and sequencing of instructional time, the disagreement is sequencing; if they differ in whether explicit code instruction is required at all, it is necessity.',
    'This reading''s identity as an integration claim depends on the disagreement being about sequencing; if the disagreement is about necessity, this reading is a compromise description rather than a distinct mechanism.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Locates the kernel disagreement for this reading.').

omega_variable(
    cs_framing_expertise_vs_extraction,
    'Is the authority that adjudicates ''what counts as balanced'' professional expertise (teacher educators, literacy researchers) or an extraction apparatus (publishers, PD vendors, accreditors)?',
    'Trace who actually revises the framework: if revisions follow research consensus, expertise; if they follow market and adoption incentives, extraction.',
    'The two framings produce different commitment-system patterns: expertise grounding yields a different interpretation-layer analysis than extraction grounding, and the classification of the authority''s legitimacy changes accordingly.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(cs_framing_expertise_vs_extraction, conceptual, 'Under-determination of the CS authority framing.').

omega_variable(
    suppression_structural_or_internalized,
    'Is the pressure to retain balanced practice structural (credentialing, adoption lock-in, purchased materials) or internalized (teachers'' professional identity and belief in the framework)?',
    'Post-mandate trajectory: if practice persists after structured-literacy legislation removes the structural requirement, the residual is internalized.',
    'If internalized, effective suppression is higher than the structural measure suggests and travels with teachers through policy change; if structural, legislation should shift practice within a teacher generation.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_structural_or_internalized, empirical, 'Structural vs. internalized suppression in the balanced literacy regime.').

omega_variable(
    marginal_service_vs_rent,
    'How much of publisher and PD revenue corresponds to genuine service (materials, training, assessment) versus rent collected from a captive adoption market?',
    'Cost-structure disclosure, or comparison against instructional-material markets where buyers are not captive.',
    'A wide rent share supports higher extraction and a more central beneficiary seat; a narrow share supports the coordination framing and lowers effective extraction.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(marginal_service_vs_rent, empirical, 'Whether the institutional receipts are payment for service or rent.').

omega_variable(
    outcome_attribution_to_framework,
    'How much of the observed reading-failure distribution is attributable to this framework versus poverty, school funding, and home literacy environment?',
    'Quasi-experimental comparison of curricula holding demographics constant, with subgroup analysis of children who enter with fewer home supports.',
    'If most failure variance is socioeconomic, the extraction attributed to this constraint is overstated; if the method is a large independent contributor, it is understated and the victim seats are more sharply defined.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(outcome_attribution_to_framework, empirical, 'Attribution of reading outcomes to framework versus background factors.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(reading_acquisition_mechanism__balanced_literacy_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(read_tr_t0, reading_acquisition_mechanism__balanced_literacy_reading, theater_ratio, 0, 0.28).
narrative_ontology:measurement(read_tr_t6, reading_acquisition_mechanism__balanced_literacy_reading, theater_ratio, 6, 0.35).
narrative_ontology:measurement(read_tr_t12, reading_acquisition_mechanism__balanced_literacy_reading, theater_ratio, 12, 0.43).
narrative_ontology:measurement(read_tr_t18, reading_acquisition_mechanism__balanced_literacy_reading, theater_ratio, 18, 0.49).
narrative_ontology:measurement(read_tr_t24, reading_acquisition_mechanism__balanced_literacy_reading, theater_ratio, 24, 0.53).
narrative_ontology:measurement(read_tr_t30, reading_acquisition_mechanism__balanced_literacy_reading, theater_ratio, 30, 0.55).

% Extraction over time
narrative_ontology:measurement(read_be_t0, reading_acquisition_mechanism__balanced_literacy_reading, base_extractiveness, 0, 0.38).
narrative_ontology:measurement(read_be_t6, reading_acquisition_mechanism__balanced_literacy_reading, base_extractiveness, 6, 0.45).
narrative_ontology:measurement(read_be_t12, reading_acquisition_mechanism__balanced_literacy_reading, base_extractiveness, 12, 0.5).
narrative_ontology:measurement(read_be_t18, reading_acquisition_mechanism__balanced_literacy_reading, base_extractiveness, 18, 0.54).
narrative_ontology:measurement(read_be_t24, reading_acquisition_mechanism__balanced_literacy_reading, base_extractiveness, 24, 0.55).
narrative_ontology:measurement(read_be_t30, reading_acquisition_mechanism__balanced_literacy_reading, base_extractiveness, 30, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(read_su_t0, reading_acquisition_mechanism__balanced_literacy_reading, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(read_su_t6, reading_acquisition_mechanism__balanced_literacy_reading, suppression_requirement, 6, 0.37).
narrative_ontology:measurement(read_su_t12, reading_acquisition_mechanism__balanced_literacy_reading, suppression_requirement, 12, 0.43).
narrative_ontology:measurement(read_su_t18, reading_acquisition_mechanism__balanced_literacy_reading, suppression_requirement, 18, 0.47).
narrative_ontology:measurement(read_su_t24, reading_acquisition_mechanism__balanced_literacy_reading, suppression_requirement, 24, 0.46).
narrative_ontology:measurement(read_su_t30, reading_acquisition_mechanism__balanced_literacy_reading, suppression_requirement, 30, 0.45).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(reading_acquisition_mechanism__balanced_literacy_reading, identity_coordination).
narrative_ontology:affects_constraint(reading_acquisition_mechanism__balanced_literacy_reading, reading_acquisition_mechanism__phonics_reading).
narrative_ontology:affects_constraint(reading_acquisition_mechanism__balanced_literacy_reading, reading_acquisition_mechanism__whole_language_reading).

% DUAL FORMULATION NOTE:
% This constraint is one member of the kernel family `reading_acquisition_mechanism` (siblings: `reading_acquisition_mechanism__phonics_reading`, `reading_acquisition_mechanism__whole_language_reading`). Each reading is authored as its own epsilon-invariant constraint: the readings differ in what they claim the mechanism IS, so they are separate constraints rather than one constraint seen from different angles. The edges here record institutional influence - balanced literacy shapes the operating environment in which the sibling readings are implemented and legitimized - not logical containment.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(reading_acquisition_mechanism__balanced_literacy_reading, moderate, 0.55).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
