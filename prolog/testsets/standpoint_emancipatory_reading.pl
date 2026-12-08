% ============================================================================
% CONSTRAINT STORY: standpoint_emancipatory_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_standpoint_emancipatory_reading, []).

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
    narrative_ontology:boltzmann_floor_override/2,
    constraint_indexing:constraint_classification/3,
    narrative_ontology:constraint_stakeholder/7,
    narrative_ontology:stakeholder_secondary_role/3,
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
 *   constraint_id: standpoint_emancipatory_reading
 *   human_readable: Standpoint Objectivity as Collective Emancipatory Achievement
 *   domain: epistemology/philosophy_of_social_science
 *
 * SUMMARY:
 *   Standpoint theory holds that subordinated social positions can generate
 *   epistemically superior accounts of social reality, but only once the
 *   partiality built into any situated perspective — including the
 *   subordinated one — is corrected. This reading of what 'correction' means
 *   insists it cannot be done by an individual, however careful, applying a
 *   procedure. It must be done collectively, by people who share a structural
 *   position, arguing and organizing together, with emancipation (not merely
 *   more accurate belief) as the aim. This has real coordination value — it
 *   catches structural blind spots invisible to solo reflection — but it also
 *   extracts legitimacy from individual and procedural correction efforts,
 *   concentrating epistemic authority in organized collectives and the
 *   scholars positioned to interpret them.
 *
 * KEY AGENTS:
 *   - organized_subordinated_collectives: primary beneficiary (organized/constrained) — their corrected standpoint is validated as the paradigm case
 *   - standpoint_theory_scholars: secondary beneficiary (moderate/mobile) — gain disciplinary authority interpreting collective processes
 *   - isolated_individual_knowers: primary target (powerless/trapped) — private correction delegitimized for lacking collective form
 *   - procedural_bias_correction_adopters: secondary target (moderate/constrained) — individual debiasing procedures devalued as 'private substitutes'
 *   - convergentist_and_practice_theorists: excluded — sidelined rival framings not given voice inside this reading's own terms
 *   - philosophy_of_science_observers: analytical observer — surveys all four kernel readings
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(standpoint_emancipatory_reading, 0.58).
domain_priors:suppression_score(standpoint_emancipatory_reading, 0.52).
domain_priors:theater_ratio(standpoint_emancipatory_reading, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(standpoint_emancipatory_reading, extractiveness, 0.58).
narrative_ontology:constraint_metric(standpoint_emancipatory_reading, suppression_requirement, 0.52).
narrative_ontology:constraint_metric(standpoint_emancipatory_reading, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(standpoint_emancipatory_reading, accessibility_collapse, 0.42).
narrative_ontology:constraint_metric(standpoint_emancipatory_reading, resistance, 0.68).

% --- Constraint claim ---
narrative_ontology:constraint_claim(standpoint_emancipatory_reading, tangled_rope).
narrative_ontology:human_readable(standpoint_emancipatory_reading, "Standpoint Objectivity as Collective Emancipatory Achievement").
narrative_ontology:topic_domain(standpoint_emancipatory_reading, "epistemology/philosophy_of_social_science").

domain_priors:requires_active_enforcement(standpoint_emancipatory_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(standpoint_emancipatory_reading, '45ff23b5-d3cd-449d-95dc-fa439038f810').
narrative_ontology:cs_kernel_codification('45ff23b5-d3cd-449d-95dc-fa439038f810', distributed).
narrative_ontology:cs_authority_grounding('45ff23b5-d3cd-449d-95dc-fa439038f810', practice).
narrative_ontology:cs_interpretation_layer_present('45ff23b5-d3cd-449d-95dc-fa439038f810').
narrative_ontology:cs_reading_relation('45ff23b5-d3cd-449d-95dc-fa439038f810', standpoint_emancipatory_reading__convergentist_reading, coexists_with).
narrative_ontology:cs_reading_relation('45ff23b5-d3cd-449d-95dc-fa439038f810', standpoint_emancipatory_reading__practice_reading, influences).
narrative_ontology:cs_reading_relation('45ff23b5-d3cd-449d-95dc-fa439038f810', standpoint_emancipatory_reading__haackian_access_reading, forecloses).
narrative_ontology:cs_axiom('45ff23b5-d3cd-449d-95dc-fa439038f810', foundational, correction_unit_is_collective_not_individual).
narrative_ontology:cs_axiom_status(correction_unit_is_collective_not_individual, holdable).
narrative_ontology:cs_axiom_grounding('45ff23b5-d3cd-449d-95dc-fa439038f810', correction_unit_is_collective_not_individual, conventional).
narrative_ontology:cs_axiom('45ff23b5-d3cd-449d-95dc-fa439038f810', foundational, emancipation_is_constitutive_of_genuine_correction).
narrative_ontology:cs_axiom_status(emancipation_is_constitutive_of_genuine_correction, holdable).
narrative_ontology:cs_axiom_grounding('45ff23b5-d3cd-449d-95dc-fa439038f810', emancipation_is_constitutive_of_genuine_correction, deontological).
narrative_ontology:cs_reference_frame('45ff23b5-d3cd-449d-95dc-fa439038f810', individual_cognitive_bias_correction_model).
narrative_ontology:cs_drift_state('45ff23b5-d3cd-449d-95dc-fa439038f810', contemporary_standpoint_theory_consolidation, gap(repudiation_pressure, substantial, true)).
narrative_ontology:cs_created_at('45ff23b5-d3cd-449d-95dc-fa439038f810', '').
narrative_ontology:cs_kernel_id(standpoint_emancipatory_reading, objectivity_ideal).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(standpoint_emancipatory_reading, organized_subordinated_collectives).
narrative_ontology:constraint_beneficiary(standpoint_emancipatory_reading, standpoint_theory_scholars).
narrative_ontology:constraint_victim(standpoint_emancipatory_reading, isolated_individual_knowers).
narrative_ontology:constraint_victim(standpoint_emancipatory_reading, procedural_bias_correction_adopters).
narrative_ontology:constraint_vindicates(standpoint_emancipatory_reading, objectivity_is_achieved_not_given).
narrative_ontology:constraint_vindicates(standpoint_emancipatory_reading, correction_requires_collective_political_struggle).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Groups of subordinated knowers (labor movements, feminist consciousness-raising groups, disability rights collectives) who build shared analytical frameworks through sustained argument and political organizing. Their corrected standpoint is credited to the collective process itself, not to any single analyst's procedure; the constraint licenses their claims to superior objectivity as achievements of struggle rather than individual insight.
narrative_ontology:constraint_stakeholder(standpoint_emancipatory_reading, organized_subordinated_collectives, beneficiary,
    organized, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(standpoint_emancipatory_reading, organized_subordinated_collectives, agenda_setter).

% Academics who theorize and credential the collective-emancipatory account of standpoint correction. They gain disciplinary standing, citations, and a defensible position against individualist rivals by insisting correction cannot be achieved solo. Their professional position benefits from the framework's insistence that the unit of correction is the group, which only scholars embedded in or allied with movements can properly interpret.
narrative_ontology:constraint_stakeholder(standpoint_emancipatory_reading, standpoint_theory_scholars, beneficiary,
    moderate, biographical, mobile, global).

% A subordinated individual who has arrived at a corrected, less partial view of their situation through private reflection, dialogue with a few trusted others, or therapy, but lacks access to an organized collective or movement. Under this reading, their private correction does not count as the real thing — it is not emancipatory because it was not won through collective political struggle. They bear the cost of having their epistemic achievement delegitimized for lacking the right social form.
narrative_ontology:constraint_stakeholder(standpoint_emancipatory_reading, isolated_individual_knowers, payer,
    powerless, biographical, trapped, local).

% Researchers, journalists, and institutional actors who adopt structured debiasing procedures, checklists, or individual seat-card style self-correction tools to reduce partiality in their judgments. This reading treats their procedural achievements as a 'private substitute' for the real collective-political work, devaluing their labor and institutional investment even when it demonstrably reduces measured bias in their output.
narrative_ontology:constraint_stakeholder(standpoint_emancipatory_reading, procedural_bias_correction_adopters, payer,
    moderate, biographical, constrained, national).

% Philosophers of science who hold that objectivity is approached through convergent inquiry or through disciplined individual/professional practice rather than collective political struggle. Their framework is not refuted here but is structurally sidelined by this reading's insistence that the unit of correction is the group — they would object that this collapses a conceptual distinction (bias correction) into a political one (emancipation), but they are not given voice within this reading's own terms.
narrative_ontology:constraint_stakeholder(standpoint_emancipatory_reading, convergentist_and_practice_theorists, excluded,
    moderate, generational, mobile, global).

% Scholars of epistemology surveying all four readings of the objectivity_ideal kernel, documenting where the emancipatory reading diverges from convergentist, practice-based, and Haackian access-based accounts, and noting the partial concession to this reading found in adjacent literature.
narrative_ontology:constraint_stakeholder(standpoint_emancipatory_reading, philosophy_of_science_observers, observer,
    analytical, civilizational, analytical, universal).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Coordinates subordinated knowers into shared analytical and political frameworks so that partiality produced by structural position (rather than individual error) can be identified and corrected collectively — solving a genuine problem that individual introspection alone cannot solve, since the blind spots of a social position are often invisible from within that position alone.
% TRANSFER_FUNCTION: Moves epistemic authority and legitimacy away from individual procedural correction (checklists, solo reflection, bias-mitigation protocols) and toward organized collectives and the scholars who interpret them; moves credibility from isolated subordinated knowers to those embedded in or affiliated with movements.
% ABSENT_VOICES: Convergentist and practice-based philosophers of science would object that collapsing bias-correction into political emancipation conflates two distinct projects, one epistemic and one normative-political; they are not part of the emancipatory reading's own deliberative process and so do not get to contest the framing from inside it. Isolated individual knowers without access to organized collectives have no forum within this reading to have their private corrections recognized as achievements at all.
% DISAPPEARANCE_RATIONALE: If this reading of objectivity vanished, standpoint theory would lose its distinctive insistence that correction is collective and political rather than individual or purely procedural — some scholars would say the underlying insight (structural position shapes and can correct partiality) survives under the convergentist or practice readings, while others within the standpoint tradition would say the emancipatory core, and the political stakes it protects, would be lost entirely.
% FOUNDING_PROBLEM: Individual and procedural accounts of bias correction (checklists, blind review, structured debiasing) were treating partiality as a private cognitive defect correctable by a lone analyst following a method, when the relevant partiality was often structural and invisible from a privileged vantage point — correctable only by those differently situated, acting together.
% FOUNDING_PROBLEM_CORROBORATION: Standpoint theorists and organized collectives themselves attest the founding problem remains live, citing continuing structural blindness in institutions that rely on individual-level debiasing procedures. Outside corroboration is thinner: some philosophers of science sympathetic to practice-based or convergentist accounts (the very siblings this reading sidelines) concede a narrower point — that social position can generate otherwise-inaccessible correctives — without conceding that the correction must be collective and political rather than individual or procedural; this partial, hedged concession (noted in adjacent literature, e.g. the paper's own Section 10.5) is the closest thing to outside corroboration this reading has.
narrative_ontology:disappearance_verdict(standpoint_emancipatory_reading, contested).
narrative_ontology:founding_problem_status(standpoint_emancipatory_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(standpoint_emancipatory_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-07',
    'unspecified', 'agent/example_platform_commission.json',
    'claude-sonnet-5', 'unspecified').
narrative_ontology:story_seed(standpoint_emancipatory_reading, 'none', 1).
narrative_ontology:epsilon_provenance(standpoint_emancipatory_reading, 0.58, 'claude-sonnet-5', 'seated_skepticism_2026_20261207_230032', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(standpoint_emancipatory_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(standpoint_emancipatory_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(standpoint_emancipatory_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate-high (0.58) because the reading's authority is real (structural blind spots are a genuine phenomenon) but its exclusive claim on 'real' correction delegitimizes adjacent epistemic labor — individual reflection and procedural debiasing — without engaging their arguments, which functions as an extraction of legitimacy rather than a refutation. Suppression (0.52) reflects the active work required to maintain the collective-only framing against competing accounts that would recognize individual or procedural correction as partial successes; this is not passive consensus but requires ongoing argumentative and institutional defense. Theater ratio is low-moderate (0.30) — most of the framework's activity is genuine theoretical and political work, though some credentialing activity (scholars citing movement-adjacency as epistemic warrant) is more performative than substantive. Accessibility collapse is moderate (0.42): other accounts of objectivity remain available and contested, this reading has not foreclosed them, only sidelined them within its own frame. Resistance is high (0.68) because rival readings (convergentist, practice-based, Haackian) actively contest this account in the literature.
 *
 * PERSPECTIVAL GAP:
 *   From inside an organized collective, the arrangement reads as rope: a hard-won coordination achievement against real structural blindness, with no exploitation — everyone in the collective benefits from the shared corrective work. From the seat of an isolated individual knower or a procedural-debiasing adopter, the same framework reads as extractive: their independently-produced correction is not recognized as real correction at all, purely because of its social form, which is a cost imposed without any corresponding voice in the matter. The engine should compute these as structurally different experiences of the same arrangement, which is exactly the signature of a tangled rope rather than a pure rope or pure snare.
 *
 * DIRECTIONALITY LOGIC:
 *   Organized subordinated collectives and the scholars who theorize them sit near the beneficiary end: the reading validates their mode of knowledge-production as uniquely legitimate, and scholars gain interpretive authority over what counts as genuine collective process. Isolated individual knowers and procedural-correction adopters sit near the target end: their achievements are structurally devalued for lacking the right social form, regardless of the accuracy or utility of what they produced. This maps a real asymmetry — the reading's exclusive insistence on collective political process as the only route to corrected objectivity extracts legitimacy from alternative correction pathways even where those pathways independently reduce partiality.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem (structural blindness invisible to lone individual reflection) remains partly live — this is not mandatrophy in the classic degraded-function sense. But the reading's exclusive claim that ONLY collective political struggle counts as genuine correction has outrun what the founding problem strictly requires: a sophisticated individual applying a debiasing procedure informed by standpoint insights, or a small dialogic group short of organized political struggle, may achieve real correction that this reading refuses to recognize. The classification as tangled_rope rather than snare preserves the genuine coordination function (collective correction catches what individuals miss) while flagging the asymmetric cost imposed on non-collective correction efforts — a straightforward snare reading would miss the real epistemic achievement collectives make possible; a straightforward rope reading would miss the delegitimizing cost to excluded correction modes.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    individual_vs_collective_correction_boundary,
    'Can an individual, suitably informed by standpoint-theoretic insights and engaged in sustained self-interrogation or small-scale dialogue short of organized political struggle, achieve genuinely corrected (non-partial) belief, or is collective political struggle a strict necessary condition?',
    'Comparative case studies of documented instances of individual standpoint-informed correction (e.g., solo activists, isolated whistleblowers who arrived at structurally accurate accounts without movement backing) assessed against instances of collectively-achieved correction for differences in accuracy, durability, or practical efficacy.',
    'If individual correction can succeed without collective struggle, this reading''s exclusive claim is overbroad and the constraint shifts toward a tangled_rope with a narrower legitimate coordination core; if collective struggle is strictly necessary, the reading''s claim is vindicated and the extraction from individual knowers is better described as a correct diagnosis rather than an unwarranted cost.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(individual_vs_collective_correction_boundary, conceptual, 'Whether collective political struggle is strictly necessary for correction or merely one sufficient and especially reliable route among several.').

omega_variable(
    kernel_reading_distinctness,
    'Is the emancipatory reading of objectivity genuinely structurally distinct from the convergentist, practice-based, and Haackian readings, or do they converge on the same underlying epistemic content once terminological differences are stripped away?',
    'Cross-reading analysis of whether a case correctly resolved under one reading (e.g., a convergentist account of a corrected scientific consensus) would be resolved identically, differently, or indeterminately under the emancipatory reading''s own criteria.',
    'If the readings converge in practice, they are notational variants and should be merged into a single constraint; the partial concession in Section 10.5-style literature (acknowledging this reading is partly right without adopting it) is cited as evidence the readings are NOT mere notational variants — they produce different verdicts in at least some cases, which is why this constraint is authored separately per the ε-invariance principle.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_distinctness, conceptual, 'Whether the four kernel readings are genuinely distinct constraints or convergent restatements, bearing on whether decomposition into separate stories is warranted.').

omega_variable(
    emancipation_vs_accuracy_conflation,
    'Does this reading conflate two distinct goals — reducing epistemic partiality (an epistemic goal) and achieving political emancipation (a normative-political goal) — in a way that smuggles political commitments into what is presented as an epistemological claim?',
    'Examine cases where collective political struggle produced emancipatory political outcomes without measurably reducing epistemic partiality (or vice versa) to test whether the two goals are empirically or conceptually separable.',
    'If separable, the reading''s bundling of emancipation with correction is a substantive (and contestable) normative addition, not a conceptual discovery about objectivity — this would strengthen the case that procedural_bias_correction_adopters are unfairly delegitimized for pursuing the epistemic goal without the political one.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(emancipation_vs_accuracy_conflation, conceptual, 'Whether epistemic correction and political emancipation are conceptually fused or merely contingently associated in this reading.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(standpoint_emancipatory_reading, 0, 40).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(stan_tr_t0, standpoint_emancipatory_reading, theater_ratio, 0, 0.12).
narrative_ontology:measurement(stan_tr_t8, standpoint_emancipatory_reading, theater_ratio, 8, 0.16).
narrative_ontology:measurement(stan_tr_t16, standpoint_emancipatory_reading, theater_ratio, 16, 0.2).
narrative_ontology:measurement(stan_tr_t24, standpoint_emancipatory_reading, theater_ratio, 24, 0.24).
narrative_ontology:measurement(stan_tr_t32, standpoint_emancipatory_reading, theater_ratio, 32, 0.27).
narrative_ontology:measurement(stan_tr_t40, standpoint_emancipatory_reading, theater_ratio, 40, 0.3).

% Extraction over time
narrative_ontology:measurement(stan_be_t0, standpoint_emancipatory_reading, base_extractiveness, 0, 0.35).
narrative_ontology:measurement(stan_be_t8, standpoint_emancipatory_reading, base_extractiveness, 8, 0.42).
narrative_ontology:measurement(stan_be_t16, standpoint_emancipatory_reading, base_extractiveness, 16, 0.48).
narrative_ontology:measurement(stan_be_t24, standpoint_emancipatory_reading, base_extractiveness, 24, 0.53).
narrative_ontology:measurement(stan_be_t32, standpoint_emancipatory_reading, base_extractiveness, 32, 0.56).
narrative_ontology:measurement(stan_be_t40, standpoint_emancipatory_reading, base_extractiveness, 40, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(stan_su_t0, standpoint_emancipatory_reading, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(stan_su_t8, standpoint_emancipatory_reading, suppression_requirement, 8, 0.36).
narrative_ontology:measurement(stan_su_t16, standpoint_emancipatory_reading, suppression_requirement, 16, 0.42).
narrative_ontology:measurement(stan_su_t24, standpoint_emancipatory_reading, suppression_requirement, 24, 0.46).
narrative_ontology:measurement(stan_su_t32, standpoint_emancipatory_reading, suppression_requirement, 32, 0.49).
narrative_ontology:measurement(stan_su_t40, standpoint_emancipatory_reading, suppression_requirement, 40, 0.52).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(standpoint_emancipatory_reading, identity_coordination).
narrative_ontology:boltzmann_floor_override(standpoint_emancipatory_reading, 0.1).
narrative_ontology:affects_constraint(standpoint_emancipatory_reading, convergentist_reading).
narrative_ontology:affects_constraint(standpoint_emancipatory_reading, practice_reading).
narrative_ontology:affects_constraint(standpoint_emancipatory_reading, haackian_access_reading).

% DUAL FORMULATION NOTE:
% This constraint is one of four stories decomposing the colloquial label 'the objectivity ideal' / 'standpoint epistemology's account of correction' per the ε-invariance principle. convergentist_reading, practice_reading, and haackian_access_reading are siblings sharing the same kernel_id (objectivity_ideal) but instantiating structurally distinct claims about what correcting for partiality requires — individual convergent inquiry, disciplined professional practice, warranted evidential access, or (this story) collective political emancipation. Each sibling authors its own epsilon, stakeholders, and classification; none is a measurement of this one under a different observable. The partial textual concession to this reading found in adjacent literature (without full adoption) is evidence the readings produce genuinely different verdicts in at least some cases, which is the authoring justification for decomposition rather than a single hedged story.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
