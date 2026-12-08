% ============================================================================
% CONSTRAINT STORY: convergentist_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_convergentist_reading, []).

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
    narrative_ontology:boltzmann_floor_override/2,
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
 *   constraint_id: convergentist_reading
 *   human_readable: Convergentist Reading of the Objectivity Ideal (Nagel's View from Further Out)
 *   domain: epistemology/philosophy_of_social_science
 *
 * SUMMARY:
 *   This constraint instantiates one reading of the contested 'objectivity
 *   ideal' kernel: the convergentist reading, in which objectivity is a place
 *   reached by repeated stepping-back — incorporating one's own standpoint as
 *   one object among others within a wider conception (Nagel's 'view from
 *   nowhere' procedure, moderated). On this reading, partiality is a
 *   correctable defect of insufficient decentering, not a structural ceiling
 *   on what any account can achieve. The reading licenses institutions to
 *   issue terminal verdicts ('we have now corrected for position') and places
 *   the burden of further correction on whoever still disagrees after the
 *   procedure has been applied, with no inherent asymmetry presumed between
 *   the institution running the procedure and those subject to its verdicts.
 *   Sibling readings of the same kernel — the practice reading, the
 *   standpoint-emancipatory reading, and the Haackian access reading — are
 *   separate constraints (not described here) that handle residual
 *   disagreement, institutional burden, and the possibility of a structural
 *   ceiling very differently. This story is only about the convergentist
 *   reading as applied by its own adjudicating institutions.
 *
 * KEY AGENTS:
 *   - credentialed_disciplinary_gatekeepers: Primary agenda-setter (institutional/arbitrage) — administers the stepping-back procedure and certifies decentering
 *   - institutions_adjudicating_terminal_objectivity_verdicts: Primary beneficiary (institutional/arbitrage) — collects legitimacy from issuing terminal verdicts
 *   - standpoint_researchers_dismissed_as_insufficiently_decentered: Primary target (moderate/constrained) — bears the burden of residual dissent
 *   - marginalized_knowers_whose_residual_dissent_reads_as_remaining_bias: Secondary target (powerless/trapped) — bears the heaviest version of the burden
 *   - philosophers_of_objectivity: Analytical observer — articulates the procedure without adjudicating disputes
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(convergentist_reading, 0.52).
domain_priors:suppression_score(convergentist_reading, 0.58).
domain_priors:theater_ratio(convergentist_reading, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(convergentist_reading, extractiveness, 0.52).
narrative_ontology:constraint_metric(convergentist_reading, suppression_requirement, 0.58).
narrative_ontology:constraint_metric(convergentist_reading, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(convergentist_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(convergentist_reading, resistance, 0.62).

% --- Constraint claim ---
narrative_ontology:constraint_claim(convergentist_reading, tangled_rope).
narrative_ontology:human_readable(convergentist_reading, "Convergentist Reading of the Objectivity Ideal (Nagel's View from Further Out)").
narrative_ontology:topic_domain(convergentist_reading, "epistemology/philosophy_of_social_science").

domain_priors:requires_active_enforcement(convergentist_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(convergentist_reading, 'e1fb4ace-4e9e-46d5-80ae-cfacfde021e1').
narrative_ontology:cs_kernel_codification('e1fb4ace-4e9e-46d5-80ae-cfacfde021e1', distributed).
narrative_ontology:cs_authority_grounding('e1fb4ace-4e9e-46d5-80ae-cfacfde021e1', practice).
narrative_ontology:cs_interpretation_layer_present('e1fb4ace-4e9e-46d5-80ae-cfacfde021e1').
narrative_ontology:cs_reading_relation('e1fb4ace-4e9e-46d5-80ae-cfacfde021e1', convergentist_reading__practice_reading, coexists_with).
narrative_ontology:cs_reading_relation('e1fb4ace-4e9e-46d5-80ae-cfacfde021e1', convergentist_reading__standpoint_emancipatory_reading, forecloses).
narrative_ontology:cs_reading_relation('e1fb4ace-4e9e-46d5-80ae-cfacfde021e1', convergentist_reading__haackian_access_reading, influences).
narrative_ontology:cs_axiom('e1fb4ace-4e9e-46d5-80ae-cfacfde021e1', foundational, partiality_is_symmetric_correctable_defect).
narrative_ontology:cs_axiom_status(partiality_is_symmetric_correctable_defect, holdable).
narrative_ontology:cs_axiom_grounding('e1fb4ace-4e9e-46d5-80ae-cfacfde021e1', partiality_is_symmetric_correctable_defect, conventional).
narrative_ontology:cs_axiom('e1fb4ace-4e9e-46d5-80ae-cfacfde021e1', secondary, sufficient_decentering_licenses_terminal_verdict).
narrative_ontology:cs_axiom_status(sufficient_decentering_licenses_terminal_verdict, holdable).
narrative_ontology:cs_axiom_grounding('e1fb4ace-4e9e-46d5-80ae-cfacfde021e1', sufficient_decentering_licenses_terminal_verdict, instrumental).
narrative_ontology:cs_reference_frame('e1fb4ace-4e9e-46d5-80ae-cfacfde021e1', nagelian_view_from_further_out).
narrative_ontology:cs_drift_state('e1fb4ace-4e9e-46d5-80ae-cfacfde021e1', contemporary_standpoint_theory_challenge, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('e1fb4ace-4e9e-46d5-80ae-cfacfde021e1', '').
narrative_ontology:cs_kernel_id(convergentist_reading, objectivity_ideal).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(convergentist_reading, credentialed_disciplinary_gatekeepers).
narrative_ontology:constraint_beneficiary(convergentist_reading, institutions_adjudicating_terminal_objectivity_verdicts).
narrative_ontology:constraint_victim(convergentist_reading, standpoint_researchers_dismissed_as_insufficiently_decentered).
narrative_ontology:constraint_victim(convergentist_reading, marginalized_knowers_whose_residual_dissent_reads_as_remaining_bias).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Peer reviewers, journal editors, and tenure committees who apply the convergentist standard to decide whose work counts as having 'stepped back enough.' They administer the stepping-back procedure, certify when a view has been sufficiently decentered, and treat persistent objection after that certification as a sign the objector has not stepped back far enough rather than as evidence the procedure has a ceiling.
narrative_ontology:constraint_stakeholder(convergentist_reading, credentialed_disciplinary_gatekeepers, agenda_setter,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(convergentist_reading, credentialed_disciplinary_gatekeepers, beneficiary).

% Universities, scientific academies, and professional bodies that rely on being able to declare a question settled once enough perspectives have been incorporated. They collect legitimacy and authority from being the venue where the terminal verdict is issued, and from the presumption that remaining dissent after due diligence is error rather than structural position.
narrative_ontology:constraint_stakeholder(convergentist_reading, institutions_adjudicating_terminal_objectivity_verdicts, beneficiary,
    institutional, civilizational, arbitrage, global).

% Scholars who argue that their social position gives them epistemic access unavailable from any 'further out' vantage point. Under the convergentist standard, their continued disagreement after institutional review is read as a failure to achieve objectivity rather than as a structural feature of partial knowledge; their only paths are to perform further self-correction, exit the discipline, or be filed as a dissenting minority position.
narrative_ontology:constraint_stakeholder(convergentist_reading, standpoint_researchers_dismissed_as_insufficiently_decentered, payer,
    moderate, biographical, constrained, national).

% Lay knowers and communities whose testimony conflicts with the converged, decentered account. Because the convergentist reading has no structural slot for irreducible partiality, their disagreement is absorbed into the category of correctable error, and the burden of further stepping-back falls on them rather than on the account that excludes them.
narrative_ontology:constraint_stakeholder(convergentist_reading, marginalized_knowers_whose_residual_dissent_reads_as_remaining_bias, payer,
    powerless, biographical, trapped, national).

% Theorists (following Nagel) who articulate the stepping-back procedure itself and study whether it terminates. They do not adjudicate particular disputes but supply the architecture the gatekeepers and institutions apply.
narrative_ontology:constraint_stakeholder(convergentist_reading, philosophers_of_objectivity, observer,
    analytical, civilizational, analytical, global).

% Proponents of the practice reading, the standpoint-emancipatory reading, and the Haackian access reading of the same objectivity ideal. They are not part of this constraint's adjudicating apparatus; their alternative accounts of what 'objectivity' licenses are structurally absent from the convergentist procedure's own self-description, even though they compete for the same institutional authority.
narrative_ontology:constraint_stakeholder(convergentist_reading, rival_kernel_readings, excluded,
    organized, generational, constrained, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(convergentist_reading, institutions_adjudicating_terminal_objectivity_verdicts).
narrative_ontology:fixing_cost_class(convergentist_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared procedure — repeated stepping back, incorporating one's own position as one object among others — by which a community of inquirers can, in principle, converge on a view less distorted by any single vantage point, and can recognize when further correction has occurred.
% TRANSFER_FUNCTION: Moves adjudicative authority toward whoever currently occupies or certifies the 'furthest out' vantage point, and moves the burden of proof onto those whose disagreement persists after the procedure has been applied — converting their continued dissent from a possible signal of structural ceiling into a presumption of remaining, correctable bias.
% ABSENT_VOICES: The sibling readings (practice-based, standpoint-emancipatory, Haackian access) are not represented within this reading's own procedure — they compete with it for the authority to define what counts as objectivity, but the convergentist account treats stepping-back as if it has no rival accounts of its own limits.
% DISAPPEARANCE_RATIONALE: Gatekeeping institutions would insist the underlying pursuit of less-partial views continues regardless of which reading of objectivity prevails; but the specific entitlement to issue terminal verdicts, and the specific burden placed on residual dissenters, would dissolve if the convergentist reading lost its institutional purchase — other readings treat residual disagreement very differently, so the practical consequences for dismissed researchers would change substantially.
% FOUNDING_PROBLEM: How can inquiry correct for the distortions introduced by any single knower's particular vantage point, given that total context-independence is unavailable?
% FOUNDING_PROBLEM_CORROBORATION: Nagel's own later work (and subsequent philosophy of science literature) acknowledges the procedure's convergence is not guaranteed to terminate; standpoint theorists and philosophers of science outside the gatekeeping institutions (e.g., in science and technology studies) corroborate that the 'terminal verdict' move is institutionally convenient rather than philosophically demonstrated, while gatekeepers themselves largely assert the problem remains live and well-handled by existing peer procedures.
narrative_ontology:disappearance_verdict(convergentist_reading, contested).
narrative_ontology:founding_problem_status(convergentist_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(convergentist_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-07',
    'unspecified', 'agent/example_platform_commission.json',
    'claude-sonnet-5', 'unspecified').
narrative_ontology:story_seed(convergentist_reading, 'none', 1).
narrative_ontology:epsilon_provenance(convergentist_reading, 0.52, 'claude-sonnet-5', 'seated_skepticism_2026_20261207_230032', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(convergentist_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(convergentist_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(convergentist_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.52) and suppression (0.58) are moderate-to-substantial rather than extreme: the convergentist procedure genuinely does some decentering work (it is not a pure cover story), but its terminal-verdict move and its asymmetric burden-placement on dissenters give it a real extractive edge that the engine should register. Theater ratio rises over the interval (0.22 to 0.40) as institutional invocation of 'we have corrected for position' increasingly substitutes for continued engagement with standpoint objections — a Goodhart-style drift where the certification becomes the goal. Suppression requirement also rises (0.40 to 0.58) as gatekeeping institutions increasingly need active procedural machinery (formal peer review criteria, institutional review panels) to adjudicate who counts as sufficiently decentered, rather than this being settled by open argument. Accessibility collapse is moderate (0.5): the procedure does not fully foreclose alternative readings, but makes them harder to argue for once the terminal-verdict apparatus is institutionally entrenched. Resistance is substantial (0.62) because standpoint theorists and marginalized knowers actively contest the terminal-verdict move itself.
 *
 * PERSPECTIVAL GAP:
 *   From the gatekeepers' and adjudicating institutions' seats, the convergentist procedure is a working method of correction — genuine coordination toward less distorted views, properly administered. From the seat of dismissed standpoint researchers and marginalized knowers, the same structure operates as extraction: their continued, substantively grounded disagreement is relabeled as a correctable defect rather than engaged with as a possible structural limit, and the cost of that relabeling falls entirely on them. The engine should compute these as different experienced types from the same structural data, not reconcile them.
 *
 * DIRECTIONALITY LOGIC:
 *   Gatekeepers and adjudicating institutions sit near the beneficiary end: they administer the procedure, collect its legitimacy, and bear essentially none of the cost when a terminal verdict is later overturned. Dismissed standpoint researchers sit near the target end but retain some exit (they can leave a discipline, publish elsewhere, found rival venues) — hence 'constrained' rather than 'trapped.' Marginalized knowers outside the credentialing system entirely have the least recourse — no professional venue to appeal to, no credential to leverage — hence 'trapped.' Philosophers of objectivity are structurally analytical: they do not collect from or pay into the procedure's adjudicative use, only study its architecture.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem — correcting for the distortions of a single vantage point — remains genuinely live (no account of inquiry can discard it). What has drifted is the institutional entitlement built on top of the procedure: certifying a TERMINAL state and treating persistent dissent afterward as error rather than as possible evidence of a structural ceiling. Classifying this as tangled_rope rather than pure snare or pure rope prevents two mislabelings: it is not pure extraction (the stepping-back procedure does real corrective work, which is why standpoint and practice-based critiques engage with it rather than dismiss it outright), but it is also not pure coordination (the terminal-verdict move and asymmetric burden-placement are real extractive features requiring active institutional enforcement to sustain, not incidental byproducts).
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    convergence_termination_question,
    'Does the stepping-back procedure actually terminate in a view from which remaining disagreement can reliably be classified as error, or does partiality remain a structural ceiling no amount of further stepping-back can remove?',
    'Track specific historical cases where a ''terminal'' objectivity verdict was later overturned by further stepping-back versus cases where it held; a consistent pattern of overturning would support the structural-ceiling view, while durable verdicts would support the convergentist reading''s own self-description.',
    'If termination is reliably achievable, the convergentist reading''s burden-placement on dissenters is epistemically justified and the constraint looks more like genuine (if imperfect) coordination. If termination is not reliably achievable, the terminal-verdict move is systematically premature and the constraint''s extractive character is understated by current metrics.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(convergence_termination_question, conceptual, 'Whether the convergentist procedure genuinely terminates or only appears to.').

omega_variable(
    committer_frame_kernel_location,
    'This story instantiates the convergentist reading of the objectivity_ideal kernel. The sibling readings — practice_reading, standpoint_emancipatory_reading, and haackian_access_reading — locate the disagreement differently: practice_reading treats objectivity as constituted by disciplined communal practice rather than individual stepping-back; standpoint_emancipatory_reading treats certain partial positions as epistemically privileged rather than merely partial, denying that all partiality is symmetric correctable error; haackian_access_reading treats objectivity as a matter of evidential entitlement independent of either stepping-back or standpoint. Where exactly does the kernel-level disagreement live?',
    'The disagreement is located at the structural element of whether partiality is (a) symmetric and fully correctable via decentering (this reading), (b) asymmetric with some standpoints epistemically privileged (standpoint_emancipatory_reading), (c) a non-issue once evidential practices are sound (haackian_access_reading), or (d) constituted by practice rather than a procedure at all (practice_reading). No single empirical test adjudicates this; it is a live philosophical dispute about what ''objectivity'' is for.',
    'Adopting standpoint_emancipatory_reading instead would flip which party bears the burden of proof in cases of residual disagreement — privileged standpoints would no longer carry the burden of further decentering, and the institutions in this story would lose their terminal-verdict entitlement. Adopting haackian_access_reading would dissolve much of this constraint''s extractive apparatus by making stepping-back procedurally unnecessary for objectivity.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(committer_frame_kernel_location, conceptual, 'Where the kernel-level disagreement among the four readings of the objectivity ideal is actually located.').

omega_variable(
    fsm_natural_law_framing_check,
    'Is the convergentist procedure a genuine advance in correcting epistemic distortion (closer to a mountain-like epistemic improvement available to anyone who applies it diligently), or is it a constructed institutional entitlement that happens to benefit those who currently administer objectivity verdicts?',
    'Examine whether the procedure''s application outcomes correlate with the institutional position of the adjudicator (if gatekeepers'' own views are disproportionately certified as ''sufficiently decentered'' relative to outsiders making structurally similar arguments, that supports the constructed-entitlement reading).',
    'If genuinely natural-law-like, the tangled_rope classification overstates the extraction present. If constructed, the classification may understate it, and a false-summit dynamic (dressing institutional entitlement as natural epistemic progress) is actively in play.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(fsm_natural_law_framing_check, empirical, 'Whether convergentist certification is naturalistic epistemic progress or constructed institutional entitlement.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(convergentist_reading, 0, 40).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(conv_tr_t0, convergentist_reading, theater_ratio, 0, 0.22).
narrative_ontology:measurement(conv_tr_t8, convergentist_reading, theater_ratio, 8, 0.27).
narrative_ontology:measurement(conv_tr_t16, convergentist_reading, theater_ratio, 16, 0.31).
narrative_ontology:measurement(conv_tr_t24, convergentist_reading, theater_ratio, 24, 0.35).
narrative_ontology:measurement(conv_tr_t32, convergentist_reading, theater_ratio, 32, 0.38).
narrative_ontology:measurement(conv_tr_t40, convergentist_reading, theater_ratio, 40, 0.4).

% Extraction over time
narrative_ontology:measurement(conv_be_t0, convergentist_reading, base_extractiveness, 0, 0.38).
narrative_ontology:measurement(conv_be_t8, convergentist_reading, base_extractiveness, 8, 0.42).
narrative_ontology:measurement(conv_be_t16, convergentist_reading, base_extractiveness, 16, 0.46).
narrative_ontology:measurement(conv_be_t24, convergentist_reading, base_extractiveness, 24, 0.49).
narrative_ontology:measurement(conv_be_t32, convergentist_reading, base_extractiveness, 32, 0.51).
narrative_ontology:measurement(conv_be_t40, convergentist_reading, base_extractiveness, 40, 0.52).

% Suppression requirement over time
narrative_ontology:measurement(conv_su_t0, convergentist_reading, suppression_requirement, 0, 0.4).
narrative_ontology:measurement(conv_su_t8, convergentist_reading, suppression_requirement, 8, 0.46).
narrative_ontology:measurement(conv_su_t16, convergentist_reading, suppression_requirement, 16, 0.51).
narrative_ontology:measurement(conv_su_t24, convergentist_reading, suppression_requirement, 24, 0.54).
narrative_ontology:measurement(conv_su_t32, convergentist_reading, suppression_requirement, 32, 0.57).
narrative_ontology:measurement(conv_su_t40, convergentist_reading, suppression_requirement, 40, 0.58).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(convergentist_reading, identity_coordination).
narrative_ontology:boltzmann_floor_override(convergentist_reading, 0.1).
narrative_ontology:affects_constraint(convergentist_reading, practice_reading).
narrative_ontology:affects_constraint(convergentist_reading, standpoint_emancipatory_reading).
narrative_ontology:affects_constraint(convergentist_reading, haackian_access_reading).

% DUAL FORMULATION NOTE:
% This constraint is one of four stories decomposing the natural-language 'objectivity ideal' kernel, each with its own stable epsilon under the e-invariance principle. convergentist_reading (this story) treats partiality as symmetric, fully correctable error-through-decentering and licenses terminal verdicts — moderate-to-substantial extraction via burden-asymmetry on persistent dissenters. standpoint_emancipatory_reading (sibling, not authored here) treats certain partial positions as epistemically privileged rather than symmetric defects — its core premise that privileged partiality is NOT correctable error directly contradicts this reading's foundational axiom, hence the forecloses relation. practice_reading locates objectivity in disciplined communal practice rather than individual stepping-back, and coexists with this reading across different philosophy-of-science communities. haackian_access_reading reframes objectivity around evidential entitlement rather than procedural decentering, and this reading's institutional entrenchment of the stepping-back procedure creates downstream pressure (without foreclosing) on how much institutional room the access-based reading has to operate.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(convergentist_reading, moderate, 0.68).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
