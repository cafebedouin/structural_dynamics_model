% ============================================================================
% CONSTRAINT STORY: derivative_work_statutory_boundary__coordination_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-01
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_derivative_work_statutory_boundary__coordination_reading, []).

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
 *   constraint_id: derivative_work_statutory_boundary__coordination_reading
 *   human_readable: Derivative-Work Boundary (Coordination Reading): Substantial Recasting Required, Transformative and Intermediate Use Unlicensed
 *   domain: intellectual_property_law/technology_governance/information_economics
 *
 * SUMMARY:
 *   The derivative-work boundary is the line in copyright law between reuses
 *   that fall inside an author's exclusive right to prepare derivative works
 *   and reuses that leave the protected expression behind. Under this reading
 *   the line has two requirements: the defendant's work must be fixed in a
 *   tangible form that recasts the original, and it must substantially
 *   incorporate the original's protected expression. Transformative and
 *   intermediate uses along the production chain (analysis, indexing,
 *   training) do not cross the line and need no license. The boundary works
 *   as a coordination device: it tells every downstream user, ex ante, which
 *   reuses are free and which require bargaining, without demanding a license
 *   for every act of reading, learning, or commentary. The claim/metric gap
 *   is deliberate: the reading CLAIMS rope (coordination with minimal
 *   coercive overhead) while the authored metrics describe a modest, rising
 *   extraction from licensing markets and automated enforcement.
 *
 * KEY AGENTS:
 *   - original_authors_and_rightsholders: primary right holders (moderate/constrained) â protected adaptation market, exposed to unlicensed transformative use
 *   - generative_ai_developers: concentrated beneficiary (organized/mobile) â training lawful without ex-ante license
 *   - downstream_transformative_creators: beneficiary but exposed (powerless/constrained) â legal right without litigation capacity
 *   - media_and_publishing_administrators: agenda setter and beneficiary (institutional/mobile) â licensing revenue depends on boundary breadth
 *   - licensing_collectives_and_rights_administrators: payer (organized/mobile) â mandate shrinks under a clear safe harbor
 *   - courts_and_copyright_office: interpretive agenda setter (institutional/analytical) â makes a reading operative
 *   - platform_intermediaries: de facto enforcement agenda setter (institutional/mobile) â machine takedown implements the line
 *   - research_libraries_and_archives: organized beneficiary (organized/constrained) â preservation and mining
 *   - unrepresented_individual_defendants: excluded (powerless/trapped) â bound by a boundary they cannot litigate
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(derivative_work_statutory_boundary__coordination_reading, 0.25).
domain_priors:suppression_score(derivative_work_statutory_boundary__coordination_reading, 0.25).
domain_priors:theater_ratio(derivative_work_statutory_boundary__coordination_reading, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(derivative_work_statutory_boundary__coordination_reading, extractiveness, 0.25).
narrative_ontology:constraint_metric(derivative_work_statutory_boundary__coordination_reading, suppression_requirement, 0.25).
narrative_ontology:constraint_metric(derivative_work_statutory_boundary__coordination_reading, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(derivative_work_statutory_boundary__coordination_reading, accessibility_collapse, 0.3).
narrative_ontology:constraint_metric(derivative_work_statutory_boundary__coordination_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(derivative_work_statutory_boundary__coordination_reading, rope).
narrative_ontology:human_readable(derivative_work_statutory_boundary__coordination_reading, "Derivative-Work Boundary (Coordination Reading): Substantial Recasting Required, Transformative and Intermediate Use Unlicensed").
narrative_ontology:topic_domain(derivative_work_statutory_boundary__coordination_reading, "intellectual_property_law/technology_governance/information_economics").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(derivative_work_statutory_boundary__coordination_reading, 'bbeaf234-c38b-45f8-b075-1daadb2093cf').
narrative_ontology:cs_kernel_codification('bbeaf234-c38b-45f8-b075-1daadb2093cf', fixed_text).
narrative_ontology:cs_authority_grounding('bbeaf234-c38b-45f8-b075-1daadb2093cf', lineage).
narrative_ontology:cs_interpretation_layer_present('bbeaf234-c38b-45f8-b075-1daadb2093cf').
narrative_ontology:cs_reading_relation('bbeaf234-c38b-45f8-b075-1daadb2093cf', derivative_work_statutory_boundary__enclosure_reading, forecloses).
narrative_ontology:cs_reading_relation('bbeaf234-c38b-45f8-b075-1daadb2093cf', derivative_work_statutory_boundary__hybrid_carveout_reading, influences).
narrative_ontology:cs_axiom('bbeaf234-c38b-45f8-b075-1daadb2093cf', foundational, substantial_incorporation_required).
narrative_ontology:cs_axiom_status(substantial_incorporation_required, holdable).
narrative_ontology:cs_axiom_grounding('bbeaf234-c38b-45f8-b075-1daadb2093cf', substantial_incorporation_required, conventional).
narrative_ontology:cs_axiom('bbeaf234-c38b-45f8-b075-1daadb2093cf', foundational, transformative_reuse_requires_no_license).
narrative_ontology:cs_axiom_status(transformative_reuse_requires_no_license, holdable).
narrative_ontology:cs_axiom_grounding('bbeaf234-c38b-45f8-b075-1daadb2093cf', transformative_reuse_requires_no_license, instrumental).
narrative_ontology:cs_axiom('bbeaf234-c38b-45f8-b075-1daadb2093cf', secondary, training_is_noninfringing_intermediate_use).
narrative_ontology:cs_axiom_status(training_is_noninfringing_intermediate_use, holdable).
narrative_ontology:cs_axiom_grounding('bbeaf234-c38b-45f8-b075-1daadb2093cf', training_is_noninfringing_intermediate_use, empirically_contingent).
narrative_ontology:cs_reference_frame('bbeaf234-c38b-45f8-b075-1daadb2093cf', substantial_recasting_boundary).
narrative_ontology:cs_drift_state('bbeaf234-c38b-45f8-b075-1daadb2093cf', post_generative_ai_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('bbeaf234-c38b-45f8-b075-1daadb2093cf', '').
narrative_ontology:cs_kernel_id(derivative_work_statutory_boundary__coordination_reading, derivative_work_statutory_boundary).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(derivative_work_statutory_boundary__coordination_reading, original_authors_and_rightsholders).
narrative_ontology:constraint_beneficiary(derivative_work_statutory_boundary__coordination_reading, generative_ai_developers).
narrative_ontology:constraint_beneficiary(derivative_work_statutory_boundary__coordination_reading, downstream_transformative_creators).
narrative_ontology:constraint_beneficiary(derivative_work_statutory_boundary__coordination_reading, research_libraries_and_archives).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(derivative_work_statutory_boundary__coordination_reading, media_and_publishing_administrators).
narrative_ontology:constraint_beneficiary(derivative_work_statutory_boundary__coordination_reading, licensing_collectives_and_rights_administrators).
narrative_ontology:constraint_victim(derivative_work_statutory_boundary__coordination_reading, original_authors_and_rightsholders).
narrative_ontology:constraint_victim(derivative_work_statutory_boundary__coordination_reading, licensing_collectives_and_rights_administrators).
narrative_ontology:constraint_vindicates(derivative_work_statutory_boundary__coordination_reading, transformative_use_doctrine).
narrative_ontology:constraint_vindicates(derivative_work_statutory_boundary__coordination_reading, intermediate_copying_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hold the exclusive right to prepare derivative works, which protects the markets for translations, screen adaptations, sequels, and licensed merchandise. Under this reading they keep that protection against substitutive recastings but cannot charge for transformative reuse of their works, including training. Their own works are also inputs to their own transformative projects, so the same rule that frees others frees them. Exit is constrained: they cannot opt out of transformative use, and litigation is slow and costly relative to their means.
narrative_ontology:constraint_stakeholder(derivative_work_statutory_boundary__coordination_reading, original_authors_and_rightsholders, beneficiary,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(derivative_work_statutory_boundary__coordination_reading, original_authors_and_rightsholders, payer).

% Administer large catalogs and the licensing desks that clear adaptation, excerpt, and media rights. They litigate and lobby over where the boundary sits, generally toward a broader derivative right, because every use that requires a license is revenue and every use that does not is a foreclosed market. Under this reading they keep the adaptation market but lose the emerging licensing market for training and transformative reuse. They are mobile: licensing strategy, forum, and portfolio can be shifted across jurisdictions.
narrative_ontology:constraint_stakeholder(derivative_work_statutory_boundary__coordination_reading, media_and_publishing_administrators, agenda_setter,
    institutional, generational, mobile, global).
narrative_ontology:stakeholder_secondary_role(derivative_work_statutory_boundary__coordination_reading, media_and_publishing_administrators, beneficiary).

% Build and train models on large corpora of copyrighted works. Under this reading training is an intermediate use that produces no fixed recasting, so no license is required ex ante, while liability remains for outputs that reproduce protected expression. They are well capitalized and mobile across jurisdictions, and they are the most concentrated beneficiaries of a low boundary.
narrative_ontology:constraint_stakeholder(derivative_work_statutory_boundary__coordination_reading, generative_ai_developers, beneficiary,
    organized, generational, mobile, global).

% Individual and small-team creators (remix artists, parodists, documentarians, fan creators, educators) who recast existing works into new ones. Under this reading they need no license for transformative use, but they face platform takedowns, distributor clearance demands, and the threat of statutory damages that only institutions can litigate away. Exit is constrained: they cannot afford to test the boundary in court, so they often comply with demands the law may not require.
narrative_ontology:constraint_stakeholder(derivative_work_statutory_boundary__coordination_reading, downstream_transformative_creators, beneficiary,
    powerless, biographical, constrained, national).

% Digitize, preserve, and provide access to collections and support text and data mining for research. Under this reading their activities are intermediate or transformative uses that need no license. They are organized but constrained by budget, by the access contracts they must sign to obtain materials at all, and by the risk that a court adopts a narrower reading.
narrative_ontology:constraint_stakeholder(derivative_work_statutory_boundary__coordination_reading, research_libraries_and_archives, beneficiary,
    organized, generational, constrained, national).

% Operate collective licensing, reproduction-rights clearance, and stock/media desks. Their mandate is largest when the boundary is uncertain and licensing is prudent; a clear transformative safe harbor shrinks the market they administer. They also provide genuine transactional-efficiency coordination for uses that do require a license. Under this reading they bear the cost of a narrowed mandate while retaining the clearing function for substitutive uses.
narrative_ontology:constraint_stakeholder(derivative_work_statutory_boundary__coordination_reading, licensing_collectives_and_rights_administrators, payer,
    organized, generational, mobile, national).
narrative_ontology:stakeholder_secondary_role(derivative_work_statutory_boundary__coordination_reading, licensing_collectives_and_rights_administrators, beneficiary).

% Interpret the statutory text, issue guidance, and adjudicate infringement through the substantial-similarity and fair-use tests. Their interpretive choices are what make one reading or another operative in practice. They have analytical exit: doctrines can be adopted, distinguished, or revised over time, though each individual case is bounded by the record before it.
narrative_ontology:constraint_stakeholder(derivative_work_statutory_boundary__coordination_reading, courts_and_copyright_office, agenda_setter,
    institutional, generational, analytical, national).

% Operate user-generated-content platforms and automated content-matching systems that implement notice-and-takedown and fingerprinting at scale. They own few of the works but administer the de facto boundary through machine enforcement, so the statutory line becomes a lived line for individual creators through their systems. They are mobile and global, and they bear liability risk whichever way the boundary is read.
narrative_ontology:constraint_stakeholder(derivative_work_statutory_boundary__coordination_reading, platform_intermediaries, agenda_setter,
    institutional, generational, mobile, global).

% Would be sued or threatened with statutory damages for transformative use and cannot afford counsel or expert witnesses. They have standing in principle but are absent from the litigation, rulemaking, and licensing negotiations that actually set the boundary; their interests are represented, if at all, by nonprofit counsel and amici. They would object that the boundary is only as generous as the cheapest defendant can afford to prove.
narrative_ontology:constraint_stakeholder(derivative_work_statutory_boundary__coordination_reading, unrepresented_individual_defendants, excluded,
    powerless, biographical, trapped, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(derivative_work_statutory_boundary__coordination_reading, diffuse).
narrative_ontology:fixing_cost_class(derivative_work_statutory_boundary__coordination_reading, cheap).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Defines ex ante which reuses of a work require permission and which do not, so authors, publishers, platforms, and downstream creators can plan without negotiating a license for every transformative use. It settles what counts as a derivative work (a fixed recasting substantially incorporating protected expression) instead of leaving each use to bilateral bargaining.
% TRANSFER_FUNCTION: Moves control over the adaptation market to rightsholders (they can enjoin substitutive sequels, translations, adaptations) while releasing transformative and intermediate uses into the commons. It transfers no payment for transformative use; where licensing exists, it moves royalties from adaptors to rightsholders and clearing intermediaries.
% ABSENT_VOICES: Individual defendants facing statutory damages, future creators, and communities whose holdings are digitized without consultation would object that the boundary is administered by institutions they cannot afford to access. They are absent from the litigation and rulemaking that set it; only their amici speak for them.
% DISAPPEARANCE_RATIONALE: If the boundary vanished, adaptation markets would collapse into either unlimited copying or unbounded bilateral bargaining; publishers would stop investing in translations and screen adaptations; platforms would face open-ended takedown claims; and model developers would lose the legal category on which their training claims rest. Every seat in the story has built its arrangements around the line.
% FOUNDING_PROBLEM: Once reproduction became cheap, authors needed protection against works that substituted for theirs (a translation, a film adaptation, a sequel), while later creators needed freedom to build on prior works. A line had to be drawn between recasting that substitutes and reuse that transforms.
% FOUNDING_PROBLEM_CORROBORATION: Courts and the Copyright Office attest the substitution/transformation question from outside the licensing-beneficiary set, and the generative-AI litigation record plus academic IP scholarship corroborate that it is the operative line. Rightsholder groups attest it too, but their testimony is not independent of the licensing revenue at stake.
narrative_ontology:disappearance_verdict(derivative_work_statutory_boundary__coordination_reading, world_rearranges).
narrative_ontology:founding_problem_status(derivative_work_statutory_boundary__coordination_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(derivative_work_statutory_boundary__coordination_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(derivative_work_statutory_boundary__coordination_reading, 'none', 1).
narrative_ontology:epsilon_provenance(derivative_work_statutory_boundary__coordination_reading, 0.25, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(derivative_work_statutory_boundary__coordination_reading_tests).
:- end_tests(derivative_work_statutory_boundary__coordination_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is low (0.25): no ex-ante license is required for transformative use, and the residual extraction comes from statutory damages, takedown friction, and licensing ambiguity rather than from a gate on reuse. Suppression is 0.25: the coercive surface is automated enforcement and litigation risk, not a prohibition; alternatives (license, fair use, public domain, independent creation) remain open, hence accessibility_collapse 0.30. Resistance is 0.45 because rightsholder coalitions and clearing intermediaries actively contest the reading. Theater is 0.30: the multi-factor fair-use ritual and substantial-similarity analysis do real work, but a growing share of enforcement activity defends licensing markets rather than the substitution concern the boundary was built for. The temporal series run on one shared time grid (0, 6, 12, 18, 24, 30) so every tracked metric is authored at every examined point: extraction rises with the growth of digital licensing infrastructure and content-matching, suppression rises with automated enforcement capacity, and theater rises as procedural ritual substitutes for boundary clarity. On the receipt surface: no seat captures the coordination gains, so gain_flow is affirmatively diffuse, and clarifying the boundary is within ordinary judicial competence (a statutory-interpretation or fair-use ruling) relative to the benefit, so fixing_cost is cheap. Cheap plus diffuse is the transient-neglect pattern, not capture.
 *
 * PERSPECTIVAL GAP:
 *   The seats compute differently because their structural positions differ. Media administrators and clearing collectives experience the boundary as an under-protected asset: every transformative use is a foreclosed license. Generative developers and libraries experience it as a permission they already hold, with residual output risk. Individual transformative creators experience it as a right they cannot afford to exercise, since platforms and distributors enforce a stricter line than a court might. Courts experience it as a line-drawing problem with no stable answer across technologies. Unrepresented defendants experience it as a price list attached to an absent courtroom. The authored claim of rope is the coordination reading's own account; the engine computes the per-seat divergence from the structural data and does not take the claim as given.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are declared where the boundary subsidizes the agent: authors and rightsholders keep the adaptation market and gain freedom for their own transformative uses; generative developers, transformative creators, and libraries gain unlicensed reuse. The rightsholder seat is genuinely mixed, hence the secondary payer role: it collects the derivative market but bears unremunerated transformative use. Clearing collectives are authored as payers because a clear safe harbor narrows their mandate, though they retain the clearing function. Platforms and courts are agenda setters: they administer the line rather than collect from it. Unrepresented defendants are excluded and trapped: they are bound by the line but cannot participate in setting it. No directionality overrides are authored: the power-atom granularity is coarse here (institutional covers courts, platforms, and publishers with very different relationships), and an override keyed to a power atom would misassign all the others. That limitation is recorded rather than papered over.
 *
 * MANDATROPHY ANALYSIS:
 *   The boundary could be mislabeled in two directions. Toward snare: statutory damages and automated takedown do extract from individual users, and the licensing apparatus has an interest in keeping the line blurry. But the coordination function is real, the alternatives are not suppressed, and the participants are net beneficiaries of a shared classification, so pure extraction is the wrong read. Toward mountain: a property boundary can look like a natural feature of authorship. It is not: it is a statutory construct with identifiable distributional consequences, and every seat in the story has an interest in where it lands. The authored metrics keep these reads distinguishable by recording modest extraction with low suppression and open alternatives, rather than the high-extraction profile a snare would show.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_commitment_under_determination,
    'Which reading of the derivative-work kernel does the statutory text and its interpretive tradition actually commit to?',
    'Synthesis of statutory text, legislative history, and appellate doctrine on substantial similarity, along with the Copyright Office''s guidance on training and transformative use.',
    'If the enclosure reading is the operative commitment, extractiveness for this arrangement rises sharply and the coordination reading''s rope classification collapses; if the coordination reading holds, the residual extraction is a licensing-market artifact rather than the constraint''s structure.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_commitment_under_determination, conceptual, 'Which reading of the kernel the authority structure actually instantiates.').

omega_variable(
    training_market_substitution,
    'Does model training and generated output substitute for the markets that license derivative works, such as stock imagery, translation, voice performance, and illustration?',
    'Empirical study of licensing revenue and substitution patterns in the affected markets, comparing jurisdictions with different training rules.',
    'Established substitution would raise effective extraction and push the arrangement toward asymmetric extraction under this reading; no demonstrated substitution would leave it a genuine coordination rope.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(training_market_substitution, empirical, 'Whether transformative training substitutes for licensed derivative markets.').

omega_variable(
    fixed_form_recasting_boundary,
    'Are model weights or generated outputs fixed recastings that substantially incorporate protected expression, or are they intermediate uses that do not?',
    'Technical analysis of what is stored during training and what is reproduced at inference, paired with doctrinal application of the fixation and substantial-incorporation requirements.',
    'If training produces a fixed recasting, the coordination reading''s no-license result for training fails and extraction rises; if it does not, the intermediate-use characterization holds.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(fixed_form_recasting_boundary, conceptual, 'Whether training artifacts satisfy the fixed-recasting requirement.').

omega_variable(
    commercial_line_pressure,
    'Is the commercial/non-commercial line in the hybrid carveout reading a stable compromise that this reading must accommodate, or an unnecessary restriction it displaces?',
    'Observe how courts apply commerciality within the transformation analysis across cases involving training, remixing, and publishing.',
    'If commerciality becomes dispositive, this reading converges toward the hybrid reading and its beneficiary set narrows; if not, the coordination reading remains distinct.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(commercial_line_pressure, preference, 'Whether the boundary should track commercial exploitation.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(derivative_work_statutory_boundary__coordination_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(deri_tr_t0, derivative_work_statutory_boundary__coordination_reading, theater_ratio, 0, 0.1).
narrative_ontology:measurement(deri_tr_t6, derivative_work_statutory_boundary__coordination_reading, theater_ratio, 6, 0.13).
narrative_ontology:measurement(deri_tr_t12, derivative_work_statutory_boundary__coordination_reading, theater_ratio, 12, 0.17).
narrative_ontology:measurement(deri_tr_t18, derivative_work_statutory_boundary__coordination_reading, theater_ratio, 18, 0.21).
narrative_ontology:measurement(deri_tr_t24, derivative_work_statutory_boundary__coordination_reading, theater_ratio, 24, 0.26).
narrative_ontology:measurement(deri_tr_t30, derivative_work_statutory_boundary__coordination_reading, theater_ratio, 30, 0.3).

% Extraction over time
narrative_ontology:measurement(deri_be_t0, derivative_work_statutory_boundary__coordination_reading, base_extractiveness, 0, 0.1).
narrative_ontology:measurement(deri_be_t6, derivative_work_statutory_boundary__coordination_reading, base_extractiveness, 6, 0.12).
narrative_ontology:measurement(deri_be_t12, derivative_work_statutory_boundary__coordination_reading, base_extractiveness, 12, 0.15).
narrative_ontology:measurement(deri_be_t18, derivative_work_statutory_boundary__coordination_reading, base_extractiveness, 18, 0.18).
narrative_ontology:measurement(deri_be_t24, derivative_work_statutory_boundary__coordination_reading, base_extractiveness, 24, 0.22).
narrative_ontology:measurement(deri_be_t30, derivative_work_statutory_boundary__coordination_reading, base_extractiveness, 30, 0.25).

% Suppression requirement over time
narrative_ontology:measurement(deri_su_t0, derivative_work_statutory_boundary__coordination_reading, suppression_requirement, 0, 0.08).
narrative_ontology:measurement(deri_su_t6, derivative_work_statutory_boundary__coordination_reading, suppression_requirement, 6, 0.12).
narrative_ontology:measurement(deri_su_t12, derivative_work_statutory_boundary__coordination_reading, suppression_requirement, 12, 0.17).
narrative_ontology:measurement(deri_su_t18, derivative_work_statutory_boundary__coordination_reading, suppression_requirement, 18, 0.2).
narrative_ontology:measurement(deri_su_t24, derivative_work_statutory_boundary__coordination_reading, suppression_requirement, 24, 0.23).
narrative_ontology:measurement(deri_su_t30, derivative_work_statutory_boundary__coordination_reading, suppression_requirement, 30, 0.25).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(derivative_work_statutory_boundary__coordination_reading, information_standard).
narrative_ontology:affects_constraint(derivative_work_statutory_boundary__coordination_reading, derivative_work_statutory_boundary__enclosure_reading).
narrative_ontology:affects_constraint(derivative_work_statutory_boundary__coordination_reading, derivative_work_statutory_boundary__hybrid_carveout_reading).

% DUAL FORMULATION NOTE:
% The derivative-work boundary is one kernel with three readings, each a separate constraint with its own extractiveness. This file is the coordination reading: substantial incorporation plus fixed recasting, transformative and intermediate uses unlicensed, training permissible. The enclosure reading raises extractiveness by licensing every recasting; the hybrid carveout reading sits between them by conditioning the boundary on commercial exploitation.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
