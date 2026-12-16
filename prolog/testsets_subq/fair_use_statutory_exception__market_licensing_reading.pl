% ============================================================================
% CONSTRAINT STORY: fair_use_statutory_exception__market_licensing_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 1970-01-01
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_fair_use_statutory_exception__market_licensing_reading, []).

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
 *   constraint_id: fair_use_statutory_exception__market_licensing_reading
 *   human_readable: Fair Use as Market-Failure Residual (Market-Licensing Reading of the Section 107 Factors)
 *   domain: intellectual_property/legal_interpretation/information_economics
 *
 * SUMMARY:
 *   The fair-use exception is conventionally described as a four-factor
 *   balancing test. This story is one reading of the
 *   fair_use_statutory_exception kernel: it weights the market-effect factor
 *   as the organizing principle. If a use could be licensed, permitting it
 *   without payment harms the market for licensed uses, so the use is not
 *   permitted; the exception survives only for uses nobody would pay for, or
 *   where licensing is practically impossible. Under this reading the
 *   doctrine is a market-failure residual, and as licensing infrastructure
 *   expands to cover course reserves, images, clips, music, text mining, and
 *   training data, the residual shrinks toward de minimis uses. The sibling
 *   readings transformative_right_reading and narrow_defense_reading are
 *   separate constraints, not part of this one. Extractiveness is measured
 *   against the standing arrangement under contest (the exception as
 *   administered through market-dominance reasoning), assessed by this
 *   reading's own lights, not against the reading's preferred alternative.
 *
 * KEY AGENTS:
 *   - major_rights_holders: Primary beneficiary (powerful/mobile) - collects license fees and sets permission terms
 *   - licensing_collecting_societies: Institutional beneficiary (institutional/mobile) - administers blanket licenses for a cut
 *   - federal_courts: Agenda setter (institutional/analytical) - interprets the factors and fixes the residual zone
 *   - research_libraries: Organized target (organized/constrained) - pays for access that the exception once covered
 *   - independent_scholars: Powerless target (powerless/constrained) - quotes, mines, and reproduces without clearance budgets
 *   - documentary_filmmakers: Moderate target (moderate/constrained) - clears footage and music or cuts material
 *   - parody_and_critique_artists: Moderate target (moderate/constrained) - depends on a market the rights holder would never serve
 *   - disability_access_converters: Powerless target (powerless/constrained) - converts works for readers excluded from the market
 *   - generative_ai_developers: Powerful target (powerful/constrained) - trains on corpora and carries licensing risk
 *   - copyright_scholars: Analytical observer (analytical/analytical) - examines the coherence of market-effect reasoning
 *   - future_authors: Excluded seat (powerless/constrained) - inherits a reuse culture priced at every generation
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(fair_use_statutory_exception__market_licensing_reading, 0.82).
domain_priors:suppression_score(fair_use_statutory_exception__market_licensing_reading, 0.78).
domain_priors:theater_ratio(fair_use_statutory_exception__market_licensing_reading, 0.52).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(fair_use_statutory_exception__market_licensing_reading, extractiveness, 0.82).
narrative_ontology:constraint_metric(fair_use_statutory_exception__market_licensing_reading, suppression_requirement, 0.78).
narrative_ontology:constraint_metric(fair_use_statutory_exception__market_licensing_reading, theater_ratio, 0.52).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(fair_use_statutory_exception__market_licensing_reading, accessibility_collapse, 0.62).
narrative_ontology:constraint_metric(fair_use_statutory_exception__market_licensing_reading, resistance, 0.58).

% --- Constraint claim ---
narrative_ontology:constraint_claim(fair_use_statutory_exception__market_licensing_reading, tangled_rope).
narrative_ontology:human_readable(fair_use_statutory_exception__market_licensing_reading, "Fair Use as Market-Failure Residual (Market-Licensing Reading of the Section 107 Factors)").
narrative_ontology:topic_domain(fair_use_statutory_exception__market_licensing_reading, "intellectual_property/legal_interpretation/information_economics").

domain_priors:requires_active_enforcement(fair_use_statutory_exception__market_licensing_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(fair_use_statutory_exception__market_licensing_reading, '76ca4268-374c-4626-9954-fc276116ea0d').
narrative_ontology:cs_kernel_codification('76ca4268-374c-4626-9954-fc276116ea0d', fixed_text).
narrative_ontology:cs_authority_grounding('76ca4268-374c-4626-9954-fc276116ea0d', lineage).
narrative_ontology:cs_interpretation_layer_present('76ca4268-374c-4626-9954-fc276116ea0d').
narrative_ontology:cs_reading_relation('76ca4268-374c-4626-9954-fc276116ea0d', fair_use_statutory_exception__transformative_right_reading, forecloses).
narrative_ontology:cs_reading_relation('76ca4268-374c-4626-9954-fc276116ea0d', fair_use_statutory_exception__narrow_defense_reading, influences).
narrative_ontology:cs_axiom('76ca4268-374c-4626-9954-fc276116ea0d', foundational, licensing_market_defeats_fair_use).
narrative_ontology:cs_axiom_status(licensing_market_defeats_fair_use, holdable).
narrative_ontology:cs_axiom_grounding('76ca4268-374c-4626-9954-fc276116ea0d', licensing_market_defeats_fair_use, instrumental).
narrative_ontology:cs_axiom('76ca4268-374c-4626-9954-fc276116ea0d', secondary, fair_use_residual_to_unmonetizable_uses).
narrative_ontology:cs_axiom_status(fair_use_residual_to_unmonetizable_uses, holdable).
narrative_ontology:cs_axiom_grounding('76ca4268-374c-4626-9954-fc276116ea0d', fair_use_residual_to_unmonetizable_uses, empirically_contingent).
narrative_ontology:cs_reference_frame('76ca4268-374c-4626-9954-fc276116ea0d', fair_use_as_market_failure_safety_valve).
narrative_ontology:cs_drift_state('76ca4268-374c-4626-9954-fc276116ea0d', contemporary_expanded_licensing_infrastructure, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('76ca4268-374c-4626-9954-fc276116ea0d', '').
narrative_ontology:cs_kernel_id(fair_use_statutory_exception__market_licensing_reading, fair_use_statutory_exception).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(fair_use_statutory_exception__market_licensing_reading, major_rights_holders).
narrative_ontology:constraint_beneficiary(fair_use_statutory_exception__market_licensing_reading, licensing_collecting_societies).
narrative_ontology:constraint_victim(fair_use_statutory_exception__market_licensing_reading, research_libraries).
narrative_ontology:constraint_victim(fair_use_statutory_exception__market_licensing_reading, independent_scholars).
narrative_ontology:constraint_victim(fair_use_statutory_exception__market_licensing_reading, documentary_filmmakers).
narrative_ontology:constraint_victim(fair_use_statutory_exception__market_licensing_reading, parody_and_critique_artists).
narrative_ontology:constraint_victim(fair_use_statutory_exception__market_licensing_reading, disability_access_converters).
narrative_ontology:constraint_victim(fair_use_statutory_exception__market_licensing_reading, generative_ai_developers).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Own exclusive rights in books, films, music, images, and software, and set the terms on which reuse is permitted. Under this reading they collect license fees for any use a market can serve, and their litigation marks the boundary of the residual free-use zone. They can decline to license and still sue, so the shrinkage of the exception increases their effective control.
narrative_ontology:constraint_stakeholder(fair_use_statutory_exception__market_licensing_reading, major_rights_holders, agenda_setter,
    powerful, generational, mobile, global).
narrative_ontology:stakeholder_secondary_role(fair_use_statutory_exception__market_licensing_reading, major_rights_holders, beneficiary).

% Administer blanket and transactional licenses: reproduction rights, performance rights, stock imagery, and institutional subscriptions. They take administrative fees from the flow. The wider the licensing market is treated as coextensive with the domain of permitted reuse, the larger the compulsory clientele for their licenses.
narrative_ontology:constraint_stakeholder(fair_use_statutory_exception__market_licensing_reading, licensing_collecting_societies, beneficiary,
    institutional, generational, mobile, global).

% Interpret the four statutory factors and decide individual cases. Under this reading they treat market effect as the organizing principle: whether a market exists or could develop for the use. Their dockets are dominated by cases brought by rights holders, and most claims settle before adjudication, so the doctrine's shape is set by the parties who can litigate.
narrative_ontology:constraint_stakeholder(fair_use_statutory_exception__market_licensing_reading, federal_courts, agenda_setter,
    institutional, generational, analytical, national).

% Maintain collections and provide access, course reserves, interlibrary loan, and preservation copies. They pay license fees for digital content that was once covered by free-use doctrine or first sale, and they face statutory exposure for unlicensed copying. Their alternatives are paying, restricting access, or adopting risk-tolerant policies that their institutions may overrule.
narrative_ontology:constraint_stakeholder(fair_use_statutory_exception__market_licensing_reading, research_libraries, payer,
    organized, generational, constrained, national).

% Quote, reproduce, and mine texts for research and teaching. They can rarely afford permission fees for images or large corpora, and they bear the risk of statutory damages if a rights holder objects. Their work narrows to what their institutions license or to uses no one would pay for.
narrative_ontology:constraint_stakeholder(fair_use_statutory_exception__market_licensing_reading, independent_scholars, payer,
    powerless, biographical, constrained, global).

% Clear footage, music, and photographs for their films, often at prices set by rights holders and by the demands of errors-and-omissions insurers. Because insurers require clearance wherever a market exists, the reading is enforced privately before any court sees the film. Their alternatives are paying, cutting material, or not making the film.
narrative_ontology:constraint_stakeholder(fair_use_statutory_exception__market_licensing_reading, documentary_filmmakers, payer,
    moderate, biographical, constrained, global).

% Reuse existing works to criticize or satirize them. Under this reading their work is permitted only where no market for the reuse exists; because a rights holder can always claim to offer licenses for parody or criticism, they depend on courts distinguishing the market for the target work from a market the holder would never actually serve.
narrative_ontology:constraint_stakeholder(fair_use_statutory_exception__market_licensing_reading, parody_and_critique_artists, payer,
    moderate, biographical, constrained, national).

% Convert texts into accessible formats (braille, audio, captions) for readers with print disabilities. Even where conversion is noncommercial and serves people shut out of the market, the reading asks whether an accessible edition could be licensed. Often it can, at prices or terms that exclude the readers it is meant to serve.
narrative_ontology:constraint_stakeholder(fair_use_statutory_exception__market_licensing_reading, disability_access_converters, payer,
    powerless, biographical, constrained, national).

% Train models on corpora of copyrighted works and produce expressive outputs. They can license some corpora, but many works have no licensor or have holdout owners. Under this reading the existence of any licensing market for training data weighs against permitted use for all training, and the litigation risk is distributed across the industry rather than concentrated on any single actor.
narrative_ontology:constraint_stakeholder(fair_use_statutory_exception__market_licensing_reading, generative_ai_developers, payer,
    powerful, biographical, constrained, global).

% Analyze the doctrine's coherence. Many argue that market-effect reasoning is circular because the right to exclude manufactures the very market it protects. They publish, testify, and file briefs, but they have no stake in the fee flow and cannot change the doctrine by themselves.
narrative_ontology:constraint_stakeholder(fair_use_statutory_exception__market_licensing_reading, copyright_scholars, observer,
    analytical, generational, analytical, national).

% Would benefit from a broad reuse culture and a rich public domain, but they are not parties to litigation or licensing negotiations. Their interests are represented, if at all, by scholars and library associations. Under this reading they inherit a world in which each generation's reuse must be paid for.
narrative_ontology:constraint_stakeholder(fair_use_statutory_exception__market_licensing_reading, future_authors, excluded,
    powerless, generational, constrained, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(fair_use_statutory_exception__market_licensing_reading, major_rights_holders).
narrative_ontology:fixing_cost_class(fair_use_statutory_exception__market_licensing_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Allocates permission to reuse expressive works through markets: where licenses are cheap and enforceable, they reduce bargaining costs and pay authors; the exception covers the residual where licensing is impossible or worthless. The doctrine also provides a settlement and insurance function by marking a zone of non-liability before a court ever rules.
% TRANSFER_FUNCTION: Moves license fees, administrative cuts, and clearance costs from users and downstream creators to rights holders and licensing intermediaries. In the background it moves risk: rights holders hold the option to sue, while users must clear permission or gamble on statutory damages.
% ABSENT_VOICES: Future authors, readers, and the public domain have no seat at the litigation or negotiation table; unlocatable rights holders and noncommercial audiences are similarly absent. They would argue that reuse culture and the public domain are inputs to authorship rather than costs to it. Their absence is structural: only parties with a fee interest can afford to litigate.
% DISAPPEARANCE_RATIONALE: If the reading vanished overnight, licensing markets for excerpts, course reserves, images, clips, and training data would compress sharply; permission prices would fall; libraries would lend and preserve more freely; documentary and scholarly reuse would expand; permission revenue to rights holders would fall; and courts would return to open-ended factor balancing. A large permission economy is organized around this reading, so its disappearance would reorganize publishing, education, and media production rather than leave them unchanged.
% FOUNDING_PROBLEM: Reconciling authorship incentives with reuse: permission rewards creation, but transaction costs and unmarketable uses make a permission-only regime impossible. The exception was the safety valve for uses no licensing market could serve.
% FOUNDING_PROBLEM_CORROBORATION: Rights holders and their licensing agents attest that the problem is live, citing unpaid reuse and piracy. Outside the benefiting parties, library associations, documentary and scholarly coalitions, and many copyright scholars attest that the problem has shifted: licensing markets now exist for nearly every use, so the safety valve is being asked to cover exactly the high-value cases it was built for, while leaving only uses nobody wants. Courts have themselves acknowledged the circularity of potential-market reasoning in their opinions. No neutral party attests that the current calibration is stable.
narrative_ontology:disappearance_verdict(fair_use_statutory_exception__market_licensing_reading, world_rearranges).
narrative_ontology:founding_problem_status(fair_use_statutory_exception__market_licensing_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(fair_use_statutory_exception__market_licensing_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(fair_use_statutory_exception__market_licensing_reading, 'none', 1).
narrative_ontology:epsilon_provenance(fair_use_statutory_exception__market_licensing_reading, 0.82, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(fair_use_statutory_exception__market_licensing_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(fair_use_statutory_exception__market_licensing_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(fair_use_statutory_exception__market_licensing_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness 0.82: for any use with a functioning licensing market the reading converts a free-use permission into a paid license, and the price is set by the party who benefits from the exclusion, while statutory damages make nonpayment catastrophic. Suppression 0.78: enforcement runs through injunctions, statutory damages, fee-shifting, platform takedowns, and insurers who require clearance before distribution; the realistic choice is to clear or forgo. Theater 0.52: courts recite four factors, but under this reading three of them increasingly decorate a market-effect conclusion, and the transformation inquiry becomes gestural when the market question is decisive. Accessibility collapse 0.62: paid alternatives remain, so alternatives are not fully collapsed, but the unlicensed alternative collapses once the reading is applied. Resistance 0.58: libraries, scholars, filmmakers, and users push back, and courts have repeatedly expressed discomfort with the circularity of potential-market reasoning. Claimed type is tangled_rope: the permission system performs real coordination (it pays authors, reduces bargaining costs where transactions are cheap, and supplies a settlement function), and the same structure extracts from users whose transaction costs or bargaining position make them price-takers. A per-seat computation landing on pure extraction for the powerless payer seats would be an intelligible measurement, not an error: from those seats the coordination story is mostly cover.
 *
 * PERSPECTIVAL GAP:
 *   From the rights holder seat the arrangement is a functioning market that pays creators and gives them control over their works; the residual free-use zone is a tolerable subsidy because it targets uses nobody would buy. From the library, scholar, filmmaker, or converter seat the same arrangement is a tollbooth: the price is set by the party who benefits from it, the transaction is often one-sided, and the alternative to paying is abandoning the work. Courts occupy a third seat: they administer a doctrine whose justification they doubt, on dockets dominated by the parties who can afford to litigate. Future authors occupy no seat at all.
 *
 * DIRECTIONALITY LOGIC:
 *   Rights holders and licensing intermediaries are structural beneficiaries: fees flow to them and they set terms, so d sits near the beneficiary end. Libraries, scholars, filmmakers, parody artists, converters, and AI developers are targets: they pay or forgo, and their exit is constrained by the absence of substitutes, so d sits near the target end. Courts are agenda setters with no direct stake in the fee flow. Future authors are excluded: they would benefit from reuse but are not parties. The derivation runs from these declarations and exit options; no override is needed because the structural data already distinguishes the seats, and a power-atom-wide override would blur courts and collecting societies, which hold the same power atom but opposite positions.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding mandate was to resolve permission failures: to allow uses for which no market could exist. Under this reading the mandate inverts. Once market means any market the rights holder could create, the doctrine protects the market it presupposes rather than correcting its failures, and the residual zone shrinks to uses with no value to anyone. The classification prevents mislabeling in both directions: the coordination function is real, which is why this is not pure extraction; the extraction is not incidental, which is why it is not a rope. The mandate has outlived its function for the high-value uses that motivated the doctrine, which makes mandatrophy visible here even while the doctrine's formal machinery continues to run.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    potential_market_circularity,
    'Is a market that exists only because the right to exclude creates it a market for these purposes?',
    'Economic analysis distinguishing markets with voluntary buyers and sellers from hypothetical markets conjured by the owner''s refusal to sell; compare uses where the owner has never licensed and has no capability to serve the demand.',
    'If potential markets count, the exception collapses to de minimis uses; if not, this reading''s extractiveness falls substantially and the residual zone widens to transaction-cost failures.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(potential_market_circularity, conceptual, 'Whether hypothetical licensing markets count as market harm.').

omega_variable(
    licensing_transaction_cost_distribution,
    'How much of the licensing market involves high transaction costs (orphan works, image rights, academic permissions, mixed-media clearance)?',
    'Empirical studies of permission costs, clearance failure rates, and unlocatable rights holders across use categories.',
    'If transaction costs are high and concentrated, the market-failure residual is larger than this reading predicts and its suppression measure overstates the practical reach of licensing.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(licensing_transaction_cost_distribution, empirical, 'Empirical size of the transaction-cost residual.').

omega_variable(
    kernel_reading_location_fair_use,
    'Where is the disagreement between this reading and its siblings structurally located?',
    'Compare the readings'' counterfactual baselines for market harm and their relative weighting of transformation versus market effect against decided cases and statutory history.',
    'If the transformative reading governs, extractiveness falls for valuable reuse; if the narrow-defense reading governs, extractiveness stays high but the burden of proof shifts to the user, changing which seats bear it rather than how much is borne.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_location_fair_use, conceptual, 'This constraint is one reading of the fair_use_statutory_exception kernel; the readings differ on the market-harm baseline and its weight.').

omega_variable(
    suppression_mechanism_self_censorship,
    'Is the measured suppression structural (damages, injunctions, takedowns) or internalized (creators clear or abandon before asking)?',
    'Survey and clearance-behavior data on uses that were never attempted or never requested, compared with uses that were refused.',
    'If internalized, effective suppression is higher than the structural measure suggests, because creators carry the constraint with them after any legal barrier is removed.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(suppression_mechanism_self_censorship, empirical, 'Structural versus internalized suppression mechanism.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(fair_use_statutory_exception__market_licensing_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(fair_tr_t0, fair_use_statutory_exception__market_licensing_reading, theater_ratio, 0, 0.22).
narrative_ontology:measurement(fair_tr_t6, fair_use_statutory_exception__market_licensing_reading, theater_ratio, 6, 0.29).
narrative_ontology:measurement(fair_tr_t12, fair_use_statutory_exception__market_licensing_reading, theater_ratio, 12, 0.35).
narrative_ontology:measurement(fair_tr_t18, fair_use_statutory_exception__market_licensing_reading, theater_ratio, 18, 0.41).
narrative_ontology:measurement(fair_tr_t24, fair_use_statutory_exception__market_licensing_reading, theater_ratio, 24, 0.47).
narrative_ontology:measurement(fair_tr_t30, fair_use_statutory_exception__market_licensing_reading, theater_ratio, 30, 0.52).

% Extraction over time
narrative_ontology:measurement(fair_be_t0, fair_use_statutory_exception__market_licensing_reading, base_extractiveness, 0, 0.55).
narrative_ontology:measurement(fair_be_t6, fair_use_statutory_exception__market_licensing_reading, base_extractiveness, 6, 0.63).
narrative_ontology:measurement(fair_be_t12, fair_use_statutory_exception__market_licensing_reading, base_extractiveness, 12, 0.7).
narrative_ontology:measurement(fair_be_t18, fair_use_statutory_exception__market_licensing_reading, base_extractiveness, 18, 0.75).
narrative_ontology:measurement(fair_be_t24, fair_use_statutory_exception__market_licensing_reading, base_extractiveness, 24, 0.79).
narrative_ontology:measurement(fair_be_t30, fair_use_statutory_exception__market_licensing_reading, base_extractiveness, 30, 0.82).

% Suppression requirement over time
narrative_ontology:measurement(fair_su_t0, fair_use_statutory_exception__market_licensing_reading, suppression_requirement, 0, 0.5).
narrative_ontology:measurement(fair_su_t6, fair_use_statutory_exception__market_licensing_reading, suppression_requirement, 6, 0.58).
narrative_ontology:measurement(fair_su_t12, fair_use_statutory_exception__market_licensing_reading, suppression_requirement, 12, 0.65).
narrative_ontology:measurement(fair_su_t18, fair_use_statutory_exception__market_licensing_reading, suppression_requirement, 18, 0.71).
narrative_ontology:measurement(fair_su_t24, fair_use_statutory_exception__market_licensing_reading, suppression_requirement, 24, 0.75).
narrative_ontology:measurement(fair_su_t30, fair_use_statutory_exception__market_licensing_reading, suppression_requirement, 30, 0.78).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(fair_use_statutory_exception__market_licensing_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(fair_use_statutory_exception__market_licensing_reading, transformative_right_reading).
narrative_ontology:affects_constraint(fair_use_statutory_exception__market_licensing_reading, narrow_defense_reading).

% DUAL FORMULATION NOTE:
% This story is one reading of the fair_use_statutory_exception kernel; its siblings read the same statutory text through different weightings of market effect. They are decomposed rather than averaged because their extractiveness values differ for the same uses: the transformative reading yields low extraction for valuable reuse, the narrow-defense reading yields high extraction with a shifted burden, and this reading yields near-maximal extraction wherever a licensing mechanism exists.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
