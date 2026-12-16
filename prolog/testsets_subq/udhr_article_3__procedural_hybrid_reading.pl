% ============================================================================
% CONSTRAINT STORY: udhr_article_3__procedural_hybrid_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-05
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_udhr_article_3__procedural_hybrid_reading, []).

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
    narrative_ontology:suppression_profile/2,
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
 *   constraint_id: udhr_article_3__procedural_hybrid_reading
 *   human_readable: UDHR Article 3: Procedural Guarantee Without Substantive Resolution
 *   domain: legal/political
 *
 * SUMMARY:
 *   Article 3 of the Universal Declaration of Human Rights is instantiated
 *   here as a procedural guarantee. Its determinate content, on this reading,
 *   is the requirement that deprivations of liberty be reviewable and that
 *   torture be absolutely prohibited, together with the availability of
 *   judicial remedies; its substantive content, whether liberty and security
 *   of person also require material conditions of life, is left unresolved.
 *   The constraint is administered by state parties, applied by national
 *   courts, and interpreted by treaty bodies and special procedures, and it
 *   is experienced differently from each of those seats: as a bounded
 *   framework that preserves policy space, as an interpretive project whose
 *   authority depends on consensus, as a procedure that decides lawfulness
 *   but not justice, and as a text that names security while leaving its
 *   material basis unaddressed. The metrics describe an arrangement that
 *   genuinely coordinates, since a real procedural baseline exists, while
 *   distributing its costs and gains asymmetrically: states keep the
 *   substantive field and the legitimacy of the procedural form, while
 *   detained persons, torture survivors, and materially deprived claimants
 *   bear the consequences of the unresolved question.
 *
 * KEY AGENTS:
 *   - state_parties: agenda setter and beneficiary (institutional/constrained) - administers detention, reports to treaty bodies, captures the legitimacy of the procedural form
 *   - treaty_body_interpreters: interpretive agenda setter and beneficiary (organized/constrained) - issues general comments and reviews reports; authority depends on keeping the substantive contest open
 *   - national_courts: enforcement seat (powerful/constrained) - hears habeas petitions and torture claims; bound to apply the text without resolving its substantive reach
 *   - detained_persons: primary target (powerless/trapped) - bears the limits of the procedural shell
 *   - torture_survivors: target (powerless/constrained) - bears the enforcement gap of the absolute prohibition
 *   - materially_deprived_claimants: target and excluded voice (powerless/constrained) - their substantive claim is deferred by the text's non-resolution
 *   - human_rights_ngos: analytical seat (organized/mobile) - documents and litigates but does not adjudicate
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(udhr_article_3__procedural_hybrid_reading, 0.45).
domain_priors:suppression_score(udhr_article_3__procedural_hybrid_reading, 0.38).
domain_priors:theater_ratio(udhr_article_3__procedural_hybrid_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(udhr_article_3__procedural_hybrid_reading, extractiveness, 0.45).
narrative_ontology:constraint_metric(udhr_article_3__procedural_hybrid_reading, suppression_requirement, 0.38).
narrative_ontology:constraint_metric(udhr_article_3__procedural_hybrid_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(udhr_article_3__procedural_hybrid_reading, accessibility_collapse, 0.42).
narrative_ontology:constraint_metric(udhr_article_3__procedural_hybrid_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(udhr_article_3__procedural_hybrid_reading, tangled_rope).
narrative_ontology:human_readable(udhr_article_3__procedural_hybrid_reading, "UDHR Article 3: Procedural Guarantee Without Substantive Resolution").
narrative_ontology:topic_domain(udhr_article_3__procedural_hybrid_reading, "legal/political").

domain_priors:requires_active_enforcement(udhr_article_3__procedural_hybrid_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(udhr_article_3__procedural_hybrid_reading, '3555c606-e409-4dee-a624-00ee47b392f3').
narrative_ontology:cs_kernel_codification('3555c606-e409-4dee-a624-00ee47b392f3', fixed_text).
narrative_ontology:cs_authority_grounding('3555c606-e409-4dee-a624-00ee47b392f3', lineage).
narrative_ontology:cs_interpretation_layer_present('3555c606-e409-4dee-a624-00ee47b392f3').
narrative_ontology:cs_reading_relation('3555c606-e409-4dee-a624-00ee47b392f3', udhr_article_3__negative_liberty_reading, coexists_with).
narrative_ontology:cs_reading_relation('3555c606-e409-4dee-a624-00ee47b392f3', udhr_article_3__positive_entitlement_reading, influences).
narrative_ontology:cs_axiom('3555c606-e409-4dee-a624-00ee47b392f3', foundational, procedural_core_is_determinate_content).
narrative_ontology:cs_axiom_status(procedural_core_is_determinate_content, holdable).
narrative_ontology:cs_axiom_grounding('3555c606-e409-4dee-a624-00ee47b392f3', procedural_core_is_determinate_content, conventional).
narrative_ontology:cs_axiom('3555c606-e409-4dee-a624-00ee47b392f3', foundational, substantive_liberty_welfare_contest_remains_open).
narrative_ontology:cs_axiom_status(substantive_liberty_welfare_contest_remains_open, holdable).
narrative_ontology:cs_axiom_grounding('3555c606-e409-4dee-a624-00ee47b392f3', substantive_liberty_welfare_contest_remains_open, conventional).
narrative_ontology:cs_reference_frame('3555c606-e409-4dee-a624-00ee47b392f3', procedural_guarantee_framework).
narrative_ontology:cs_drift_state('3555c606-e409-4dee-a624-00ee47b392f3', contemporary_positive_obligations_era, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('3555c606-e409-4dee-a624-00ee47b392f3', '').
narrative_ontology:cs_kernel_id(udhr_article_3__procedural_hybrid_reading, udhr_article_3).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(udhr_article_3__procedural_hybrid_reading, state_parties).
narrative_ontology:constraint_beneficiary(udhr_article_3__procedural_hybrid_reading, treaty_body_interpreters).
narrative_ontology:constraint_victim(udhr_article_3__procedural_hybrid_reading, detained_persons).
narrative_ontology:constraint_victim(udhr_article_3__procedural_hybrid_reading, torture_survivors).
narrative_ontology:constraint_victim(udhr_article_3__procedural_hybrid_reading, materially_deprived_claimants).
narrative_ontology:constraint_vindicates(udhr_article_3__procedural_hybrid_reading, procedural_due_process_primacy).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Sign and ratify the instrument, operate the detention and security apparatus, and report to treaty bodies. They are bound by the procedural guarantees and can be named and shamed for violating them, but they also retain the substantive policy field: nothing in the arrangement requires them to treat material deprivation as a rights violation. They keep the discretion the unresolved question leaves them, and they carry the reporting, litigation, and reputational costs of administering the regime.
narrative_ontology:constraint_stakeholder(udhr_article_3__procedural_hybrid_reading, state_parties, agenda_setter,
    institutional, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(udhr_article_3__procedural_hybrid_reading, state_parties, beneficiary).

% Members of the Human Rights Committee, special rapporteurs, and the international lawyers who staff them. They issue general comments, review state reports, and hear individual communications where the state has accepted the procedure. Their authority rests on speaking for the text, and their institution depends on the consensus that keeps the substantive question open; resolving it would align them with one faction of states against another.
narrative_ontology:constraint_stakeholder(udhr_article_3__procedural_hybrid_reading, treaty_body_interpreters, agenda_setter,
    organized, biographical, constrained, global).
narrative_ontology:stakeholder_secondary_role(udhr_article_3__procedural_hybrid_reading, treaty_body_interpreters, beneficiary).

% Hear habeas petitions, torture claims, and constitutional challenges. They must apply the text to individual cases without a settled answer on whether it mandates material provision, so they tend to decide procedurally and defer substantively. Their decisions are reviewable by higher courts and depend on the state's apparatus to be executed.
narrative_ontology:constraint_stakeholder(udhr_article_3__procedural_hybrid_reading, national_courts, agenda_setter,
    powerful, generational, constrained, national).

% Held in state custody and dependent on review for release. The procedure gives them a forum to contest the lawfulness of detention and a court can order release, but the review tests procedural regularity rather than whether the detention should have occurred, and release depends on the state's compliance with the order.
narrative_ontology:constraint_stakeholder(udhr_article_3__procedural_hybrid_reading, detained_persons, payer,
    powerless, biographical, trapped, national).

% The text prohibits torture without qualification, but investigation, prosecution, and reparation run through the same state institutions that operate detention. They can file complaints and seek asylum or regional remedies; the outcome turns on evidentiary access and on political will that the text does not itself supply.
narrative_ontology:constraint_stakeholder(udhr_article_3__procedural_hybrid_reading, torture_survivors, payer,
    powerless, biographical, constrained, national).

% Argue that security of person and the right to life cannot be meaningful without subsistence, housing, or healthcare. The procedural reading gives them standing only if they can frame deprivation as a procedural failure or as an immediate threat to life, and the substantive question stays open. Domestic constitutional and regional routes remain available in some jurisdictions, but they have no seat where the text's meaning is settled.
narrative_ontology:constraint_stakeholder(udhr_article_3__procedural_hybrid_reading, materially_deprived_claimants, payer,
    powerless, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(udhr_article_3__procedural_hybrid_reading, materially_deprived_claimants, excluded).

% Document violations, submit shadow reports, and litigate on behalf of the other seats. They see the whole structure and publish on the gap between procedural protection and substantive outcome, but they hold no authority to interpret or enforce; their influence runs through the same channels the claimants use.
narrative_ontology:constraint_stakeholder(udhr_article_3__procedural_hybrid_reading, human_rights_ngos, observer,
    organized, biographical, mobile, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(udhr_article_3__procedural_hybrid_reading, state_parties).
narrative_ontology:fixing_cost_class(udhr_article_3__procedural_hybrid_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a common procedural baseline for state conduct toward persons: detention must be reviewable, torture is prohibited absolutely, and judicial remedies must be available. It lets states, courts, and individuals coordinate on what counts as a legitimate deprivation of liberty without requiring agreement on whether the text also mandates material provision.
% TRANSFER_FUNCTION: Moves legitimacy and discretionary coercive authority toward state parties, which retain the substantive policy field, and interpretive authority toward treaty bodies and courts; the costs of the unresolved substantive question fall on detained persons, torture survivors, and materially deprived claimants.
% ABSENT_VOICES: Materially deprived claimants have no seat at the interpretive table where the substantive question is kept open; torture survivors and detained persons appear only through communications procedures that many states have not accepted. They would argue that security of person is empty without material conditions, but the procedural frame gives them limited standing to say so.
% DISAPPEARANCE_RATIONALE: If the procedural guarantees and the institutions built on them vanished overnight, habeas review, the treaty-body reporting and communications machinery, the torture prohibition's monitoring apparatus, and the interpretive settlement that keeps the substantive question open would all have to be rebuilt; states would regain unconstrained discretion over detention while the text's substantive meaning would become immediately contested.
% FOUNDING_PROBLEM: Post-war agreement that persons hold a right to life, liberty, and security, and that state conduct toward them must be procedurally bounded: no arbitrary killing or detention and no torture, enforced through reviewable legal process.
% FOUNDING_PROBLEM_CORROBORATION: State parties attest the procedural problem is live and cite ongoing security threats; treaty-body general comments and independent monitors attest that torture, arbitrary detention, and material deprivation persist, and that the text's substantive content remains disputed. No party outside the beneficiary set attests that the broader security-of-person problem has been solved.
narrative_ontology:disappearance_verdict(udhr_article_3__procedural_hybrid_reading, world_rearranges).
narrative_ontology:founding_problem_status(udhr_article_3__procedural_hybrid_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(udhr_article_3__procedural_hybrid_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(udhr_article_3__procedural_hybrid_reading, 'none', 1).
narrative_ontology:epsilon_provenance(udhr_article_3__procedural_hybrid_reading, 0.45, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(udhr_article_3__procedural_hybrid_reading_tests).
:- end_tests(udhr_article_3__procedural_hybrid_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.45. The procedural guarantees are real: habeas review exists in many jurisdictions, the torture prohibition is non-derogable in text, and treaty bodies hear communications where states have accepted them. But the same arrangement leaves the substantive question open, which preserves a wide discretionary field for states and leaves the most exposed persons without a substantive claim. The value is moderate rather than low because protective and legitimating functions are carried by the same structure, and moderate rather than high because the protection is not fictional. Suppression is 0.38: the arrangement governs rather than coerces directly, but it is backed by the detention apparatus and its persistence depends on state consent and on the absence of enforceable substantive alternatives. Theater is 0.42: reporting cycles, periodic reviews, and general comments absorb substantial institutional effort relative to protective output, and the deliberate non-resolution is partly a performance of consensus. Accessibility collapse is 0.42: once the text is understood as procedural, the substantive welfare route through Article 3 closes, but other routes (ICESCR, regional courts, domestic constitutions) remain open. Resistance is 0.45: states resist substantive expansion through reservations and non-acceptance of communications procedures, while claimants and advocates press both procedural and substantive claims. The temporal series runs on one shared grid of seven points so every metric has an authored value at every examined time; extractiveness and theater both rise because the interpretive machinery expanded substantially after 1948 while the substantive question remained unresolved, so the ratio of institutional activity to substantive protection grew.
 *
 * PERSPECTIVAL GAP:
 *   From the state party seat the arrangement is a bounded, workable framework that constrains conduct while leaving democratic policy space. From the treaty-body seat it is an interpretive project whose authority depends on not resolving the contest. From the detained person's seat it is a procedure that decides whether they are held lawfully but not whether they should be held at all. From the materially deprived claimant's seat it is a text that names security while treating the material basis of security as unaddressed. The engine computes the per-seat divergence from power and exit; the authored claim does not adjudicate it.
 *
 * DIRECTIONALITY LOGIC:
 *   State parties and treaty-body interpreters are declared beneficiaries: states keep the substantive policy field and the legitimacy of running a rights-respecting procedure, and the interpretive apparatus accrues the authority of speaking for the text. Detained persons, torture survivors, and materially deprived claimants are declared victims: they bear the costs of the unresolved question and of selective enforcement. National courts sit near the middle, since the same structure that gives them authority constrains them. NGOs are analytical: organized and mobile, but without decision authority. The institutional override exists because the derived value for state parties would sit near the full-beneficiary end (they are declared beneficiaries and hold the agenda), while they are also the addressees of the obligation: they carry reporting burdens, litigation exposure, and reputational costs, and their exit through denunciation or reservation is constrained by the regime they administer. The derived value would understate that exposure; 0.35 records that they are more beneficiary than target but not pure recipients.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate question is whether the procedural form still serves the problem it was built for. Two mislabels are available. Reading the arrangement as pure coordination would miss that keeping the substantive question open is advantageous to the seats that capture its legitimacy. Reading it as pure extraction would miss that habeas and the torture prohibition do real protective work. The tangled-rope classification holds both: a genuine coordination function and an asymmetric distribution that depends on active enforcement. The founding-problem status is contested rather than dead because the problem itself is disputed: states attest the procedural arbitrariness problem is live, while claimants attest that security of person was always broader than procedure.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_udhr_article_3,
    'Where is the disagreement located among the readings of UDHR Article 3, and what would a sibling reading change structurally?',
    'Side-by-side comparison of the three readings'' beneficiary and victim structures: the negative liberty reading maps security to freedom from state violence, the positive entitlement reading maps it to material conditions, and this procedural hybrid reading leaves the substantive question open while fixing the procedural content.',
    'Adopting the positive entitlement sibling would move materially deprived claimants from payer to beneficiary and state parties from beneficiary toward duty-bearing payer, raising effective extraction for states and lowering it for claimants; adopting the negative liberty sibling would narrow the victim set to detainees and torture survivors and lower extraction overall.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_udhr_article_3, conceptual, 'Committer structure: this is the procedural_hybrid_reading of kernel udhr_article_3, and the readings disagree on whether Article 3''s substantive content is non-interference or material provision.').

omega_variable(
    substantive_resolution_effect,
    'Does procedural protection without substantive resolution improve the position of the vulnerable or legitimate the status quo?',
    'Comparative outcome data: habeas release rates, torture investigation and prosecution rates, and welfare litigation success where security of person has been given material content versus where it has not.',
    'If legitimation dominates, extractiveness rises and the constraint moves toward the snare end; if protection dominates, extractiveness falls toward the rope end.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(substantive_resolution_effect, empirical, 'Whether the procedural shell is protective or legitimating.').

omega_variable(
    torture_prohibition_enforcement_gap,
    'Is the absolute torture prohibition operative or formal in practice?',
    'Compare investigations, prosecutions, and reparations against independent documentation of torture prevalence, across states with and without preventive visit mechanisms.',
    'If the prohibition is formal only, theater ratio and extractiveness are understated and the reading''s claim of a non-derogable core becomes aspirational rather than descriptive.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(torture_prohibition_enforcement_gap, empirical, 'Operative versus formal status of the non-derogable prohibition.').

omega_variable(
    derogation_regime_function,
    'Is the emergency derogation regime a procedural safeguard against arbitrary detention or a procedural authorization of it?',
    'Review derogation notifications, judicial review availability during emergencies, and the duration and outcome of emergency detentions.',
    'If derogation functions as authorization, suppression is higher than authored and accessibility collapse rises; if it functions as safeguard, the procedural reading''s protective claim is strengthened.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(derogation_regime_function, conceptual, 'Safeguard versus authorization function of derogation procedure.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(udhr_article_3__procedural_hybrid_reading, 0, 78).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(udhr_tr_t0, udhr_article_3__procedural_hybrid_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(udhr_tr_t13, udhr_article_3__procedural_hybrid_reading, theater_ratio, 13, 0.24).
narrative_ontology:measurement(udhr_tr_t26, udhr_article_3__procedural_hybrid_reading, theater_ratio, 26, 0.28).
narrative_ontology:measurement(udhr_tr_t39, udhr_article_3__procedural_hybrid_reading, theater_ratio, 39, 0.32).
narrative_ontology:measurement(udhr_tr_t52, udhr_article_3__procedural_hybrid_reading, theater_ratio, 52, 0.36).
narrative_ontology:measurement(udhr_tr_t65, udhr_article_3__procedural_hybrid_reading, theater_ratio, 65, 0.39).
narrative_ontology:measurement(udhr_tr_t78, udhr_article_3__procedural_hybrid_reading, theater_ratio, 78, 0.42).

% Extraction over time
narrative_ontology:measurement(udhr_be_t0, udhr_article_3__procedural_hybrid_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(udhr_be_t13, udhr_article_3__procedural_hybrid_reading, base_extractiveness, 13, 0.32).
narrative_ontology:measurement(udhr_be_t26, udhr_article_3__procedural_hybrid_reading, base_extractiveness, 26, 0.35).
narrative_ontology:measurement(udhr_be_t39, udhr_article_3__procedural_hybrid_reading, base_extractiveness, 39, 0.38).
narrative_ontology:measurement(udhr_be_t52, udhr_article_3__procedural_hybrid_reading, base_extractiveness, 52, 0.41).
narrative_ontology:measurement(udhr_be_t65, udhr_article_3__procedural_hybrid_reading, base_extractiveness, 65, 0.43).
narrative_ontology:measurement(udhr_be_t78, udhr_article_3__procedural_hybrid_reading, base_extractiveness, 78, 0.45).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(udhr_article_3__procedural_hybrid_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(udhr_article_3__procedural_hybrid_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(udhr_article_3__procedural_hybrid_reading, udhr_article_3__negative_liberty_reading).
narrative_ontology:affects_constraint(udhr_article_3__procedural_hybrid_reading, udhr_article_3__positive_entitlement_reading).

% DUAL FORMULATION NOTE:
% Article 3 of the UDHR is a single kernel with three declared readings that differ in epsilon and in beneficiary/victim structure: negative_liberty_reading (security as freedom from state violence), positive_entitlement_reading (security as material provision), and procedural_hybrid_reading (procedural content determinate, substantive contest open). They are separate constraints, not one constraint with a measurement parameter: the epsilon referent is the standing arrangement under contest in each case, assessed by that reading's own lights.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(udhr_article_3__procedural_hybrid_reading, institutional, 0.35).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
