% ============================================================================
% CONSTRAINT STORY: divine_marriage_command__substitutionist_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_divine_marriage_command__substitutionist_reading, []).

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
 *   constraint_id: divine_marriage_command__substitutionist_reading
 *   human_readable: Post-Manifesto Monogamy Requirement (Superseding Revelation Reading)
 *   domain: religious/political_theology
 *
 * SUMMARY:
 *   In 1890 the LDS Church's president issued a Manifesto ending the public
 *   practice of plural marriage under federal pressure. The substitutionist
 *   reading is the one the institution adopted: the Manifesto is new
 *   revelation superseding the earlier command, monogamy is now doctrinally
 *   required, and continued plural marriage is apostasy. The constraint is
 *   therefore not the Manifesto alone but the doctrinal regime it produced: a
 *   marriage standard enforced by sealing authority and disciplinary
 *   councils. It coordinates genuine family and community life while
 *   concentrating authority in the hierarchy and distributing heavy costs to
 *   those who took the earlier command literally.
 *
 * KEY AGENTS:
 *   - - first_presidency_and_quorum_of_twelve: agenda setter and institutional beneficiary (institutional/arbitrage) - issues the Manifesto, holds sealing keys, runs disciplinary councils
 *   - - monogamous_church_members: beneficiary with payer exposure (moderate/constrained) - gain respectability and temple access, bear tithe and obedience
 *   - - fundamentalist_plural_families: primary target (moderate/identity_locked) - excommunicated for continuing the practice
 *   - - plural_wives_and_children: primary target (powerless/trapped) - hidden, abandoned, or unacknowledged households
 *   - - us_federal_officials_and_courts: external coercive observer (institutional/arbitrage) - enforced the statutes the Manifesto answered
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(divine_marriage_command__substitutionist_reading, 0.58).
domain_priors:suppression_score(divine_marriage_command__substitutionist_reading, 0.72).
domain_priors:theater_ratio(divine_marriage_command__substitutionist_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(divine_marriage_command__substitutionist_reading, extractiveness, 0.58).
narrative_ontology:constraint_metric(divine_marriage_command__substitutionist_reading, suppression_requirement, 0.72).
narrative_ontology:constraint_metric(divine_marriage_command__substitutionist_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(divine_marriage_command__substitutionist_reading, accessibility_collapse, 0.7).
narrative_ontology:constraint_metric(divine_marriage_command__substitutionist_reading, resistance, 0.5).

% --- Constraint claim ---
narrative_ontology:constraint_claim(divine_marriage_command__substitutionist_reading, tangled_rope).
narrative_ontology:human_readable(divine_marriage_command__substitutionist_reading, "Post-Manifesto Monogamy Requirement (Superseding Revelation Reading)").
narrative_ontology:topic_domain(divine_marriage_command__substitutionist_reading, "religious/political_theology").

domain_priors:requires_active_enforcement(divine_marriage_command__substitutionist_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(divine_marriage_command__substitutionist_reading, 'a30f9a22-5704-43e5-ba5b-f190cc03db23').
narrative_ontology:cs_kernel_codification('a30f9a22-5704-43e5-ba5b-f190cc03db23', fixed_text).
narrative_ontology:cs_authority_grounding('a30f9a22-5704-43e5-ba5b-f190cc03db23', lineage).
narrative_ontology:cs_interpretation_layer_present('a30f9a22-5704-43e5-ba5b-f190cc03db23').
narrative_ontology:cs_reading_relation('a30f9a22-5704-43e5-ba5b-f190cc03db23', divine_marriage_command__continuationist_reading, forecloses).
narrative_ontology:cs_reading_relation('a30f9a22-5704-43e5-ba5b-f190cc03db23', divine_marriage_command__coercion_visibility_reading, influences).
narrative_ontology:cs_axiom('a30f9a22-5704-43e5-ba5b-f190cc03db23', foundational, living_prophet_supersedes_prior_command).
narrative_ontology:cs_axiom_status(living_prophet_supersedes_prior_command, holdable).
narrative_ontology:cs_axiom_grounding('a30f9a22-5704-43e5-ba5b-f190cc03db23', living_prophet_supersedes_prior_command, theological).
narrative_ontology:cs_axiom('a30f9a22-5704-43e5-ba5b-f190cc03db23', secondary, post_manifesto_plural_marriage_is_apostasy).
narrative_ontology:cs_axiom_status(post_manifesto_plural_marriage_is_apostasy, holdable).
narrative_ontology:cs_axiom_grounding('a30f9a22-5704-43e5-ba5b-f190cc03db23', post_manifesto_plural_marriage_is_apostasy, conventional).
narrative_ontology:cs_reference_frame('a30f9a22-5704-43e5-ba5b-f190cc03db23', revelation_supersedes_precedent).
narrative_ontology:cs_drift_state('a30f9a22-5704-43e5-ba5b-f190cc03db23', contemporary, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('a30f9a22-5704-43e5-ba5b-f190cc03db23', '').
narrative_ontology:cs_kernel_id(divine_marriage_command__substitutionist_reading, divine_marriage_command).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(divine_marriage_command__substitutionist_reading, first_presidency_and_quorum_of_twelve).
narrative_ontology:constraint_beneficiary(divine_marriage_command__substitutionist_reading, monogamous_church_members).
narrative_ontology:constraint_victim(divine_marriage_command__substitutionist_reading, fundamentalist_plural_families).
narrative_ontology:constraint_victim(divine_marriage_command__substitutionist_reading, plural_wives_and_children).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(divine_marriage_command__substitutionist_reading, monogamous_church_members).
narrative_ontology:constraint_vindicates(divine_marriage_command__substitutionist_reading, living_prophetic_authority).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Issue the Manifesto, hold the sealing keys, and run the disciplinary councils that classify continued plural marriage as apostasy. They collect tithes, obedience, and legal standing, and they can reinterpret the doctrine without leaving their seats. Between 1890 and 1904 they publicly disavowed plural marriage while a shrinking number of sealings were still authorized; after the Second Manifesto they purged the remaining practitioners from the institution.
narrative_ontology:constraint_stakeholder(divine_marriage_command__substitutionist_reading, first_presidency_and_quorum_of_twelve, agenda_setter,
    institutional, generational, arbitrage, global).

% Gain legal protection, social respectability, and unimpeded access to temple ordinances under the new standard. They also pay tithes and obey the leadership, and leaving means forfeiting the sealing ordinances that define their eternal family; their alternative is not another church but no covenant at all.
narrative_ontology:constraint_stakeholder(divine_marriage_command__substitutionist_reading, monogamous_church_members, beneficiary,
    moderate, biographical, constrained, global).
narrative_ontology:stakeholder_secondary_role(divine_marriage_command__substitutionist_reading, monogamous_church_members, payer).

% Continue plural marriage as a requirement of exaltation and are excommunicated, disfellowshipped, or denied temple access. Their identity is fused with the doctrine the institution has abandoned: leaving costs them their eternal family, and staying costs them membership in the only community that claims to grant it. Some are removed apostles and prominent families; most are ordinary households.
narrative_ontology:constraint_stakeholder(divine_marriage_command__substitutionist_reading, fundamentalist_plural_families, payer,
    moderate, generational, identity_locked, regional).

% After 1890 they live in marriages the church will no longer publicly acknowledge. Some remain hidden in sealed households, some are effectively abandoned for social protection, and their children inherit contested status. They cannot remarry (sealed to one man for eternity) and cannot leave without forfeiting exaltation; their consent was never the subject of the decision.
narrative_ontology:constraint_stakeholder(divine_marriage_command__substitutionist_reading, plural_wives_and_children, payer,
    powerless, generational, trapped, regional).

% Enforced the anti-polygamy statutes through disincorporation, escheatment, and disenfranchisement, and read the Manifesto as capitulation. The substitutionist reading assigns them the occasion rather than the cause of the change; the Smoot hearings kept their enforcement pressure on through 1904 and beyond.
narrative_ontology:constraint_stakeholder(divine_marriage_command__substitutionist_reading, us_federal_officials_and_courts, observer,
    institutional, generational, arbitrage, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(divine_marriage_command__substitutionist_reading, first_presidency_and_quorum_of_twelve).
narrative_ontology:fixing_cost_class(divine_marriage_command__substitutionist_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: It coordinates marriage, kinship, sealing lineage, and communal membership under a single claimed authority to bind on earth and in heaven. It settles who is married to whom for eternity, which children are sealed to which parents, who may enter the temple, and who counts as a member in good standing, in a community whose founding prophet taught a marriage form the surrounding state criminalized.
% TRANSFER_FUNCTION: It moves obedience, tithes, marital access, and sealing authority from members to the institutional hierarchy that holds the keys. After 1890 it also moves social respectability and legal protection into the institution, while the costs of the transition fall on the plural wives and children whose marriages become unacknowledgeable and on the fundamentalist families excommunicated for continuing the practice.
% ABSENT_VOICES: Plural wives were not consulted before the Manifesto: in 1886 and 1890 LDS women held mass meetings and petitioned Congress against anti-polygamy legislation, defending plural marriage, while the leadership negotiated its end. Dissenting apostles (John W. Taylor, Matthias Cowley) were removed from the Quorum rather than answered. Fundamentalist women excommunicated after 1904 appear in no institutional record of the doctrine's formulation.
% DISAPPEARANCE_RATIONALE: If the monogamy requirement and its apostasy classification vanished overnight, plural marriage would be readmitted, sealings and household structures would reorganize, the property and legal settlement with the federal government would unwind, and the fundamentalist movements that exist because of the exclusion would lose their reason for being separate. Temple access, inheritance of sealing status, and the presidency's authority over family formation would all have to be re-coordinated.
% FOUNDING_PROBLEM: The church had canonized a command to practice plural marriage (D&C 132) while the federal government had disincorporated it, escheated its property, and disenfranchised its members; it needed a way to end the practice without repudiating the canon or the prophetic authority that had instituted it.
% FOUNDING_PROBLEM_CORROBORATION: The leadership attests that the Manifesto was revelation resolving a conflict of divine commands (Woodruff's diary and conference addresses; the 2014 Gospel Topics essay, which also acknowledges the political pressure). Outside the benefiting parties, federal officials, Mormon historians, and fundamentalist leaders attest that the founding problem was legal survival and that the resolution was capitulation presented as revelation. No source outside the hierarchy attests that the problem was purely doctrinal.
narrative_ontology:disappearance_verdict(divine_marriage_command__substitutionist_reading, world_rearranges).
narrative_ontology:founding_problem_status(divine_marriage_command__substitutionist_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(divine_marriage_command__substitutionist_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(divine_marriage_command__substitutionist_reading, 'none', 1).
narrative_ontology:epsilon_provenance(divine_marriage_command__substitutionist_reading, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(divine_marriage_command__substitutionist_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(divine_marriage_command__substitutionist_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(divine_marriage_command__substitutionist_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is authored at 0.58 because the arrangement delivers real coordination (marriage, kinship, sealing, community) while concentrating authority and imposing heavy, unequal costs on those who cannot conform or cannot leave. Suppression is 0.72 because persistence depends on excommunication, sealing cancellation, and social exclusion rather than on participant preference. Theater is 0.45 because between 1890 and 1904 the church publicly disavowed plural marriage while a shrinking number of sealings were still authorized; the measurement series peaks at 1898 and declines after the 1904 Second Manifesto, when enforcement became real. The claim (tangled_rope) and the metrics are authored independently: the claim states what I believe is structurally true, the metrics what I believe is descriptively true.
 *
 * PERSPECTIVAL GAP:
 *   From the presidency seat the regime is stewardship over a covenant people navigating a hostile state. From the fundamentalist seat the same structure is a demand to abandon a doctrine the leadership once taught as essential to exaltation. From the plural wife's seat it is abandonment without a hearing. The engine computes these seats from the structural data rather than from the institution's self-description.
 *
 * DIRECTIONALITY LOGIC:
 *   The presidency and quorum sit nearest the beneficiary end: they set the rule, hold the keys, collect tithes, and gain legal standing. Monogamous members are mixed: they receive respectability and temple access but bear obedience and tithing. Fundamentalist families and plural wives sit near the target end: identity-locked or trapped, they pay excommunication, hidden status, and economic loss. The federal government is external to the constraint - it imposed the alternative legal order and collects no part of the church's extraction.
 *
 * MANDATROPHY ANALYSIS:
 *   The original command's practical mandate did not disappear; the institution's authority to declare it superseded is what persisted. Calling this pure extraction (snare) would miss the real coordination of family and community life. Calling it rope would miss the excommunication machinery and the asymmetry between those who hold the keys and those who lose their families. The tangled rope classification holds both, and the post-Manifesto sealing record is the test of whether the supersession was doctrinal or theatrical.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_substitutionist,
    'Is the Manifesto''s authority that of superseding revelation, or of prudential suspension under duress?',
    'Compare the doctrinal status assigned to D&C 132 after 1904 with the actual sealing practice: if plural sealings continued under authorization while the practice was condemned, the supersession is prudential in practice; if the practice ended and the doctrine was reinterpreted, it is substitution.',
    'If prudential, this constraint is a scaffold of duress rather than a superseding command, and the continuationist reading''s extraction profile applies to the same referent.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_substitutionist, conceptual, 'Committer-structure omega: this story is one reading of the divine_marriage_command kernel; the sibling readings locate the Manifesto''s authority differently.').

omega_variable(
    revelation_versus_coercion_causation,
    'Did the 1890 Manifesto arise from revelation, or from federal coercion (Edmunds-Tucker disincorporation, escheat, disenfranchisement)?',
    'Close reading of Woodruff''s diary and the political timeline: the Manifesto followed the Supreme Court''s upholding of the Edmunds-Tucker Act in May 1890 and the campaign for statehood; no contemporaneous record separates the two causes.',
    'If coercion is the operative cause, the constraint''s authority grounding shifts from lineage toward extraction and the suppression is substantially externally imposed rather than internally generated.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(revelation_versus_coercion_causation, empirical, 'Whether the Manifesto''s cause was revelation or legal duress.').

omega_variable(
    post_manifesto_sealing_scale,
    'How many plural marriages were authorized between 1890 and 1904, and who bore the risk of them?',
    'Count documented sealings (historians'' estimates run to the low hundreds) against the church''s public statements, and cross-check the women''s household and economic records.',
    'A substantial count raises the theater ratio and shows the constraint''s persistence depended on concealment and on the women''s silence; a negligible count supports a genuine doctrinal transition.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(post_manifesto_sealing_scale, empirical, 'The scale of continued plural sealings after the Manifesto.').

omega_variable(
    suppression_mechanism_structural_or_internalized,
    'Is the suppression borne by plural wives and fundamentalists structural (excommunication, law) or internalized (the belief that leaving forfeits exaltation)?',
    'Post-exit trajectories: whether those who left retained the doctrinal frame and sought alternative sealing authority (internalized) or returned to ordinary life once legal pressure lifted (structural).',
    'If internalized, the effective suppression exceeds the structural measure and the identity_locked exit of the fundamentalist seat is confirmed.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_structural_or_internalized, empirical, 'Structural versus internalized suppression in the marriage constraint.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(divine_marriage_command__substitutionist_reading, 1890, 1910).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(divi_tr_t1890, divine_marriage_command__substitutionist_reading, theater_ratio, 1890, 0.6).
narrative_ontology:measurement(divi_tr_t1894, divine_marriage_command__substitutionist_reading, theater_ratio, 1894, 0.65).
narrative_ontology:measurement(divi_tr_t1898, divine_marriage_command__substitutionist_reading, theater_ratio, 1898, 0.7).
narrative_ontology:measurement(divi_tr_t1902, divine_marriage_command__substitutionist_reading, theater_ratio, 1902, 0.62).
narrative_ontology:measurement(divi_tr_t1904, divine_marriage_command__substitutionist_reading, theater_ratio, 1904, 0.55).
narrative_ontology:measurement(divi_tr_t1907, divine_marriage_command__substitutionist_reading, theater_ratio, 1907, 0.48).
narrative_ontology:measurement(divi_tr_t1910, divine_marriage_command__substitutionist_reading, theater_ratio, 1910, 0.45).

% Extraction over time
narrative_ontology:measurement(divi_be_t1890, divine_marriage_command__substitutionist_reading, base_extractiveness, 1890, 0.42).
narrative_ontology:measurement(divi_be_t1894, divine_marriage_command__substitutionist_reading, base_extractiveness, 1894, 0.46).
narrative_ontology:measurement(divi_be_t1898, divine_marriage_command__substitutionist_reading, base_extractiveness, 1898, 0.49).
narrative_ontology:measurement(divi_be_t1902, divine_marriage_command__substitutionist_reading, base_extractiveness, 1902, 0.52).
narrative_ontology:measurement(divi_be_t1904, divine_marriage_command__substitutionist_reading, base_extractiveness, 1904, 0.54).
narrative_ontology:measurement(divi_be_t1907, divine_marriage_command__substitutionist_reading, base_extractiveness, 1907, 0.57).
narrative_ontology:measurement(divi_be_t1910, divine_marriage_command__substitutionist_reading, base_extractiveness, 1910, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(divi_su_t1890, divine_marriage_command__substitutionist_reading, suppression_requirement, 1890, 0.5).
narrative_ontology:measurement(divi_su_t1894, divine_marriage_command__substitutionist_reading, suppression_requirement, 1894, 0.55).
narrative_ontology:measurement(divi_su_t1898, divine_marriage_command__substitutionist_reading, suppression_requirement, 1898, 0.6).
narrative_ontology:measurement(divi_su_t1902, divine_marriage_command__substitutionist_reading, suppression_requirement, 1902, 0.65).
narrative_ontology:measurement(divi_su_t1904, divine_marriage_command__substitutionist_reading, suppression_requirement, 1904, 0.7).
narrative_ontology:measurement(divi_su_t1907, divine_marriage_command__substitutionist_reading, suppression_requirement, 1907, 0.71).
narrative_ontology:measurement(divi_su_t1910, divine_marriage_command__substitutionist_reading, suppression_requirement, 1910, 0.72).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(divine_marriage_command__substitutionist_reading, identity_coordination).
narrative_ontology:affects_constraint(divine_marriage_command__substitutionist_reading, divine_marriage_command__continuationist_reading).
narrative_ontology:affects_constraint(divine_marriage_command__substitutionist_reading, divine_marriage_command__coercion_visibility_reading).

% DUAL FORMULATION NOTE:
% The divine_marriage_command kernel decomposes into three readings of the same 1890-1904 settlement: continuationist (polygamy remains valid; Manifesto prudential), coercion_visibility (Manifesto as coerced survival move), and substitutionist (Manifesto as superseding revelation). Each has its own extraction profile over the same referent; they are linked as a family rather than averaged into one story.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
