% ============================================================================
% CONSTRAINT STORY: fair_use_four_factor_test__user_centric_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_fair_use_four_factor_test__user_centric_reading, []).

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
 *   constraint_id: fair_use_four_factor_test__user_centric_reading
 *   human_readable: Fair Use Four-Factor Test (User-Centric Reading)
 *   domain: legal/intellectual_property/cultural_production
 *
 * SUMMARY:
 *   The fair use four-factor test (17 U.S.C. Section 107) is a single
 *   statutory clause that courts, creators, and users read in structurally
 *   different ways. This story is the user-centric reading: fair use is an
 *   affirmative right held by users, and the four factors are weighed to
 *   preserve public access and cultural production. It is one reading of a
 *   contested kernel - the creator-centric and transformative-use readings
 *   are separate constraint stories, linked here through
 *   network.affects_constraints - and it is authored as a clean constraint
 *   with its own extractiveness, its own beneficiary and victim sets, and its
 *   own stakeholder surface. The reading does not deny that rights holders
 *   bear cost; it denies that the cost-bearing is a concession from an owner
 *   rather than the price of a right. The metrics are authored independently
 *   of that normative claim: the structure does both coordination and
 *   extraction, and the reading's own preferred label would be the simpler
 *   coordination story.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(fair_use_four_factor_test__user_centric_reading, 0.45).
domain_priors:suppression_score(fair_use_four_factor_test__user_centric_reading, 0.6).
domain_priors:theater_ratio(fair_use_four_factor_test__user_centric_reading, 0.5).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(fair_use_four_factor_test__user_centric_reading, extractiveness, 0.45).
narrative_ontology:constraint_metric(fair_use_four_factor_test__user_centric_reading, suppression_requirement, 0.6).
narrative_ontology:constraint_metric(fair_use_four_factor_test__user_centric_reading, theater_ratio, 0.5).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(fair_use_four_factor_test__user_centric_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(fair_use_four_factor_test__user_centric_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(fair_use_four_factor_test__user_centric_reading, tangled_rope).
narrative_ontology:human_readable(fair_use_four_factor_test__user_centric_reading, "Fair Use Four-Factor Test (User-Centric Reading)").
narrative_ontology:topic_domain(fair_use_four_factor_test__user_centric_reading, "legal/intellectual_property/cultural_production").

domain_priors:requires_active_enforcement(fair_use_four_factor_test__user_centric_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(fair_use_four_factor_test__user_centric_reading, '8df923eb-7ecd-4179-bbfb-6d6b3def2e79').
narrative_ontology:cs_kernel_codification('8df923eb-7ecd-4179-bbfb-6d6b3def2e79', formalized).
narrative_ontology:cs_authority_grounding('8df923eb-7ecd-4179-bbfb-6d6b3def2e79', practice).
narrative_ontology:cs_interpretation_layer_present('8df923eb-7ecd-4179-bbfb-6d6b3def2e79').
narrative_ontology:cs_reading_relation('8df923eb-7ecd-4179-bbfb-6d6b3def2e79', fair_use_four_factor_test__creator_centric_reading, influences).
narrative_ontology:cs_reading_relation('8df923eb-7ecd-4179-bbfb-6d6b3def2e79', fair_use_four_factor_test__transformative_use_reading, coexists_with).
narrative_ontology:cs_axiom('8df923eb-7ecd-4179-bbfb-6d6b3def2e79', foundational, users_hold_affirmative_fair_use_right).
narrative_ontology:cs_axiom_status(users_hold_affirmative_fair_use_right, holdable).
narrative_ontology:cs_axiom_grounding('8df923eb-7ecd-4179-bbfb-6d6b3def2e79', users_hold_affirmative_fair_use_right, deontological).
narrative_ontology:cs_axiom('8df923eb-7ecd-4179-bbfb-6d6b3def2e79', foundational, cultural_production_depends_on_unauthorized_reuse).
narrative_ontology:cs_axiom_status(cultural_production_depends_on_unauthorized_reuse, holdable).
narrative_ontology:cs_axiom_grounding('8df923eb-7ecd-4179-bbfb-6d6b3def2e79', cultural_production_depends_on_unauthorized_reuse, empirically_contingent).
narrative_ontology:cs_axiom('8df923eb-7ecd-4179-bbfb-6d6b3def2e79', secondary, noncommercial_use_presumptively_fair).
narrative_ontology:cs_axiom_status(noncommercial_use_presumptively_fair, overridden).
narrative_ontology:cs_axiom_grounding('8df923eb-7ecd-4179-bbfb-6d6b3def2e79', noncommercial_use_presumptively_fair, conventional).
narrative_ontology:cs_reference_frame('8df923eb-7ecd-4179-bbfb-6d6b3def2e79', affirmative_public_access_right).
narrative_ontology:cs_drift_state('8df923eb-7ecd-4179-bbfb-6d6b3def2e79', post_warhol_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('8df923eb-7ecd-4179-bbfb-6d6b3def2e79', '').
narrative_ontology:cs_kernel_id(fair_use_four_factor_test__user_centric_reading, fair_use_four_factor_test).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(fair_use_four_factor_test__user_centric_reading, educational_and_library_users).
narrative_ontology:constraint_beneficiary(fair_use_four_factor_test__user_centric_reading, downstream_creators_and_critics).
narrative_ontology:constraint_beneficiary(fair_use_four_factor_test__user_centric_reading, commercial_intermediaries).
narrative_ontology:constraint_victim(fair_use_four_factor_test__user_centric_reading, rights_holders_and_publishers).
narrative_ontology:constraint_victim(fair_use_four_factor_test__user_centric_reading, individual_creators_and_authors).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(fair_use_four_factor_test__user_centric_reading, downstream_creators_and_critics).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hold exclusive rights in published works and license them - studios, labels, trade publishers, estates. Every fair use finding is a use they cannot license or control. They litigate to define the boundary, lobby for narrower exceptions, and argue that unpriced copying displaces derivative markets. They cannot opt out of the doctrine; their options are to sue, to price around it, or to absorb it.
narrative_ontology:constraint_stakeholder(fair_use_four_factor_test__user_centric_reading, rights_holders_and_publishers, payer,
    powerful, biographical, constrained, national).

% Make works whose value depends both on strong rights and on a commons of prior material. They lose licensing income to uncompensated use and depend on fair use themselves when they quote, sample, parody, or teach. Few can afford to litigate on either side, so their interests are represented by guilds, collecting societies, or the publishers they contract with. The boundary is set by cases they are rarely party to.
narrative_ontology:constraint_stakeholder(fair_use_four_factor_test__user_centric_reading, individual_creators_and_authors, payer,
    moderate, biographical, constrained, national).

% Teachers, librarians, archivists, and students who copy for courses, reserves, preservation, digitization, and research. Fair use is the legal basis for much of what they do without paying, but they are risk-averse institutions that often choose a license or abstain rather than test the doctrine. Budgets bound their choices, and the works they need are rarely substitutable.
narrative_ontology:constraint_stakeholder(fair_use_four_factor_test__user_centric_reading, educational_and_library_users, beneficiary,
    moderate, biographical, constrained, national).

% Parodists, documentarians, scholars, remix artists, and journalists who build new work out of existing expression. They are the doctrine's intended beneficiaries and they carry its risk: clearance culture, insurer demands, and platform takedowns mean fair use is something they must be prepared to defend. Their work depends on the source material, so exit means abandoning the project.
narrative_ontology:constraint_stakeholder(fair_use_four_factor_test__user_centric_reading, downstream_creators_and_critics, beneficiary,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(fair_use_four_factor_test__user_centric_reading, downstream_creators_and_critics, payer).

% Search engines, video platforms, software and AI developers, who process or generate at a scale no individual could. They rely on fair use for indexing, hosting, and training, and they have the counsel and capital to litigate it to the Supreme Court. They convert the latitude into revenue directly, and they can relocate operations, license where necessary, or settle.
narrative_ontology:constraint_stakeholder(fair_use_four_factor_test__user_centric_reading, commercial_intermediaries, beneficiary,
    powerful, generational, mobile, global).

% District judges, circuits, and the Supreme Court weigh the four factors case by case under Section 107. They set the doctrine's operative content, decide which factor dominates, and allocate burdens between the parties. They see the structure only through the cases the parties bring, and those cases are shaped by who can afford to bring them.
narrative_ontology:constraint_stakeholder(fair_use_four_factor_test__user_centric_reading, federal_courts, agenda_setter,
    institutional, generational, analytical, national).

% Congress wrote Section 107 in 1976 and has not rewritten it since; the Copyright Office registers claims, issues guidance, and administers the statutory scheme. They set the framework courts interpret, hear lobbying from both sides, and would have to act for burden allocation or statutory damages to change. They are not subject to the doctrine they administer.
narrative_ontology:constraint_stakeholder(fair_use_four_factor_test__user_centric_reading, congress_and_copyright_office, agenda_setter,
    institutional, generational, analytical, national).

% People who will make and consume culture under whatever boundary is set now. They are named in the doctrine's stated purpose but have no standing, no counsel, and no vote in the cases or the lobbying that determine it. They inherit the arrangement without having chosen it.
narrative_ontology:constraint_stakeholder(fair_use_four_factor_test__user_centric_reading, future_creators_and_audiences, excluded,
    powerless, generational, trapped, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(fair_use_four_factor_test__user_centric_reading, commercial_intermediaries).
narrative_ontology:fixing_cost_class(fair_use_four_factor_test__user_centric_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Solves the transaction-cost and hold-up problem of productive reuse: criticism, parody, teaching, preservation, search, and scholarship all require reproducing prior expression, and per-use licensing for each would be prohibitive and would let rights holders veto the uses that advance knowledge. Fair use sets a default permission with ex post adjudication instead of ex ante bargaining for every use.
% TRANSFER_FUNCTION: Moves the use-value of expressive works - and the licensing revenue those uses would otherwise generate - from rights holders to users, educators, downstream creators, and the intermediaries who operate at scale; and moves litigation risk and clearance cost onto whoever invokes the permission.
% ABSENT_VOICES: Future creators and audiences, who have no standing and no counsel in the cases that set the boundary; individual creators who cannot afford to litigate and are heard only through guilds or publishers; and users outside the United States, who live under the global reach of US distribution platforms without a seat in US litigation. The public interest enters the courtroom only through party briefing, and the parties are the ones with the resources to be there.
% DISAPPEARANCE_RATIONALE: Remove fair use and every quotation, parody, course reserve, search index, preservation copy, and training corpus would need a license or would stop. Licensing markets, education, platform operations, and scholarship would reorganize around clearance, and the price of cultural production would rise sharply. The doctrine is load-bearing for a large set of arrangements even where its boundary is contested.
% FOUNDING_PROBLEM: Courts needed a principled way to permit productive reuse of copyrighted expression - criticism, scholarship, parody, teaching, news reporting - without requiring permission for every quotation, while still protecting authors from wholesale substitution of their markets.
% FOUNDING_PROBLEM_CORROBORATION: Rights holders, the cost-bearing set, attest that the founding problem has narrowed: they argue licensing markets now exist for most of the uses fair use once enabled by necessity, so the doctrine should shrink. Educators, librarians, and downstream creators attest it remains live. Legal historians and the courts' own opinions attest the doctrine's equitable origin in Folsom v. Marsh and its codification in 1976. No party outside the benefiting set attests that the doctrine currently solves that problem at acceptable cost to authors.
narrative_ontology:disappearance_verdict(fair_use_four_factor_test__user_centric_reading, world_rearranges).
narrative_ontology:founding_problem_status(fair_use_four_factor_test__user_centric_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(fair_use_four_factor_test__user_centric_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(fair_use_four_factor_test__user_centric_reading, 'none', 1).
narrative_ontology:epsilon_provenance(fair_use_four_factor_test__user_centric_reading, 0.45, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(fair_use_four_factor_test__user_centric_reading_tests).
:- end_tests(fair_use_four_factor_test__user_centric_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate (0.45): the permission covers a bounded share of uses - most reuse of expressive works still requires a license - while litigation risk is a real cost to users and lost licensing is a real cost to rights holders, so the scalar balances even though the seats do not. Suppression is higher (0.60) because the surrounding enforcement machinery - statutory damages, injunctions, automated takedown, and the burden of mounting a defense - makes unauthorized use risky faster than fair use makes it safe; the suppression series rises across the interval as that machinery matured. Theater is substantial (0.50) and rising: the four factors are non-exclusive and case-by-case, and opinions routinely recite all four after the outcome has been fixed by transformativeness and market harm. Accessibility collapse (0.55) reflects that once a user understands the doctrine the safe alternatives are to license or to abstain. Resistance (0.60) is high from both directions - rights holders resist expansion, users and educators resist contraction - which is what a live boundary dispute looks like. The measurement series share one time grid (0, 10, 20, 30, 40, 46 across the interval 0-46, standing for the years from the 1976 Act's effective date to the post-Warhol era) so every metric is authored at every examined point.
 *
 * PERSPECTIVAL GAP:
 *   From the rights-holder seat the doctrine is a taking: a compulsory license with no market-set rate and no compensation, administered through litigation they must fund. From the user seat the same doctrine is a right that arrives pre-burdened - to use it you must be willing to be sued, and most users rationally decline. From the intermediary seat it is a risk-allocation mechanism with counsel attached. From the court seat it is an equitable judgment that the parties' resources have already shaped before it reaches the bench. The engine computes these divergences from the structural data; the reading's claim that fair use is a user right does not by itself change the extraction any seat experiences.
 *
 * DIRECTIONALITY LOGIC:
 *   The beneficiary seats get damped or negative effective extraction: educational and library users, downstream creators, and intermediaries use works under the permission without paying. Exit modulates it - intermediaries are mobile and sit nearest the full-beneficiary end, while educators are budget-constrained and sit closer to symmetric. The victim seats get amplified extraction: rights holders and individual creators bear uncompensated use and must fund litigation to stop it. Rights holders are powerful but cannot exit the doctrine, so their directionality is high; individual creators bear the same cost with fewer means and also benefit as users, which pulls them toward the middle. Courts and Congress sit at the analytical end, neither collecting nor paying but setting the boundary. Receipt of the gains is not diffuse: the seat that converts the permission into money at scale is the intermediary set, which is why gain_flow names commercial_intermediaries even though the right is nominally the public's.
 *
 * MANDATROPHY ANALYSIS:
 *   The question is whether the four-factor test's mandate has outlived its function. The factors date to 1841 and were codified in 1976 without change, while the technological base has been replaced entirely: reproduction is free, distribution is instant, and the largest users are platforms. The doctrine still does real work in preservation, indexing, and parody, so its function has not atrophied - but a rising share of its activity is the recitation of factors after the outcome is decided by transformativeness and market harm. This story does not resolve mandatrophy: whether the doctrine is a working allocation mechanism or a ritual legitimizing an increasingly narrow permission is exactly what the omegas and the contested founding-problem status leave open. Fixing cost is prohibitive: statutory reform requires congressional action against two well-funded lobbies, and any narrower fix would be re-litigated through the same four factors.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement among the user-centric, creator-centric, and transformative-use readings of the four-factor kernel located?',
    'Compare the readings'' axiom sets and beneficiary declarations: if they differ only in the normative weight given to factor four, they are preference variants over one structure; if they differ in the beneficiary set (users versus rights holders), they are structurally distinct constraints with different extractiveness.',
    'If preference variants, the kernel is one constraint with an observer axis; if structurally distinct, they are separate stories linked by network.affects_constraints. This story asserts the latter.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Location of the disagreement among readings of the fair use kernel.').

omega_variable(
    affirmative_defense_versus_affirmative_right,
    'Is fair use actually an affirmative user right, or a defense the user must plead and prove?',
    'Doctrinal audit of burden allocation across circuits after Warhol (2023): count how often courts place the burden of proving fairness on the user versus the rights holder, especially on factor four.',
    'If the burden remains on users, the user-centric reading is aspirational rather than descriptive, and the effective extraction experienced by users is higher than the doctrine''s text suggests.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(affirmative_defense_versus_affirmative_right, empirical, 'Whether fair use operates as a right or as a burdened defense.').

omega_variable(
    net_effect_on_cultural_production,
    'Does wider fair use increase net cultural production, or does reduced compensation shrink it?',
    'Comparative study of follow-on work output and licensing revenue across jurisdictions with narrower and broader exceptions, and across the doctrine''s own historical scope changes.',
    'If net production rises with broader fair use, the doctrine is coordination-dominant; if it falls, extraction from creators dominates and the beneficiary declaration is overstated.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(net_effect_on_cultural_production, empirical, 'Net effect of fair use scope on cultural production.').

omega_variable(
    intermediary_capture_of_public_right,
    'Does the value of fair use accrue to the public it is meant to benefit, or is it captured by commercial intermediaries?',
    'Measure the economic value of fair-use-dependent activity by seat: educational and noncommercial use versus platform, search, and AI training use.',
    'If captured, gain_flow is concentrated and the user-centric reading''s beneficiary claim is partly decorative; if diffuse, the permission is genuinely non-excludable. This story authors concentrated receipt.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(intermediary_capture_of_public_right, preference, 'Whether the user right''s value is captured by commercial intermediaries.').

omega_variable(
    four_factor_theater,
    'Are the four factors independently operative, or a rhetorical frame around an intuition about transformativeness and market harm?',
    'Coding study of judicial opinions: measure how often each factor changes the outcome once the others are fixed.',
    'If largely performative, theater_ratio should be read higher and the doctrine''s determinacy lower, which changes whether it functions as coordination or as litigation extraction.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(four_factor_theater, empirical, 'Whether the four factors do independent work.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(fair_use_four_factor_test__user_centric_reading, 0, 46).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(fair_tr_t0, fair_use_four_factor_test__user_centric_reading, theater_ratio, 0, 0.35).
narrative_ontology:measurement(fair_tr_t10, fair_use_four_factor_test__user_centric_reading, theater_ratio, 10, 0.38).
narrative_ontology:measurement(fair_tr_t20, fair_use_four_factor_test__user_centric_reading, theater_ratio, 20, 0.42).
narrative_ontology:measurement(fair_tr_t30, fair_use_four_factor_test__user_centric_reading, theater_ratio, 30, 0.45).
narrative_ontology:measurement(fair_tr_t40, fair_use_four_factor_test__user_centric_reading, theater_ratio, 40, 0.48).
narrative_ontology:measurement(fair_tr_t46, fair_use_four_factor_test__user_centric_reading, theater_ratio, 46, 0.5).

% Extraction over time
narrative_ontology:measurement(fair_be_t0, fair_use_four_factor_test__user_centric_reading, base_extractiveness, 0, 0.38).
narrative_ontology:measurement(fair_be_t10, fair_use_four_factor_test__user_centric_reading, base_extractiveness, 10, 0.4).
narrative_ontology:measurement(fair_be_t20, fair_use_four_factor_test__user_centric_reading, base_extractiveness, 20, 0.42).
narrative_ontology:measurement(fair_be_t30, fair_use_four_factor_test__user_centric_reading, base_extractiveness, 30, 0.44).
narrative_ontology:measurement(fair_be_t40, fair_use_four_factor_test__user_centric_reading, base_extractiveness, 40, 0.45).
narrative_ontology:measurement(fair_be_t46, fair_use_four_factor_test__user_centric_reading, base_extractiveness, 46, 0.45).

% Suppression requirement over time
narrative_ontology:measurement(fair_su_t0, fair_use_four_factor_test__user_centric_reading, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(fair_su_t10, fair_use_four_factor_test__user_centric_reading, suppression_requirement, 10, 0.38).
narrative_ontology:measurement(fair_su_t20, fair_use_four_factor_test__user_centric_reading, suppression_requirement, 20, 0.45).
narrative_ontology:measurement(fair_su_t30, fair_use_four_factor_test__user_centric_reading, suppression_requirement, 30, 0.52).
narrative_ontology:measurement(fair_su_t40, fair_use_four_factor_test__user_centric_reading, suppression_requirement, 40, 0.57).
narrative_ontology:measurement(fair_su_t46, fair_use_four_factor_test__user_centric_reading, suppression_requirement, 46, 0.6).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(fair_use_four_factor_test__user_centric_reading, resource_allocation).
narrative_ontology:affects_constraint(fair_use_four_factor_test__user_centric_reading, fair_use_four_factor_test__creator_centric_reading).
narrative_ontology:affects_constraint(fair_use_four_factor_test__user_centric_reading, fair_use_four_factor_test__transformative_use_reading).

% DUAL FORMULATION NOTE:
% The fair use kernel decomposes into three readings sharing one statutory text but differing in beneficiary structure and extractiveness. The creator-centric reading assigns the primary beneficiary seat to rights holders and reads the factors as a narrow exception; the transformative-use reading makes factor one dominant and subordinates market harm; this user-centric reading treats the permission as a right held by users and weighs the factors for public access. Because the beneficiary sets differ, the readings are separate constraints rather than one constraint with an observer parameter, and each is linked here so contamination and family analysis can propagate between them.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
