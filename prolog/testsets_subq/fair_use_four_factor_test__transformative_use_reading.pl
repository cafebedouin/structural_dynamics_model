% ============================================================================
% CONSTRAINT STORY: fair_use_four_factor_test__transformative_use_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-01
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_fair_use_four_factor_test__transformative_use_reading, []).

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
    narrative_ontology:cs_created_at/2,
    narrative_ontology:epsilon_provenance/5,
    narrative_ontology:human_readable/2,
    narrative_ontology:topic_domain/2.

/* ==========================================================================
   1. NARRATIVE CONTEXT
   ========================================================================== */

/**
 * CONSTRAINT IDENTIFICATION
 *   constraint_id: fair_use_four_factor_test__transformative_use_reading
 *   human_readable: Transformative-Use Reading of the Four-Factor Fair Use Test
 *   domain: legal/intellectual property/cultural production
 *
 * SUMMARY:
 *   The transformative-use reading of the four-factor fair use test makes the
 *   purpose and character of the use the organizing inquiry: a use that adds
 *   new meaning or message is treated as productive rather than superseding,
 *   and the market-harm factor is assessed against that characterization
 *   instead of operating as an independent veto. Under this reading a license
 *   market for the very use at issue cannot by itself establish the harm that
 *   defeats fair use, and the remaining factors refine the transformation
 *   question rather than outweighing it. Courts applying section 107 case by
 *   case administer the reading; distribution platforms, remix creators, and
 *   audiences rely on it; catalog holders and individual creators bear the
 *   licensing revenue it displaces. Across the interval the reading runs from
 *   its introduction in the parody case law of the mid-1990s, through the
 *   broad expansion of the 2010s, to its narrowing in 2023. The authored type
 *   and the authored metrics are stated independently: the claim is that the
 *   arrangement coordinates follow-on creation while transferring value
 *   asymmetrically, and the metrics describe how much.
 *
 * KEY AGENTS:
 *   - federal_courts: agenda setter (institutional/analytical) - set the transformation threshold
 *   - user_generated_content_platforms: primary beneficiary (institutional/constrained) - capture engagement value from permissible reuse
 *   - remix_creators: beneficiary (moderate/constrained) - the legal possibility of their work depends on the reading
 *   - cultural_audiences: beneficiary (moderate/mobile) - broader access at lower cost
 *   - copyright_catalog_holders: payer (organized/constrained) - licensing markets compressed
 *   - freelance_creators: payer (powerless/trapped) - market harm without litigation capacity
 *   - copyright_office: analytical observer (institutional/analytical)
 *   - foreign_rights_holders: excluded (organized/constrained) - bound by international rules but absent from domestic balancing
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(fair_use_four_factor_test__transformative_use_reading, 0.48).
domain_priors:suppression_score(fair_use_four_factor_test__transformative_use_reading, 0.45).
domain_priors:theater_ratio(fair_use_four_factor_test__transformative_use_reading, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(fair_use_four_factor_test__transformative_use_reading, extractiveness, 0.48).
narrative_ontology:constraint_metric(fair_use_four_factor_test__transformative_use_reading, suppression_requirement, 0.45).
narrative_ontology:constraint_metric(fair_use_four_factor_test__transformative_use_reading, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(fair_use_four_factor_test__transformative_use_reading, accessibility_collapse, 0.4).
narrative_ontology:constraint_metric(fair_use_four_factor_test__transformative_use_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(fair_use_four_factor_test__transformative_use_reading, tangled_rope).
narrative_ontology:human_readable(fair_use_four_factor_test__transformative_use_reading, "Transformative-Use Reading of the Four-Factor Fair Use Test").
narrative_ontology:topic_domain(fair_use_four_factor_test__transformative_use_reading, "legal/intellectual property/cultural production").

domain_priors:requires_active_enforcement(fair_use_four_factor_test__transformative_use_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(fair_use_four_factor_test__transformative_use_reading, '8e23c2fc-e633-46cc-ba15-069ad2868e82').
narrative_ontology:cs_kernel_codification('8e23c2fc-e633-46cc-ba15-069ad2868e82', fixed_text).
narrative_ontology:cs_authority_grounding('8e23c2fc-e633-46cc-ba15-069ad2868e82', lineage).
narrative_ontology:cs_interpretation_layer_present('8e23c2fc-e633-46cc-ba15-069ad2868e82').
narrative_ontology:cs_reading_relation('8e23c2fc-e633-46cc-ba15-069ad2868e82', fair_use_four_factor_test__creator_centric_reading, coexists_with).
narrative_ontology:cs_reading_relation('8e23c2fc-e633-46cc-ba15-069ad2868e82', fair_use_four_factor_test__user_centric_reading, influences).
narrative_ontology:cs_axiom('8e23c2fc-e633-46cc-ba15-069ad2868e82', foundational, transformation_is_the_heart_of_the_matter).
narrative_ontology:cs_axiom_status(transformation_is_the_heart_of_the_matter, holdable).
narrative_ontology:cs_axiom_grounding('8e23c2fc-e633-46cc-ba15-069ad2868e82', transformation_is_the_heart_of_the_matter, instrumental).
narrative_ontology:cs_axiom('8e23c2fc-e633-46cc-ba15-069ad2868e82', foundational, market_harm_yields_when_use_adds_new_meaning).
narrative_ontology:cs_axiom_status(market_harm_yields_when_use_adds_new_meaning, overridden).
narrative_ontology:cs_axiom_grounding('8e23c2fc-e633-46cc-ba15-069ad2868e82', market_harm_yields_when_use_adds_new_meaning, empirically_contingent).
narrative_ontology:cs_created_at('8e23c2fc-e633-46cc-ba15-069ad2868e82', '').
narrative_ontology:cs_kernel_id(fair_use_four_factor_test__transformative_use_reading, fair_use_four_factor_test).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(fair_use_four_factor_test__transformative_use_reading, user_generated_content_platforms).
narrative_ontology:constraint_beneficiary(fair_use_four_factor_test__transformative_use_reading, remix_creators).
narrative_ontology:constraint_beneficiary(fair_use_four_factor_test__transformative_use_reading, cultural_audiences).
narrative_ontology:constraint_victim(fair_use_four_factor_test__transformative_use_reading, copyright_catalog_holders).
narrative_ontology:constraint_victim(fair_use_four_factor_test__transformative_use_reading, freelance_creators).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Apply the four factors case by case and set the transformation threshold that decides which reuse needs a license. Their authority is statutory and traditional, their decisions allocate licensing revenue across whole industries, and they absorb doctrinal drift through balancing rather than through formal revision of the statute.
narrative_ontology:constraint_stakeholder(fair_use_four_factor_test__transformative_use_reading, federal_courts, agenda_setter,
    institutional, generational, analytical, national).

% Operate the distribution and monetization surfaces where most transformative reuse circulates. Fair use is their backstop when users upload commentary, parody, remixes, and reaction content without clearance; they negotiate blanket licenses with catalog holders and run notice-and-takedown systems alongside. Engagement revenue rises with the breadth of permissible reuse, and they can fund the litigation that defines its boundaries.
narrative_ontology:constraint_stakeholder(fair_use_four_factor_test__transformative_use_reading, user_generated_content_platforms, beneficiary,
    institutional, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(fair_use_four_factor_test__transformative_use_reading, user_generated_content_platforms, agenda_setter).

% Produce mashups, fan works, video essays, and parody that add new meaning to existing material. Clearance costs would exceed their revenue, so the doctrine is what makes their work legally possible. They circulate on platforms that capture most of the monetization, and they receive takedown notices even for uses that would probably be found permissible.
narrative_ontology:constraint_stakeholder(fair_use_four_factor_test__transformative_use_reading, remix_creators, beneficiary,
    moderate, biographical, constrained, global).

% Consume and share transformative works, gaining broader and cheaper access to commentary, critique, and derivative culture. They bear little direct cost, though platform licensing costs are partly passed through in subscription prices. They can move between services, but how much transformative material is available to them depends on the threshold courts set.
narrative_ontology:constraint_stakeholder(fair_use_four_factor_test__transformative_use_reading, cultural_audiences, beneficiary,
    moderate, biographical, mobile, global).

% Hold large portfolios of music, film, imagery, and text and earn from derivative licensing. Each expansion of the transformative reading compresses a market they license. They litigate, lobby, and negotiate platform licenses that offset part of what the doctrine gives away; they cannot opt out of the fair use defense, only argue within it.
narrative_ontology:constraint_stakeholder(fair_use_four_factor_test__transformative_use_reading, copyright_catalog_holders, payer,
    organized, generational, constrained, national).

% Individual photographers, illustrators, and composers whose works are reused by better-resourced parties. A single lawsuit costs more than their annual income, so their market harm is argued by proxy by industry groups, if at all. Their livelihood depends on the licensing market whose size the threshold determines, and they have no seat at the table where platform licenses are set.
narrative_ontology:constraint_stakeholder(fair_use_four_factor_test__transformative_use_reading, freelance_creators, payer,
    powerless, biographical, trapped, national).

% Advises Congress, files amicus briefs, and keeps the registration record. It takes positions on where the threshold should sit and documents the market effects that courts weigh, without adjudicating individual cases.
narrative_ontology:constraint_stakeholder(fair_use_four_factor_test__transformative_use_reading, copyright_office, observer,
    institutional, generational, analytical, national).

% Hold rights under national laws shaped by Berne and the three-step test, with moral rights traditions that treat transformative reuse differently. US-hosted uses of their works circulate globally, but they have no standing in the domestic balancing that sets the threshold. They would argue that the reading's breadth exceeds what international copyright allows.
narrative_ontology:constraint_stakeholder(fair_use_four_factor_test__transformative_use_reading, foreign_rights_holders, excluded,
    organized, generational, constrained, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(fair_use_four_factor_test__transformative_use_reading, user_generated_content_platforms).
narrative_ontology:fixing_cost_class(fair_use_four_factor_test__transformative_use_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Supplies a default rule for reuse that would otherwise stall in bilateral bargaining: when a use adds new meaning and does not substitute for the original, it proceeds without clearance, avoiding hold-up by holders of derivative rights over commentary, parody, archiving, search, and remix.
% TRANSFER_FUNCTION: Moves the value of derivative and licensing markets from catalog holders to follow-on creators, distribution platforms, and audiences, and moves the burden of proof so that holders must show substitution rather than showing that a license market exists.
% ABSENT_VOICES: Individual rightsholders who cannot afford litigation, foreign rightsholders subject to different copyright traditions, and future creators whose works will be reused. They would object that the threshold is set in cases litigated by industry coalitions rather than by the people most affected.
% DISAPPEARANCE_RATIONALE: Without the doctrine, clearance would be required for commentary, parody, archiving, and search. Licensing markets would expand, platform moderation would become takedown-first, and many works would not be made; courts, platforms, and creators would all have to reorganize around permission.
% FOUNDING_PROBLEM: Copyright's exclusive derivative right lets rightsholders block criticism, parody, education, and archiving where bargaining would fail or the asking price would be strategic. Fair use was meant to relieve that choke point while preserving incentives to create.
% FOUNDING_PROBLEM_CORROBORATION: Legal scholars and the Copyright Office attest that market failure persists for critical and archival uses; catalog holders attest that licensing markets now solve the problem and that the doctrine has become a subsidy to platforms. No seat in the record speaks for the powerless individual creators whose harm is at issue, which is itself part of the genealogy.
narrative_ontology:disappearance_verdict(fair_use_four_factor_test__transformative_use_reading, world_rearranges).
narrative_ontology:founding_problem_status(fair_use_four_factor_test__transformative_use_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(fair_use_four_factor_test__transformative_use_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(fair_use_four_factor_test__transformative_use_reading, 'none', 1).
narrative_ontology:epsilon_provenance(fair_use_four_factor_test__transformative_use_reading, 0.48, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(fair_use_four_factor_test__transformative_use_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(fair_use_four_factor_test__transformative_use_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(fair_use_four_factor_test__transformative_use_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate (0.48 at the end of the interval, peaking at 0.55): the reading genuinely solves a bargaining failure, but it also redirects real licensing revenue, so neither a pure-coordination nor a pure-transfer value is honest. Suppression (0.45) is moderate because the doctrine rarely coerces directly, yet statutory damages and litigation cost coerce anyone who guesses the threshold wrong, and licensed substitutes remain available. Accessibility collapse (0.40) is moderate-low: clearance markets, public-domain material, and opt-outs persist, so alternatives do not disappear once the rule is understood. Resistance (0.55) reflects active litigation and lobbying by catalog holders. Theater (0.40) reflects that the four-factor recital is partly ritual when one factor dominates, though the factors still decide close cases. The temporal series uses one shared grid of seven points (roughly one unit per year from 1994 to 2024) so every metric is authored at every point: extractiveness rises as the reading expands, peaks around the mid-2010s, and falls after 2023; theater peaks slightly later; the suppression series is tracked because the interval's story is precisely the waxing and waning of the reading's force against market-harm claims, not a static enforcement picture. gain_flow names the platform seat because monetization of permissible reuse demonstrably accrues there; fixing_cost is prohibitive because statutory amendment has been attempted for decades, judicial movement requires certiorari, and the beneficiaries mobilize against change.
 *
 * PERSPECTIVAL GAP:
 *   Seats diverge structurally. A court sees a balancing standard it applies neutrally. A platform sees a liability shield whose value is measured in user-generated content. A remix creator sees permission to make work that could not otherwise exist. A catalog holder sees expropriation of a licensed market. A freelance creator sees the same market disappearing without ever being asked. A foreign holder sees a parochial exception applied to works that circulate everywhere. Same nominal legal order, different costs and benefits, different exit options: the platform can litigate and license, the catalog holder can lobby, the freelance creator cannot afford one case, the audience can simply move.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries sit near the low end: platforms collect the engagement value and can negotiate licenses (constrained but resource-rich); remix creators collect the legal possibility of their work but are constrained by platform dependence; audiences collect access and can move between services. Victims sit near the high end: catalog holders face real market loss but retain litigation and lobbying capacity, which pulls them away from the full-target end; freelance creators are trapped in the market the threshold sets and cannot litigate, so they sit nearest the full-target end. Courts neither collect nor pay; their relation is analytical. Foreign holders are excluded rather than targeted: the balancing does not reach them.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem is contested, which is the honest state of the record. If licensing markets now clear the uses fair use was meant to shelter, the reading's breadth outlives its function; if hold-up persists for criticism, archiving, and search, it does not. What can be said is that the constraint is not a vestige: platforms actively maintain it and catalog holders actively contest it, so persistence is not mere inertia. The genealogical flag that matters is the mismatch between a dead founding problem and a world that would rearrange if the constraint vanished; here the problem is contested rather than dead, so the flag does not fire. The asymmetry is in who can act: courts could change the standard at low cost to themselves, catalog holders can fund a challenge, but the individual creators who bear the largest share of the loss cannot act at all, and the platforms that gain most have the strongest incentive to keep the cost of change prohibitive.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_commitment,
    'This constraint is one reading (transformative_use_reading) of the fair_use_four_factor_test kernel. How much of the measured extractiveness belongs to the kernel rather than to this reading of it?',
    'Compare epsilon across the sibling readings creator_centric_reading and user_centric_reading on the same referent: the standing fair use arrangement as each reading assesses it. If epsilon moves materially between readings the extraction is reading-specific; if it is stable it is a property of the kernel.',
    'If the creator-centric sibling yields materially lower epsilon, this reading''s breadth is the source of the transfer to platforms and remixers rather than the doctrine as such.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_commitment, conceptual, 'Attribution of measured extraction between kernel and reading.').

omega_variable(
    fourth_factor_weighting_locus,
    'Where is the disagreement among readings of this kernel located: in the weight of the fourth factor, in the scope of the first, or in the burden of proof?',
    'Compare how each reading would treat a use that is transformative but commercial: whether a market-harm showing defeats fair use, and who must produce it.',
    'If the disagreement is in the fourth factor''s weight, the readings share a purpose inquiry and differ only on balancing; if it is in the first factor''s scope, they differ on what counts as transformation before balancing begins.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(fourth_factor_weighting_locus, conceptual, 'Locus of the disagreement among readings of the fair use kernel.').

omega_variable(
    transformation_threshold_location,
    'Where does the transformation threshold sit, and what does moving it do to the beneficiary and victim sets?',
    'Code post-2023 district and circuit decisions by outcome and by the stated transformation standard; compare the fraction of uses held fair with the fraction where holders lost actual or asserted licensing markets.',
    'A lower threshold enlarges the beneficiary set (remix creators, platforms, audiences) and enlarges the victim set (catalog holders, freelance creators); a higher threshold reverses both. The authored epsilon is an average over a threshold that is not fixed.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(transformation_threshold_location, empirical, 'Threshold dependence of the beneficiary/victim split.').

omega_variable(
    market_harm_circularity,
    'Is the market harm subordinated by this reading substitution harm, or derivative-market harm that exists only because the use is first assumed to be unfair?',
    'Distinguish lost sales of the original from lost license fees for the very use at issue; test whether the licensing market would exist if the use were held fair.',
    'If the subordinated harm is circular, the reading''s epsilon should be lower; if real substitution losses occur, the reading transfers real value and epsilon should be higher.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(market_harm_circularity, conceptual, 'Whether subordinated market harm is substitution or circular licensing harm.').

omega_variable(
    platform_surplus_capture,
    'Do distribution platforms capture most of the surplus this reading creates, or is it diffuse among remix creators and audiences?',
    'Compare platform revenue attributable to transformative content with the revenue and expressive gain of the creators who make it; examine whether negotiated licenses with catalog holders are funded by that same content.',
    'If platforms capture the surplus, gain_flow belongs to them and the coordination function subsidizes a concentrated commercial layer; if diffuse, the reading is closer to public-good provision.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(platform_surplus_capture, empirical, 'Distribution of the surplus created by the transformative reading.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(fair_use_four_factor_test__transformative_use_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(fair_use_transformative_tr_t0, fair_use_four_factor_test__transformative_use_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement(fair_use_transformative_tr_t5, fair_use_four_factor_test__transformative_use_reading, theater_ratio, 5, 0.22).
narrative_ontology:measurement(fair_use_transformative_tr_t10, fair_use_four_factor_test__transformative_use_reading, theater_ratio, 10, 0.28).
narrative_ontology:measurement(fair_use_transformative_tr_t15, fair_use_four_factor_test__transformative_use_reading, theater_ratio, 15, 0.34).
narrative_ontology:measurement(fair_use_transformative_tr_t20, fair_use_four_factor_test__transformative_use_reading, theater_ratio, 20, 0.42).
narrative_ontology:measurement(fair_use_transformative_tr_t25, fair_use_four_factor_test__transformative_use_reading, theater_ratio, 25, 0.44).
narrative_ontology:measurement(fair_use_transformative_tr_t30, fair_use_four_factor_test__transformative_use_reading, theater_ratio, 30, 0.4).

% Extraction over time
narrative_ontology:measurement(fair_use_transformative_be_t0, fair_use_four_factor_test__transformative_use_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(fair_use_transformative_be_t5, fair_use_four_factor_test__transformative_use_reading, base_extractiveness, 5, 0.34).
narrative_ontology:measurement(fair_use_transformative_be_t10, fair_use_four_factor_test__transformative_use_reading, base_extractiveness, 10, 0.4).
narrative_ontology:measurement(fair_use_transformative_be_t15, fair_use_four_factor_test__transformative_use_reading, base_extractiveness, 15, 0.47).
narrative_ontology:measurement(fair_use_transformative_be_t20, fair_use_four_factor_test__transformative_use_reading, base_extractiveness, 20, 0.55).
narrative_ontology:measurement(fair_use_transformative_be_t25, fair_use_four_factor_test__transformative_use_reading, base_extractiveness, 25, 0.52).
narrative_ontology:measurement(fair_use_transformative_be_t30, fair_use_four_factor_test__transformative_use_reading, base_extractiveness, 30, 0.48).

% Suppression requirement over time
narrative_ontology:measurement(fair_use_transformative_su_t0, fair_use_four_factor_test__transformative_use_reading, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(fair_use_transformative_su_t5, fair_use_four_factor_test__transformative_use_reading, suppression_requirement, 5, 0.35).
narrative_ontology:measurement(fair_use_transformative_su_t10, fair_use_four_factor_test__transformative_use_reading, suppression_requirement, 10, 0.4).
narrative_ontology:measurement(fair_use_transformative_su_t15, fair_use_four_factor_test__transformative_use_reading, suppression_requirement, 15, 0.44).
narrative_ontology:measurement(fair_use_transformative_su_t20, fair_use_four_factor_test__transformative_use_reading, suppression_requirement, 20, 0.48).
narrative_ontology:measurement(fair_use_transformative_su_t25, fair_use_four_factor_test__transformative_use_reading, suppression_requirement, 25, 0.47).
narrative_ontology:measurement(fair_use_transformative_su_t30, fair_use_four_factor_test__transformative_use_reading, suppression_requirement, 30, 0.45).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(fair_use_four_factor_test__transformative_use_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(fair_use_four_factor_test__transformative_use_reading, creator_centric_reading).
narrative_ontology:affects_constraint(fair_use_four_factor_test__transformative_use_reading, user_centric_reading).

% DUAL FORMULATION NOTE:
% Kernel decomposition of the fair_use_four_factor_test: transformative_use_reading, creator_centric_reading, and user_centric_reading are three readings of one persisting commitment, each a separate constraint with its own epsilon. This reading links to its siblings because shifts in the transformation threshold change the operating environment each sibling argues within.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
