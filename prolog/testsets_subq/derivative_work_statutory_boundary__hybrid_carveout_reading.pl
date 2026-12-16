% ============================================================================
% CONSTRAINT STORY: derivative_work_statutory_boundary__hybrid_carveout_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-14
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_derivative_work_statutory_boundary__hybrid_carveout_reading, []).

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
 *   constraint_id: derivative_work_statutory_boundary__hybrid_carveout_reading
 *   human_readable: Derivative-Work Boundary with Commercial-Exploitation Carveout
 *   domain: legal/intellectual-property/information-economics
 *
 * SUMMARY:
 *   The derivative-work right gives a copyright owner control over
 *   adaptations, translations, sequels, and recastings, but that right has
 *   never been absolute: fair use weighs the purpose and character of a
 *   secondary use, naming commercial character among its factors, and the
 *   non-commercial educational exemptions, the NonCommercial license
 *   variants, and the classroom carve-outs all make commercial exploitation
 *   the operative line in practice. This story is ONE READING of the
 *   derivative_work_statutory_boundary kernel: the hybrid carveout reading,
 *   which holds that non-commercial transformative use is permitted while
 *   commercial use requires authorization. It is not the enclosure reading
 *   (any use of protected expression in a new work is a derivative) and not
 *   the coordination reading (only fixed recastings substantially
 *   incorporating original expression are derivative). The readings differ in
 *   where the boundary sits; this one locates it in the commercial character
 *   of the use, which produces the categorical beneficiary split that gives
 *   it its name: a free class and a paying class. Structurally this reading
 *   should author a moderate extractiveness between its siblings, since
 *   enclosure prices every downstream use and coordination prices only
 *   substantial recasting.
 *
 * KEY AGENTS:
 *   - rights_holder_licensors: primary beneficiary (institutional/arbitrage) â collects licensing revenue and drives enforcement
 *   - commercial_derivative_developers: primary target (powerful/constrained) â must clear rights to exploit
 *   - independent_commercial_creators: secondary target (moderate/constrained) â same rule, thinner resources, higher practical burden
 *   - noncommercial_transformative_users: categorical beneficiary (powerless/constrained) â exempt from payment, exposed to reclassification
 *   - platform_intermediaries: enforcement administrator (institutional/mobile) â operationalizes the line through matching and takedown
 *   - licensing_collectives_and_agents: administrative agenda setter (organized/mobile) â converts authorization into standard terms
 *   - digital_rights_and_open_knowledge_advocates: excluded (organized/mobile) â would argue for a transformativeness test, absent from negotiations
 *   - copyright_office_and_courts: analytical observer (institutional/analytical) â adjudicate where the boundary sits
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(derivative_work_statutory_boundary__hybrid_carveout_reading, 0.42).
domain_priors:suppression_score(derivative_work_statutory_boundary__hybrid_carveout_reading, 0.46).
domain_priors:theater_ratio(derivative_work_statutory_boundary__hybrid_carveout_reading, 0.35).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(derivative_work_statutory_boundary__hybrid_carveout_reading, extractiveness, 0.42).
narrative_ontology:constraint_metric(derivative_work_statutory_boundary__hybrid_carveout_reading, suppression_requirement, 0.46).
narrative_ontology:constraint_metric(derivative_work_statutory_boundary__hybrid_carveout_reading, theater_ratio, 0.35).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(derivative_work_statutory_boundary__hybrid_carveout_reading, accessibility_collapse, 0.48).
narrative_ontology:constraint_metric(derivative_work_statutory_boundary__hybrid_carveout_reading, resistance, 0.52).

% --- Constraint claim ---
narrative_ontology:constraint_claim(derivative_work_statutory_boundary__hybrid_carveout_reading, tangled_rope).
narrative_ontology:human_readable(derivative_work_statutory_boundary__hybrid_carveout_reading, "Derivative-Work Boundary with Commercial-Exploitation Carveout").
narrative_ontology:topic_domain(derivative_work_statutory_boundary__hybrid_carveout_reading, "legal/intellectual-property/information-economics").

domain_priors:requires_active_enforcement(derivative_work_statutory_boundary__hybrid_carveout_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(derivative_work_statutory_boundary__hybrid_carveout_reading, 'f2627b6c-6bd8-4c97-83b8-d2174763b3e1').
narrative_ontology:cs_kernel_codification('f2627b6c-6bd8-4c97-83b8-d2174763b3e1', fixed_text).
narrative_ontology:cs_authority_grounding('f2627b6c-6bd8-4c97-83b8-d2174763b3e1', lineage).
narrative_ontology:cs_interpretation_layer_present('f2627b6c-6bd8-4c97-83b8-d2174763b3e1').
narrative_ontology:cs_reading_relation('f2627b6c-6bd8-4c97-83b8-d2174763b3e1', derivative_work_statutory_boundary__enclosure_reading, influences).
narrative_ontology:cs_reading_relation('f2627b6c-6bd8-4c97-83b8-d2174763b3e1', derivative_work_statutory_boundary__coordination_reading, coexists_with).
narrative_ontology:cs_axiom('f2627b6c-6bd8-4c97-83b8-d2174763b3e1', foundational, commercial_exploitation_triggers_authorization).
narrative_ontology:cs_axiom_status(commercial_exploitation_triggers_authorization, holdable).
narrative_ontology:cs_axiom_grounding('f2627b6c-6bd8-4c97-83b8-d2174763b3e1', commercial_exploitation_triggers_authorization, instrumental).
narrative_ontology:cs_axiom('f2627b6c-6bd8-4c97-83b8-d2174763b3e1', foundational, noncommercial_transformation_presumptively_privileged).
narrative_ontology:cs_axiom_status(noncommercial_transformation_presumptively_privileged, holdable).
narrative_ontology:cs_axiom_grounding('f2627b6c-6bd8-4c97-83b8-d2174763b3e1', noncommercial_transformation_presumptively_privileged, deontological).
narrative_ontology:cs_axiom('f2627b6c-6bd8-4c97-83b8-d2174763b3e1', secondary, commercial_character_dispositive_of_fair_use).
narrative_ontology:cs_axiom_status(commercial_character_dispositive_of_fair_use, overridden).
narrative_ontology:cs_axiom_grounding('f2627b6c-6bd8-4c97-83b8-d2174763b3e1', commercial_character_dispositive_of_fair_use, conventional).
narrative_ontology:cs_reference_frame('f2627b6c-6bd8-4c97-83b8-d2174763b3e1', noncommercial_transformation_safe_harbor).
narrative_ontology:cs_drift_state('f2627b6c-6bd8-4c97-83b8-d2174763b3e1', generative_model_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('f2627b6c-6bd8-4c97-83b8-d2174763b3e1', '').
narrative_ontology:cs_kernel_id(derivative_work_statutory_boundary__hybrid_carveout_reading, derivative_work_statutory_boundary).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(derivative_work_statutory_boundary__hybrid_carveout_reading, rights_holder_licensors).
narrative_ontology:constraint_beneficiary(derivative_work_statutory_boundary__hybrid_carveout_reading, noncommercial_transformative_users).
narrative_ontology:constraint_victim(derivative_work_statutory_boundary__hybrid_carveout_reading, commercial_derivative_developers).
narrative_ontology:constraint_victim(derivative_work_statutory_boundary__hybrid_carveout_reading, independent_commercial_creators).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(derivative_work_statutory_boundary__hybrid_carveout_reading, noncommercial_transformative_users).
narrative_ontology:constraint_victim(derivative_work_statutory_boundary__hybrid_carveout_reading, platform_intermediaries).
narrative_ontology:constraint_vindicates(derivative_work_statutory_boundary__hybrid_carveout_reading, berne_three_step_test).
narrative_ontology:constraint_vindicates(derivative_work_statutory_boundary__hybrid_carveout_reading, purpose_and_character_factor).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hold the statutory right to authorize adaptations, translations, sequels, and recastings. They can license, refuse, or price differently across markets (film, print, merchandise, model training), and they decide which commercial uses to permit. Non-commercial uses proceed without their consent, which they argue is the intended public allowance. Enforcement is largely delegated to them: they send notices, negotiate settlements, and litigate, and their portfolio size lets them choose which disputes to press.
narrative_ontology:constraint_stakeholder(derivative_work_statutory_boundary__hybrid_carveout_reading, rights_holder_licensors, beneficiary,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(derivative_work_statutory_boundary__hybrid_carveout_reading, rights_holder_licensors, agenda_setter).

% Firms that build products out of existing expression: adaptation studios, software and model developers working with corpora, commercial remix platforms. They must clear rights or face injunction, statutory damages, and takedown. They can negotiate blanket licenses and can absorb the price, but they cannot opt out of the authorization requirement once a use is characterized as commercial. Their size buys leverage on price, not exemption from the rule.
narrative_ontology:constraint_stakeholder(derivative_work_statutory_boundary__hybrid_carveout_reading, commercial_derivative_developers, payer,
    powerful, biographical, constrained, global).

% Small studios, self-employed illustrators, working musicians doing commercial pastiche, independent game developers. They face the same authorization requirement with none of the bargaining power or legal reserves. For them the practical choice is not license-or-not but license-at-standard-terms-or-abandon-the-work, and many simply abandon the gray zone, which is the constraint's largest uncosted effect. A single dispute can end the enterprise.
narrative_ontology:constraint_stakeholder(derivative_work_statutory_boundary__hybrid_carveout_reading, independent_commercial_creators, payer,
    moderate, biographical, constrained, national).

% Scholars, teachers, fan creators, parodists, open-source researchers. The carveout lets them transform existing works without payment. But the exemption depends on a characterization they do not control: ad-supported hosting, a tip jar, or a platform's monetization default can make their use commercial after the fact, and takedown systems act before any adjudication. They receive the benefit conditionally and carry the risk of reclassification.
narrative_ontology:constraint_stakeholder(derivative_work_statutory_boundary__hybrid_carveout_reading, noncommercial_transformative_users, beneficiary,
    powerless, biographical, constrained, global).
narrative_ontology:stakeholder_secondary_role(derivative_work_statutory_boundary__hybrid_carveout_reading, noncommercial_transformative_users, payer).

% Operate the notice-and-takedown and content-identification systems that make the boundary operational at scale. They hold safe harbor only while enforcing, so they both administer the line and absorb its cost. Their matching systems decide in practice which assertions are honored, and their own license deals with rights holders shape what survives the filter.
narrative_ontology:constraint_stakeholder(derivative_work_statutory_boundary__hybrid_carveout_reading, platform_intermediaries, agenda_setter,
    institutional, generational, mobile, global).
narrative_ontology:stakeholder_secondary_role(derivative_work_statutory_boundary__hybrid_carveout_reading, platform_intermediaries, payer).

% Publishers' agents, collecting societies, and rights-clearance services set standard terms and administer blanket licenses. They turn a statutory authorization requirement into a price list and a set of forms. They are not the rights holders, but they determine what the paperwork costs and who can afford to complete it.
narrative_ontology:constraint_stakeholder(derivative_work_statutory_boundary__hybrid_carveout_reading, licensing_collectives_and_agents, agenda_setter,
    organized, generational, mobile, national).

% Librarians, open-access scholars, remix advocates, and user-rights groups. They argue the line should track transformativeness rather than commercial character, and that a commercial gate penalizes exactly the users least able to negotiate. They appear in rulemaking comments, amicus briefs, and standards bodies, but they are not a party to licensing negotiations, which is where the boundary is actually priced.
narrative_ontology:constraint_stakeholder(derivative_work_statutory_boundary__hybrid_carveout_reading, digital_rights_and_open_knowledge_advocates, excluded,
    organized, generational, mobile, global).

% Adjudicate where the boundary sits: the Copyright Office issues registrations and guidance, and courts apply the statutory factors case by case. They neither collect license fees nor pay them, but their characterizations decide which of the other seats' positions hold. Their decisions are slow, expensive to reach, and mostly retrospective.
narrative_ontology:constraint_stakeholder(derivative_work_statutory_boundary__hybrid_carveout_reading, copyright_office_and_courts, observer,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(derivative_work_statutory_boundary__hybrid_carveout_reading, rights_holder_licensors).
narrative_ontology:fixing_cost_class(derivative_work_statutory_boundary__hybrid_carveout_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides one administrable line separating uses an author must be paid for from uses the public may make freely, so adaptation markets can be transacted with clear title and blanket licenses while commentary, scholarship, and fan transformation do not require case-by-case negotiation with every rightsholder.
% TRANSFER_FUNCTION: Moves money and control over the commercialization of expression: license fees, advances, royalties, and veto rights, from commercial derivative developers and independent creators to rights holders and the collecting agents that administer them. Non-commercial users transfer nothing and receive the use; what they give is attribution, and the market growth a rightsholder may later exploit.
% ABSENT_VOICES: Downstream authors who are simultaneously payers and future rights holders, whose second role mutes the first; users in jurisdictions with no fair-use tradition, who have no non-commercial carveout to invoke; contributors to training corpora whose expression builds commercially licensed products but who hold no seat at any licensing table; and the future public domain, which no negotiating party represents.
% DISAPPEARANCE_RATIONALE: If the commercial/non-commercial line vanished overnight, three things would rearrange at once: the licensing market for adaptations and training data, which would either extend to all uses or collapse into open use; the platform enforcement apparatus, whose matching and takedown systems are calibrated to the line; and the economics of non-commercial creation, which would lose both its exemption and its reclassification risk. The coordination problem would not vanish, it would be re-solved by a different line, most likely a pure transformativeness test or a pure licensing market.
% FOUNDING_PROBLEM: The derivative right was built when adaptation markets (translations, dramatizations, film, sequels) became economically significant, and the statutory question became how to let authors profit from those markets without handing them a veto over all downstream creativity. The non-commercial allowance descends from the older tradition of free use for criticism, scholarship, and parody. The hybrid reading is the compromise position: pay where you exploit, free where you do not.
% FOUNDING_PROBLEM_CORROBORATION: Rights holders attest the founding problem is live, citing unlicensed commercial exploitation that substitutes for licensed markets. Copyright scholars, librarians, and user-rights groups attest it is dead in its original form: the derivative right now reaches uses with no market substitute (fan works, training corpora, remix), and the commercial/non-commercial line no longer tracks market harm. Courts have split, and the independent empirical literature on incentive effects is genuinely mixed. No party outside the benefiting set claims the current boundary is calibrated; the strongest outside testimony is that it is administrable, not that it is correct.
narrative_ontology:disappearance_verdict(derivative_work_statutory_boundary__hybrid_carveout_reading, world_rearranges).
narrative_ontology:founding_problem_status(derivative_work_statutory_boundary__hybrid_carveout_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(derivative_work_statutory_boundary__hybrid_carveout_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(derivative_work_statutory_boundary__hybrid_carveout_reading, 'none', 1).
narrative_ontology:epsilon_provenance(derivative_work_statutory_boundary__hybrid_carveout_reading, 0.42, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(derivative_work_statutory_boundary__hybrid_carveout_reading_tests).
:- end_tests(derivative_work_statutory_boundary__hybrid_carveout_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.42 (moderate): the authorization requirement prices a real share of downstream creativity, but a large non-commercial sphere stays free and blanket licensing keeps transaction costs bounded. Suppression is 0.46, slightly above extraction, because the operative force is not the license fee but the injunction, the statutory damages, and the pre-adjudicative takedown that make non-compliance unaffordable for the smaller payers. Theater is 0.35: the commercial/non-commercial characterization is genuinely used, but a growing share of enforcement activity applies it mechanically (content matching, monetization flags) with no inquiry into market substitution. Accessibility collapse is 0.48: for commercial users licensing usually exists, so alternatives do not fully close; for non-commercial users the alternative is not to publish at all, since the exemption can be withdrawn by characterization after the fact. Resistance is 0.52: there is an organized constituency arguing the line should track transformativeness rather than commercial character. The measurement series share a single time grid at 0, 6, 12, 18, 24, 30 so every metric is authored at every examined point; the drift is the gradual rise in extraction and enforcement capacity as digital distribution and automated matching scaled.
 *
 * PERSPECTIVAL GAP:
 *   From the rights-holder seat the arrangement is coordination: it creates a marketable right, funds creation, and grants the public a generous non-commercial sphere. From the commercial developer seat it is extraction: permission is required for uses the developer's own authorship substantially creates, and the price is set by a party who can refuse. From the non-commercial user seat it is a conditional gift, free when characterized one way and withdrawn when a platform monetizes or a rights holder asserts otherwise. From the independent creator seat it is a lottery with legal fees attached. From the platform seat it is an administrative mandate with safe harbor as the consideration. The engine computes these seats from power and exit; the authored claim does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   Rights holders sit near the beneficiary end: they collect the fees and control the authorization. Non-commercial transformative users are also beneficiaries, but their benefit is conditional and reversible, so they sit further from the beneficiary pole than the exemption alone suggests. Commercial developers and independent creators are the targets: they pay and cannot opt out of the authorization requirement. The platform is mixed, administering the line while holding safe harbor conditionally. The excluded advocates neither pay nor collect; they argue. The two victims differ from each other mainly by exit economics rather than by rule: the powerful firm can arbitrage the license price, the moderate creator can only accept or abandon.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate question is whether the commercial/non-commercial line still serves the incentive problem it was built for, or persists because the parties who benefit from its persistence also administer it. Two mislabelings are available and both are wrong. Reading it as pure coordination would ignore that the payers cannot exit and that the price is set by a party holding a veto. Reading it as pure extraction would ignore that a licensing market with real alternatives and a large free sphere exists, and that the alternative to this line is not open use but a different, probably costlier, line. Tangled rope is the honest type: genuine coordination and asymmetric extraction through the same structure. The theater ratio of 0.35 is not high enough to treat the enforcement as merely performative; the boundary still does work, but a real share of the activity is characterization ritual rather than market analysis.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Is the operative boundary of the derivative-work right actually located at commercial exploitation, or does the hybrid carveout describe outcomes rather than the rule being applied?',
    'Code adjudicated decisions across the three readings by whether the dispositive reasoning turned on commercial character (hybrid), on substantial incorporation of expression (coordination), or on any use of expression (enclosure), and compare the distributions.',
    'If commercial character is not actually dispositive, this reading is mislocated and its extractiveness overstates what the commercial gate specifically extracts; the extraction would belong to the underlying derivative right instead, and the reading should be reclassified toward its nearest sibling.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Whether the commercial/non-commercial axis is the operative rule or a post-hoc description.').

omega_variable(
    commercial_character_determinacy,
    'Is the commercial/non-commercial line administrable ex ante by the parties it governs, or does it only resolve after litigation?',
    'Measure prediction: survey creators and developers on how they would classify borderline uses (ad-supported fan video, tip-jar remix, research-only model training, internal commercial prototyping), then compare with how courts and platforms classified the same uses.',
    'Low ex-ante determinacy means the line suppresses through uncertainty rather than through the rule itself, raising effective extraction for the weakest payers and justifying a higher suppression value than the license fee alone implies.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(commercial_character_determinacy, empirical, 'Whether the commercial/non-commercial boundary is predictable before it is enforced.').

omega_variable(
    noncommercial_carveout_incidence,
    'Who actually captures the non-commercial exemption, and does it protect transformative users or mainly the platforms and institutions that host them?',
    'Incidence analysis of non-commercial use: who creates it, who hosts it, who monetizes it indirectly (ad-supported platforms, universities, archives), and how often it is reclassified as commercial after the fact.',
    'If the exemption mostly benefits intermediaries rather than individual transformative users, the categorical beneficiary split is partly illusory, the beneficiary set should be narrowed, and the computed extraction for the supposedly subsidized seats would rise.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(noncommercial_carveout_incidence, empirical, 'Who captures the non-commercial exemption in practice.').

omega_variable(
    market_substitution_counterfactual,
    'Would the licensing markets the derivative right exists to protect exist at anything like their current size in its absence?',
    'Natural experiments from jurisdictions and periods with weak derivative rights, plus study of whether unlicensed adaptations of unavailable works expand or cannibalize the market for the originals.',
    'If the markets are constituted by the right rather than protected by it, the coordination function is real and part of the extraction is the price of building the market; if they would exist anyway, a larger share of each license fee is pure transfer.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(market_substitution_counterfactual, empirical, 'Whether derivative markets are protected by the right or constituted by it.').

omega_variable(
    enforcement_symmetry,
    'Is the commercial/non-commercial line enforced proportionally across commercial users, or selectively against those without legal reserves?',
    'Compare settlement and takedown rates per dollar of alleged commercial revenue across firm sizes, holding the use category constant.',
    'Selective enforcement against the weak would tilt the constraint further toward extraction, justify raising the suppression value, and support treating independent creators as bearing a disproportionate share of the same rule.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(enforcement_symmetry, empirical, 'Whether enforcement of the boundary is symmetric across commercial users.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(derivative_work_statutory_boundary__hybrid_carveout_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(deri_tr_t0, derivative_work_statutory_boundary__hybrid_carveout_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(deri_tr_t6, derivative_work_statutory_boundary__hybrid_carveout_reading, theater_ratio, 6, 0.23).
narrative_ontology:measurement(deri_tr_t12, derivative_work_statutory_boundary__hybrid_carveout_reading, theater_ratio, 12, 0.26).
narrative_ontology:measurement(deri_tr_t18, derivative_work_statutory_boundary__hybrid_carveout_reading, theater_ratio, 18, 0.29).
narrative_ontology:measurement(deri_tr_t24, derivative_work_statutory_boundary__hybrid_carveout_reading, theater_ratio, 24, 0.32).
narrative_ontology:measurement(deri_tr_t30, derivative_work_statutory_boundary__hybrid_carveout_reading, theater_ratio, 30, 0.35).

% Extraction over time
narrative_ontology:measurement(deri_be_t0, derivative_work_statutory_boundary__hybrid_carveout_reading, base_extractiveness, 0, 0.26).
narrative_ontology:measurement(deri_be_t6, derivative_work_statutory_boundary__hybrid_carveout_reading, base_extractiveness, 6, 0.3).
narrative_ontology:measurement(deri_be_t12, derivative_work_statutory_boundary__hybrid_carveout_reading, base_extractiveness, 12, 0.34).
narrative_ontology:measurement(deri_be_t18, derivative_work_statutory_boundary__hybrid_carveout_reading, base_extractiveness, 18, 0.37).
narrative_ontology:measurement(deri_be_t24, derivative_work_statutory_boundary__hybrid_carveout_reading, base_extractiveness, 24, 0.4).
narrative_ontology:measurement(deri_be_t30, derivative_work_statutory_boundary__hybrid_carveout_reading, base_extractiveness, 30, 0.42).

% Suppression requirement over time
narrative_ontology:measurement(deri_su_t0, derivative_work_statutory_boundary__hybrid_carveout_reading, suppression_requirement, 0, 0.28).
narrative_ontology:measurement(deri_su_t6, derivative_work_statutory_boundary__hybrid_carveout_reading, suppression_requirement, 6, 0.32).
narrative_ontology:measurement(deri_su_t12, derivative_work_statutory_boundary__hybrid_carveout_reading, suppression_requirement, 12, 0.36).
narrative_ontology:measurement(deri_su_t18, derivative_work_statutory_boundary__hybrid_carveout_reading, suppression_requirement, 18, 0.4).
narrative_ontology:measurement(deri_su_t24, derivative_work_statutory_boundary__hybrid_carveout_reading, suppression_requirement, 24, 0.43).
narrative_ontology:measurement(deri_su_t30, derivative_work_statutory_boundary__hybrid_carveout_reading, suppression_requirement, 30, 0.46).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(derivative_work_statutory_boundary__hybrid_carveout_reading, resource_allocation).
narrative_ontology:affects_constraint(derivative_work_statutory_boundary__hybrid_carveout_reading, derivative_work_statutory_boundary__enclosure_reading).
narrative_ontology:affects_constraint(derivative_work_statutory_boundary__hybrid_carveout_reading, derivative_work_statutory_boundary__coordination_reading).

% DUAL FORMULATION NOTE:
% This story is one reading of the derivative_work_statutory_boundary kernel and is not interchangeable with its siblings. The enclosure reading extends the derivative right to any use of expression and should author a single-beneficiary, higher-extractiveness structure. The coordination reading restricts the right to fixed recastings and should author a lower-extractiveness structure with no commercial gate. Linking them as a family lets contamination analysis trace how a legitimacy change in one reading propagates to the others, since each is routinely cited as evidence in arguments for the next.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
