% ============================================================================
% CONSTRAINT STORY: fair_use_four_factor_test__creator_centric_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_fair_use_four_factor_test__creator_centric_reading, []).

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
    narrative_ontology:measurement_basis/2,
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
 *   constraint_id: fair_use_four_factor_test__creator_centric_reading
 *   human_readable: Fair Use as Narrow Exception: Four-Factor Balancing for Creator Incentives (Creator-Centric Reading)
 *   domain: legal/intellectual_property/cultural_production
 *
 * SUMMARY:
 *   Fair use, codified at 17 U.S.C. Â§ 107, is the doctrinal boundary of the
 *   copyright entitlement. This story is the creator-centric reading of that
 *   kernel: fair use is a narrow, permission-like exception to a property
 *   right, the burden of establishing it lies on the user, and the four
 *   factors are weighed together to preserve the incentive to create, with
 *   market effect as the anchor and transformativeness as one input among
 *   four. The same fact pattern reads differently under the siblings: the
 *   transformative-use reading makes transformativeness dominant and
 *   subordinates market harm when the use adds new meaning, yielding a lower
 *   extractiveness on the identical unauthorized use; the user-centric
 *   reading treats fair use as an affirmative user right aimed at public
 *   access, yielding lower extractiveness still. Extraction differs across
 *   the family because the readings disagree about what the constraint is
 *   FOR, not about what occurred.
 *
 * KEY AGENTS:
 *   - federal_courts: agenda setter (institutional/constrained) â administers the four-factor test, allocates the burden, decides which factor anchors
 *   - rights_holders_and_licensors: primary beneficiary (organized/mobile) â hold the exclusive rights the exception limits and litigate the boundary
 *   - licensed_derivative_producers: beneficiary (powerful/mobile) â own the authorized derivative markets the fourth factor protects
 *   - platform_intermediaries: beneficiary and cost-bearer (institutional/mobile) â compliance pressure is pushed upstream as automated removal
 *   - transformative_creators: primary target (powerless/constrained) â bear clearance costs, takedown risk, and statutory-damages exposure
 *   - libraries_and_archives: target (organized/constrained) â litigate for a wider exception while counseling patrons conservatively
 *   - public_domain_and_orphan_work_users: target (moderate/constrained) â bear the uncertainty even where no right exists
 *   - individual_remixers_and_educators: excluded (powerless/trapped) â cannot litigate; present only through amicus briefs
 *   - ip_scholars_and_civil_society_advocates: analytical observer (moderate/analytical) â channels non-party interests into the record
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(fair_use_four_factor_test__creator_centric_reading, 0.62).
domain_priors:suppression_score(fair_use_four_factor_test__creator_centric_reading, 0.58).
domain_priors:theater_ratio(fair_use_four_factor_test__creator_centric_reading, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(fair_use_four_factor_test__creator_centric_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(fair_use_four_factor_test__creator_centric_reading, suppression_requirement, 0.58).
narrative_ontology:constraint_metric(fair_use_four_factor_test__creator_centric_reading, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(fair_use_four_factor_test__creator_centric_reading, accessibility_collapse, 0.52).
narrative_ontology:constraint_metric(fair_use_four_factor_test__creator_centric_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(fair_use_four_factor_test__creator_centric_reading, tangled_rope).
narrative_ontology:human_readable(fair_use_four_factor_test__creator_centric_reading, "Fair Use as Narrow Exception: Four-Factor Balancing for Creator Incentives (Creator-Centric Reading)").
narrative_ontology:topic_domain(fair_use_four_factor_test__creator_centric_reading, "legal/intellectual_property/cultural_production").

domain_priors:requires_active_enforcement(fair_use_four_factor_test__creator_centric_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(fair_use_four_factor_test__creator_centric_reading, '2b080e33-8674-47ad-9dc4-220fd2f3c864').
narrative_ontology:cs_kernel_codification('2b080e33-8674-47ad-9dc4-220fd2f3c864', fixed_text).
narrative_ontology:cs_authority_grounding('2b080e33-8674-47ad-9dc4-220fd2f3c864', lineage).
narrative_ontology:cs_interpretation_layer_present('2b080e33-8674-47ad-9dc4-220fd2f3c864').
narrative_ontology:cs_reading_relation('2b080e33-8674-47ad-9dc4-220fd2f3c864', fair_use_four_factor_test__transformative_use_reading, influences).
narrative_ontology:cs_reading_relation('2b080e33-8674-47ad-9dc4-220fd2f3c864', fair_use_four_factor_test__user_centric_reading, coexists_with).
narrative_ontology:cs_axiom('2b080e33-8674-47ad-9dc4-220fd2f3c864', foundational, incentive_preservation_controls_the_balance).
narrative_ontology:cs_axiom_status(incentive_preservation_controls_the_balance, holdable).
narrative_ontology:cs_axiom_grounding('2b080e33-8674-47ad-9dc4-220fd2f3c864', incentive_preservation_controls_the_balance, instrumental).
narrative_ontology:cs_axiom('2b080e33-8674-47ad-9dc4-220fd2f3c864', foundational, copyright_is_a_property_right_with_presumptive_exclusivity).
narrative_ontology:cs_axiom_status(copyright_is_a_property_right_with_presumptive_exclusivity, holdable).
narrative_ontology:cs_axiom_grounding('2b080e33-8674-47ad-9dc4-220fd2f3c864', copyright_is_a_property_right_with_presumptive_exclusivity, deontological).
narrative_ontology:cs_axiom('2b080e33-8674-47ad-9dc4-220fd2f3c864', secondary, user_bears_the_burden_of_establishing_the_exception).
narrative_ontology:cs_axiom_status(user_bears_the_burden_of_establishing_the_exception, holdable).
narrative_ontology:cs_axiom_grounding('2b080e33-8674-47ad-9dc4-220fd2f3c864', user_bears_the_burden_of_establishing_the_exception, conventional).
narrative_ontology:cs_reference_frame('2b080e33-8674-47ad-9dc4-220fd2f3c864', narrow_permission_exception_with_user_burden).
narrative_ontology:cs_drift_state('2b080e33-8674-47ad-9dc4-220fd2f3c864', contemporary_digital_remix_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('2b080e33-8674-47ad-9dc4-220fd2f3c864', '').
narrative_ontology:cs_kernel_id(fair_use_four_factor_test__creator_centric_reading, fair_use_four_factor_test).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(fair_use_four_factor_test__creator_centric_reading, licensed_derivative_producers).
narrative_ontology:constraint_beneficiary(fair_use_four_factor_test__creator_centric_reading, platform_intermediaries).
narrative_ontology:constraint_beneficiary(fair_use_four_factor_test__creator_centric_reading, rights_holders_and_licensors).
narrative_ontology:constraint_victim(fair_use_four_factor_test__creator_centric_reading, libraries_and_archives).
narrative_ontology:constraint_victim(fair_use_four_factor_test__creator_centric_reading, public_domain_and_orphan_work_users).
narrative_ontology:constraint_victim(fair_use_four_factor_test__creator_centric_reading, transformative_creators).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(fair_use_four_factor_test__creator_centric_reading, platform_intermediaries).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administer the four-factor test case by case. District judges weigh purpose, nature, amount, and market effect; appellate courts consolidate the results into doctrine. They allocate the burden, decide which factor anchors, and can reshape the standard, but only through the slow accretion of the cases that reach them, and they are bound by their own prior holdings in the meantime.
narrative_ontology:constraint_stakeholder(fair_use_four_factor_test__creator_centric_reading, federal_courts, agenda_setter,
    institutional, generational, constrained, national).

% Hold the exclusive rights that the exception limits. They choose whether to license, sue, or ignore; they set terms for derivative markets; and they litigate the marginal cases that define where the exception ends. The default runs in their favor: a user who cannot secure a license must establish the four factors, and the market-effect factor measures the license that would otherwise have been sold.
narrative_ontology:constraint_stakeholder(fair_use_four_factor_test__creator_centric_reading, rights_holders_and_licensors, beneficiary,
    organized, generational, mobile, global).
narrative_ontology:stakeholder_secondary_role(fair_use_four_factor_test__creator_centric_reading, rights_holders_and_licensors, agenda_setter).

% Hold or acquire catalogs of works and operate the authorized derivative markets: adaptations, translations, sequels, tie-ins. A narrow exception protects the value of those catalogs and keeps rivals from reusing the underlying material without a deal. They seldom litigate in their own name, but their licensing desks are the counterparties every downstream user must transact with.
narrative_ontology:constraint_stakeholder(fair_use_four_factor_test__creator_centric_reading, licensed_derivative_producers, beneficiary,
    powerful, biographical, mobile, global).

% Operate the distribution channels where most reuse now happens. Notice-and-takedown compliance and secondary-liability exposure make them conservative: they remove first and adjudicate later. They gain from the safe-harbor structure, but the cost of guessing wrong about the exception lands on them, so they push the uncertainty onto users through automated removal and boilerplate terms.
narrative_ontology:constraint_stakeholder(fair_use_four_factor_test__creator_centric_reading, platform_intermediaries, beneficiary,
    institutional, generational, mobile, global).
narrative_ontology:stakeholder_secondary_role(fair_use_four_factor_test__creator_centric_reading, platform_intermediaries, payer).

% Documentary filmmakers, parodists, collage and mashup artists, and scholars who build new works out of existing ones. They bear the cost of the exception's narrowness: clearance fees, insurer demands for errors-and-omissions coverage, takedowns, and exposure to statutory damages if a court weighs the fourth factor against them. Their exit is to abandon or alter the project, or to license material they believe they should not have to license.
narrative_ontology:constraint_stakeholder(fair_use_four_factor_test__creator_centric_reading, transformative_creators, payer,
    powerless, biographical, constrained, national).

% Preserve and lend collections, digitize for research, run course reserves and interlibrary lending. They are organized enough to litigate and to negotiate institutional licenses, but their budgets and public obligations place them on both sides: they need the exception wide, and they must counsel patrons conservatively because they cannot absorb statutory damages awarded for a patron's copy.
narrative_ontology:constraint_stakeholder(fair_use_four_factor_test__creator_centric_reading, libraries_and_archives, payer,
    organized, generational, constrained, national).

% Digital humanists, genealogists, and archival publishers working with material whose ownership status is uncertain. Orphan works and unclear provenance mean public-domain material is often treated as if it were owned, because the cost of proving otherwise exceeds the value of the use. The narrowness of the exception reaches them even when they are infringing no one.
narrative_ontology:constraint_stakeholder(fair_use_four_factor_test__creator_centric_reading, public_domain_and_orphan_work_users, payer,
    moderate, generational, constrained, national).

% Classroom teachers, fan creators, and small-scale remixers whose uses are the most common and least litigated. They cannot bear the cost of a federal case, so their interests reach courts only through amicus briefs filed by advocacy organizations and library associations. The doctrine is written without their testimony.
narrative_ontology:constraint_stakeholder(fair_use_four_factor_test__creator_centric_reading, individual_remixers_and_educators, excluded,
    powerless, biographical, trapped, national).

% Academic copyright scholars, law professors, and advocacy groups who file amicus briefs, produce empirical studies of chilling effects, and propose doctrinal reform. They neither collect license revenue nor stand in for defendants, but their analysis is the main channel by which non-party interests enter the record.
narrative_ontology:constraint_stakeholder(fair_use_four_factor_test__creator_centric_reading, ip_scholars_and_civil_society_advocates, observer,
    moderate, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(fair_use_four_factor_test__creator_centric_reading, rights_holders_and_licensors).
narrative_ontology:fixing_cost_class(fair_use_four_factor_test__creator_centric_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Defines the boundary of the copyright entitlement so that ordinary cultural uses (quotation, criticism, teaching, parody, indexing, preservation) can proceed without case-by-case transactions, while preserving the expected return that induces creation and publication. Courts supply ex post adjudication where ex ante clearance is too costly.
% TRANSFER_FUNCTION: Moves the residual value of unauthorized uses toward rights holders: license fees for derivative markets, control over the timing and form of reuse, and the option to enjoin or settle. Users receive a court-administered rebate (the excused use) only when the four factors favor them; otherwise the transfer is completed by damages or injunction.
% ABSENT_VOICES: Individual remixers, teachers, and fan creators, who cannot afford federal litigation and appear only through amicus briefs; non-US creators governed by the three-step test rather than the four factors; and future authors and the public domain, which have no standing at all. Their objection would be that uncertainty, not the text of the standard, is what limits them.
% DISAPPEARANCE_RATIONALE: If the exception vanished overnight, quotation, indexing, search, teaching, and preservation would require clearance or licenses; platforms would shift from notice-and-takedown to blanket licensing; publishing and education would reorganize around transactional clearance. Rights holders' short-term revenue would rise, while search, scholarship, and archival access would degrade.
% FOUNDING_PROBLEM: Absolute exclusive rights would suppress the cultural production they exist to encourage: criticism, teaching, indexing, parody, and preservation all require reuse of prior works, and universal licensing cannot be cleared at acceptable cost.
% FOUNDING_PROBLEM_CORROBORATION: Rights holders and their trade associations attest that the problem is still live, citing widespread unlicensed use. Libraries, archives, academic scholars, and the Copyright Office's orphan-works and licensing studies attest a shifted problem: the dominant cost is now litigation and takedown uncertainty rather than uncollected license fees. No source outside the benefiting parties corroborates that a narrow exception is necessary in its current form.
narrative_ontology:disappearance_verdict(fair_use_four_factor_test__creator_centric_reading, world_rearranges).
narrative_ontology:founding_problem_status(fair_use_four_factor_test__creator_centric_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(fair_use_four_factor_test__creator_centric_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(fair_use_four_factor_test__creator_centric_reading, 'none', 1).
narrative_ontology:epsilon_provenance(fair_use_four_factor_test__creator_centric_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(fair_use_four_factor_test__creator_centric_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(fair_use_four_factor_test__creator_centric_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(fair_use_four_factor_test__creator_centric_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness 0.62: in this reading the default position is the rights holder's exclusivity, so any unexcused use transfers the value of a license; the trajectory rises across the interval as the licensing-market theory of harm expands to cover uses that once sat outside any market. Suppression 0.58 is a raw structural property, not scaled by scope: statutory damages per work, fee-shifting, injunctive relief, and platform removal together make the downside of losing far larger than the upside of winning. Theater 0.40: the four factors are notoriously indeterminate, and courts frequently reach an intuitive result and then distribute it across the factors; the ratio rises as the reasoning becomes more conclusory. Accessibility collapse 0.52: alternatives (licensing, public domain, small-scale non-commercial use) partly remain, but uncertainty narrows them. Resistance 0.55 comes from libraries, scholars, and transformative creators. The measurement series sits on one shared grid (0, 10, 20, 30, 40, 50, corresponding to the half-century since codification) so every tracked metric is authored at every examined point; the endpoint values match the base scores.
 *
 * PERSPECTIVAL GAP:
 *   From the court's seat and the rights holder's seat, the four factors look like a working coordination device: it lets quotation and criticism proceed while keeping the licensing market intact. From the transformative creator's seat the same structure looks like an uninsurable risk: the standard is applied after the fact, the cost of the case exceeds the value of the work, and the fourth factor measures the license the user declined to buy. Libraries sit between: organized enough to litigate, constrained enough that they cannot protect their patrons. The engine computes these seat differences from the declared power and exit data; the reading does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Rights holders and licensors are the structural beneficiaries: the exception is defined against their exclusive rights and the fourth factor is denominated in their lost licensing revenue. Derivative producers collect indirectly, since a narrow exception protects catalog value. Platforms are declared beneficiaries because safe harbor and removal machinery serve them, but they also carry compliance cost, which is why they hold a secondary payer role. Transformative creators, libraries, and public-domain users are the targets: they pay clearance costs, removal costs, and litigation exposure. Remixers and educators are excluded rather than coordinated: their interests are represented only by others. Scholars sit as observers with no stake in the transfer.
 *
 * MANDATROPHY ANALYSIS:
 *   The question is whether the founding problem (permission costs that would suppress criticism and teaching) is still served by the current form of the doctrine, or whether the arrangement now mostly administers licensing markets. Collective licensing and digital clearance have solved the permission problem in many commercial contexts, which suggests the original function may be partly obsolete; but the doctrine also does real work in search, indexing, preservation, and parody. I authored the founding-problem status as contested rather than dead, and the disappearance verdict as world_rearranges, so the capture cell (dead status paired with a world_rearranges verdict) is not triggered here. The honest reading is that the doctrine coordinates and extracts through the same machinery, which is why the constraint is claimed as a hybrid rather than as either pure coordination or pure extraction.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    reading_dependence_of_epsilon,
    'Is the measured extraction a property of the fair-use kernel itself, or of the creator-centric reading of it?',
    'Author the sibling readings against the same fact pattern and compare extraction; if the values converge across readings, the family should collapse into a single constraint.',
    'If reading-invariant, the three stories are one constraint and the family is an artifact of framing; if reading-dependent, the family is the correct decomposition and any cross-reading comparison must cite the reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(reading_dependence_of_epsilon, conceptual, 'Whether extraction belongs to the kernel or to the reading.').

omega_variable(
    factor_indeterminacy,
    'Do the four factors actually constrain judicial outcomes, or do courts reach an intuitive result and then distribute it across the factors?',
    'Empirical coding of fair-use opinions: test whether factor outcomes predict disposition better than case features such as defendant type or industry, and whether courts ever find for the defendant on market harm when the other three factors are adverse.',
    'High indeterminacy raises the theater component and shifts the seat toward extraction, since the stated reasoning would then rationalize the licensing-market expansion the doctrine permits.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(factor_indeterminacy, empirical, 'Whether the four-factor test constrains outcomes or rationalizes them.').

omega_variable(
    chilling_effect_magnitude,
    'How much derivative and transformative production is abandoned before litigation, and is that chilling attributable to the standard or to statutory damages and litigation cost?',
    'Errors-and-omissions coverage data, takedown records, and abandoned-project surveys; compare jurisdictions that lack statutory damages.',
    'If chilling is driven mainly by damages and fees rather than by the four factors, reforms aimed at damages would reduce extraction without touching the standard.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(chilling_effect_magnitude, empirical, 'Whether suppressed use is caused by the standard or by the penalties attached to it.').

omega_variable(
    market_harm_circularity,
    'When the fourth factor measures harm in a licensing market the rights holder created for the challenged use, is the factor circular?',
    'Compare cases where a licensing market predated the use with cases where it was created afterward, and test whether the factor''s outcome tracks the pre-existence of the market.',
    'If circular, the fourth factor absorbs the first and the reading collapses into near-absolute protection, raising extraction toward the fully extractive end.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(market_harm_circularity, conceptual, 'Whether market-harm analysis is circular when the market is created for the use.').

omega_variable(
    empirical_incentive_link,
    'Does the evidence support that a narrow exception measurably increases creative output relative to a wider one?',
    'Natural experiments across jurisdictions with different fair-dealing standards; output and revenue data for derivative genres such as parody, documentary, and sampling.',
    'If the incentive link is weak, the instrumental grounding of this reading loses its empirical premise and the reading becomes conventional rather than instrumental.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(empirical_incentive_link, empirical, 'Whether the incentive rationale is empirically supported.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(fair_use_four_factor_test__creator_centric_reading, 0, 50).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(fair_tr_t0, fair_use_four_factor_test__creator_centric_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement_basis(fair_tr_t0, observed).
narrative_ontology:measurement(fair_tr_t10, fair_use_four_factor_test__creator_centric_reading, theater_ratio, 10, 0.24).
narrative_ontology:measurement_basis(fair_tr_t10, observed).
narrative_ontology:measurement(fair_tr_t20, fair_use_four_factor_test__creator_centric_reading, theater_ratio, 20, 0.28).
narrative_ontology:measurement_basis(fair_tr_t20, observed).
narrative_ontology:measurement(fair_tr_t30, fair_use_four_factor_test__creator_centric_reading, theater_ratio, 30, 0.32).
narrative_ontology:measurement_basis(fair_tr_t30, observed).
narrative_ontology:measurement(fair_tr_t40, fair_use_four_factor_test__creator_centric_reading, theater_ratio, 40, 0.36).
narrative_ontology:measurement_basis(fair_tr_t40, observed).
narrative_ontology:measurement(fair_tr_t50, fair_use_four_factor_test__creator_centric_reading, theater_ratio, 50, 0.4).
narrative_ontology:measurement_basis(fair_tr_t50, observed).

% Extraction over time
narrative_ontology:measurement(fair_be_t0, fair_use_four_factor_test__creator_centric_reading, base_extractiveness, 0, 0.44).
narrative_ontology:measurement_basis(fair_be_t0, observed).
narrative_ontology:measurement(fair_be_t10, fair_use_four_factor_test__creator_centric_reading, base_extractiveness, 10, 0.49).
narrative_ontology:measurement_basis(fair_be_t10, observed).
narrative_ontology:measurement(fair_be_t20, fair_use_four_factor_test__creator_centric_reading, base_extractiveness, 20, 0.53).
narrative_ontology:measurement_basis(fair_be_t20, observed).
narrative_ontology:measurement(fair_be_t30, fair_use_four_factor_test__creator_centric_reading, base_extractiveness, 30, 0.56).
narrative_ontology:measurement_basis(fair_be_t30, observed).
narrative_ontology:measurement(fair_be_t40, fair_use_four_factor_test__creator_centric_reading, base_extractiveness, 40, 0.59).
narrative_ontology:measurement_basis(fair_be_t40, observed).
narrative_ontology:measurement(fair_be_t50, fair_use_four_factor_test__creator_centric_reading, base_extractiveness, 50, 0.62).
narrative_ontology:measurement_basis(fair_be_t50, observed).

% Suppression requirement over time
narrative_ontology:measurement(fair_su_t0, fair_use_four_factor_test__creator_centric_reading, suppression_requirement, 0, 0.3).
narrative_ontology:measurement_basis(fair_su_t0, observed).
narrative_ontology:measurement(fair_su_t10, fair_use_four_factor_test__creator_centric_reading, suppression_requirement, 10, 0.38).
narrative_ontology:measurement_basis(fair_su_t10, observed).
narrative_ontology:measurement(fair_su_t20, fair_use_four_factor_test__creator_centric_reading, suppression_requirement, 20, 0.45).
narrative_ontology:measurement_basis(fair_su_t20, observed).
narrative_ontology:measurement(fair_su_t30, fair_use_four_factor_test__creator_centric_reading, suppression_requirement, 30, 0.5).
narrative_ontology:measurement_basis(fair_su_t30, observed).
narrative_ontology:measurement(fair_su_t40, fair_use_four_factor_test__creator_centric_reading, suppression_requirement, 40, 0.54).
narrative_ontology:measurement_basis(fair_su_t40, observed).
narrative_ontology:measurement(fair_su_t50, fair_use_four_factor_test__creator_centric_reading, suppression_requirement, 50, 0.58).
narrative_ontology:measurement_basis(fair_su_t50, observed).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(fair_use_four_factor_test__creator_centric_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(fair_use_four_factor_test__creator_centric_reading, fair_use_four_factor_test__transformative_use_reading).
narrative_ontology:affects_constraint(fair_use_four_factor_test__creator_centric_reading, fair_use_four_factor_test__user_centric_reading).

% DUAL FORMULATION NOTE:
% Constraint family fair_use_four_factor_test: one statutory kernel, three readings. creator_centric_reading is the narrow-exception reading with market harm as anchor; transformative_use_reading subordinates market harm to transformativeness; user_centric_reading frames the exception as an affirmative access right. Extraction differs across the family because the readings assign different purposes to the same text.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
