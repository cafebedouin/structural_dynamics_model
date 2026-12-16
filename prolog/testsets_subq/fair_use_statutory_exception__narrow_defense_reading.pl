% ============================================================================
% CONSTRAINT STORY: fair_use_statutory_exception__narrow_defense_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-15
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_fair_use_statutory_exception__narrow_defense_reading, []).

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
 *   constraint_id: fair_use_statutory_exception__narrow_defense_reading
 *   human_readable: Fair Use as Affirmative Defense Narrowly Construed to Preserve Market Value
 *   domain: legal/intellectual_property
 *
 * SUMMARY:
 *   Fair use is a single statutory provision (17 U.S.C. Â§ 107) that
 *   incompatible commitments read differently. This story instantiates the
 *   narrow-defense reading: copyright is a property right, fair use is an
 *   affirmative defense rather than a right, the accused user carries the
 *   burden of proving it, commercial character weighs heavily,
 *   transformativeness is one factor among four rather than the lead inquiry,
 *   and market substitution is where most cases actually turn. The structural
 *   consequence is that most unauthorized uses carry high effective
 *   extractiveness: a user who cannot prove each factor faces statutory
 *   damages far exceeding any licensing fee. The story is one clean reading
 *   per the Îµ-invariance principle; siblings are separate constraints linked
 *   through the network, and the committer structure lives in the omegas.
 *
 * KEY AGENTS:
 *   - major_rights_holders: primary beneficiary (institutional/arbitrage) â collects licensing revenue and damages, sets terms
 *   - licensing_intermediaries: beneficiary (organized/mobile) â sells permission the defense would otherwise make unnecessary
 *   - federal_courts: agenda setter (institutional/analytical) â allocates the burden and defines the relevant market
 *   - digital_platforms: agenda setter + beneficiary (institutional/mobile) â administers removal as the de facto adjudication
 *   - downstream_creators: primary target (moderate/constrained) â bears clearance cost and the burden of proof
 *   - libraries_and_archives: target (organized/constrained) â bears the cost of clearance for preservation and access
 *   - individual_defendants: target (powerless/trapped) â settles because damages exposure exceeds the cost of a defense
 *   - prospective_licensees: excluded (moderate/constrained) â would pay if a real license existed; absent from market definition
 *   - copyright_scholarship: analytical observer (analytical/analytical)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(fair_use_statutory_exception__narrow_defense_reading, 0.7).
domain_priors:suppression_score(fair_use_statutory_exception__narrow_defense_reading, 0.72).
domain_priors:theater_ratio(fair_use_statutory_exception__narrow_defense_reading, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(fair_use_statutory_exception__narrow_defense_reading, extractiveness, 0.7).
narrative_ontology:constraint_metric(fair_use_statutory_exception__narrow_defense_reading, suppression_requirement, 0.72).
narrative_ontology:constraint_metric(fair_use_statutory_exception__narrow_defense_reading, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(fair_use_statutory_exception__narrow_defense_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(fair_use_statutory_exception__narrow_defense_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(fair_use_statutory_exception__narrow_defense_reading, tangled_rope).
narrative_ontology:human_readable(fair_use_statutory_exception__narrow_defense_reading, "Fair Use as Affirmative Defense Narrowly Construed to Preserve Market Value").
narrative_ontology:topic_domain(fair_use_statutory_exception__narrow_defense_reading, "legal/intellectual_property").

domain_priors:requires_active_enforcement(fair_use_statutory_exception__narrow_defense_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(fair_use_statutory_exception__narrow_defense_reading, '465fdfe9-278b-4e5d-a82b-4aa5e446ce91').
narrative_ontology:cs_kernel_codification('465fdfe9-278b-4e5d-a82b-4aa5e446ce91', formalized).
narrative_ontology:cs_authority_grounding('465fdfe9-278b-4e5d-a82b-4aa5e446ce91', lineage).
narrative_ontology:cs_interpretation_layer_present('465fdfe9-278b-4e5d-a82b-4aa5e446ce91').
narrative_ontology:cs_reading_relation('465fdfe9-278b-4e5d-a82b-4aa5e446ce91', fair_use_statutory_exception__transformative_right_reading, coexists_with).
narrative_ontology:cs_reading_relation('465fdfe9-278b-4e5d-a82b-4aa5e446ce91', fair_use_statutory_exception__market_licensing_reading, influences).
narrative_ontology:cs_axiom('465fdfe9-278b-4e5d-a82b-4aa5e446ce91', foundational, fair_use_is_affirmative_defense_bearing_defendant_burden).
narrative_ontology:cs_axiom_status(fair_use_is_affirmative_defense_bearing_defendant_burden, holdable).
narrative_ontology:cs_axiom_grounding('465fdfe9-278b-4e5d-a82b-4aa5e446ce91', fair_use_is_affirmative_defense_bearing_defendant_burden, conventional).
narrative_ontology:cs_axiom('465fdfe9-278b-4e5d-a82b-4aa5e446ce91', foundational, market_substitution_controls_fair_use_scope).
narrative_ontology:cs_axiom_status(market_substitution_controls_fair_use_scope, holdable).
narrative_ontology:cs_axiom_grounding('465fdfe9-278b-4e5d-a82b-4aa5e446ce91', market_substitution_controls_fair_use_scope, empirically_contingent).
narrative_ontology:cs_axiom('465fdfe9-278b-4e5d-a82b-4aa5e446ce91', secondary, commercial_nature_presumptively_weighs_against_use).
narrative_ontology:cs_axiom_status(commercial_nature_presumptively_weighs_against_use, holdable).
narrative_ontology:cs_axiom_grounding('465fdfe9-278b-4e5d-a82b-4aa5e446ce91', commercial_nature_presumptively_weighs_against_use, instrumental).
narrative_ontology:cs_reference_frame('465fdfe9-278b-4e5d-a82b-4aa5e446ce91', equitable_affirmative_defense_property_baseline).
narrative_ontology:cs_drift_state('465fdfe9-278b-4e5d-a82b-4aa5e446ce91', contemporary_ai_and_streaming_era, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('465fdfe9-278b-4e5d-a82b-4aa5e446ce91', '').
narrative_ontology:cs_kernel_id(fair_use_statutory_exception__narrow_defense_reading, fair_use_statutory_exception).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(fair_use_statutory_exception__narrow_defense_reading, major_rights_holders).
narrative_ontology:constraint_beneficiary(fair_use_statutory_exception__narrow_defense_reading, licensing_intermediaries).
narrative_ontology:constraint_victim(fair_use_statutory_exception__narrow_defense_reading, downstream_creators).
narrative_ontology:constraint_victim(fair_use_statutory_exception__narrow_defense_reading, libraries_and_archives).
narrative_ontology:constraint_victim(fair_use_statutory_exception__narrow_defense_reading, individual_defendants).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(fair_use_statutory_exception__narrow_defense_reading, digital_platforms).
narrative_ontology:constraint_vindicates(fair_use_statutory_exception__narrow_defense_reading, copyright_as_property_norm).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Own or administer exclusive rights in films, recordings, books, and images. They license uses, set rates through collective agents, and sue when unlicensed use appears. The narrow reading favors them: the user must prove the defense, and a showing of potential licensing revenue usually ends the inquiry. They can fund the litigation that individual users cannot.
narrative_ontology:constraint_stakeholder(fair_use_statutory_exception__narrow_defense_reading, major_rights_holders, beneficiary,
    institutional, generational, arbitrage, global).

% Collective management organizations, stock agencies, and rights-clearing desks. They sell permission for uses that might otherwise be fair, and their catalogs expand as the defense narrows. They rarely litigate; they benefit from the uncertainty that drives users to license.
narrative_ontology:constraint_stakeholder(fair_use_statutory_exception__narrow_defense_reading, licensing_intermediaries, beneficiary,
    organized, biographical, mobile, global).

% Apply the four statutory factors case by case, allocate the burden of proof, and choose the level of generality at which 'the market for the original' is defined. Their interpretive choices, more than the statutory text, determine how narrow the defense actually is.
narrative_ontology:constraint_stakeholder(fair_use_statutory_exception__narrow_defense_reading, federal_courts, agenda_setter,
    institutional, generational, analytical, national).

% Operate notice-and-takedown machinery and hold safe harbor. They remove first and adjudicate later, forwarding rights-holder notices to users. Their incentives favor volume removal over defending a use, so they administer the doctrine in a way that makes the narrow reading the default practice even where a court would find the use fair.
narrative_ontology:constraint_stakeholder(fair_use_statutory_exception__narrow_defense_reading, digital_platforms, agenda_setter,
    institutional, generational, mobile, global).
narrative_ontology:stakeholder_secondary_role(fair_use_statutory_exception__narrow_defense_reading, digital_platforms, beneficiary).

% Documentarians, scholars, musicians, visual artists, and remixers whose work quotes or builds on existing material. They must license at prohibitive cost or not at all, proceed under threat, or abandon the project. If sued, they carry the burden of proving the defense, and the cost of that proof exceeds what most of them can pay.
narrative_ontology:constraint_stakeholder(fair_use_statutory_exception__narrow_defense_reading, downstream_creators, payer,
    moderate, biographical, constrained, national).

% Preserve and provide access to collections. They depend on the defense and on specific statutory exceptions for digitization, preservation, and research access, and they face rights-holder pressure over controlled lending and archival copies. Organized enough to negotiate, not powerful enough to change the doctrine.
narrative_ontology:constraint_stakeholder(fair_use_statutory_exception__narrow_defense_reading, libraries_and_archives, payer,
    organized, generational, constrained, national).

% Individuals who post, quote, or reuse material without counsel. Statutory damages make settlement rational even where the use would likely be fair. They rarely reach a ruling on the merits, so their cases shape the doctrine least even though they meet the constraint most.
narrative_ontology:constraint_stakeholder(fair_use_statutory_exception__narrow_defense_reading, individual_defendants, payer,
    powerless, immediate, trapped, national).

% Users who would pay if a license existed on reasonable terms, and who are not in the room when the relevant market is defined. Their absence is what allows 'potential licensing revenue' to count as market harm without anyone asking whether the license is a real substitute.
narrative_ontology:constraint_stakeholder(fair_use_statutory_exception__narrow_defense_reading, prospective_licensees, excluded,
    moderate, biographical, constrained, global).

% Legal academics and Copyright Office analysts who measure how the four factors actually decide cases and dispute whether the defense is narrowing. They influence doctrine slowly, through reports, amicus briefs, and the vocabulary courts adopt.
narrative_ontology:constraint_stakeholder(fair_use_statutory_exception__narrow_defense_reading, copyright_scholarship, observer,
    analytical, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(fair_use_statutory_exception__narrow_defense_reading, major_rights_holders).
narrative_ontology:fixing_cost_class(fair_use_statutory_exception__narrow_defense_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Secure the conditions for producing and distributing expressive works by granting limited exclusive rights, and provide an adjudicative channel for drawing the boundary between protected use and permitted reuse.
% TRANSFER_FUNCTION: Moves licensing fees, settlement payments, and statutory damages from reusers to rights holders and their licensing agents, and moves the risk and cost of litigation onto whoever is accused.
% ABSENT_VOICES: Unauthorized reusers who cannot afford counsel, and the audiences who never receive the works they would have made, are absent from the appellate conversation; only well-resourced defendants reach a ruling. Prospective licensees are absent from the market definition that decides their case.
% DISAPPEARANCE_RATIONALE: If the exclusivity vanished overnight, publishing, film finance, and the licensing markets would reorganize immediately. If only the defense vanished, clearance desks and removal systems would expand to cover parody, scholarship, and archival copying, and many works would go undistributed.
% FOUNDING_PROBLEM: Unauthorized copying of expressive works undermined the economic basis for publication, and a boundary was needed between protected uses and socially valuable reuse.
% FOUNDING_PROBLEM_CORROBORATION: Rights holders attest the problem is live and cite piracy and digital reproduction. Libraries, creators, and Copyright Office reports attest that the boundary has narrowed past the problem it was meant to solve. The corroboration from outside the beneficiary set is substantial and conflicts with the beneficiary account.
narrative_ontology:disappearance_verdict(fair_use_statutory_exception__narrow_defense_reading, world_rearranges).
narrative_ontology:founding_problem_status(fair_use_statutory_exception__narrow_defense_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(fair_use_statutory_exception__narrow_defense_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(fair_use_statutory_exception__narrow_defense_reading, 'none', 1).
narrative_ontology:epsilon_provenance(fair_use_statutory_exception__narrow_defense_reading, 0.7, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(fair_use_statutory_exception__narrow_defense_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(fair_use_statutory_exception__narrow_defense_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(fair_use_statutory_exception__narrow_defense_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is high (0.70) because under this reading most unauthorized uses become a liability question the user loses by default: the licensing fee is the floor and statutory damages are the ceiling. Suppression (0.72) is slightly higher, since the mechanism is not persuasion but the credible threat of injunctions and damages, plus platform-side removal that happens before any court sees the use. Theater (0.40) is moderate and rising: the four factors are announced as a balancing test, but outcomes are largely predicted by the fourth factor, so a substantial share of the doctrinal performance is post hoc rationalization. Accessibility collapse (0.55) is moderate because licensing markets are real for some uses and nonexistent for others, and because some statutory exceptions remain open. Resistance (0.55) is real but poorly organized: scholars, libraries, and creators argue loudly, while the parties with standing are usually individuals without resources. The measurement series runs on one shared grid (0, 10, 20, 30, 40, 50) so every tracked metric is authored at every examined time point.
 *
 * PERSPECTIVAL GAP:
 *   The beneficiary seats and the payer seats compute differently from the same structure. From the rights holder's seat, the doctrine is a boundary protecting an investment with a demonstrable market: the defense is narrow because it must be, and litigation is expensive for everyone. From the individual defendant's seat, the same structure is a settlement engine: the cost of proving the defense exceeds the cost of settling, so the defense is rarely reached. From the platform's seat, it is an administrative routine: notices in, removals out. The engine computes these seats from role, power, and exit data; the narrative does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   major_rights_holders and licensing_intermediaries are declared beneficiaries: the arrangement moves fees and damages toward them, and they exit individual disputes at will (arbitrage). downstream_creators, libraries_and_archives, and individual_defendants are declared victims: they bear clearance costs, litigation risk, and removal, with constrained or trapped exits. digital_platforms sit between: they administer the regime, hold safe harbor, and favor notices over defenses. prospective_licensees are excluded rather than coordinated: they are absent from the proceeding that decides whether a market exists. Effective extraction for the trapped defendant seat should compute well above the story-level Îµ; the beneficiary seats should compute below it.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether the boundary still coordinates anything or has atrophied into rent administration. Coordination is real: expressive works are public goods, and some exclusivity plus some reuse latitude solves a genuine problem. Extraction is also real and asymmetric: the same structure that funds creation converts into damages against parties who cannot litigate. The tangled_rope claim keeps both in one structure rather than splitting them into a benign 'copyright' and a malign 'fair use'. If the coordination function were gone, the honest classification would be snare; if the extraction were a rounding error, rope. The metrics deliberately do not settle it, and the market-harm omega records where the answer would change.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement between this reading and its siblings structurally located?',
    'Compare the readings'' treatment of burden allocation, factor weighting, and the market-harm inquiry. A reading that treats the defense as a right-like privilege shifts the burden to the rights holder; this reading keeps it on the accused user.',
    'If the readings differ only in factor weighting, they are coexisting constructions of one statute. If they differ on whether the defense is a right, they are structurally incommensurable and the kernel may be doing no coordinating work at all.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Locates the kernel contest in burden allocation and factor weighting rather than in the existence of the exception.').

omega_variable(
    sibling_transformative_delta,
    'What would the transformative_right_reading change structurally in this constraint?',
    'Author the sibling reading and compare: it would shift the burden toward the rights holder, make transformativeness the lead factor, and demote market harm to a rebuttal inquiry.',
    'Under that reading, extractiveness for downstream creators falls and the beneficiary seat narrows to non-transformative uses only. The same statutory text would compute a different type.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(sibling_transformative_delta, conceptual, 'Records what the sibling reading would alter, per the committer frame.').

omega_variable(
    market_harm_counterfactual,
    'Is market harm measured against markets that exist because of the use, or against markets that would have existed absent it?',
    'Post-2023 case law on market harm, plus licensing-market evidence in disputes over parody, scholarship, and training corpora.',
    'If harm is measured against any market the rights holder could license, the defense collapses into the market_licensing_reading. If it is measured against substitution for the original, this reading keeps a real exception.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(market_harm_counterfactual, empirical, 'Whether the fourth factor is a substitution test or a licensing-availability test.').

omega_variable(
    burden_allocation_effect,
    'Does allocating the burden of proof to the defendant change outcomes, or does it merely restate who files first?',
    'Outcome data from fair-use litigation before and after burden-clarifying opinions, compared against other affirmative-defense regimes with similar cost asymmetries.',
    'If the burden is outcome-determinative, most of the measured effect comes from procedure rather than from the factors; if not, the factor weighting carries it.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(burden_allocation_effect, empirical, 'Whether the procedural premise of this reading carries the measured extractiveness.').

omega_variable(
    ai_training_market_substitution,
    'Is training a model on lawfully accessed works a substitution for the market for those works?',
    'Decided and pending training-data fair use decisions, plus market evidence on licensing of training corpora.',
    'If training is held substitutive, this reading reaches the largest new class of unauthorized use nearly in full; if not, a substantial domain escapes it.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(ai_training_market_substitution, empirical, 'Whether the largest emerging use class falls inside or outside the narrow reading.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(fair_use_statutory_exception__narrow_defense_reading, 0, 50).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(fair_tr_t0, fair_use_statutory_exception__narrow_defense_reading, theater_ratio, 0, 0.24).
narrative_ontology:measurement(fair_tr_t10, fair_use_statutory_exception__narrow_defense_reading, theater_ratio, 10, 0.27).
narrative_ontology:measurement(fair_tr_t20, fair_use_statutory_exception__narrow_defense_reading, theater_ratio, 20, 0.3).
narrative_ontology:measurement(fair_tr_t30, fair_use_statutory_exception__narrow_defense_reading, theater_ratio, 30, 0.34).
narrative_ontology:measurement(fair_tr_t40, fair_use_statutory_exception__narrow_defense_reading, theater_ratio, 40, 0.37).
narrative_ontology:measurement(fair_tr_t50, fair_use_statutory_exception__narrow_defense_reading, theater_ratio, 50, 0.4).

% Extraction over time
narrative_ontology:measurement(fair_be_t0, fair_use_statutory_exception__narrow_defense_reading, base_extractiveness, 0, 0.5).
narrative_ontology:measurement(fair_be_t10, fair_use_statutory_exception__narrow_defense_reading, base_extractiveness, 10, 0.54).
narrative_ontology:measurement(fair_be_t20, fair_use_statutory_exception__narrow_defense_reading, base_extractiveness, 20, 0.58).
narrative_ontology:measurement(fair_be_t30, fair_use_statutory_exception__narrow_defense_reading, base_extractiveness, 30, 0.63).
narrative_ontology:measurement(fair_be_t40, fair_use_statutory_exception__narrow_defense_reading, base_extractiveness, 40, 0.67).
narrative_ontology:measurement(fair_be_t50, fair_use_statutory_exception__narrow_defense_reading, base_extractiveness, 50, 0.7).

% Suppression requirement over time
narrative_ontology:measurement(fair_su_t0, fair_use_statutory_exception__narrow_defense_reading, suppression_requirement, 0, 0.45).
narrative_ontology:measurement(fair_su_t10, fair_use_statutory_exception__narrow_defense_reading, suppression_requirement, 10, 0.52).
narrative_ontology:measurement(fair_su_t20, fair_use_statutory_exception__narrow_defense_reading, suppression_requirement, 20, 0.58).
narrative_ontology:measurement(fair_su_t30, fair_use_statutory_exception__narrow_defense_reading, suppression_requirement, 30, 0.65).
narrative_ontology:measurement(fair_su_t40, fair_use_statutory_exception__narrow_defense_reading, suppression_requirement, 40, 0.7).
narrative_ontology:measurement(fair_su_t50, fair_use_statutory_exception__narrow_defense_reading, suppression_requirement, 50, 0.72).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(fair_use_statutory_exception__narrow_defense_reading, resource_allocation).
narrative_ontology:affects_constraint(fair_use_statutory_exception__narrow_defense_reading, transformative_right_reading).
narrative_ontology:affects_constraint(fair_use_statutory_exception__narrow_defense_reading, market_licensing_reading).

% DUAL FORMULATION NOTE:
% This constraint is one reading of the fair_use_statutory_exception kernel. The narrow-defense reading treats fair use as an affirmative defense with the burden on the user and market substitution as the controlling inquiry. The transformative_right_reading treats fair use as an engine of cultural production and shifts the lead inquiry to transformativeness; the market_licensing_reading collapses the defense into cases where no license market exists. All three share one statutory referent but produce different Îµ for unauthorized uses, so they are authored as separate constraints per the Îµ-invariance principle.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
