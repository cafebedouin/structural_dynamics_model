% ============================================================================
% CONSTRAINT STORY: licensing_statute_mandate__graduated_access_filter
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_licensing_statute_mandate__graduated_access_filter, []).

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
 *   constraint_id: licensing_statute_mandate__graduated_access_filter
 *   human_readable: Statutory Credential Mandate as Graduated Access Filter
 *   domain: labor_economics/regulatory_policy/public_administration
 *
 * SUMMARY:
 *   Statutory credential requirements condition the legal right to work in a
 *   field on completing a state-defined training pathway, passing
 *   examinations, paying fees, and clearing background review. The mandate is
 *   written as a competence standard; its operation is a set of graduated
 *   gates whose costs fall unevenly on entrants according to what resources
 *   they already hold, so that the credential marks a class position as much
 *   as a skill level. The credentialed practitioner and the training
 *   institution that sells the required coursework both collect from the
 *   arrangement, while the entrant with no savings, the immigrant whose
 *   training is not recognized, and the applicant with a record absorb its
 *   costs. This story treats the arrangement as one persistent constraint and
 *   models the filtering structure that sustains it.
 *
 * KEY AGENTS:
 *   - state_legislature: agenda setter (institutional/arbitrage) â enacts and can repeal the mandate
 *   - state_licensing_board: agenda setter (institutional/constrained) â administers requirements from inside the licensed field
 *   - licensed_incumbent_practitioners: primary beneficiary (organized/mobile) â collect the restricted-entry wage premium
 *   - accredited_training_programs: beneficiary (institutional/mobile) â collect mandated tuition
 *   - low_income_aspiring_entrants: primary target (powerless/constrained) â bear tuition, fees, and unpaid hours
 *   - immigrant_trained_practitioners: target (moderate/constrained) â bear non-recognition of prior training
 *   - justice_impacted_applicants: target (powerless/trapped) â bear record-based bars with no affordable appeal
 *   - unlicensed_informal_workers: excluded (powerless/trapped) â treated as the offense rather than a party
 *   - regulated_service_consumers: beneficiary/payer (moderate/constrained) â receive a signal, pay prices and thinner supply
 *   - regulatory_reform_commission: analytical observer (institutional/analytical) â reviews aims against outcomes
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(licensing_statute_mandate__graduated_access_filter, 0.74).
domain_priors:suppression_score(licensing_statute_mandate__graduated_access_filter, 0.7).
domain_priors:theater_ratio(licensing_statute_mandate__graduated_access_filter, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(licensing_statute_mandate__graduated_access_filter, extractiveness, 0.74).
narrative_ontology:constraint_metric(licensing_statute_mandate__graduated_access_filter, suppression_requirement, 0.7).
narrative_ontology:constraint_metric(licensing_statute_mandate__graduated_access_filter, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(licensing_statute_mandate__graduated_access_filter, accessibility_collapse, 0.63).
narrative_ontology:constraint_metric(licensing_statute_mandate__graduated_access_filter, resistance, 0.44).

% --- Constraint claim ---
narrative_ontology:constraint_claim(licensing_statute_mandate__graduated_access_filter, snare).
narrative_ontology:human_readable(licensing_statute_mandate__graduated_access_filter, "Statutory Credential Mandate as Graduated Access Filter").
narrative_ontology:topic_domain(licensing_statute_mandate__graduated_access_filter, "labor_economics/regulatory_policy/public_administration").

domain_priors:requires_active_enforcement(licensing_statute_mandate__graduated_access_filter).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(licensing_statute_mandate__graduated_access_filter, 'b0e0c6d0-81a0-4a2c-93f6-a603d386fe9f').
narrative_ontology:cs_kernel_codification('b0e0c6d0-81a0-4a2c-93f6-a603d386fe9f', fixed_text).
narrative_ontology:cs_authority_grounding('b0e0c6d0-81a0-4a2c-93f6-a603d386fe9f', extraction).
narrative_ontology:cs_interpretation_layer_present('b0e0c6d0-81a0-4a2c-93f6-a603d386fe9f').
narrative_ontology:cs_reading_relation('b0e0c6d0-81a0-4a2c-93f6-a603d386fe9f', licensing_statute_mandate__public_safety_coordination, influences).
narrative_ontology:cs_reading_relation('b0e0c6d0-81a0-4a2c-93f6-a603d386fe9f', licensing_statute_mandate__rent_seeking_suppression, coexists_with).
narrative_ontology:cs_axiom('b0e0c6d0-81a0-4a2c-93f6-a603d386fe9f', foundational, barrier_incidence_tracks_prior_resources).
narrative_ontology:cs_axiom_status(barrier_incidence_tracks_prior_resources, holdable).
narrative_ontology:cs_axiom_grounding('b0e0c6d0-81a0-4a2c-93f6-a603d386fe9f', barrier_incidence_tracks_prior_resources, empirically_contingent).
narrative_ontology:cs_axiom('b0e0c6d0-81a0-4a2c-93f6-a603d386fe9f', secondary, credential_tiers_map_to_class_tiers).
narrative_ontology:cs_axiom_status(credential_tiers_map_to_class_tiers, holdable).
narrative_ontology:cs_axiom_grounding('b0e0c6d0-81a0-4a2c-93f6-a603d386fe9f', credential_tiers_map_to_class_tiers, empirically_contingent).
narrative_ontology:cs_created_at('b0e0c6d0-81a0-4a2c-93f6-a603d386fe9f', '').
narrative_ontology:cs_kernel_id(licensing_statute_mandate__graduated_access_filter, licensing_statute_mandate).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(licensing_statute_mandate__graduated_access_filter, licensed_incumbent_practitioners).
narrative_ontology:constraint_beneficiary(licensing_statute_mandate__graduated_access_filter, accredited_training_programs).
narrative_ontology:constraint_victim(licensing_statute_mandate__graduated_access_filter, low_income_aspiring_entrants).
narrative_ontology:constraint_victim(licensing_statute_mandate__graduated_access_filter, immigrant_trained_practitioners).
narrative_ontology:constraint_victim(licensing_statute_mandate__graduated_access_filter, justice_impacted_applicants).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(licensing_statute_mandate__graduated_access_filter, regulated_service_consumers).
narrative_ontology:constraint_victim(licensing_statute_mandate__graduated_access_filter, regulated_service_consumers).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Enacts the credentialing statute, delegates scope-of-practice definitions to a board, and can amend or repeal the mandate at will. Members hear from licensed practitioners and their associations on every relevant bill and hear almost nothing from people who never made it into the field. The legislature bears no direct cost of the current rules and has wide latitude to change them, which is why its inaction is itself a choice.
narrative_ontology:constraint_stakeholder(licensing_statute_mandate__graduated_access_filter, state_legislature, agenda_setter,
    institutional, generational, arbitrage, national).

% Administers the statute: sets examination and experience requirements, reviews applications, investigates unlicensed practice, and disciplines licensees. Seats are typically filled by practicing members of the licensed field, and operating revenue comes from application and renewal fees. Its discretion is real but bounded by statutory text and by the professional community from which its members are drawn and to which they return.
narrative_ontology:constraint_stakeholder(licensing_statute_mandate__graduated_access_filter, state_licensing_board, agenda_setter,
    institutional, generational, constrained, national).

% Hold the credential and with it the legal right to practice. Restricted entry raises the wage they can command and shields them from price competition from uncredentialed workers. Their credential travels through reciprocity agreements, they are represented by trade associations that testify on every bill, and many of them sit on the boards that write the rules they benefit from.
narrative_ontology:constraint_stakeholder(licensing_statute_mandate__graduated_access_filter, licensed_incumbent_practitioners, beneficiary,
    organized, biographical, mobile, national).

% Deliver the required pre-licensure coursework and approved continuing education. Because the curriculum is mandated by statute or board rule, every entrant must pass through them and pay tuition. Accreditation gives them a protected position, and they lobby for higher hour and degree requirements, which expand their market share of the entry pathway.
narrative_ontology:constraint_stakeholder(licensing_statute_mandate__graduated_access_filter, accredited_training_programs, beneficiary,
    institutional, generational, mobile, national).

% Want to work in the field but must first pay tuition, examination fees, and often work unpaid supervised hours before earning anything. They have no savings buffer, no relative who already holds the credential, and no seat at the board. Quitting means abandoning the plan after sunk costs; continuing means debt and years of delayed income, and many drop out along the way without ever being counted as denied.
narrative_ontology:constraint_stakeholder(licensing_statute_mandate__graduated_access_filter, low_income_aspiring_entrants, payer,
    powerless, biographical, constrained, local).

% Already trained and often experienced in their home country, but their credentials are not recognized without re-education, re-examination, or language requirements only loosely tied to the work they would do. They can pay for a long requalification path, take work below their training, or leave the field. They have professional networks abroad and few in the domestic licensing conversation.
narrative_ontology:constraint_stakeholder(licensing_statute_mandate__graduated_access_filter, immigrant_trained_practitioners, payer,
    moderate, biographical, constrained, national).

% Record-based good-character provisions let a board deny a license for convictions often unrelated to the work. They carry the cost of the denial without an appeal path most can afford, and the conviction does not expire from the file. They are rarely seated in rulemaking; their objection is voiced, if at all, by legal aid attorneys rather than by them.
narrative_ontology:constraint_stakeholder(licensing_statute_mandate__graduated_access_filter, justice_impacted_applicants, payer,
    powerless, biographical, trapped, national).
narrative_ontology:stakeholder_secondary_role(licensing_statute_mandate__graduated_access_filter, justice_impacted_applicants, excluded).

% Work in the margins of the same trade, in domestic care, informal construction, or street commerce, where the credentialed market does not reach them and the statute treats their work as a violation whenever it overlaps. They could describe what the practice actually requires, but enforcement proceedings and board hearings treat them as the offense rather than as witnesses.
narrative_ontology:constraint_stakeholder(licensing_statute_mandate__graduated_access_filter, unlicensed_informal_workers, excluded,
    powerless, immediate, trapped, local).

% Receive an assurance, however indirect, that the person serving them met some threshold, and rely on the license as a cheap signal where they cannot judge competence themselves. They also pay higher prices and face thinner supply where entry is hardest, and that burden falls most heavily on low-income and rural customers who have the fewest substitutes.
narrative_ontology:constraint_stakeholder(licensing_statute_mandate__graduated_access_filter, regulated_service_consumers, beneficiary,
    moderate, biographical, constrained, regional).
narrative_ontology:stakeholder_secondary_role(licensing_statute_mandate__graduated_access_filter, regulated_service_consumers, payer).

% Reviews whether licensing statutes achieve their stated aims, compares scope of practice across jurisdictions, and recommends sunsets, fee waivers, or universal recognition. It hears from every seat, though the seats do not arrive with equal resources, and it can propose changes that the legislature then either ignores or adopts.
narrative_ontology:constraint_stakeholder(licensing_statute_mandate__graduated_access_filter, regulatory_reform_commission, observer,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(licensing_statute_mandate__graduated_access_filter, licensed_incumbent_practitioners).
narrative_ontology:fixing_cost_class(licensing_statute_mandate__graduated_access_filter, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Establishes one legible entry standard for a field whose quality a customer cannot easily judge in advance: a single examination, a defined scope of practice, and a disciplinary channel, instead of per-transaction verification of competence by each buyer.
% TRANSFER_FUNCTION: Moves entry rights, wage levels, and status from uncredentialed workers to credentialed practitioners and the training institutions that supply the credential, and moves fees from applicants to boards, examiners, and schools.
% ABSENT_VOICES: The people the statute most shapes are the ones who never cleared the tuition, the examination, or the background check, and they are the least present in board and legislative proceedings: low-income entrants who dropped out, immigrant-trained practitioners without domestic networks, justice-impacted applicants, and informal workers whose work is treated as an offense. Their objections are usually voiced second-hand by legal aid, worker centers, and academic researchers, if at all.
% DISAPPEARANCE_RATIONALE: If the credential requirement vanished overnight, incumbents would face immediate price competition and the credential wage premium would compress; training programs would lose a mandated revenue stream; consumers would lose a cheap signal and gain access; boards, examination infrastructure, and unlicensed-practice enforcement would have nothing to administer. The arrangement is not a natural fact, so its removal reorganizes the labor market, the education sector, and the regulatory apparatus at once.
% FOUNDING_PROBLEM: Occupational practice with no entry standard at all leaves customers unable to distinguish a competent practitioner from an incompetent one, and leaves entry to whoever a guild, a family, or a patron admits.
% FOUNDING_PROBLEM_CORROBORATION: The safety rationale is attested by boards, incumbents, and training providers, all of whom sit inside the benefiting set and therefore cannot corroborate it independently. Outside that set, independent labor economists using cross-state comparisons and service-outcome data attest that the competence problem is real but that the measured wage premiums and the wide cross-state variance in requirements are not explained by competence differences; reform commission reviews, immigrant credential coalitions, and legal aid attorneys for justice-impacted applicants attest that the barriers fall unevenly by class and prior resources. No one outside the benefiting parties attests that the current barrier structure is the minimum necessary to address the founding problem.
narrative_ontology:disappearance_verdict(licensing_statute_mandate__graduated_access_filter, world_rearranges).
narrative_ontology:founding_problem_status(licensing_statute_mandate__graduated_access_filter, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(licensing_statute_mandate__graduated_access_filter, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(licensing_statute_mandate__graduated_access_filter, 'none', 1).
narrative_ontology:epsilon_provenance(licensing_statute_mandate__graduated_access_filter, 0.74, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(licensing_statute_mandate__graduated_access_filter_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(licensing_statute_mandate__graduated_access_filter, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(licensing_statute_mandate__graduated_access_filter_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is high (0.74) because the transfer is not a one-time fee but a standing restriction on who may earn in the field, supporting a wage premium the uncredentialed cannot reach. Suppression is 0.70, slightly below extractiveness, because most of the force is structural rather than dramatic: denial of the legal right to work, board investigation of unlicensed practice, and the fact that the cheapest exit for a failing entrant is to leave the field rather than contest. Theater is 0.42: the competence function is genuinely instantiated (examinations exist, discipline occurs) but a growing share of board activity is application processing, fee collection, and enforcement against unlicensed work rather than quality assurance. Accessibility collapse is 0.63: alternatives exist (interstate reciprocity, adjacent occupations, unlicensed margins) but each is costly and none restores the entrant's position. Resistance is 0.44: there is real pushback from reform commissions, immigrant advocates, and second-chance campaigns, but it is not mass resistance because the excluded are fragmented and many have already left. The measurement series is monotone rather than cyclical: requirement layers accumulate (degree, hours, examination, continuing education, background review) and are rarely removed once added, so all three tracked metrics share one six-point grid across the interval. The identity_coordination type is declared because the credential is a membership token, not because professional identity justifies the extraction; the floor is left at its default.
 *
 * PERSPECTIVAL GAP:
 *   From the board and incumbent seat the arrangement reads as a professional standard with real obligations attached: examinations to maintain, discipline to administer, a field whose reputation depends on what the credential means. From the entrant's seat the same arrangement reads as a sequence of tolls, each affordable only if the previous one was, and the credential appears as a gate rather than a guarantee. From the training provider's seat it is a guaranteed market. From the consumer's seat it is a cheap proxy for quality that also thins out supply. The engine computes each seat's classification from the structural data; this divergence is expected and is the point of the story.
 *
 * DIRECTIONALITY LOGIC:
 *   The licensed incumbents and the accredited training programs are the declared beneficiaries: the first collect the restricted-entry wage premium, the second collect mandated tuition. Both hold portable, transferable positions and therefore sit near the beneficiary end of d. The three victim groups are target seats: they pay fees and forgo wages, and they cannot carry their position anywhere else, so their d sits near the target end, with justice-impacted applicants nearest full-target because a record-based bar is not something they can work off by working harder. Consumers sit near symmetric: they receive a genuine signal and pay higher prices and thinner supply. Informal workers are outside the coordination entirely: their work is the object of enforcement rather than a seat in the arrangement.
 *
 * MANDATROPHY ANALYSIS:
 *   The arrangement's mandate is competence assurance for a field. Whether that mandate still matches the function is exactly the contest this reading enters: boards still examine and discipline, so the function is not purely theatrical, but the graduated cost structure means the barrier does more sorting than its justification admits. Classifying the arrangement as a graduated filter avoids two errors in opposite directions: calling it a cartel would miss that entry standards coordinate something real for consumers, while calling it a safety measure would miss that the incidence falls on those least able to pay it. The wage-premium-incidence omega is what would resolve whether the surplus is concentrated (capture) or dissipated (waste).
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_commitment,
    'Which reading of the licensing kernel does this constraint instantiate, and what would a sibling reading change structurally?',
    'Compare this file''s authored structure against the sibling readings of the same kernel: the elements that differ are the beneficiary composition (credentialed class and training providers here), the mechanism attributed to the barrier (class-sorted incidence rather than competence verification or incumbent surplus capture), and the victim set (workers lacking credential-acquisition resources).',
    'If barrier-incidence evidence dissolves, this reading collapses toward a sibling; if it holds, the graduated filter is a structurally distinct constraint with its own epsilon.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_commitment, conceptual, 'This is the graduated_access_filter reading of the licensing_statute_mandate kernel; sibling readings are public_safety_coordination and rent_seeking_suppression.').

omega_variable(
    safety_versus_sorting_attribution,
    'Is the marginal barrier set by class-correlated costs (tuition, unpaid hours, examination and background fees) or by a genuine competence threshold?',
    'Conditional pass and completion analysis by income stratum, comparing entrants with similar examination performance but different capacity to absorb unpaid hours and fees.',
    'If completion gaps are driven by resources rather than competence, this reading is supported and extraction is class-concentrated; if not, the competence justification gains support and the measured extraction should be attributed elsewhere.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(safety_versus_sorting_attribution, empirical, 'Whether the barriers sort by class and prior resources or by competence.').

omega_variable(
    credential_signal_validity,
    'Does holding the license actually predict service quality for the consumer, or does it certify only that a training pathway was completed?',
    'Outcome studies comparing complaint, injury, or satisfaction rates between licensed and unlicensed providers of the same service across jurisdictions with different scope of practice.',
    'Weak signal validity would raise the extraction attributable to the mandate''s informational justification; strong validity would lower it.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(credential_signal_validity, empirical, 'Whether the credential carries competence information or only completion information.').

omega_variable(
    wage_premium_incidence,
    'How much of the entry restriction''s surplus accrues to incumbents versus being dissipated into training costs, examination fees, and board administration?',
    'Decomposition of the credential wage premium against tuition, examination, and continuing-education outlays plus board fee revenue across jurisdictions of differing requirement stringency.',
    'High incumbent incidence supports a capture characterization; high dissipation supports a wasteful-but-diffuse characterization in which nobody captures much and everyone pays.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(wage_premium_incidence, empirical, 'Where the restricted-entry surplus actually lands.').

omega_variable(
    victim_coalition_prospects,
    'Can the excluded entrant groups form an effective coalition against the mandate, or do their interests diverge enough to keep them apart?',
    'Track whether universal-recognition, fee-waiver, and second-chance licensing reforms pass as a package or separately, and whether the affected groups testify together or in competition.',
    'If a coalition is viable, the suppression estimate is overstated and reform is cheaper than the metric implies; if not, the graduated filter persists on the fragmentation of the people it excludes.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(victim_coalition_prospects, empirical, 'Whether the excluded groups can act together.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(licensing_statute_mandate__graduated_access_filter, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(lice_tr_t0, licensing_statute_mandate__graduated_access_filter, theater_ratio, 0, 0.2).
narrative_ontology:measurement(lice_tr_t6, licensing_statute_mandate__graduated_access_filter, theater_ratio, 6, 0.25).
narrative_ontology:measurement(lice_tr_t12, licensing_statute_mandate__graduated_access_filter, theater_ratio, 12, 0.29).
narrative_ontology:measurement(lice_tr_t18, licensing_statute_mandate__graduated_access_filter, theater_ratio, 18, 0.34).
narrative_ontology:measurement(lice_tr_t24, licensing_statute_mandate__graduated_access_filter, theater_ratio, 24, 0.38).
narrative_ontology:measurement(lice_tr_t30, licensing_statute_mandate__graduated_access_filter, theater_ratio, 30, 0.42).

% Extraction over time
narrative_ontology:measurement(lice_be_t0, licensing_statute_mandate__graduated_access_filter, base_extractiveness, 0, 0.5).
narrative_ontology:measurement(lice_be_t6, licensing_statute_mandate__graduated_access_filter, base_extractiveness, 6, 0.57).
narrative_ontology:measurement(lice_be_t12, licensing_statute_mandate__graduated_access_filter, base_extractiveness, 12, 0.63).
narrative_ontology:measurement(lice_be_t18, licensing_statute_mandate__graduated_access_filter, base_extractiveness, 18, 0.68).
narrative_ontology:measurement(lice_be_t24, licensing_statute_mandate__graduated_access_filter, base_extractiveness, 24, 0.72).
narrative_ontology:measurement(lice_be_t30, licensing_statute_mandate__graduated_access_filter, base_extractiveness, 30, 0.74).

% Suppression requirement over time
narrative_ontology:measurement(lice_su_t0, licensing_statute_mandate__graduated_access_filter, suppression_requirement, 0, 0.46).
narrative_ontology:measurement(lice_su_t6, licensing_statute_mandate__graduated_access_filter, suppression_requirement, 6, 0.52).
narrative_ontology:measurement(lice_su_t12, licensing_statute_mandate__graduated_access_filter, suppression_requirement, 12, 0.57).
narrative_ontology:measurement(lice_su_t18, licensing_statute_mandate__graduated_access_filter, suppression_requirement, 18, 0.62).
narrative_ontology:measurement(lice_su_t24, licensing_statute_mandate__graduated_access_filter, suppression_requirement, 24, 0.66).
narrative_ontology:measurement(lice_su_t30, licensing_statute_mandate__graduated_access_filter, suppression_requirement, 30, 0.7).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(licensing_statute_mandate__graduated_access_filter, identity_coordination).
narrative_ontology:affects_constraint(licensing_statute_mandate__graduated_access_filter, licensing_statute_mandate__public_safety_coordination).
narrative_ontology:affects_constraint(licensing_statute_mandate__graduated_access_filter, licensing_statute_mandate__rent_seeking_suppression).

% DUAL FORMULATION NOTE:
% Constraint family for the licensing_statute_mandate kernel: the same statutory text read three ways. The readings share a kernel and a referent but not an epsilon, because each measures extraction against a different function (competence protection, incumbent surplus, class-sorted barrier incidence). They are separate stories because the measured constraint differs, not because the text differs. This file is the graduated_access_filter member.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
