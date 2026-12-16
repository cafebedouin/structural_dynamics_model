% ============================================================================
% CONSTRAINT STORY: us_constitution_interpretive__popular_constitutionalism_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_us_constitution_interpretive__popular_constitutionalism_reading, []).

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
 *   constraint_id: us_constitution_interpretive__popular_constitutionalism_reading
 *   human_readable: Popular Constitutionalism: Constitutional Meaning Made Through Democratic Contestation
 *   domain: legal/political/constitutional_interpretation
 *
 * SUMMARY:
 *   The meaning of the United States Constitution is conventionally settled
 *   by the Supreme Court, but the popular-constitutionalist reading holds
 *   that meaning is actually produced by political contestation and that
 *   courts ratify, narrow, or resist settlements movements and legislatures
 *   have already made. On this reading the standing arrangement under contest
 *   is judicial interpretive supremacy: the claim that the Court has the
 *   final word. Assessed from this reading's seat, that arrangement is a
 *   tangled rope. It performs a real coordination function, settling what the
 *   fundamental law requires so other actors can act, and it extracts through
 *   the same structure: interpretive authority and credit for constitutional
 *   change flow to the judiciary and its professional apparatus while the
 *   movements that produced the change bear its costs. The reading does not
 *   deny courts a role; it denies them a monopoly.
 *
 * KEY AGENTS:
 *   - Supreme Court: agenda-setter and beneficiary (institutional/constrained) â administers the finality claim and collects interpretive authority
 *   - Constitutional litigation bar: beneficiary (organized/mobile) â monetizes the interpretive monopoly
 *   - Counter-majoritarian protection claimants: beneficiary and secondary payer (moderate/constrained) â protected by the arrangement, exposed by the alternative
 *   - Popular movements: payer (organized/constrained) â produce constitutional change, bear its costs, lose its credit
 *   - Congressional majorities: payer and secondary agenda-setter (organized/constrained) â enact settlements, then have them subordinated
 *   - Settlement-reliant parties: beneficiary (organized/constrained) â collect finality and predictability
 *   - Constitutional law academy: analytical observer (analytical/analytical) â supplies the competing accounts
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(us_constitution_interpretive__popular_constitutionalism_reading, 0.62).
domain_priors:suppression_score(us_constitution_interpretive__popular_constitutionalism_reading, 0.68).
domain_priors:theater_ratio(us_constitution_interpretive__popular_constitutionalism_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(us_constitution_interpretive__popular_constitutionalism_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(us_constitution_interpretive__popular_constitutionalism_reading, suppression_requirement, 0.68).
narrative_ontology:constraint_metric(us_constitution_interpretive__popular_constitutionalism_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(us_constitution_interpretive__popular_constitutionalism_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(us_constitution_interpretive__popular_constitutionalism_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(us_constitution_interpretive__popular_constitutionalism_reading, tangled_rope).
narrative_ontology:human_readable(us_constitution_interpretive__popular_constitutionalism_reading, "Popular Constitutionalism: Constitutional Meaning Made Through Democratic Contestation").
narrative_ontology:topic_domain(us_constitution_interpretive__popular_constitutionalism_reading, "legal/political/constitutional_interpretation").

domain_priors:requires_active_enforcement(us_constitution_interpretive__popular_constitutionalism_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(us_constitution_interpretive__popular_constitutionalism_reading, 'be1a67a8-624c-4644-9fc6-68dd4bfb84bc').
narrative_ontology:cs_kernel_codification('be1a67a8-624c-4644-9fc6-68dd4bfb84bc', fixed_text).
narrative_ontology:cs_authority_grounding('be1a67a8-624c-4644-9fc6-68dd4bfb84bc', distributed).
narrative_ontology:cs_reading_relation('be1a67a8-624c-4644-9fc6-68dd4bfb84bc', us_constitution_interpretive__originalist_reading, coexists_with).
narrative_ontology:cs_reading_relation('be1a67a8-624c-4644-9fc6-68dd4bfb84bc', us_constitution_interpretive__living_constitution_reading, influences).
narrative_ontology:cs_axiom('be1a67a8-624c-4644-9fc6-68dd4bfb84bc', foundational, constitutional_meaning_emerges_from_popular_contestation).
narrative_ontology:cs_axiom_status(constitutional_meaning_emerges_from_popular_contestation, holdable).
narrative_ontology:cs_axiom_grounding('be1a67a8-624c-4644-9fc6-68dd4bfb84bc', constitutional_meaning_emerges_from_popular_contestation, empirically_contingent).
narrative_ontology:cs_axiom('be1a67a8-624c-4644-9fc6-68dd4bfb84bc', foundational, popular_sovereignty_grounds_interpretive_authority).
narrative_ontology:cs_axiom_status(popular_sovereignty_grounds_interpretive_authority, holdable).
narrative_ontology:cs_axiom_grounding('be1a67a8-624c-4644-9fc6-68dd4bfb84bc', popular_sovereignty_grounds_interpretive_authority, deontological).
narrative_ontology:cs_reference_frame('be1a67a8-624c-4644-9fc6-68dd4bfb84bc', popular_sovereignty_framework).
narrative_ontology:cs_drift_state('be1a67a8-624c-4644-9fc6-68dd4bfb84bc', contemporary_judicial_supremacy_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('be1a67a8-624c-4644-9fc6-68dd4bfb84bc', '').
narrative_ontology:cs_kernel_id(us_constitution_interpretive__popular_constitutionalism_reading, us_constitution_interpretive).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(us_constitution_interpretive__popular_constitutionalism_reading, supreme_court).
narrative_ontology:constraint_beneficiary(us_constitution_interpretive__popular_constitutionalism_reading, constitutional_litigation_bar).
narrative_ontology:constraint_beneficiary(us_constitution_interpretive__popular_constitutionalism_reading, counter_majoritarian_protection_claimants).
narrative_ontology:constraint_beneficiary(us_constitution_interpretive__popular_constitutionalism_reading, settlement_reliant_parties).
narrative_ontology:constraint_victim(us_constitution_interpretive__popular_constitutionalism_reading, popular_movements).
narrative_ontology:constraint_victim(us_constitution_interpretive__popular_constitutionalism_reading, congressional_majorities).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(us_constitution_interpretive__popular_constitutionalism_reading, counter_majoritarian_protection_claimants).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Claims the final word on what the Constitution means and administers the machinery that makes the claim stick: it selects which disputes it hears, sets the doctrinal categories in which constitutional arguments must be phrased, and issues opinions whose authority other branches are expected to treat as conclusive. It collects interpretive authority, professional deference, and credit for settlements it ratifies. Its exit is constrained: it cannot renounce the finality claim without dissolving the institution's central function, though individual justices can dissent or narrow the claim.
narrative_ontology:constraint_stakeholder(us_constitution_interpretive__popular_constitutionalism_reading, supreme_court, agenda_setter,
    institutional, civilizational, constrained, national).
narrative_ontology:stakeholder_secondary_role(us_constitution_interpretive__popular_constitutionalism_reading, supreme_court, beneficiary).

% Lawyers, firms, law schools, and clerks who translate political disputes into justiciable claims and are paid in fees, prestige, and institutional position for doing so. Every constitutional question routed to courts rather than to legislatures creates demand for their expertise. They move freely between the bar, the academy, and government service.
narrative_ontology:constraint_stakeholder(us_constitution_interpretive__popular_constitutionalism_reading, constitutional_litigation_bar, beneficiary,
    organized, biographical, mobile, national).

% Minority religious, ethnic, and ideological groups that have won protection from majoritarian action through judicial review and would lose that backstop if interpretive authority were dispersed to legislative majorities and popular movements. They collect protection as the arrangement stands, but the protection is conditional on the court's composition, arrives late or not at all, and is revocable by the same institution that granted it. Under the popular-constitutionalist alternative their position shifts from protected party to exposed party.
narrative_ontology:constraint_stakeholder(us_constitution_interpretive__popular_constitutionalism_reading, counter_majoritarian_protection_claimants, beneficiary,
    moderate, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(us_constitution_interpretive__popular_constitutionalism_reading, counter_majoritarian_protection_claimants, payer).

% Abolitionists, suffragists, labor organizers, civil rights campaigns, and contemporary movements on left and right that produce constitutional change through decades of contestation. They bear mobilization, defeat, imprisonment, and delay, then see their settlements ratified, narrowed, or credited to courts. Their exit is constrained: refusing to engage forfeits the only mechanism for converting claims into law, while engaging costs them control of the outcome.
narrative_ontology:constraint_stakeholder(us_constitution_interpretive__popular_constitutionalism_reading, popular_movements, payer,
    organized, generational, constrained, national).

% Legislative coalitions that enact constitutional settlements (Reconstruction statutes, the New Deal, the civil rights acts) and are then subject to judicial invalidation or narrowing. They also hand hard constitutional decisions to courts instead of resolving them, and can threaten jurisdiction-stripping or court reform. They bear the cost of having their constitutional judgments subordinated, while setting the agenda within which courts work.
narrative_ontology:constraint_stakeholder(us_constitution_interpretive__popular_constitutionalism_reading, congressional_majorities, payer,
    organized, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(us_constitution_interpretive__popular_constitutionalism_reading, congressional_majorities, agenda_setter).

% Commercial actors, property holders, states, and rights holders who plan around settled constitutional doctrine. They collect finality and predictability from the arrangement and would bear the cost of a more contestatory regime in which constitutional rules could shift with movement politics. They have no independent mechanism for producing settlement if the courts' authority weakened.
narrative_ontology:constraint_stakeholder(us_constitution_interpretive__popular_constitutionalism_reading, settlement_reliant_parties, beneficiary,
    organized, biographical, constrained, national).

% Historians, political scientists, and legal theorists who reconstruct how constitutional meaning has actually been produced and who neither administer nor bear the arrangement's costs directly. They supply the competing accounts (popular constitutionalism, judicial supremacy, departmentalism) on which the other seats draw for legitimacy.
narrative_ontology:constraint_stakeholder(us_constitution_interpretive__popular_constitutionalism_reading, constitutional_law_academy, observer,
    analytical, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(us_constitution_interpretive__popular_constitutionalism_reading, supreme_court).
narrative_ontology:fixing_cost_class(us_constitution_interpretive__popular_constitutionalism_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Produces a single authoritative meaning for the fundamental law so that legislatures, executives, states, citizens, and courts can coordinate on what the rules are: it settles disputes, publishes reasons, and gives constitutional settlements a durable textual anchor.
% TRANSFER_FUNCTION: Moves interpretive authority, and the legitimacy and credit that come with it, from mobilized publics and legislatures to the judiciary and its professional apparatus; in the other direction it moves the Court's ratification to the movements whose contestation produced the change.
% ABSENT_VOICES: Mobilized publics whose claims never become justiciable (standing, political question, mootness); future generations bound by settlements they had no part in; and, under the reading's alternative, the minorities who would lose counter-majoritarian protection. The first two are literally absent from the courtroom; the third appears there only as a hypothetical invoked by the seats that benefit from the arrangement.
% DISAPPEARANCE_RATIONALE: If judicial finality over constitutional meaning vanished overnight, every interpretive dispute would relocate at once to Congress, the executive, states, parties, and streets; statutes and executive actions would take on constitutional force without a settling device, and the bar's expertise would lose its market. Something would still coordinate meaning, but it would not be this arrangement. Whether the rearrangement is better or worse is exactly what the readings contest.
% FOUNDING_PROBLEM: How a polity binds itself to a durable fundamental law without an hereditary sovereign: a written constitution must be readable when its authors are dead and must outrank ordinary legislation, which requires some authoritative reader for the inevitable disputes.
% FOUNDING_PROBLEM_CORROBORATION: The Court and its defenders attest the problem is live, pointing to constitutional crises in systems without an authoritative reader. Popular-constitutionalist historians and political scientists attest that settlement is done by political contestation and that judicial supremacy is a post-Marbury accretion rather than a solution to the founding problem. Comparative evidence from legislative-supremacy systems (the United Kingdom) attests that settling is achievable without judicial finality over primary legislation. No party independent of the beneficiaries attests that the judicial monopoly is the only solution.
narrative_ontology:disappearance_verdict(us_constitution_interpretive__popular_constitutionalism_reading, world_rearranges).
narrative_ontology:founding_problem_status(us_constitution_interpretive__popular_constitutionalism_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(us_constitution_interpretive__popular_constitutionalism_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(us_constitution_interpretive__popular_constitutionalism_reading, 'none', 1).
narrative_ontology:epsilon_provenance(us_constitution_interpretive__popular_constitutionalism_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(us_constitution_interpretive__popular_constitutionalism_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(us_constitution_interpretive__popular_constitutionalism_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(us_constitution_interpretive__popular_constitutionalism_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.62 because the finality claim takes interpretive agency from actors who produced the constitutional change: the transfer is substantial but not total, since movement claims are often eventually ratified. Suppression is 0.68, higher than extraction, because the arrangement persists through doctrines that close the courthouse door to popular claims (standing, political question, justiciability, finality of judgments, stare decisis) rather than through the consent of the governed. Theater is 0.42: the opinion form presents political settlements as deduction from neutral principles, yet the reasoning is not purely performative, since courts sometimes resist and sometimes lead. Accessibility collapse is 0.50: alternatives are live and practiced (state constitutions, legislative supremacy elsewhere, departmentalist assertion) but institutionally costly to reach. Resistance is 0.55: court-curbing threats, jurisdiction-stripping proposals, defiance, and movement pressure recur across the whole interval. All three temporal series share one grid of six historically anchored time points (founding, Marbury, Reconstruction, the New Deal crisis, Cooper v. Aaron, contemporary), so no metric's end-state value is substituted into an earlier point and no type transition can be dated early by grid misalignment.
 *
 * PERSPECTIVAL GAP:
 *   From the Court's seat the arrangement is coordination it built and maintains: someone must say what the law is, and the alternative is factional chaos. From the movement seat the same structure is a filter deciding which popular settlements get ratified and who gets the credit. From the counter-majoritarian claimant's seat it is a protective shield that is real but revocable. From the settlement-reliant party's seat it is finality. These are the same structural facts read from different positions; the engine computes the divergence from the seat data, and the authored claim does not adjudicate it.
 *
 * DIRECTIONALITY LOGIC:
 *   Supreme Court: beneficiary and agenda-setter, constrained exit, institutional power, so it lands near the beneficiary end despite bearing the administrative burden. Litigation bar: beneficiary with mobile exit, so it sits closest to the beneficiary end. Counter-majoritarian claimants: beneficiaries of protection with constrained exit and moderate power, so beneficiary-leaning but less extreme, since protection is conditional. Settlement-reliant parties: beneficiaries of finality with constrained exit, beneficiary-leaning. Popular movements: payers, organized but constrained in exit, so near the target end; they do the constitutional work and receive the least authority. Congressional majorities: payers with a secondary agenda-setting role and constrained exit, target-leaning but less than movements, since they can threaten the Court's jurisdiction.
 *
 * MANDATROPHY ANALYSIS:
 *   The reading raises a mandatrophy question it cannot fully settle. If the settlement problem the Court was built to solve is now served by other mechanisms (elections, parties, administrative law, state constitutions), judicial supremacy persists beyond its function and drifts toward inert institutional maintenance: administered theater defended by an institution that could change it but bears little of the cost. If the settlement problem is live, as the Court's defenders attest in every constitutional crisis, the arrangement is genuine coordination carrying real extraction. This story records the contest rather than resolving it: founding_problem_status is contested and the disappearance verdict is world_rearranges, since something would have to coordinate meaning even if this arrangement ended. The classification prevents the reading from collapsing either way: it does not treat the coordination function as pure extraction, and it does not treat the finality claim as pure coordination.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_sibling_delta,
    'This constraint is one reading of kernel us_constitution_interpretive: the popular_constitutionalism_reading. Where exactly is the disagreement with the sibling readings located, and what would originalist_reading or living_constitution_reading change structurally?',
    'Generate the sibling readings as separate epsilon-invariant constraints against the same referent and compare their beneficiary/victim structures, seat assignments, and epsilon values.',
    'If the siblings differ only in interpretive method while agreeing that courts are the authoritative interpreter, the disagreement is located at method and this reading''s axiomatic core is misidentified. If they differ at the identity of the interpreter, this reading''s core is confirmed and the family''s epsilon spread should track the allocation of authority rather than the method.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_sibling_delta, conceptual, 'Committer structure: what the sibling readings of the same kernel would change.').

omega_variable(
    judicial_finality_operativity,
    'Is judicial finality over constitutional meaning actually operative, or do political actors (Congress, presidents, movements, states) effectively override or ignore the Court across generational time?',
    'Measure the sequence and survival of constitutional settlements: how often a movement-produced settlement precedes judicial ratification versus how often a judicial pronouncement survives sustained political opposition (Reconstruction, the New Deal, civil rights, abortion).',
    'If popular override is common, measured extraction is overstated and the constraint sits nearer a rope; if judicial pronouncements reliably outlast opposition, the coordination story is largely cover and the constraint sits nearer a snare.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(judicial_finality_operativity, empirical, 'Whether judicial finality is operative or largely mythic.').

omega_variable(
    counter_majoritarian_protection_reality,
    'Does counter-majoritarian judicial review actually protect powerless minorities, or does it predominantly serve entrenched majorities and litigation-resourced groups?',
    'Systematic comparison of outcomes for powerless claimants versus powerful claimants across constitutional eras, plus the rate at which protection is later withdrawn from the groups that received it.',
    'If protection is real and concentrated on the powerless, dispersing interpretive authority imposes substantial costs on the weakest parties and part of the measured extraction is the price of protection; if the protection story is largely rhetorical, the extraction is closer to pure.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(counter_majoritarian_protection_reality, empirical, 'Whether judicial review''s minority-protection function is real.').

omega_variable(
    referent_framing_under_determination,
    'Is the arrangement best framed as judicial interpretive supremacy (with popular contestation as input) or as popular constitutional production (with courts as ratifiers)?',
    'Compare epsilon under both framings against the same observable set; if epsilon changes materially when the observable changes, the label ''US constitutional interpretation'' covers two constraints and the family must be decomposed further.',
    'The framing determines whether the beneficiaries are the judiciary and the bar or the mobilized publics, and therefore whether the constraint classifies as a tangled rope capturing popular agency or as a rope with a professional class attached.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(referent_framing_under_determination, conceptual, 'Which arrangement is the referent of this reading.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(us_constitution_interpretive__popular_constitutionalism_reading, 0, 236).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(us_c_tr_t0, us_constitution_interpretive__popular_constitutionalism_reading, theater_ratio, 0, 0.15).
narrative_ontology:measurement(us_c_tr_t14, us_constitution_interpretive__popular_constitutionalism_reading, theater_ratio, 14, 0.18).
narrative_ontology:measurement(us_c_tr_t79, us_constitution_interpretive__popular_constitutionalism_reading, theater_ratio, 79, 0.28).
narrative_ontology:measurement(us_c_tr_t148, us_constitution_interpretive__popular_constitutionalism_reading, theater_ratio, 148, 0.36).
narrative_ontology:measurement(us_c_tr_t169, us_constitution_interpretive__popular_constitutionalism_reading, theater_ratio, 169, 0.4).
narrative_ontology:measurement(us_c_tr_t236, us_constitution_interpretive__popular_constitutionalism_reading, theater_ratio, 236, 0.42).

% Extraction over time
narrative_ontology:measurement(us_c_be_t0, us_constitution_interpretive__popular_constitutionalism_reading, base_extractiveness, 0, 0.25).
narrative_ontology:measurement(us_c_be_t14, us_constitution_interpretive__popular_constitutionalism_reading, base_extractiveness, 14, 0.3).
narrative_ontology:measurement(us_c_be_t79, us_constitution_interpretive__popular_constitutionalism_reading, base_extractiveness, 79, 0.4).
narrative_ontology:measurement(us_c_be_t148, us_constitution_interpretive__popular_constitutionalism_reading, base_extractiveness, 148, 0.5).
narrative_ontology:measurement(us_c_be_t169, us_constitution_interpretive__popular_constitutionalism_reading, base_extractiveness, 169, 0.56).
narrative_ontology:measurement(us_c_be_t236, us_constitution_interpretive__popular_constitutionalism_reading, base_extractiveness, 236, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(us_c_su_t0, us_constitution_interpretive__popular_constitutionalism_reading, suppression_requirement, 0, 0.2).
narrative_ontology:measurement(us_c_su_t14, us_constitution_interpretive__popular_constitutionalism_reading, suppression_requirement, 14, 0.28).
narrative_ontology:measurement(us_c_su_t79, us_constitution_interpretive__popular_constitutionalism_reading, suppression_requirement, 79, 0.42).
narrative_ontology:measurement(us_c_su_t148, us_constitution_interpretive__popular_constitutionalism_reading, suppression_requirement, 148, 0.54).
narrative_ontology:measurement(us_c_su_t169, us_constitution_interpretive__popular_constitutionalism_reading, suppression_requirement, 169, 0.62).
narrative_ontology:measurement(us_c_su_t236, us_constitution_interpretive__popular_constitutionalism_reading, suppression_requirement, 236, 0.68).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(us_constitution_interpretive__popular_constitutionalism_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(us_constitution_interpretive__popular_constitutionalism_reading, originalist_reading).
narrative_ontology:affects_constraint(us_constitution_interpretive__popular_constitutionalism_reading, living_constitution_reading).

% DUAL FORMULATION NOTE:
% Constraint family for the kernel us_constitution_interpretive. The family decomposes the single colloquial label 'US constitutional interpretation' into three epsilon-invariant readings. The structure is not a hierarchy of correctness: each reading is a complete constraint with its own beneficiary/victim structure and its own epsilon. This reading (popular constitutionalism) asserts that both siblings remain court-centered in their allocation of interpretive authority even where they disagree about method, which is why the family's epsilon spread should be read against authority allocation rather than against methodology.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
