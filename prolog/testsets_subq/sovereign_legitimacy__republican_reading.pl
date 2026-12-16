% ============================================================================
% CONSTRAINT STORY: sovereign_legitimacy__republican_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-25
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_sovereign_legitimacy__republican_reading, []).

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
 *   constraint_id: sovereign_legitimacy__republican_reading
 *   human_readable: Republican Legitimacy: Delegated Consent from the People
 *   domain: political/constitutional
 *
 * SUMMARY:
 *   This story is the republican reading of the sovereign_legitimacy kernel:
 *   authority is legitimate only as consent delegated upward from the people
 *   and validated periodically through elections and constitutional
 *   adherence. The standing arrangement it measures is the
 *   constitutional-electoral order as it actually operates: a franchise that
 *   defines who counts as the people, offices that govern in their name,
 *   courts that adjudicate the boundary, and a large population subject to
 *   the arrangement's commands without holding its consent rights. The
 *   reading's verdict on the arrangement is mixed rather than celebratory: it
 *   delivers a real coordination good (peaceful succession, non-arbitrary
 *   rule, removal of incumbents) while extracting compliance from everyone
 *   and disproportionately from those outside the franchise or permanently
 *   outvoted. Epsilon is measured for the standing arrangement, not for the
 *   ideal republic the reading would build.
 *
 * KEY AGENTS:
 *   - enfranchised_citizenry: primary beneficiary (organized/constrained) - holds the franchise and receives the legitimacy good
 *   - elected_officeholders: agenda setter (institutional/mobile) - administers delegated authority and receives the extracted compliance
 *   - constitutional_courts: agenda setter (institutional/constrained) - adjudicates the boundary of delegated power
 *   - disenfranchised_residents: payer (powerless/constrained) - subject to command without consent rights
 *   - carceral_populations: payer (powerless/trapped) - confined and excluded from the consent mechanism
 *   - permanent_political_minorities: payer (moderate/constrained) - enfranchised but cumulatively outvoted
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(sovereign_legitimacy__republican_reading, 0.45).
domain_priors:suppression_score(sovereign_legitimacy__republican_reading, 0.4).
domain_priors:theater_ratio(sovereign_legitimacy__republican_reading, 0.35).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(sovereign_legitimacy__republican_reading, extractiveness, 0.45).
narrative_ontology:constraint_metric(sovereign_legitimacy__republican_reading, suppression_requirement, 0.4).
narrative_ontology:constraint_metric(sovereign_legitimacy__republican_reading, theater_ratio, 0.35).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(sovereign_legitimacy__republican_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(sovereign_legitimacy__republican_reading, resistance, 0.5).

% --- Constraint claim ---
narrative_ontology:constraint_claim(sovereign_legitimacy__republican_reading, tangled_rope).
narrative_ontology:human_readable(sovereign_legitimacy__republican_reading, "Republican Legitimacy: Delegated Consent from the People").
narrative_ontology:topic_domain(sovereign_legitimacy__republican_reading, "political/constitutional").

domain_priors:requires_active_enforcement(sovereign_legitimacy__republican_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(sovereign_legitimacy__republican_reading, '44db2b39-cedd-4c60-873d-8c462d65a41a').
narrative_ontology:cs_kernel_codification('44db2b39-cedd-4c60-873d-8c462d65a41a', formalized).
narrative_ontology:cs_authority_grounding('44db2b39-cedd-4c60-873d-8c462d65a41a', practice).
narrative_ontology:cs_interpretation_layer_present('44db2b39-cedd-4c60-873d-8c462d65a41a').
narrative_ontology:cs_reading_relation('44db2b39-cedd-4c60-873d-8c462d65a41a', sovereign_legitimacy__monarchical_reading, forecloses).
narrative_ontology:cs_reading_relation('44db2b39-cedd-4c60-873d-8c462d65a41a', sovereign_legitimacy__constitutional_hybrid_reading, influences).
narrative_ontology:cs_axiom('44db2b39-cedd-4c60-873d-8c462d65a41a', foundational, ultimate_authority_resides_in_the_people).
narrative_ontology:cs_axiom_status(ultimate_authority_resides_in_the_people, holdable).
narrative_ontology:cs_axiom_grounding('44db2b39-cedd-4c60-873d-8c462d65a41a', ultimate_authority_resides_in_the_people, deontological).
narrative_ontology:cs_axiom('44db2b39-cedd-4c60-873d-8c462d65a41a', secondary, periodic_electoral_validation_required).
narrative_ontology:cs_axiom_status(periodic_electoral_validation_required, holdable).
narrative_ontology:cs_axiom_grounding('44db2b39-cedd-4c60-873d-8c462d65a41a', periodic_electoral_validation_required, instrumental).
narrative_ontology:cs_axiom('44db2b39-cedd-4c60-873d-8c462d65a41a', secondary, propertied_independence_as_citizenship_criterion).
narrative_ontology:cs_axiom_status(propertied_independence_as_citizenship_criterion, overridden).
narrative_ontology:cs_axiom_grounding('44db2b39-cedd-4c60-873d-8c462d65a41a', propertied_independence_as_citizenship_criterion, conventional).
narrative_ontology:cs_reference_frame('44db2b39-cedd-4c60-873d-8c462d65a41a', popular_sovereignty_self_government).
narrative_ontology:cs_drift_state('44db2b39-cedd-4c60-873d-8c462d65a41a', contemporary_mass_democracy, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('44db2b39-cedd-4c60-873d-8c462d65a41a', '').
narrative_ontology:cs_kernel_id(sovereign_legitimacy__republican_reading, sovereign_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(sovereign_legitimacy__republican_reading, enfranchised_citizenry).
narrative_ontology:constraint_victim(sovereign_legitimacy__republican_reading, disenfranchised_residents).
narrative_ontology:constraint_victim(sovereign_legitimacy__republican_reading, carceral_populations).
narrative_ontology:constraint_victim(sovereign_legitimacy__republican_reading, permanent_political_minorities).
narrative_ontology:constraint_vindicates(sovereign_legitimacy__republican_reading, popular_sovereignty_doctrine).
narrative_ontology:constraint_vindicates(sovereign_legitimacy__republican_reading, consent_of_the_governed).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Adult citizens holding the vote: they authorize officeholders at intervals, organize, petition, and litigate, and are the constituency to which every officeholder must answer. They receive the protections of membership and the standing of being the law's author; they also absorb majority decisions they opposed. Their exit is emigration or withdrawal from participation, both costly and neither a real alternative for most.
narrative_ontology:constraint_stakeholder(sovereign_legitimacy__republican_reading, enfranchised_citizenry, beneficiary,
    organized, biographical, constrained, national).

% Incumbents of legislative and executive office: they receive delegated authority, administer the state apparatus, and direct the enforcement capacity that makes statutes effective. The revenue and compliance the arrangement extracts pass through their hands, under rules they largely set. Periodic removal is the price of the authority; between elections they hold informational and organizational advantages over the electorate. Individual officeholders rotate out, but the seat persists.
narrative_ontology:constraint_stakeholder(sovereign_legitimacy__republican_reading, elected_officeholders, agenda_setter,
    institutional, biographical, mobile, national).

% Judges who decide whether statutes and executive acts stay within the authority the constitutional settlement grants. They can void or ratify exercises of delegated power, and their own judgments bind only while the other branches and the public accept them. They are the seat where excluded parties' objections are heard indirectly, if at all.
narrative_ontology:constraint_stakeholder(sovereign_legitimacy__republican_reading, constitutional_courts, agenda_setter,
    institutional, generational, constrained, national).

% Non-citizen residents, temporary workers, and the undocumented: they live under laws, taxes, and enforcement they had no vote in making. Naturalization, where available, takes years and can be refused; emigration is the only full exit. They receive public services and legal protection unevenly and carry deportation risk.
narrative_ontology:constraint_stakeholder(sovereign_legitimacy__republican_reading, disenfranchised_residents, payer,
    powerless, biographical, constrained, national).

% Prisoners and people under felony disenfranchisement: subject to the state's command while formally excluded from the consent mechanism. Physical exit is controlled by the institution, and re-enfranchisement depends on jurisdiction and sentence. They meet the arrangement's coercive edge directly, and their exclusion is legally produced rather than incidental.
narrative_ontology:constraint_stakeholder(sovereign_legitimacy__republican_reading, carceral_populations, payer,
    powerless, biographical, trapped, national).

% Voters whose numbers are too small to win at the scale of their interests: they hold the franchise yet lose cumulatively on taxation, policing, and rights. They bear the majority's decisions without reciprocal power. Migration, realignment, or litigation are the available exits, each slow or costly.
narrative_ontology:constraint_stakeholder(sovereign_legitimacy__republican_reading, permanent_political_minorities, payer,
    moderate, biographical, constrained, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(sovereign_legitimacy__republican_reading, elected_officeholders).
narrative_ontology:fixing_cost_class(sovereign_legitimacy__republican_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Settles who commands and how command changes hands without succession war, and secures obedience without permanent force by making the governed the author of the commands. It yields a shared answer to 'who decides?' that legislation, courts, and administration can all cite.
% TRANSFER_FUNCTION: Moves obedience, revenue, and service from residents to the state apparatus, and moves legitimacy back down as revocable authority to officeholders. It distributes the franchise as a status good among those admitted to it and distributes exclusion to those who are not.
% ABSENT_VOICES: Those outside the consent mechanism would object if they were present: non-citizen residents, the incarcerated and disenfranchised, and future generations bound by decisions they cannot contest. They are absent by legal design or temporal necessity; the courts are the only seat where their objections are heard, and only indirectly.
% DISAPPEARANCE_RATIONALE: Offices, statutes, and courts would still stand but lose their title to command; obedience would fall back on habit, force, or charisma; rival claimants would compete to supply a new legitimacy formula; and the peaceful transfer of power would be the first thing to break.
% FOUNDING_PROBLEM: How to constitute an authority strong enough to govern while keeping it from becoming a permanent possession, and how to move command from one holder to the next without war or seizure. Early modern republics faced this against hereditary rule, factional capture, and foreign imposition.
% FOUNDING_PROBLEM_CORROBORATION: Attested from outside the beneficiary set by the excluded themselves, whose suffrage and rights movements date the problem as unsolved; by comparative evidence from states whose legitimacy formulas failed in coups and succession crises; and by constitutional historians who document the problem recurring at each renegotiation. Officeholders attest it as solved, which is what the seat that benefits would say.
narrative_ontology:disappearance_verdict(sovereign_legitimacy__republican_reading, world_rearranges).
narrative_ontology:founding_problem_status(sovereign_legitimacy__republican_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(sovereign_legitimacy__republican_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(sovereign_legitimacy__republican_reading, 'none', 1).
narrative_ontology:epsilon_provenance(sovereign_legitimacy__republican_reading, 0.45, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(sovereign_legitimacy__republican_reading_tests).
:- end_tests(sovereign_legitimacy__republican_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Claim and metrics are authored independently. The constraint is claimed as a tangled rope because both structural facts are present: a genuine coordination function (succession, compliance, accountability) and asymmetric extraction (compliance rendered by all, voice held by some, authority accruing to officeholders), held in place by active enforcement. Extractiveness is moderate (0.45): the arrangement is not a predatory apparatus, but the transfer it operates is not costless for those outside the franchise. Suppression (0.40) is the raw structural force available to the arrangement, not the whole story of why people comply. Theater (0.35) is nontrivial and rising in the measurement series: electoral legitimation has a performative component that grows as decision-making migrates away from legislatures. The series run on one shared grid (0, 20, 40, 60, 80, 100): extractiveness falls as the franchise widens (0.60 to 0.42) and then turns up slightly as new forms of extraction (campaign finance, administrative delegation, carceral exclusion) replace the old ones (0.45 at the endpoint); suppression falls with liberalization (0.58 to 0.38) and ticks up with the security and carceral apparatus (0.40); theater rises monotonically across the whole interval.
 *
 * PERSPECTIVAL GAP:
 *   The seats should compute differently: from the officeholder's seat the arrangement is a working delegation that constrains effective action; from the excluded seat it is a command structure wearing a consent narrative; from the court's seat it is an interpretive problem; from the enfranchised seat it is self-government with annoyances. The engine computes these from power and exit rather than from anyone's description, and the authored claim does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   The enfranchised citizenry sits toward the beneficiary end: the arrangement subsidizes them with rights, protection, and voice, and while their exit is constrained their benefits are real. The disenfranchised residents, the carceral population, and permanent minorities sit toward the target end: they render compliance and receive little or nothing in return, with the thinnest exit options in the story. Officeholders are the mixed seat: they receive the authority the arrangement produces and are held by the removal mechanisms that produce it. The courts sit nearer symmetric: they wield authority but depend on acceptance.
 *
 * MANDATROPHY ANALYSIS:
 *   The arrangement's mandate is the authorization of command by the governed, and it has not obviously outlived that function: no rival mechanism performs the succession and compliance functions at comparable cost, which is why this is not a piton. But the theater trajectory (0.20 to 0.35) is the piton-ward signal: if the performative share kept rising while no seat profited from the machinery's function, we would be looking at a degraded institution maintained for appearance. The receipt evidence cuts against that reading: officeholders capture the authority the machinery produces, so it is maintained for a purpose, not by inertia. That is what keeps it a tangled rope rather than a piton, and it is also what keeps it from being a pure rope: the coordination is real and so is the capture. Wholesale replacement is prohibitive because the focal point of authority is the arrangement's own product, while incremental repair has historically been cheap enough to happen.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_underdetermination,
    'Which reading of the sovereign_legitimacy kernel names the arrangement''s actual structure?',
    'Compare the readings'' predictions about where legitimacy is validated: this reading predicts electoral cycles and constitutional adherence; the monarchical reading predicts lineage continuity and dynastic succession; the hybrid reading predicts constitutional mediation between inherited and delegated authority.',
    'If another reading is better supported, the beneficiary set shifts away from the enfranchised citizenry toward a dynasty or a constitutional-legal elite, and this story''s metrics are indexed to the wrong arrangement.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_underdetermination, conceptual, 'This story instantiates the republican reading of the sovereign_legitimacy kernel; sibling readings relocate the source of authority.').

omega_variable(
    actual_versus_ascribed_consent,
    'Does the electoral mechanism track a consent that exists, or manufacture the consent it then ratifies?',
    'Evidence on preference formation, the responsiveness of enacted policy to voter preferences versus donor preferences, turnout bias, and the gap between campaign positions and enacted policy.',
    'If elections manufacture rather than track consent, the coordination function is thinner than claimed and the extraction larger: the arrangement would legitimate officeholder discretion rather than delegate it.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(actual_versus_ascribed_consent, empirical, 'Whether periodic elections validate pre-existing consent or produce it.').

omega_variable(
    compliance_mechanism_belief_or_coercion,
    'Is the arrangement''s suppression structural, enforced by police and courts, or internalized, sustained by subjects who believe the order is legitimate?',
    'Observe what happens when legitimacy belief drops: if coercion must be openly increased to maintain order, the suppression was internalized; if order holds without it, coercion was the operative mechanism all along.',
    'If internalized, the effective suppression is higher than the structural measure suggests, and the extraction includes the self-policing costs borne by the governed.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(compliance_mechanism_belief_or_coercion, empirical, 'Structural versus internalized suppression in a legitimacy order.').

omega_variable(
    cs_framing_constitution_versus_legitimacy_narrative,
    'Is the kernel the constitutional text and its institutional interpretation, or the legitimacy narrative layered above it, the claim that the people rule?',
    'Classify both framings: the text framing yields a rule-bound authority structure grounded in expertise; the narrative framing yields a membership claim grounded in practice.',
    'Under the text framing the authority is the legally designated offices; under the narrative framing anyone who can credibly claim to speak for the people is a candidate authority, and the beneficiary set changes accordingly.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(cs_framing_constitution_versus_legitimacy_narrative, conceptual, 'Under-determination between the constitutional-text framing and the popular-sovereignty narrative framing.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(sovereign_legitimacy__republican_reading, 0, 100).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(sove_tr_t0, sovereign_legitimacy__republican_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(sove_tr_t20, sovereign_legitimacy__republican_reading, theater_ratio, 20, 0.22).
narrative_ontology:measurement(sove_tr_t40, sovereign_legitimacy__republican_reading, theater_ratio, 40, 0.25).
narrative_ontology:measurement(sove_tr_t60, sovereign_legitimacy__republican_reading, theater_ratio, 60, 0.28).
narrative_ontology:measurement(sove_tr_t80, sovereign_legitimacy__republican_reading, theater_ratio, 80, 0.32).
narrative_ontology:measurement(sove_tr_t100, sovereign_legitimacy__republican_reading, theater_ratio, 100, 0.35).

% Extraction over time
narrative_ontology:measurement(sove_be_t0, sovereign_legitimacy__republican_reading, base_extractiveness, 0, 0.6).
narrative_ontology:measurement(sove_be_t20, sovereign_legitimacy__republican_reading, base_extractiveness, 20, 0.55).
narrative_ontology:measurement(sove_be_t40, sovereign_legitimacy__republican_reading, base_extractiveness, 40, 0.48).
narrative_ontology:measurement(sove_be_t60, sovereign_legitimacy__republican_reading, base_extractiveness, 60, 0.42).
narrative_ontology:measurement(sove_be_t80, sovereign_legitimacy__republican_reading, base_extractiveness, 80, 0.43).
narrative_ontology:measurement(sove_be_t100, sovereign_legitimacy__republican_reading, base_extractiveness, 100, 0.45).

% Suppression requirement over time
narrative_ontology:measurement(sove_su_t0, sovereign_legitimacy__republican_reading, suppression_requirement, 0, 0.58).
narrative_ontology:measurement(sove_su_t20, sovereign_legitimacy__republican_reading, suppression_requirement, 20, 0.54).
narrative_ontology:measurement(sove_su_t40, sovereign_legitimacy__republican_reading, suppression_requirement, 40, 0.48).
narrative_ontology:measurement(sove_su_t60, sovereign_legitimacy__republican_reading, suppression_requirement, 60, 0.42).
narrative_ontology:measurement(sove_su_t80, sovereign_legitimacy__republican_reading, suppression_requirement, 80, 0.38).
narrative_ontology:measurement(sove_su_t100, sovereign_legitimacy__republican_reading, suppression_requirement, 100, 0.4).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(sovereign_legitimacy__republican_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(sovereign_legitimacy__republican_reading, sovereign_legitimacy__monarchical_reading).
narrative_ontology:affects_constraint(sovereign_legitimacy__republican_reading, sovereign_legitimacy__constitutional_hybrid_reading).

% DUAL FORMULATION NOTE:
% The sovereign_legitimacy kernel decomposes into readings that relocate the source of authority: this republican reading (upward delegation from the people), the monarchical reading (downward inheritance and divine sanction), and the constitutional hybrid reading (dual-sourced with constitutional mediation). Each has a distinct epsilon, beneficiary set, and validation mechanism; they are linked as a family rather than averaged into one constraint.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
