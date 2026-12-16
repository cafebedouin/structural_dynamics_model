% ============================================================================
% CONSTRAINT STORY: tenure_contract__institutional_extraction_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_tenure_contract__institutional_extraction_reading, []).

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
 *   constraint_id: tenure_contract__institutional_extraction_reading
 *   human_readable: Tenure Contract: Permanent Incumbent Claim on Institutional Resources
 *   domain: education/labor/institutional_governance
 *
 * SUMMARY:
 *   Tenure is a permanent appointment, awarded after probation by peers,
 *   carrying a durable claim on institutional resources and a voting share in
 *   governance. This story is the institutional_extraction_reading of the
 *   tenure_contract kernel: it reads permanence as a claim held by early
 *   winners, enforced through up-or-out review, and paid for by a contingent
 *   workforce and by tuition. The claim is tangled_rope, because a genuine
 *   coordination function (self-governance, shelter for long-horizon inquiry)
 *   and asymmetric extraction run through the same structure. The metrics are
 *   authored independently of that claim: extraction is high and rising, and
 *   the engine, not the author, decides what each seat's experience computes
 *   to.
 *
 * KEY AGENTS:
 *   - tenured_faculty: primary beneficiary and gatekeeper (organized / exit: arbitrage) - holds the permanent claim and votes the gates
 *   - university_administration: co-beneficiary and agenda-setter (institutional / exit: mobile) - sets budgets, tenure lines, and the review calendar
 *   - contingent_faculty: primary target (powerless / exit: constrained) - bears the flexibility costs
 *   - tenure_track_candidates: target under probation (moderate / exit: identity_locked) - bears up-or-out risk
 *   - graduate_student_workers: target (powerless / exit: constrained) - supplies cheap teaching and research labor
 *   - tuition_paying_students: cost bearer (moderate / exit: constrained) - funds the structure
 *   - contingent_and_graduate_unions: excluded organized actor (organized / exit: constrained) - governed without a vote
 *   - state_legislators_and_trustees: analytical observer (institutional / exit: analytical) - holds the legal environment
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(tenure_contract__institutional_extraction_reading, 0.82).
domain_priors:suppression_score(tenure_contract__institutional_extraction_reading, 0.68).
domain_priors:theater_ratio(tenure_contract__institutional_extraction_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(tenure_contract__institutional_extraction_reading, extractiveness, 0.82).
narrative_ontology:constraint_metric(tenure_contract__institutional_extraction_reading, suppression_requirement, 0.68).
narrative_ontology:constraint_metric(tenure_contract__institutional_extraction_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(tenure_contract__institutional_extraction_reading, accessibility_collapse, 0.62).
narrative_ontology:constraint_metric(tenure_contract__institutional_extraction_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(tenure_contract__institutional_extraction_reading, tangled_rope).
narrative_ontology:human_readable(tenure_contract__institutional_extraction_reading, "Tenure Contract: Permanent Incumbent Claim on Institutional Resources").
narrative_ontology:topic_domain(tenure_contract__institutional_extraction_reading, "education/labor/institutional_governance").

domain_priors:requires_active_enforcement(tenure_contract__institutional_extraction_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(tenure_contract__institutional_extraction_reading, '7d363094-1f13-4a83-9d0f-5555b65160b2').
narrative_ontology:cs_kernel_codification('7d363094-1f13-4a83-9d0f-5555b65160b2', formalized).
narrative_ontology:cs_authority_grounding('7d363094-1f13-4a83-9d0f-5555b65160b2', extraction).
narrative_ontology:cs_interpretation_layer_present('7d363094-1f13-4a83-9d0f-5555b65160b2').
narrative_ontology:cs_reading_relation('7d363094-1f13-4a83-9d0f-5555b65160b2', tenure_contract__academic_freedom_reading, influences).
narrative_ontology:cs_reading_relation('7d363094-1f13-4a83-9d0f-5555b65160b2', tenure_contract__demographic_reproduction_reading, coexists_with).
narrative_ontology:cs_axiom('7d363094-1f13-4a83-9d0f-5555b65160b2', foundational, tenure_is_permanent_resource_claim).
narrative_ontology:cs_axiom_status(tenure_is_permanent_resource_claim, holdable).
narrative_ontology:cs_axiom_grounding('7d363094-1f13-4a83-9d0f-5555b65160b2', tenure_is_permanent_resource_claim, empirically_contingent).
narrative_ontology:cs_axiom('7d363094-1f13-4a83-9d0f-5555b65160b2', foundational, contingent_labor_subsidizes_tenured_security).
narrative_ontology:cs_axiom_status(contingent_labor_subsidizes_tenured_security, holdable).
narrative_ontology:cs_axiom_grounding('7d363094-1f13-4a83-9d0f-5555b65160b2', contingent_labor_subsidizes_tenured_security, empirically_contingent).
narrative_ontology:cs_reference_frame('7d363094-1f13-4a83-9d0f-5555b65160b2', probationary_merit_peer_review).
narrative_ontology:cs_drift_state('7d363094-1f13-4a83-9d0f-5555b65160b2', contemporary_two_tier_academy, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('7d363094-1f13-4a83-9d0f-5555b65160b2', '').
narrative_ontology:cs_kernel_id(tenure_contract__institutional_extraction_reading, tenure_contract).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(tenure_contract__institutional_extraction_reading, tenured_faculty).
narrative_ontology:constraint_beneficiary(tenure_contract__institutional_extraction_reading, university_administration).
narrative_ontology:constraint_victim(tenure_contract__institutional_extraction_reading, contingent_faculty).
narrative_ontology:constraint_victim(tenure_contract__institutional_extraction_reading, tenure_track_candidates).
narrative_ontology:constraint_victim(tenure_contract__institutional_extraction_reading, graduate_student_workers).
narrative_ontology:constraint_victim(tenure_contract__institutional_extraction_reading, tuition_paying_students).
narrative_ontology:constraint_vindicates(tenure_contract__institutional_extraction_reading, meritocratic_peer_review_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hold permanent appointments carrying a durable claim on salary lines, research support, sabbaticals, and a voting share of departmental decisions. They staff the committees that decide who else is admitted to the same position, and the teaching their appointments do not cover is delivered by people without that position. Exit is unusually cheap for them: the appointment travels to another institution, and staying, moving, or consulting are all live options.
narrative_ontology:constraint_stakeholder(tenure_contract__institutional_extraction_reading, tenured_faculty, agenda_setter,
    organized, biographical, arbitrage, national).
narrative_ontology:stakeholder_secondary_role(tenure_contract__institutional_extraction_reading, tenured_faculty, beneficiary).

% Sets budgets, authorizes tenure lines, and runs the review calendar. Converts the permanence of tenured appointments into a two-tier payroll in which most instruction is delivered by non-tenurable staff, and spends the resulting budget flexibility on facilities, administrative capacity, debt service, and the tenured line itself. Its leaders answer to trustees rather than to the faculty holding tenure, and circulate between institutions.
narrative_ontology:constraint_stakeholder(tenure_contract__institutional_extraction_reading, university_administration, agenda_setter,
    institutional, generational, mobile, national).

% Teach the majority of undergraduate credit hours on term, part-time, or visiting contracts, frequently without benefits or multi-year guarantees, while holding the same terminal degrees as the tenured faculty who vote on reappointment. Their teaching revenue underwrites the tenured salary line. Exit means leaving the profession they trained for, with relocation and debt consequences; staying means renewing year to year.
narrative_ontology:constraint_stakeholder(tenure_contract__institutional_extraction_reading, contingent_faculty, payer,
    powerless, immediate, constrained, national).

% Occupy the probationary years under an up-or-out clock, producing research and teaching evaluated by the senior faculty who would later share the permanent claim with them if they succeed. They carry the risk of the whole structure: a denial usually ends the academic career, not just the job, so exit registers as a verdict on the self rather than a labor-market move.
narrative_ontology:constraint_stakeholder(tenure_contract__institutional_extraction_reading, tenure_track_candidates, payer,
    moderate, biographical, identity_locked, national).

% Supply the teaching and research labor that keeps the tenure line productive and inexpensive, on stipends funded in part by undergraduate tuition. They hold the weakest claim on any permanent position and the heaviest sunk investment in continuing; visa conditions, funding dependence, and the credential structure narrow their exits considerably.
narrative_ontology:constraint_stakeholder(tenure_contract__institutional_extraction_reading, graduate_student_workers, payer,
    powerless, immediate, constrained, national).

% Pay tuition that funds both instruction and the research and salary structure around it, while a rising share of their classes are taught by non-tenurable instructors, and carry debt that outlasts the degree. Their exit is to leave or choose another institution, which for most is bounded by geography, admissions, and financial aid.
narrative_ontology:constraint_stakeholder(tenure_contract__institutional_extraction_reading, tuition_paying_students, payer,
    moderate, biographical, constrained, national).

% Represent the instructors who are governed by tenure decisions without voting on them. They would bargain over appointment security, pay parity, and shared-governance seats, and they are kept outside the committees that set those terms, sometimes by institutional policy and sometimes by the exclusion of non-tenurable staff from the faculty senate.
narrative_ontology:constraint_stakeholder(tenure_contract__institutional_extraction_reading, contingent_and_graduate_unions, excluded,
    organized, biographical, constrained, national).

% Appoint boards, appropriate public funds, and hold hearings on cost and outcomes. They see the budget line and the contingent share in aggregate but do not sit in departmental tenure votes; they can change the constraint's legal environment and have increasingly intervened in curricula and hiring directly.
narrative_ontology:constraint_stakeholder(tenure_contract__institutional_extraction_reading, state_legislators_and_trustees, observer,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(tenure_contract__institutional_extraction_reading, tenured_faculty).
narrative_ontology:fixing_cost_class(tenure_contract__institutional_extraction_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Coordinates scholarly self-governance and long-horizon inquiry: peer committees allocate scholarly authority, decide what counts as a contribution, and shelter work that no short-horizon sponsor would fund. It also stabilizes institutional decision-making by fixing a set of permanent participants who can be held accountable across time.
% TRANSFER_FUNCTION: Moves salary, research support, and governance authority toward a shrinking tenured core, and moves labor-cost risk, teaching load, and income insecurity onto contingent faculty, graduate workers, and the tuition-paying students whose revenue funds both. Part of the transfer runs inside the institution (two-tier payroll); part runs across institutions (credentialed aspirants competing for a fixed number of permanent lines).
% ABSENT_VOICES: Contingent faculty, graduate workers, and students hold almost no votes in departmental tenure and promotion committees, in faculty senates that exclude non-tenurable staff, or on the trustee boards that set tuition and budgets. They would contest the allocation between the tenure line and instruction, the up-or-out threshold, and the tuition subsidy behind research leaves; the same rules that define who counts as faculty keep them out of the rooms where those rules are set.
% DISAPPEARANCE_RATIONALE: Overnight abolition would trigger contract and property litigation, force institutions to re-budget for instruction, prompt senior researchers to relocate, and shift shared governance toward administrators; some protection for unpopular inquiry would weaken and some pay for contingent instructors would rise as the two-tier subsidy ended. Real resources, careers, and governance structures depend on the arrangement, so the world would rearrange rather than stay the same.
% FOUNDING_PROBLEM: In the early twentieth century, professors dismissed for unpopular economic, political, or religious views had no defense against trustees, donors, or legislatures; the profession needed a way for inquiry to survive institutional displeasure.
% FOUNDING_PROBLEM_CORROBORATION: The AAUP and tenured faculty attest the problem is still live, citing recent political intervention in hiring and curriculum at public institutions. Contingent-faculty organizations, legislative auditors, and higher-education researchers outside the beneficiary set attest that the protection now covers a minority of instructors and that the mechanism has migrated to statutory speech protection, union contracts, and accreditation. No party attests that the tenure system itself currently protects the unprotected majority.
narrative_ontology:disappearance_verdict(tenure_contract__institutional_extraction_reading, world_rearranges).
narrative_ontology:founding_problem_status(tenure_contract__institutional_extraction_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(tenure_contract__institutional_extraction_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(tenure_contract__institutional_extraction_reading, 'none', 1).
narrative_ontology:epsilon_provenance(tenure_contract__institutional_extraction_reading, 0.82, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(tenure_contract__institutional_extraction_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(tenure_contract__institutional_extraction_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(tenure_contract__institutional_extraction_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.82) is high because the permanent claim is a share of a fixed institutional budget and the people excluded from it do the teaching that funds it; the trajectory rises as the contingent share grows. Suppression (0.68) is high but not violent: it operates through governance exclusion, market discipline, visa and funding dependence, and an up-or-out norm that makes exit feel like personal failure. Theater (0.42) is moderate: tenure review does real evaluation, but a growing share of its activity is ritual legitimation of a distribution already set by budget. Accessibility collapse (0.62) is moderate because non-academic exits exist and are used, though they cost the identity the training built. Resistance (0.55) reflects unionization, legislative scrutiny, and reform pressure from within. The suppression series rises because the arrangement has required more explicit maintenance (exclusion from senates, standardized probation clocks, market discipline) as its legitimacy has been contested, not because coercion became more violent. All three series share one time grid so each metric is authored at every examined point.
 *
 * PERSPECTIVAL GAP:
 *   From the tenured seat the arrangement is a hard-won professional guarantee that also imposes service burdens: committee work, mentoring, and responsibility for the discipline's reproduction. From the contingent seat the same structure is a closed gate that pays less for the same teaching and offers no vote on its own terms. From the candidate seat it is a probationary ordeal whose failure is experienced as personal verdict. From the student seat it is an opaque cost line. The engine computes these seats from the authored structural data; the claimed type does not settle which seat is right.
 *
 * DIRECTIONALITY LOGIC:
 *   Tenured faculty collect salary, research support, and authority while their exit is cheap, so d sits near the beneficiary end. Administration sets the rules and captures budget flexibility, also on the beneficiary side, though its institutional scope keeps it from being a pure free rider. Contingent faculty, graduate workers, and students pay in labor, tuition, and foregone alternatives with constrained exits, so d sits near the target end. Tenure-track candidates pay similarly but are identity-locked, which places them nearer the full-target end than a mobile payer with the same pay.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding mandate (protect inquiry) survives as justification while the operative function has shifted toward allocating permanent claims and disciplining the labor force that funds them. The classification prevents two misreadings. Pure extraction (snare) would ignore the real coordination service in self-governance and the protection many holders genuinely experience. Pure coordination (rope) would ignore that the security of the few is funded by the insecurity of the many and enforced through exclusionary governance. Tangled rope records both; the omegas keep the open questions open rather than resolving them in the author's favor.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    tenure_kernel_reading_identity,
    'This constraint is one reading of kernel tenure_contract. Where exactly do the readings diverge structurally?',
    'Compare beneficiary and victim sets across the sibling readings: the academic_freedom reading tracks protected inquirers and political interveners, the demographic reading tracks admitted cohorts and gatekeeping criteria, and this reading tracks resource transfers between incumbents and contingent workers.',
    'If the readings assign the same epsilon to the same referent they are three seats on one constraint; if epsilon differs structurally they are three constraints, as modeled here.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(tenure_kernel_reading_identity, conceptual, 'Committer structure: this is the institutional_extraction_reading of kernel tenure_contract, sibling to academic_freedom_reading and demographic_reproduction_reading.').

omega_variable(
    inquiry_protection_separability,
    'Is protection of inquiry separable from the permanent resource claim, or does the security that shelters research exist only through the rent?',
    'Compare institutions and systems with strong statutory or contractual speech protection but no tenure (some non-US systems, unionized contingent contracts) on measures of controversial research and faculty dismissal.',
    'If separable, the coordination function does not require the extraction and the classification leans toward snare; if inseparable, part of the measured extraction is the price of the coordination.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(inquiry_protection_separability, empirical, 'Whether the shelter and the rent are the same mechanism.').

omega_variable(
    rent_versus_scarce_expertise_premium,
    'Is the tenured salary and resource premium a rent on incumbency, or a competitive return for scarce credentialed expertise?',
    'Compare tenured compensation against equally productive PhD holders outside academia and against contingent faculty performing comparable teaching.',
    'A wide premium at equal productivity establishes rent and confirms the extraction reading; a narrow premium leaves tenure mostly a job-security instrument with less extraction.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(rent_versus_scarce_expertise_premium, empirical, 'Whether the incumbent premium is rent or market price.').

omega_variable(
    gain_concentration,
    'Do the gains from the two-tier workforce accrue to tenured faculty, or dissipate into administrative expansion, facilities, and debt service?',
    'Decompose institutional spending growth by category across the interval: instruction (tenured and contingent), administration, amenities, and debt service.',
    'If administrative seats capture the gain, the named gain_flow is misplaced and the beneficiary set is wrong; if tenured compensation captures it, the extraction reading is confirmed.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(gain_concentration, empirical, 'Where the extraction actually lands within the institution.').

omega_variable(
    suppression_mechanism_structural_or_internalized,
    'Is the pressure keeping aspirants inside the system structural (no alternative employment, visa, debt) or internalized (identity fused with the professorial role)?',
    'Post-exit trajectory of faculty who leave: if the sense of failure and the pull back persist after exit, the mechanism is substantially internalized.',
    'If internalized, effective suppression is higher than the structural measure suggests, since the target carries the constraint past exit.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_structural_or_internalized, conceptual, 'Structural versus internalized suppression in the up-or-out pipeline.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(tenure_contract__institutional_extraction_reading, 0, 50).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(tenu_tr_t0, tenure_contract__institutional_extraction_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(tenu_tr_t10, tenure_contract__institutional_extraction_reading, theater_ratio, 10, 0.24).
narrative_ontology:measurement(tenu_tr_t20, tenure_contract__institutional_extraction_reading, theater_ratio, 20, 0.28).
narrative_ontology:measurement(tenu_tr_t30, tenure_contract__institutional_extraction_reading, theater_ratio, 30, 0.33).
narrative_ontology:measurement(tenu_tr_t40, tenure_contract__institutional_extraction_reading, theater_ratio, 40, 0.38).
narrative_ontology:measurement(tenu_tr_t50, tenure_contract__institutional_extraction_reading, theater_ratio, 50, 0.42).

% Extraction over time
narrative_ontology:measurement(tenu_be_t0, tenure_contract__institutional_extraction_reading, base_extractiveness, 0, 0.48).
narrative_ontology:measurement(tenu_be_t10, tenure_contract__institutional_extraction_reading, base_extractiveness, 10, 0.55).
narrative_ontology:measurement(tenu_be_t20, tenure_contract__institutional_extraction_reading, base_extractiveness, 20, 0.63).
narrative_ontology:measurement(tenu_be_t30, tenure_contract__institutional_extraction_reading, base_extractiveness, 30, 0.7).
narrative_ontology:measurement(tenu_be_t40, tenure_contract__institutional_extraction_reading, base_extractiveness, 40, 0.77).
narrative_ontology:measurement(tenu_be_t50, tenure_contract__institutional_extraction_reading, base_extractiveness, 50, 0.82).

% Suppression requirement over time
narrative_ontology:measurement(tenu_su_t0, tenure_contract__institutional_extraction_reading, suppression_requirement, 0, 0.45).
narrative_ontology:measurement(tenu_su_t10, tenure_contract__institutional_extraction_reading, suppression_requirement, 10, 0.5).
narrative_ontology:measurement(tenu_su_t20, tenure_contract__institutional_extraction_reading, suppression_requirement, 20, 0.55).
narrative_ontology:measurement(tenu_su_t30, tenure_contract__institutional_extraction_reading, suppression_requirement, 30, 0.58).
narrative_ontology:measurement(tenu_su_t40, tenure_contract__institutional_extraction_reading, suppression_requirement, 40, 0.63).
narrative_ontology:measurement(tenu_su_t50, tenure_contract__institutional_extraction_reading, suppression_requirement, 50, 0.68).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(tenure_contract__institutional_extraction_reading, identity_coordination).
narrative_ontology:affects_constraint(tenure_contract__institutional_extraction_reading, tenure_contract__academic_freedom_reading).
narrative_ontology:affects_constraint(tenure_contract__institutional_extraction_reading, tenure_contract__demographic_reproduction_reading).

% DUAL FORMULATION NOTE:
% The tenure_contract kernel decomposes into three readings that are structurally distinct constraints: academic_freedom (what the shelter protects), demographic_reproduction (whom the gate admits), and institutional_extraction (what the permanence transfers). They share a referent and differ in epsilon, beneficiaries, and victims, so each is authored separately and linked here.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
