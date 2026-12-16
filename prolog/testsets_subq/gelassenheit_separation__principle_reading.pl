% ============================================================================
% CONSTRAINT STORY: gelassenheit_separation__principle_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_gelassenheit_separation__principle_reading, []).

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
 *   constraint_id: gelassenheit_separation__principle_reading
 *   human_readable: Gelassenheit Separation as Structural Non-Entanglement (Principle Reading)
 *   domain: religious/technological governance
 *
 * SUMMARY:
 *   This story models the technology discipline (Ordnung) of an Old Order
 *   Anabaptist congregation under the principle reading of the
 *   Gelassenheit-separation kernel: separation from the world means avoiding
 *   structural entanglement in its systems, not avoiding visible resemblance
 *   to it. On this reading a solar array, a pneumatic shop tool, or a
 *   hydraulic implement is acceptable when it is functionally isolated (off
 *   the grid, no outside billing, no dependency on a network), while the
 *   internet and commercial insurance are forbidden even when a member could
 *   physically use them in isolation, because they are memberships in
 *   networks and risk pools rather than mere devices. The constraint is a
 *   real coordination structure: the congregation substitutes church aid for
 *   insurance, transfers land and labor through known people, and settles
 *   disputes without lawyers. It is also a real extraction structure: unpaid
 *   male ministers set the agenda, women are excluded from governance, and
 *   youth, dissenters, and leavers bear the costs, with shunning reaching
 *   family and business life. It is claimed as tangled_rope on that basis,
 *   and the metrics are authored independently of the claim.
 *
 * KEY AGENTS:
 *   - ordained_ministers: agenda setter and administrator (institutional/constrained) â interprets entanglement, enforces the Ordnung, holds authority
 *   - established_member_households: primary beneficiary (organized/identity_locked) â receives mutual aid, eldercare, land succession, and the next generation's labor
 *   - youth_approaching_baptism: primary target (powerless/constrained) â must choose baptism into the Ordnung or departure
 *   - dissenters_and_leavers: target (powerless/trapped) â disciplined, shunned, or departed, and carries the costs of exit
 *   - women_members: target and beneficiary (moderate/constrained) â carries household and transmission work, excluded from ministry and usually from the vote
 *   - outside_insurers_and_financial_institutions: excluded counterparty (powerful/mobile) â barred from the community's risk pools and networks
 *   - civil_authorities_and_courts: analytical observer (institutional/analytical) â adjudicates exemptions, schooling, and child-welfare disputes
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(gelassenheit_separation__principle_reading, 0.42).
domain_priors:suppression_score(gelassenheit_separation__principle_reading, 0.48).
domain_priors:theater_ratio(gelassenheit_separation__principle_reading, 0.28).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(gelassenheit_separation__principle_reading, extractiveness, 0.42).
narrative_ontology:constraint_metric(gelassenheit_separation__principle_reading, suppression_requirement, 0.48).
narrative_ontology:constraint_metric(gelassenheit_separation__principle_reading, theater_ratio, 0.28).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(gelassenheit_separation__principle_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(gelassenheit_separation__principle_reading, resistance, 0.3).

% --- Constraint claim ---
narrative_ontology:constraint_claim(gelassenheit_separation__principle_reading, tangled_rope).
narrative_ontology:human_readable(gelassenheit_separation__principle_reading, "Gelassenheit Separation as Structural Non-Entanglement (Principle Reading)").
narrative_ontology:topic_domain(gelassenheit_separation__principle_reading, "religious/technological governance").

domain_priors:requires_active_enforcement(gelassenheit_separation__principle_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(gelassenheit_separation__principle_reading, 'fda6d805-910f-4e1f-8938-04f3cb4a35f0').
narrative_ontology:cs_kernel_codification('fda6d805-910f-4e1f-8938-04f3cb4a35f0', fixed_text).
narrative_ontology:cs_authority_grounding('fda6d805-910f-4e1f-8938-04f3cb4a35f0', lineage).
narrative_ontology:cs_interpretation_layer_present('fda6d805-910f-4e1f-8938-04f3cb4a35f0').
narrative_ontology:cs_reading_relation('fda6d805-910f-4e1f-8938-04f3cb4a35f0', gelassenheit_separation__artifact_reading, influences).
narrative_ontology:cs_reading_relation('fda6d805-910f-4e1f-8938-04f3cb4a35f0', gelassenheit_separation__consequence_reading, coexists_with).
narrative_ontology:cs_axiom('fda6d805-910f-4e1f-8938-04f3cb4a35f0', foundational, separation_judged_by_structural_entanglement).
narrative_ontology:cs_axiom_status(separation_judged_by_structural_entanglement, holdable).
narrative_ontology:cs_axiom_grounding('fda6d805-910f-4e1f-8938-04f3cb4a35f0', separation_judged_by_structural_entanglement, theological).
narrative_ontology:cs_axiom('fda6d805-910f-4e1f-8938-04f3cb4a35f0', foundational, membership_in_worldly_systems_forbidden_categorically).
narrative_ontology:cs_axiom_status(membership_in_worldly_systems_forbidden_categorically, holdable).
narrative_ontology:cs_axiom_grounding('fda6d805-910f-4e1f-8938-04f3cb4a35f0', membership_in_worldly_systems_forbidden_categorically, deontological).
narrative_ontology:cs_axiom('fda6d805-910f-4e1f-8938-04f3cb4a35f0', secondary, off_grid_tools_permitted_when_functionally_isolated).
narrative_ontology:cs_axiom_status(off_grid_tools_permitted_when_functionally_isolated, holdable).
narrative_ontology:cs_axiom_grounding('fda6d805-910f-4e1f-8938-04f3cb4a35f0', off_grid_tools_permitted_when_functionally_isolated, instrumental).
narrative_ontology:cs_reference_frame('fda6d805-910f-4e1f-8938-04f3cb4a35f0', structural_nonentanglement_reference).
narrative_ontology:cs_drift_state('fda6d805-910f-4e1f-8938-04f3cb4a35f0', contemporary_networked_economy, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('fda6d805-910f-4e1f-8938-04f3cb4a35f0', '').
narrative_ontology:cs_kernel_id(gelassenheit_separation__principle_reading, gelassenheit_separation).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(gelassenheit_separation__principle_reading, ordained_ministers).
narrative_ontology:constraint_beneficiary(gelassenheit_separation__principle_reading, established_member_households).
narrative_ontology:constraint_victim(gelassenheit_separation__principle_reading, youth_approaching_baptism).
narrative_ontology:constraint_victim(gelassenheit_separation__principle_reading, dissenters_and_leavers).
narrative_ontology:constraint_victim(gelassenheit_separation__principle_reading, women_members).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(gelassenheit_separation__principle_reading, women_members).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Unpaid male officeholders (bishop, ministers, deacon), chosen by lot from the congregation, who interpret what counts as entanglement and administer the Ordnung through counsel, communion, and discipline. They decide case by case whether a solar array, a phone, a business, or an insurance policy is isolating or binding. Their standing depends on the Ordnung remaining authoritative, and leaving would cost them their office and their kin ties.
narrative_ontology:constraint_stakeholder(gelassenheit_separation__principle_reading, ordained_ministers, agenda_setter,
    institutional, generational, constrained, regional).

% Baptized members in good standing with farms, shops, and grown children. They receive the congregation's mutual aid in illness and disaster, eldercare, farm succession, and the labor of the next generation. The Ordnung's persistence protects what they have built and the people they love; they carry the same restrictions and would lose the community if they left.
narrative_ontology:constraint_stakeholder(gelassenheit_separation__principle_reading, established_member_households, beneficiary,
    organized, generational, identity_locked, regional).

% Teenagers and young adults raised inside, who must choose baptism into the Ordnung or departure. Baptism means no car ownership, no internet, no higher education, no commercial insurance, and submission to the congregation's discipline; departure means losing daily contact with family and familiar work. They have seen the outside during rumspringa but have no comparable schooling or network.
narrative_ontology:constraint_stakeholder(gelassenheit_separation__principle_reading, youth_approaching_baptism, payer,
    powerless, biographical, constrained, local).

% Members under discipline, excommunicated members, and those who have left. Formal shunning suspends table fellowship and can reach business dealings and family relationships, while ties of kin, work, and marriage remain, so exit is partial rather than clean. Many carry the community's judgments with them long after leaving.
narrative_ontology:constraint_stakeholder(gelassenheit_separation__principle_reading, dissenters_and_leavers, payer,
    powerless, biographical, trapped, local).

% Women carry much of the household economy, caregiving, and the transmission of the faith to children, and they receive the community's support in return. They cannot hold the ministry, and in most districts only baptized men vote on the Ordnung. The dress and household provisions apply to them more visibly than to men.
narrative_ontology:constraint_stakeholder(gelassenheit_separation__principle_reading, women_members, payer,
    moderate, biographical, constrained, regional).
narrative_ontology:stakeholder_secondary_role(gelassenheit_separation__principle_reading, women_members, beneficiary).

% Commercial insurers, lenders, and network operators would sell risk pooling, credit, and connectivity to members. They are kept out because membership in their pools and networks is exactly the entanglement the Ordnung exists to prevent; church aid and informal lending are the substitutes. They have no voice in the decision and lose a market.
narrative_ontology:constraint_stakeholder(gelassenheit_separation__principle_reading, outside_insurers_and_financial_institutions, excluded,
    powerful, biographical, mobile, national).

% Legislatures, school authorities, and courts decide how far the community's discipline and its exemptions are protected. They adjudicate compulsory schooling, Social Security and Medicare exemptions, child-welfare cases involving shunning, and utility rules for off-grid power. They hear testimony from members and from leavers and can alter the environment in which the Ordnung operates.
narrative_ontology:constraint_stakeholder(gelassenheit_separation__principle_reading, civil_authorities_and_courts, observer,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(gelassenheit_separation__principle_reading, established_member_households).
narrative_ontology:fixing_cost_class(gelassenheit_separation__principle_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a self-insuring, intergenerationally continuous congregation: risk is pooled inside the church rather than bought from outside institutions, land and work pass through known people, disputes are settled without lawyers, and a shared discipline holds a small agrarian community together without a state apparatus or a professional clergy.
% TRANSFER_FUNCTION: Moves labor, care, land, and deference toward established households and the ordained ministry, and moves autonomy, schooling, career options, and outside social ties away from youth, women, and dissenters. It also moves risk-bearing from commercial pools into the congregation's aid fund, so the cost of misfortune lands on the community rather than on an insurer.
% ABSENT_VOICES: Those who left or were shunned are absent from the deliberations that govern them, as are unbaptized youth and, in most districts, women, who do not vote on the Ordnung. Commercial counterparties are excluded by rule. Their objections would concern consent, the reach of shunning into family and business life, and the education cap.
% DISAPPEARANCE_RATIONALE: If the technology discipline vanished overnight, members would join commercial insurance pools and the electric grid, take wage work, buy cars and phones, send children to high school, and the church aid system along with the ministry's authority would lose their basis. Family life and the agrarian economy would reorganize around outside institutions within a generation.
% FOUNDING_PROBLEM: How a small, pacifist congregation can keep its faith and its mutual care across generations while living inside a modernizing economy that pulls members into wage labor, debt, commercial insurance, and mass media.
% FOUNDING_PROBLEM_CORROBORATION: The ordained ministry attests the problem is still live, citing technology pressure and defections. Outside historians and sociologists of religion, and leavers' own published accounts, attest that the economic half of the problem is largely settled against separation: most households now depend on non-farm work, tourism, and outside markets, and they argue the discipline has shifted from economic isolation toward household media and dress. No single outside authority adjudicates between these accounts.
narrative_ontology:disappearance_verdict(gelassenheit_separation__principle_reading, world_rearranges).
narrative_ontology:founding_problem_status(gelassenheit_separation__principle_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(gelassenheit_separation__principle_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(gelassenheit_separation__principle_reading, 'none', 1).
narrative_ontology:epsilon_provenance(gelassenheit_separation__principle_reading, 0.42, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(gelassenheit_separation__principle_reading_tests).
:- end_tests(gelassenheit_separation__principle_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate (0.42) rather than low: the Ordnung is a genuine mutual-aid and continuity structure, but the same machinery concentrates costs on the young, on women excluded from governance, and on those who dissent. Suppression is moderate (0.48) because enforcement runs through communion, family, and business rather than force, and exit exists but is relationally expensive. Theater is low-moderate (0.28): most of the discipline does real work (aid, dispute settlement, care), while a visible share of the markers (dress, buggy, beard) is boundary display that this reading itself treats as evidentiary rather than constitutive. Accessibility collapse is 0.55: alternatives exist outside but are hard to see, prepare for, and take without losing family. Resistance is 0.30, mostly from youth and dissenters plus sporadic outside legal pressure. The coordination type is declared as identity coordination because boundary maintenance is the dominant function; the warning that identity narratives are common cover stories is why the extraction metrics are authored independently and are not excused by that framing.
 *
 * PERSPECTIVAL GAP:
 *   From the ministry's seat the constraint is coordination: it protects a people from dependency and keeps the church able to care for its own. From the youth's seat it is an inherited schedule of costs whose exit requires losing the people who raised them. From the leaver's seat, shunning makes the same structure look like a trap that follows them out. From the insurer's seat it is a closed market. The engine computes these seats from power and exit; the authored claim does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   The ministry and established households are the structural beneficiaries: they administer and inherit the arrangement, so their directionality sits near the beneficiary end. Youth at baptism, dissenters and leavers, and women members are the targets: they carry the costs, and their exit options are constrained or trapped, which pushes d toward the full-target end. Commercial counterparties are excluded rather than coordinated, and courts are observers with analytical exit. No overrides are declared because the derivation from beneficiary and victim declarations plus exit options already distinguishes these seats.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem is contested, not dead: the congregation still solves the mutual-aid problem that insurance would otherwise solve, so the R5 mismatch consumer should not fire on a dead-plus-world_rearranges pair. The mandatrophy question is whether the separation discipline has outlived its function while the institution persists. Reading the Ordnung as pure rope would erase the costs borne by leavers and by women excluded from governance; reading it as pure snare would erase the genuine aid, consent, and community that many members receive. Tangled rope names both, because the same machinery coordinates and extracts. The receipt surface records the generational shape of that: gains accrue to established households, costs fall on youth, women, and leavers, and fixing is prohibitive because any change to the technology discipline splits the church.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_underdetermination,
    'Which reading of the gelassenheit_separation kernel actually governs a district''s Ordnung when the same technology decision can be justified by structural entanglement, by visible distinction, or by communal consequence?',
    'Compare Ordnung decisions and disciplinary cases across districts on technologies where the readings diverge: off-grid solar (permitted here, forbidden by the artifact reading if it looks worldly), a filtered internet terminal in a shop (forbidden here, possibly permitted by a consequence reading where the business cannot survive without it), and insurance (forbidden here as membership, possibly permitted by a consequence reading when church aid is exhausted).',
    'If districts'' decisions track appearance or communal consequence rather than entanglement, this reading describes a minority justification rather than the operative constraint, and the story''s type and epsilon should be reassigned to the reading the practice actually instantiates.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_underdetermination, conceptual, 'Which kernel reading the community''s actual practice instantiates.').

omega_variable(
    categorical_vs_consequential_prohibitions,
    'Are the internet and insurance bans categorical membership bans, as this reading claims, or consequence-based bans (pornography, business entanglement, erosion of mutual aid) that would lift if the consequences were controlled?',
    'Read Ordnung minutes and ministerial counsel for the stated grounds; compare districts that permit filtered business internet or that tolerate state-compelled health insurance. Test the counterfactual: would a perfectly filtered, isolated terminal, or a policy that pays only after church aid is exhausted, be permitted?',
    'If the bans are consequence-based, the distinguishing axiom of this reading is weaker than claimed and the constraint moves toward the consequence reading, which would make the authored epsilon too low.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(categorical_vs_consequential_prohibitions, empirical, 'Whether the flagship prohibitions rest on membership or on consequences.').

omega_variable(
    functional_isolation_possibility,
    'Can a household or business be functionally isolated when solar panels, batteries, inverters, and pneumatic parts come from outside supply chains and need outside expertise to install and repair?',
    'Trace the actual supply and service chains of permitted off-grid tools and count the outside relationships each carries: parts dealers, technicians, warranties, salvage, and financing.',
    'If no technology is functionally isolated, this reading''s permissions collapse in practice into the artifact reading''s test (only visibly distinct tools remain) or into an ever-narrowing set, and the lower epsilon attributed to this reading is not sustainable.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(functional_isolation_possibility, conceptual, 'Whether functional isolation is achievable in a supply-chain economy.').

omega_variable(
    suppression_mechanism_ambiguity,
    'Is the suppression members experience structural (formal discipline, shunning, economic limits) or internalized (Gelassenheit as self-surrendering formation that persists without external enforcement)?',
    'Follow leavers after exit: if the sense of judgment, guilt, and duty persists after membership ends, the mechanism is partly internalized. Compare districts with formal shunning against those with looser discipline.',
    'If internalized, effective suppression is higher than the structural measure suggests: the member carries the Ordnung after leaving, and the moderate suppression score understates the constraint.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_ambiguity, empirical, 'Structural versus internalized suppression in the discipline.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(gelassenheit_separation__principle_reading, 0, 60).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(gela_tr_t0, gelassenheit_separation__principle_reading, theater_ratio, 0, 0.14).
narrative_ontology:measurement(gela_tr_t12, gelassenheit_separation__principle_reading, theater_ratio, 12, 0.17).
narrative_ontology:measurement(gela_tr_t24, gelassenheit_separation__principle_reading, theater_ratio, 24, 0.2).
narrative_ontology:measurement(gela_tr_t36, gelassenheit_separation__principle_reading, theater_ratio, 36, 0.23).
narrative_ontology:measurement(gela_tr_t48, gelassenheit_separation__principle_reading, theater_ratio, 48, 0.25).
narrative_ontology:measurement(gela_tr_t60, gelassenheit_separation__principle_reading, theater_ratio, 60, 0.28).

% Extraction over time
narrative_ontology:measurement(gela_be_t0, gelassenheit_separation__principle_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(gela_be_t12, gelassenheit_separation__principle_reading, base_extractiveness, 12, 0.32).
narrative_ontology:measurement(gela_be_t24, gelassenheit_separation__principle_reading, base_extractiveness, 24, 0.35).
narrative_ontology:measurement(gela_be_t36, gelassenheit_separation__principle_reading, base_extractiveness, 36, 0.37).
narrative_ontology:measurement(gela_be_t48, gelassenheit_separation__principle_reading, base_extractiveness, 48, 0.39).
narrative_ontology:measurement(gela_be_t60, gelassenheit_separation__principle_reading, base_extractiveness, 60, 0.42).

% Suppression requirement over time
narrative_ontology:measurement(gela_su_t0, gelassenheit_separation__principle_reading, suppression_requirement, 0, 0.34).
narrative_ontology:measurement(gela_su_t12, gelassenheit_separation__principle_reading, suppression_requirement, 12, 0.37).
narrative_ontology:measurement(gela_su_t24, gelassenheit_separation__principle_reading, suppression_requirement, 24, 0.4).
narrative_ontology:measurement(gela_su_t36, gelassenheit_separation__principle_reading, suppression_requirement, 36, 0.43).
narrative_ontology:measurement(gela_su_t48, gelassenheit_separation__principle_reading, suppression_requirement, 48, 0.45).
narrative_ontology:measurement(gela_su_t60, gelassenheit_separation__principle_reading, suppression_requirement, 60, 0.48).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(gelassenheit_separation__principle_reading, identity_coordination).
narrative_ontology:affects_constraint(gelassenheit_separation__principle_reading, gelassenheit_separation__artifact_reading).
narrative_ontology:affects_constraint(gelassenheit_separation__principle_reading, gelassenheit_separation__consequence_reading).

% DUAL FORMULATION NOTE:
% Family decomposition of the gelassenheit_separation kernel: one persisting commitment (separation from the world) read three ways, each reading a separate constraint with its own epsilon. The artifact reading locates separation in visible distinction from English society and forbids technology that resembles worldly artifacts regardless of function; it should carry the highest epsilon of the family because its criterion is decoupled from what the community actually needs and is sustained by marker policing. The consequence reading locates separation in communal effect (visiting, mutual aid, rootedness) and should sit in the middle. This principle reading locates separation in structural entanglement, permits off-grid solar and pneumatic tools, and forbids internet and insurance regardless of isolation; it should carry the lowest epsilon because its criterion tracks the community's real interest in independence from outside systems. The three share the same enforcement machinery (the Ordnung, communion, shunning), which is why they are readings of one kernel rather than unrelated constraints. This story influences the artifact reading's legitimacy by redescribing its markers as evidentiary, and coexists with the consequence reading as a rival functional criterion.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
