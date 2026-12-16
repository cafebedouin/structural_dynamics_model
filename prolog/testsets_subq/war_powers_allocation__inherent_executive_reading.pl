% ============================================================================
% CONSTRAINT STORY: war_powers_allocation__inherent_executive_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_war_powers_allocation__inherent_executive_reading, []).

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
 *   constraint_id: war_powers_allocation__inherent_executive_reading
 *   human_readable: Inherent Executive Authority to Deploy Force Without Prior Congressional Authorization
 *   domain: constitutional law / separation of powers / war powers
 *
 * SUMMARY:
 *   The president, as commander-in-chief, claims inherent constitutional
 *   authority to deploy military force in defense of national interests
 *   without prior congressional authorization. The claim is operationalized
 *   through the Article II commander-in-chief clause, executive legal
 *   opinions, and the standing military establishment: once the president
 *   decides, force is deployed, Congress is notified after the fact, and its
 *   appropriations power funds what it did not authorize. The constraint is a
 *   governance arrangement with a real coordination function (single command,
 *   rapid response) and a measurable transfer of the war-making decision from
 *   the legislature to the executive.
 *
 * KEY AGENTS:
 *   - president_as_commander_in_chief: agenda-setter (institutional/arbitrage) â holds and interprets plenary Article II authority over hostilities initiation
 *   - defense_department_command: beneficiary and secondary payer (institutional/constrained) â executes operations, gains latitude and resources, absorbs personnel risk
 *   - office_of_legal_counsel: agenda-setter (organized/constrained) â produces the legal opinions that authorize unilateral force
 *   - congress_as_warmaking_body: payer (institutional/constrained) â loses the authorization gate, retains appropriations as ex post ratification
 *   - deployed_service_members: payer (powerless/trapped) â bear the physical risk of deployments they did not vote on
 *   - targeted_foreign_populations: payer and excluded (powerless/trapped) â bear the force with no constitutional voice
 *   - federal_courts: observer (institutional/analytical) â declines review through political question and standing doctrine
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(war_powers_allocation__inherent_executive_reading, 0.71).
domain_priors:suppression_score(war_powers_allocation__inherent_executive_reading, 0.55).
domain_priors:theater_ratio(war_powers_allocation__inherent_executive_reading, 0.58).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(war_powers_allocation__inherent_executive_reading, extractiveness, 0.71).
narrative_ontology:constraint_metric(war_powers_allocation__inherent_executive_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(war_powers_allocation__inherent_executive_reading, theater_ratio, 0.58).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(war_powers_allocation__inherent_executive_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(war_powers_allocation__inherent_executive_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(war_powers_allocation__inherent_executive_reading, tangled_rope).
narrative_ontology:human_readable(war_powers_allocation__inherent_executive_reading, "Inherent Executive Authority to Deploy Force Without Prior Congressional Authorization").
narrative_ontology:topic_domain(war_powers_allocation__inherent_executive_reading, "constitutional law / separation of powers / war powers").

domain_priors:requires_active_enforcement(war_powers_allocation__inherent_executive_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(war_powers_allocation__inherent_executive_reading, 'b0b6eb90-dc1d-4112-abca-b61d1c8d27eb').
narrative_ontology:cs_kernel_codification('b0b6eb90-dc1d-4112-abca-b61d1c8d27eb', fixed_text).
narrative_ontology:cs_authority_grounding('b0b6eb90-dc1d-4112-abca-b61d1c8d27eb', lineage).
narrative_ontology:cs_interpretation_layer_present('b0b6eb90-dc1d-4112-abca-b61d1c8d27eb').
narrative_ontology:cs_reading_relation('b0b6eb90-dc1d-4112-abca-b61d1c8d27eb', war_powers_allocation__congressional_primacy_reading, forecloses).
narrative_ontology:cs_reading_relation('b0b6eb90-dc1d-4112-abca-b61d1c8d27eb', war_powers_allocation__functional_accommodation_reading, influences).
narrative_ontology:cs_axiom('b0b6eb90-dc1d-4112-abca-b61d1c8d27eb', foundational, article_ii_plenary_hostilities_authority).
narrative_ontology:cs_axiom_status(article_ii_plenary_hostilities_authority, holdable).
narrative_ontology:cs_axiom_grounding('b0b6eb90-dc1d-4112-abca-b61d1c8d27eb', article_ii_plenary_hostilities_authority, conventional).
narrative_ontology:cs_axiom('b0b6eb90-dc1d-4112-abca-b61d1c8d27eb', foundational, authorization_is_prudential_not_constitutional).
narrative_ontology:cs_axiom_status(authorization_is_prudential_not_constitutional, holdable).
narrative_ontology:cs_axiom_grounding('b0b6eb90-dc1d-4112-abca-b61d1c8d27eb', authorization_is_prudential_not_constitutional, instrumental).
narrative_ontology:cs_axiom('b0b6eb90-dc1d-4112-abca-b61d1c8d27eb', secondary, appropriations_ratify_unauthorized_operations).
narrative_ontology:cs_axiom_status(appropriations_ratify_unauthorized_operations, holdable).
narrative_ontology:cs_axiom_grounding('b0b6eb90-dc1d-4112-abca-b61d1c8d27eb', appropriations_ratify_unauthorized_operations, conventional).
narrative_ontology:cs_reference_frame('b0b6eb90-dc1d-4112-abca-b61d1c8d27eb', presidential_command_preeminence).
narrative_ontology:cs_drift_state('b0b6eb90-dc1d-4112-abca-b61d1c8d27eb', contemporary_war_powers_codification_era, gap(repudiation_pressure, substantial, true)).
narrative_ontology:cs_created_at('b0b6eb90-dc1d-4112-abca-b61d1c8d27eb', '').
narrative_ontology:cs_kernel_id(war_powers_allocation__inherent_executive_reading, war_powers_allocation).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(war_powers_allocation__inherent_executive_reading, president_as_commander_in_chief).
narrative_ontology:constraint_beneficiary(war_powers_allocation__inherent_executive_reading, defense_department_command).
narrative_ontology:constraint_victim(war_powers_allocation__inherent_executive_reading, congress_as_warmaking_body).
narrative_ontology:constraint_victim(war_powers_allocation__inherent_executive_reading, deployed_service_members).
narrative_ontology:constraint_victim(war_powers_allocation__inherent_executive_reading, targeted_foreign_populations).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(war_powers_allocation__inherent_executive_reading, defense_department_command).
narrative_ontology:constraint_vindicates(war_powers_allocation__inherent_executive_reading, commander_in_chief_plenary_authority).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Holds the commander-in-chief power and reads it as plenary authority over the initiation of hostilities. Decides whether to deploy force, whether to notify Congress before or after, and whether to seek authorization when it is politically useful. Each operation becomes precedent for the next, and the office can choose among unilateral action, retroactive notification, and formal authorization as circumstances favor.
narrative_ontology:constraint_stakeholder(war_powers_allocation__inherent_executive_reading, president_as_commander_in_chief, agenda_setter,
    institutional, biographical, arbitrage, global).

% Executes the operations ordered under the inherent-authority reading. Gains budget, operational latitude, and institutional standing from being the instrument of presidential initiative, while its personnel absorb the physical risks. It does not set the constitutional interpretation, but it depends on that interpretation for the freedom to plan and act without waiting for a congressional vote.
narrative_ontology:constraint_stakeholder(war_powers_allocation__inherent_executive_reading, defense_department_command, beneficiary,
    institutional, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(war_powers_allocation__inherent_executive_reading, defense_department_command, payer).

% Writes the legal opinions that convert the commander-in-chief clause into operational authority: it reads Article II as plenary over hostilities initiation and treats the War Powers Resolution's restrictions as an unconstitutional infringement. Its lawyers work inside the executive's institutional identity, and departing from the office's settled interpretive line would mean leaving the office.
narrative_ontology:constraint_stakeholder(war_powers_allocation__inherent_executive_reading, office_of_legal_counsel, agenda_setter,
    organized, biographical, constrained, national).

% Holds the Article I war-declaring and funding powers, but under this reading its authorization is a courtesy and its appropriations are the only remaining check. It is notified after deployments begin, funds operations it did not authorize, and can assert itself only through resolutions subject to veto or through defunding votes that carry heavy electoral risk.
narrative_ontology:constraint_stakeholder(war_powers_allocation__inherent_executive_reading, congress_as_warmaking_body, payer,
    institutional, generational, constrained, national).

% Carry the physical and legal risks of operations ordered without prior congressional authorization. They have no vote on the deployment, cannot exit once ordered, and bear the consequences of a decision they did not make. Their service is the currency in which the political costs of unilateral war are paid.
narrative_ontology:constraint_stakeholder(war_powers_allocation__inherent_executive_reading, deployed_service_members, payer,
    powerless, immediate, trapped, global).

% Live under force projected by operations they have no voice in authorizing or contesting. They are outside the constitutional constituency entirely: neither the president nor Congress represents them, and the deliberation the war powers clauses were meant to force never includes them.
narrative_ontology:constraint_stakeholder(war_powers_allocation__inherent_executive_reading, targeted_foreign_populations, payer,
    powerless, immediate, trapped, global).
narrative_ontology:stakeholder_secondary_role(war_powers_allocation__inherent_executive_reading, targeted_foreign_populations, excluded).

% Would adjudicate whether unilateral hostilities violate the Constitution or the War Powers Resolution, but has largely declined through the political question doctrine and standing barriers. It observes the allocation without enforcing it, leaving the executive's interpretation effectively unreviewed.
narrative_ontology:constraint_stakeholder(war_powers_allocation__inherent_executive_reading, federal_courts, observer,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(war_powers_allocation__inherent_executive_reading, president_as_commander_in_chief).
narrative_ontology:fixing_cost_class(war_powers_allocation__inherent_executive_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: The United States has one commander of the armed forces: a single chain of command, unified operational planning, and one accountable decision-maker for military action. The inherent-authority reading locates that function in Article II and treats speed of decision as part of the function itself.
% TRANSFER_FUNCTION: Moves the war-making decision (the authority to initiate hostilities) from Congress to the president, and moves the political risk of war from the legislature to the executive. Congress keeps appropriations; funding an operation it did not authorize converts its check into ex post ratification, so money flows to the military instrument while legitimacy flows from the legislature to the executive.
% ABSENT_VOICES: The populations subjected to force are absent from the constitutional conversation entirely, and deployed service members have no vote on the operations that put them at risk. Within the constitutional process, Congress's own voice is procedurally present but structurally overridden.
% DISAPPEARANCE_RATIONALE: If prior authorization became a hard requirement overnight, unilateral deployments would have to be authorized in advance, the tempo of operations would change, and the executive's bargaining position with Congress would collapse. The armed forces would still exist and command would remain unified, but the decision path and the distribution of war-making authority would reorganize.
% FOUNDING_PROBLEM: Provide for the common defense with speed and unity of command while preventing a war-making executive: the Framers divided the powers so that Congress declares and funds war while the president commands, a division meant to make war deliberate and defense prompt.
% FOUNDING_PROBLEM_CORROBORATION: The executive attests the problem is live, citing threat tempo and Article II. Outside the benefiting parties, congressional war-powers scholars, the War Powers Resolution's legislative findings, and the Framers' convention records support the deliberative reading. No court has adjudicated the merits, so corroboration is historical and legislative rather than judicial.
narrative_ontology:disappearance_verdict(war_powers_allocation__inherent_executive_reading, world_rearranges).
narrative_ontology:founding_problem_status(war_powers_allocation__inherent_executive_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(war_powers_allocation__inherent_executive_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(war_powers_allocation__inherent_executive_reading, 'none', 1).
narrative_ontology:epsilon_provenance(war_powers_allocation__inherent_executive_reading, 0.71, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(war_powers_allocation__inherent_executive_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(war_powers_allocation__inherent_executive_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(war_powers_allocation__inherent_executive_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is high (0.71 at the end of the interval) because the arrangement transfers a constitutional power from the branch that holds it to the branch that exercises it, and because the transferred power commits blood and treasure the legislature does not vote on. Suppression is moderate (0.55): the constraint does not coerce the executive, whose action it authorizes, but it must hold down the legislative alternative, and it does so through veto bargaining, judicial abstention, and the standing military. Theater is substantial and rising (0.58): War Powers reports, consultation briefings, and authorization votes function increasingly as ritual cover for decisions already made. Accessibility collapse is moderate (0.50) because congressional authorization remains formally available as an alternative, and resistance is substantial (0.60) because Congress, scholars, and some courts periodically contest the reading. The claimed type is tangled rope: a genuine coordination function (unified command and rapid response) and an asymmetric extraction (the war power and its costs) run through the same structure. Fixing the arrangement would require constitutional amendment or sustained judicial enforcement plus executive compliance, which is why the fixing-cost class is prohibitive.
 *
 * PERSPECTIVAL GAP:
 *   From the president's seat the arrangement is coordination administered for national defense; from Congress's seat the same structure is extraction of its Article I authority; from a deployed service member's seat it is command with no exit; from a targeted population's seat it is pure force without voice. The engine computes these per-seat divergences from the declared power and exit options, and the claimed type does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   The president and the defense command are beneficiaries: the constraint subsidizes their authority and operational latitude, so their directionality sits near the beneficiary end. Congress is the principal target: it bears the loss of its war-declaring role while retaining the fiscal cost, and its constrained exit options push directionality toward the target end. Service members and targeted populations are full targets: they bear the physical costs and are trapped. The legal advisory office is an agenda-setter with constrained exit, and the courts are analytical observers.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate question is whether the founding problem (deliberative war entry) is dead while the arrangement persists. If the problem is dead, the constraint is a piton-like performance maintained by War Powers reports and consultation rituals; if it is live, the arrangement is a coordination mechanism under stress. The classification does not settle that question: it records the extractive and theatrical metrics that distinguish the two, and the genealogy fields carry the parties' dispute. What the classification prevents is the executive's own framing being taken as the measurement.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_identity,
    'Which reading of the war_powers_allocation kernel is this constraint, and what would the sibling readings change structurally?',
    'Compare this story with the congressional_primacy and functional_accommodation readings: the disagreement is located in the constitutional status of prior authorization, which moves Congress between payer and agenda-setter and moves extractiveness for the standing arrangement.',
    'If the kernel is read as requiring authorization, the arrangement''s extractiveness drops and the presidency''s directionality moves toward symmetry; under this reading the executive stays near the beneficiary end.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_identity, conceptual, 'Committer record: this is the inherent_executive_reading of the war_powers_allocation kernel.').

omega_variable(
    coordination_extraction_separability,
    'Is the speed and unity-of-command function separable from unilateral discretion?',
    'Compare operations that were authorized promptly (Gulf War 1991, Afghanistan AUMF 2001) with operations initiated without authorization (Korea, Vietnam, Kosovo, Libya): if authorization can be fast, the coordination justification for inherent authority weakens.',
    'If separable, the extraction is not the price of coordination and the constraint is closer to pure extraction; if inseparable, part of extractiveness is the cost of the coordination itself.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(coordination_extraction_separability, empirical, 'Whether military speed requires unilateral initiation.').

omega_variable(
    appropriations_ratification_ambiguity,
    'Does congressional funding of unauthorized operations constitute tacit authorization or coerced ratification?',
    'Examine legislative history and amendment votes: if members repeatedly attempt to end operations and are outvoted or vetoed, funding is coerced ratification rather than authorization.',
    'If ratification, Congress''s directionality moves toward the full-target end and the coordination story for appropriations collapses; if authorization, Congress remains a partial agenda-setter.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(appropriations_ratification_ambiguity, empirical, 'Whether appropriations convert into authorization.').

omega_variable(
    threat_tempo_empirical_claim,
    'Would prior authorization fatally delay defense?',
    'Measure decision timelines in authorized versus unauthorized operations, and examine whether expedited or retroactive authorization mechanisms can preserve deliberation without delay.',
    'If authorization can be prompt, the inherent reading''s instrumental axiom loses force and the constraint becomes more extractive; if delay is fatal, the coordination function is confirmed.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(threat_tempo_empirical_claim, empirical, 'The empirical premise that deliberation costs defense.').

omega_variable(
    judicial_review_availability,
    'Would courts enforce a war powers limit if presented with a clear case?',
    'Track political-question and standing rulings in war powers litigation (for example Smith v. Obama on Libya) against other emergency-powers cases where courts intervened.',
    'If judicial enforcement is unavailable, suppression is effectively higher than the statutory picture suggests and the legislative check is only political.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(judicial_review_availability, empirical, 'Whether the judicial seat is a real check or an observer.').

omega_variable(
    suppression_mechanism_structural_or_internalized,
    'Is congressional acquiescence structural or internalized?',
    'Roll-call and interview analysis: if members oppose operations privately but vote to fund them publicly, the constraint is structural; if they believe authorization is genuinely unnecessary, the norm has been internalized.',
    'If internalized, effective suppression is higher than the structural measure suggests; if structural, a change in electoral incentives would reopen the check.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_structural_or_internalized, empirical, 'Structural versus internalized suppression of the legislative alternative.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(war_powers_allocation__inherent_executive_reading, 1789, 2024).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(war__tr_t1789, war_powers_allocation__inherent_executive_reading, theater_ratio, 1789, 0.1).
narrative_ontology:measurement(war__tr_t1861, war_powers_allocation__inherent_executive_reading, theater_ratio, 1861, 0.22).
narrative_ontology:measurement(war__tr_t1942, war_powers_allocation__inherent_executive_reading, theater_ratio, 1942, 0.28).
narrative_ontology:measurement(war__tr_t1973, war_powers_allocation__inherent_executive_reading, theater_ratio, 1973, 0.35).
narrative_ontology:measurement(war__tr_t2001, war_powers_allocation__inherent_executive_reading, theater_ratio, 2001, 0.5).
narrative_ontology:measurement(war__tr_t2024, war_powers_allocation__inherent_executive_reading, theater_ratio, 2024, 0.58).

% Extraction over time
narrative_ontology:measurement(war__be_t1789, war_powers_allocation__inherent_executive_reading, base_extractiveness, 1789, 0.22).
narrative_ontology:measurement(war__be_t1861, war_powers_allocation__inherent_executive_reading, base_extractiveness, 1861, 0.45).
narrative_ontology:measurement(war__be_t1942, war_powers_allocation__inherent_executive_reading, base_extractiveness, 1942, 0.55).
narrative_ontology:measurement(war__be_t1973, war_powers_allocation__inherent_executive_reading, base_extractiveness, 1973, 0.48).
narrative_ontology:measurement(war__be_t2001, war_powers_allocation__inherent_executive_reading, base_extractiveness, 2001, 0.64).
narrative_ontology:measurement(war__be_t2024, war_powers_allocation__inherent_executive_reading, base_extractiveness, 2024, 0.71).

% Suppression requirement over time
narrative_ontology:measurement(war__su_t1789, war_powers_allocation__inherent_executive_reading, suppression_requirement, 1789, 0.12).
narrative_ontology:measurement(war__su_t1861, war_powers_allocation__inherent_executive_reading, suppression_requirement, 1861, 0.35).
narrative_ontology:measurement(war__su_t1942, war_powers_allocation__inherent_executive_reading, suppression_requirement, 1942, 0.68).
narrative_ontology:measurement(war__su_t1973, war_powers_allocation__inherent_executive_reading, suppression_requirement, 1973, 0.5).
narrative_ontology:measurement(war__su_t2001, war_powers_allocation__inherent_executive_reading, suppression_requirement, 2001, 0.72).
narrative_ontology:measurement(war__su_t2024, war_powers_allocation__inherent_executive_reading, suppression_requirement, 2024, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(war_powers_allocation__inherent_executive_reading, enforcement_mechanism).

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
