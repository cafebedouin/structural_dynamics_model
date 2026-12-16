% ============================================================================
% CONSTRAINT STORY: second_amendment_boundary__individual_right_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-26
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_second_amendment_boundary__individual_right_reading, []).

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
 *   constraint_id: second_amendment_boundary__individual_right_reading
 *   human_readable: Second Amendment Individual-Right Boundary (operative-clause reading)
 *   domain: legal/constitutional/political
 *
 * SUMMARY:
 *   This constraint is the individual-right reading of the Second Amendment:
 *   the operative clause ('the right of the people to keep and bear Arms,
 *   shall not be infringed') establishes a pre-existing individual right, and
 *   the prefatory militia clause states one purpose for that right without
 *   limiting its scope. It became the Supreme Court's holding in District of
 *   Columbia v. Heller (2008), was extended in Bruen (2022) into a
 *   historical-tradition test that struck down discretionary carry licensing,
 *   and was partially bounded in Rahimi (2024) on disarmament of dangerous
 *   persons. The story records the structural shape: the reading coordinates
 *   a genuine legal baseline and protects a private domain, while the costs
 *   of protected availability fall asymmetrically on people who are not
 *   parties to the constitutional conversation.
 *
 * KEY AGENTS:
 *   - us_supreme_court: agenda setter (institutional/analytical) â administers and settles the boundary
 *   - firearms_manufacturers_and_dealers: beneficiary (powerful/arbitrage) â market shielded from regulation
 *   - gun_rights_advocacy_organizations: beneficiary + secondary agenda setter (organized/mobile) â litigate and mobilize
 *   - lawful_firearm_owners: beneficiary (organized/constrained) â possess the protected right, unevenly realized
 *   - state_legislatures_regulating_firearms: payer (institutional/constrained) â regulatory authority curtailed, litigation costs imposed
 *   - mass_shooting_victims: payer (powerless/trapped) â bear lethal externalities, no standing
 *   - domestic_violence_victims: payer (powerless/constrained) â bear amplified lethality, blocked exit
 *   - people_at_risk_of_firearm_suicide: payer (powerless/trapped) â bear means-availability lethality
 *   - high_homicide_rate_communities: payer (powerless/constrained) â bear daily violence costs without legal resources
 *   - international_human_rights_monitors: excluded (organized/analytical) â no standing in the domestic conversation
 *   - constitutional_law_scholars: analytical observer
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(second_amendment_boundary__individual_right_reading, 0.58).
domain_priors:suppression_score(second_amendment_boundary__individual_right_reading, 0.6).
domain_priors:theater_ratio(second_amendment_boundary__individual_right_reading, 0.38).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(second_amendment_boundary__individual_right_reading, extractiveness, 0.58).
narrative_ontology:constraint_metric(second_amendment_boundary__individual_right_reading, suppression_requirement, 0.6).
narrative_ontology:constraint_metric(second_amendment_boundary__individual_right_reading, theater_ratio, 0.38).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(second_amendment_boundary__individual_right_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(second_amendment_boundary__individual_right_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(second_amendment_boundary__individual_right_reading, tangled_rope).
narrative_ontology:human_readable(second_amendment_boundary__individual_right_reading, "Second Amendment Individual-Right Boundary (operative-clause reading)").
narrative_ontology:topic_domain(second_amendment_boundary__individual_right_reading, "legal/constitutional/political").

domain_priors:requires_active_enforcement(second_amendment_boundary__individual_right_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(second_amendment_boundary__individual_right_reading, 'e32a2bdf-b537-40c1-9ef6-fe622fea8cf1').
narrative_ontology:cs_kernel_codification('e32a2bdf-b537-40c1-9ef6-fe622fea8cf1', fixed_text).
narrative_ontology:cs_authority_grounding('e32a2bdf-b537-40c1-9ef6-fe622fea8cf1', lineage).
narrative_ontology:cs_interpretation_layer_present('e32a2bdf-b537-40c1-9ef6-fe622fea8cf1').
narrative_ontology:cs_reading_relation('e32a2bdf-b537-40c1-9ef6-fe622fea8cf1', second_amendment_boundary__militia_conditioned_reading, coexists_with).
narrative_ontology:cs_reading_relation('e32a2bdf-b537-40c1-9ef6-fe622fea8cf1', second_amendment_boundary__insurrectionist_reading, influences).
narrative_ontology:cs_axiom('e32a2bdf-b537-40c1-9ef6-fe622fea8cf1', foundational, operative_clause_secures_preexisting_individual_right).
narrative_ontology:cs_axiom_status(operative_clause_secures_preexisting_individual_right, holdable).
narrative_ontology:cs_axiom_grounding('e32a2bdf-b537-40c1-9ef6-fe622fea8cf1', operative_clause_secures_preexisting_individual_right, deontological).
narrative_ontology:cs_axiom('e32a2bdf-b537-40c1-9ef6-fe622fea8cf1', foundational, prefatory_clause_states_purpose_without_limiting_scope).
narrative_ontology:cs_axiom_status(prefatory_clause_states_purpose_without_limiting_scope, holdable).
narrative_ontology:cs_axiom_grounding('e32a2bdf-b537-40c1-9ef6-fe622fea8cf1', prefatory_clause_states_purpose_without_limiting_scope, conventional).
narrative_ontology:cs_reference_frame('e32a2bdf-b537-40c1-9ef6-fe622fea8cf1', preexisting_individual_right_baseline).
narrative_ontology:cs_drift_state('e32a2bdf-b537-40c1-9ef6-fe622fea8cf1', post_bruen_backlash_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('e32a2bdf-b537-40c1-9ef6-fe622fea8cf1', '').
narrative_ontology:cs_kernel_id(second_amendment_boundary__individual_right_reading, second_amendment_boundary).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(second_amendment_boundary__individual_right_reading, lawful_firearm_owners).
narrative_ontology:constraint_beneficiary(second_amendment_boundary__individual_right_reading, firearms_manufacturers_and_dealers).
narrative_ontology:constraint_beneficiary(second_amendment_boundary__individual_right_reading, gun_rights_advocacy_organizations).
narrative_ontology:constraint_victim(second_amendment_boundary__individual_right_reading, mass_shooting_victims).
narrative_ontology:constraint_victim(second_amendment_boundary__individual_right_reading, domestic_violence_victims).
narrative_ontology:constraint_victim(second_amendment_boundary__individual_right_reading, people_at_risk_of_firearm_suicide).
narrative_ontology:constraint_victim(second_amendment_boundary__individual_right_reading, high_homicide_rate_communities).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(second_amendment_boundary__individual_right_reading, state_legislatures_regulating_firearms).
narrative_ontology:constraint_vindicates(second_amendment_boundary__individual_right_reading, individual_self_defense_doctrine).
narrative_ontology:constraint_vindicates(second_amendment_boundary__individual_right_reading, operative_clause_textualism).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Interprets the clause and sets the boundary: which regulations survive, which are struck down, and how lower courts must reason. Its authority is final within the federal system, and its institutional stake is in the durability and perceived legitimacy of its own settlement. It hears the cases that advocacy organizations and state regulators bring.
narrative_ontology:constraint_stakeholder(second_amendment_boundary__individual_right_reading, us_supreme_court, agenda_setter,
    institutional, generational, analytical, national).

% Make and sell firearms. The reading keeps much of the ordinary consumer-product regulatory toolkit (design mandates, marketing restrictions, broad liability) off their business, so a protected demand base is also a protected market position. They can shift manufacturing, sales, and litigation strategy across state lines and jurisdictions.
narrative_ontology:constraint_stakeholder(second_amendment_boundary__individual_right_reading, firearms_manufacturers_and_dealers, beneficiary,
    powerful, generational, arbitrage, global).

% Litigate, lobby, and mobilize members. They select test cases, fund counsel, shape judicial appointments, and claim to speak for owners. Membership, donations, and political influence flow to them as the doctrine expands, and they set much of the litigation agenda the Court responds to.
narrative_ontology:constraint_stakeholder(second_amendment_boundary__individual_right_reading, gun_rights_advocacy_organizations, beneficiary,
    organized, biographical, mobile, national).
narrative_ontology:stakeholder_secondary_role(second_amendment_boundary__individual_right_reading, gun_rights_advocacy_organizations, agenda_setter).

% People who keep firearms for self-defense, sport, and collecting. The reading makes their possession a protected domain, so licensing, bans, and storage mandates must justify themselves against a constitutional baseline. The benefit is unevenly realized: owners in permissive states get it fully, owners in restrictive states still face extensive regulation, and their interests are represented in court mostly by advocacy organizations rather than by themselves.
narrative_ontology:constraint_stakeholder(second_amendment_boundary__individual_right_reading, lawful_firearm_owners, beneficiary,
    organized, biographical, constrained, national).

% Enact and enforce licensing, background checks, capacity limits, storage rules, and prohibitions, then defend them in court. The reading curtails their authority, imposes litigation costs, and leaves them carrying public-safety responsibilities they cannot fully discharge with the instruments available. They can keep testing the boundary, pursue amendment, or shift to other policy tools.
narrative_ontology:constraint_stakeholder(second_amendment_boundary__individual_right_reading, state_legislatures_regulating_firearms, payer,
    institutional, generational, constrained, national).

% Survivors and the families of people killed in mass shootings. They bear injury, grief, medical debt, and lasting trauma; the availability of high-capacity weapons is what makes the harm so lethal, and the constitutional baseline helps keep that availability open. They have no standing to defend firearms regulations in court, and their civil options against manufacturers and sellers are narrow.
narrative_ontology:constraint_stakeholder(second_amendment_boundary__individual_right_reading, mass_shooting_victims, payer,
    powerless, biographical, trapped, national).

% People controlled by abusive partners. A firearm in the home multiplies the lethality of domestic violence, and protective-order disarmament is among the regulatory tools the constitutional baseline constrains. Their exit is blocked by economic dependency, fear, and the coercive relationship itself; the availability question is not one they can opt out of.
narrative_ontology:constraint_stakeholder(second_amendment_boundary__individual_right_reading, domestic_violence_victims, payer,
    powerless, biographical, constrained, national).

% People in suicidal crisis who have access to a firearm. Firearm attempts are far more lethal than other methods, so waiting periods, storage rules, and extreme-risk orders are the instruments that matter. They are unorganized, absent from litigation, and their stake is in the lethality of the means available at the worst moment.
narrative_ontology:constraint_stakeholder(second_amendment_boundary__individual_right_reading, people_at_risk_of_firearm_suicide, payer,
    powerless, immediate, trapped, national).

% Residents of neighborhoods with elevated gun homicide. They carry the daily cost of availability without the political or legal resources to litigate, and they are subject to both the violence and the enforcement apparatus. Local regulations they might support are constrained by the same baseline, while the market that supplies the weapons operates largely elsewhere.
narrative_ontology:constraint_stakeholder(second_amendment_boundary__individual_right_reading, high_homicide_rate_communities, payer,
    powerless, biographical, constrained, regional).

% Treaty bodies and comparative constitutional courts that would assess US firearms policy against international human rights standards. They have no standing in US courts and their observations do not enter the domestic constitutional conversation; they can publish findings but cannot alter the rule.
narrative_ontology:constraint_stakeholder(second_amendment_boundary__individual_right_reading, international_human_rights_monitors, excluded,
    organized, generational, analytical, global).

% Analyze the doctrine's consistency with text, history, and precedent from outside the litigation stakes. They neither collect from nor pay into the arrangement, though their work shapes the legitimacy conditions under which the reading operates.
narrative_ontology:constraint_stakeholder(second_amendment_boundary__individual_right_reading, constitutional_law_scholars, observer,
    analytical, biographical, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(second_amendment_boundary__individual_right_reading, firearms_manufacturers_and_dealers).
narrative_ontology:fixing_cost_class(second_amendment_boundary__individual_right_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Settles ex ante what government may not do to law-abiding possessors, giving courts a rule of decision and owners, legislators, and enforcers a shared baseline; it also preserves a citizen capability for self-defense where state protection is absent. The coordination is genuine: a predictable limit on government is a public good that non-owners also rely on.
% TRANSFER_FUNCTION: Moves regulatory authority from legislatures to courts and a protected private market; moves the costs of firearm availability (injury, homicide, suicide lethality) onto victims and communities who bear them involuntarily; and moves revenue, members, and political power to manufacturers, dealers, and advocacy organizations.
% ABSENT_VOICES: Gun-violence decedents cannot testify; survivors' families, residents of high-homicide neighborhoods, people in suicidal crisis, and international monitors have no seat or standing in the constitutional conversation. Gun-control organizations do speak, but through legislatures and amicus briefs rather than as rights-holders, and public-health evidence about firearms was for decades underfunded by statutory restriction.
% DISAPPEARANCE_RATIONALE: If the individual-right reading vanished overnight, the constitutional barrier to registration, licensing, capacity limits, and bans would fall within a legislative session; currently invalidated regulations would be re-enacted and litigated under a different standard; the firearms market would lose its constitutional shield; the advocacy organizations' litigation agenda would collapse and victims' groups would gain legal traction. The world does not stay the same.
% FOUNDING_PROBLEM: That the new federal government, with a standing army, could disarm the state militias and the populace; ratification politics demanded a textual guarantee against federal disarmament, drawing on the English tradition of a subject's right to arms and on republican fear of standing armies.
% FOUNDING_PROBLEM_CORROBORATION: Legal historians outside the groups that gain from the reading, across gun-rights and gun-control academic traditions, attest the founding-era militia and disarmament context. The Supreme Court majority attests a self-defense purpose from the text's own history, while dissenting historians attest that the founding generation understood the right through militia service and that the organized militia is now obsolete, leaving a shifted mandate. No party outside the groups that gain from the reading attests that the founders understood a private right wholly unconnected to militia service.
narrative_ontology:disappearance_verdict(second_amendment_boundary__individual_right_reading, world_rearranges).
narrative_ontology:founding_problem_status(second_amendment_boundary__individual_right_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(second_amendment_boundary__individual_right_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(second_amendment_boundary__individual_right_reading, 'none', 1).
narrative_ontology:epsilon_provenance(second_amendment_boundary__individual_right_reading, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(second_amendment_boundary__individual_right_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(second_amendment_boundary__individual_right_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(second_amendment_boundary__individual_right_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Claimed type is tangled_rope from the authoring seat: the constraint solves a real coordination problem (a stable legal baseline and a defensible self-defense capability) and through the same structure imposes asymmetric costs on a victim set, and it requires active enforcement through litigation, judicial appointments, and statutory preemption. The reading's own partisans would claim rope or mountain; victim-side critics would claim snare; the metrics are authored independently of all three. Extractiveness 0.58 is substantial because the victim costs are real and involuntary, but not maximal because protected possession also delivers genuine defensive benefit and the causal share attributable to the legal shield rather than independent social factors is uncertain. Suppression 0.60 reflects that the constraint operates by invalidating democratic regulatory choices rather than by persuading their authors. Theater 0.38: the militia purpose language is maintained even as the operative function is individual self-defense and, increasingly, market protection. Accessibility collapse 0.50: regulatory alternatives remain available elsewhere but are blocked constitutionally here. Resistance 0.60: organized counter-mobilization by states, advocacy groups, and victims' organizations. The three tracked series share one grid of eight time points (1939, 1968, 1975, 1990, 2008, 2010, 2022, 2024) so no metric is silently backfilled at earlier times.
 *
 * PERSPECTIVAL GAP:
 *   From the Court's and owners' seat the arrangement is a protective baseline: it prevents the state from disarming people who have done nothing wrong, and the costs of misuse are the price of a right, no more attributable to the right than traffic deaths to the right to travel. From the victims' seat the same structure is involuntary exposure: the regulation that would reduce their risk is precisely what the right invalidates, and they cannot vote their way out in the forum where the decision is made. From the state regulators' seat it is a commandeering of democratic authority with unfunded public-safety costs. The engine computes these seats from the declared power and exit data; the claim does not adjudicate among them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries (owners, manufacturers and dealers, advocacy organizations) sit near the beneficiary end because the constraint subsidizes their position. Manufacturers and dealers have arbitrage-grade mobility across jurisdictions, so their directionality is lowest. Owners have constrained exit (they cannot escape surviving regulation) so their directionality is less extreme. Victims sit near the target end: they bear costs involuntarily, with low power and blocked exit (trapped for mass-shooting victims and people at suicide risk; constrained under coercive control for domestic-violence victims). Institutional payers (states) sit mid-range: inside the constitutional order and partly administering it even while it curtails them. International monitors are excluded and neither collect from nor pay into the arrangement.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem was the risk of federal disarmament of the militia and the people. The organized militia has long been superseded by standing armed forces and the National Guard, so whether the problem is dead is genuinely contested: the self-defense half is arguably live, the militia-defense half arguably dead. If dead while the arrangement persists, the mismatch consumer would flag capture/zombie dynamics: the reading would be surviving on a shifted mandate with the beneficiaries organized and the payers diffuse. Because historians and courts dispute the status, the story declares contested rather than forcing the flag. The tangled_rope classification rather than snare is what keeps the analysis honest: the coordination function is real, so persistence is not pure extraction; but the asymmetric cost-bearing keeps it from being labeled pure coordination.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This constraint is one reading of the second_amendment_boundary kernel; what would the sibling readings change structurally, and where is the disagreement located?',
    'Compare this constraint''s declared structure with the sibling constraints compiled from the same kernel: scope of the protected domain, beneficiary and victim sets, and extractiveness.',
    'If the militia-conditioned reading were adopted, private possession would leave the protected domain and the victim set would shift from those harmed by availability to those burdened by disarmament; extractiveness and the claimed type would change accordingly.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Kernel-reading identity and location of the dispute.').

omega_variable(
    natural_right_vs_constructed_shield,
    'Is the protected private domain a genuine pre-political right (a structural feature of legitimate government, natural-law-like), or a constructed legal shield that confers concentrated market and political benefits?',
    'Historical-legal evidence on founding-era understanding plus counterfactual analysis of who captures the gains from the doctrine''s expansion.',
    'If the former, the arrangement is closer to a genuine limit on government and extractiveness should be near zero; if the latter, the beneficiary structure is real and the arrangement is substantially extractive.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(natural_right_vs_constructed_shield, conceptual, 'Natural right vs constructed shield.').

omega_variable(
    extraction_burden_attribution,
    'How much of the gun-violence burden borne by the victim set is attributable to this constitutional shield, as opposed to independent social, economic, and criminal-justice factors?',
    'Comparative natural experiments across states with differing regulatory regimes and quasi-experimental studies of the specific regulations the reading invalidates (permitting, waiting periods, capacity limits).',
    'A high attributable share raises extractiveness toward the snare range; a low share lowers it toward the rope range.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(extraction_burden_attribution, empirical, 'Causal share of victim costs attributable to the protected-availability regime.').

omega_variable(
    militia_problem_obsolescence,
    'Is the founding problem (federal disarmament of the militia and the people) dead, given the standing army and the National Guard?',
    'Historical assessment of whether the militia-defense function retains live operational content and whether self-defense is a successor mandate.',
    'If dead, the arrangement persists on a shifted mandate and the genealogy mismatch consumer may read capture; if live, the founding justification survives.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(militia_problem_obsolescence, empirical, 'Obsolescence of the founding problem.').

omega_variable(
    suppression_of_regulatory_alternatives,
    'Is the curtailment of state regulatory authority a necessary feature of the right, or can the right be specified so that licensing and storage regulation survive?',
    'Doctrinal comparison across jurisdictions and across the readings of the same kernel; observe whether public-safety outcomes differ when the regulation is permitted.',
    'If separable, the suppression component is overhead rather than right-constitutive; if inseparable, part of extractiveness is the price of the right itself.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(suppression_of_regulatory_alternatives, conceptual, 'Whether regulatory suppression is constitutive of the right or separable overhead.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(second_amendment_boundary__individual_right_reading, 1939, 2024).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(seco_tr_t1939, second_amendment_boundary__individual_right_reading, theater_ratio, 1939, 0.15).
narrative_ontology:measurement(seco_tr_t1968, second_amendment_boundary__individual_right_reading, theater_ratio, 1968, 0.2).
narrative_ontology:measurement(seco_tr_t1975, second_amendment_boundary__individual_right_reading, theater_ratio, 1975, 0.26).
narrative_ontology:measurement(seco_tr_t1990, second_amendment_boundary__individual_right_reading, theater_ratio, 1990, 0.3).
narrative_ontology:measurement(seco_tr_t2008, second_amendment_boundary__individual_right_reading, theater_ratio, 2008, 0.34).
narrative_ontology:measurement(seco_tr_t2010, second_amendment_boundary__individual_right_reading, theater_ratio, 2010, 0.36).
narrative_ontology:measurement(seco_tr_t2022, second_amendment_boundary__individual_right_reading, theater_ratio, 2022, 0.4).
narrative_ontology:measurement(seco_tr_t2024, second_amendment_boundary__individual_right_reading, theater_ratio, 2024, 0.38).

% Extraction over time
narrative_ontology:measurement(seco_be_t1939, second_amendment_boundary__individual_right_reading, base_extractiveness, 1939, 0.2).
narrative_ontology:measurement(seco_be_t1968, second_amendment_boundary__individual_right_reading, base_extractiveness, 1968, 0.25).
narrative_ontology:measurement(seco_be_t1975, second_amendment_boundary__individual_right_reading, base_extractiveness, 1975, 0.3).
narrative_ontology:measurement(seco_be_t1990, second_amendment_boundary__individual_right_reading, base_extractiveness, 1990, 0.35).
narrative_ontology:measurement(seco_be_t2008, second_amendment_boundary__individual_right_reading, base_extractiveness, 2008, 0.5).
narrative_ontology:measurement(seco_be_t2010, second_amendment_boundary__individual_right_reading, base_extractiveness, 2010, 0.52).
narrative_ontology:measurement(seco_be_t2022, second_amendment_boundary__individual_right_reading, base_extractiveness, 2022, 0.6).
narrative_ontology:measurement(seco_be_t2024, second_amendment_boundary__individual_right_reading, base_extractiveness, 2024, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(seco_su_t1939, second_amendment_boundary__individual_right_reading, suppression_requirement, 1939, 0.1).
narrative_ontology:measurement(seco_su_t1968, second_amendment_boundary__individual_right_reading, suppression_requirement, 1968, 0.18).
narrative_ontology:measurement(seco_su_t1975, second_amendment_boundary__individual_right_reading, suppression_requirement, 1975, 0.25).
narrative_ontology:measurement(seco_su_t1990, second_amendment_boundary__individual_right_reading, suppression_requirement, 1990, 0.32).
narrative_ontology:measurement(seco_su_t2008, second_amendment_boundary__individual_right_reading, suppression_requirement, 2008, 0.5).
narrative_ontology:measurement(seco_su_t2010, second_amendment_boundary__individual_right_reading, suppression_requirement, 2010, 0.52).
narrative_ontology:measurement(seco_su_t2022, second_amendment_boundary__individual_right_reading, suppression_requirement, 2022, 0.65).
narrative_ontology:measurement(seco_su_t2024, second_amendment_boundary__individual_right_reading, suppression_requirement, 2024, 0.6).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(second_amendment_boundary__individual_right_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(second_amendment_boundary__individual_right_reading, second_amendment_boundary__militia_conditioned_reading).
narrative_ontology:affects_constraint(second_amendment_boundary__individual_right_reading, second_amendment_boundary__insurrectionist_reading).

% DUAL FORMULATION NOTE:
% Family decomposition of the second_amendment_boundary kernel: each reading is a separate constraint with its own extractiveness, beneficiary and victim structure, and type. The individual-right reading is the doctrinally dominant member and is linked here to its siblings so contamination propagation can be modeled across the family.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
