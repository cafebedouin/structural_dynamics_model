% ============================================================================
% CONSTRAINT STORY: substance_control_kernel__prohibition_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_substance_control_kernel__prohibition_reading, []).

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
    constraint_indexing:directionality_override/3,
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
 *   constraint_id: substance_control_kernel__prohibition_reading
 *   human_readable: Criminal Prohibition of Substance Use as Moral Transgression
 *   domain: public_health/criminal_justice/political_economy
 *
 * SUMMARY:
 *   This story is one reading of the substance_control_kernel: the
 *   prohibition_reading, in which substance use is a moral transgression and
 *   the state must punish it to protect social order. The extraction referent
 *   is the standing arrangement under contest (criminal prohibition of
 *   possession and supply), assessed by this reading's own lights.
 *   Structurally the reading places users in the criminal victim set, makes
 *   the enforcement apparatus the primary beneficiary of the arrangement's
 *   operation, treats black-market violence as a secondary externality, and
 *   has the state exercising coercive rather than service-provision
 *   authority. The sibling readings (harm_reduction_reading,
 *   legalization_reading) instantiate different constraints with different
 *   extraction values, victim sets, and beneficiary structures; they are
 *   other files, not alternative descriptions folded into this one.
 *
 * KEY AGENTS:
 *   - criminal_enforcement_apparatus: agenda setter and primary beneficiary (institutional/arbitrage) â administers the prohibition and captures its operational gains
 *   - people_who_use_substances: primary target (powerless/constrained) â bears arrest, penalties, and collateral consequences
 *   - dependent_users: primary target with the least exit (powerless/trapped) â bears the penalty plus untreated dependence
 *   - low_income_communities: collective target (powerless/constrained) â bears concentrated policing and the removal of residents
 *   - illicit_supply_networks: secondary beneficiary and target (organized/arbitrage) â captures the prohibition price premium and bears its violence and seizure risk
 *   - private_carceral_operators: beneficiary (powerful/mobile) â collects per-bed and per-participant revenue
 *   - harm_reduction_clinicians: excluded voice (moderate/constrained) â holds evidence and contact but subordinate standing
 *   - public_health_researchers: analytical observer (institutional/analytical) â measures the gap between stated purpose and observed results
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(substance_control_kernel__prohibition_reading, 0.8).
domain_priors:suppression_score(substance_control_kernel__prohibition_reading, 0.8).
domain_priors:theater_ratio(substance_control_kernel__prohibition_reading, 0.55).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(substance_control_kernel__prohibition_reading, extractiveness, 0.8).
narrative_ontology:constraint_metric(substance_control_kernel__prohibition_reading, suppression_requirement, 0.8).
narrative_ontology:constraint_metric(substance_control_kernel__prohibition_reading, theater_ratio, 0.55).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(substance_control_kernel__prohibition_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(substance_control_kernel__prohibition_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(substance_control_kernel__prohibition_reading, tangled_rope).
narrative_ontology:human_readable(substance_control_kernel__prohibition_reading, "Criminal Prohibition of Substance Use as Moral Transgression").
narrative_ontology:topic_domain(substance_control_kernel__prohibition_reading, "public_health/criminal_justice/political_economy").

domain_priors:requires_active_enforcement(substance_control_kernel__prohibition_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(substance_control_kernel__prohibition_reading, 'ac2301a1-2943-4d14-8e18-35f4bcf2f80b').
narrative_ontology:cs_kernel_codification('ac2301a1-2943-4d14-8e18-35f4bcf2f80b', fixed_text).
narrative_ontology:cs_authority_grounding('ac2301a1-2943-4d14-8e18-35f4bcf2f80b', extraction).
narrative_ontology:cs_interpretation_layer_present('ac2301a1-2943-4d14-8e18-35f4bcf2f80b').
narrative_ontology:cs_reading_relation('ac2301a1-2943-4d14-8e18-35f4bcf2f80b', substance_control_kernel__harm_reduction_reading, influences).
narrative_ontology:cs_reading_relation('ac2301a1-2943-4d14-8e18-35f4bcf2f80b', substance_control_kernel__legalization_reading, forecloses).
narrative_ontology:cs_axiom('ac2301a1-2943-4d14-8e18-35f4bcf2f80b', foundational, use_constitutes_moral_transgression).
narrative_ontology:cs_axiom_status(use_constitutes_moral_transgression, holdable).
narrative_ontology:cs_axiom_grounding('ac2301a1-2943-4d14-8e18-35f4bcf2f80b', use_constitutes_moral_transgression, deontological).
narrative_ontology:cs_axiom('ac2301a1-2943-4d14-8e18-35f4bcf2f80b', foundational, penal_sanction_sustains_social_order).
narrative_ontology:cs_axiom_status(penal_sanction_sustains_social_order, holdable).
narrative_ontology:cs_axiom_grounding('ac2301a1-2943-4d14-8e18-35f4bcf2f80b', penal_sanction_sustains_social_order, instrumental).
narrative_ontology:cs_reference_frame('ac2301a1-2943-4d14-8e18-35f4bcf2f80b', moral_transgression_police_power).
narrative_ontology:cs_drift_state('ac2301a1-2943-4d14-8e18-35f4bcf2f80b', contemporary_harm_reduction_era, gap(authority_erosion, substantial, false)).
narrative_ontology:cs_created_at('ac2301a1-2943-4d14-8e18-35f4bcf2f80b', '').
narrative_ontology:cs_kernel_id(substance_control_kernel__prohibition_reading, substance_control_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(substance_control_kernel__prohibition_reading, criminal_enforcement_apparatus).
narrative_ontology:constraint_beneficiary(substance_control_kernel__prohibition_reading, private_carceral_operators).
narrative_ontology:constraint_beneficiary(substance_control_kernel__prohibition_reading, illicit_supply_networks).
narrative_ontology:constraint_victim(substance_control_kernel__prohibition_reading, people_who_use_substances).
narrative_ontology:constraint_victim(substance_control_kernel__prohibition_reading, dependent_users).
narrative_ontology:constraint_victim(substance_control_kernel__prohibition_reading, low_income_communities).
narrative_ontology:constraint_victim(substance_control_kernel__prohibition_reading, families_of_incarcerated).
narrative_ontology:constraint_victim(substance_control_kernel__prohibition_reading, black_market_violence_victims).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Sets and administers the criminal code for controlled substances: police make arrests, prosecutors charge, courts sentence, prisons hold. Its budgets, staffing, forfeiture revenue, and institutional standing expand with the volume of enforcement, and it can shift priorities between users and suppliers without dismantling the structure. It justifies the arrangement as protecting public order and discouraging use.
narrative_ontology:constraint_stakeholder(substance_control_kernel__prohibition_reading, criminal_enforcement_apparatus, agenda_setter,
    institutional, generational, arbitrage, national).
narrative_ontology:stakeholder_secondary_role(substance_control_kernel__prohibition_reading, criminal_enforcement_apparatus, beneficiary).

% Operate prisons, compulsory treatment programs, and electronic monitoring contracts paid per bed or per participant. They collect revenue from the incarceration of people convicted of drug offenses and from court-ordered treatment in place of prison, and they can move capital to other jurisdictions or other carceral markets if the policy changes.
narrative_ontology:constraint_stakeholder(substance_control_kernel__prohibition_reading, private_carceral_operators, beneficiary,
    powerful, generational, mobile, national).

% Supply the substances that legal channels cannot. They collect the price premium that prohibition creates and settle contract and territory disputes outside courts. They also bear arrest, seizure, and violence risk: the same structure that makes their margins threatens their persons.
narrative_ontology:constraint_stakeholder(substance_control_kernel__prohibition_reading, illicit_supply_networks, beneficiary,
    organized, biographical, arbitrage, global).

% Face arrest, fines, forfeiture, probation, and criminal records for possession. A record costs them housing, employment, benefits, and custody rights. They can stop using, relocate, or absorb the penalty; each exit is costly and depends on resources they mostly lack.
narrative_ontology:constraint_stakeholder(substance_control_kernel__prohibition_reading, people_who_use_substances, payer,
    powerless, biographical, constrained, local).

% Have developed physiological or psychological dependence. Treatment slots are scarce, often court-ordered and conditional on abstinence, and the criminal record follows them. Withdrawal is severe and black-market potency is unpredictable; leaving the situation requires health care the arrangement mostly does not provide.
narrative_ontology:constraint_stakeholder(substance_control_kernel__prohibition_reading, dependent_users, payer,
    powerless, biographical, trapped, local).

% Are policed at much higher rates than affluent communities for the same conduct, so their members fill the courts and prisons. They lose residents to incarceration, gain surveillance and police presence, and receive little of the enforcement budget as services. Exit would mean moving away, which costs money they do not have.
narrative_ontology:constraint_stakeholder(substance_control_kernel__prohibition_reading, low_income_communities, payer,
    powerless, generational, constrained, regional).

% Lose a household earner to prison and take on fees, legal costs, and care work. Children grow up with a parent's record attached to them, and the family's housing and income are tied to the incarcerated person's release and probation terms.
narrative_ontology:constraint_stakeholder(substance_control_kernel__prohibition_reading, families_of_incarcerated, payer,
    powerless, biographical, constrained, local).

% Are injured or killed in disputes over illicit supply territory and in encounters with both dealers and police. Because the trade has no courts, contracts, or quality control, disputes are settled by violence and product potency is uncontrolled. They cannot call on the legal protections that would govern the same transactions if they were lawful.
narrative_ontology:constraint_stakeholder(substance_control_kernel__prohibition_reading, black_market_violence_victims, payer,
    powerless, immediate, trapped, local).

% Operate syringe exchanges, naloxone distribution, and overdose response under legal exemptions that can be withdrawn. They hold clinical evidence and contact with the people the arrangement punishes, but their evidence enters the policy process as a subordinate voice or not at all. They would argue for removing penalties so that people can be treated.
narrative_ontology:constraint_stakeholder(substance_control_kernel__prohibition_reading, harm_reduction_clinicians, excluded,
    moderate, biographical, constrained, regional).

% Study the comparative effects of criminal, medical, and legal models on overdose, incarceration, and use rates. They neither run the arrangement nor pay its costs directly, but their findings feed the drift between the stated purpose and the observed results.
narrative_ontology:constraint_stakeholder(substance_control_kernel__prohibition_reading, public_health_researchers, observer,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(substance_control_kernel__prohibition_reading, criminal_enforcement_apparatus).
narrative_ontology:fixing_cost_class(substance_control_kernel__prohibition_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Criminal prohibition internalizes the third-party costs of intoxication through one shared rule: impaired driving, violence, adolescent exposure, workplace safety, and the disorder of open markets are handled by a common norm and a common enforcement apparatus rather than by negotiation between each user and each bystander. It also provides a custody and supervision channel for people whose dependence has no other infrastructure.
% TRANSFER_FUNCTION: Moves liberty, labor, fines, forfeited property, and bodies from people who use substances and their communities to the enforcement, carceral, and treatment industries; moves a price premium from consumers to illicit suppliers; and moves moral standing from the user to the law-abiding public and the state that speaks for it.
% ABSENT_VOICES: People in custody are excluded from the policy process, harm reduction clinicians testify under a subordinate frame, dependent users are represented mainly by treatment providers rather than themselves, and families of incarcerated people are heard mostly at sentencing hearings. They would argue that the health and liberty readings better describe their situation.
% DISAPPEARANCE_RATIONALE: If the criminal penalty vanished overnight, arrests and prison admissions for possession would stop within days, the price premium on illicit substances would collapse, and suppliers would lose their margins while enforcement budgets lost their justification. Treatment systems, courts, and communities would reorganize around a health or licensed-supply model. Use itself would not vanish, but the arrangement built around punishing it would.
% FOUNDING_PROBLEM: Nineteenth- and early-twentieth-century societies faced unregulated intoxicants (opium, patent medicines, alcohol) with no treatment infrastructure, no product control, and visible disorder and dependence; prohibition was built as a single state response to that combination.
% FOUNDING_PROBLEM_CORROBORATION: Public health bodies, medical associations, harm reduction clinicians, and economists outside the beneficiary set attest that dependence and disorder persist but are better addressed by treatment and regulation than by punishment; enforcement agencies and prohibition advocacy organizations attest that the problem remains live and requires criminal sanction. No beneficiary of the arrangement corroborates a claim that it has solved the founding problem.
narrative_ontology:disappearance_verdict(substance_control_kernel__prohibition_reading, world_rearranges).
narrative_ontology:founding_problem_status(substance_control_kernel__prohibition_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(substance_control_kernel__prohibition_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(substance_control_kernel__prohibition_reading, 'none', 1).
narrative_ontology:epsilon_provenance(substance_control_kernel__prohibition_reading, 0.8, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(substance_control_kernel__prohibition_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(substance_control_kernel__prohibition_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(substance_control_kernel__prohibition_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Base extractiveness is 0.80: the arrangement imposes arrest, fines, forfeiture, imprisonment, and permanent collateral consequences on users, and the price premium it creates transfers a large flow to illicit suppliers. Suppression is 0.80 as a raw structural property (police power, mandatory sentences, probation conditions, exclusion from housing and benefits); it is not scaled by scope in this authoring. Theater is 0.55: interdiction seizures, workplace testing, school prevention programs, and publicized busts absorb a large share of activity while consumption and overdose have not fallen correspondingly; the performative component is substantial but not total, since custody and supervision are real services to some users and real constraints to others. Accessibility collapse is 0.45: alternatives exist (medical and harm reduction programs, cannabis regulation, decriminalized jurisdictions, illicit supply itself) but are expensive or legally precarious, so they are only partly closed off. Resistance is 0.60: harm reduction, legalization, decarceration advocacy, medical cannabis, and civil disobedience have grown across the interval. The claimed type is tangled_rope because the arrangement does solve a genuine coordination problem (third-party costs of intoxication are real and are handled by one shared rule) while extracting asymmetrically from users and their communities and requiring active enforcement to hold. The claim is authored independently of the metrics: the metrics are what I believe to be descriptively true of the operation, and the engine computes per-seat types from the structural data. The measurement series share one time grid (1971, 1979, 1986, 1993, 2000, 2007, 2014, 2021) so every metric is authored at every point.
 *
 * PERSPECTIVAL GAP:
 *   From the enforcement seat the arrangement is protective coordination: a rule that keeps public space usable and channels dependent people into custody and treatment. From the user seat the same structure is punishment for a health condition, with a record that outlasts every sentence. From the community seat it is policing without services. From the illicit supplier seat prohibition is the business model. The engine derives these differences from roles, power, and exit options rather than from any authored classification; the divergence is expected, not an error.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiary declarations push directionality toward the beneficiary end: the enforcement apparatus sets the rules and collects the operational gains, private carceral operators collect per-bed revenue, and illicit suppliers collect the price premium. Victim declarations push toward the full-target end: people who use substances have constrained exit (a record closes housing and employment), dependent users are trapped (treatment scarce, withdrawal severe), low-income communities are constrained (policing concentrated, relocation costly), families of incarcerated people are constrained, and black-market violence victims are trapped in the immediate sense. One override is authored: organized power gets d = 0.35 rather than the derived beneficiary value, because illicit supply networks both capture the rents and bear the seizure, arrest, and violence risk of the same structure; their position is genuinely intermediate and the automatic derivation would miss it.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether prohibition is coordination with extraction (tangled rope), extraction with a coordination story (snare), or an atrophied institution kept by inertia (piton). Reading it as pure coordination would accept the stated purpose and miss that the people the rule governs are the ones paying and that the apparatus's budgets depend on continued enforcement. Reading it as pure extraction would miss that intoxication externalities are a real collective-action problem and that custody sometimes provides supervision where nothing else does. The tangled-rope claim keeps both. The theater ratio (0.55) is where the piton question lives: if the coordination function continues to atrophy while the institution persists on moral framing and employment, the arrangement drifts toward piton, whose signature is that the administrator could change it but the cost of change exceeds what the administrator bears. On the R5 check, founding_problem_status is contested and the disappearance verdict is world_rearranges, so no capture mismatch flag is raised; this reading has not declared its founding problem dead. The cs drift state records authority erosion (substantial, unacknowledged): the reference frame of moral-transgression police power has lost legitimacy against harm-reduction practice without the authority structure conceding the gap.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement between the prohibition reading and its sibling readings structurally located?',
    'Comparative analysis across the three readings of substance_control_kernel, checking whether their divergence sits in axioms (the moral status of use), in empirical claims (deterrence, harm), or in beneficiary structure.',
    'If the divergence is axiomatic (deontological), no evidence can reconcile the readings and the corpus should record three coexisting constraints; if empirical, the readings are competing hypotheses about one structure and evidence can shift authority between them.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'This is one reading (prohibition_reading) of substance_control_kernel; harm_reduction_reading and legalization_reading instantiate different constraints with different extraction values, victim sets, and beneficiaries.').

omega_variable(
    moral_transgression_grounding,
    'Is the claim that use is a moral transgression grounded deontologically (use is inherently wrong) or instrumentally (punishment is a means to social order)?',
    'Examine the reading''s justifications in legislative history and judicial doctrine: if punishment is defended as intrinsically deserved, the grounding is deontological; if defended by deterrence and public order, it is instrumental.',
    'Deontological grounding makes the reading immune to evidence of failure; instrumental grounding makes it vulnerable to the empirical record and shifts the drift from authority erosion toward axiom overriding.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(moral_transgression_grounding, conceptual, 'Whether the moral-transgression premise is intrinsic or instrumental.').

omega_variable(
    enforcement_beneficiary_ambiguity,
    'Does the enforcement apparatus capture net gains from prohibition, or does it bear costs comparable to what it extracts?',
    'Accounting of enforcement budgets, employment, and forfeiture revenue against the public costs of incarceration and the private revenue of carceral contractors.',
    'If the apparatus captures net gains, the beneficiary declaration is correct and the structure is capture-flavored; if its costs exceed its gains and it persists by inertia, the seat is better modeled as the administrator of a degraded arrangement.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(enforcement_beneficiary_ambiguity, empirical, 'Whether the enforcement apparatus is a net beneficiary or an inertia-bound administrator.').

omega_variable(
    suppression_mechanism_ambiguity,
    'Is the suppression experienced by people who use substances structural, internalized, or both?',
    'Post-decriminalization trajectories in jurisdictions that removed criminal penalties: if stigma, treatment avoidance, and self-blame persist after the legal barrier is removed, the suppression is partly internalized.',
    'If internalized, the effective suppression is higher than the structural measure suggests and follows users after any formal decriminalization.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_ambiguity, empirical, 'Structural vs internalized suppression among people who use substances.').

omega_variable(
    black_market_violence_attribution,
    'Is the violence around illicit supply caused by prohibition, or by the nature of the substances and their markets?',
    'Compare violence in illicit markets with violence in licensed markets for the same substances (alcohol, tobacco, cannabis after legalization).',
    'If violence tracks illegality rather than the substances, it belongs to this reading''s extraction account as a secondary externality; if it tracks the substances, the victim declaration for black-market violence weakens.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(black_market_violence_attribution, empirical, 'Attribution of black-market violence to prohibition.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(substance_control_kernel__prohibition_reading, 1971, 2021).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(subs_tr_t1971, substance_control_kernel__prohibition_reading, theater_ratio, 1971, 0.3).
narrative_ontology:measurement(subs_tr_t1979, substance_control_kernel__prohibition_reading, theater_ratio, 1979, 0.36).
narrative_ontology:measurement(subs_tr_t1986, substance_control_kernel__prohibition_reading, theater_ratio, 1986, 0.42).
narrative_ontology:measurement(subs_tr_t1993, substance_control_kernel__prohibition_reading, theater_ratio, 1993, 0.48).
narrative_ontology:measurement(subs_tr_t2000, substance_control_kernel__prohibition_reading, theater_ratio, 2000, 0.52).
narrative_ontology:measurement(subs_tr_t2007, substance_control_kernel__prohibition_reading, theater_ratio, 2007, 0.56).
narrative_ontology:measurement(subs_tr_t2014, substance_control_kernel__prohibition_reading, theater_ratio, 2014, 0.58).
narrative_ontology:measurement(subs_tr_t2021, substance_control_kernel__prohibition_reading, theater_ratio, 2021, 0.55).

% Extraction over time
narrative_ontology:measurement(subs_be_t1971, substance_control_kernel__prohibition_reading, base_extractiveness, 1971, 0.6).
narrative_ontology:measurement(subs_be_t1979, substance_control_kernel__prohibition_reading, base_extractiveness, 1979, 0.66).
narrative_ontology:measurement(subs_be_t1986, substance_control_kernel__prohibition_reading, base_extractiveness, 1986, 0.72).
narrative_ontology:measurement(subs_be_t1993, substance_control_kernel__prohibition_reading, base_extractiveness, 1993, 0.76).
narrative_ontology:measurement(subs_be_t2000, substance_control_kernel__prohibition_reading, base_extractiveness, 2000, 0.78).
narrative_ontology:measurement(subs_be_t2007, substance_control_kernel__prohibition_reading, base_extractiveness, 2007, 0.8).
narrative_ontology:measurement(subs_be_t2014, substance_control_kernel__prohibition_reading, base_extractiveness, 2014, 0.81).
narrative_ontology:measurement(subs_be_t2021, substance_control_kernel__prohibition_reading, base_extractiveness, 2021, 0.8).

% Suppression requirement over time
narrative_ontology:measurement(subs_su_t1971, substance_control_kernel__prohibition_reading, suppression_requirement, 1971, 0.55).
narrative_ontology:measurement(subs_su_t1979, substance_control_kernel__prohibition_reading, suppression_requirement, 1979, 0.65).
narrative_ontology:measurement(subs_su_t1986, substance_control_kernel__prohibition_reading, suppression_requirement, 1986, 0.78).
narrative_ontology:measurement(subs_su_t1993, substance_control_kernel__prohibition_reading, suppression_requirement, 1993, 0.85).
narrative_ontology:measurement(subs_su_t2000, substance_control_kernel__prohibition_reading, suppression_requirement, 2000, 0.88).
narrative_ontology:measurement(subs_su_t2007, substance_control_kernel__prohibition_reading, suppression_requirement, 2007, 0.88).
narrative_ontology:measurement(subs_su_t2014, substance_control_kernel__prohibition_reading, suppression_requirement, 2014, 0.85).
narrative_ontology:measurement(subs_su_t2021, substance_control_kernel__prohibition_reading, suppression_requirement, 2021, 0.8).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(substance_control_kernel__prohibition_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(substance_control_kernel__prohibition_reading, substance_control_kernel__harm_reduction_reading).
narrative_ontology:affects_constraint(substance_control_kernel__prohibition_reading, substance_control_kernel__legalization_reading).

% DUAL FORMULATION NOTE:
% Constraint family: substance_control_kernel. This is the prohibition reading (use as moral transgression requiring punishment); siblings are the harm-reduction reading (use as health condition) and the legalization reading (use as individual liberty). The readings share a kernel and differ in axioms, extraction values, victim sets, and beneficiaries; each is a separate constraint story linked here for contamination-propagation analysis.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(substance_control_kernel__prohibition_reading, organized, 0.35).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
