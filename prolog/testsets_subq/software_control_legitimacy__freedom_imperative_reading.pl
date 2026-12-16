% ============================================================================
% CONSTRAINT STORY: software_control_legitimacy__freedom_imperative_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_software_control_legitimacy__freedom_imperative_reading, []).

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
 *   constraint_id: software_control_legitimacy__freedom_imperative_reading
 *   human_readable: Proprietary Software Control (Freedom Imperative Reading)
 *   domain: software_engineering/intellectual_property/political_economy
 *
 * SUMMARY:
 *   The constraint is the standing arrangement of proprietary software
 *   control: source kept closed, binaries licensed under terms forbidding
 *   study, modification, and redistribution, backed by copyright, patent,
 *   contract, and technical locks. This story is the freedom imperative
 *   reading of that arrangement. From this reading's seat, the arrangement is
 *   not a neutral business model but a structure that denies users control
 *   over the machines they own and the data they generate: you may run the
 *   software, but you may not know or change what it does, and the vendor may
 *   alter or revoke it unilaterally. The reading's claim is categorical -
 *   proprietary software is ethically illegitimate - so extractiveness is
 *   authored high and every user of proprietary software enters the victim
 *   set, while the metrics below record the arrangement's actual operation
 *   honestly and independently of that claim.
 *
 * KEY AGENTS:
 *   - proprietary_software_vendors: agenda-setter and concentrated beneficiary (institutional power, mobile exit) - set license terms and collect the extraction
 *   - platform_gatekeepers: beneficiary (institutional power, arbitrage exit) - capture distribution rents from locked devices and stores
 *   - software_users: primary target (powerless, constrained exit) - bear the denial of control, the lock-in, and the data flow
 *   - free_software_developers: target and commons builder (organized power, constrained exit) - build the alternative and carry interoperability and legal costs
 *   - copyright_enforcement_authorities: enforcement seat (institutional power, constrained exit) - convert license terms into legal force
 *   - security_researchers_and_repair_technicians: excluded seat (moderate power, trapped exit) - barred from inspecting and fixing the code they service
 *   - competition_and_privacy_regulators: analytical observer (institutional power, analytical exit) - see the structure without a license at stake
 *   - corporate_software_licensees: organized target (organized power, constrained exit) - pay at scale but inherit the vendor's roadmap and audit terms
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(software_control_legitimacy__freedom_imperative_reading, 0.85).
domain_priors:suppression_score(software_control_legitimacy__freedom_imperative_reading, 0.78).
domain_priors:theater_ratio(software_control_legitimacy__freedom_imperative_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(software_control_legitimacy__freedom_imperative_reading, extractiveness, 0.85).
narrative_ontology:constraint_metric(software_control_legitimacy__freedom_imperative_reading, suppression_requirement, 0.78).
narrative_ontology:constraint_metric(software_control_legitimacy__freedom_imperative_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(software_control_legitimacy__freedom_imperative_reading, accessibility_collapse, 0.62).
narrative_ontology:constraint_metric(software_control_legitimacy__freedom_imperative_reading, resistance, 0.68).

% --- Constraint claim ---
narrative_ontology:constraint_claim(software_control_legitimacy__freedom_imperative_reading, snare).
narrative_ontology:human_readable(software_control_legitimacy__freedom_imperative_reading, "Proprietary Software Control (Freedom Imperative Reading)").
narrative_ontology:topic_domain(software_control_legitimacy__freedom_imperative_reading, "software_engineering/intellectual_property/political_economy").

domain_priors:requires_active_enforcement(software_control_legitimacy__freedom_imperative_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(software_control_legitimacy__freedom_imperative_reading, '44b73680-cd26-4731-ab8a-cc968d65e015').
narrative_ontology:cs_kernel_codification('44b73680-cd26-4731-ab8a-cc968d65e015', formalized).
narrative_ontology:cs_authority_grounding('44b73680-cd26-4731-ab8a-cc968d65e015', extraction).
narrative_ontology:cs_interpretation_layer_present('44b73680-cd26-4731-ab8a-cc968d65e015').
narrative_ontology:cs_reading_relation('44b73680-cd26-4731-ab8a-cc968d65e015', software_control_legitimacy__property_rights_reading, forecloses).
narrative_ontology:cs_reading_relation('44b73680-cd26-4731-ab8a-cc968d65e015', software_control_legitimacy__pragmatic_openness_reading, influences).
narrative_ontology:cs_reading_relation('44b73680-cd26-4731-ab8a-cc968d65e015', software_control_legitimacy__commons_reading, coexists_with).
narrative_ontology:cs_axiom('44b73680-cd26-4731-ab8a-cc968d65e015', foundational, users_must_control_their_computing).
narrative_ontology:cs_axiom_status(users_must_control_their_computing, holdable).
narrative_ontology:cs_axiom_grounding('44b73680-cd26-4731-ab8a-cc968d65e015', users_must_control_their_computing, deontological).
narrative_ontology:cs_axiom('44b73680-cd26-4731-ab8a-cc968d65e015', foundational, proprietary_control_is_inherently_unjust).
narrative_ontology:cs_axiom_status(proprietary_control_is_inherently_unjust, holdable).
narrative_ontology:cs_axiom_grounding('44b73680-cd26-4731-ab8a-cc968d65e015', proprietary_control_is_inherently_unjust, deontological).
narrative_ontology:cs_axiom('44b73680-cd26-4731-ab8a-cc968d65e015', secondary, efficiency_cannot_justify_denied_freedom).
narrative_ontology:cs_axiom_status(efficiency_cannot_justify_denied_freedom, holdable).
narrative_ontology:cs_axiom_grounding('44b73680-cd26-4731-ab8a-cc968d65e015', efficiency_cannot_justify_denied_freedom, deontological).
narrative_ontology:cs_reference_frame('44b73680-cd26-4731-ab8a-cc968d65e015', user_sovereignty_over_computing).
narrative_ontology:cs_drift_state('44b73680-cd26-4731-ab8a-cc968d65e015', contemporary_cloud_and_app_store_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('44b73680-cd26-4731-ab8a-cc968d65e015', '').
narrative_ontology:cs_kernel_id(software_control_legitimacy__freedom_imperative_reading, software_control_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(software_control_legitimacy__freedom_imperative_reading, proprietary_software_vendors).
narrative_ontology:constraint_beneficiary(software_control_legitimacy__freedom_imperative_reading, platform_gatekeepers).
narrative_ontology:constraint_victim(software_control_legitimacy__freedom_imperative_reading, software_users).
narrative_ontology:constraint_victim(software_control_legitimacy__freedom_imperative_reading, free_software_developers).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(software_control_legitimacy__freedom_imperative_reading, free_software_developers).
narrative_ontology:constraint_victim(software_control_legitimacy__freedom_imperative_reading, corporate_software_licensees).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Write the software, keep its source closed, and license copies under terms that say what the buyer may and may not do with it. Revenue arrives as licenses, subscriptions, and commissions, and the license text plus technical locks together decide whether a user may inspect, modify, or move the program. The vendor answers for support and security, and can end a product line while installations remain in use.
narrative_ontology:constraint_stakeholder(software_control_legitimacy__freedom_imperative_reading, proprietary_software_vendors, agenda_setter,
    institutional, generational, mobile, global).

% Operate the device platforms and app stores through which most software reaches people. They collect distribution commissions and hardware margins that depend on locked bootloaders and exclusive stores, and they decide which programs are admitted. They write little of the software but take a share of every transaction that crosses their gate.
narrative_ontology:constraint_stakeholder(software_control_legitimacy__freedom_imperative_reading, platform_gatekeepers, beneficiary,
    institutional, generational, arbitrage, global).

% Run licensed software to work, bank, communicate, and reach government services. The copy can be changed or withdrawn by the vendor, the data flows outward, and documents and workflows tie people to particular products. Free replacements exist, but switching costs time, compatibility, and sometimes employment, and hardware may be locked against them. Every person who uses proprietary software is in this class, whether or not they notice the terms.
narrative_ontology:constraint_stakeholder(software_control_legitimacy__freedom_imperative_reading, software_users, payer,
    powerless, biographical, constrained, global).

% Build and maintain the alternative: operating systems, compilers, libraries, and applications whose source everyone may read and change. Much of the work is unpaid or funded through foundations and donations, and contributors carry legal risk from patents and anti-circumvention rules while having to interoperate with proprietary formats to be usable at all. They benefit from the commons they build but hold no seat at the licensing table governing the platforms their code runs on.
narrative_ontology:constraint_stakeholder(software_control_legitimacy__freedom_imperative_reading, free_software_developers, payer,
    organized, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(software_control_legitimacy__freedom_imperative_reading, free_software_developers, beneficiary).

% Register copyrights and patents, hear infringement suits, and enforce anti-circumvention rules. Their authority is statutory: they apply a policy they did not write, and their dockets are driven by the parties who litigate. A court can enjoin a device owner from modifying hardware they bought.
narrative_ontology:constraint_stakeholder(software_control_legitimacy__freedom_imperative_reading, copyright_enforcement_authorities, agenda_setter,
    institutional, generational, constrained, national).

% Need to read and modify the code running the devices they repair or test, and are barred from doing so by license terms and anti-circumvention law. They would argue for the right to inspect and fix; when they act anyway they do it at legal risk. They are not seated in the negotiation between vendors and customers.
narrative_ontology:constraint_stakeholder(software_control_legitimacy__freedom_imperative_reading, security_researchers_and_repair_technicians, excluded,
    moderate, biographical, trapped, national).

% Examine whether tying software to hardware, bundling products, or imposing data terms is anticompetitive or unlawful. They take testimony, commission economic studies, and can impose remedies that would alter license terms. They see the arrangement from outside, with no license to lose and no source code to read.
narrative_ontology:constraint_stakeholder(software_control_legitimacy__freedom_imperative_reading, competition_and_privacy_regulators, observer,
    institutional, generational, analytical, national).

% Buy seats and cloud subscriptions for employees. They negotiate discounts and receive support and indemnity, but they inherit the vendor's roadmap and audit terms, and their documents and data end up inside the vendor's product. They could fund alternatives but generally do not, because the switching cost falls on them and the benefit is diffuse.
narrative_ontology:constraint_stakeholder(software_control_legitimacy__freedom_imperative_reading, corporate_software_licensees, payer,
    organized, biographical, constrained, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(software_control_legitimacy__freedom_imperative_reading, proprietary_software_vendors).
narrative_ontology:fixing_cost_class(software_control_legitimacy__freedom_imperative_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Funds and maintains expensive, long-lived software: someone is paid to write, secure, document, and support code, and a single accountable party answers for defects and updates. It also coordinates interoperability by publishing interfaces and certifying what runs on a platform.
% TRANSFER_FUNCTION: Moves money, data, and decision rights. Money: license and subscription fees, app-store commissions, and support contracts flow from users and licensees to vendors and platform operators. Data: telemetry and usage flow from users to vendors. Decision rights: authority over what the software does on a user's machine moves from the person running it to the party licensing it.
% ABSENT_VOICES: People barred from the conversation: repair technicians and security researchers silenced by anti-circumvention law; users in regions priced out of licenses; future users who inherit format and data lock-in; and developers of interoperable alternatives blocked by patents. Each would argue for source access and free replacement, and none is seated at the licensing table.
% DISAPPEARANCE_RATIONALE: If proprietary control vanished overnight, license and subscription revenue and the firms built on it would collapse; maintenance, security response, and support would have to be funded through foundations, public procurement, and service contracts; interoperability would be renegotiated around open standards; and every device owner could inspect and change the software they run. The software economy would reorganize around different institutions rather than stop.
% FOUNDING_PROBLEM: Software is costly to write and keep working. Early computing needed a way to pay for that work, get working copies into users' hands, and assign responsibility for defects, support, and compatibility.
% FOUNDING_PROBLEM_CORROBORATION: Vendors attest that the problem is live, pointing to payroll, liability, and sustained maintenance. Outside the beneficiary set, free software foundations, public research institutions, and economists of open-source production attest that it is substantially solved by other funding models (support contracts, foundations, public funding, hosted services) - which is why they read the arrangement as persisting on lock-in and rent rather than on necessity. No single seat can settle it.
narrative_ontology:disappearance_verdict(software_control_legitimacy__freedom_imperative_reading, world_rearranges).
narrative_ontology:founding_problem_status(software_control_legitimacy__freedom_imperative_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(software_control_legitimacy__freedom_imperative_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(software_control_legitimacy__freedom_imperative_reading, 'none', 1).
narrative_ontology:epsilon_provenance(software_control_legitimacy__freedom_imperative_reading, 0.85, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(software_control_legitimacy__freedom_imperative_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(software_control_legitimacy__freedom_imperative_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(software_control_legitimacy__freedom_imperative_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metric rationale: extractiveness is 0.85 because this reading measures extraction as denial of control rather than price - a zero-price proprietary program still keeps the user from studying or changing it, so the extraction does not vanish when the license fee does. Suppression is 0.78: exits are held shut by law (anti-circumvention, patents, contract), by technical measures (signed bootloaders, DRM), and by network and format effects, so persistence is not merely preference. Theater is 0.45: some of the apparatus does real work (support, security response, liability), while a growing share is ritual - unreadable and unnegotiable EULAs, you-do-not-own-what-you-bought notices, and security claims that anti-circumvention rules make hard to test. Accessibility collapse is 0.62: free alternatives exist and work, but the cost of switching is social and economic, not only technical. Resistance is 0.68: four decades of organizing, litigation, and standards work are mounted against the arrangement. Claim and metrics are authored independently: the reading's structural claim is snare (the coordination story separable from the control - see the separability omega), while the metrics record the arrangement's actual operation, including the coordination it does provide. If the engine computes a different type from the structural data, that divergence is the measurement, not an error to reconcile. Temporal data: all series share one six-point grid (0, 8, 16, 24, 32, 40, spanning 1983-2023). Extraction, theater, and suppression requirement all rise as the arrangement hardened - anti-circumvention law, app stores, and hosted software each added an enforcement layer - and the final point of each series equals the corresponding base property.
 *
 * PERSPECTIVAL GAP:
 *   Seat divergence: from the vendor's seat the license is the boundary of a product - code is written, supported, and sold, and the user is a customer. From the user's seat the same license is a standing denial: the machine is owned, the software is not, and the terms can change without consent. From the repair technician's seat it is a legal wall. From the regulator's seat it is a market structure to be tested. The engine computes each seat's classification from power, exit options, and the beneficiary/victim declarations; the divergence is the structure, not a contradiction in the story.
 *
 * DIRECTIONALITY LOGIC:
 *   Vendors and platform gatekeepers are declared beneficiaries: the extraction - fees, commissions, telemetry - accrues to them, so their directionality sits at the beneficiary end. Users and free software developers are declared victims: users pay money, data, and control; developers pay unpaid labor, legal risk, and interoperability burden. Corporate licensees pay too, but with negotiated terms and support, so their position is nearer symmetric than an individual user's even though it stays on the paying side. The excluded technicians are barred outright, which is what the anti-circumvention machinery maintains.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem - funding expensive software - is contested as to status. If it were dead while the arrangement persisted, the R5 mismatch check (dead x world_rearranges) would flag a zombie; contested honestly declines that shortcut, because the problem is neither demonstrably dead nor demonstrably live. The classification does prevent the opposite error: reading the arrangement as a mountain of necessity, as if software could not exist under other funding models. It has identifiable beneficiaries, identifiable victims, and active enforcement, so it is a defended institutional choice, not a natural limit. Fixing cost is authored prohibitive: the arrangement is embedded in international copyright and patent law, platform hardware, and the revenue model of a large industry, so removing it means reorganizing an economy, not amending a rule.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_committer_structure,
    'This is one reading of kernel software_control_legitimacy. Where exactly do the sibling readings diverge structurally, and what would change if this reading were not the one instantiated?',
    'Compare the four readings over the same referent: property_rights_reading locates legitimate control in creators, pragmatic_openness_reading in development outcomes, commons_reading in negotiated collective management, freedom_imperative_reading in users. The disagreement is located at the beneficiary/victim assignment: whether users are principals (rights-holders) or customers subject to vendor authority.',
    'Under the property reading the same arrangement computes as coordination with users as customers; under this reading it computes as extraction with users as victims. Extractiveness and the classification change with the reading, not with the arrangement - which is why each reading is a separate constraint.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_committer_structure, conceptual, 'Committer structure: freedom_imperative_reading of kernel software_control_legitimacy.').

omega_variable(
    coordination_extraction_separability,
    'Is sustained software development separable from proprietary control, or is the funding function structurally bound to exclusive licensing?',
    'Evidence from free software ecosystems, foundation- and publicly-funded projects, and support-contract and service funding: compare maintenance, security response, and innovation outcomes per dollar across proprietary and open models.',
    'If separable, the coordination story is cover and the arrangement is pure extraction (snare); if not, part of the measured extraction is the price of coordination itself (tangled rope). The authored claim is snare; the engine''s computation from the structural data is the independent read.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(coordination_extraction_separability, conceptual, 'Whether the coordination the arrangement provides is separable from the control it imposes.').

omega_variable(
    beneficiary_of_legitimate_software_control,
    'Who is the proper beneficiary of legitimate software control: users as rights-holders, developers as incentive-holders, or the governed commons?',
    'Normative argument, not data: this is the question the kernel''s readings answer differently. The freedom reading answers users as rights-holders; the property reading answers creators; the commons reading answers the governed collective; the pragmatic reading answers development outcomes.',
    'The answer determines whose directionality inverts. Under this reading, users are the principals a legitimate arrangement must serve, so the standing arrangement''s beneficiary assignment (vendors) is the inversion under contest; under the property reading the same assignment is the legitimate return on investment.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(beneficiary_of_legitimate_software_control, preference, 'Normative beneficiary question: users as rights-holders rather than customers.').

omega_variable(
    suppression_mechanism_structural_or_internalized,
    'Is the suppression users experience structural (law, DRM, formats, network effects) or internalized (users equating proprietary software with computing itself and treating free alternatives as unserious)?',
    'Post-exit trajectory: observe users who switch to free software. If dependency and anxiety persist after the legal and technical barriers are removed, the suppression is partly internalized.',
    'If internalized, the arrangement''s effective suppression is higher than the structural measure, and the accessibility-collapse value understates how far alternatives have closed for the people inside it.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_structural_or_internalized, empirical, 'Structural versus internalized suppression mechanism.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(software_control_legitimacy__freedom_imperative_reading, 0, 40).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(soft_tr_t0, software_control_legitimacy__freedom_imperative_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement(soft_tr_t8, software_control_legitimacy__freedom_imperative_reading, theater_ratio, 8, 0.23).
narrative_ontology:measurement(soft_tr_t16, software_control_legitimacy__freedom_imperative_reading, theater_ratio, 16, 0.28).
narrative_ontology:measurement(soft_tr_t24, software_control_legitimacy__freedom_imperative_reading, theater_ratio, 24, 0.33).
narrative_ontology:measurement(soft_tr_t32, software_control_legitimacy__freedom_imperative_reading, theater_ratio, 32, 0.4).
narrative_ontology:measurement(soft_tr_t40, software_control_legitimacy__freedom_imperative_reading, theater_ratio, 40, 0.45).

% Extraction over time
narrative_ontology:measurement(soft_be_t0, software_control_legitimacy__freedom_imperative_reading, base_extractiveness, 0, 0.55).
narrative_ontology:measurement(soft_be_t8, software_control_legitimacy__freedom_imperative_reading, base_extractiveness, 8, 0.62).
narrative_ontology:measurement(soft_be_t16, software_control_legitimacy__freedom_imperative_reading, base_extractiveness, 16, 0.68).
narrative_ontology:measurement(soft_be_t24, software_control_legitimacy__freedom_imperative_reading, base_extractiveness, 24, 0.74).
narrative_ontology:measurement(soft_be_t32, software_control_legitimacy__freedom_imperative_reading, base_extractiveness, 32, 0.8).
narrative_ontology:measurement(soft_be_t40, software_control_legitimacy__freedom_imperative_reading, base_extractiveness, 40, 0.85).

% Suppression requirement over time
narrative_ontology:measurement(soft_su_t0, software_control_legitimacy__freedom_imperative_reading, suppression_requirement, 0, 0.38).
narrative_ontology:measurement(soft_su_t8, software_control_legitimacy__freedom_imperative_reading, suppression_requirement, 8, 0.47).
narrative_ontology:measurement(soft_su_t16, software_control_legitimacy__freedom_imperative_reading, suppression_requirement, 16, 0.57).
narrative_ontology:measurement(soft_su_t24, software_control_legitimacy__freedom_imperative_reading, suppression_requirement, 24, 0.65).
narrative_ontology:measurement(soft_su_t32, software_control_legitimacy__freedom_imperative_reading, suppression_requirement, 32, 0.72).
narrative_ontology:measurement(soft_su_t40, software_control_legitimacy__freedom_imperative_reading, suppression_requirement, 40, 0.78).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(software_control_legitimacy__freedom_imperative_reading, resource_allocation).
narrative_ontology:affects_constraint(software_control_legitimacy__freedom_imperative_reading, software_control_legitimacy__property_rights_reading).
narrative_ontology:affects_constraint(software_control_legitimacy__freedom_imperative_reading, software_control_legitimacy__pragmatic_openness_reading).
narrative_ontology:affects_constraint(software_control_legitimacy__freedom_imperative_reading, software_control_legitimacy__commons_reading).

% DUAL FORMULATION NOTE:
% Kernel family software_control_legitimacy: four readings of one standing arrangement, each authored as its own constraint with its own extractiveness. This reading is the deontological pole - it denies that the arrangement's coordination, efficiency, or property claims can justify the denial of user control, which changes the legitimacy conditions the other readings must answer.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
