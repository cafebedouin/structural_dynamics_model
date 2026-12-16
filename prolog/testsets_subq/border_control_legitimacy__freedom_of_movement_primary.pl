% ============================================================================
% CONSTRAINT STORY: border_control_legitimacy__freedom_of_movement_primary
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_border_control_legitimacy__freedom_of_movement_primary, []).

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
 *   constraint_id: border_control_legitimacy__freedom_of_movement_primary
 *   human_readable: State Border-Closure Authority (assessed from the freedom-of-movement reading)
 *   domain: political_philosophy/international_law/migration
 *
 * SUMMARY:
 *   The standing arrangement under contest is the state's authority to refuse
 *   entry at territorial borders and to remove those present without
 *   permission, administered through visa categories, carrier sanctions,
 *   detention, interception, physical barriers, and offshore processing. This
 *   story instantiates one reading of the border_control_legitimacy kernel:
 *   freedom_of_movement_primary. On this reading, freedom of movement is a
 *   fundamental human right and territorial sovereignty is jurisdictional
 *   authority over who gets what rights once present, not authority to close
 *   borders. The reading does not deny that states must allocate jurisdiction
 *   and protection obligations; it denies that exclusion is entailed by that
 *   allocation. The arrangement is assessed here by this reading's own
 *   lights: the open-movement alternative the reading endorses is not the
 *   referent. Claim and metrics are authored independently: the constraint is
 *   claimed as pure extraction on this reading, while the metrics describe an
 *   intensely enforced apparatus with a partly performative security
 *   rationale. The engine computes the per-seat divergence.
 *
 * KEY AGENTS:
 *   - territorial_state_governments: agenda-setter and beneficiary (institutional power / arbitrage exit) - administers admission and collects the sovereignty prerogative
 *   - border_enforcement_agencies: agenda-setter and secondary beneficiary (organized / constrained exit) - implements detention, interception, removal
 *   - destination_employers: beneficiary (powerful / mobile exit) - collects the labor-market surplus of status-segmented labor
 *   - destination_citizen_residents: beneficiary (organized / constrained exit) - receives bounded membership and welfare
 *   - high_skilled_visa_holders: beneficiary (moderate / mobile exit) - admitted on favorable terms by the same sorting
 *   - displaced_persons: primary target and excluded voice (powerless / trapped exit) - bears detention, pushback, and the absence of a legal route
 *   - migrant_workers: target (powerless / constrained exit) - status tied to an employer
 *   - asylum_seekers: target (powerless / trapped exit) - processed by the same authority that excludes them
 *   - human_rights_treaty_bodies: analytical observer (institutional / analytical exit) - interprets the movement provisions, cannot enforce
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(border_control_legitimacy__freedom_of_movement_primary, 0.75).
domain_priors:suppression_score(border_control_legitimacy__freedom_of_movement_primary, 0.86).
domain_priors:theater_ratio(border_control_legitimacy__freedom_of_movement_primary, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(border_control_legitimacy__freedom_of_movement_primary, extractiveness, 0.75).
narrative_ontology:constraint_metric(border_control_legitimacy__freedom_of_movement_primary, suppression_requirement, 0.86).
narrative_ontology:constraint_metric(border_control_legitimacy__freedom_of_movement_primary, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(border_control_legitimacy__freedom_of_movement_primary, accessibility_collapse, 0.65).
narrative_ontology:constraint_metric(border_control_legitimacy__freedom_of_movement_primary, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(border_control_legitimacy__freedom_of_movement_primary, snare).
narrative_ontology:human_readable(border_control_legitimacy__freedom_of_movement_primary, "State Border-Closure Authority (assessed from the freedom-of-movement reading)").
narrative_ontology:topic_domain(border_control_legitimacy__freedom_of_movement_primary, "political_philosophy/international_law/migration").

domain_priors:requires_active_enforcement(border_control_legitimacy__freedom_of_movement_primary).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(border_control_legitimacy__freedom_of_movement_primary, 'a637fd8d-b153-4bfa-89c3-6cc540cd0e71').
narrative_ontology:cs_kernel_codification('a637fd8d-b153-4bfa-89c3-6cc540cd0e71', formalized).
narrative_ontology:cs_authority_grounding('a637fd8d-b153-4bfa-89c3-6cc540cd0e71', practice).
narrative_ontology:cs_interpretation_layer_present('a637fd8d-b153-4bfa-89c3-6cc540cd0e71').
narrative_ontology:cs_reading_relation('a637fd8d-b153-4bfa-89c3-6cc540cd0e71', border_control_legitimacy__sovereignty_primary, forecloses).
narrative_ontology:cs_reading_relation('a637fd8d-b153-4bfa-89c3-6cc540cd0e71', border_control_legitimacy__jurisdictional_sovereignty, influences).
narrative_ontology:cs_axiom('a637fd8d-b153-4bfa-89c3-6cc540cd0e71', foundational, fundamental_right_to_move_and_reside).
narrative_ontology:cs_axiom_status(fundamental_right_to_move_and_reside, holdable).
narrative_ontology:cs_axiom_grounding('a637fd8d-b153-4bfa-89c3-6cc540cd0e71', fundamental_right_to_move_and_reside, deontological).
narrative_ontology:cs_axiom('a637fd8d-b153-4bfa-89c3-6cc540cd0e71', foundational, sovereignty_without_border_closure_authority).
narrative_ontology:cs_axiom_status(sovereignty_without_border_closure_authority, holdable).
narrative_ontology:cs_axiom_grounding('a637fd8d-b153-4bfa-89c3-6cc540cd0e71', sovereignty_without_border_closure_authority, conventional).
narrative_ontology:cs_reference_frame('a637fd8d-b153-4bfa-89c3-6cc540cd0e71', human_right_to_mobility_framework).
narrative_ontology:cs_drift_state('a637fd8d-b153-4bfa-89c3-6cc540cd0e71', contemporary_externalization_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('a637fd8d-b153-4bfa-89c3-6cc540cd0e71', '').
narrative_ontology:cs_kernel_id(border_control_legitimacy__freedom_of_movement_primary, border_control_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(border_control_legitimacy__freedom_of_movement_primary, territorial_state_governments).
narrative_ontology:constraint_beneficiary(border_control_legitimacy__freedom_of_movement_primary, border_enforcement_agencies).
narrative_ontology:constraint_beneficiary(border_control_legitimacy__freedom_of_movement_primary, destination_employers).
narrative_ontology:constraint_beneficiary(border_control_legitimacy__freedom_of_movement_primary, destination_citizen_residents).
narrative_ontology:constraint_beneficiary(border_control_legitimacy__freedom_of_movement_primary, high_skilled_visa_holders).
narrative_ontology:constraint_victim(border_control_legitimacy__freedom_of_movement_primary, displaced_persons).
narrative_ontology:constraint_victim(border_control_legitimacy__freedom_of_movement_primary, migrant_workers).
narrative_ontology:constraint_victim(border_control_legitimacy__freedom_of_movement_primary, asylum_seekers).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers admission: sets visa categories, defines who is in, orders detention and removal, and negotiates externalized processing with other states. It claims authority from territorial sovereignty and from duties to the resident political community, and it collects the sovereignty prerogative itself plus the political rents that come with visible control over who enters, while bearing enforcement costs and international legal exposure. Its exit is unusually open: it can rewrite its own rules, shift enforcement offshore, or open a corridor without leaving the system, which is why it sits nearer the beneficiary end than the seats it governs.
narrative_ontology:constraint_stakeholder(border_control_legitimacy__freedom_of_movement_primary, territorial_state_governments, agenda_setter,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(border_control_legitimacy__freedom_of_movement_primary, territorial_state_governments, beneficiary).

% Coast guards, border police, immigration services, detention contractors, and the surveillance firms supplying them. They carry out interception, detention, status processing, and deportation, and they receive budgets, statutory authority, and institutional growth proportional to the perceived threat. The mission is the apparatus; reform would leave them with a different job, so their exit is constrained to changing tactics rather than leaving. They both administer the regime and collect from it.
narrative_ontology:constraint_stakeholder(border_control_legitimacy__freedom_of_movement_primary, border_enforcement_agencies, agenda_setter,
    organized, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(border_control_legitimacy__freedom_of_movement_primary, border_enforcement_agencies, beneficiary).

% Firms in agriculture, care, hospitality, construction, logistics, and technology. They draw on workers whose right to remain is tied to continued employment, which holds down wages and bargaining power, and they benefit from a labor market segmented by legal status. They do not run the border and bear none of its enforcement costs, but the material surplus the exclusion produces lands in their labor costs. Capital is free to relocate while the labor it hires is not.
narrative_ontology:constraint_stakeholder(border_control_legitimacy__freedom_of_movement_primary, destination_employers, beneficiary,
    powerful, biographical, mobile, national).

% Citizens and settled residents of destination states. They receive membership-bounded welfare, labor protections, and a political community whose boundary is enforced for them; some also bear the costs of securitization and of shortages in sectors migrants fill. Their exit is constrained: they cannot opt out of the membership boundary that organizes their entitlements, and their stake is exercised through governments rather than directly.
narrative_ontology:constraint_stakeholder(border_control_legitimacy__freedom_of_movement_primary, destination_citizen_residents, beneficiary,
    organized, generational, constrained, national).

% Engineers, academics, and professionals admitted on points-based or employer-sponsored routes. The same regime that blocks a displaced family processes them in weeks: they receive residence rights, family reunification, and mobility. Their situation shows that the constraint sorts people by credential and class rather than by any uniform test of need, and their exit is genuinely mobile, since other states compete for them.
narrative_ontology:constraint_stakeholder(border_control_legitimacy__freedom_of_movement_primary, high_skilled_visa_holders, beneficiary,
    moderate, biographical, mobile, global).

% People displaced by conflict, persecution, and climate. They face visa requirements, offshore processing, detention, and pushback, and they have no legal route to most destinations. They bear the arrangement's costs most directly: dangerous transit, indefinite limbo, family separation, and removal to the conditions they fled. Their exit is trapped: they cannot return safely and cannot proceed legally, so the only channels available are the irregular ones the regime itself creates. They are also excluded from every forum that sets the rules.
narrative_ontology:constraint_stakeholder(border_control_legitimacy__freedom_of_movement_primary, displaced_persons, payer,
    powerless, immediate, trapped, global).
narrative_ontology:stakeholder_secondary_role(border_control_legitimacy__freedom_of_movement_primary, displaced_persons, excluded).

% Workers crossing under sponsorship, seasonal, or undocumented status. Their right to stay is tied to an employer, which exposes them to wage theft, unsafe work, and deportation threats, and they pay with remittances, recruitment debt, political voice, and family life. Their exit is constrained: leaving means forfeiting income and possibly returning to worse conditions, so most stay and absorb the costs.
narrative_ontology:constraint_stakeholder(border_control_legitimacy__freedom_of_movement_primary, migrant_workers, payer,
    powerless, biographical, constrained, global).

% People claiming protection. Their status is decided by the same institutions whose authority to exclude is in question, often after detention, work bans, and long waits, and the decision can end in removal to the country they fled. Trapped between unsafe return and a process that may never grant status, they bear the uncertainty of the whole apparatus.
narrative_ontology:constraint_stakeholder(border_control_legitimacy__freedom_of_movement_primary, asylum_seekers, payer,
    powerless, immediate, trapped, national).

% The UN Human Rights Committee, treaty bodies, regional courts, and rights organizations. They interpret the movement provisions, receive petitions, and publish findings, and they can name violations without being able to enforce remedies. They stand outside both the administration and the costs, taking the analytical seat; their authority is interpretive and depends on states' willingness to be named.
narrative_ontology:constraint_stakeholder(border_control_legitimacy__freedom_of_movement_primary, human_rights_treaty_bodies, observer,
    institutional, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(border_control_legitimacy__freedom_of_movement_primary, territorial_state_governments).
narrative_ontology:fixing_cost_class(border_control_legitimacy__freedom_of_movement_primary, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Allocates jurisdiction among territorially organized legal orders: which community's law, protection obligations, and entitlements apply to a person, and how states coordinate reciprocal obligations without conflict. On this reading the allocation is a genuine coordination problem; exclusion is not the mechanism that solves it.
% TRANSFER_FUNCTION: Moves labor and authority: from displaced persons, migrant workers, and asylum seekers (who bear detention, removal, precarious status, wage discount, and lost access) to destination states (sovereignty prerogative and political rents), employers (status-segmented labor), and destination residents (rationed membership and welfare).
% ABSENT_VOICES: The people subject to the border are excluded from every forum that sets it: displaced persons and would-be migrants hold no seat in the states that decide their admissibility, and no global body holds authority over the regime. Their objection would be that the coordination story describes an allocation they are the object of, never a party to. The stateless are further out still, lacking the origin-state membership the system presupposes.
% DISAPPEARANCE_RATIONALE: If exclusion authority disappeared overnight, labor markets, welfare entitlements, and political membership would reorganize: employers would lose labor discipline, destination residents' entitlement boundaries would shift, states would lose a core sovereignty claim, smuggling economies would collapse, and millions of displaced people would move. The jurisdictional functions (which law applies, how protection obligations are distributed) would remain and would have to be re-administered. The rearrangement is large but not chaos: the coordination part survives, the exclusion part does not.
% FOUNDING_PROBLEM: Territorially organized legal orders needed to allocate jurisdiction: which community's law and protection apply to which person, how reciprocal obligations are coordinated, and how a resident political community's welfare and safety are maintained. Exclusion authority was layered onto that allocation problem as its enforcement mechanism, justified by security, welfare protection, and public consent.
% FOUNDING_PROBLEM_CORROBORATION: States, the benefiting parties, attest that the founding problem is still live. Outside the beneficiary set: the UN Human Rights Committee (General Comment 27) and regional courts attest that the movement provisions constrain the exclusion mechanism and that protection can be administered without closure authority; labor economists attest that the welfare-protection rationale is not borne out by fiscal estimates; displaced persons' organizations attest that the allocation function operates without them at the table. No state attests that its exclusion apparatus is obsolete, so the genealogy cannot be corroborated from the administering seat.
narrative_ontology:disappearance_verdict(border_control_legitimacy__freedom_of_movement_primary, world_rearranges).
narrative_ontology:founding_problem_status(border_control_legitimacy__freedom_of_movement_primary, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(border_control_legitimacy__freedom_of_movement_primary, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(border_control_legitimacy__freedom_of_movement_primary, 'none', 1).
narrative_ontology:epsilon_provenance(border_control_legitimacy__freedom_of_movement_primary, 0.75, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(border_control_legitimacy__freedom_of_movement_primary_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(border_control_legitimacy__freedom_of_movement_primary, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(border_control_legitimacy__freedom_of_movement_primary_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is high (0.75 at interval end) because the exclusions fall on people for whom the destination society's coordination services are not the contested good: the transfer is labor control, sovereignty rent, and denial of safe passage, and it is decoupled from any marginal coordination cost the state bears. Suppression is higher (0.86): persistence depends on detention, removal, carrier sanctions, and externalized processing rather than on the entrants' consent. Theater is moderate (0.45): screening and protection determination are real functions, but barriers, interception, and deterrence campaigns mostly displace and price movement rather than prevent it, and the sovereignty justification is maintained by visible performance. Accessibility collapse (0.65) is near-complete for displaced persons with no legal route and low for credentialed professionals, which is why the same nominal need is sorted by class. Resistance (0.6) is real: litigation, sanctuary practices, migrant organizing, treaty-body findings, and the irregular transit economy the constraint itself generates. The temporal series run on one shared grid (0, 6, 12, 18, 24, 30) so every metric is authored at every examined point: extractiveness rises with externalization and labor-tying, the theater ratio rises as enforcement becomes more visible and less outcome-effective, and the suppression requirement rises as the enforcement apparatus matures.
 *
 * PERSPECTIVAL GAP:
 *   From the state's seat the arrangement is administration: allocating jurisdiction, screening for safety, matching labor needs, and protecting a bounded welfare community. From employers' seats it is labor supply management. From residents' seats it is the maintenance of membership and entitlement. From the payer seats it is a wall with paperwork: the same institutions that decide whether a claim is credible also decide whether a person may stay, and the coordination story does not describe anything they experience. The treaty-body seat sees the whole structure and can name the divergence but cannot alter it. The engine computes these per-seat classifications from the structural data; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   territorial_state_governments and border_enforcement_agencies sit near the beneficiary end: they set the rules and collect the prerogative, and the state is named as the gain-flow seat because the sovereignty prerogative is what the arrangement produces and what any fix would have to remove (employer surplus is downstream of the state's exclusion). destination_employers sit near the beneficiary end as well, collecting the labor surplus without administering exclusion. destination_citizen_residents sit nearer the symmetric point: bounded membership on one side, securitization costs and contested labor-market effects on the other, which the omega leaves open. high_skilled_visa_holders sit nearer the beneficiary end with mobile exit. displaced_persons, migrant_workers, and asylum_seekers sit near the full-target end with trapped or constrained exit. human_rights_treaty_bodies are analytical. No directionality override is declared: the beneficiary/victim declarations plus exit options already differentiate the seats, and an override keyed to a power atom would blur the institutional state and the institutional treaty body, which stand in opposite structural relations to the constraint.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether this is genuine coordination with an extractive overlay or extraction with a coordination cover story. The check that prevents mislabeling in either direction: the coordination functions the arrangement performs (determining which legal system applies, distributing protection obligations, screening) are satisfiable by jurisdictional regulation alone, and the sibling reading jurisdictional_sovereignty is exactly the constraint that would carry them. What exclusion adds is not a coordination service but control over the labor pool and a sovereignty prerogative. Conversely, the analysis must not collapse the genuine administrative function into extraction wholesale: if exclusion were shown to be inseparable from protection, part of the extractiveness would be coordination cost. That separability question is carried as an omega rather than settled by fiat. The R5 interview is where the mandate question surfaces: the founding problem of jurisdictional allocation is live, while the exclusion mechanism's own justification is contested and attested as still-live only by the parties that benefit from it.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_commitment,
    'Which reading of the border_control_legitimacy kernel does this classification assess, and what would the sibling readings change structurally?',
    'Cross-reading comparison within the kernel family: the same standing arrangement is classified separately under sovereignty_primary and jurisdictional_sovereignty, and the reading-indexed extractiveness values are compared over the fixed referent.',
    'Under sovereignty_primary the exclusion apparatus would carry near-zero extractiveness (a natural prerogative of statehood) and the beneficiary/victim structure would invert; under this reading it carries high extractiveness with the state and employers as beneficiaries and entrants as targets. The disagreement is located in one structural element: whether exclusion authority is entailed by territorial sovereignty.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_commitment, conceptual, 'This story is the freedom_of_movement_primary reading of the border-control kernel; siblings would reverse the beneficiary/victim structure.').

omega_variable(
    coordination_extraction_separability,
    'Is exclusion authority separable from the jurisdictional functions (which law applies, how protection obligations are allocated) that the state also performs?',
    'Comparative institutional analysis of regimes that separate admission from jurisdiction (free-movement unions, internal-open/external-closed systems) and of what actually fails when exclusion is removed.',
    'If separable, the exclusion apparatus is extraction riding on a coordination function that a different constraint provides, and the claimed pure-extraction reading is supported; if inseparable, part of the measured extractiveness is the cost of the coordination itself and the claim weakens toward a hybrid.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(coordination_extraction_separability, empirical, 'Whether border closure is a distinct constraint from jurisdictional administration.').

omega_variable(
    enforcement_effectiveness_vs_displacement,
    'Does enforcement actually reduce entries, or does it displace and price them (deterrence performance, smuggling markets)?',
    'Natural experiments from enforcement surges and barrier construction: compare net entries, overstays, deaths in transit, and smuggling prices before and after.',
    'If enforcement mostly displaces rather than prevents, the theater ratio is higher than authored and the transfer is mostly rent and control rather than protection; if it genuinely prevents, part of the measured cost serves a protection function.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(enforcement_effectiveness_vs_displacement, empirical, 'Whether border enforcement prevents entry or only reroutes and prices it.').

omega_variable(
    destination_resident_net_position,
    'Do destination-country resident workers gain or lose from the exclusion regime?',
    'Labor-economics estimates of wage, fiscal, and housing effects by skill group, compared across periods of different immigration levels.',
    'If residents lose on net, the beneficiary declaration for that seat shrinks and its directionality moves toward the target end; if they gain, the declaration stands.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(destination_resident_net_position, empirical, 'Whether destination residents are net beneficiaries of exclusion.').

omega_variable(
    right_bearer_scope,
    'Is the right of movement universal, held by all persons, or bounded by membership in a scheme of reciprocal state obligations?',
    'Jurisprudential analysis of state practice and treaty interpretation (the ICCPR Article 12 ''lawfully within the territory'' clause against Article 13 and non-refoulement).',
    'If the right is bounded, some declared victims are not bearers of a violated right and the pure-extraction claim weakens toward a legitimate enforcement constraint; if universal, the claim stands.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(right_bearer_scope, conceptual, 'Whether the movement right is universal or membership-bounded.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(border_control_legitimacy__freedom_of_movement_primary, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(bord_tr_t0, border_control_legitimacy__freedom_of_movement_primary, theater_ratio, 0, 0.2).
narrative_ontology:measurement(bord_tr_t6, border_control_legitimacy__freedom_of_movement_primary, theater_ratio, 6, 0.25).
narrative_ontology:measurement(bord_tr_t12, border_control_legitimacy__freedom_of_movement_primary, theater_ratio, 12, 0.3).
narrative_ontology:measurement(bord_tr_t18, border_control_legitimacy__freedom_of_movement_primary, theater_ratio, 18, 0.35).
narrative_ontology:measurement(bord_tr_t24, border_control_legitimacy__freedom_of_movement_primary, theater_ratio, 24, 0.4).
narrative_ontology:measurement(bord_tr_t30, border_control_legitimacy__freedom_of_movement_primary, theater_ratio, 30, 0.45).

% Extraction over time
narrative_ontology:measurement(bord_be_t0, border_control_legitimacy__freedom_of_movement_primary, base_extractiveness, 0, 0.55).
narrative_ontology:measurement(bord_be_t6, border_control_legitimacy__freedom_of_movement_primary, base_extractiveness, 6, 0.6).
narrative_ontology:measurement(bord_be_t12, border_control_legitimacy__freedom_of_movement_primary, base_extractiveness, 12, 0.64).
narrative_ontology:measurement(bord_be_t18, border_control_legitimacy__freedom_of_movement_primary, base_extractiveness, 18, 0.68).
narrative_ontology:measurement(bord_be_t24, border_control_legitimacy__freedom_of_movement_primary, base_extractiveness, 24, 0.72).
narrative_ontology:measurement(bord_be_t30, border_control_legitimacy__freedom_of_movement_primary, base_extractiveness, 30, 0.75).

% Suppression requirement over time
narrative_ontology:measurement(bord_su_t0, border_control_legitimacy__freedom_of_movement_primary, suppression_requirement, 0, 0.5).
narrative_ontology:measurement(bord_su_t6, border_control_legitimacy__freedom_of_movement_primary, suppression_requirement, 6, 0.58).
narrative_ontology:measurement(bord_su_t12, border_control_legitimacy__freedom_of_movement_primary, suppression_requirement, 12, 0.66).
narrative_ontology:measurement(bord_su_t18, border_control_legitimacy__freedom_of_movement_primary, suppression_requirement, 18, 0.74).
narrative_ontology:measurement(bord_su_t24, border_control_legitimacy__freedom_of_movement_primary, suppression_requirement, 24, 0.81).
narrative_ontology:measurement(bord_su_t30, border_control_legitimacy__freedom_of_movement_primary, suppression_requirement, 30, 0.86).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(border_control_legitimacy__freedom_of_movement_primary, enforcement_mechanism).
narrative_ontology:affects_constraint(border_control_legitimacy__freedom_of_movement_primary, border_control_legitimacy__sovereignty_primary).
narrative_ontology:affects_constraint(border_control_legitimacy__freedom_of_movement_primary, border_control_legitimacy__jurisdictional_sovereignty).

% DUAL FORMULATION NOTE:
% The border_control_legitimacy kernel decomposes into three readings that share a referent (the standing exclusion arrangement) and differ in their reading-indexed extractiveness: sovereignty_primary assigns it near-zero (a natural prerogative), jurisdictional_sovereignty assigns partial (a balancing framework), and freedom_of_movement_primary assigns high (an illegitimate closure of a fundamental right). The values differ because the readings differ, not because the arrangement differs.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
