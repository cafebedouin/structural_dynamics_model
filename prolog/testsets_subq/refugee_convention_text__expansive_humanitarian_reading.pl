% ============================================================================
% CONSTRAINT STORY: refugee_convention_text__expansive_humanitarian_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_refugee_convention_text__expansive_humanitarian_reading, []).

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
 *   constraint_id: refugee_convention_text__expansive_humanitarian_reading
 *   human_readable: Expansive Humanitarian Reading of the 1951 Refugee Convention
 *   domain: international_law/migration_governance/human_rights
 *
 * SUMMARY:
 *   The 1951 Refugee Convention and its 1967 Protocol define who is a refugee
 *   and forbid returning them to persecution. This story authors the
 *   expansive humanitarian reading of that text: the Convention as an
 *   unbendable humanitarian mandate whose object and purpose control
 *   interpretation, whose 'well-founded fear' standard reaches generalized
 *   violence and persecution by non-state actors, whose 'particular social
 *   group' ground covers gender, LGBTQ+ and clan-based persecution, and whose
 *   non-refoulement duty is violated by interdiction and offshore processing
 *   rather than satisfied by them. The standing arrangement under contest is
 *   the refugee protection regime as it actually operates: it protects
 *   millions, but it routes most hosting cost onto the displaced and onto
 *   states bordering conflict, and it runs an enforcement apparatus whose
 *   procedural output increasingly serves deflection. Metrics describe that
 *   arrangement as this reading sees it; the claimed type is authored
 *   independently of them.
 *
 * KEY AGENTS:
 *   - wealthy_destination_states: Primary beneficiary (institutional/arbitrage) - collects control and legitimacy, externalizes hosting
 *   - frontline_host_states: Cost-bearing host (institutional/constrained) - hosts the majority, sets camp terms
 *   - asylum_seekers: Primary target (powerless/constrained) - bears limbo, work bans, uncertain status
 *   - interdicted_offshore_detainees: Primary target (powerless/trapped) - held outside ordinary courts
 *   - state_parties_to_convention: Agenda setter (institutional/constrained) - administers and interprets the regime
 *   - unhcr: Interpreter and operator (organized/constrained) - supervisory mandate, donor-dependent
 *   - interpretive_legal_community: Beneficiary (organized/mobile) - portable standing from the interpretive enterprise
 *   - excluded_from_territory_claimants: Excluded voice (powerless/trapped) - never reaches a jurisdiction
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(refugee_convention_text__expansive_humanitarian_reading, 0.7).
domain_priors:suppression_score(refugee_convention_text__expansive_humanitarian_reading, 0.82).
domain_priors:theater_ratio(refugee_convention_text__expansive_humanitarian_reading, 0.55).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(refugee_convention_text__expansive_humanitarian_reading, extractiveness, 0.7).
narrative_ontology:constraint_metric(refugee_convention_text__expansive_humanitarian_reading, suppression_requirement, 0.82).
narrative_ontology:constraint_metric(refugee_convention_text__expansive_humanitarian_reading, theater_ratio, 0.55).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(refugee_convention_text__expansive_humanitarian_reading, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(refugee_convention_text__expansive_humanitarian_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(refugee_convention_text__expansive_humanitarian_reading, tangled_rope).
narrative_ontology:human_readable(refugee_convention_text__expansive_humanitarian_reading, "Expansive Humanitarian Reading of the 1951 Refugee Convention").
narrative_ontology:topic_domain(refugee_convention_text__expansive_humanitarian_reading, "international_law/migration_governance/human_rights").

domain_priors:requires_active_enforcement(refugee_convention_text__expansive_humanitarian_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(refugee_convention_text__expansive_humanitarian_reading, 'f3f098ef-aa53-4f9e-80e6-a59d6b472254').
narrative_ontology:cs_kernel_codification('f3f098ef-aa53-4f9e-80e6-a59d6b472254', fixed_text).
narrative_ontology:cs_authority_grounding('f3f098ef-aa53-4f9e-80e6-a59d6b472254', lineage).
narrative_ontology:cs_interpretation_layer_present('f3f098ef-aa53-4f9e-80e6-a59d6b472254').
narrative_ontology:cs_reading_relation('f3f098ef-aa53-4f9e-80e6-a59d6b472254', refugee_convention_text__restrictive_sovereignty_reading, coexists_with).
narrative_ontology:cs_reading_relation('f3f098ef-aa53-4f9e-80e6-a59d6b472254', refugee_convention_text__procedural_integrity_reading, influences).
narrative_ontology:cs_axiom('f3f098ef-aa53-4f9e-80e6-a59d6b472254', foundational, protection_duty_outranks_sovereign_admission_discretion).
narrative_ontology:cs_axiom_status(protection_duty_outranks_sovereign_admission_discretion, holdable).
narrative_ontology:cs_axiom_grounding('f3f098ef-aa53-4f9e-80e6-a59d6b472254', protection_duty_outranks_sovereign_admission_discretion, deontological).
narrative_ontology:cs_axiom('f3f098ef-aa53-4f9e-80e6-a59d6b472254', foundational, persecution_assessed_by_harm_and_state_failure_not_agent_identity).
narrative_ontology:cs_axiom_status(persecution_assessed_by_harm_and_state_failure_not_agent_identity, holdable).
narrative_ontology:cs_axiom_grounding('f3f098ef-aa53-4f9e-80e6-a59d6b472254', persecution_assessed_by_harm_and_state_failure_not_agent_identity, empirically_contingent).
narrative_ontology:cs_reference_frame('f3f098ef-aa53-4f9e-80e6-a59d6b472254', humanitarian_object_and_purpose_supremacy).
narrative_ontology:cs_drift_state('f3f098ef-aa53-4f9e-80e6-a59d6b472254', contemporary_externalization_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('f3f098ef-aa53-4f9e-80e6-a59d6b472254', '').
narrative_ontology:cs_kernel_id(refugee_convention_text__expansive_humanitarian_reading, refugee_convention_text).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(refugee_convention_text__expansive_humanitarian_reading, wealthy_destination_states).
narrative_ontology:constraint_beneficiary(refugee_convention_text__expansive_humanitarian_reading, interpretive_legal_community).
narrative_ontology:constraint_victim(refugee_convention_text__expansive_humanitarian_reading, asylum_seekers).
narrative_ontology:constraint_victim(refugee_convention_text__expansive_humanitarian_reading, interdicted_offshore_detainees).
narrative_ontology:constraint_victim(refugee_convention_text__expansive_humanitarian_reading, frontline_host_states).
narrative_ontology:constraint_vindicates(refugee_convention_text__expansive_humanitarian_reading, non_refoulement_as_customary_norm).
narrative_ontology:constraint_vindicates(refugee_convention_text__expansive_humanitarian_reading, humanitarian_object_and_purpose_canon).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% The signatory governments collectively: they legislate asylum procedures, staff border controls, argue interpretations before their courts, and negotiate burden-sharing statements. They hold the authority to interpret and enforce the text, and they draw legitimacy from being parties; withdrawal is lawful but would forfeit that legitimacy and invite reciprocal treatment of their own nationals. They are not a single actor: the same government can fund UNHCR while externalizing processing, and different branches of one government can hold opposite readings.
narrative_ontology:constraint_stakeholder(refugee_convention_text__expansive_humanitarian_reading, state_parties_to_convention, agenda_setter,
    institutional, generational, constrained, global).

% The states with the geography and resources to attract most claims. They collect the reputational and control benefits of the protection regime while externalizing the hosting: visas, carrier sanctions, interdiction, safe third country rules, offshore processing, and payments to host states keep most claimants elsewhere. Because each can choose where to deflect to, they hold an exit from obligations the other seats cannot use. They administer policy but do not run the day-to-day protection system, and the fiscal and political cost of admitting claimants directly is what externalization avoids.
narrative_ontology:constraint_stakeholder(refugee_convention_text__expansive_humanitarian_reading, wealthy_destination_states, beneficiary,
    institutional, generational, arbitrage, national).
narrative_ontology:stakeholder_secondary_role(refugee_convention_text__expansive_humanitarian_reading, wealthy_destination_states, agenda_setter).

% States bordering conflict and hosting the large majority of refugees: Turkey, Uganda, Kenya, Jordan, Bangladesh, Pakistan, Chad, Colombia and others. They receive modest funding and resettlement while administering camps, work restrictions, and sometimes return policies. Donor dependence, adjacency to the next conflict, and the terms they set for people on their soil make them both cost-bearers and local agenda setters. Their hosting cost is real but is offset in some cases by aid inflows, labor effects, and political leverage.
narrative_ontology:constraint_stakeholder(refugee_convention_text__expansive_humanitarian_reading, frontline_host_states, payer,
    institutional, generational, constrained, regional).
narrative_ontology:stakeholder_secondary_role(refugee_convention_text__expansive_humanitarian_reading, frontline_host_states, agenda_setter).

% The UN refugee agency holds the Article 35 supervisory mandate: it issues interpretive guidance, performs status determination in many states, runs camps, and advocates before courts and parliaments. It is the authoritative interpreter the expansive reading relies on, but donor states fund it and host states grant access, so it cannot press the reading further than those relationships allow. It is neither a pure observer nor a pure agenda setter.
narrative_ontology:constraint_stakeholder(refugee_convention_text__expansive_humanitarian_reading, unhcr, agenda_setter,
    organized, generational, constrained, global).

% Asylum lawyers, immigration judges, law professors, and NGO litigators. Their employment, standing, and institutional authority grow with the interpretive enterprise: each expansion of 'particular social group' or 'well-founded fear' generates doctrine, litigation and expertise, and their capital is portable across institutions and jurisdictions. They argue over the text without controlling it, and their positions are constrained by the cases that reach them.
narrative_ontology:constraint_stakeholder(refugee_convention_text__expansive_humanitarian_reading, interpretive_legal_community, beneficiary,
    organized, biographical, mobile, national).

% People who have crossed a border and lodged a claim: survivors of generalized violence, non-state persecution, gender-based and LGBTQ+ persecution, and clan-targeted violence. They wait years in limbo with restricted work rights and uncertain status, exposed to detention and to decisions made in procedures they do not control. They can often move within a country but not safely out of the process, and their claims are the ones the expansive reading is about.
narrative_ontology:constraint_stakeholder(refugee_convention_text__expansive_humanitarian_reading, asylum_seekers, payer,
    powerless, biographical, constrained, national).

% People intercepted at sea, pushed back at the border, or transferred to offshore processing sites. They are held outside the ordinary courts that would hear their claims; some are detained for years with no resettlement prospect. The expansive reading treats their transfer as refoulement; the operating system presents it as deterrence. Their exit is closed by legal architecture rather than by personal circumstance.
narrative_ontology:constraint_stakeholder(refugee_convention_text__expansive_humanitarian_reading, interdicted_offshore_detainees, payer,
    powerless, biographical, trapped, national).

% People who would claim protection but never reach a jurisdiction: visa-denied applicants, people returned at airports, boats turned back before landing, and people warehoused in first-asylum countries with no durable status. They are absent from the proceedings that settle the meaning of the text, and the interpretation is decided without them. If present, they would argue that the access condition swallows the protection.
narrative_ontology:constraint_stakeholder(refugee_convention_text__expansive_humanitarian_reading, excluded_from_territory_claimants, excluded,
    powerless, biographical, trapped, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(refugee_convention_text__expansive_humanitarian_reading, wealthy_destination_states).
narrative_ontology:fixing_cost_class(refugee_convention_text__expansive_humanitarian_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Solves a genuine collective-action problem: it gives states one shared definition of who is owed protection, a non-refoulement baseline that lets any state predict what others owe, and a vocabulary for allocating the cost of hosting; without it, each state would adjudicate protection unilaterally and the displaced would be returned by whichever state they reached first.
% TRANSFER_FUNCTION: Moves legal protection (status, non-return, material assistance) toward displaced people, and moves the costs of that protection away from wealthy destination states toward frontline host states, UNHCR, and the displaced themselves, who pay in years of limbo, work bans, detention, and uncertainty.
% ABSENT_VOICES: People who never reach a jurisdiction to make a claim: visa-denied applicants, those returned at airports or turned back at sea, and those warehoused in countries of first asylum without durable status. They are absent because admission control determines who gets to be heard; they would argue that the access condition swallows the protection. The excluded_from_territory_claimants seat records where they are.
% DISAPPEARANCE_RATIONALE: If the Convention and its interpretive apparatus vanished overnight, non-refoulement would survive in fragments (customary law, domestic statutes, human rights treaty article 3 analogues), but the shared definition and the burden-sharing vocabulary would be gone; admissions would become wholly discretionary, host states would lose the legal baseline they cite when they refuse to be the only host, and UNHCR's supervisory role would lose its referent. The arrangements that currently depend on it would reorganize around bilateral deals and discretionary grants.
% FOUNDING_PROBLEM: Post-war European displacement and statelessness after 1945: millions outside any state that would protect them, no shared definition of who owed them protection, and a demonstrated willingness of states to return them to danger.
% FOUNDING_PROBLEM_CORROBORATION: UNHCR and independent displacement data (IDMC, IOM) attest that persecution and unprotected displacement continue at a larger scale than in 1951; courts in multiple jurisdictions attest that the definition still does work in live cases. States holding a restrictive reading attest the opposite: that the founding problem was European and post-war, that what remains is migration control, and that the text should not be read as a general humanitarian mandate.
narrative_ontology:disappearance_verdict(refugee_convention_text__expansive_humanitarian_reading, world_rearranges).
narrative_ontology:founding_problem_status(refugee_convention_text__expansive_humanitarian_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(refugee_convention_text__expansive_humanitarian_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(refugee_convention_text__expansive_humanitarian_reading, 'none', 1).
narrative_ontology:epsilon_provenance(refugee_convention_text__expansive_humanitarian_reading, 0.7, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(refugee_convention_text__expansive_humanitarian_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(refugee_convention_text__expansive_humanitarian_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(refugee_convention_text__expansive_humanitarian_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.70: the arrangement delivers real protection and real costs together. Resettlement absorbs a small fraction of refugees while host states in the Global South host the large majority; claimants spend years without work rights or durable status, and detention is open-ended in several jurisdictions. Suppression is 0.82 because persistence depends on active exclusion (visa regimes, carrier sanctions, interdiction, safe third country rules, detention, offshore processing) rather than on participants preferring the arrangement; suppression is a raw structural property and is not scaled by anything. Theater is 0.55, rising from 0.15: individual assessment is performed while outcomes are strongly driven by nationality, safe-country lists, and accelerated procedures, and 'burden-sharing' language accompanies small funding transfers. Accessibility collapse is 0.60: legal pathways are narrow but not absent, and alternatives exist at high cost (irregular routes, regional asylum). Resistance is 0.55: litigation, UNHCR advocacy, and court pushback on one side, states resisting the expansive reading on the other. The claim is tangled_rope from structure (a genuine coordination function, identified victims, active enforcement), and the metrics were authored descriptively rather than tuned to the claim. Temporal values are period estimates on one shared grid from 1951 to 2024. Fixing cost is prohibitive because the seat that could fix it, wealthy destination states, would have to absorb the hosting and processing obligations that externalization currently avoids, and the fiscal and political cost of that exceeds what the arrangement currently costs them.
 *
 * PERSPECTIVAL GAP:
 *   Seat divergence is structural rather than authored. Destination states at institutional power see coordination: a shared definition, a protection vocabulary, and the legitimacy of being parties, with arbitrage exits that let them choose where to deflect. Frontline host states at the same nominal power see a cost they cannot exit, because geography and donor dependence fix them in place. The interpretive legal community sees a mandate it helps elaborate, with portable standing. Asylum seekers see a procedure that determines their lives, and offshore detainees see an apparatus with no exit at all. The engine derives these per-seat types from the declared roles and exit options; no per-seat type is written here.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are declared as wealthy_destination_states (control, offloaded hosting, legitimacy, arbitrage exits) and interpretive_legal_community (standing and doctrine from the interpretive enterprise, mobile exits). Victims are declared as asylum_seekers (constrained), interdicted_offshore_detainees (trapped), and frontline_host_states (constrained host terms, institutional power). The trapped detainees should sit nearer the full-target end than the constrained claimants, and the destination states nearest the beneficiary end. No overrides are authored: the structural derivation already separates the three institutional seats through their declared roles and exits, and an override would replace a correct derivation with an authored number.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandatrophy question is whether the Convention's mandate has outlived its function. Under this reading it has not: persecution and unprotected displacement persist, so the founding problem is live. What has drifted is the delivery apparatus: theater rises from 0.15 to 0.55 as assessment becomes a performance around predetermined country outcomes, while the coordination function (one definition, a non-refoulement baseline, a burden-sharing vocabulary) remains real. That combination is why the claim is tangled_rope. Authored as rope, the deflection machinery would be invisible; authored as snare, the protection actually delivered would be erased. The classification keeps both facts in view.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_framing_underdetermination,
    'Which structural element is the true locus of the dispute among readings of the 1951 text: the definition of ''well-founded fear'', the scope of ''particular social group'', or the territorial reach of non-refoulement?',
    'Compare the sibling readings'' authored extractiveness, victim sets, and suppression values: if they differ mainly through the victim set, the locus is the protected-person definition; if they differ mainly through suppression, the locus is the reach of non-refoulement.',
    'If the locus is non-refoulement''s territorial reach, this reading is a suppression-side constraint and the restrictive reading differs mainly in power distribution; if the locus is the social-group definition, the readings differ in victim-set membership and diverge at the directionality stage instead.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_framing_underdetermination, conceptual, 'Where the disagreement among readings of the refugee convention kernel is structurally located.').

omega_variable(
    generalized_violence_threshold,
    'How much generalized violence and non-state persecution suffices for well-founded fear, and will domestic courts converge on a threshold?',
    'Track comparative case law across jurisdictions on claims not tied to a specific state agent (country-guidance decisions, appellate rulings on civil war, gang and clan violence) for convergence in outcome rates.',
    'If courts converge on a low threshold, the victim set widens and the extraction visible from the payer seat falls; if they diverge, forum-shopping by claimants becomes the operative determinant and extraction rises for those who cannot shop.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(generalized_violence_threshold, empirical, 'Whether a stable severity threshold for non-state and generalized violence exists.').

omega_variable(
    offshore_processing_refoulement_status,
    'Does transfer to offshore processing or interdiction constitute refoulement, or is it lawful transfer that preserves eventual protection?',
    'Independent monitoring of offshore sites for court access, duration, and resettlement outcomes, plus adjudication in domestic and international courts on whether effective protection exists at the point of transfer.',
    'If transfer is refoulement, suppression sits near the top of its range and destination states are full targets on that dimension; if lawful, the measured suppression reflects deterrence rather than prohibited return and the tangled-rope claim moves toward rope.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(offshore_processing_refoulement_status, empirical, 'Legal status of interdiction and offshore processing under this reading.').

omega_variable(
    host_burden_attribution,
    'Are frontline host states victims of the arrangement, beneficiaries of hosting, or both?',
    'Compare hosting costs with aid inflows, rent and labor-market gains, and the terms host states set for refugees across hosts; examine whether encampment and work restrictions are imposed from outside or chosen locally.',
    'If hosting is net costly, frontline hosts sit on the target side and extraction is redistributed away from them toward destination states; if net beneficial, the victim declaration overstates and their directionality should move toward the beneficiary end.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(host_burden_attribution, empirical, 'Whether hosting states bear net cost from the arrangement.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(refugee_convention_text__expansive_humanitarian_reading, 1951, 2024).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(refu_tr_t1951, refugee_convention_text__expansive_humanitarian_reading, theater_ratio, 1951, 0.15).
narrative_ontology:measurement(refu_tr_t1967, refugee_convention_text__expansive_humanitarian_reading, theater_ratio, 1967, 0.18).
narrative_ontology:measurement(refu_tr_t1985, refugee_convention_text__expansive_humanitarian_reading, theater_ratio, 1985, 0.24).
narrative_ontology:measurement(refu_tr_t1995, refugee_convention_text__expansive_humanitarian_reading, theater_ratio, 1995, 0.32).
narrative_ontology:measurement(refu_tr_t2005, refugee_convention_text__expansive_humanitarian_reading, theater_ratio, 2005, 0.42).
narrative_ontology:measurement(refu_tr_t2015, refugee_convention_text__expansive_humanitarian_reading, theater_ratio, 2015, 0.5).
narrative_ontology:measurement(refu_tr_t2024, refugee_convention_text__expansive_humanitarian_reading, theater_ratio, 2024, 0.55).

% Extraction over time
narrative_ontology:measurement(refu_be_t1951, refugee_convention_text__expansive_humanitarian_reading, base_extractiveness, 1951, 0.4).
narrative_ontology:measurement(refu_be_t1967, refugee_convention_text__expansive_humanitarian_reading, base_extractiveness, 1967, 0.38).
narrative_ontology:measurement(refu_be_t1985, refugee_convention_text__expansive_humanitarian_reading, base_extractiveness, 1985, 0.46).
narrative_ontology:measurement(refu_be_t1995, refugee_convention_text__expansive_humanitarian_reading, base_extractiveness, 1995, 0.54).
narrative_ontology:measurement(refu_be_t2005, refugee_convention_text__expansive_humanitarian_reading, base_extractiveness, 2005, 0.62).
narrative_ontology:measurement(refu_be_t2015, refugee_convention_text__expansive_humanitarian_reading, base_extractiveness, 2015, 0.67).
narrative_ontology:measurement(refu_be_t2024, refugee_convention_text__expansive_humanitarian_reading, base_extractiveness, 2024, 0.7).

% Suppression requirement over time
narrative_ontology:measurement(refu_su_t1951, refugee_convention_text__expansive_humanitarian_reading, suppression_requirement, 1951, 0.22).
narrative_ontology:measurement(refu_su_t1967, refugee_convention_text__expansive_humanitarian_reading, suppression_requirement, 1967, 0.26).
narrative_ontology:measurement(refu_su_t1985, refugee_convention_text__expansive_humanitarian_reading, suppression_requirement, 1985, 0.38).
narrative_ontology:measurement(refu_su_t1995, refugee_convention_text__expansive_humanitarian_reading, suppression_requirement, 1995, 0.52).
narrative_ontology:measurement(refu_su_t2005, refugee_convention_text__expansive_humanitarian_reading, suppression_requirement, 2005, 0.66).
narrative_ontology:measurement(refu_su_t2015, refugee_convention_text__expansive_humanitarian_reading, suppression_requirement, 2015, 0.78).
narrative_ontology:measurement(refu_su_t2024, refugee_convention_text__expansive_humanitarian_reading, suppression_requirement, 2024, 0.82).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(refugee_convention_text__expansive_humanitarian_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(refugee_convention_text__expansive_humanitarian_reading, refugee_convention_text__restrictive_sovereignty_reading).
narrative_ontology:affects_constraint(refugee_convention_text__expansive_humanitarian_reading, refugee_convention_text__procedural_integrity_reading).

% DUAL FORMULATION NOTE:
% The refugee_convention_text kernel instantiates three constraints linked here rather than merged into one: the expansive humanitarian reading, the procedural integrity reading, and the restrictive sovereignty reading. They share the same 1951 text as kernel but differ in what the standing arrangement under contest is taken to be, in victim sets, in authority grounding, and in drift direction; each carries its own extractiveness value. Linking them lets family analysis propagate purity changes between readings while keeping each reading invariant on its own observable.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
