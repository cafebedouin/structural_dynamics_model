% ============================================================================
% CONSTRAINT STORY: zionist_legitimacy_basis__religious_restoration_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_zionist_legitimacy_basis__religious_restoration_reading, []).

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
 *   constraint_id: zionist_legitimacy_basis__religious_restoration_reading
 *   human_readable: Religious-Zionist Redemption Mandate over the Land of Israel
 *   domain: political_history/religion/nationalism
 *
 * SUMMARY:
 *   This constraint is the religious-restoration reading of the Zionist
 *   legitimacy kernel: the claim, articulated most influentially by Rabbi
 *   Tzvi Yehuda HaCohen Kook and the Merkaz HaRav circle after 1967, that the
 *   ingathering and the state are stages of a redemptive process ('the
 *   beginning of the flowering of our redemption') and that the Land of
 *   Israel is a divine gift whose settlement is a positive commandment
 *   binding on the individual and on the state. The reading subordinates
 *   secular political calculation to religious obligation and recasts
 *   territorial withdrawal as a halakhic offense rather than a policy
 *   question. Its institutional carriers are the mercaz yeshivot, the Hesder
 *   system, the state rabbinate, and, from 1974, Gush Emunim and the Yesha
 *   Council; its political expression runs from the National Religious Party
 *   to the Religious Zionist party. It is one reading of a contested kernel:
 *   the same arrangement is read as national liberation or as settler
 *   colonialism by its siblings, and only the religious reading is modeled in
 *   this file, with its own epsilon over the shared referent, its own
 *   beneficiaries, and its own victims.
 *
 * KEY AGENTS:
 *   - rabbinic_yeshiva_establishment: agenda setter (institutional/constrained) - interprets the mandate and holds state religious authority
 *   - settler_municipal_network: primary beneficiary (organized/constrained) - receives land, water, budgets, and protection
 *   - religious_zionist_party_apparatus: agenda setter and beneficiary (institutional/mobile) - converts the mandate into coalition power
 *   - settler_residents: beneficiary and payer (organized/identity_locked) - lives the mandate and bears its exposure
 *   - hesder_conscripts: payer (moderate/constrained) - serves and studies, bearing combat risk
 *   - israeli_conscript_taxpayer_base: payer (organized/constrained) - carries service, tax, and war cost without the mandate
 *   - palestinians_under_military_rule: primary target (powerless/trapped) - bears land transfer and military government
 *   - haredi_anti_zionist_communities: excluded (organized/constrained) - rejects the messianic premise theologically
 *   - reform_and_conservative_movements: excluded (organized/mobile) - rejects the exclusivity of the land mandate
 *   - religious_zionist_dissenters: excluded (moderate/constrained) - reads the same tradition against the occupation
 *   - high_court_of_justice: agenda setter (institutional/constrained) - enforces secular legality over the arrangement
 *   - international_legal_institutions: observer (institutional/analytical) - registers legal exposure without enforcement
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(zionist_legitimacy_basis__religious_restoration_reading, 0.68).
domain_priors:suppression_score(zionist_legitimacy_basis__religious_restoration_reading, 0.65).
domain_priors:theater_ratio(zionist_legitimacy_basis__religious_restoration_reading, 0.32).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(zionist_legitimacy_basis__religious_restoration_reading, extractiveness, 0.68).
narrative_ontology:constraint_metric(zionist_legitimacy_basis__religious_restoration_reading, suppression_requirement, 0.65).
narrative_ontology:constraint_metric(zionist_legitimacy_basis__religious_restoration_reading, theater_ratio, 0.32).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(zionist_legitimacy_basis__religious_restoration_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(zionist_legitimacy_basis__religious_restoration_reading, resistance, 0.62).

% --- Constraint claim ---
narrative_ontology:constraint_claim(zionist_legitimacy_basis__religious_restoration_reading, tangled_rope).
narrative_ontology:human_readable(zionist_legitimacy_basis__religious_restoration_reading, "Religious-Zionist Redemption Mandate over the Land of Israel").
narrative_ontology:topic_domain(zionist_legitimacy_basis__religious_restoration_reading, "political_history/religion/nationalism").

domain_priors:requires_active_enforcement(zionist_legitimacy_basis__religious_restoration_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(zionist_legitimacy_basis__religious_restoration_reading, 'b6d06cc1-36d5-4607-abfe-2b6e74569ccf').
narrative_ontology:cs_kernel_codification('b6d06cc1-36d5-4607-abfe-2b6e74569ccf', fixed_text).
narrative_ontology:cs_authority_grounding('b6d06cc1-36d5-4607-abfe-2b6e74569ccf', lineage).
narrative_ontology:cs_interpretation_layer_present('b6d06cc1-36d5-4607-abfe-2b6e74569ccf').
narrative_ontology:cs_reading_relation('b6d06cc1-36d5-4607-abfe-2b6e74569ccf', zionist_legitimacy_basis__national_liberation_reading, influences).
narrative_ontology:cs_reading_relation('b6d06cc1-36d5-4607-abfe-2b6e74569ccf', zionist_legitimacy_basis__settler_colonial_reading, forecloses).
narrative_ontology:cs_axiom('b6d06cc1-36d5-4607-abfe-2b6e74569ccf', foundational, covenant_title_supersedes_residence_claim).
narrative_ontology:cs_axiom_status(covenant_title_supersedes_residence_claim, holdable).
narrative_ontology:cs_axiom_grounding('b6d06cc1-36d5-4607-abfe-2b6e74569ccf', covenant_title_supersedes_residence_claim, theological).
narrative_ontology:cs_axiom('b6d06cc1-36d5-4607-abfe-2b6e74569ccf', foundational, settlement_is_binding_divine_commandment).
narrative_ontology:cs_axiom_status(settlement_is_binding_divine_commandment, holdable).
narrative_ontology:cs_axiom_grounding('b6d06cc1-36d5-4607-abfe-2b6e74569ccf', settlement_is_binding_divine_commandment, deontological).
narrative_ontology:cs_axiom('b6d06cc1-36d5-4607-abfe-2b6e74569ccf', secondary, pikuach_nefesh_overrides_land_commandment).
narrative_ontology:cs_axiom_status(pikuach_nefesh_overrides_land_commandment, overridden).
narrative_ontology:cs_axiom_grounding('b6d06cc1-36d5-4607-abfe-2b6e74569ccf', pikuach_nefesh_overrides_land_commandment, deontological).
narrative_ontology:cs_reference_frame('b6d06cc1-36d5-4607-abfe-2b6e74569ccf', covenant_title_grounds_sovereignty).
narrative_ontology:cs_drift_state('b6d06cc1-36d5-4607-abfe-2b6e74569ccf', contemporary, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('b6d06cc1-36d5-4607-abfe-2b6e74569ccf', '').
narrative_ontology:cs_kernel_id(zionist_legitimacy_basis__religious_restoration_reading, zionist_legitimacy_basis).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(zionist_legitimacy_basis__religious_restoration_reading, rabbinic_yeshiva_establishment).
narrative_ontology:constraint_beneficiary(zionist_legitimacy_basis__religious_restoration_reading, settler_municipal_network).
narrative_ontology:constraint_beneficiary(zionist_legitimacy_basis__religious_restoration_reading, religious_zionist_party_apparatus).
narrative_ontology:constraint_victim(zionist_legitimacy_basis__religious_restoration_reading, palestinians_under_military_rule).
narrative_ontology:constraint_victim(zionist_legitimacy_basis__religious_restoration_reading, israeli_conscript_taxpayer_base).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(zionist_legitimacy_basis__religious_restoration_reading, settler_residents).
narrative_ontology:constraint_beneficiary(zionist_legitimacy_basis__religious_restoration_reading, hesder_conscripts).
narrative_ontology:constraint_victim(zionist_legitimacy_basis__religious_restoration_reading, settler_residents).
narrative_ontology:constraint_victim(zionist_legitimacy_basis__religious_restoration_reading, hesder_conscripts).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Interprets Torah and rabbinic law as a mandate for Jewish settlement and sovereignty, trains the next generation of rabbis and teachers, and issues rulings that treat territorial withdrawal as a halakhic violation rather than a policy choice. Collects state budgets, holds legal authority over marriage, conversion, and kashrut through the Chief Rabbinate, and staffs the Hesder yeshivot whose students serve in combat units. Its exit is bound rather than free: it cannot repudiate the tradition it speaks from, and it has staked its authority on a reading that events can falsify.
narrative_ontology:constraint_stakeholder(zionist_legitimacy_basis__religious_restoration_reading, rabbinic_yeshiva_establishment, agenda_setter,
    institutional, generational, constrained, national).

% Runs the municipal councils, building companies, and lobbying bodies of the West Bank settlements; allocates land, water, and housing; and converts ideological commitment into permanent infrastructure. Receives state budgets, subsidized housing, and military protection, and benefits from a legal regime that distinguishes residents by nationality. Members can move within Israel, but the institutions' assets and constituents are tied to the settlements' continued existence, so exit means giving up the thing the institution is.
narrative_ontology:constraint_stakeholder(zionist_legitimacy_basis__religious_restoration_reading, settler_municipal_network, beneficiary,
    organized, generational, constrained, regional).

% Translates the rabbinic mandate into coalition demands: budgets for settlements and yeshivot, ministerial control over planning and civil administration, and legal changes that entrench the arrangement. Sits in government and can trade ideological priorities for power, and has done so in both directions. Its exit is comparatively easy (it can leave a coalition), though abandoning the project would cost it its base.
narrative_ontology:constraint_stakeholder(zionist_legitimacy_basis__religious_restoration_reading, religious_zionist_party_apparatus, agenda_setter,
    institutional, biographical, mobile, national).
narrative_ontology:stakeholder_secondary_role(zionist_legitimacy_basis__religious_restoration_reading, religious_zionist_party_apparatus, beneficiary).

% Live the mandate daily: land-dependent commandments, dense communal observance, and military service, in exchange for subsidized housing and the sense of participating in redemption. They also bear road closures, attacks, reserve duty, and the risk of evacuation. Many describe leaving as a religious betrayal rather than a housing decision, which is what makes exit identity-locked rather than merely constrained.
narrative_ontology:constraint_stakeholder(zionist_legitimacy_basis__religious_restoration_reading, settler_residents, beneficiary,
    organized, biographical, identity_locked, regional).
narrative_ontology:stakeholder_secondary_role(zionist_legitimacy_basis__religious_restoration_reading, settler_residents, payer).

% Combine yeshiva study with combat service and supply a disproportionate share of infantry officers and casualties. They receive religious meaning, communal status, and state support, and they pay in years of service and in the moral weight of policing a civilian population. Exemption is possible but socially costly, and refusal on religious grounds is rare and punished.
narrative_ontology:constraint_stakeholder(zionist_legitimacy_basis__religious_restoration_reading, hesder_conscripts, payer,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(zionist_legitimacy_basis__religious_restoration_reading, hesder_conscripts, beneficiary).

% Serves in the same army and pays the same taxes without sharing the religious mandate, and often without its exemptions. Carries war risk, reserve duty, and the international cost of policies many of them oppose, while settlement budgets and coalition power divert resources elsewhere. Emigration is available but expensive; the exemption debate sharpens the sense of unequal burden.
narrative_ontology:constraint_stakeholder(zionist_legitimacy_basis__religious_restoration_reading, israeli_conscript_taxpayer_base, payer,
    organized, biographical, constrained, national).

% Live under a military administration that controls entry, exit, building permits, water allotments, and arrest, while the settlers next door vote in the parliament that governs them. Their land is the resource the arrangement moves. Exit is not real: leaving is dispossession, staying is subject to the regime, and no citizenship or vote over the governing authority is offered.
narrative_ontology:constraint_stakeholder(zionist_legitimacy_basis__religious_restoration_reading, palestinians_under_military_rule, payer,
    powerless, generational, trapped, regional).

% Hold that a return before the Messiah is a transgression and that the state has no religious standing; some pray for its dissolution. They reject the messianic reading entirely, and their objection is theological rather than political. They are excluded from the institutions that define religious authority in the state, though their demographic growth gives them increasing bargaining power.
narrative_ontology:constraint_stakeholder(zionist_legitimacy_basis__religious_restoration_reading, haredi_anti_zionist_communities, excluded,
    organized, generational, constrained, local).

% Read the covenant as universal and the return as one chapter of a shared history, and reject the claim that the land mandate is exclusive. In Israel they are excluded from conversion, marriage, and burial authority by the rabbinate; in the diaspora they are a large part of the Jewish population that funds and argues with the state. Their exit is easy abroad and blocked in Israel.
narrative_ontology:constraint_stakeholder(zionist_legitimacy_basis__religious_restoration_reading, reform_and_conservative_movements, excluded,
    organized, generational, mobile, global).

% Read the same tradition as requiring the protection of the stranger, the pursuit of peace, and the avoidance of unnecessary bloodshed; some treat the occupation as a violation of halakha, not merely of policy. They are marginal in the yeshiva world and the state rabbinate, and are sometimes harassed for it. Exit into secular or diaspora frameworks is possible but would cost them their religious world.
narrative_ontology:constraint_stakeholder(zionist_legitimacy_basis__religious_restoration_reading, religious_zionist_dissenters, excluded,
    moderate, biographical, constrained, local).

% Hears petitions against outposts, land expropriation, and military conduct, and has occasionally ordered evacuations and compensation; it also authorizes the legal architecture of planning and closure. It enforces a secular legality that the messianic reading treats as subordinate to Torah. Its capacity is limited by the government's appetite for compliance and by the Knesset's power to legislate over it.
narrative_ontology:constraint_stakeholder(zionist_legitimacy_basis__religious_restoration_reading, high_court_of_justice, agenda_setter,
    institutional, generational, constrained, national).

% Issue opinions, resolutions, and warrants declaring the settlements unlawful, with no enforcement capacity inside the territory. Their authority is rejected by the state and by the religious reading as gentile law. They provide a register of the arrangement's legal exposure rather than a constraint on its operation.
narrative_ontology:constraint_stakeholder(zionist_legitimacy_basis__religious_restoration_reading, international_legal_institutions, observer,
    institutional, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(zionist_legitimacy_basis__religious_restoration_reading, settler_municipal_network).
narrative_ontology:fixing_cost_class(zionist_legitimacy_basis__religious_restoration_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides an authoritative procedure for a community that must reconcile a modern secular state with premodern covenantal obligation: it tells adherents where they may live, when they must serve, how to observe land-dependent commandments, whom they may marry, and how to read political events as stages of redemption. It coordinates a calendar, an education system, a marriage and burial registry, a settlement allocation mechanism, and a fundraising network across a dispersed population.
% TRANSFER_FUNCTION: Moves control of land, water, and planning from the Palestinian residents of the West Bank and East Jerusalem to settler municipalities and their councils; moves state budget, housing subsidies, security protection, and legal accommodation to the yeshiva and settlement network and to the parties that represent it; moves military service and war risk onto conscripts, including the Hesder soldiers who are among the most exposed; and moves religious authority from individual observance to institutional rabbinic bodies.
% ABSENT_VOICES: The Palestinian population under military administration, which has no vote over the authority that governs it, no citizenship, and no seat in the rabbinic or civil conversation; Haredi anti-Zionist theologians who hold the return before the Messiah to be a transgression; Reform and Conservative Jews, excluded from conversion, marriage, and burial authority; women, excluded from the rabbinical courts that govern marriage and divorce; and religious-Zionist dissenters who read the same tradition as requiring the protection of the stranger. All would object if seated, and none is seated.
% DISAPPEARANCE_RATIONALE: If the religious-restoration mandate vanished overnight, the settlement enterprise would lose its manpower pipeline, its halakhic defense, and much of its coalition weight; army deployment, West Bank municipal budgets, and the state's own self-description would reorganize around a different legitimacy story. The military administration of the Palestinian population would remain under some arrangement, but it would have to be justified in other terms or abandoned.
% FOUNDING_PROBLEM: Religious Zionism began with the problem of a secular, non-observant state that Jews were building without a divine mandate: how could a devout Jew participate in a sovereignty that did not observe Torah without treating it as a rival to the Messiah? The 1967 conquest sharpened it: the biblical heartland, with a large non-Jewish population, came under Jewish control, and the tradition's quietist waiting collided with the possibility that redemption had begun and required human action to complete.
% FOUNDING_PROBLEM_CORROBORATION: Historians of religious Zionism (Ravitzky, Inbari, Mirsky, Aran) and the movement's own internal critics (Netivot Shalom, Rabbis for Human Rights, Torat Tzedek) attest the founding problem and disagree about whether it is solved; Haredi anti-Zionist polemicists (Edah HaCharedit, Satmar) attest it from the opposite direction, holding it unsolved and the attempt illicit. The movement's institutions attest it is still live by continuing to frame settlement as redemptive. No party outside the benefiting set attests that it has been resolved in the movement's favor.
narrative_ontology:disappearance_verdict(zionist_legitimacy_basis__religious_restoration_reading, world_rearranges).
narrative_ontology:founding_problem_status(zionist_legitimacy_basis__religious_restoration_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(zionist_legitimacy_basis__religious_restoration_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(zionist_legitimacy_basis__religious_restoration_reading, 'none', 1).
narrative_ontology:epsilon_provenance(zionist_legitimacy_basis__religious_restoration_reading, 0.68, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(zionist_legitimacy_basis__religious_restoration_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(zionist_legitimacy_basis__religious_restoration_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(zionist_legitimacy_basis__religious_restoration_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is high (0.68) because the arrangement persistently moves land, water, planning authority, and budget while supplying genuine coordination to its own community. Suppression is high (0.65) and is a raw structural property, not scaled by anything: it is the military administration, permit regime, closure, and detention system, plus the social discipline inside the community that makes dissent expensive. Theater is moderate (0.32): ritual and ideological performance is real, but the function has not atrophied, so this is not a piton. Accessibility collapse (0.55) and resistance (0.62) are mid-range: exit exists for most seats but is costly, and the arrangement meets sustained opposition. The temporal series runs on one shared grid: suppression dips in the Oslo decade and hardens again after 2000, while extractiveness rises as the settler population grows from a few thousand toward seven hundred thousand.
 *
 * PERSPECTIVAL GAP:
 *   From the rabbinic seat the arrangement is a commandment whose costs are the willing price of redemption; from the Palestinian seat it is a military government that has taken land and denied political membership for two generations; from the conscript seat it is a burden imposed in the name of a mandate not everyone shares. The same structure computes differently because the seats differ in what flows to them and in what exit they hold, not because the facts differ.
 *
 * DIRECTIONALITY LOGIC:
 *   The yeshiva establishment, settlement municipalities, and party apparatus sit near the beneficiary end: they receive budgets, land, and authority, and their exit is constrained by commitment rather than force. Palestinians under military rule sit at the full target end: they are the population from whom land and movement are taken, with no exit that is not dispossession. The conscript and taxpayer seats sit nearer the middle: they receive protection and identity goods and pay in service, tax, and war risk. Settler residents are the hardest seat to place, subsidized in flow but identity-locked in exposure. The High Court and international institutions enforce and contest legality without collecting from the arrangement, so they compute near symmetric.
 *
 * MANDATROPHY ANALYSIS:
 *   The original mandate of religious Zionism was to make participation in a secular state religiously defensible. That function is largely spent: the state is now defended by the religious community more than the reverse, and the theological apparatus has shifted from reconciling adherents to a secular state to directing the state's territorial policy. The arrangement has not atrophied into pure theater (the theater ratio stays moderate), because the mandate is actively enforced and actively contested; but the inversion of the original direction is the mandatrophic signature to watch. The classification as a tangled rope rather than a piton or a snare turns on that: a genuine coordination function is still performed, and a concentrated set of institutions profits from it.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This constraint is one reading of the kernel zionist_legitimacy_basis; where does the dispute between the religious_restoration_reading and its siblings (national_liberation_reading, settler_colonial_reading) actually sit structurally?',
    'Compare the three readings'' authored structural data side by side: beneficiary sets, victim sets, axioms, drift directions. Each reading is a separate constraint with its own epsilon over the shared referent, and the kernel verdict is the pattern across them.',
    'If the readings differ only in legitimacy vocabulary while agreeing on who benefits and who pays, the kernel is a framing dispute. If they differ in who is declared beneficiary and victim, the readings instantiate structurally different constraints from the same history.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Where the sibling readings structurally diverge on the shared kernel.').

omega_variable(
    rabbinic_mandate_vs_state_agency,
    'Does the rabbinic reading actually drive settlement and war policy, or does it ratify decisions made by security and coalition actors who then use it for legitimacy?',
    'Decision-trace analysis of specific outposts and budgets: whether approvals followed rabbinic declarations or coalition arithmetic, and whether rabbinic objection ever reversed a state decision (the 2005 disengagement, Amona, the judicial-overhaul fight).',
    'If the rabbinate ratifies rather than drives, the yeshiva establishment is a beneficiary of the arrangement more than an agenda_setter, and the cost should be attributed to the state apparatus rather than to the theology.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(rabbinic_mandate_vs_state_agency, empirical, 'Whether religious authority is causal or legitimating in settlement policy.').

omega_variable(
    redemption_completion_boundary,
    'Is the State of Israel, within this reading, already the sacred vessel of redemption, or an instrument that must be compelled to fulfill the mandate?',
    'Track internal rabbinic disputes: the ''beginning of redemption'' sanctity line against the post-disengagement critique that treats the state as an obstacle, plus the Haredi-leaning positions inside the same camp.',
    'If the state is an obstacle it becomes a target rather than a beneficiary, and its courts, evacuations, and army are costs borne by the religious community. If the state is sacred, the community is a beneficiary of the state and the costs fall only on those outside it.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(redemption_completion_boundary, conceptual, 'Where the reading places the state in the redemptive hierarchy.').

omega_variable(
    non_jewish_status_under_covenant,
    'What halakhic status does the reading assign to the non-Jewish population under its control: resident alien with protected rights, or no recognized claim at all?',
    'Survey the responsa and political theology of the mercaz rabbis and the Chief Rabbinate on non-Jewish residents, and compare them with administrative practice (permits, civic status, law enforcement).',
    'A recognized resident-alien status would cap the cost at something like tribute and residence and make the arrangement a hierarchical coordination. A statusless reading makes it total for that seat and pushes the per-seat classification toward snare.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(non_jewish_status_under_covenant, conceptual, 'Whether the covenant framework assigns the governed non-Jewish population any status.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(zionist_legitimacy_basis__religious_restoration_reading, 0, 58).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(zion_tr_t0, zionist_legitimacy_basis__religious_restoration_reading, theater_ratio, 0, 0.15).
narrative_ontology:measurement(zion_tr_t10, zionist_legitimacy_basis__religious_restoration_reading, theater_ratio, 10, 0.2).
narrative_ontology:measurement(zion_tr_t20, zionist_legitimacy_basis__religious_restoration_reading, theater_ratio, 20, 0.24).
narrative_ontology:measurement(zion_tr_t30, zionist_legitimacy_basis__religious_restoration_reading, theater_ratio, 30, 0.27).
narrative_ontology:measurement(zion_tr_t40, zionist_legitimacy_basis__religious_restoration_reading, theater_ratio, 40, 0.29).
narrative_ontology:measurement(zion_tr_t50, zionist_legitimacy_basis__religious_restoration_reading, theater_ratio, 50, 0.31).
narrative_ontology:measurement(zion_tr_t58, zionist_legitimacy_basis__religious_restoration_reading, theater_ratio, 58, 0.32).

% Extraction over time
narrative_ontology:measurement(zion_be_t0, zionist_legitimacy_basis__religious_restoration_reading, base_extractiveness, 0, 0.4).
narrative_ontology:measurement(zion_be_t10, zionist_legitimacy_basis__religious_restoration_reading, base_extractiveness, 10, 0.5).
narrative_ontology:measurement(zion_be_t20, zionist_legitimacy_basis__religious_restoration_reading, base_extractiveness, 20, 0.56).
narrative_ontology:measurement(zion_be_t30, zionist_legitimacy_basis__religious_restoration_reading, base_extractiveness, 30, 0.6).
narrative_ontology:measurement(zion_be_t40, zionist_legitimacy_basis__religious_restoration_reading, base_extractiveness, 40, 0.63).
narrative_ontology:measurement(zion_be_t50, zionist_legitimacy_basis__religious_restoration_reading, base_extractiveness, 50, 0.66).
narrative_ontology:measurement(zion_be_t58, zionist_legitimacy_basis__religious_restoration_reading, base_extractiveness, 58, 0.68).

% Suppression requirement over time
narrative_ontology:measurement(zion_su_t0, zionist_legitimacy_basis__religious_restoration_reading, suppression_requirement, 0, 0.42).
narrative_ontology:measurement(zion_su_t10, zionist_legitimacy_basis__religious_restoration_reading, suppression_requirement, 10, 0.48).
narrative_ontology:measurement(zion_su_t20, zionist_legitimacy_basis__religious_restoration_reading, suppression_requirement, 20, 0.52).
narrative_ontology:measurement(zion_su_t30, zionist_legitimacy_basis__religious_restoration_reading, suppression_requirement, 30, 0.5).
narrative_ontology:measurement(zion_su_t40, zionist_legitimacy_basis__religious_restoration_reading, suppression_requirement, 40, 0.58).
narrative_ontology:measurement(zion_su_t50, zionist_legitimacy_basis__religious_restoration_reading, suppression_requirement, 50, 0.6).
narrative_ontology:measurement(zion_su_t58, zionist_legitimacy_basis__religious_restoration_reading, suppression_requirement, 58, 0.65).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(zionist_legitimacy_basis__religious_restoration_reading, identity_coordination).
narrative_ontology:affects_constraint(zionist_legitimacy_basis__religious_restoration_reading, national_liberation_reading).
narrative_ontology:affects_constraint(zionist_legitimacy_basis__religious_restoration_reading, settler_colonial_reading).

% DUAL FORMULATION NOTE:
% The three readings form one constraint family over the shared kernel. They are not one constraint with a measurement parameter: each authors its own epsilon over the same referent, its own beneficiary and victim sets, and its own structural type. The religious reading influences the national-liberation reading (it supplies manpower, legitimacy, and a maximalist territorial claim to the same project) and forecloses the normative core of the settler-colonial reading (covenant title against prior-residence claim).

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
