% ============================================================================
% CONSTRAINT STORY: tordesillas_demarcation_kernel__spanish_conquest_legitimation
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_tordesillas_demarcation_kernel__spanish_conquest_legitimation, []).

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
    narrative_ontology:suppression_profile/2,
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
 *   constraint_id: tordesillas_demarcation_kernel__spanish_conquest_legitimation
 *   human_readable: Papal Donation as Title for Conquest and Indigenous Subjugation West of the Line
 *   domain: international_law/colonial_history/sovereignty_theory
 *
 * SUMMARY:
 *   The 1493 bulls (Eximiae Devotionis and Inter Caetera) granted the Spanish
 *   monarchs the lands and islands west of an Atlantic meridian 'not actually
 *   possessed by any Christian prince', together with a mandate to instruct
 *   their peoples in the faith; the Treaty of Tordesillas moved the line and
 *   bound the Portuguese crown to the eastern side. This story is the
 *   Spanish-conquest reading of that kernel: the donation is treated not as a
 *   bar against European rivals but as a positive title over the lands and
 *   peoples themselves, and therefore as the warrant for the requerimiento's
 *   demand for submission, war against those who resist, the encomienda's
 *   tribute-and-labor relation, and missionary incorporation. It is claimed
 *   as a snare: the arrangement has a real coordination function (it
 *   allocated the non-Christian world among Christian crowns without war
 *   between them and organized a church establishment in the Indies), but
 *   that coordination runs among the extractors rather than between them and
 *   the governed, and its persistence has depended on destroying or closing
 *   indigenous alternatives while concentrating labor, tribute, land, and
 *   religious authority in the Crown, the encomendero class, and the
 *   ecclesiastical establishment. Extractiveness is high for this reading
 *   because the governed population never consented to the instrument. The
 *   sibling reading of the same kernel (portuguese_exploration_legitimation)
 *   reads the same instruments as confirmation of prior exploration and
 *   exclusion of European rivals; it shares the kernel but differs in what
 *   the donation conveys, in victim set, and in extractiveness, and the two
 *   are linked through network.affects_constraints rather than merged.
 *
 * KEY AGENTS:
 *   - spanish_crown_and_council_of_the_indies: agenda setter and institutional beneficiary (institutional/arbitrage) - holds the title, collects the quinto real and tribute, administers the church through the patronato
 *   - holy_see: grantor constrained by its own grant (institutional/constrained) - issues the donation, then loses administrative control of it to the Crown
 *   - encomendero_class: direct beneficiary (powerful/constrained) - collects tribute and labor in exchange for protection and instruction
 *   - indies_ecclesiastical_establishment: beneficiary and internal critic (organized/constrained) - receives tithes and labor while producing the sharpest critique of the arrangement
 *   - indigenous_pueblos_west_of_line: primary target (powerless/constrained) - bears tribute, labor drafts, relocation, and conversion
 *   - indigenous_nobility_caciques: intermediary target (moderate/constrained) - collects tribute for the Crown while losing the sovereignty of their polities
 *   - las_casas_and_indigenous_rights_advocates: internal observer (moderate/constrained) - argues the conquest is unjust from within the Spanish legal order
 *   - indigenous_polities_outside_spanish_control: excluded organized resistance (organized/constrained) - never submitted, no standing in the juridical debate, the empirical limit of the constraint's reach
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(tordesillas_demarcation_kernel__spanish_conquest_legitimation, 0.78).
domain_priors:suppression_score(tordesillas_demarcation_kernel__spanish_conquest_legitimation, 0.75).
domain_priors:theater_ratio(tordesillas_demarcation_kernel__spanish_conquest_legitimation, 0.55).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(tordesillas_demarcation_kernel__spanish_conquest_legitimation, extractiveness, 0.78).
narrative_ontology:constraint_metric(tordesillas_demarcation_kernel__spanish_conquest_legitimation, suppression_requirement, 0.75).
narrative_ontology:constraint_metric(tordesillas_demarcation_kernel__spanish_conquest_legitimation, theater_ratio, 0.55).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(tordesillas_demarcation_kernel__spanish_conquest_legitimation, accessibility_collapse, 0.75).
narrative_ontology:constraint_metric(tordesillas_demarcation_kernel__spanish_conquest_legitimation, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(tordesillas_demarcation_kernel__spanish_conquest_legitimation, snare).
narrative_ontology:human_readable(tordesillas_demarcation_kernel__spanish_conquest_legitimation, "Papal Donation as Title for Conquest and Indigenous Subjugation West of the Line").
narrative_ontology:topic_domain(tordesillas_demarcation_kernel__spanish_conquest_legitimation, "international_law/colonial_history/sovereignty_theory").

domain_priors:requires_active_enforcement(tordesillas_demarcation_kernel__spanish_conquest_legitimation).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(tordesillas_demarcation_kernel__spanish_conquest_legitimation, 'dea0b35d-1b91-4f56-aa60-2392550ad0a9').
narrative_ontology:cs_kernel_codification('dea0b35d-1b91-4f56-aa60-2392550ad0a9', fixed_text).
narrative_ontology:cs_authority_grounding('dea0b35d-1b91-4f56-aa60-2392550ad0a9', extraction).
narrative_ontology:cs_interpretation_layer_present('dea0b35d-1b91-4f56-aa60-2392550ad0a9').
narrative_ontology:cs_reading_relation('dea0b35d-1b91-4f56-aa60-2392550ad0a9', tordesillas_demarcation_kernel__portuguese_exploration_legitimation, coexists_with).
narrative_ontology:cs_axiom('dea0b35d-1b91-4f56-aa60-2392550ad0a9', foundational, papal_donation_confers_dominium_and_evangelization_title).
narrative_ontology:cs_axiom_status(papal_donation_confers_dominium_and_evangelization_title, overridden).
narrative_ontology:cs_axiom_grounding('dea0b35d-1b91-4f56-aa60-2392550ad0a9', papal_donation_confers_dominium_and_evangelization_title, theological).
narrative_ontology:cs_axiom('dea0b35d-1b91-4f56-aa60-2392550ad0a9', foundational, resistance_to_evangelization_justifies_war_and_service).
narrative_ontology:cs_axiom_status(resistance_to_evangelization_justifies_war_and_service, overridden).
narrative_ontology:cs_axiom_grounding('dea0b35d-1b91-4f56-aa60-2392550ad0a9', resistance_to_evangelization_justifies_war_and_service, instrumental).
narrative_ontology:cs_reference_frame('dea0b35d-1b91-4f56-aa60-2392550ad0a9', papal_donation_as_title_deed).
narrative_ontology:cs_drift_state('dea0b35d-1b91-4f56-aa60-2392550ad0a9', contemporary_post_decolonization, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('dea0b35d-1b91-4f56-aa60-2392550ad0a9', '').
narrative_ontology:cs_kernel_id(tordesillas_demarcation_kernel__spanish_conquest_legitimation, tordesillas_demarcation_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(tordesillas_demarcation_kernel__spanish_conquest_legitimation, spanish_crown_and_council_of_the_indies).
narrative_ontology:constraint_beneficiary(tordesillas_demarcation_kernel__spanish_conquest_legitimation, encomendero_class).
narrative_ontology:constraint_beneficiary(tordesillas_demarcation_kernel__spanish_conquest_legitimation, indies_ecclesiastical_establishment).
narrative_ontology:constraint_victim(tordesillas_demarcation_kernel__spanish_conquest_legitimation, indigenous_pueblos_west_of_line).
narrative_ontology:constraint_victim(tordesillas_demarcation_kernel__spanish_conquest_legitimation, indigenous_nobility_caciques).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(tordesillas_demarcation_kernel__spanish_conquest_legitimation, indigenous_nobility_caciques).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Claims sovereignty over all lands west of the meridian 'not actually possessed by any Christian prince', collects the quinto real and the tribute rolls, appoints viceroys and audiencia judges, and administers the church in the Indies through the patronato. It keeps several legitimation instruments available at once (the papal donation, just war after resistance, voluntary submission through the requerimiento) and can shift among them when one comes under attack, as it did after 1550 when the papal title was pressed by its own theologians.
narrative_ontology:constraint_stakeholder(tordesillas_demarcation_kernel__spanish_conquest_legitimation, spanish_crown_and_council_of_the_indies, agenda_setter,
    institutional, generational, arbitrage, continental).

% Issued the 1493 bulls granting the Spanish monarchs the lands and islands west of the meridian together with a mandate to instruct their peoples in the faith. Its plenitude of power is the source of the Spanish claim, but execution of the grant in the Indies runs through the Crown, which acquired control of church appointments, tithe revenue, and missionary personnel; the popes keep doctrinal authority while the Crown holds the administrative machinery.
narrative_ontology:constraint_stakeholder(tordesillas_demarcation_kernel__spanish_conquest_legitimation, holy_see, agenda_setter,
    institutional, civilizational, constrained, universal).

% Holds grants of indigenous tribute and labor in return for protection and instruction in the faith. Collects surplus labor and produce from assigned communities, lobbies for perpetuity of the grants, and finances frontier warfare. Its privilege is contested by the Crown (the New Laws of 1542, suspended in 1545 after rebellion in Peru) and it is tied to the Indies because its wealth and standing are invested there.
narrative_ontology:constraint_stakeholder(tordesillas_demarcation_kernel__spanish_conquest_legitimation, encomendero_class, beneficiary,
    powerful, biographical, constrained, regional).

% Mendicant orders, secular clergy, bishoprics, and doctrinas that receive tithes, land, and the labor of converts and that run the sacraments, schooling, and reducciones. The same establishment produces the sharpest internal critique of the arrangement (Montesinos in 1511, Las Casas) and the personnel who administer it; its revenue and pastoral authority both depend on the colonial order it criticizes.
narrative_ontology:constraint_stakeholder(tordesillas_demarcation_kernel__spanish_conquest_legitimation, indies_ecclesiastical_establishment, beneficiary,
    organized, generational, constrained, regional).

% Communities whose lands are assigned by a document they never saw and whose labor, tribute, and religious practice are administered by the Crown, the encomenderos, and the missionaries. They can litigate in the audiencias, flee to the frontier, or revolt, and they do all three; the majority remain inside the tributary system under demographic collapse, forced relocation, and obligatory labor drafts (mita, repartimiento).
narrative_ontology:constraint_stakeholder(tordesillas_demarcation_kernel__spanish_conquest_legitimation, indigenous_pueblos_west_of_line, payer,
    powerless, generational, constrained, continental).

% The tlatoque, kurakas, and caciques who keep recognized status under Spanish rule in exchange for collecting tribute, organizing corvÃ©e labor, and enforcing Christian practice in their communities. They lose the sovereignty of their polities while retaining local authority and tax exemptions; they are both the intermediaries through whom extraction reaches the community and the communities' advocates in Spanish courts.
narrative_ontology:constraint_stakeholder(tordesillas_demarcation_kernel__spanish_conquest_legitimation, indigenous_nobility_caciques, payer,
    moderate, biographical, constrained, local).
narrative_ontology:stakeholder_secondary_role(tordesillas_demarcation_kernel__spanish_conquest_legitimation, indigenous_nobility_caciques, beneficiary).

% Dominican and secular clergy, the protectorÃ­a de indios, and later jurists who argue from inside the Spanish legal order that the conquest is unjust and the encomienda unlawful. They document mortality and abuse, argue before the Council of the Indies and the 1550-51 junta at Valladolid, and win the New Laws and the 1537 declaration that indigenous peoples are capable of faith and dominion, though enforcement of those wins is partial and repeatedly suspended.
narrative_ontology:constraint_stakeholder(tordesillas_demarcation_kernel__spanish_conquest_legitimation, las_casas_and_indigenous_rights_advocates, observer,
    moderate, biographical, constrained, regional).

% Peoples who never submitted to the tributary system, including the Mapuche south of the BiobÃ­o, the Chichimec confederations, the Pueblos (who expelled the Spanish in 1680), and Amazonian groups. The legal order classifies their lands as 'tierra de guerra' and their resistance as just cause for war and enslavement; they have no standing in the juridical debate over the donation, but they are the empirical limit of its reach, cited both as justification for the conquest and as evidence of its failure.
narrative_ontology:constraint_stakeholder(tordesillas_demarcation_kernel__spanish_conquest_legitimation, indigenous_polities_outside_spanish_control, excluded,
    organized, generational, constrained, regional).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(tordesillas_demarcation_kernel__spanish_conquest_legitimation, spanish_crown_and_council_of_the_indies).
narrative_ontology:fixing_cost_class(tordesillas_demarcation_kernel__spanish_conquest_legitimation, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Allocates evangelization and conquest jurisdiction among Christian crowns without war among them, and supplies the legal-constitutional frame within which the Spanish Indies were administered: the Crown as universal patron of the church, the encomienda as a tribute-for-protection-and-instruction relation, and the audiencias as a forum for indigenous litigation.
% TRANSFER_FUNCTION: Moves indigenous labor, tribute, land, and religious allegiance toward the Spanish Crown (quinto real, tribute rolls), the encomendero class (labor services and produce), and the ecclesiastical establishment (tithes, doctrina labor, converts); in the other direction it moves legal protection, sacraments, and a claim of incorporation into Christendom toward indigenous communities.
% ABSENT_VOICES: Indigenous polities themselves: no indigenous delegate sat in the 1550-51 Valladolid junta on their status, and the 1493 bulls gave them no standing. They objected in practice through revolt (TaÃ­no 1511, MixtÃ³n, Vilcabamba, Arauco, Pueblo 1680), litigation in the audiencias, and flight to unconquered territory.
% DISAPPEARANCE_RATIONALE: If the papal title and the patronato-encomienda structure it licensed vanished overnight, Latin American land tenure, the church's legal position, and the vestigial discovery doctrine in property law would all reorganize: the Crown's title chain, the mission system, and the tributary basis of colonial revenue rest on it, and the 'just war' frame for resistance depended on the title.
% FOUNDING_PROBLEM: By what title may a Christian prince occupy newly encountered lands and subject their peoples, and how may the evangelization and conquest of the non-Christian world be divided among Christian crowns without war among them?
% FOUNDING_PROBLEM_CORROBORATION: Vitoria's De Indis (1539) and Las Casas's BrevÃ­sima relaciÃ³n (1552) contested the title from inside the Spanish theological establishment but outside the beneficiary set; the Holy See's 2023 statement that the doctrine of discovery is not Catholic teaching attests that the papal premise is no longer held; contemporary indigenous-rights litigation attests that the subjection the bulls licensed is still contested in property and sovereignty law. No indigenous witness appears in the bulls or in the Tordesillas instrument itself.
narrative_ontology:disappearance_verdict(tordesillas_demarcation_kernel__spanish_conquest_legitimation, world_rearranges).
narrative_ontology:founding_problem_status(tordesillas_demarcation_kernel__spanish_conquest_legitimation, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(tordesillas_demarcation_kernel__spanish_conquest_legitimation, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(tordesillas_demarcation_kernel__spanish_conquest_legitimation, 'none', 1).
narrative_ontology:epsilon_provenance(tordesillas_demarcation_kernel__spanish_conquest_legitimation, 0.78, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(tordesillas_demarcation_kernel__spanish_conquest_legitimation_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(tordesillas_demarcation_kernel__spanish_conquest_legitimation, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(tordesillas_demarcation_kernel__spanish_conquest_legitimation_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.78) is high because the arrangement's output is not incidental to it: tribute rolls, mita and repartimiento drafts, and land grants are the revenue basis of the colony, and they continue to shape land and labor relations after independence. Suppression (0.75) reflects military conquest, forced relocation into reducciones, obligatory conversion, and the destruction of temples and elite structures; it is below the maximum because the Spanish legal order also gave indigenous litigants real though unequal forums, and because large regions were never subdued. Theater ratio (0.55) is moderate-high: the juridical-theological apparatus is elaborate (the requerimiento read to people who could not understand it, lawsuits, treatises, the 1550-51 Valladolid junta) relative to the practical function it performs, and it rises over time as the papal title becomes inert while the legal residue is maintained. Accessibility collapse (0.75) is high in the core zones, where indigenous political alternatives were destroyed, but not total: the unconquered frontier, the survival of languages, and the persistence of non-Christian practice keep it below 0.9. Resistance (0.55) counts the TaÃ­no revolt of 1511, the MixtÃ³n War, the Vilcabamba resistance, the Arauco war, and the Pueblo Revolt of 1680, as well as litigation, flight, and the internal Spanish critique. The claim (snare) and the metrics are authored independently: the coordination function is genuine, and the snare claim records that it is coordination among the extractors. Temporal measurements share one grid (1493, 1512, 1537, 1550, 1680, 1820, 2023) so every tracked metric is authored at every examined point.
 *
 * PERSPECTIVAL GAP:
 *   From the Crown's seat the arrangement is a universal monarchy carrying obligations of protection and evangelization, its authority delegated by the pope and exercised through councils and audiencias. From the encomendero's seat it is a lawful reward for conquest and settlement, threatened by royal envy and clerical slander. From the missionary's seat it is a genuine mission whose abuses must be reformed. From the Holy See's seat it is a delegated spiritual authority whose administration has passed into the Crown's hands. From the indigenous commoner's seat it is a tributary and labor order with no voice in the instrument that assigns them. From the cacique's seat it is a system that confirms local standing while dissolving the polity that gave the standing meaning. These are positional differences in what flows to or from each seat, not merely differences of opinion, and the engine should compute them from the declared power, exit, and role data rather than from this prose.
 *
 * DIRECTIONALITY LOGIC:
 *   The beneficiary declarations place the Crown, the encomendero class, and the ecclesiastical establishment near the beneficiary end (low d): each collects tribute, labor, tithes, or authority from the arrangement, and their exits are relatively open (the Crown in particular can arbitrage among available titles). The victim declarations place indigenous communities and the cacique seat near the target end (high d): they bear the extraction, and their exit options are constrained at best. The caciques' secondary beneficiary role keeps them off the full-target end. The Holy See is deliberately not declared as beneficiary or victim: it is the grantor, but its administrative authority in the Indies was captured by the patronato, so its structural position is neither the Crown's nor the governed's. Because directionality overrides key on power atom, an override could not separate the Holy See from the Crown (both institutional) without misstating one of them, so none is declared and the capture is recorded here and in the omega set instead. The unconquered polities have real exit from the constraint's reach, which lowers their d relative to the incorporated communities.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether this is a hybrid coordination-extraction structure or a snare. The coordination is real, but it is coordination among the extractors, between crowns and between Crown and church; for the governed, the protection-and-instruction side is thin relative to the tribute and labor, and the arrangement persists by closing alternatives rather than by serving the governed. The snare claim records that asymmetry, and the victim declarations keep the coordination story from being read as a pure cooperative rope. The mandate has partly outlived its function: the papal title is disclaimed by its own source while the legal residue (property title, discovery doctrine, patronato-derived church property) persists. The Holy See's 2023 statement disclaims the doctrine without abrogating the bulls, and no successor state has formally repudiated the title chain, so the gap between the reading's reference frame and the contemporary order is unacknowledged in the instruments themselves. If extraction continues to decline while the juridical residue is maintained by inertia, the constraint would drift toward an inertial, mostly performative profile; the present theater ratio (0.55) is the evidence for that drift. But the extraction still lands on living communities, so snare is the honest present claim rather than a forecast of inertia.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_spanish_conquest_legitimation,
    'Which structural elements of this constraint belong to the kernel (the Tordesillas demarcation instruments) and which belong to the Spanish reading of them?',
    'Compare against the sibling reading portuguese_exploration_legitimation: elements that appear in both readings with different function (the papal donation, the meridian, the mandate to evangelize) are kernel elements; elements that appear only in one (positive dominium over peoples, the encomienda relation, the requerimiento) are reading-specific.',
    'If most of the structure is reading-specific, the high extractiveness is a property of this reading rather than of the kernel, and the kernel itself should be classified separately as a lower-extraction inter-European allocation. If the kernel already conveys dominium over peoples, the Portuguese reading''s extractiveness should also be high and its victim set missing members.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_spanish_conquest_legitimation, conceptual, 'Kernel-versus-reading decomposition for the Spanish conquest legitimation reading.').

omega_variable(
    papal_title_versus_force_and_other_titles,
    'Did the papal donation do independent legitimating work, or was it one of several titles (just war, discovery, voluntary submission through the requerimiento) layered over military possession?',
    'Legal history of the titles of conquest: archival study of the Council of the Indies'' arguments, the 1573 Ordenanzas on discoveries, the abandonment of the requerimiento, and the persistence of the donation in title chains after 1550.',
    'If the donation was largely a veneer, the constraint''s theater ratio and extractiveness are higher than the base metrics suggest and the arrangement is closer to pure extraction. If it did independent work, the coordination function (a shared juridical order among Christian crowns) is a real part of the constraint and the hybrid reading gains weight.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(papal_title_versus_force_and_other_titles, empirical, 'Whether the papal title was doing the work or covering for force and rival titles.').

omega_variable(
    indigenous_dominium_recognition,
    'Does the recognition of indigenous dominium (Vitoria''s De Indis, Sublimis Deus 1537) dissolve the papal title, or was it absorbed without changing the extraction?',
    'Trace the practical effect of Sublimis Deus (briefly suspended at the Crown''s request) and of the Vitorian arguments on the Crown''s title claims, tribute policy, and the legality of the encomienda.',
    'If dominium recognition dissolved the title''s force, the arrangement''s persistence rests on other grounds (conquest, commerce, actual subjection) and the constraint should be decomposed into a title story and a labor story. If the recognition was absorbed without effect on extraction, the coordination story is thinner than the beneficiaries claim and the snare reading is strengthened.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(indigenous_dominium_recognition, conceptual, 'Whether the 1537 and Vitorian recognition of indigenous dominium changed the constraint or was absorbed.').

omega_variable(
    conversion_voluntariness,
    'Was the acceptance of Christianity by indigenous communities substantially voluntary or substantially compelled?',
    'Comparative study of mission practice, indigenous agency in liturgical forms, syncretic retention, and the testimony of contemporary indigenous Christian communities, separating conversion from coercion in law (idolatry trials, temple destruction) and in practice.',
    'If substantially voluntary, part of the theatrical apparatus was genuine coordination and extractiveness falls; if substantially compelled, suppression and extractiveness rise and the evangelization coordination story is cover. The current estimate leans compelled in the sixteenth century and mixed thereafter.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(conversion_voluntariness, empirical, 'Voluntariness of conversion, which separates coordination from coercion.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(tordesillas_demarcation_kernel__spanish_conquest_legitimation, 1493, 2023).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(tord_tr_t1493, tordesillas_demarcation_kernel__spanish_conquest_legitimation, theater_ratio, 1493, 0.1).
narrative_ontology:measurement(tord_tr_t1512, tordesillas_demarcation_kernel__spanish_conquest_legitimation, theater_ratio, 1512, 0.25).
narrative_ontology:measurement(tord_tr_t1537, tordesillas_demarcation_kernel__spanish_conquest_legitimation, theater_ratio, 1537, 0.35).
narrative_ontology:measurement(tord_tr_t1550, tordesillas_demarcation_kernel__spanish_conquest_legitimation, theater_ratio, 1550, 0.48).
narrative_ontology:measurement(tord_tr_t1680, tordesillas_demarcation_kernel__spanish_conquest_legitimation, theater_ratio, 1680, 0.38).
narrative_ontology:measurement(tord_tr_t1820, tordesillas_demarcation_kernel__spanish_conquest_legitimation, theater_ratio, 1820, 0.45).
narrative_ontology:measurement(tord_tr_t2023, tordesillas_demarcation_kernel__spanish_conquest_legitimation, theater_ratio, 2023, 0.55).

% Extraction over time
narrative_ontology:measurement(tord_be_t1493, tordesillas_demarcation_kernel__spanish_conquest_legitimation, base_extractiveness, 1493, 0.45).
narrative_ontology:measurement(tord_be_t1512, tordesillas_demarcation_kernel__spanish_conquest_legitimation, base_extractiveness, 1512, 0.7).
narrative_ontology:measurement(tord_be_t1537, tordesillas_demarcation_kernel__spanish_conquest_legitimation, base_extractiveness, 1537, 0.76).
narrative_ontology:measurement(tord_be_t1550, tordesillas_demarcation_kernel__spanish_conquest_legitimation, base_extractiveness, 1550, 0.81).
narrative_ontology:measurement(tord_be_t1680, tordesillas_demarcation_kernel__spanish_conquest_legitimation, base_extractiveness, 1680, 0.87).
narrative_ontology:measurement(tord_be_t1820, tordesillas_demarcation_kernel__spanish_conquest_legitimation, base_extractiveness, 1820, 0.83).
narrative_ontology:measurement(tord_be_t2023, tordesillas_demarcation_kernel__spanish_conquest_legitimation, base_extractiveness, 2023, 0.78).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(tordesillas_demarcation_kernel__spanish_conquest_legitimation, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(tordesillas_demarcation_kernel__spanish_conquest_legitimation, enforcement_mechanism).
narrative_ontology:affects_constraint(tordesillas_demarcation_kernel__spanish_conquest_legitimation, portuguese_exploration_legitimation).

% DUAL FORMULATION NOTE:
% The Tordesillas demarcation kernel decomposes into two readings: portuguese_exploration_legitimation (the grant as confirmation of prior exploration and exclusion of European rivals east of the line) and spanish_conquest_legitimation (the grant as positive title for conquest and indigenous subjugation west of the line). The readings share the 1493-94 instruments and the papal plenitude premise but differ in what the donation conveys, in extractiveness, and in victim set; they are linked here and should be compared rather than merged into one story.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
