% ============================================================================
% CONSTRAINT STORY: shinbutsu_ontological_commitment__syncretic_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [HISTORICAL]
% ============================================================================

:- module(constraint_shinbutsu_ontological_commitment__syncretic_reading, []).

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
 *   constraint_id: shinbutsu_ontological_commitment__syncretic_reading
 *   human_readable: Honji-Suijaku Ontological Integration of Kami and Buddhas (Shinbutsu-Shugo)
 *   domain: religious/institutional/ontological
 *
 * SUMMARY:
 *   This story is the syncretic reading of the shinbutsu ontological kernel:
 *   the position that kami and buddhas are aspects of one cosmological order,
 *   articulated through honji-suijaku ('original ground / trace
 *   manifestation') metaphysics. Under this reading the Japanese cultic
 *   landscape from roughly the eighth century to 1868 constituted a single
 *   integrated ritual economy: great temple complexes administered
 *   shrine-temples (jinguji), shrine priests took Buddhist precepts to hold
 *   their posts, kami were assigned Buddhist originals (Amaterasu = Dainichi
 *   Nyorai, Hachiman = Amida), and the imperial court granted kami rank
 *   within a hierarchy whose summit was Buddhist. The reading is one of three
 *   declared readings of kernel shinbutsu_ontological_commitment; the
 *   partition reading holds that Shinto and Buddhism occupied separate
 *   domains, and the incoherence reading holds that no stable ontological
 *   commitment existed. The interval is measured in centuries (t=0 is 700 CE,
 *   t=11 is 1800 CE); the 1868 shinbutsu bunri separation sits just beyond
 *   the interval and is recorded in cs_structure.drift_state.
 *
 * KEY AGENTS:
 *   - buddhist_clerical_hierarchy: Primary agenda-setter and beneficiary (institutional/constrained) -- administers shrine-temples, ordains shrine priests, adjudicates kami rank, collects shrine estate revenue
 *   - shrine_temple_complexes: Institutional beneficiary (institutional/constrained) -- jinguji carrying the amalgamation and its revenues
 *   - imperial_court: Legitimating beneficiary and secondary agenda-setter (institutional/constrained) -- grants kami rank, derives legitimacy from Amaterasu's identification with Dainichi
 *   - shrine_priests_kannushi: Primary target (moderate/constrained) -- shrine administrators subordinated to Buddhist doctrine and precepts
 *   - local_kami_ritual_communities: Primary target (powerless/trapped) -- local cults whose deities are redefined as traces
 *   - shinto_autonomy_movement: Target and resister (moderate/constrained) -- Watarai, Kitabatake, Yoshida, and Kokugaku advocates of an independent kami nature
 *   - historians_of_japanese_religion: Analytical observer (analytical/analytical) -- reconstructs the kernel and holds the competing readings
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(shinbutsu_ontological_commitment__syncretic_reading, 0.55).
domain_priors:suppression_score(shinbutsu_ontological_commitment__syncretic_reading, 0.6).
domain_priors:theater_ratio(shinbutsu_ontological_commitment__syncretic_reading, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(shinbutsu_ontological_commitment__syncretic_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(shinbutsu_ontological_commitment__syncretic_reading, suppression_requirement, 0.6).
narrative_ontology:constraint_metric(shinbutsu_ontological_commitment__syncretic_reading, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(shinbutsu_ontological_commitment__syncretic_reading, accessibility_collapse, 0.62).
narrative_ontology:constraint_metric(shinbutsu_ontological_commitment__syncretic_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(shinbutsu_ontological_commitment__syncretic_reading, tangled_rope).
narrative_ontology:human_readable(shinbutsu_ontological_commitment__syncretic_reading, "Honji-Suijaku Ontological Integration of Kami and Buddhas (Shinbutsu-Shugo)").
narrative_ontology:topic_domain(shinbutsu_ontological_commitment__syncretic_reading, "religious/institutional/ontological").

domain_priors:requires_active_enforcement(shinbutsu_ontological_commitment__syncretic_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(shinbutsu_ontological_commitment__syncretic_reading, '64a0e55d-ba31-4002-b7ac-99e7e4504026').
narrative_ontology:cs_kernel_codification('64a0e55d-ba31-4002-b7ac-99e7e4504026', formalized).
narrative_ontology:cs_authority_grounding('64a0e55d-ba31-4002-b7ac-99e7e4504026', lineage).
narrative_ontology:cs_interpretation_layer_present('64a0e55d-ba31-4002-b7ac-99e7e4504026').
narrative_ontology:cs_reading_relation('64a0e55d-ba31-4002-b7ac-99e7e4504026', shinbutsu_ontological_commitment__partition_reading, coexists_with).
narrative_ontology:cs_reading_relation('64a0e55d-ba31-4002-b7ac-99e7e4504026', shinbutsu_ontological_commitment__incoherence_reading, forecloses).
narrative_ontology:cs_axiom('64a0e55d-ba31-4002-b7ac-99e7e4504026', foundational, kami_and_buddhas_share_one_nature).
narrative_ontology:cs_axiom_status(kami_and_buddhas_share_one_nature, holdable).
narrative_ontology:cs_axiom_grounding('64a0e55d-ba31-4002-b7ac-99e7e4504026', kami_and_buddhas_share_one_nature, theological).
narrative_ontology:cs_axiom('64a0e55d-ba31-4002-b7ac-99e7e4504026', secondary, trace_hierarchy_orders_ritual_authority).
narrative_ontology:cs_axiom_status(trace_hierarchy_orders_ritual_authority, holdable).
narrative_ontology:cs_axiom_grounding('64a0e55d-ba31-4002-b7ac-99e7e4504026', trace_hierarchy_orders_ritual_authority, conventional).
narrative_ontology:cs_reference_frame('64a0e55d-ba31-4002-b7ac-99e7e4504026', honji_suijaku_hierarchical_unity).
narrative_ontology:cs_drift_state('64a0e55d-ba31-4002-b7ac-99e7e4504026', post_meiji_separation, gap(repudiation_pressure, severe, true)).
narrative_ontology:cs_created_at('64a0e55d-ba31-4002-b7ac-99e7e4504026', '').
narrative_ontology:cs_kernel_id(shinbutsu_ontological_commitment__syncretic_reading, shinbutsu_ontological_commitment).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(shinbutsu_ontological_commitment__syncretic_reading, buddhist_clerical_hierarchy).
narrative_ontology:constraint_beneficiary(shinbutsu_ontological_commitment__syncretic_reading, shrine_temple_complexes).
narrative_ontology:constraint_beneficiary(shinbutsu_ontological_commitment__syncretic_reading, imperial_court).
narrative_ontology:constraint_victim(shinbutsu_ontological_commitment__syncretic_reading, shrine_priests_kannushi).
narrative_ontology:constraint_victim(shinbutsu_ontological_commitment__syncretic_reading, local_kami_ritual_communities).
narrative_ontology:constraint_victim(shinbutsu_ontological_commitment__syncretic_reading, shinto_autonomy_movement).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Monks and abbots of the great temple complexes (Todai-ji, Kofuku-ji, Enryaku-ji, To-ji) administer shrine-temples, ordain shrine priests into Buddhist precepts, and adjudicate kami rank and ritual through the honji-suijaku framework. They set the doctrine that assigns each kami a Buddhist original ground, and shrine estate revenues flow into their holdings. Their position rests on imperial patronage and on their own legal and military power (the shrine-temple militias). Leaving the system means abandoning the whole ecclesiastical career structure; moving between temples is possible, moving outside it is not.
narrative_ontology:constraint_stakeholder(shinbutsu_ontological_commitment__syncretic_reading, buddhist_clerical_hierarchy, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(shinbutsu_ontological_commitment__syncretic_reading, buddhist_clerical_hierarchy, beneficiary).

% The jinguji complexes (Hie, Iwashimizu, Tsurugaoka, Kitano) are the institutional carriers of the amalgamation: each combines a shrine and a Buddhist temple under one administration. They collect shrine lands, festival revenues, and pilgrimage offerings, and their calendars interleave kami festivals with Buddhist rites. They do not author doctrine, but they are its economic beneficiaries; dissolving the amalgamation would strip their revenue base and their ritual jurisdiction.
narrative_ontology:constraint_stakeholder(shinbutsu_ontological_commitment__syncretic_reading, shrine_temple_complexes, beneficiary,
    institutional, generational, constrained, regional).

% Grants ranks and titles to kami, patronizes shrines and temples alike, and draws legitimacy from the identification of the imperial ancestor Amaterasu with Dainichi Nyorai. Its ritual authority depends on the same amalgamated hierarchy it underwrites. Its material power declines across the medieval period, but its symbolic position as the source of kami rank remains part of the structure until the nineteenth-century reorganization.
narrative_ontology:constraint_stakeholder(shinbutsu_ontological_commitment__syncretic_reading, imperial_court, beneficiary,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(shinbutsu_ontological_commitment__syncretic_reading, imperial_court, agenda_setter).

% Administer the shrines under temple supervision. Many take Buddhist precepts or Buddhist names in order to hold their posts; their ritual expertise is subordinated to doctrinal authority, and shrine revenues are shared with or absorbed by the temple administration. They can serve faithfully, seek Buddhist ordination to advance, or resist and lose patronage. There is no shrine-only career path comparable to the temple one to leave for.
narrative_ontology:constraint_stakeholder(shinbutsu_ontological_commitment__syncretic_reading, shrine_priests_kannushi, payer,
    moderate, biographical, constrained, local).

% Villagers and local ritual communities who maintain kami festivals, oracles, and seasonal rites. Their deities are redefined as traces of distant buddhas, their calendars are folded into temple schedules, and their offerings are channeled toward the temple. They have no voice in the doctrinal definition of their own kami and no practical exit: the festival is their community life, and abandoning it means abandoning the local ritual order altogether.
narrative_ontology:constraint_stakeholder(shinbutsu_ontological_commitment__syncretic_reading, local_kami_ritual_communities, payer,
    powerless, biographical, trapped, local).

% Ise Watarai priests, Kitabatake Chikafusa, Yoshida Kanetomo, and later Edo Kokugaku scholars who argue that the kami possess an independent nature rather than a Buddhist original ground. They work inside the same institutions while their ontology is censured or marginalized; their texts circulate in manuscript, their careers depend on the same patronage networks, and some of them (the Yoshida house) eventually acquire licensing authority over shrine priests. Exit is constrained: the only available career is within the system they contest.
narrative_ontology:constraint_stakeholder(shinbutsu_ontological_commitment__syncretic_reading, shinto_autonomy_movement, payer,
    moderate, biographical, constrained, regional).

% Scholars (Kuroda Toshio, Allan Grapard, Mark Teeuwen, Bernhard Scheid, Sueki Fumihiko) who reconstruct the amalgamation from temple records, doctrinal texts, and ritual archives. They hold competing readings of the same evidence -- coherent integration, functional partition, or tolerated incoherence -- and their work shapes which reading is taken as authoritative downstream. They neither collect from nor pay for the arrangement.
narrative_ontology:constraint_stakeholder(shinbutsu_ontological_commitment__syncretic_reading, historians_of_japanese_religion, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(shinbutsu_ontological_commitment__syncretic_reading, buddhist_clerical_hierarchy).
narrative_ontology:fixing_cost_class(shinbutsu_ontological_commitment__syncretic_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides one cosmological ordering that lets the imperial cult, local kami cults, and Buddhist soteriology operate as a single ritual economy: shared festival calendars, pilgrimage circuits, and one hierarchy of sanctity, without requiring rival priesthoods to claim incompatible ultimate authority over the same deities and the same festivals.
% TRANSFER_FUNCTION: Moves shrine revenue, land, ritual fees, and religious legitimacy from shrine communities and kami ritual specialists to Buddhist temple complexes and clerical hierarchies; simultaneously moves ontological priority from the kami to the buddhas that ground them.
% ABSENT_VOICES: Local kami ritual communities and shrine priests had little voice in the doctrinal councils that defined their deities. The Watarai priesthood of Ise and later Kokugaku critics, who would have objected, were kept outside the dominant discourse until the Edo period; the historians seat speaks to their record now because they were not in the room then.
% DISAPPEARANCE_RATIONALE: If the honji-suijaku integration vanished overnight, the shrine-temple complexes would lose their revenue base and their administrative jurisdiction, festival calendars would split, the Ise cult would reorganize around imperial legitimation, and the medieval religious economy would be reconstituted as two competing institutions. This is approximately what the 1868 shinbutsu bunri separation and the ensuing haibutsu kishaku produced, at considerable social cost.
% FOUNDING_PROBLEM: How to admit an imported soteriogical tradition, its clergy, and its cosmology into the Japanese cultic landscape without producing two rival ultimate authorities over the same kami, the same festivals, and the same imperial legitimacy.
% FOUNDING_PROBLEM_CORROBORATION: The Buddhist establishment attests the problem as still live, since honji-suijaku remains an interpretive frame at many shrines. From outside the beneficiary set: Watarai and Yoshida Shinto texts attest that the problem was solved by asserting kami autonomy; post-Meiji Shinto scholarship and modern historians (Kuroda Toshio, Mark Teeuwen, Allan Grapard) attest that 'Shinto' as an independent entity was substantially a modern construction, which contests both readings.
narrative_ontology:disappearance_verdict(shinbutsu_ontological_commitment__syncretic_reading, world_rearranges).
narrative_ontology:founding_problem_status(shinbutsu_ontological_commitment__syncretic_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(shinbutsu_ontological_commitment__syncretic_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(shinbutsu_ontological_commitment__syncretic_reading, 'none', 1).
narrative_ontology:epsilon_provenance(shinbutsu_ontological_commitment__syncretic_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(shinbutsu_ontological_commitment__syncretic_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(shinbutsu_ontological_commitment__syncretic_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(shinbutsu_ontological_commitment__syncretic_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Claimed type and metrics are authored independently. The structural claim is tangled_rope: the arrangement performed a real coordination function (one ritual economy, one hierarchy of sanctity, shared festival calendars and pilgrimage circuits) and simultaneously extracted (shrine estates, ritual fees, and ontological priority flowed to the Buddhist hierarchy). Extraction ends at 0.55 -- substantial but not total, because kami cults were absorbed rather than destroyed and retained ritual functions. Suppression ends at 0.60: shrine priests needed Buddhist ordination to hold posts, alternative ontologies were censured, and temple militias were real coercive power. Theater ends at 0.40 and rises in the Edo period as doctrinal elaboration continued while the metaphysical frame lost purchase among critics. Accessibility collapse is 0.62: articulating an independent kami nature required enormous textual labor (Watarai, Yoshida, Kokugaku). Resistance is 0.45: real and documented, but contained for most of the interval. Measurements use one shared century grid (0, 2, 4, 6, 8, 11); every tracked metric is authored at every point.
 *
 * PERSPECTIVAL GAP:
 *   From the agenda-setter seat the arrangement is coherent integration: the same truth is stated in two languages and the hierarchy expresses soteriological priority. From the payer seats the same structure is enforced subordination: the kami is defined by others, the shrine revenue is administered by others, and the ritual specialist must take another tradition's vows to hold a post. The engine computes this divergence from power and exit; the syncretic reading does not adjudicate it. Note that the same institutional actors can be beneficiaries of the arrangement while themselves being constrained by its doctrinal commitments.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: the Buddhist clerical hierarchy, the shrine-temple complexes, and the imperial court -- they collect revenue, ritual labor, and legitimacy, and their exit is constrained but real. Victims: shrine priests (moderate, constrained), local kami ritual communities (powerless, trapped), and the Shinto autonomy movement (moderate, constrained) -- they bear the ontological demotion and the material transfer. The powerless community seat sits nearest the full-target end because its exit is the most identity-locked: the festival is the community's own social form. The autonomy movement sits nearer symmetric because its members are literate, mobile elites who can sometimes convert resistance into position (the Yoshida house eventually acquired licensing power).
 *
 * MANDATROPHY ANALYSIS:
 *   The arrangement's founding mandate (admitting an imported soteriology without producing rival ultimate authorities) was arguably outlived by the institution: by the Edo period the doctrinal frame was elaborately maintained while the practical integration had become administrative routine. The classification is tangled_rope rather than piton because the extraction remained live and concentrated -- beneficiaries were still capturing shrine revenues -- and rather than snare because the coordination function was genuine and delivered: the ritual economy worked for participants at many levels. On the R5 mismatch check, founding_problem_status is contested, not dead, so no capture/zombie flag is asserted; the syncretic reading's own position is that the founding problem remains live in folk practice even after the 1868 legal separation. The post-1868 order is a different constraint, not a continuation of this one.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_commitment,
    'Which reading of the shinbutsu ontological kernel does this story instantiate, and what would the sibling readings change?',
    'Comparative reading of the same documentary record (temple estate records, honji-suijaku treatises such as Jihen''s systematization, Watarai and Yoshida Shinto texts) against the partition and incoherence readings of the same kernel.',
    'Under the partition reading the ontological claim is a functional overlay and the extraction is administrative rather than cosmological; under the incoherence reading the doctrinal coherence is post-hoc rationalization and the arrangement is snare-shaped (higher effective extraction, lower genuine coordination).',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_commitment, conceptual, 'Commits this story to the syncretic reading of shinbutsu_ontological_commitment; siblings are partition_reading and incoherence_reading.').

omega_variable(
    ontology_vs_administration,
    'Was shinbutsu-shugo a genuine unified ontology or the administrative absorption of shrine institutions dressed as metaphysics?',
    'Compare doctrinal texts (Jihen, the Ryobu Shinto lineages) against estate ledgers and shrine administration records, and test whether shrine ritual practice changed in ways only the ontology explains.',
    'If administrative absorption, the coordination component shrinks and the arrangement moves toward snare; if genuine, it stays tangled_rope with substantial coordination.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(ontology_vs_administration, conceptual, 'Whether the ontological integration was real or a legitimating narrative over estate capture.').

omega_variable(
    shrine_priest_agency,
    'How much ritual and economic autonomy did shrine priests and local kami communities actually retain under temple administration?',
    'Shrine estate records, ordination registers, and local festival documents from a sample of jinguji, compared across regions.',
    'High retained autonomy would lower effective extraction for the payer seats and move the arrangement toward rope for local communities; low autonomy confirms the tangled_rope reading with the victims near the target end.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(shrine_priest_agency, empirical, 'Measures the actual subordination of shrine ritual specialists.').

omega_variable(
    post_separation_persistence,
    'Did the honji-suijaku ontology survive the 1868 separation in folk practice and shrine ritual, or was it genuinely dismantled?',
    'Ethnographic and archival study of shrine festivals, local kami cults, and Buddhist-Shinto ritual division after 1868, compared with pre-1868 practice at the same sites.',
    'If the ontology persisted informally, the discontinuity is institutional rather than ontological and the syncretic reading''s core claim survives its legal repudiation; if it was dismantled, the repudiation is as deep as the drift_state records.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(post_separation_persistence, empirical, 'Whether the 1868 separation refuted the ontology or only its institutional carrier.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(shinbutsu_ontological_commitment__syncretic_reading, 0, 11).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(shin_tr_t0, shinbutsu_ontological_commitment__syncretic_reading, theater_ratio, 0, 0.1).
narrative_ontology:measurement(shin_tr_t2, shinbutsu_ontological_commitment__syncretic_reading, theater_ratio, 2, 0.16).
narrative_ontology:measurement(shin_tr_t4, shinbutsu_ontological_commitment__syncretic_reading, theater_ratio, 4, 0.22).
narrative_ontology:measurement(shin_tr_t6, shinbutsu_ontological_commitment__syncretic_reading, theater_ratio, 6, 0.26).
narrative_ontology:measurement(shin_tr_t8, shinbutsu_ontological_commitment__syncretic_reading, theater_ratio, 8, 0.3).
narrative_ontology:measurement(shin_tr_t11, shinbutsu_ontological_commitment__syncretic_reading, theater_ratio, 11, 0.4).

% Extraction over time
narrative_ontology:measurement(shin_be_t0, shinbutsu_ontological_commitment__syncretic_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(shin_be_t2, shinbutsu_ontological_commitment__syncretic_reading, base_extractiveness, 2, 0.42).
narrative_ontology:measurement(shin_be_t4, shinbutsu_ontological_commitment__syncretic_reading, base_extractiveness, 4, 0.5).
narrative_ontology:measurement(shin_be_t6, shinbutsu_ontological_commitment__syncretic_reading, base_extractiveness, 6, 0.58).
narrative_ontology:measurement(shin_be_t8, shinbutsu_ontological_commitment__syncretic_reading, base_extractiveness, 8, 0.52).
narrative_ontology:measurement(shin_be_t11, shinbutsu_ontological_commitment__syncretic_reading, base_extractiveness, 11, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(shin_su_t0, shinbutsu_ontological_commitment__syncretic_reading, suppression_requirement, 0, 0.28).
narrative_ontology:measurement(shin_su_t2, shinbutsu_ontological_commitment__syncretic_reading, suppression_requirement, 2, 0.4).
narrative_ontology:measurement(shin_su_t4, shinbutsu_ontological_commitment__syncretic_reading, suppression_requirement, 4, 0.52).
narrative_ontology:measurement(shin_su_t6, shinbutsu_ontological_commitment__syncretic_reading, suppression_requirement, 6, 0.66).
narrative_ontology:measurement(shin_su_t8, shinbutsu_ontological_commitment__syncretic_reading, suppression_requirement, 8, 0.5).
narrative_ontology:measurement(shin_su_t11, shinbutsu_ontological_commitment__syncretic_reading, suppression_requirement, 11, 0.6).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(shinbutsu_ontological_commitment__syncretic_reading, identity_coordination).
narrative_ontology:affects_constraint(shinbutsu_ontological_commitment__syncretic_reading, shinbutsu_ontological_commitment__partition_reading).
narrative_ontology:affects_constraint(shinbutsu_ontological_commitment__syncretic_reading, shinbutsu_ontological_commitment__incoherence_reading).

% DUAL FORMULATION NOTE:
% Constraint family: the shinbutsu ontological commitment decomposes into three readings of the same kernel -- syncretic (this story), partition, and incoherence. Each reading has its own epsilon, beneficiary structure, and type; they are linked by network edges rather than averaged into one story. The syncretic reading is the upstream claimant (it asserts the strongest ontological integration) and the other readings are downstream contestations of it.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
