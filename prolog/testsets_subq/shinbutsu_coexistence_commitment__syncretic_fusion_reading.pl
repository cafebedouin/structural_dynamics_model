% ============================================================================
% CONSTRAINT STORY: shinbutsu_coexistence_commitment__syncretic_fusion_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_shinbutsu_coexistence_commitment__syncretic_fusion_reading, []).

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
    narrative_ontology:cs_created_at/2,
    narrative_ontology:epsilon_provenance/5,
    narrative_ontology:human_readable/2,
    narrative_ontology:topic_domain/2.

/* ==========================================================================
   1. NARRATIVE CONTEXT
   ========================================================================== */

/**
 * CONSTRAINT IDENTIFICATION
 *   constraint_id: shinbutsu_coexistence_commitment__syncretic_fusion_reading
 *   human_readable: Honji Suijaku Syncretic Ontology (Kami as Manifestations of Buddhist Truth)
 *   domain: religious/philosophical/institutional
 *
 * SUMMARY:
 *   This constraint is the honji suijaku complex read as a single coherent
 *   ontology: every kami is a suijaku (manifest trace) of a honji (original
 *   ground) Buddha or bodhisattva, so local deity and universal truth are one
 *   reality described at two levels. The reading is one member of the
 *   shinbutsu_coexistence_commitment kernel; the domain-partition and
 *   incoherent-bundle readings are separate constraints. Institutionally the
 *   ontology was embodied in shrine-temples (jinguji), transmitted through
 *   esoteric lineages, and used to place the imperial ancestral cult inside
 *   the Buddhist cosmos. The claimed type is tangled_rope: the arrangement
 *   coordinated genuinely, while concentrating revenue and interpretive
 *   authority in the temple-shrine complex.
 *
 * KEY AGENTS:
 *   - esoteric_buddhist_clergy: primary agenda setter and beneficiary (institutional/constrained) - articulates the honji suijaku mappings and collects offerings and authority
 *   - jinguji_shrine_temple_administrators: institutional embodiment (organized/constrained) - administers shrines within the Buddhist order
 *   - imperial_court: legitimacy beneficiary (powerful/constrained) - imperial ancestral cult placed inside the Buddhist cosmos
 *   - shrine_priestly_lineages: subordinated local payer (moderate/constrained) - performs local rites while Buddhist monks hold doctrinal and revenue authority
 *   - lay_devotee_communities: primary payer (powerless/trapped) - funds the ritual economy with labor and offerings
 *   - ise_shinto_priesthood: excluded counter-interpreter (organized/constrained) - holds a kami-primacy theology outside the dominant synthesis
 *   - historians_of_religion: analytical observer (analytical/analytical) - reconstructs the system from documents and institutional records
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(shinbutsu_coexistence_commitment__syncretic_fusion_reading, 0.52).
domain_priors:suppression_score(shinbutsu_coexistence_commitment__syncretic_fusion_reading, 0.55).
domain_priors:theater_ratio(shinbutsu_coexistence_commitment__syncretic_fusion_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(shinbutsu_coexistence_commitment__syncretic_fusion_reading, extractiveness, 0.52).
narrative_ontology:constraint_metric(shinbutsu_coexistence_commitment__syncretic_fusion_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(shinbutsu_coexistence_commitment__syncretic_fusion_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(shinbutsu_coexistence_commitment__syncretic_fusion_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(shinbutsu_coexistence_commitment__syncretic_fusion_reading, resistance, 0.4).

% --- Constraint claim ---
narrative_ontology:constraint_claim(shinbutsu_coexistence_commitment__syncretic_fusion_reading, tangled_rope).
narrative_ontology:human_readable(shinbutsu_coexistence_commitment__syncretic_fusion_reading, "Honji Suijaku Syncretic Ontology (Kami as Manifestations of Buddhist Truth)").
narrative_ontology:topic_domain(shinbutsu_coexistence_commitment__syncretic_fusion_reading, "religious/philosophical/institutional").

domain_priors:requires_active_enforcement(shinbutsu_coexistence_commitment__syncretic_fusion_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(shinbutsu_coexistence_commitment__syncretic_fusion_reading, '66821ee6-6a32-405c-889f-e5912f06aa53').
narrative_ontology:cs_kernel_codification('66821ee6-6a32-405c-889f-e5912f06aa53', formalized).
narrative_ontology:cs_authority_grounding('66821ee6-6a32-405c-889f-e5912f06aa53', lineage).
narrative_ontology:cs_interpretation_layer_present('66821ee6-6a32-405c-889f-e5912f06aa53').
narrative_ontology:cs_reading_relation('66821ee6-6a32-405c-889f-e5912f06aa53', shinbutsu_coexistence_commitment__domain_partition_reading, forecloses).
narrative_ontology:cs_reading_relation('66821ee6-6a32-405c-889f-e5912f06aa53', shinbutsu_coexistence_commitment__incoherent_bundle_reading, influences).
narrative_ontology:cs_axiom('66821ee6-6a32-405c-889f-e5912f06aa53', foundational, honji_suijaku_ontological_unity).
narrative_ontology:cs_axiom_status(honji_suijaku_ontological_unity, holdable).
narrative_ontology:cs_axiom_grounding('66821ee6-6a32-405c-889f-e5912f06aa53', honji_suijaku_ontological_unity, theological).
narrative_ontology:cs_axiom('66821ee6-6a32-405c-889f-e5912f06aa53', secondary, esoteric_transmission_authoritative_interpretation).
narrative_ontology:cs_axiom_status(esoteric_transmission_authoritative_interpretation, holdable).
narrative_ontology:cs_axiom_grounding('66821ee6-6a32-405c-889f-e5912f06aa53', esoteric_transmission_authoritative_interpretation, conventional).
narrative_ontology:cs_created_at('66821ee6-6a32-405c-889f-e5912f06aa53', '').
narrative_ontology:cs_kernel_id(shinbutsu_coexistence_commitment__syncretic_fusion_reading, shinbutsu_coexistence_commitment).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(shinbutsu_coexistence_commitment__syncretic_fusion_reading, esoteric_buddhist_clergy).
narrative_ontology:constraint_beneficiary(shinbutsu_coexistence_commitment__syncretic_fusion_reading, jinguji_shrine_temple_administrators).
narrative_ontology:constraint_beneficiary(shinbutsu_coexistence_commitment__syncretic_fusion_reading, imperial_court).
narrative_ontology:constraint_victim(shinbutsu_coexistence_commitment__syncretic_fusion_reading, shrine_priestly_lineages).
narrative_ontology:constraint_victim(shinbutsu_coexistence_commitment__syncretic_fusion_reading, lay_devotee_communities).
narrative_ontology:constraint_vindicates(shinbutsu_coexistence_commitment__syncretic_fusion_reading, honji_suijaku_ontology).
narrative_ontology:constraint_vindicates(shinbutsu_coexistence_commitment__syncretic_fusion_reading, buddhist_cosmological_universalism).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Tendai and Shingon scholar-monks and shogyo transmitters articulate honji suijaku, map each kami to a Buddhist original ground, and control the ritual and textual apparatus that defines orthodoxy. They receive offerings, land revenue, and institutional authority through the shrine-temple complex; leaving the order would mean abandoning the only social position in which their learning is authoritative.
narrative_ontology:constraint_stakeholder(shinbutsu_coexistence_commitment__syncretic_fusion_reading, esoteric_buddhist_clergy, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(shinbutsu_coexistence_commitment__syncretic_fusion_reading, esoteric_buddhist_clergy, beneficiary).

% The monks and administrators of shrine-temples (jinguji) run the day-to-day affairs of major shrines, collect dues, supervise festivals, and embody the fusion institutionally. Their authority depends on the shrine remaining within the Buddhist administrative order; the Meiji separation dissolved their offices and reassigned their revenues.
narrative_ontology:constraint_stakeholder(shinbutsu_coexistence_commitment__syncretic_fusion_reading, jinguji_shrine_temple_administrators, agenda_setter,
    organized, generational, constrained, regional).
narrative_ontology:stakeholder_secondary_role(shinbutsu_coexistence_commitment__syncretic_fusion_reading, jinguji_shrine_temple_administrators, beneficiary).

% The court and imperial house whose ancestral cult is placed within the Buddhist cosmos, with Amaterasu read as a manifestation of a universal Buddha. It collects legitimacy from the synthesis and patronizes its institutions; it cannot easily repudiate the cosmology without undermining its own ritual basis.
narrative_ontology:constraint_stakeholder(shinbutsu_coexistence_commitment__syncretic_fusion_reading, imperial_court, beneficiary,
    powerful, generational, constrained, national).

% Hereditary kami priests and shrine families who perform local rites but see doctrinal authority and revenue administration lodged with Buddhist monks. They bear the subordination of their cult's interpretation while retaining local ritual standing; exit would mean abandoning the shrine and lineage.
narrative_ontology:constraint_stakeholder(shinbutsu_coexistence_commitment__syncretic_fusion_reading, shrine_priestly_lineages, payer,
    moderate, generational, constrained, local).

% Peasants, artisans, and townspeople who fund festivals and temple-shrine upkeep with labor, goods, and offerings, and who receive ritual services and cosmological orientation in return. Their religious options are bounded by parish and administrative order; refusal is socially costly and rarely possible.
narrative_ontology:constraint_stakeholder(shinbutsu_coexistence_commitment__syncretic_fusion_reading, lay_devotee_communities, payer,
    powerless, biographical, trapped, local).

% Ise shrine's priestly community, which developed its own kami-primacy theology (Amaterasu as source, Buddhas as traces) and resisted Buddhist administration of the shrine. Their account would reverse the honji suijaku hierarchy, but they stand outside the dominant synthesis and their texts circulate only within their own transmission.
narrative_ontology:constraint_stakeholder(shinbutsu_coexistence_commitment__syncretic_fusion_reading, ise_shinto_priesthood, excluded,
    organized, generational, constrained, regional).

% Scholars such as Kuroda Toshio, Allan Grapard, Mark Teeuwen, and Fabio Rambelli reconstruct the honji suijaku system from documents, ritual manuals, and institutional records. They neither collect from nor pay into the arrangement; their analyses compete over the system's ontological coherence and social function.
narrative_ontology:constraint_stakeholder(shinbutsu_coexistence_commitment__syncretic_fusion_reading, historians_of_religion, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(shinbutsu_coexistence_commitment__syncretic_fusion_reading, esoteric_buddhist_clergy).
narrative_ontology:fixing_cost_class(shinbutsu_coexistence_commitment__syncretic_fusion_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Integrates local kami cults and Buddhist soteriology into one ritual-cosmological order: a kami becomes legible as the local trace of a universal Buddha, shrine and temple share a liturgical economy, and the imperial ancestral cult is placed within the same cosmos.
% TRANSFER_FUNCTION: Moves offerings, land revenue, labor, and interpretive authority from lay communities and shrine lineages to Buddhist temple complexes and clerical elites; returns ritual services, cosmological coherence, and legitimacy to patrons, the court, and lay devotees.
% ABSENT_VOICES: Ise Shinto priests and other kami-primacy lineages would reverse the hierarchy and assert that Buddhas are traces of kami; they are outside the dominant synthesis, their transmission closed. Later Yoshida Shinto articulates a similar kami-primacy objection from within the shrine world.
% DISAPPEARANCE_RATIONALE: The Meiji shinbutsu bunri is the natural experiment: shrine-temple complexes were dissolved, lands and revenues reassigned, and honji suijaku mappings officially repudiated. Ritual economies, clerical offices, and imperial legitimacy formulas all reorganized. Folk syncretism persisted, but the institutional arrangement did not.
% FOUNDING_PROBLEM: How to integrate local kami cults, imported Buddhist soteriology, and imperial ritual into one legible order without maintaining two incompatible ritual systems.
% FOUNDING_PROBLEM_CORROBORATION: Historians of Japanese religion reconstruct the integration problem from documents outside the clergy's own self-account; Meiji state edicts attest that the state judged the problem resolved by separation; Ise Shinto texts attest an internal counter-account. No single attestation settles whether the problem is dead or still live in contemporary practice.
narrative_ontology:disappearance_verdict(shinbutsu_coexistence_commitment__syncretic_fusion_reading, world_rearranges).
narrative_ontology:founding_problem_status(shinbutsu_coexistence_commitment__syncretic_fusion_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(shinbutsu_coexistence_commitment__syncretic_fusion_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(shinbutsu_coexistence_commitment__syncretic_fusion_reading, 'none', 1).
narrative_ontology:epsilon_provenance(shinbutsu_coexistence_commitment__syncretic_fusion_reading, 0.52, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(shinbutsu_coexistence_commitment__syncretic_fusion_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(shinbutsu_coexistence_commitment__syncretic_fusion_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(shinbutsu_coexistence_commitment__syncretic_fusion_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate (0.52): the system delivered real integration while channeling offerings, land, and ritual authority to clerical beneficiaries. Suppression is 0.55 because participation was largely non-optional within parish and jinguji administration, and enforcement capacity grew with Tokugawa-era registration and funerary control. Theater rises from 0.10 to 0.45 as doctrinal and ritual elaboration outpaces the lived integration function. Accessibility collapse (0.50) and resistance (0.40) reflect persisting alternatives: Ise and Yoshida kami-primacy theologies, folk practice, and eventually Meiji repudiation. All three tracked metrics share one time grid (794, 1000, 1200, 1400, 1600, 1868), so no endpoint value is substituted at earlier points.
 *
 * PERSPECTIVAL GAP:
 *   From the clerical seat the arrangement is coordination: it makes local gods intelligible and stabilizes the ritual order. From the shrine lineages' seat it is extraction: their cult's interpretation and revenue are administered by outsiders. Lay communities experience both at once, receiving ritual services while funding the institution. The engine computes per-seat classifications from the declared roles, power, and exit options; this story does not adjudicate the gap.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries (esoteric clergy, jinguji administrators, imperial court) sit toward d=0: the arrangement subsidizes their authority and revenue. Victims (shrine lineages, lay communities) sit toward d=1: they bear the transfer with constrained or trapped exits. The Ise priesthood is excluded rather than governed, and historians are analytical, so neither enters the beneficiary/victim derivation. No directionality override is declared: the structural derivation already separates institutional beneficiaries from constrained payers, and shrine lineages' residual ritual standing does not change their target-side position.
 *
 * MANDATROPHY ANALYSIS:
 *   The fusion mandate is contested rather than dead. The founding problem (integrating kami and Buddhist cults) was institutionally repudiated after 1868, yet syncretic practice and the theological question persist, so the R5 mismatch consumer should not read this as a zombie arrangement. The classification as tangled_rope, not snare, records that coordination was real; the moderate extraction and suppression record that the coordination was asymmetric. Fixing the arrangement was prohibitive for its beneficiaries: it took a state revolution to dissolve the jinguji order, and even then syncretic practice persisted.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_syncretic_fusion,
    'This constraint is one reading of the shinbutsu_coexistence_commitment kernel; where does the syncretic_fusion reading locate the disagreement with the domain_partition and incoherent_bundle readings?',
    'Compare the three readings on the same kernel: examine whether primary documents assert ontological unity, functional jurisdiction, or deliberate ambiguity; test each against jinguji institutional records, honji suijaku tables, and Meiji-era separation documents.',
    'If the partition reading is adopted, the constraint''s beneficiaries and victims shift to domain-specific ritual specialists and the extractiveness falls; if the bundle reading is adopted, the coherence claim dissolves and the extraction story dominates with higher extractiveness.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_syncretic_fusion, conceptual, 'Committer-frame omega: the reading is one of three on the same kernel, and the sibling readings would relocate the ontological and coherence claims.').

omega_variable(
    coherent_ontology_vs_ex_post_systematization,
    'Was honji suijaku a single coherent ontology actually held by practitioners, or an ex post systematization of heterogeneous local cults by clerical elites?',
    'Close reading of shrine origin narratives, shogyo transmission texts, and ritual manuals against local practice records; comparison of clerical doctrine with village-level evidence.',
    'If ex post systematization, the reading''s coherence claim weakens and the constraint moves toward the incoherent-bundle classification with higher extractiveness.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(coherent_ontology_vs_ex_post_systematization, empirical, 'Whether the single-ontology reading describes lived belief or elite systematization.').

omega_variable(
    extraction_incidence_clergy_or_shrine_temple,
    'Do the gains of the arrangement accrue to the esoteric clerical lineages, to the jinguji administrators as a body, or to both jointly?',
    'Audit of land, offering, and appointment records across shrine-temple complexes; prosopography of the monks who held both doctrinal and administrative posts.',
    'If the gain is diffuse across the temple-shrine complex, the gain_flow should be diffuse rather than the clergy; this affects the receipt-surface reading but not the tangled_rope classification.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(extraction_incidence_clergy_or_shrine_temple, empirical, 'Where the extraction lands within the temple-shrine complex.').

omega_variable(
    suppression_mechanism_shrine_lineages,
    'Was the subordination of shrine lineages primarily structural (administrative control of revenues and appointments) or internalized (lineages adopting Buddhist identity as their own)?',
    'Post-Meiji trajectories: if lineages reasserted kami-primacy claims quickly once the jinguji order dissolved, subordination was structural; if they continued to transmit Buddhist identities, it was internalized.',
    'If internalized, the effective suppression on shrine lineages is higher than the structural measure suggests; if structural, the Meiji dissolution should have produced rapid reassertion, which the Ise and Yoshida cases partially corroborate.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(suppression_mechanism_shrine_lineages, empirical, 'Structural versus internalized suppression of shrine lineages.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(shinbutsu_coexistence_commitment__syncretic_fusion_reading, 794, 1868).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(shin_tr_t794, shinbutsu_coexistence_commitment__syncretic_fusion_reading, theater_ratio, 794, 0.1).
narrative_ontology:measurement(shin_tr_t1000, shinbutsu_coexistence_commitment__syncretic_fusion_reading, theater_ratio, 1000, 0.15).
narrative_ontology:measurement(shin_tr_t1200, shinbutsu_coexistence_commitment__syncretic_fusion_reading, theater_ratio, 1200, 0.22).
narrative_ontology:measurement(shin_tr_t1400, shinbutsu_coexistence_commitment__syncretic_fusion_reading, theater_ratio, 1400, 0.3).
narrative_ontology:measurement(shin_tr_t1600, shinbutsu_coexistence_commitment__syncretic_fusion_reading, theater_ratio, 1600, 0.38).
narrative_ontology:measurement(shin_tr_t1868, shinbutsu_coexistence_commitment__syncretic_fusion_reading, theater_ratio, 1868, 0.45).

% Extraction over time
narrative_ontology:measurement(shin_be_t794, shinbutsu_coexistence_commitment__syncretic_fusion_reading, base_extractiveness, 794, 0.18).
narrative_ontology:measurement(shin_be_t1000, shinbutsu_coexistence_commitment__syncretic_fusion_reading, base_extractiveness, 1000, 0.28).
narrative_ontology:measurement(shin_be_t1200, shinbutsu_coexistence_commitment__syncretic_fusion_reading, base_extractiveness, 1200, 0.38).
narrative_ontology:measurement(shin_be_t1400, shinbutsu_coexistence_commitment__syncretic_fusion_reading, base_extractiveness, 1400, 0.45).
narrative_ontology:measurement(shin_be_t1600, shinbutsu_coexistence_commitment__syncretic_fusion_reading, base_extractiveness, 1600, 0.5).
narrative_ontology:measurement(shin_be_t1868, shinbutsu_coexistence_commitment__syncretic_fusion_reading, base_extractiveness, 1868, 0.52).

% Suppression requirement over time
narrative_ontology:measurement(shin_su_t794, shinbutsu_coexistence_commitment__syncretic_fusion_reading, suppression_requirement, 794, 0.2).
narrative_ontology:measurement(shin_su_t1000, shinbutsu_coexistence_commitment__syncretic_fusion_reading, suppression_requirement, 1000, 0.3).
narrative_ontology:measurement(shin_su_t1200, shinbutsu_coexistence_commitment__syncretic_fusion_reading, suppression_requirement, 1200, 0.42).
narrative_ontology:measurement(shin_su_t1400, shinbutsu_coexistence_commitment__syncretic_fusion_reading, suppression_requirement, 1400, 0.48).
narrative_ontology:measurement(shin_su_t1600, shinbutsu_coexistence_commitment__syncretic_fusion_reading, suppression_requirement, 1600, 0.55).
narrative_ontology:measurement(shin_su_t1868, shinbutsu_coexistence_commitment__syncretic_fusion_reading, suppression_requirement, 1868, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(shinbutsu_coexistence_commitment__syncretic_fusion_reading, identity_coordination).
narrative_ontology:affects_constraint(shinbutsu_coexistence_commitment__syncretic_fusion_reading, shinbutsu_coexistence_commitment__domain_partition_reading).
narrative_ontology:affects_constraint(shinbutsu_coexistence_commitment__syncretic_fusion_reading, shinbutsu_coexistence_commitment__incoherent_bundle_reading).

% DUAL FORMULATION NOTE:
% The shinbutsu_coexistence_commitment kernel is one commitment read three ways: syncretic fusion (ontological unity through honji suijaku), domain partition (functional jurisdiction without unity), and incoherent bundle (ambiguity plus institutional power). This reading treats the arrangement as genuine coordination and authors a moderate extractiveness; the bundle reading would author the highest extractiveness. All three share a referent and are linked as a constraint family.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
