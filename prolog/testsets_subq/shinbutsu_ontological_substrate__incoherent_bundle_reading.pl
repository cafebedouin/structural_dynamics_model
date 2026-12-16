% ============================================================================
% CONSTRAINT STORY: shinbutsu_ontological_substrate__incoherent_bundle_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_shinbutsu_ontological_substrate__incoherent_bundle_reading, []).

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
 *   constraint_id: shinbutsu_ontological_substrate__incoherent_bundle_reading
 *   human_readable: Shinbutsu Entanglement as an Incoherent Administrative Bundle
 *   domain: religious/institutional
 *
 * SUMMARY:
 *   The shinbutsu entanglement is the long Japanese arrangement in which kami
 *   shrines, Buddhist temples and the state's religious administration were
 *   run as one apparatus: Nara temple networks and the sogÅ office, medieval
 *   honji suijaku doctrine identifying each kami as a local trace of a
 *   buddha, Tokugawa temple registration attaching every household to a
 *   temple, and Meiji State Shinto that separated the institutions by decree
 *   while continuing to enforce household affiliation. This story is the
 *   incoherent_bundle_reading: no unified ontological commitment ever lay
 *   under the arrangement. The doctrinal syntheses were produced by competing
 *   clerical elites, the practical bundle was held together by registration,
 *   land tenure and hereditary office, and practitioners combined the
 *   elements they needed without resolving their contradictions. The
 *   constraint's identity across the interval is the enforced household
 *   attachment apparatus, which changed hands in 1868 rather than dissolving.
 *   Time is indexed in decades, with 0 at c. 750 CE and 115 at c. 1900 CE;
 *   the 1945 Shinto Directive lies outside the interval and is treated as an
 *   out-of-interval natural experiment in the omegas.
 *
 * KEY AGENTS:
 *   - hereditary_shrine_temple_lineages: primary beneficiary seat (organized/constrained) - hereditary holders of shrine and temple office, estates and ritual fees
 *   - state_ritual_bureaucracy: agenda setter (institutional/arbitrage) - administers the fused order and collects its registration data
 *   - honji_suijaku_scholastic_elites: beneficiary (organized/mobile) - produce the doctrinal synthesis that legitimates the bundle
 *   - buddhist_monastic_communities: beneficiary and later payer (organized/constrained) - hold temples and estates, then bear the 1868-1875 destruction
 *   - lay_parishioner_households: primary target (powerless/constrained) - bear offerings, funeral fees and registration
 *   - fuju_fuse_refusers: excluded (powerless/trapped) - refuse the registration offerings and are persecuted
 *   - historians_of_japanese_religion: analytical observer (analytical/analytical) - reconstruct the record from archives
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(shinbutsu_ontological_substrate__incoherent_bundle_reading, 0.76).
domain_priors:suppression_score(shinbutsu_ontological_substrate__incoherent_bundle_reading, 0.8).
domain_priors:theater_ratio(shinbutsu_ontological_substrate__incoherent_bundle_reading, 0.54).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(shinbutsu_ontological_substrate__incoherent_bundle_reading, extractiveness, 0.76).
narrative_ontology:constraint_metric(shinbutsu_ontological_substrate__incoherent_bundle_reading, suppression_requirement, 0.8).
narrative_ontology:constraint_metric(shinbutsu_ontological_substrate__incoherent_bundle_reading, theater_ratio, 0.54).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(shinbutsu_ontological_substrate__incoherent_bundle_reading, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(shinbutsu_ontological_substrate__incoherent_bundle_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(shinbutsu_ontological_substrate__incoherent_bundle_reading, tangled_rope).
narrative_ontology:human_readable(shinbutsu_ontological_substrate__incoherent_bundle_reading, "Shinbutsu Entanglement as an Incoherent Administrative Bundle").
narrative_ontology:topic_domain(shinbutsu_ontological_substrate__incoherent_bundle_reading, "religious/institutional").

domain_priors:requires_active_enforcement(shinbutsu_ontological_substrate__incoherent_bundle_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(shinbutsu_ontological_substrate__incoherent_bundle_reading, '76e85758-1d40-45a7-9765-717e2f8df5d2').
narrative_ontology:cs_kernel_codification('76e85758-1d40-45a7-9765-717e2f8df5d2', distributed).
narrative_ontology:cs_authority_grounding('76e85758-1d40-45a7-9765-717e2f8df5d2', extraction).
narrative_ontology:cs_interpretation_layer_present('76e85758-1d40-45a7-9765-717e2f8df5d2').
narrative_ontology:cs_reading_relation('76e85758-1d40-45a7-9765-717e2f8df5d2', shinbutsu_ontological_substrate__syncretic_fusion_reading, forecloses).
narrative_ontology:cs_reading_relation('76e85758-1d40-45a7-9765-717e2f8df5d2', shinbutsu_ontological_substrate__domain_partition_reading, influences).
narrative_ontology:cs_axiom('76e85758-1d40-45a7-9765-717e2f8df5d2', foundational, no_unified_commitment_at_substrate).
narrative_ontology:cs_axiom_status(no_unified_commitment_at_substrate, holdable).
narrative_ontology:cs_axiom_grounding('76e85758-1d40-45a7-9765-717e2f8df5d2', no_unified_commitment_at_substrate, empirically_contingent).
narrative_ontology:cs_axiom('76e85758-1d40-45a7-9765-717e2f8df5d2', secondary, ritual_convention_substitutes_for_doctrinal_coherence).
narrative_ontology:cs_axiom_status(ritual_convention_substitutes_for_doctrinal_coherence, holdable).
narrative_ontology:cs_axiom_grounding('76e85758-1d40-45a7-9765-717e2f8df5d2', ritual_convention_substitutes_for_doctrinal_coherence, conventional).
narrative_ontology:cs_reference_frame('76e85758-1d40-45a7-9765-717e2f8df5d2', ritual_administration_without_unified_doctrine).
narrative_ontology:cs_drift_state('76e85758-1d40-45a7-9765-717e2f8df5d2', postwar_disestablishment, gap(authority_erosion, substantial, true)).
narrative_ontology:cs_created_at('76e85758-1d40-45a7-9765-717e2f8df5d2', '').
narrative_ontology:cs_kernel_id(shinbutsu_ontological_substrate__incoherent_bundle_reading, shinbutsu_ontological_substrate).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(shinbutsu_ontological_substrate__incoherent_bundle_reading, hereditary_shrine_temple_lineages).
narrative_ontology:constraint_beneficiary(shinbutsu_ontological_substrate__incoherent_bundle_reading, state_ritual_bureaucracy).
narrative_ontology:constraint_beneficiary(shinbutsu_ontological_substrate__incoherent_bundle_reading, honji_suijaku_scholastic_elites).
narrative_ontology:constraint_beneficiary(shinbutsu_ontological_substrate__incoherent_bundle_reading, buddhist_monastic_communities).
narrative_ontology:constraint_victim(shinbutsu_ontological_substrate__incoherent_bundle_reading, lay_parishioner_households).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(shinbutsu_ontological_substrate__incoherent_bundle_reading, buddhist_monastic_communities).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hold hereditary office at shrines and temples, together with the estates, ritual fees, and rank attached to those offices. They administer kami worship and Buddhist ritual in the same compounds, and their standing depends on keeping the identification of one deity with another unsettled but manageable. The 1868 separation stripped many of them of office and land within a decade; survivors re-founded as either shrine priests or temple priests under the new legal categories.
narrative_ontology:constraint_stakeholder(shinbutsu_ontological_substrate__incoherent_bundle_reading, hereditary_shrine_temple_lineages, agenda_setter,
    organized, generational, constrained, national).

% Administers the arrangement: licenses priests, registers households through temples, adjudicates rank and land disputes, and collects the records the attachment produces. It can rewrite the rules at will, and did so in 1868 and again in 1945, when the legal basis of the whole arrangement was abolished by directive and replaced with a constitutional separation of religion and state.
narrative_ontology:constraint_stakeholder(shinbutsu_ontological_substrate__incoherent_bundle_reading, state_ritual_bureaucracy, agenda_setter,
    institutional, generational, arbitrage, national).

% Scholar-monks and ritual specialists produce the doctrinal accounts that identify each kami with a buddha or bodhisattva. They compete for patronage and office by offering rival systematic resolutions of the identification problem. Their position is portable: they can move to whichever institution sponsors their account, and after 1868 many recast the same learning as Shinto studies or as secular scholarship.
narrative_ontology:constraint_stakeholder(shinbutsu_ontological_substrate__incoherent_bundle_reading, honji_suijaku_scholastic_elites, beneficiary,
    organized, generational, mobile, national).

% Hold temples, estates and ritual markets, and staff the funeral and memorial services that households purchase. They collected from the fused order for centuries; in 1868-1875 they bore the state's separation campaign, with temple destruction, forced laicization and confiscation. They reorganized afterward as independent Buddhist denominations with their own institutional interests.
narrative_ontology:constraint_stakeholder(shinbutsu_ontological_substrate__incoherent_bundle_reading, buddhist_monastic_communities, beneficiary,
    organized, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(shinbutsu_ontological_substrate__incoherent_bundle_reading, buddhist_monastic_communities, payer).

% Are registered at a temple and attached to a shrine, pay obligatory offerings, funeral and memorial fees, and supply labor to festivals and buildings. In the Tokugawa phase registration was compulsory and leaving was illegal. After 1945 affiliation is voluntary in law, but family obligation, the cost of a funeral, and the expectation that a household has a temple keep most households inside the arrangement.
narrative_ontology:constraint_stakeholder(shinbutsu_ontological_substrate__incoherent_bundle_reading, lay_parishioner_households, payer,
    powerless, biographical, constrained, local).

% Refuse the offerings tied to temple registration on the ground that they compromise their exclusive commitment to the Lotus Sutra. They were fined, imprisoned and confined by temple authorities and the bakufu, and their leaders were exiled. They are kept out of any negotiation over what the fused order means, since their position is that it should not exist.
narrative_ontology:constraint_stakeholder(shinbutsu_ontological_substrate__incoherent_bundle_reading, fuju_fuse_refusers, excluded,
    powerless, biographical, trapped, local).

% Reconstruct the record from estate documents, temple registers, doctrinal texts and the 1868 and 1945 administrative records. They sit outside the arrangement and can compare doctrinal claims against practice records. Their accounts disagree with each other, and the disagreement is largely about whether doctrine or administration was the operative center.
narrative_ontology:constraint_stakeholder(shinbutsu_ontological_substrate__incoherent_bundle_reading, historians_of_japanese_religion, observer,
    analytical, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(shinbutsu_ontological_substrate__incoherent_bundle_reading, hereditary_shrine_temple_lineages).
narrative_ontology:fixing_cost_class(shinbutsu_ontological_substrate__incoherent_bundle_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provide one ritual infrastructure for households across the life cycle (birth, illness, death, memorials, festival calendar) by attaching each household to shrine-temple specialists who deliver the services, and give the state a household registry produced by the same attachment.
% TRANSFER_FUNCTION: Move rice, cash and labor from lay households to hereditary shrine-temple lineages and monastic communities through obligatory offerings, funeral and memorial fees, and estate dues; move population data and ideological control from households to the state bureaucracy through the registration the attachment produced.
% ABSENT_VOICES: The refusers kept out of the settlement (seated as fuju_fuse_refusers) would say the fused order was never consented to and that the contradiction was settled for them by punishment, not by belief. Ordinary households had no voice in the doctrinal settlement at all: the synthesis was negotiated among clerical and state elites.
% DISAPPEARANCE_RATIONALE: Funerary and memorial practice, festival calendars and the ritual market run through these institutions, so their overnight disappearance would force those functions to be reallocated, as they partly were in 1868 and 1945. The doctrinal synthesis is the part that would vanish without rearrangement, which is why the verdict concerns the apparatus rather than the ontology.
% FOUNDING_PROBLEM: Integrate imported Buddhist ritual and administrative institutions with local kami cults under one legible order, so that households could meet ritual obligations in one system and the state could register and police them through the same attachment.
% FOUNDING_PROBLEM_CORROBORATION: The hereditary lineages and the state bureaucracy attest the integration problem as live. Historians of Japanese religion outside the benefiting set (seated as historians_of_japanese_religion) and the administrative record of the 1868 separation attest that the doctrinal integration was dispensable: it was dismantled by decree within a decade while household ritual re-formed around the separated institutions. No source outside the beneficiaries attests a unified ontological commitment that practitioners held.
narrative_ontology:disappearance_verdict(shinbutsu_ontological_substrate__incoherent_bundle_reading, world_rearranges).
narrative_ontology:founding_problem_status(shinbutsu_ontological_substrate__incoherent_bundle_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(shinbutsu_ontological_substrate__incoherent_bundle_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(shinbutsu_ontological_substrate__incoherent_bundle_reading, 'none', 1).
narrative_ontology:epsilon_provenance(shinbutsu_ontological_substrate__incoherent_bundle_reading, 0.76, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(shinbutsu_ontological_substrate__incoherent_bundle_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(shinbutsu_ontological_substrate__incoherent_bundle_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(shinbutsu_ontological_substrate__incoherent_bundle_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is high (0.76) because the flows from households to lineages - obligatory offerings, funeral and memorial fees, estate dues, labor - were compulsory and decoupled from the services rendered; it is not at the maximum because the ritual services were real and were delivered. Suppression is higher (0.80): registration was a legal obligation, exit was illegal in the Tokugawa phase, Christians and refusers were destroyed, and after 1868 the state replaced the fused apparatus with compulsory shrine affiliation. Theater is moderate (0.54): funerals and festivals were functional while the ontological synthesis was largely a product of clerical elites. Accessibility collapse (0.60) records that alternatives persisted underground rather than being eliminated. Resistance (0.55) records peasant uprisings, sect refusals and the outburst of anti-Buddhist violence at the separation. Base properties are the endpoint values at 1900, matching the final measurement row on the shared grid.
 *
 * PERSPECTIVAL GAP:
 *   From the lineage seat the arrangement is a functioning ritual order they maintain and households need. From the state seat it is an administrative utility that can be reshaped or abolished at will. From the household seat it is an unavoidable set of fees and obligations, softened by real services at moments of grief. From the scholastic seat it is a field of competitive interpretation. The engine computes each seat's type from power and exit; the divergence between the household seat and the lineage seat is the point of this reading.
 *
 * DIRECTIONALITY LOGIC:
 *   Under this reading the hereditary lineages and the state bureaucracy sit near the beneficiary end: they collect fees, estates, office and registration data, and their exit is cheap because office can be re-founded under a new regime, as the state did in 1868 and 1945. Scholastic elites are also beneficiaries but with portable positions, so their d is near the beneficiary end with more mobility. Monastic communities are genuinely mixed: they collected for centuries and then became among the largest cost-bearers at the separation, which the single role field records only partially. Lay households are the targets: they pay, they cannot easily leave, and their obligations continue after the legal compulsion ends. Refusers are the extreme target: they pay in fines, imprisonment and exile for non-participation. I used no directionality overrides because the override surface is keyed by power atom, and my two organized seats (lineages and scholastic elites) have different directionalities that one organized-atom override would collapse incorrectly; role declarations plus situation text carry the distinction.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate of the honji suijaku synthesis outlived its function: it was discarded by state decree in 1868, re-imported in another form as State Shinto doctrine, and legally abolished again in 1945, while household ritual continued throughout. Under R5, founding_problem_status is contested and disappearance_verdict is world_rearranges, so the mismatch consumer should not fire a capture/zombie flag: the arrangement is contested-but-load-bearing, not dead-but-load-bearing. The hybrid classification matters here: if the ritual services were pure cover, the arrangement would have collapsed with its legal basis in 1945, whereas voluntary dual practice persists; that persistence is evidence for the coordination half, while the surviving fees, hereditary privilege and funeral market are evidence for the extraction half.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_under_determination,
    'This story is one reading (incoherent_bundle_reading) of kernel shinbutsu_ontological_substrate: is the honji suijaku doctrinal corpus a description of a shared commitment or a retrospective rationalization of an administrative bundle? The sibling readings (syncretic_fusion_reading, domain_partition_reading) answer differently, and the disagreement is located at the status of the doctrinal texts relative to household practice.',
    'Compare elite doctrinal production with lay practice records such as calendar use, funeral and festival records: if lay practice never tracked the ontological claims and continued unchanged across the 1868 separation, the corpus is rationalization.',
    'If the fusion reading is correct, the constraint coordinates a genuine commitment and the extraction is layered on real coordination, lowering effective extraction for the doctrinal elite seat; if this reading is correct, the doctrinal apparatus is itself part of the extraction.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_under_determination, conceptual, 'Whether the doctrinal synthesis describes a shared commitment or rationalizes an administrative bundle.').

omega_variable(
    separation_natural_experiment,
    'What do the state-imposed separations (1868 shinbutsu bunri, 1945 Shinto Directive) reveal about whether practitioners held a unified ontological commitment?',
    'Read resistance and adaptation records at each separation: sustained parish resistance and identity trauma would support the fusion reading; smooth reallocation of ritual duties would support the partition reading; indifference outside elite circles combined with persistent dual practice would support this reading.',
    'Discriminates among the three readings of the kernel. If parish-level resistance was substantial, the extractiveness measure (0.76) is too high because practitioners valued what they paid for.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(separation_natural_experiment, empirical, 'The two state separations as a test of the depth of the fused commitment.').

omega_variable(
    suppression_internalized_vs_structural,
    'Is the suppression sustaining this constraint structural (registration law, economic dependence, persecution) or internalized (habit, family identity, the sense that a funeral requires a temple)?',
    'Post-1945 trajectory: if affiliation and ritual fees persist after legal coercion is removed, suppression is at least partly internalized.',
    'If internalized, effective suppression is higher than the structural measure and the household seat''s effective extraction is understated rather than overstated.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(suppression_internalized_vs_structural, empirical, 'Whether the constraint''s suppressive force survives removal of its legal apparatus.').

omega_variable(
    meiji_beneficiary_inversion,
    'Did the beneficiary structure invert at 1868, with the fused lineages losing and the Shinto-purificationist state gaining?',
    'Follow land and office transfers and funeral-market revenues across 1868-1900.',
    'If inverted, gain_flow is period-dependent: the receipt names the lineages for the danka phase, while the 1868-1945 phase captures gains in the state apparatus.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(meiji_beneficiary_inversion, empirical, 'Whether the Meiji separation transferred the arrangement''s gains from the lineages to the state.').

omega_variable(
    cs_framing_substrate_or_administration,
    'Is the commitment system best framed as the shinbutsu ontological substrate (a religious commitment) or as state religious administration (a governance arrangement)?',
    'Compare which framing predicts the 1868 and 1945 outcomes: if the substrate were the real kernel, separation should have required wholesale replacement; if administration is the kernel, separation should be ordinary administrative reorganization.',
    'Under the substrate framing the cs_structure would be kernel_codification fixed_text with a contested interpretation; under the administration framing it is distributed with extraction authority, which is what was declared.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(cs_framing_substrate_or_administration, conceptual, 'Which framing of the commitment system the evidence supports.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(shinbutsu_ontological_substrate__incoherent_bundle_reading, 0, 115).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(shinbutsu_incoherent_bundle_tr_t0, shinbutsu_ontological_substrate__incoherent_bundle_reading, theater_ratio, 0, 0.3).
narrative_ontology:measurement(shinbutsu_incoherent_bundle_tr_t20, shinbutsu_ontological_substrate__incoherent_bundle_reading, theater_ratio, 20, 0.34).
narrative_ontology:measurement(shinbutsu_incoherent_bundle_tr_t40, shinbutsu_ontological_substrate__incoherent_bundle_reading, theater_ratio, 40, 0.38).
narrative_ontology:measurement(shinbutsu_incoherent_bundle_tr_t60, shinbutsu_ontological_substrate__incoherent_bundle_reading, theater_ratio, 60, 0.42).
narrative_ontology:measurement(shinbutsu_incoherent_bundle_tr_t80, shinbutsu_ontological_substrate__incoherent_bundle_reading, theater_ratio, 80, 0.45).
narrative_ontology:measurement(shinbutsu_incoherent_bundle_tr_t95, shinbutsu_ontological_substrate__incoherent_bundle_reading, theater_ratio, 95, 0.48).
narrative_ontology:measurement(shinbutsu_incoherent_bundle_tr_t105, shinbutsu_ontological_substrate__incoherent_bundle_reading, theater_ratio, 105, 0.51).
narrative_ontology:measurement(shinbutsu_incoherent_bundle_tr_t110, shinbutsu_ontological_substrate__incoherent_bundle_reading, theater_ratio, 110, 0.53).
narrative_ontology:measurement(shinbutsu_incoherent_bundle_tr_t115, shinbutsu_ontological_substrate__incoherent_bundle_reading, theater_ratio, 115, 0.54).

% Extraction over time
narrative_ontology:measurement(shinbutsu_incoherent_bundle_be_t0, shinbutsu_ontological_substrate__incoherent_bundle_reading, base_extractiveness, 0, 0.35).
narrative_ontology:measurement(shinbutsu_incoherent_bundle_be_t20, shinbutsu_ontological_substrate__incoherent_bundle_reading, base_extractiveness, 20, 0.42).
narrative_ontology:measurement(shinbutsu_incoherent_bundle_be_t40, shinbutsu_ontological_substrate__incoherent_bundle_reading, base_extractiveness, 40, 0.5).
narrative_ontology:measurement(shinbutsu_incoherent_bundle_be_t60, shinbutsu_ontological_substrate__incoherent_bundle_reading, base_extractiveness, 60, 0.58).
narrative_ontology:measurement(shinbutsu_incoherent_bundle_be_t80, shinbutsu_ontological_substrate__incoherent_bundle_reading, base_extractiveness, 80, 0.64).
narrative_ontology:measurement(shinbutsu_incoherent_bundle_be_t95, shinbutsu_ontological_substrate__incoherent_bundle_reading, base_extractiveness, 95, 0.7).
narrative_ontology:measurement(shinbutsu_incoherent_bundle_be_t105, shinbutsu_ontological_substrate__incoherent_bundle_reading, base_extractiveness, 105, 0.73).
narrative_ontology:measurement(shinbutsu_incoherent_bundle_be_t110, shinbutsu_ontological_substrate__incoherent_bundle_reading, base_extractiveness, 110, 0.75).
narrative_ontology:measurement(shinbutsu_incoherent_bundle_be_t115, shinbutsu_ontological_substrate__incoherent_bundle_reading, base_extractiveness, 115, 0.76).

% Suppression requirement over time
narrative_ontology:measurement(shinbutsu_incoherent_bundle_su_t0, shinbutsu_ontological_substrate__incoherent_bundle_reading, suppression_requirement, 0, 0.35).
narrative_ontology:measurement(shinbutsu_incoherent_bundle_su_t20, shinbutsu_ontological_substrate__incoherent_bundle_reading, suppression_requirement, 20, 0.4).
narrative_ontology:measurement(shinbutsu_incoherent_bundle_su_t40, shinbutsu_ontological_substrate__incoherent_bundle_reading, suppression_requirement, 40, 0.5).
narrative_ontology:measurement(shinbutsu_incoherent_bundle_su_t60, shinbutsu_ontological_substrate__incoherent_bundle_reading, suppression_requirement, 60, 0.58).
narrative_ontology:measurement(shinbutsu_incoherent_bundle_su_t80, shinbutsu_ontological_substrate__incoherent_bundle_reading, suppression_requirement, 80, 0.62).
narrative_ontology:measurement(shinbutsu_incoherent_bundle_su_t95, shinbutsu_ontological_substrate__incoherent_bundle_reading, suppression_requirement, 95, 0.75).
narrative_ontology:measurement(shinbutsu_incoherent_bundle_su_t105, shinbutsu_ontological_substrate__incoherent_bundle_reading, suppression_requirement, 105, 0.78).
narrative_ontology:measurement(shinbutsu_incoherent_bundle_su_t110, shinbutsu_ontological_substrate__incoherent_bundle_reading, suppression_requirement, 110, 0.78).
narrative_ontology:measurement(shinbutsu_incoherent_bundle_su_t115, shinbutsu_ontological_substrate__incoherent_bundle_reading, suppression_requirement, 115, 0.8).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(shinbutsu_ontological_substrate__incoherent_bundle_reading, identity_coordination).
narrative_ontology:affects_constraint(shinbutsu_ontological_substrate__incoherent_bundle_reading, shinbutsu_ontological_substrate__syncretic_fusion_reading).
narrative_ontology:affects_constraint(shinbutsu_ontological_substrate__incoherent_bundle_reading, shinbutsu_ontological_substrate__domain_partition_reading).

% DUAL FORMULATION NOTE:
% Family decomposition of shinbutsu_ontological_substrate into three readings. This file is the incoherent_bundle_reading, linked to its siblings by network edges. The decomposition follows the epsilon-invariance principle: the readings differ in the observable they take the kernel to be (doctrinal text, functional domain, household practice record), so they are separate constraints rather than one constraint with a measurement parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
