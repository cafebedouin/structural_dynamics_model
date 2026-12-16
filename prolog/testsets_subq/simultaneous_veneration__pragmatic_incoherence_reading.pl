% ============================================================================
% CONSTRAINT STORY: simultaneous_veneration__pragmatic_incoherence_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_simultaneous_veneration__pragmatic_incoherence_reading, []).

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
 *   constraint_id: simultaneous_veneration__pragmatic_incoherence_reading
 *   human_readable: Simultaneous Veneration of Kami and Buddhas (Pragmatic Incoherence Reading)
 *   domain: religious_studies/japanese_history
 *
 * SUMMARY:
 *   For roughly three centuries before 1868, Japanese communities venerated
 *   kami and buddhas within one institutional fabric: shrines stood inside
 *   temple compounds, the same personnel often served both altars, festivals
 *   and funerals drew on both ritual vocabularies, and elite doctrine
 *   explained the kami as local manifestations of universal buddhas. This
 *   story reads that arrangement as never coherent. The harmonization existed
 *   as scholarly theory while lay practice attributed incompatible powers,
 *   histories, and demands to the same objects, and no authority required the
 *   contradiction to be resolved. What held the arrangement together was the
 *   Tokugawa registration order and the revenue flowing through it, not
 *   shared doctrine. The 1868 separation edicts forced a choice that practice
 *   had avoided; within a generation, shrine-temple complexes were dissolved,
 *   property was confiscated, and the state reorganized religion under new
 *   labels, while household veneration of both kinds continued in other
 *   forms. On this reading, the Meiji rupture made visible a contradiction
 *   that had been carried rather than settled.
 *
 * KEY AGENTS:
 *   - buddhist_temple_complexes: primary beneficiary and administrator (institutional/constrained) - collects dues and fees, supplies the harmonizing doctrine, loses property at 1868
 *   - shrine_priest_lineages: secondary beneficiary (organized/constrained) - licensing revenue and ritual standing, reordered at Meiji
 *   - tokugawa_magistracy: beneficiary and enforcer (institutional/constrained) - runs registration and surveillance, loses the apparatus in 1868
 *   - village_households: primary target (moderate/constrained) - pay dues and labor, receive ritual services
 *   - outcaste_communities: target (powerless/trapped) - ritual labor without access
 *   - heterodox_believers: target (powerless/trapped) - punished for deviation
 *   - kokugaku_restorationists: excluded critic (moderate/constrained) - argues the fusion is corruption, official after 1868
 *   - meiji_state_reformers: post-1868 administrator (institutional/mobile) - enforces separation and builds State Shinto
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(simultaneous_veneration__pragmatic_incoherence_reading, 0.6).
domain_priors:suppression_score(simultaneous_veneration__pragmatic_incoherence_reading, 0.55).
domain_priors:theater_ratio(simultaneous_veneration__pragmatic_incoherence_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(simultaneous_veneration__pragmatic_incoherence_reading, extractiveness, 0.6).
narrative_ontology:constraint_metric(simultaneous_veneration__pragmatic_incoherence_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(simultaneous_veneration__pragmatic_incoherence_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(simultaneous_veneration__pragmatic_incoherence_reading, accessibility_collapse, 0.35).
narrative_ontology:constraint_metric(simultaneous_veneration__pragmatic_incoherence_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(simultaneous_veneration__pragmatic_incoherence_reading, tangled_rope).
narrative_ontology:human_readable(simultaneous_veneration__pragmatic_incoherence_reading, "Simultaneous Veneration of Kami and Buddhas (Pragmatic Incoherence Reading)").
narrative_ontology:topic_domain(simultaneous_veneration__pragmatic_incoherence_reading, "religious_studies/japanese_history").

domain_priors:requires_active_enforcement(simultaneous_veneration__pragmatic_incoherence_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(simultaneous_veneration__pragmatic_incoherence_reading, 'c79f2155-47f7-492a-8aea-f301f584ab7b').
narrative_ontology:cs_kernel_codification('c79f2155-47f7-492a-8aea-f301f584ab7b', distributed).
narrative_ontology:cs_authority_grounding('c79f2155-47f7-492a-8aea-f301f584ab7b', practice).
narrative_ontology:cs_interpretation_layer_present('c79f2155-47f7-492a-8aea-f301f584ab7b').
narrative_ontology:cs_reading_relation('c79f2155-47f7-492a-8aea-f301f584ab7b', simultaneous_veneration__ontological_fusion_reading, coexists_with).
narrative_ontology:cs_reading_relation('c79f2155-47f7-492a-8aea-f301f584ab7b', simultaneous_veneration__domain_partition_reading, influences).
narrative_ontology:cs_axiom('c79f2155-47f7-492a-8aea-f301f584ab7b', foundational, unresolved_contradiction_sustained_by_absent_enforcement).
narrative_ontology:cs_axiom_status(unresolved_contradiction_sustained_by_absent_enforcement, holdable).
narrative_ontology:cs_axiom_grounding('c79f2155-47f7-492a-8aea-f301f584ab7b', unresolved_contradiction_sustained_by_absent_enforcement, empirically_contingent).
narrative_ontology:cs_axiom('c79f2155-47f7-492a-8aea-f301f584ab7b', secondary, harmonizing_doctrine_was_elite_rationalization).
narrative_ontology:cs_axiom_status(harmonizing_doctrine_was_elite_rationalization, holdable).
narrative_ontology:cs_axiom_grounding('c79f2155-47f7-492a-8aea-f301f584ab7b', harmonizing_doctrine_was_elite_rationalization, empirically_contingent).
narrative_ontology:cs_reference_frame('c79f2155-47f7-492a-8aea-f301f584ab7b', unexamined_layered_practice).
narrative_ontology:cs_drift_state('c79f2155-47f7-492a-8aea-f301f584ab7b', meiji_shinbutsu_bunri, gap(repudiation_pressure, substantial, true)).
narrative_ontology:cs_created_at('c79f2155-47f7-492a-8aea-f301f584ab7b', '').
narrative_ontology:cs_kernel_id(simultaneous_veneration__pragmatic_incoherence_reading, simultaneous_veneration).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(simultaneous_veneration__pragmatic_incoherence_reading, buddhist_temple_complexes).
narrative_ontology:constraint_beneficiary(simultaneous_veneration__pragmatic_incoherence_reading, shrine_priest_lineages).
narrative_ontology:constraint_beneficiary(simultaneous_veneration__pragmatic_incoherence_reading, tokugawa_magistracy).
narrative_ontology:constraint_victim(simultaneous_veneration__pragmatic_incoherence_reading, village_households).
narrative_ontology:constraint_victim(simultaneous_veneration__pragmatic_incoherence_reading, outcaste_communities).
narrative_ontology:constraint_victim(simultaneous_veneration__pragmatic_incoherence_reading, heterodox_believers).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(simultaneous_veneration__pragmatic_incoherence_reading, village_households).
narrative_ontology:constraint_victim(simultaneous_veneration__pragmatic_incoherence_reading, shrine_priest_lineages).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administer the shrine-temple complexes and the parish registration that finances them: they collect dues, offerings, and funeral and memorial fees, house the kami on their grounds, and supply the harmonizing doctrine that the kami are local manifestations of buddhas. The ritual calendar, the buildings, and most of the personnel are theirs. Their standing depends on the Tokugawa order of certified membership; at 1868 they lose land, property, and many personnel to the separation campaigns, then rebuild around funerary and memorial services under new state rules.
narrative_ontology:constraint_stakeholder(simultaneous_veneration__pragmatic_incoherence_reading, buddhist_temple_complexes, agenda_setter,
    institutional, generational, constrained, national).

% Hereditary houses that rank, license, and staff shrines, collecting licensing fees and offerings while maintaining kami ritual and their own lines of transmission. In many localities they serve under temple administration and share compounds with monks, paying fees upward while receiving offerings downward. The Meiji settlement converts them into state-recognized Shinto functionaries and then into salaried priests of an official establishment, which raises some houses and dispossesses others.
narrative_ontology:constraint_stakeholder(simultaneous_veneration__pragmatic_incoherence_reading, shrine_priest_lineages, beneficiary,
    organized, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(simultaneous_veneration__pragmatic_incoherence_reading, shrine_priest_lineages, payer).

% Operates the certification and surveillance apparatus: households are registered through a temple, forbidden faiths are investigated and punished, and religious personnel are licensed. It shows little interest in doctrinal consistency so long as the registers are complete and no rival allegiance appears. It sets the terms of the arrangement until 1868, when the apparatus is dismantled and its functions are rebuilt by a new state.
narrative_ontology:constraint_stakeholder(simultaneous_veneration__pragmatic_incoherence_reading, tokugawa_magistracy, agenda_setter,
    institutional, generational, constrained, national).

% Parish families pay dues, provide festival labor, and give offerings, receiving in return funerals, memorial rites, amulets, healing, and a place in the festival calendar. They credit both kami and buddhas for benefits without sorting out which agency produced what. Leaving the registered temple would cost them village standing and legal membership, so they stay and pay; they carry the largest share of the material transfer.
narrative_ontology:constraint_stakeholder(simultaneous_veneration__pragmatic_incoherence_reading, village_households, payer,
    moderate, biographical, constrained, local).
narrative_ontology:stakeholder_secondary_role(simultaneous_veneration__pragmatic_incoherence_reading, village_households, beneficiary).

% Perform the festivals' polluting labor, burial work, and craft production for the shrine-temple complexes while being barred from the worship halls and from the rites they sustain. They are registered through temples like everyone else but hold no claim on the services they provide. Ascribed status blocks exit, and they bear both material burden and ritual exclusion.
narrative_ontology:constraint_stakeholder(simultaneous_veneration__pragmatic_incoherence_reading, outcaste_communities, payer,
    powerless, biographical, trapped, local).

% Fujufuse adherents, remnant Christians, and mountain ascetics who refuse or deviate from the certified synthesis. The magistracy investigates them through the temple network, and they are punished, relocated, or forced into reconversion rituals. Their suppression is evidence that the apparent consensus was administered rather than shared, and they have no standing from which to say so.
narrative_ontology:constraint_stakeholder(simultaneous_veneration__pragmatic_incoherence_reading, heterodox_believers, payer,
    powerless, biographical, trapped, regional).

% Philologists and Shinto revivalists who argue that the kami have been subordinated to foreign buddhas and that the fusion is a corruption. Before 1868 they hold no institutional authority, working through manuscripts, patronage, and school networks. Their position is marginal in the Tokugawa order and becomes official after 1868, when the seats invert and the critics become the administrators.
narrative_ontology:constraint_stakeholder(simultaneous_veneration__pragmatic_incoherence_reading, kokugaku_restorationists, excluded,
    moderate, generational, constrained, national).

% Enforce the 1868 separation edicts and then build a national Shinto establishment: they dissolve shrine-temple complexes, confiscate property, and re-register the population under new arrangements. They do not settle what laypeople believe; they command the institutional labels and the revenue routes. They gain standing and revenue from the reorganization and set the terms of the constraint after 1868.
narrative_ontology:constraint_stakeholder(simultaneous_veneration__pragmatic_incoherence_reading, meiji_state_reformers, agenda_setter,
    institutional, generational, mobile, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(simultaneous_veneration__pragmatic_incoherence_reading, buddhist_temple_complexes).
narrative_ontology:fixing_cost_class(simultaneous_veneration__pragmatic_incoherence_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Organizes communal ritual life so that a single locality can maintain both territorial-deity cult (harvest, purification, protection) and ancestral-buddha cult (funerals, memorials, afterlife) through one institutional fabric, one festival calendar, and often one set of buildings and personnel.
% TRANSFER_FUNCTION: Moves dues, offerings, festival labor, and registration fees from village households and outcaste service communities to Buddhist temple complexes, shrine priest lineages, and the Tokugawa magistracy; returns ritual services, amulets, funerals, healing, and certified membership in the registered population.
% ABSENT_VOICES: Kokugaku restorationists argued in manuscript that the fusion was a corruption but had no institutional standing until 1868; outcaste communities performed the festivals' polluting labor but were barred from the halls; heterodox believers were suppressed rather than heard. The first voice enters the conversation at Meiji; the others do not.
% DISAPPEARANCE_RATIONALE: The institutional apparatus clearly depended on the arrangement: after 1868 the complexes lost property and personnel and the state re-routed revenue, so the world rearranged. But this reading holds that the belief layering was never resolved and survived the separation in household practice, new Shinto institutions, and the Buddhist funerary monopoly. Whether the thing that disappeared was load-bearing or only its administrative shell is exactly what the parties dispute.
% FOUNDING_PROBLEM: How to hold incompatible accounts of the unseen (kami as local agencies of this-worldly benefit; buddhas as universal powers governing karma and the afterlife) within one community's ritual economy without requiring anyone to choose.
% FOUNDING_PROBLEM_CORROBORATION: Kokugaku critics (Norinaga, Atsutane) attest the problem from outside the benefiting institutions by arguing the fusion was incoherent; Buddhist sect scholars attest it from inside by writing harmonization treatises that presuppose the need to harmonize; post-Meiji folklorists and religious historians attest its persistence after separation by documenting continued dual practice. The Meiji state attests the opposite, that the problem was resolved by decree. No source attests that ordinary practitioners experienced the contradiction as contradiction; that is inferred.
narrative_ontology:disappearance_verdict(simultaneous_veneration__pragmatic_incoherence_reading, contested).
narrative_ontology:founding_problem_status(simultaneous_veneration__pragmatic_incoherence_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(simultaneous_veneration__pragmatic_incoherence_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(simultaneous_veneration__pragmatic_incoherence_reading, 'none', 1).
narrative_ontology:epsilon_provenance(simultaneous_veneration__pragmatic_incoherence_reading, 0.6, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(simultaneous_veneration__pragmatic_incoherence_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(simultaneous_veneration__pragmatic_incoherence_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(simultaneous_veneration__pragmatic_incoherence_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored descriptively and independently of the claimed type. Extractiveness (0.60) is substantial but not maximal: temple complexes and the registration order captured real dues, fees, and labor, and the burden of holding incompatible accounts fell on the same households, but ritual services of real value flowed back. Suppression (0.55) is a raw structural property, unscaled: registration, ascribed status, and bans on heterodox faith limited exit, while no authority enforced doctrinal consistency, which is this reading's central point. Theater (0.42) is moderate: honji-suijaku genealogies and ritual performance grew more elaborate as the doctrinal layer lost purchase on practice, though much ritual activity remained functional. Accessibility collapse (0.35) is low because alternatives were always cognitively available and became institutionally available in the late Tokugawa period; the arrangement survived largely by not forcing examination. Resistance (0.45) is moderate: kokugaku critics, heterodox groups, and Buddhist reformers resisted, but most practitioners experienced the arrangement as ordinary life rather than as something to resist. The declared coordination type is identity_coordination (communal membership and boundary maintenance); that type's inherent floor is low and the authored extractiveness sits far above it, so the identity framing is not being used here as a cover story. Measurements run on one shared grid of eight time points (1600, 1700, 1750, 1800, 1850, 1868, 1880, 1900) so every tracked metric is authored at every point: extractiveness climbs with institutional entanglement and spikes after 1868, theatricality rises as harmonization loses purchase, and the suppression requirement dips during early Meiji deregulation before rising with the consolidation of State Shinto.
 *
 * PERSPECTIVAL GAP:
 *   Seat divergence is structural rather than attitudinal. From the temple complexes the arrangement is a functioning ritual order they maintain; from village households it is a bundle of services they need and fees they cannot refuse; from outcaste communities it is an apparatus that requires their labor and bars their participation; from kokugaku restorationists before 1868 it is a corruption with no remedy; from the Meiji reformers it is a confusion to be settled administratively. The same facts generate these different experiences because the seats stand at different distances from revenue, ritual labor, and doctrinal authority.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: buddhist_temple_complexes (dues, fees, land, ritual monopoly), shrine_priest_lineages (licensing revenue and ritual standing), and the tokugawa_magistracy (surveillance and population control). Targets: village_households (dues and festival labor with constrained exit), outcaste_communities (trapped, providing ritual labor they are barred from receiving), and heterodox_believers (punished for deviation). The kokugaku_restorationists sit outside the transfer until 1868 and then move to the setting position, while the meiji_state_reformers administer the post-1868 order. No directionality override is declared: the beneficiary and victim declarations plus exit options already separate the seats. Trapped agents sit nearest the full-target end, serviced but constrained households nearer the middle, and institutionally beneficiary seats with constrained exit at the beneficiary end but not at zero, because 1868 showed their benefit was contingent on the political order.
 *
 * MANDATROPHY ANALYSIS:
 *   Mislabelling is the main risk here, in both directions. Read only through its coordination side, the arrangement looks like a rope: communities received funerals, festivals, and healing from institutions that organized ritual life. Read only through its transfer side, it looks like a snare: dues and labor flowed upward under an administered membership system. This reading supports the hybrid classification by keeping both facts in view: services were real and the transfer was real, and the doctrinal mandate that justified the transfer was never settled with the people who paid. A second mandatrophy risk is the post-1868 settlement. The Meiji state reorganized labels and revenue routes, and it is tempting to treat the separation as having resolved the contradiction. This reading rejects that: the same households kept kami altars and Buddhist memorial tablets, and the founding problem stayed live under a new institutional form. Declaring the mandate dead at 1868 would be exactly the zombie-administration error the genealogy interview is designed to expose.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This story is one reading of the simultaneous_veneration kernel; which structural elements does the pragmatic_incoherence_reading fix, and what would a sibling reading change?',
    'Assemble the sibling readings over the same evidentiary record and compare their declared extractiveness, beneficiary sets, and suppression values; a well-formed kernel should localize the disagreement to one structural element (whether harmonization organized belief or only elite theory).',
    'If the fusion reading were better supported, extractiveness would fall toward the coordination floor and the arrangement would read as a rope; if the partition reading were better supported, the victim set would shrink to those excluded from both domains and suppression would fall. This reading''s claim stands or falls on the belief-evidence question.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Committer structure: what this reading fixes and what siblings would change.').

omega_variable(
    practitioner_belief_evidence,
    'What did lay practitioners actually believe about kami and buddhas, and is there direct evidence of unresolved contradiction rather than only elite harmonization?',
    'Reconstruct lay belief from sermons, ritual manuals, shrine and temple origin tales, miracle collections, and parish records rather than elite doctrinal treatises; look for incompatible functions attributed to the same object in the same context.',
    'If lay belief was consistently harmonized in a folk idiom, the suppressed-contradiction component of extractiveness is overstated and the story moves toward the partition reading. If contradiction is documented, the reading''s high-extractiveness claim is supported.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(practitioner_belief_evidence, empirical, 'Whether unresolved lay contradiction can be documented rather than inferred.').

omega_variable(
    rupture_versus_revelation,
    'Was the Meiji separation an imposed rupture or the administrative revelation of an incoherence that already governed practice?',
    'Compare household practice before and after 1868 in the same localities: did dual veneration actually change, or only institutional labels, revenue routes, and legal categories? Continuity of practice under changed labels supports revelation.',
    'If practice was continuous, the disappearance verdict stays contested and part of the extraction attributed to the pre-Meiji arrangement belongs to the post-Meiji state instead. If practice broke, the rupture was real and the ''no stable constraint'' claim weakens.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(rupture_versus_revelation, empirical, 'Whether 1868 revealed or created the incoherence.').

omega_variable(
    coordination_extraction_boundary,
    'Are the ritual services separable from the dues and registration control, or was the transfer the price of the coordination?',
    'Use the post-Meiji natural experiment: lay confraternities, independent ritualists, and household practice continued to deliver funerals, healing, and festival services after the institutional monopoly broke; compare the cost of comparable services before and after.',
    'If services were delivered at lower cost outside the complexes, the transfer was rent and the constraint sharpens toward a snare. If services depended on the complexes'' infrastructure, more of the transfer is coordination cost and the rope component grows.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(coordination_extraction_boundary, empirical, 'Whether the arrangement''s services were separable from its extraction.').

omega_variable(
    extraction_referent,
    'Does the authored extractiveness refer to the material transfer (dues, fees, labor) or to the cognitive burden of unresolved contradiction?',
    'Author the two quantities separately across the interval and test whether they co-vary; if they do not, split the story per the epsilon-invariance principle.',
    'If they diverge, the ''high extractiveness from suppressed contradiction'' claim is a different constraint from the material-extraction story and must be decomposed into linked stories.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(extraction_referent, conceptual, 'Which burden the extractiveness value measures.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(simultaneous_veneration__pragmatic_incoherence_reading, 1600, 1900).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(simu_tr_t1600, simultaneous_veneration__pragmatic_incoherence_reading, theater_ratio, 1600, 0.25).
narrative_ontology:measurement(simu_tr_t1700, simultaneous_veneration__pragmatic_incoherence_reading, theater_ratio, 1700, 0.28).
narrative_ontology:measurement(simu_tr_t1750, simultaneous_veneration__pragmatic_incoherence_reading, theater_ratio, 1750, 0.31).
narrative_ontology:measurement(simu_tr_t1800, simultaneous_veneration__pragmatic_incoherence_reading, theater_ratio, 1800, 0.34).
narrative_ontology:measurement(simu_tr_t1850, simultaneous_veneration__pragmatic_incoherence_reading, theater_ratio, 1850, 0.38).
narrative_ontology:measurement(simu_tr_t1868, simultaneous_veneration__pragmatic_incoherence_reading, theater_ratio, 1868, 0.4).
narrative_ontology:measurement(simu_tr_t1880, simultaneous_veneration__pragmatic_incoherence_reading, theater_ratio, 1880, 0.46).
narrative_ontology:measurement(simu_tr_t1900, simultaneous_veneration__pragmatic_incoherence_reading, theater_ratio, 1900, 0.42).

% Extraction over time
narrative_ontology:measurement(simu_be_t1600, simultaneous_veneration__pragmatic_incoherence_reading, base_extractiveness, 1600, 0.47).
narrative_ontology:measurement(simu_be_t1700, simultaneous_veneration__pragmatic_incoherence_reading, base_extractiveness, 1700, 0.5).
narrative_ontology:measurement(simu_be_t1750, simultaneous_veneration__pragmatic_incoherence_reading, base_extractiveness, 1750, 0.52).
narrative_ontology:measurement(simu_be_t1800, simultaneous_veneration__pragmatic_incoherence_reading, base_extractiveness, 1800, 0.55).
narrative_ontology:measurement(simu_be_t1850, simultaneous_veneration__pragmatic_incoherence_reading, base_extractiveness, 1850, 0.56).
narrative_ontology:measurement(simu_be_t1868, simultaneous_veneration__pragmatic_incoherence_reading, base_extractiveness, 1868, 0.58).
narrative_ontology:measurement(simu_be_t1880, simultaneous_veneration__pragmatic_incoherence_reading, base_extractiveness, 1880, 0.63).
narrative_ontology:measurement(simu_be_t1900, simultaneous_veneration__pragmatic_incoherence_reading, base_extractiveness, 1900, 0.6).

% Suppression requirement over time
narrative_ontology:measurement(simu_su_t1600, simultaneous_veneration__pragmatic_incoherence_reading, suppression_requirement, 1600, 0.48).
narrative_ontology:measurement(simu_su_t1700, simultaneous_veneration__pragmatic_incoherence_reading, suppression_requirement, 1700, 0.49).
narrative_ontology:measurement(simu_su_t1750, simultaneous_veneration__pragmatic_incoherence_reading, suppression_requirement, 1750, 0.48).
narrative_ontology:measurement(simu_su_t1800, simultaneous_veneration__pragmatic_incoherence_reading, suppression_requirement, 1800, 0.47).
narrative_ontology:measurement(simu_su_t1850, simultaneous_veneration__pragmatic_incoherence_reading, suppression_requirement, 1850, 0.46).
narrative_ontology:measurement(simu_su_t1868, simultaneous_veneration__pragmatic_incoherence_reading, suppression_requirement, 1868, 0.49).
narrative_ontology:measurement(simu_su_t1880, simultaneous_veneration__pragmatic_incoherence_reading, suppression_requirement, 1880, 0.52).
narrative_ontology:measurement(simu_su_t1900, simultaneous_veneration__pragmatic_incoherence_reading, suppression_requirement, 1900, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(simultaneous_veneration__pragmatic_incoherence_reading, identity_coordination).
narrative_ontology:affects_constraint(simultaneous_veneration__pragmatic_incoherence_reading, simultaneous_veneration__ontological_fusion_reading).
narrative_ontology:affects_constraint(simultaneous_veneration__pragmatic_incoherence_reading, simultaneous_veneration__domain_partition_reading).

% DUAL FORMULATION NOTE:
% Family decomposition of the simultaneous_veneration kernel: the sibling readings take the same referent (pre-Meiji co-veneration) but make different structural claims about it, so each is authored as a separate constraint with its own extractiveness rather than merged into one story.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
