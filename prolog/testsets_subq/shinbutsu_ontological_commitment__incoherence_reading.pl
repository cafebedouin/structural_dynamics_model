% ============================================================================
% CONSTRAINT STORY: shinbutsu_ontological_commitment__incoherence_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-26
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_shinbutsu_ontological_commitment__incoherence_reading, []).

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
    narrative_ontology:stakeholder_non_agent/2,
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
 *   constraint_id: shinbutsu_ontological_commitment__incoherence_reading
 *   human_readable: Shinbutsu-Shugo Ontological Regime as Institutionally Tolerated Incoherence
 *   domain: religious/ontological/institutional
 *
 * SUMMARY:
 *   Japanese religious institutions related the kami and the buddhas for a
 *   millennium without settling what the relation was. Shrine-temple
 *   complexes (jingÅ«-ji) shared sites, lineages, and donors; exegetes
 *   assigned each kami a Buddhist counterpart as trace or manifestation; and
 *   the state used the resulting institution as a registration and
 *   inquisition apparatus. This story is the incoherence reading of that
 *   arrangement: no stable ontological commitment ever existed, and what held
 *   the composite together was institutional toleration, local negotiation,
 *   and legal compulsion rather than a metaphysics. The measured window is
 *   the Edo-period danka system (t=0 at 1600 CE, t=268 at 1868 CE), where the
 *   tolerated incoherence was fully institutionalized and legally compulsory.
 *   The separation orders issued at the interval's end are the test of how
 *   much ontology was actually load-bearing.
 *
 * KEY AGENTS:
 *   - temple_shrine_complexes: primary beneficiary and local administrator (organized/constrained) â holds the exegetical apparatus, the funerary monopoly, and the parish networks
 *   - tokugawa_bakufu: enforcement authority and beneficiary (institutional/mobile) â consumes the registration apparatus and the inquisition
 *   - danka_parish_households: primary target (powerless/trapped) â bears dues, fees, and compulsory affiliation
 *   - shrine_priest_lines: secondary target (moderate/constrained) â performs kami rites inside a Buddhist-dominated hierarchy
 *   - hidden_christian_communities: excluded target (powerless/trapped) â the outside of tolerated incoherence
 *   - kokugaku_scholars: excluded critic (moderate/constrained) â denies the composite's legitimacy without power to change it
 *   - meiji_state_reformers: interval-end agenda setter (institutional/arbitrage) â dismantles the composite and captures the shrine network
 *   - historians_of_japanese_religion: analytical observer (analytical/analytical) â generates and tests the readings
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(shinbutsu_ontological_commitment__incoherence_reading, 0.7).
domain_priors:suppression_score(shinbutsu_ontological_commitment__incoherence_reading, 0.58).
domain_priors:theater_ratio(shinbutsu_ontological_commitment__incoherence_reading, 0.55).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(shinbutsu_ontological_commitment__incoherence_reading, extractiveness, 0.7).
narrative_ontology:constraint_metric(shinbutsu_ontological_commitment__incoherence_reading, suppression_requirement, 0.58).
narrative_ontology:constraint_metric(shinbutsu_ontological_commitment__incoherence_reading, theater_ratio, 0.55).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(shinbutsu_ontological_commitment__incoherence_reading, accessibility_collapse, 0.4).
narrative_ontology:constraint_metric(shinbutsu_ontological_commitment__incoherence_reading, resistance, 0.48).

% --- Constraint claim ---
narrative_ontology:constraint_claim(shinbutsu_ontological_commitment__incoherence_reading, tangled_rope).
narrative_ontology:human_readable(shinbutsu_ontological_commitment__incoherence_reading, "Shinbutsu-Shugo Ontological Regime as Institutionally Tolerated Incoherence").
narrative_ontology:topic_domain(shinbutsu_ontological_commitment__incoherence_reading, "religious/ontological/institutional").

domain_priors:requires_active_enforcement(shinbutsu_ontological_commitment__incoherence_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(shinbutsu_ontological_commitment__incoherence_reading, '5302a3ae-267e-4e46-a850-2ba2cf7162e5').
narrative_ontology:cs_kernel_codification('5302a3ae-267e-4e46-a850-2ba2cf7162e5', distributed).
narrative_ontology:cs_authority_grounding('5302a3ae-267e-4e46-a850-2ba2cf7162e5', practice).
narrative_ontology:cs_interpretation_layer_present('5302a3ae-267e-4e46-a850-2ba2cf7162e5').
narrative_ontology:cs_reading_relation('5302a3ae-267e-4e46-a850-2ba2cf7162e5', shinbutsu_ontological_commitment__syncretic_reading, forecloses).
narrative_ontology:cs_reading_relation('5302a3ae-267e-4e46-a850-2ba2cf7162e5', shinbutsu_ontological_commitment__partition_reading, influences).
narrative_ontology:cs_axiom('5302a3ae-267e-4e46-a850-2ba2cf7162e5', foundational, no_stable_ontological_commitment).
narrative_ontology:cs_axiom_status(no_stable_ontological_commitment, holdable).
narrative_ontology:cs_axiom_grounding('5302a3ae-267e-4e46-a850-2ba2cf7162e5', no_stable_ontological_commitment, empirically_contingent).
narrative_ontology:cs_axiom('5302a3ae-267e-4e46-a850-2ba2cf7162e5', foundational, institutional_toleration_suffices_for_composite_practice).
narrative_ontology:cs_axiom_status(institutional_toleration_suffices_for_composite_practice, holdable).
narrative_ontology:cs_axiom_grounding('5302a3ae-267e-4e46-a850-2ba2cf7162e5', institutional_toleration_suffices_for_composite_practice, conventional).
narrative_ontology:cs_reference_frame('5302a3ae-267e-4e46-a850-2ba2cf7162e5', unstable_local_combinatory_practice).
narrative_ontology:cs_drift_state('5302a3ae-267e-4e46-a850-2ba2cf7162e5', meiji_separation_1868, gap(repudiation_pressure, severe, true)).
narrative_ontology:cs_created_at('5302a3ae-267e-4e46-a850-2ba2cf7162e5', '').
narrative_ontology:cs_kernel_id(shinbutsu_ontological_commitment__incoherence_reading, shinbutsu_ontological_commitment).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(shinbutsu_ontological_commitment__incoherence_reading, temple_shrine_complexes).
narrative_ontology:constraint_beneficiary(shinbutsu_ontological_commitment__incoherence_reading, tokugawa_bakufu).
narrative_ontology:constraint_victim(shinbutsu_ontological_commitment__incoherence_reading, danka_parish_households).
narrative_ontology:constraint_victim(shinbutsu_ontological_commitment__incoherence_reading, shrine_priest_lines).
narrative_ontology:constraint_victim(shinbutsu_ontological_commitment__incoherence_reading, hidden_christian_communities).
narrative_ontology:constraint_vindicates(shinbutsu_ontological_commitment__incoherence_reading, ritual_efficacy_without_ontological_consistency).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% The head temples and shrine-temple multiplexes (jingÅ«-ji) that hold the exegetical apparatus, the funerary monopoly, and the parish networks. They assign the kami their Buddhist counterparts, perform the rites households need at death and on memorial anniversaries, and collect dues, fees, and privileges from their parishioners. Their ontological claims are never reconciled into one system, and they do not need them to be: what they actually hold is the parish relationship, not the metaphysics.
narrative_ontology:constraint_stakeholder(shinbutsu_ontological_commitment__incoherence_reading, temple_shrine_complexes, beneficiary,
    organized, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(shinbutsu_ontological_commitment__incoherence_reading, temple_shrine_complexes, agenda_setter).

% Requires every household to register at a Buddhist temple and uses the resulting certificates as a substitute for civil administration, as an inquisition apparatus, and as the instrument that criminalizes Christianity. It enforces the composite by law while never adjudicating the ontological question. The temples do the ritual work; the state gets the registration capacity, the taxation base, and an ideological settlement at almost no cost.
narrative_ontology:constraint_stakeholder(shinbutsu_ontological_commitment__incoherence_reading, tokugawa_bakufu, agenda_setter,
    institutional, generational, mobile, national).
narrative_ontology:stakeholder_secondary_role(shinbutsu_ontological_commitment__incoherence_reading, tokugawa_bakufu, beneficiary).

% Must be affiliated with a temple, pay dues and funeral fees, and accept the temple's rites for deaths and memorials. The rites are services they actually use; the fees and the compulsory affiliation are costs they actually bear. Leaving means losing a funeral, a grave, and legal standing in the community, so the choice is not a choice.
narrative_ontology:constraint_stakeholder(shinbutsu_ontological_commitment__incoherence_reading, danka_parish_households, payer,
    powerless, biographical, trapped, local).

% The hereditary kami priesthood, often ranked inside Buddhist temple networks as bettÅ or shasÅ and subordinate to Buddhist superiors. They perform the kami rites and maintain the shrines, but they control neither the composite's doctrine nor its revenues. Their exit is constrained rather than closed: they can align with whoever holds power over the shrine, and at the interval's end many are absorbed into a state hierarchy while losing their estates.
narrative_ontology:constraint_stakeholder(shinbutsu_ontological_commitment__incoherence_reading, shrine_priest_lines, payer,
    moderate, generational, constrained, regional).

% Communities that refused the temple-registration apparatus and were hunted by the inquisition it funded. They mark the edge of tolerated incoherence: the composite tolerates almost any combination of kami and buddha practice while punishing anyone who declines the arrangement altogether. Their exit is closed by the same legal machinery that makes the households' affiliation compulsory.
narrative_ontology:constraint_stakeholder(shinbutsu_ontological_commitment__incoherence_reading, hidden_christian_communities, payer,
    powerless, generational, trapped, local).

% Philologists and nativist scholars who argue that the composite is an alien overlay and that the kami tradition has been corrupted by Buddhist metaphysics. They hold no office in the composite and cannot change it; their critique circulates as scholarship and becomes an ideological resource for the separation at the interval's end.
narrative_ontology:constraint_stakeholder(shinbutsu_ontological_commitment__incoherence_reading, kokugaku_scholars, excluded,
    moderate, biographical, constrained, national).

% The imperial-restoration officials who, at the interval's end, order shrines separated from temples, dissolve the multiplexes, and convert the shrine network into a state apparatus. They find the composite's ontological defenses thin: a decree, property seizure, and a few years of iconoclasm accomplish what centuries of doctrinal dispute did not. What they build carries its own incoherence (a state rite later declared non-religious), but the composite's revenues and authority now flow through new channels.
narrative_ontology:constraint_stakeholder(shinbutsu_ontological_commitment__incoherence_reading, meiji_state_reformers, agenda_setter,
    institutional, generational, arbitrage, national).

% The analytical seat from which this reading is generated: scholars who examine mandalas, ritual manuals, jingÅ«-ji inventories, and parish records and ask whether the composite ever had a stable ontology. Their evidence cuts both ways, which is why the kernel is contested and why this reading is one of several rather than the settlement.
narrative_ontology:constraint_stakeholder(shinbutsu_ontological_commitment__incoherence_reading, historians_of_japanese_religion, observer,
    analytical, civilizational, analytical, global).

% A doctrinal formula rather than an actor: it assigns each kami a Buddhist counterpart as trace or manifestation. On this reading it is a local, adjustable exegetical technique rather than a commitment that constrains anyone, and it is listed here to record that no ontology occupies an agent seat.
narrative_ontology:constraint_stakeholder(shinbutsu_ontological_commitment__incoherence_reading, honji_suijaku_formula, observer,
    analytical, generational, analytical, national).
narrative_ontology:stakeholder_non_agent(shinbutsu_ontological_commitment__incoherence_reading, honji_suijaku_formula).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(shinbutsu_ontological_commitment__incoherence_reading, temple_shrine_complexes).
narrative_ontology:fixing_cost_class(shinbutsu_ontological_commitment__incoherence_reading, cheap).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides one ritual and administrative infrastructure for funerals, memorials, festivals, and parish registration across a society that carries two overlapping ritual traditions, so that households, temple-shrine complexes, and the state can transact without first deciding whether kami and buddhas are the same kind of thing.
% TRANSFER_FUNCTION: Moves dues, funeral and memorial fees, and labor from parish households to temple-shrine complexes, and moves registration capacity plus ideological legitimacy from those complexes to the bakufu. At the interval's end the transfer is rerouted: shrine property and ritual authority go to the Meiji state while funerary revenue stays with Buddhist institutions.
% ABSENT_VOICES: Kokugaku critics who deny the composite's legitimacy, hidden Christians who reject it, and poor households that cannot choose their temple. The first had no institutional standing until 1868, the second were criminalized, the third had no voice at all. Their absence is why the composite can look like consensus from the inside.
% DISAPPEARANCE_RATIONALE: The separation orders of 1868-1874 are the natural experiment. Within a few years the shrine-temple multiplexes were dissolved, thousands of temples were destroyed or merged during the haibutsu kishaku, shrine lands were transferred, and a national shrine apparatus was assembled. Households kept visiting shrines for festivals and temples for funerals, so the composite persisted in practice while its institutional form was replaced. That the rearrangement was this fast on a decree is this reading's central evidence: an arrangement grounded in a stable ontology should not dissolve so cheaply.
% FOUNDING_PROBLEM: How to hold two ritual institutions with incompatible claims (local kami as this-worldly protectors with their own lineages, buddhas as universal saviors with their own soteriology) inside one society that needs both, without an adjudication that neither side could survive.
% FOUNDING_PROBLEM_CORROBORATION: The Meiji state attests that the problem was resolved by separation (the 1868 edicts and the later formula that Shinto is not a religion); kokugaku scholars such as Hirata Atsutane attested that the composite was illegitimate rather than integrative; and historians of Japanese religion outside the benefiting institutions (Kuroda Toshio, Allan Grapard, Mark Teeuwen, Bernhard Scheid, Fabio Rambelli) attest that the ontological question was never adjudicated and that shinbutsu-shugo is substantially a modern category. The temple complexes themselves attest continuity, which is exactly the interested testimony this reading discounts.
narrative_ontology:disappearance_verdict(shinbutsu_ontological_commitment__incoherence_reading, world_rearranges).
narrative_ontology:founding_problem_status(shinbutsu_ontological_commitment__incoherence_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(shinbutsu_ontological_commitment__incoherence_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(shinbutsu_ontological_commitment__incoherence_reading, 'none', 1).
narrative_ontology:epsilon_provenance(shinbutsu_ontological_commitment__incoherence_reading, 0.7, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(shinbutsu_ontological_commitment__incoherence_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(shinbutsu_ontological_commitment__incoherence_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(shinbutsu_ontological_commitment__incoherence_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored high (0.70 at the interval's end) because the composite's revenue is decoupled from the ritual cost it incurs: dues, funeral and memorial fees, and compulsory affiliation flow from households to the complexes, and the state consumes the registration capacity for free. Suppression is substantial (0.58) because persistence in this window depends on legal compulsion (temple registration, the inquisition, criminalization of alternatives) rather than on participants' ontological agreement. Theater is moderately high (0.55) because the exegetical apparatus is elaborate and does no constraining work: by the nineteenth century the tera-uke certificates were bureaucratic formality while the funerary monopoly was real. Accessibility collapse is moderate (0.40): institutional alternatives were legally closed, but ontological alternatives (Zen, JÅdo, ShugendÅ, kokugaku, Neo-Confucianism) persisted inside and around the system. Resistance is moderate (0.48): kokugaku critique, peasant ikki, hidden Christians, and the 1868 iconoclasm. The declared Boltzmann coordination type is identity_coordination: the composite's load-bearing function was boundary maintenance and membership, not metaphysical integration, which is exactly this reading's point. Every tracked metric is authored on one shared time grid, so no metric is silently substituted at a point where it was not measured.
 *
 * PERSPECTIVAL GAP:
 *   Seats diverge sharply. From the temple complexes the arrangement is a functioning institution delivering real services and holding a tradition; from the parish household's seat the same structure is a compulsory affiliation that provides real rite services at real cost; from the bakufu's seat it is administrative capacity; from the shrine priesthood's seat it is subordination inside someone else's hierarchy. The engine computes per-seat types from the authored power and exit data: the largest divergence should appear between the trapped households and the constrained complexes, and the shrine priest lines should compute nearer the household seat than their nominal ritual standing would suggest.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are declared as the agents that collect from the arrangement (the temple-shrine complexes and the bakufu); victims are declared as the agents that bear its costs (parish households, shrine priest lines, hidden Christians). Exit modulates the derivation: households and hidden communities are trapped, so they sit nearest the full-target end; shrine priest lines are constrained rather than trapped and performed part of the ritual work, so they sit further from it; the bakufu has mobile exit and administers the system, so it sits nearest the beneficiary end; the temple complexes are beneficiaries with constrained exit, since they owed the bakufu compliance and maintained an apparatus they did not control. No explicit overrides are authored: the structural declarations already differentiate the seats, and an override keyed to a power atom would blur agents that share an atom but not a relationship.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is tangled_rope versus snare versus piton. Snare is rejected because a real coordination function is delivered (funerals, festivals, welfare, registration) and the arrangement is not merely cover for collection. Piton is rejected because there are concentrated beneficiaries who profit (the complexes) and because fixing turned out to be cheap rather than prohibitive: the separation was accomplished by decree. What remains is tangled_rope: genuine coordination and asymmetric extraction through one structure, held by active enforcement. The receipt surface records the complex as the gain capturer and the fixing cost as cheap for the state that could fix it (prohibitive for the households, who had no capacity to fix anything) â a snare-flavored cell at the payer seats. That divergence between the claimed type and whatever the engine computes per seat is the measurement this story contributes, not an error to reconcile.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_contest,
    'Which reading of the shinbutsu kernel does the evidence support: institutionally tolerated incoherence, a stable functional partition, or a unified cosmological order?',
    'Comparative examination of honji-suijaku mandalas, jingÅ«-ji inventories, ritual manuals, and lay practice records across regions; a reading wins if it explains both elite doctrine and parish practice without treating the others'' evidence as merely nominal.',
    'If the syncretic reading wins, the extraction attributed to ontological cover-story is partly the cost of genuine coordination; if the partition reading wins, the composite was a stable division of labor rather than tolerated incoherence and the separation-ease evidence weakens.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_contest, conceptual, 'This story is one reading (incoherence) of kernel shinbutsu_ontological_commitment; sibling readings are syncretic_reading and partition_reading.').

omega_variable(
    lay_ontology_vs_elite_doctrine,
    'Did lay parishioners hold an integrated ontology of kami and buddhas even if the doctrinal apparatus never stabilized?',
    'Sermon records, popular iconography, pilgrimage itineraries, and village ethnography; test whether lay practice treated kami and buddhas as one order or as separate providers used for different needs.',
    'If lay practice was integrated, the incoherence is a fact about the elite doctrinal layer only, and the arrangement''s effective ontological commitment is higher than this reading''s extractiveness assumes.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(lay_ontology_vs_elite_doctrine, empirical, 'The level at which the claimed incoherence holds.').

omega_variable(
    separation_cause_ontology_vs_coercion,
    'Was the Meiji separation cheap because the kernel was unstable (this reading) or because of political-military coercion and property capture?',
    'Compare the 1868-1874 process in domains where the composite was dense versus thin, and measure organized resistance by the temple establishments; a uniformly cheap separation supports kernel instability, a coercion-driven one supports the alternative.',
    'If coercion explains the collapse, separation ease is not evidence for the incoherence reading, and the Meiji state-building benefit is a fact about state power rather than about the ontology.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(separation_cause_ontology_vs_coercion, empirical, 'Whether the collapse evidences kernel instability or state coercion.').

omega_variable(
    suppression_mechanism_structural_vs_internalized,
    'Was the danka apparatus''s suppression structural (registration and legal compulsion) or internalized (funerary obligation that survives the legal apparatus)?',
    'Post-1874 trajectory of temple affiliation after legal compulsion was removed: if parish affiliation and funeral fees persist at similar levels, the suppression was substantially internalized.',
    'If internalized, effective suppression is higher than the structural measure and the composite''s extraction persists after its formal collapse.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_structural_vs_internalized, empirical, 'Structural versus internalized suppression in the temple-parish relation.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(shinbutsu_ontological_commitment__incoherence_reading, 0, 268).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(shin_tr_t0, shinbutsu_ontological_commitment__incoherence_reading, theater_ratio, 0, 0.28).
narrative_ontology:measurement(shin_tr_t40, shinbutsu_ontological_commitment__incoherence_reading, theater_ratio, 40, 0.32).
narrative_ontology:measurement(shin_tr_t80, shinbutsu_ontological_commitment__incoherence_reading, theater_ratio, 80, 0.36).
narrative_ontology:measurement(shin_tr_t120, shinbutsu_ontological_commitment__incoherence_reading, theater_ratio, 120, 0.4).
narrative_ontology:measurement(shin_tr_t160, shinbutsu_ontological_commitment__incoherence_reading, theater_ratio, 160, 0.44).
narrative_ontology:measurement(shin_tr_t200, shinbutsu_ontological_commitment__incoherence_reading, theater_ratio, 200, 0.48).
narrative_ontology:measurement(shin_tr_t240, shinbutsu_ontological_commitment__incoherence_reading, theater_ratio, 240, 0.52).
narrative_ontology:measurement(shin_tr_t268, shinbutsu_ontological_commitment__incoherence_reading, theater_ratio, 268, 0.55).

% Extraction over time
narrative_ontology:measurement(shin_be_t0, shinbutsu_ontological_commitment__incoherence_reading, base_extractiveness, 0, 0.44).
narrative_ontology:measurement(shin_be_t40, shinbutsu_ontological_commitment__incoherence_reading, base_extractiveness, 40, 0.5).
narrative_ontology:measurement(shin_be_t80, shinbutsu_ontological_commitment__incoherence_reading, base_extractiveness, 80, 0.56).
narrative_ontology:measurement(shin_be_t120, shinbutsu_ontological_commitment__incoherence_reading, base_extractiveness, 120, 0.6).
narrative_ontology:measurement(shin_be_t160, shinbutsu_ontological_commitment__incoherence_reading, base_extractiveness, 160, 0.62).
narrative_ontology:measurement(shin_be_t200, shinbutsu_ontological_commitment__incoherence_reading, base_extractiveness, 200, 0.65).
narrative_ontology:measurement(shin_be_t240, shinbutsu_ontological_commitment__incoherence_reading, base_extractiveness, 240, 0.67).
narrative_ontology:measurement(shin_be_t268, shinbutsu_ontological_commitment__incoherence_reading, base_extractiveness, 268, 0.7).

% Suppression requirement over time
narrative_ontology:measurement(shin_su_t0, shinbutsu_ontological_commitment__incoherence_reading, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(shin_su_t40, shinbutsu_ontological_commitment__incoherence_reading, suppression_requirement, 40, 0.38).
narrative_ontology:measurement(shin_su_t80, shinbutsu_ontological_commitment__incoherence_reading, suppression_requirement, 80, 0.44).
narrative_ontology:measurement(shin_su_t120, shinbutsu_ontological_commitment__incoherence_reading, suppression_requirement, 120, 0.48).
narrative_ontology:measurement(shin_su_t160, shinbutsu_ontological_commitment__incoherence_reading, suppression_requirement, 160, 0.52).
narrative_ontology:measurement(shin_su_t200, shinbutsu_ontological_commitment__incoherence_reading, suppression_requirement, 200, 0.55).
narrative_ontology:measurement(shin_su_t240, shinbutsu_ontological_commitment__incoherence_reading, suppression_requirement, 240, 0.57).
narrative_ontology:measurement(shin_su_t268, shinbutsu_ontological_commitment__incoherence_reading, suppression_requirement, 268, 0.58).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(shinbutsu_ontological_commitment__incoherence_reading, identity_coordination).
narrative_ontology:affects_constraint(shinbutsu_ontological_commitment__incoherence_reading, shinbutsu_ontological_commitment__syncretic_reading).
narrative_ontology:affects_constraint(shinbutsu_ontological_commitment__incoherence_reading, shinbutsu_ontological_commitment__partition_reading).

% DUAL FORMULATION NOTE:
% Constraint family for kernel shinbutsu_ontological_commitment: three readings of one commitment written as separate Îµ-invariant stories and linked here. This story is the incoherence reading, whose Îµ is high because the composite's ontological justification does no coordinative work on this reading. The syncretic reading would author lower Îµ (the ontology carries the coordination) and the partition reading an intermediate one (a functional division carries it). The family is linked rather than merged because the readings disagree about what the commitment was, not about how to measure one commitment.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
