% ============================================================================
% CONSTRAINT STORY: shinbutsu_ontological_substrate__domain_partition_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_shinbutsu_ontological_substrate__domain_partition_reading, []).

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
 *   constraint_id: shinbutsu_ontological_substrate__domain_partition_reading
 *   human_readable: Kami-Buddha Domain Partition: Functional Coexistence of This-Worldly and Postmortem Ritual Regimes
 *   domain: religious/historical
 *
 * SUMMARY:
 *   The constraint is the standing pre-modern Japanese arrangement in which
 *   kami sites and Buddhist institutions jointly served a single community,
 *   read here through the domain-partition lens: kami govern this-worldly
 *   matters (harvest, purification, protection, illness) and buddhas govern
 *   postmortem and soteriological ones (funerals, memorials, karma), and
 *   their coexistence is a division of ritual labor rather than an
 *   ontological claim that the kami are buddhas. Epsilon is authored for that
 *   standing arrangement, not for the reading's own preferred settlement:
 *   households were registered at temples, paid dues and funerary fees,
 *   obtained shrine ranks through hereditary houses, and also relied on the
 *   local shrine for festivals. The interval runs 1700-2000 on a shared
 *   seven-point grid, covering the late combinatory order, the 1868-70
 *   separation and haibutsu kishaku, the State Shinto settlement, and the
 *   postwar reconstitution of dual affiliation. This is one reading of the
 *   shinbutsu_ontological_substrate kernel; the reading's identity is
 *   recorded in kernel_context and in an omega, not in the epsilons, whose
 *   referent is the same standing arrangement for every reading even when the
 *   readings assess it differently.
 *
 * KEY AGENTS:
 *   - buddhist_monastic_establishments: primary institutional administrator and collector (institutional/constrained) - runs the combinatory system, holds the funerary economy
 *   - yoshida_shirakawa_rank_houses: secondary beneficiary (organized/constrained) - licenses shrines, draws rank fees
 *   - imperial_ritual_court: agenda setter (institutional/constrained) - legitimated through both regimes, becomes the agent of separation after 1868
 *   - danka_households: primary target (powerless/trapped) - pays dues and fees, receives ritual services at both ends of life
 *   - lower_shrine_priests: secondary target (moderate/constrained) - serves under temple administrators and rank houses
 *   - nativist_kokugaku_scholars: excluded critic (moderate/mobile) - argues for separation, later enters policy
 *   - meiji_state_reformers: agenda setter after 1868 (institutional/mobile) - enforces separation
 *   - modern_historians_of_japanese_religion: analytical observer (analytical/analytical) - reads the record from outside
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(shinbutsu_ontological_substrate__domain_partition_reading, 0.5).
domain_priors:suppression_score(shinbutsu_ontological_substrate__domain_partition_reading, 0.4).
domain_priors:theater_ratio(shinbutsu_ontological_substrate__domain_partition_reading, 0.38).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(shinbutsu_ontological_substrate__domain_partition_reading, extractiveness, 0.5).
narrative_ontology:constraint_metric(shinbutsu_ontological_substrate__domain_partition_reading, suppression_requirement, 0.4).
narrative_ontology:constraint_metric(shinbutsu_ontological_substrate__domain_partition_reading, theater_ratio, 0.38).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(shinbutsu_ontological_substrate__domain_partition_reading, accessibility_collapse, 0.42).
narrative_ontology:constraint_metric(shinbutsu_ontological_substrate__domain_partition_reading, resistance, 0.35).

% --- Constraint claim ---
narrative_ontology:constraint_claim(shinbutsu_ontological_substrate__domain_partition_reading, tangled_rope).
narrative_ontology:human_readable(shinbutsu_ontological_substrate__domain_partition_reading, "Kami-Buddha Domain Partition: Functional Coexistence of This-Worldly and Postmortem Ritual Regimes").
narrative_ontology:topic_domain(shinbutsu_ontological_substrate__domain_partition_reading, "religious/historical").

domain_priors:requires_active_enforcement(shinbutsu_ontological_substrate__domain_partition_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(shinbutsu_ontological_substrate__domain_partition_reading, '5444698a-1ec6-4aa8-90c9-a51503af7049').
narrative_ontology:cs_kernel_codification('5444698a-1ec6-4aa8-90c9-a51503af7049', distributed).
narrative_ontology:cs_authority_grounding('5444698a-1ec6-4aa8-90c9-a51503af7049', practice).
narrative_ontology:cs_interpretation_layer_present('5444698a-1ec6-4aa8-90c9-a51503af7049').
narrative_ontology:cs_reading_relation('5444698a-1ec6-4aa8-90c9-a51503af7049', shinbutsu_ontological_substrate__syncretic_fusion_reading, forecloses).
narrative_ontology:cs_reading_relation('5444698a-1ec6-4aa8-90c9-a51503af7049', shinbutsu_ontological_substrate__incoherent_bundle_reading, coexists_with).
narrative_ontology:cs_axiom('5444698a-1ec6-4aa8-90c9-a51503af7049', foundational, ritual_domain_complementarity).
narrative_ontology:cs_axiom_status(ritual_domain_complementarity, holdable).
narrative_ontology:cs_axiom_grounding('5444698a-1ec6-4aa8-90c9-a51503af7049', ritual_domain_complementarity, empirically_contingent).
narrative_ontology:cs_axiom('5444698a-1ec6-4aa8-90c9-a51503af7049', secondary, institutional_separability_of_domains).
narrative_ontology:cs_axiom_status(institutional_separability_of_domains, holdable).
narrative_ontology:cs_axiom_grounding('5444698a-1ec6-4aa8-90c9-a51503af7049', institutional_separability_of_domains, instrumental).
narrative_ontology:cs_reference_frame('5444698a-1ec6-4aa8-90c9-a51503af7049', pragmatic_ritual_complementarity).
narrative_ontology:cs_drift_state('5444698a-1ec6-4aa8-90c9-a51503af7049', meiji_administrative_separation, gap(repudiation_pressure, substantial, true)).
narrative_ontology:cs_created_at('5444698a-1ec6-4aa8-90c9-a51503af7049', '').
narrative_ontology:cs_kernel_id(shinbutsu_ontological_substrate__domain_partition_reading, shinbutsu_ontological_substrate).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(shinbutsu_ontological_substrate__domain_partition_reading, buddhist_monastic_establishments).
narrative_ontology:constraint_beneficiary(shinbutsu_ontological_substrate__domain_partition_reading, yoshida_shirakawa_rank_houses).
narrative_ontology:constraint_victim(shinbutsu_ontological_substrate__domain_partition_reading, danka_households).
narrative_ontology:constraint_victim(shinbutsu_ontological_substrate__domain_partition_reading, lower_shrine_priests).
narrative_ontology:constraint_vindicates(shinbutsu_ontological_substrate__domain_partition_reading, dual_ritual_affiliation_norm).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Operate the temple complexes that administer most local ritual life: they staff funerals and memorial services, register households as parishioners, hold estate and donation income, and in many places appoint the priests who serve at kami shrines. The honji suijaku scheme gives their ritual expertise a doctrinal place, but their everyday authority rests on controlling the funerary cycle and the registers of the parish.
narrative_ontology:constraint_stakeholder(shinbutsu_ontological_substrate__domain_partition_reading, buddhist_monastic_establishments, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(shinbutsu_ontological_substrate__domain_partition_reading, buddhist_monastic_establishments, beneficiary).

% Hold hereditary court rank and license lower shrines, selling ranks and issuing ritual manuals; they sit at the top of the shrine hierarchy and draw fees from every shrine that needs recognition. The combinatory order is useful to them insofar as it leaves a distinct kami ritual domain for them to administer.
narrative_ontology:constraint_stakeholder(shinbutsu_ontological_substrate__domain_partition_reading, yoshida_shirakawa_rank_houses, beneficiary,
    organized, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(shinbutsu_ontological_substrate__domain_partition_reading, yoshida_shirakawa_rank_houses, agenda_setter).

% Performs the calendrical rites and dispatches envoys to the major shrines while imperial funerals and memorials are conducted by Buddhist clergy; its legitimacy is expressed through both regimes at once. In 1868-70 it reconstitutes itself as the agent of separation and then as the center of a shrine-based national cult.
narrative_ontology:constraint_stakeholder(shinbutsu_ontological_substrate__domain_partition_reading, imperial_ritual_court, agenda_setter,
    institutional, generational, constrained, national).

% Register with a temple for funerals and graves, pay dues and fees, and also patronize the local shrine for festivals, purification, harvest, and illness. They ordinarily do not treat the two as competing claims about the nature of the gods; they go where the service is. Exit is limited because parish registration and grave ties follow them, though switching temples is possible in some circumstances.
narrative_ontology:constraint_stakeholder(shinbutsu_ontological_substrate__domain_partition_reading, danka_households, payer,
    powerless, biographical, trapped, local).

% Perform local rites with thin income, dependent on rank houses for recognition and often subordinate to a temple administrator appointed over their shrine. After 1868 many are dismissed, reclassified, or forced to choose between Buddhist and kami identities, and their income is reorganized under the new shrine system.
narrative_ontology:constraint_stakeholder(shinbutsu_ontological_substrate__domain_partition_reading, lower_shrine_priests, payer,
    moderate, biographical, constrained, local).

% Read classical texts and argue that the kami have been subordinated to imported buddhas and that Japanese practice has been corrupted by an alien ritual order. In the Edo period they have no policy voice; after 1860 their arguments are adopted by reformers. Their objection is to subordination and contamination, not to a division of functions as such.
narrative_ontology:constraint_stakeholder(shinbutsu_ontological_substrate__domain_partition_reading, nativist_kokugaku_scholars, excluded,
    moderate, generational, mobile, national).

% Issue the 1868 separation orders, confiscate temple property, force clergy to choose, and build a shrine-centered national ritual order and later a constitutional State Shinto. They need the ritual economy to keep working even as they sever it, and they must manage the violence their orders release.
narrative_ontology:constraint_stakeholder(shinbutsu_ontological_substrate__domain_partition_reading, meiji_state_reformers, agenda_setter,
    institutional, generational, mobile, national).

% Work from shrine-temple documents, doctrinal texts, and postwar field data; they dispute whether Shinto and Buddhism were ever separate things before 1868, whether honji suijaku was metaphysics or administration, and whether postwar dual affiliation is stable coordination or the continued hold of Buddhist temples over funerals. They neither collect nor pay within the constraint.
narrative_ontology:constraint_stakeholder(shinbutsu_ontological_substrate__domain_partition_reading, modern_historians_of_japanese_religion, observer,
    analytical, biographical, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(shinbutsu_ontological_substrate__domain_partition_reading, buddhist_monastic_establishments).
narrative_ontology:fixing_cost_class(shinbutsu_ontological_substrate__domain_partition_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Gives a single local community a complete ritual repertoire without requiring a unified theology: this-worldly services (purification, harvest, protection, illness) at kami sites and postmortem or soteriological services (funerals, memorials, karma) through Buddhist clergy. It coordinates calendrical labor, parish membership, and the transmission of ritual expertise.
% TRANSFER_FUNCTION: Moves money, rice, labor, and land from households to temple and shrine institutions (parish dues, funerary fees, rank payments, estate rents) and moves ritual service, social membership, and legitimacy back to households and to the court and warrior authorities. It also transfers authority over the dead from the household to the clergy.
% ABSENT_VOICES: Households had little effective say over the terms; outcaste funerary specialists who handled corpses and burial grounds were excluded outright; women were barred from many sites and from clerical office; and nativist critics were kept out of policy until 1868. The excluded seats would have objected to compulsory parish registration and to the funerary monopoly, not to the coexistence of kami and buddhas as such.
% DISAPPEARANCE_RATIONALE: The 1868-70 separation is the closest available natural experiment: when the combinatory order was severed, property was confiscated, thousands of images and texts were destroyed, clerics were forcibly laicized, and the state had to construct a new shrine system, while households' ritual needs re-formed into the familiar division of shrine festivals and Buddhist funerals. That the administrative separation was comparatively cheap at the level of belief while the institutional rearrangement was costly is what the domain-partition reading predicts.
% FOUNDING_PROBLEM: How to run a ritual economy for a community with two irreducible needs: this-worldly welfare (harvest, health, purification, community protection) and postmortem handling (funerals, memorials, karma). The combinatory order inherited from the ritsuryo system and expanded by temple-shrine complexes was the standing solution, backed by state registration.
% FOUNDING_PROBLEM_CORROBORATION: Outside the benefiting clergy, the problem is attested by Jesuit and other missionary observers who reported that Japanese people used kami and buddhas as different services rather than as rival truths; by kokugaku critics who attested the subordination of kami; and by modern historians of Japanese religion working from shrine-temple records. The clergy attest that the founding problem is solved; the critics attest that the combinatory order had become a system of extraction. The parties dispute whether the problem remains live after separation (both ritual needs persist) or was definitively ended in 1868.
narrative_ontology:disappearance_verdict(shinbutsu_ontological_substrate__domain_partition_reading, world_rearranges).
narrative_ontology:founding_problem_status(shinbutsu_ontological_substrate__domain_partition_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(shinbutsu_ontological_substrate__domain_partition_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(shinbutsu_ontological_substrate__domain_partition_reading, 'none', 1).
narrative_ontology:epsilon_provenance(shinbutsu_ontological_substrate__domain_partition_reading, 0.5, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(shinbutsu_ontological_substrate__domain_partition_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(shinbutsu_ontological_substrate__domain_partition_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(shinbutsu_ontological_substrate__domain_partition_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   claimed_type is tangled_rope: the arrangement has a real coordination function (life-cycle ritual, calendrical organization, community membership) and a real asymmetric transfer (compulsory parish dues, funerary fees, rank payments, estate revenues) that required state-backed enforcement to hold. The metrics are authored independently of that claim and describe a moderate operation: extractiveness 0.50 because household payments were substantial but bought services actually delivered; suppression 0.40 because registration and licensing bound households without total coercion, rising to 0.62 around 1868-70 when the state forced clergy and communities to choose sides; theater_ratio 0.38, peaking at 0.45 near the separation as honji suijaku correspondences were maintained after the practical functions had become routine; accessibility_collapse 0.42 because sectarian, nativist, and mountain alternatives existed, though Christian exit was criminalized; resistance 0.35 from kokugaku critics and, in the Meiji decades, from Buddhist defenders. All three tracked metrics are authored at every point of the shared grid (t = 0, 50, 100, 150, 200, 250, 300 = 1700-2000), and suppression_requirement is included because the narrative specifically tracks enforcement capacity: danka registration, then separation enforcement, then postwar deregulation. The series is a plateau with a rupture, not a cycle. boltzmann.coordination_type is identity_coordination because what the arrangement primarily coordinates is membership and ritual belonging (parish registration, shrine affiliation, funerary identity), not the allocation of a resource.
 *
 * PERSPECTIVAL GAP:
 *   The same structure computes differently by seat. From the temple seat the arrangement is a working ritual economy that the clergy maintain and are entitled to. From the rank-house seat it is a hierarchy of licenses. From the household seat it is a compulsory fee relation that nonetheless delivers needed services at both ends of life, so the household experiences the two systems neither as rivals nor as a single truth. From the lower priest's seat it is a double subordination, to the temple administrator and to the rank house. From the Meiji reformer's seat it is contamination to be removed. The engine computes each seat's type from power, exit, and the beneficiary/victim declarations; the authored tangled_rope claim does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   buddhist_monastic_establishments and yoshida_shirakawa_rank_houses are declared beneficiaries: the temple economy received the bulk of household payments and the rank houses received shrine licensing fees, so their d sits near the beneficiary end. danka_households and lower_shrine_priests are declared victims: households were trapped by registration and grave ties, and lower priests were constrained by the licensing hierarchy, so their d sits toward the target end. imperial_ritual_court is declared neither beneficiary nor victim: it was subsidized by the arrangement in the Edo period and became its repudiating administrator after 1868, so its d is closer to symmetric and moves over the interval. nativist_kokugaku_scholars are structurally mobile even though they opposed the arrangement: exit mobility damps chi regardless of the agent's attitude, which is why opposition alone does not make an agent a target. No directionality override is declared because the beneficiary/victim plus exit derivation already distinguishes these seats.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate question is whether the combinatory order still solved the problem it was built for. Classification matters at both ends: reading the arrangement as pure coordination (rope) would make its dues and funerary fees look like voluntary prices; reading it as pure extraction (snare) would make the delivered ritual services look like cover. The tangled_rope claim keeps both - real coordination and real asymmetric transfer through the same structure. The R5 interview is answered contested: the founding problem (serving this-worldly and postmortem needs for one community) is arguably still live, since dual affiliation persists, while the parties dispute whether 1868 ended it or merely relabeled it. With disappearance_verdict world_rearranges and status contested, the mismatch consumer registers no zombie flag. Receipt surface: gain_flow is buddhist_monastic_establishments because the funerary and parish economy is where the surplus demonstrably landed; the shrine side received less and rank-house fees were secondary. fixing_cost is prohibitive: the legal fusion was severed cheaply in 1868-70, but the functional partition reconstituted itself because both ritual domains remained needed, so removing the constraint as such is prohibitive while removing its institutional form was not.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_frame_underdetermination,
    'Is the kami-buddha substrate best read as a functional domain partition, an ontological fusion (honji suijaku as metaphysical truth), or an incoherent institutional bundle?',
    'Comparative evaluation of sibling readings against the same historical record: honji suijaku doctrinal texts, shrine-temple administrative documents, and the ease or difficulty of the 1868-70 separation.',
    'Under the fusion reading the constraint would carry much higher suppression and lower separability; under the bundle reading its coordination function would be judged illusory and its extraction pure. This reading asserts a coherent but non-ontological partition.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_frame_underdetermination, conceptual, 'Committer-axis framing under-determination: this story is one reading of the shinbutsu_ontological_substrate kernel.').

omega_variable(
    ontological_commitment_of_practitioners,
    'Did lay practitioners and local clergy actually hold any ontological commitment about kami-buddha identity, or did they simply use different sites for different needs?',
    'Close reading of honji suijaku mandara, shrine origin legends, sermon literature, and diary records of household ritual practice, compared with modern survey data on dual affiliation.',
    'If practitioners held a strong ontological fusion, the domain-partition reading describes only elite administration and the constraint''s directionality toward households changes (more identity-locked, higher chi). If they held none, the reading is strengthened at the popular level and the fusion reading becomes an elite scholastic artifact.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(ontological_commitment_of_practitioners, empirical, 'Whether the functional partition is the lived relation or only an administrative convenience.').

omega_variable(
    separation_violence_vs_separability,
    'If the two domains were functionally separate and easy to disentangle, why was the 1868-70 separation accompanied by haibutsu kishaku violence and extensive confiscation?',
    'Financial and property records of temple-shrine complexes before and after 1868; analysis of whether the violence targeted ontological confusion or property, privilege, and funerary revenue.',
    'If the violence tracks property and status rather than belief, it supports the partition reading (low ontological entanglement, high material stakes). If it tracks popular attachment to a fused sacred order, it supports the fusion reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(separation_violence_vs_separability, empirical, 'Whether Meiji violence measured entanglement of belief or of property.').

omega_variable(
    post_separation_funerary_capture,
    'Is the persistence of dual affiliation (shrine festivals plus Buddhist funerals) after 1868 evidence that the partition is the stable structure, or that Buddhist funerary extraction simply survived in a new institutional form?',
    'Household expenditure data on funerals and memorial services across the twentieth century; the rise of secular and non-temple funerals and grave-free options.',
    'If dual affiliation is stable and voluntary, the constraint leans rope-like after 1945 with low extraction; if it persists through social compulsion and grave ties, the post-separation arrangement remains extractive and the supposed separation merely relabeled a continuing hold.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(post_separation_funerary_capture, empirical, 'Whether the functional partition is benign coordination or a durable extraction channel.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(shinbutsu_ontological_substrate__domain_partition_reading, 0, 300).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(shin_tr_t0, shinbutsu_ontological_substrate__domain_partition_reading, theater_ratio, 0, 0.28).
narrative_ontology:measurement(shin_tr_t50, shinbutsu_ontological_substrate__domain_partition_reading, theater_ratio, 50, 0.3).
narrative_ontology:measurement(shin_tr_t100, shinbutsu_ontological_substrate__domain_partition_reading, theater_ratio, 100, 0.33).
narrative_ontology:measurement(shin_tr_t150, shinbutsu_ontological_substrate__domain_partition_reading, theater_ratio, 150, 0.36).
narrative_ontology:measurement(shin_tr_t200, shinbutsu_ontological_substrate__domain_partition_reading, theater_ratio, 200, 0.45).
narrative_ontology:measurement(shin_tr_t250, shinbutsu_ontological_substrate__domain_partition_reading, theater_ratio, 250, 0.41).
narrative_ontology:measurement(shin_tr_t300, shinbutsu_ontological_substrate__domain_partition_reading, theater_ratio, 300, 0.38).

% Extraction over time
narrative_ontology:measurement(shin_be_t0, shinbutsu_ontological_substrate__domain_partition_reading, base_extractiveness, 0, 0.4).
narrative_ontology:measurement(shin_be_t50, shinbutsu_ontological_substrate__domain_partition_reading, base_extractiveness, 50, 0.42).
narrative_ontology:measurement(shin_be_t100, shinbutsu_ontological_substrate__domain_partition_reading, base_extractiveness, 100, 0.45).
narrative_ontology:measurement(shin_be_t150, shinbutsu_ontological_substrate__domain_partition_reading, base_extractiveness, 150, 0.48).
narrative_ontology:measurement(shin_be_t200, shinbutsu_ontological_substrate__domain_partition_reading, base_extractiveness, 200, 0.56).
narrative_ontology:measurement(shin_be_t250, shinbutsu_ontological_substrate__domain_partition_reading, base_extractiveness, 250, 0.52).
narrative_ontology:measurement(shin_be_t300, shinbutsu_ontological_substrate__domain_partition_reading, base_extractiveness, 300, 0.5).

% Suppression requirement over time
narrative_ontology:measurement(shin_su_t0, shinbutsu_ontological_substrate__domain_partition_reading, suppression_requirement, 0, 0.4).
narrative_ontology:measurement(shin_su_t50, shinbutsu_ontological_substrate__domain_partition_reading, suppression_requirement, 50, 0.41).
narrative_ontology:measurement(shin_su_t100, shinbutsu_ontological_substrate__domain_partition_reading, suppression_requirement, 100, 0.42).
narrative_ontology:measurement(shin_su_t150, shinbutsu_ontological_substrate__domain_partition_reading, suppression_requirement, 150, 0.45).
narrative_ontology:measurement(shin_su_t200, shinbutsu_ontological_substrate__domain_partition_reading, suppression_requirement, 200, 0.62).
narrative_ontology:measurement(shin_su_t250, shinbutsu_ontological_substrate__domain_partition_reading, suppression_requirement, 250, 0.46).
narrative_ontology:measurement(shin_su_t300, shinbutsu_ontological_substrate__domain_partition_reading, suppression_requirement, 300, 0.4).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(shinbutsu_ontological_substrate__domain_partition_reading, identity_coordination).
narrative_ontology:affects_constraint(shinbutsu_ontological_substrate__domain_partition_reading, shinbutsu_ontological_substrate__syncretic_fusion_reading).
narrative_ontology:affects_constraint(shinbutsu_ontological_substrate__domain_partition_reading, shinbutsu_ontological_substrate__incoherent_bundle_reading).

% DUAL FORMULATION NOTE:
% Constraint family decomposition of the shinbutsu_ontological_substrate kernel. The same historical record (honji suijaku doctrine, shrine-temple administration, the 1868 separation) supports three structurally distinct constraints with different epsilons and different beneficiary/victim structures. Per the epsilon-invariance principle they are authored as separate stories linked here, never as one story with a measurement parameter: the fusion reading sees ontological unity, the bundle reading sees enforced drift, and this reading sees a functional division of ritual domains.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
