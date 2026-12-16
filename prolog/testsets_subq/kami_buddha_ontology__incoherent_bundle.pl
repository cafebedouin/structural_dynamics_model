% ============================================================================
% CONSTRAINT STORY: kami_buddha_ontology__incoherent_bundle
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-26
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_kami_buddha_ontology__incoherent_bundle, []).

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
 *   constraint_id: kami_buddha_ontology__incoherent_bundle
 *   human_readable: Shinbutsu-shugo as an Institutionally Sustained Bundle of Contradictory Commitments
 *   domain: religious/philosophical/cultural-historical
 *
 * SUMMARY:
 *   This constraint is the standing arrangement of kami-buddha fusion in
 *   Japan as it operated from the Nara period through the Meiji separation
 *   and after, read as an institutionally sustained bundle rather than as a
 *   single ontology. Shrines and temples shared precincts, clergy, revenue,
 *   and lay constituencies while simultaneously maintaining distinctions of
 *   purity, rank, and function; the same institution could treat a kami as a
 *   buddha's trace in one document and as an independent deity requiring
 *   separate offerings in another. In some domains the arrangement was highly
 *   systematized, with honji-suijaku charters, ritual handbooks, and ranked
 *   deity catalogs; in others it was purely local and ad hoc. It subordinated
 *   kami to buddhas in doctrine and treated them as reciprocal partners in
 *   ritual. Attempts to resolve it in either direction were made repeatedly
 *   and none held: the 1868 separation was the largest, and by the 1880s
 *   household practice had reassembled the bundle.
 *
 * KEY AGENTS:
 *   - - buddhist_monastic_hierarchies: agenda setter (institutional/constrained) - produces the honji-suijaku charters, staffs shrine-temples, collects offerings and estate revenue
 *   - - shrine_temple_complexes: beneficiary (institutional/constrained) - fused jingu-ji institutions that hold land and sell ritual services without setting doctrine
 *   - - shrine_priestly_lineages: primary target (organized/constrained) - ranked below Buddhist clergy at their own shrines, reversed in 1868, reabsorbed after the 1880s
 *   - - lay_households: primary target (moderate/constrained) - registered to both temple and shrine, funding both, keeping both altars
 *   - - imperial_court_patronage: beneficiary (powerful/constrained) - draws legitimacy from kami descent and Buddhist sacral authority without administering either
 *   - - state_apparatus: agenda setter (institutional/arbitrage) - enforced fusion under the Tokugawa and separation under the Meiji with the same machinery
 *   - - kokugaku_shinto_ideologues: excluded (moderate/constrained) - argue the fusion is a corruption; kept out until 1868, partly implemented, partly abandoned
 *   - - mountain_ascetic_practitioners: primary target (moderate/constrained) - perform the most complete fusion and are the most exposed when separation is enforced
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(kami_buddha_ontology__incoherent_bundle, 0.55).
domain_priors:suppression_score(kami_buddha_ontology__incoherent_bundle, 0.6).
domain_priors:theater_ratio(kami_buddha_ontology__incoherent_bundle, 0.55).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(kami_buddha_ontology__incoherent_bundle, extractiveness, 0.55).
narrative_ontology:constraint_metric(kami_buddha_ontology__incoherent_bundle, suppression_requirement, 0.6).
narrative_ontology:constraint_metric(kami_buddha_ontology__incoherent_bundle, theater_ratio, 0.55).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(kami_buddha_ontology__incoherent_bundle, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(kami_buddha_ontology__incoherent_bundle, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(kami_buddha_ontology__incoherent_bundle, tangled_rope).
narrative_ontology:human_readable(kami_buddha_ontology__incoherent_bundle, "Shinbutsu-shugo as an Institutionally Sustained Bundle of Contradictory Commitments").
narrative_ontology:topic_domain(kami_buddha_ontology__incoherent_bundle, "religious/philosophical/cultural-historical").

domain_priors:requires_active_enforcement(kami_buddha_ontology__incoherent_bundle).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(kami_buddha_ontology__incoherent_bundle, 'faca195b-7240-4dac-ab04-090a67c32c8c').
narrative_ontology:cs_kernel_codification('faca195b-7240-4dac-ab04-090a67c32c8c', distributed).
narrative_ontology:cs_authority_grounding('faca195b-7240-4dac-ab04-090a67c32c8c', practice).
narrative_ontology:cs_interpretation_layer_present('faca195b-7240-4dac-ab04-090a67c32c8c').
narrative_ontology:cs_reading_relation('faca195b-7240-4dac-ab04-090a67c32c8c', kami_buddha_ontology__honji_suijaku_monism, coexists_with).
narrative_ontology:cs_reading_relation('faca195b-7240-4dac-ab04-090a67c32c8c', kami_buddha_ontology__domain_partition, influences).
narrative_ontology:cs_axiom('faca195b-7240-4dac-ab04-090a67c32c8c', foundational, no_single_kami_buddha_ontology).
narrative_ontology:cs_axiom_status(no_single_kami_buddha_ontology, holdable).
narrative_ontology:cs_axiom_grounding('faca195b-7240-4dac-ab04-090a67c32c8c', no_single_kami_buddha_ontology, empirically_contingent).
narrative_ontology:cs_axiom('faca195b-7240-4dac-ab04-090a67c32c8c', foundational, ritual_efficacy_outweighs_doctrinal_consistency).
narrative_ontology:cs_axiom_status(ritual_efficacy_outweighs_doctrinal_consistency, holdable).
narrative_ontology:cs_axiom_grounding('faca195b-7240-4dac-ab04-090a67c32c8c', ritual_efficacy_outweighs_doctrinal_consistency, instrumental).
narrative_ontology:cs_reference_frame('faca195b-7240-4dac-ab04-090a67c32c8c', institutionally_sustained_bundle).
narrative_ontology:cs_drift_state('faca195b-7240-4dac-ab04-090a67c32c8c', post_meiji_state_shinto, gap(repudiation_pressure, substantial, true)).
narrative_ontology:cs_created_at('faca195b-7240-4dac-ab04-090a67c32c8c', '').
narrative_ontology:cs_kernel_id(kami_buddha_ontology__incoherent_bundle, kami_buddha_ontology).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(kami_buddha_ontology__incoherent_bundle, buddhist_monastic_hierarchies).
narrative_ontology:constraint_beneficiary(kami_buddha_ontology__incoherent_bundle, shrine_temple_complexes).
narrative_ontology:constraint_beneficiary(kami_buddha_ontology__incoherent_bundle, imperial_court_patronage).
narrative_ontology:constraint_victim(kami_buddha_ontology__incoherent_bundle, shrine_priestly_lineages).
narrative_ontology:constraint_victim(kami_buddha_ontology__incoherent_bundle, lay_households).
narrative_ontology:constraint_victim(kami_buddha_ontology__incoherent_bundle, mountain_ascetic_practitioners).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Scholar-monks of the Tendai, Shingon, Kegon, and later Zen and Pure Land lineages who staff the shrine-temples, draft the charters assigning each kami a Buddhist original ground, administer precepts and ordination to shrine clergy, and collect offerings and estate revenue. They set what counts as correct doctrine about the kami. Their position depends on the fused arrangement continuing: full separation would strip them of shrine property and ritual jurisdiction, while full absorption would dissolve the distinctions that let them claim superior rank. Exit is constrained because leaving means forfeiting office, patrons, and the only institutional field in which their training has value.
narrative_ontology:constraint_stakeholder(kami_buddha_ontology__incoherent_bundle, buddhist_monastic_hierarchies, agenda_setter,
    institutional, generational, constrained, national).

% The jingu-ji and miyadera institutions that house a shrine and a temple in one precinct, holding land, receiving donations, and selling ritual services such as funerals, healing, exorcism, and kami pacification. They do not produce doctrine; they collect whatever doctrinal settlement is current and perform both Shinto and Buddhist rites from the same buildings. Their survival depends on keeping both identities funded at once, which makes them the seat with the clearest interest in never resolving the contradiction.
narrative_ontology:constraint_stakeholder(kami_buddha_ontology__incoherent_bundle, shrine_temple_complexes, beneficiary,
    institutional, generational, constrained, national).

% Hereditary shrine families, Nakatomi, Yoshida, and provincial lineages, that hold shrine office but through the medieval and early modern periods rank below Buddhist clergy at their own shrines, must receive Buddhist precepts, and see monastic overseers control shrine revenue. They campaign for autonomy across centuries. In 1868 the Meiji separation briefly reverses their position and makes them salaried agents of a Shinto-led state, and the 1880s reabsorption of Buddhist funeral practice undoes much of that reversal. They carry the doctrinal inconsistency as an occupational condition rather than a theoretical one.
narrative_ontology:constraint_stakeholder(kami_buddha_ontology__incoherent_bundle, shrine_priestly_lineages, payer,
    organized, generational, constrained, national).

% Village households registered to a temple through the danka and terauke systems and to a shrine as ujiko. They fund both sides: funeral and memorial fees to the temple, festival dues and labor to the shrine. In return they receive rites for death, birth, illness, and protection. They keep a Buddhist altar and a Shinto shelf in the same house, and registration rules make any change of affiliation a legal act rather than a religious choice, so their exit is constrained by administration rather than belief.
narrative_ontology:constraint_stakeholder(kami_buddha_ontology__incoherent_bundle, lay_households, payer,
    moderate, biographical, constrained, local).

% The court and aristocratic houses that draw legitimacy from kami descent claims and from Buddhist sacral authority at the same time. They donate estates and sponsor rituals, and they collect legitimacy without administering the doctrinal apparatus. Different reigns favor different settlements, from honji-suijaku patronage to Ise-centered purity, and the court follows political need rather than doctrinal commitment.
narrative_ontology:constraint_stakeholder(kami_buddha_ontology__incoherent_bundle, imperial_court_patronage, beneficiary,
    powerful, generational, constrained, national).

% The Tokugawa shogunate and then the Meiji state, using the religious apparatus for civil administration. The shogunate requires parish registration at Buddhist temples, making the fused institution the state's population ledger. The Meiji state reverses the order in 1868, ordering Buddhist elements stripped from shrines, then pulls back within a few years as the disruption proves unmanageable, settling on a Shinto-led public order with Buddhist funerals tolerated. The same bureaucratic machinery executes opposite orders, and the bundle survives both.
narrative_ontology:constraint_stakeholder(kami_buddha_ontology__incoherent_bundle, state_apparatus, agenda_setter,
    institutional, generational, arbitrage, national).

% Ise Shinto priests, Yoshida Shinto systematizers, and later kokugaku scholars such as Norinaga and Atsutane who argue that the kami are prior to and independent of the buddhas, that fusion corrupts the native way, and that death pollution is a real condition rather than a Buddhist service domain. They are kept out of the doctrinal settlement for centuries and enter state power only after 1868, when their program is implemented and then partly abandoned. They would say the bundle is not a kernel at all but a corruption with an institutional alibi.
narrative_ontology:constraint_stakeholder(kami_buddha_ontology__incoherent_bundle, kokugaku_shinto_ideologues, excluded,
    moderate, generational, constrained, national).

% Shugendo practitioners and yamabushi who perform the most complete fusion ritually: Buddhist sutras addressed to kami, Shinto purification applied to buddhas, mountain retreats that treat the two as one working path. They earn patronage from villages and elites and are the most exposed when separation is enforced, because the Meiji state forces them to declare a single affiliation and many lose their livelihood. They meet the contradiction practically rather than theoretically.
narrative_ontology:constraint_stakeholder(kami_buddha_ontology__incoherent_bundle, mountain_ascetic_practitioners, payer,
    moderate, biographical, constrained, regional).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(kami_buddha_ontology__incoherent_bundle, shrine_temple_complexes).
narrative_ontology:fixing_cost_class(kami_buddha_ontology__incoherent_bundle, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a single ritual infrastructure that handles death, pollution, purification, calendrical festival, healing, and political sacralization for communities that would otherwise need two institutions with incompatible ontologies; it lets the same precinct, the same clergy, and the same household serve kami and buddhas without having to decide which one is real.
% TRANSFER_FUNCTION: Moves offerings, land, labor, ritual fees, and precept-authority from lay households and shrine lineages toward fused shrine-temple complexes and monastic hierarchies; after 1868 it moves parish registration and funeral revenue from Buddhist institutions toward the Shinto-led state, then partly back again as Buddhist funerals are re-licensed in the 1880s.
% ABSENT_VOICES: Kokugaku and Ise Shinto purists, kept out of the doctrinal settlement until the Meiji period; Buddhist parishioners who lost temples in the haibutsu kishaku without a hearing; and the kami themselves, who cannot testify about whether they are buddhas. The decisive excluded voice is the coherence-seeker: the party who wants the contradiction resolved is the one with no institutional seat.
% DISAPPEARANCE_RATIONALE: If the fused arrangement vanished overnight, funeral practice, parish registration, festival calendars, and household altars would all reorganize. The Meiji attempt is a partial natural experiment showing exactly that, and showing the reorganization to be painful and incomplete: households would have to choose one tradition for death rites, the dual altar practice would collapse into one, and the institutional revenue of both shrines and temples would have to be rebuilt from something else.
% FOUNDING_PROBLEM: How to integrate local kami cults, which held land, ancestry, and community legitimacy, into a Buddhist institutional and cosmological order without abolishing them and without conceding that the buddhas were subordinate; the practical form of the question was who performs which rite and who collects which revenue.
% FOUNDING_PROBLEM_CORROBORATION: Buddhist scholastic sources attest an accommodation problem; kokugaku and Ise Shinto writers attest it as a corruption to be undone; Meiji state documents attest the fusion as an obstacle to national ritual unity; and post-war religious studies scholarship, outside the benefiting institutions, attests that household practice still keeps both altars. No single party's account of whether the problem is solved is corroborated by the others.
narrative_ontology:disappearance_verdict(kami_buddha_ontology__incoherent_bundle, world_rearranges).
narrative_ontology:founding_problem_status(kami_buddha_ontology__incoherent_bundle, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(kami_buddha_ontology__incoherent_bundle, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(kami_buddha_ontology__incoherent_bundle, 'none', 1).
narrative_ontology:epsilon_provenance(kami_buddha_ontology__incoherent_bundle, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(kami_buddha_ontology__incoherent_bundle_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(kami_buddha_ontology__incoherent_bundle, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(kami_buddha_ontology__incoherent_bundle_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The interval indexes years from c. 700 CE (t=0) to 1900 CE (t=1200), and all three metrics are authored on one shared grid so no metric is silently carried forward from a later value to an earlier point. Extractiveness is 0.55 rather than near 1.0 because the arrangement delivers real ritual services, death rites, purification, festival, and healing, that households use and would miss; it is well above zero because the revenue and authority it moves are disproportionate to those services and are enforced rather than chosen. Suppression is 0.60: enforcement is real, through parish registration, monastic jurisdiction over shrine clergy, and the 1868 stripping orders and haibutsu kishaku that destroyed temples, but it is never total and the suppressed parties are themselves institutions with resources. Theater is 0.55: much of the doctrinal labor consists of repeating charters and ritual forms whose content is mutually inconsistent and which almost no participant expects to resolve. Accessibility collapse is 0.45 and resistance 0.60 because alternatives existed, Zen, Pure Land, Ise Shinto, kokugaku, briefly Christianity, and several movements defined themselves against the bundle, yet none displaced it. The series show consolidation to 800, medieval elaboration with rising extraction, Edo enforcement peaking near t=1000, the 1868 rupture with a suppression spike, a theater collapse into open conflict and an extraction dip, and the post-1880s reassembly that returns all three metrics to their base values by 1900.
 *
 * PERSPECTIVAL GAP:
 *   The seats diverge structurally, and the engine should compute that divergence from the declarations rather than from this prose. From the monastic seat the arrangement is a pastoral and scholarly synthesis: one cleric performs both rites and experiences no contradiction, only a division of labor. From the shrine lineage seat the same arrangement is a rank order in which they are juniors in their own shrines, and that reading of it as extraction is invisible from the monastic seat. From the lay household seat the contradiction never appears as one because rites are used situationally: the temple handles death, the shrine handles festival, and the same person may ask a buddha for healing and a kami for harvest in the same week. From the state seat the arrangement is an instrument that can be ordered either way. From the excluded ideologue seat it is a corruption that only a political rupture could cure, and the rupture largely failed to cure it. Same constraint, four incompatible descriptions, each accurate from its own position.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are the seats that collect without bearing the arrangement's main costs: monastic hierarchies (authority, revenue, jurisdiction), the shrine-temple complexes (material receipts), and court patronage (legitimacy). They should derive low directionality and be subsidized by the constraint. Victims are the seats that pay: shrine priestly lineages (subordination at their own shrines), lay households (fees, dues, labor, administrative constraint), and mountain ascetics (livelihood destroyed when a single affiliation is forced). They should derive high directionality. The state apparatus is neither: it is an agenda setter with arbitrage-grade ability to change the rules, and it used that ability in opposite directions within one century, so it sits near the beneficiary end. The excluded ideologues bear the cost of exclusion without being in the beneficiary set. Suppression is not scaled by scope in the engine; only extractiveness is, and the scope of this constraint is national or wider for every institutional seat, which modestly amplifies measured extraction for the target seats.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is between pure extraction and pure coordination, and the bundle reading refuses both. A snare reading would say the doctrinal cover is false and the extraction is the whole function; that misdescribes a system whose funeral, festival, and healing services are actually used and whose disappearance would force real reorganization. A rope reading would say the arrangement is coordination with incidental hierarchy; that misdescribes a structure enforced by registration law, monastic jurisdiction, and state violence, with revenue concentrated in seats that bear none of its doctrinal costs. Tangled rope is the honest middle: coordination and extraction run through the same institution. The piton alternative is kept as an omega rather than asserted, because it turns on whether contemporary households still use both sides functionally or only symbolically; if utilization collapses, theater rises and the piton account wins. The founding-problem status is authored contested, and with disappearance_verdict world_rearranges that produces no zombie flag: the arrangement's original doctrinal mandate is disputed, but its live ritual functions keep it from being a mere relic of a dead problem.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_underdetermination,
    'Does the historical record select one reading of the kami-buddha kernel, or do monist, partition, and bundle readings each fit the same evidence?',
    'Comparative source analysis: whether any single-ontology reading predicts the observed combination of honji-suijaku charters, ritual separation rules, and household practice better than the bundle hypothesis.',
    'If a single ontology fits better, the claimed incoherence is an artifact of the analyst''s demand for consistency and the constraint sits closer to rope with lower extraction; if the bundle fits better, the institutional-sustenance account holds.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_underdetermination, conceptual, 'Whether the readings of the kernel are empirically distinguishable.').

omega_variable(
    implicit_practical_ontology,
    'Is there an implicit coherent ontology in practice that only appears contradictory when judged by doctrinal standards?',
    'Ethnography and semantic analysis of practitioners'' own categories: do lay actors experience kami and buddhas as distinct, identical, or context-dependent without contradiction?',
    'If practitioners hold a coherent situational ontology, the extraction attributable to incoherence drops and the theater ratio is lower than authored; if not, the incoherence cost is real.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(implicit_practical_ontology, empirical, 'Whether incoherence is doctrinal-only or practical as well.').

omega_variable(
    separation_motive,
    'Was the Meiji separation a genuine attempt to resolve the bundle or a transfer of institutional power from Buddhist to Shinto and state seats?',
    'Comparison of land and revenue transfers before and after 1868 with the stated doctrinal aims, plus the timing of the 1870s rollback.',
    'If it was a power transfer, the claim that separation attempts fail is weak evidence for institutional sustainability; if it was sincere, the failure is strong evidence that the bundle cannot be resolved by decree.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(separation_motive, empirical, 'What the 1868 separation was actually for.').

omega_variable(
    piton_or_functional,
    'Has the fused institution''s function atrophied into theater, or does practical efficacy still sustain it?',
    'Measure continued functional use of both shrine and temple services by households where exit is cheap, such as contemporary urban Japan.',
    'If use collapses to symbolism, the constraint is a piton rather than a functioning hybrid; if households still use both functionally, the coordination claim holds.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(piton_or_functional, empirical, 'Whether the bundle is still used or merely maintained.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(kami_buddha_ontology__incoherent_bundle, 0, 1200).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(kami_tr_t0, kami_buddha_ontology__incoherent_bundle, theater_ratio, 0, 0.2).
narrative_ontology:measurement(kami_tr_t200, kami_buddha_ontology__incoherent_bundle, theater_ratio, 200, 0.3).
narrative_ontology:measurement(kami_tr_t400, kami_buddha_ontology__incoherent_bundle, theater_ratio, 400, 0.4).
narrative_ontology:measurement(kami_tr_t600, kami_buddha_ontology__incoherent_bundle, theater_ratio, 600, 0.48).
narrative_ontology:measurement(kami_tr_t800, kami_buddha_ontology__incoherent_bundle, theater_ratio, 800, 0.55).
narrative_ontology:measurement(kami_tr_t1000, kami_buddha_ontology__incoherent_bundle, theater_ratio, 1000, 0.62).
narrative_ontology:measurement(kami_tr_t1168, kami_buddha_ontology__incoherent_bundle, theater_ratio, 1168, 0.38).
narrative_ontology:measurement(kami_tr_t1200, kami_buddha_ontology__incoherent_bundle, theater_ratio, 1200, 0.55).

% Extraction over time
narrative_ontology:measurement(kami_be_t0, kami_buddha_ontology__incoherent_bundle, base_extractiveness, 0, 0.35).
narrative_ontology:measurement(kami_be_t200, kami_buddha_ontology__incoherent_bundle, base_extractiveness, 200, 0.44).
narrative_ontology:measurement(kami_be_t400, kami_buddha_ontology__incoherent_bundle, base_extractiveness, 400, 0.5).
narrative_ontology:measurement(kami_be_t600, kami_buddha_ontology__incoherent_bundle, base_extractiveness, 600, 0.55).
narrative_ontology:measurement(kami_be_t800, kami_buddha_ontology__incoherent_bundle, base_extractiveness, 800, 0.58).
narrative_ontology:measurement(kami_be_t1000, kami_buddha_ontology__incoherent_bundle, base_extractiveness, 1000, 0.66).
narrative_ontology:measurement(kami_be_t1168, kami_buddha_ontology__incoherent_bundle, base_extractiveness, 1168, 0.5).
narrative_ontology:measurement(kami_be_t1200, kami_buddha_ontology__incoherent_bundle, base_extractiveness, 1200, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(kami_su_t0, kami_buddha_ontology__incoherent_bundle, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(kami_su_t200, kami_buddha_ontology__incoherent_bundle, suppression_requirement, 200, 0.38).
narrative_ontology:measurement(kami_su_t400, kami_buddha_ontology__incoherent_bundle, suppression_requirement, 400, 0.45).
narrative_ontology:measurement(kami_su_t600, kami_buddha_ontology__incoherent_bundle, suppression_requirement, 600, 0.5).
narrative_ontology:measurement(kami_su_t800, kami_buddha_ontology__incoherent_bundle, suppression_requirement, 800, 0.55).
narrative_ontology:measurement(kami_su_t1000, kami_buddha_ontology__incoherent_bundle, suppression_requirement, 1000, 0.7).
narrative_ontology:measurement(kami_su_t1168, kami_buddha_ontology__incoherent_bundle, suppression_requirement, 1168, 0.88).
narrative_ontology:measurement(kami_su_t1200, kami_buddha_ontology__incoherent_bundle, suppression_requirement, 1200, 0.6).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(kami_buddha_ontology__incoherent_bundle, identity_coordination).
narrative_ontology:affects_constraint(kami_buddha_ontology__incoherent_bundle, kami_buddha_ontology__honji_suijaku_monism).
narrative_ontology:affects_constraint(kami_buddha_ontology__incoherent_bundle, kami_buddha_ontology__domain_partition).

% DUAL FORMULATION NOTE:
% This constraint is the incoherent_bundle reading of the kami_buddha_ontology kernel; its siblings are honji_suijaku_monism and domain_partition, whose reading ids appear here expanded to constraint ids by the kernel__reading convention. The three stories share a kernel but not an epsilon: on this reading the standing arrangement's extraction includes the cost of maintaining contradictory commitments, which is lower for the monist reading (one ontology, less institutional strain) and differently distributed than under the partition reading's account of a clean division of labor. They are linked rather than merged because a single story would have to average incompatible epsilon values.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
