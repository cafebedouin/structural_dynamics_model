% ============================================================================
% CONSTRAINT STORY: shinbutsu_coexistence_commitment__incoherent_bundle_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_shinbutsu_coexistence_commitment__incoherent_bundle_reading, []).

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
 *   constraint_id: shinbutsu_coexistence_commitment__incoherent_bundle_reading
 *   human_readable: Shinbutsu-shugo as an ambiguity-maintained bundle (incoherent-bundle reading)
 *   domain: religious_studies/philosophy_of_religion/japanese_history
 *
 * SUMMARY:
 *   This constraint is one reading of the shinbutsu-shugo kernel: how kami
 *   cults and Buddhist institutions were held together in Japan from the
 *   Heian consolidation to the Meiji separation. The incoherent-bundle
 *   reading holds that the arrangement was never a unified ontology.
 *   Incompatible relations were asserted by overlapping institutions and left
 *   unreconciled: kami as deluded beings who needed Buddhist salvation, kami
 *   as local manifestations of buddhas, buddhas as traces of kami in the
 *   medieval reversal, and kami and buddhas as governors of separate
 *   concerns. What held the bundle together was not a shared account of the
 *   divine but administrative allocation of ritual jurisdiction plus a
 *   disciplined refusal to force the categorical question. On this reading
 *   the honji suijaku apparatus is an ambiguity-management technology whose
 *   authority rested on institutional power, and the Meiji separation orders
 *   of 1868 revealed the incoherence by making the question administrative
 *   rather than speculative.
 *
 * KEY AGENTS:
 *   - buddhist_head_temple_establishment: Primary beneficiary and administrator (institutional/constrained) - controls the doctrinal apparatus and the shrine hierarchy, collects dues
 *   - hereditary_shrine_priesthoods: Dual-positioned ritual office-holders (organized/constrained) - administer kami rites under Buddhist superintendence, pay upward, hold inherited status
 *   - parish_households: Primary target (powerless/constrained) - bear dues, labor, and legal registration, receive ritual services
 *   - imperial_court_ritual_authority: Beneficiary and legitimating center (institutional/constrained) - draws on both ritual registers, becomes the seat of reordering in 1868
 *   - kokugaku_purist_scholars: Excluded objectors (moderate/identity_locked) - insist on resolving the question in the kami's favor, gain power at the Restoration
 *   - tokugawa_shogunate_religious_administration: Agenda-setter (institutional/constrained) - administers both sides as one legible apparatus
 *   - meiji_restoration_state: Terminal agenda-setter (institutional/arbitrage) - reorders the arrangement by decree and reassigns land, office, and revenue
 *   - historians_of_japanese_religion: Analytical observer (analytical/analytical) - dispute the coherence of the category itself
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(shinbutsu_coexistence_commitment__incoherent_bundle_reading, 0.65).
domain_priors:suppression_score(shinbutsu_coexistence_commitment__incoherent_bundle_reading, 0.7).
domain_priors:theater_ratio(shinbutsu_coexistence_commitment__incoherent_bundle_reading, 0.48).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(shinbutsu_coexistence_commitment__incoherent_bundle_reading, extractiveness, 0.65).
narrative_ontology:constraint_metric(shinbutsu_coexistence_commitment__incoherent_bundle_reading, suppression_requirement, 0.7).
narrative_ontology:constraint_metric(shinbutsu_coexistence_commitment__incoherent_bundle_reading, theater_ratio, 0.48).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(shinbutsu_coexistence_commitment__incoherent_bundle_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(shinbutsu_coexistence_commitment__incoherent_bundle_reading, resistance, 0.58).

% --- Constraint claim ---
narrative_ontology:constraint_claim(shinbutsu_coexistence_commitment__incoherent_bundle_reading, tangled_rope).
narrative_ontology:human_readable(shinbutsu_coexistence_commitment__incoherent_bundle_reading, "Shinbutsu-shugo as an ambiguity-maintained bundle (incoherent-bundle reading)").
narrative_ontology:topic_domain(shinbutsu_coexistence_commitment__incoherent_bundle_reading, "religious_studies/philosophy_of_religion/japanese_history").

domain_priors:requires_active_enforcement(shinbutsu_coexistence_commitment__incoherent_bundle_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(shinbutsu_coexistence_commitment__incoherent_bundle_reading, '9a80403d-6f3e-4ee4-a02b-b65633b7ffcf').
narrative_ontology:cs_kernel_codification('9a80403d-6f3e-4ee4-a02b-b65633b7ffcf', distributed).
narrative_ontology:cs_authority_grounding('9a80403d-6f3e-4ee4-a02b-b65633b7ffcf', extraction).
narrative_ontology:cs_interpretation_layer_present('9a80403d-6f3e-4ee4-a02b-b65633b7ffcf').
narrative_ontology:cs_reading_relation('9a80403d-6f3e-4ee4-a02b-b65633b7ffcf', shinbutsu_coexistence_commitment__syncretic_fusion_reading, forecloses).
narrative_ontology:cs_reading_relation('9a80403d-6f3e-4ee4-a02b-b65633b7ffcf', shinbutsu_coexistence_commitment__domain_partition_reading, coexists_with).
narrative_ontology:cs_axiom('9a80403d-6f3e-4ee4-a02b-b65633b7ffcf', foundational, categorical_ambiguity_was_structurally_maintained).
narrative_ontology:cs_axiom_status(categorical_ambiguity_was_structurally_maintained, holdable).
narrative_ontology:cs_axiom_grounding('9a80403d-6f3e-4ee4-a02b-b65633b7ffcf', categorical_ambiguity_was_structurally_maintained, empirically_contingent).
narrative_ontology:cs_axiom('9a80403d-6f3e-4ee4-a02b-b65633b7ffcf', secondary, meiji_separation_revealed_rather_than_created_incoherence).
narrative_ontology:cs_axiom_status(meiji_separation_revealed_rather_than_created_incoherence, holdable).
narrative_ontology:cs_axiom_grounding('9a80403d-6f3e-4ee4-a02b-b65633b7ffcf', meiji_separation_revealed_rather_than_created_incoherence, empirically_contingent).
narrative_ontology:cs_reference_frame('9a80403d-6f3e-4ee4-a02b-b65633b7ffcf', uncodified_dual_ritual_order).
narrative_ontology:cs_drift_state('9a80403d-6f3e-4ee4-a02b-b65633b7ffcf', post_meiji_bunri, gap(repudiation_pressure, severe, true)).
narrative_ontology:cs_created_at('9a80403d-6f3e-4ee4-a02b-b65633b7ffcf', '').
narrative_ontology:cs_kernel_id(shinbutsu_coexistence_commitment__incoherent_bundle_reading, shinbutsu_coexistence_commitment).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(shinbutsu_coexistence_commitment__incoherent_bundle_reading, buddhist_head_temple_establishment).
narrative_ontology:constraint_beneficiary(shinbutsu_coexistence_commitment__incoherent_bundle_reading, imperial_court_ritual_authority).
narrative_ontology:constraint_victim(shinbutsu_coexistence_commitment__incoherent_bundle_reading, parish_households).
narrative_ontology:constraint_victim(shinbutsu_coexistence_commitment__incoherent_bundle_reading, hereditary_shrine_priesthoods).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(shinbutsu_coexistence_commitment__incoherent_bundle_reading, hereditary_shrine_priesthoods).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the schemes that place the kami inside a Buddhist cosmos (honji suijaku catalogues, shrine histories, ritual calendars) and, through the head-temple hierarchy, oversees shrine clergy, shrine lands, and appointments. Collects dues and services from parish households and shrine estates, and supplies funerals, memorial rites, and healing in return. Its authority depends on the categorical question staying open: an answer that made the kami simply buddhas would end its jurisdiction over them, and an answer that made them simply separate would end its claim to their estates and offices.
narrative_ontology:constraint_stakeholder(shinbutsu_coexistence_commitment__incoherent_bundle_reading, buddhist_head_temple_establishment, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(shinbutsu_coexistence_commitment__incoherent_bundle_reading, buddhist_head_temple_establishment, beneficiary).

% Inherit ritual office at the shrines but in most periods exercise it under Buddhist superintendence: many were required to take Buddhist precepts, were graded within a Buddhist-dominated hierarchy, and had their appointments reviewed by head temples. They receive ritual income and inherited status and surrender a share of both upward. Their bind is that insisting on the kami's independent standing would strip the legitimation their offices rest on, while accepting subordination keeps them junior in their own sanctuaries.
narrative_ontology:constraint_stakeholder(shinbutsu_coexistence_commitment__incoherent_bundle_reading, hereditary_shrine_priesthoods, payer,
    organized, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(shinbutsu_coexistence_commitment__incoherent_bundle_reading, hereditary_shrine_priesthoods, beneficiary).

% Farm and town households registered through the temple rather than by choice: they fund shrine festivals and temple funerals, supply labor, and receive calendrical, funerary, healing, and purity services in return. Registration ties them legally to a temple, so leaving is a change of administrative status rather than of preference. What the kami and buddhas are is settled for them by clergy, and the question rarely reaches them in a form they can answer.
narrative_ontology:constraint_stakeholder(shinbutsu_coexistence_commitment__incoherent_bundle_reading, parish_households, payer,
    powerless, biographical, constrained, local).

% Maintains the court's own kami rites and the imperial legitimacy they confer, while Buddhist liturgies are performed for the court as well. Draws authority from both registers and has limited independent means to impose either on the shogunate or on the temple establishments. In 1868 the court becomes the seat from which the whole arrangement is reordered, and its ritual authority is reconstructed on one side of the question.
narrative_ontology:constraint_stakeholder(shinbutsu_coexistence_commitment__incoherent_bundle_reading, imperial_court_ritual_authority, beneficiary,
    institutional, generational, constrained, national).

% Scholars and their circles (Motoori Norinaga, Hirata Atsutane) who argue that the kami's way has been obscured by imported Buddhist categories and that the synthetic order is a corruption. They have no administrative standing for most of the interval and want the categorical question answered in the kami's favor. Their reading gains institutional power only at the Restoration, when the court adopts it.
narrative_ontology:constraint_stakeholder(shinbutsu_coexistence_commitment__incoherent_bundle_reading, kokugaku_purist_scholars, excluded,
    moderate, biographical, identity_locked, national).

% The shrine-and-temple magistracy (jisha-bugyo) and the temple registration system administer both sides as one apparatus: they license clergy, adjudicate disputes, and use the registration network to police the population. They have little stake in which account of the kami is true, only in the apparatus remaining administratively legible, and they treat categorical disputes as jurisdictional questions.
narrative_ontology:constraint_stakeholder(shinbutsu_coexistence_commitment__incoherent_bundle_reading, tokugawa_shogunate_religious_administration, agenda_setter,
    institutional, generational, constrained, national).

% From 1868 the new imperial government issues the separation orders, creates the Jingi-kan, and reclassifies shrine clergy as Shinto priests while Buddhist elements are removed from shrines and, in some regions, violently attacked. It does not resolve the doctrinal question so much as decree one side of it administratively, and it has the power to reassign land, offices, and revenues. Its own position is unstable: within a decade it moves back toward toleration of Buddhism because the funerary system it dismantled was doing indispensable work.
narrative_ontology:constraint_stakeholder(shinbutsu_coexistence_commitment__incoherent_bundle_reading, meiji_restoration_state, agenda_setter,
    institutional, generational, arbitrage, national).

% Analytical seat: scholars (Teeuwen, Rambelli, Grapard, Kuroda and their critics) who argue about whether shinbutsu-shugo was a coherent system, a retrospective Edo-period category, or a bundle of incompatible practices. They neither collect nor pay, and their judgments organize the evidence the other seats produce.
narrative_ontology:constraint_stakeholder(shinbutsu_coexistence_commitment__incoherent_bundle_reading, historians_of_japanese_religion, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(shinbutsu_coexistence_commitment__incoherent_bundle_reading, buddhist_head_temple_establishment).
narrative_ontology:fixing_cost_class(shinbutsu_coexistence_commitment__incoherent_bundle_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Holds a single ritual order together across incompatible commitments: local kami propitiation, Buddhist soteriology, and imperial legitimation are performed in the same places by overlapping personnel, so a household can obtain harvest, purity, healing, and funerary services without having to choose between worldviews. It also coordinates jurisdiction, allocating which corporation performs which rite for whom.
% TRANSFER_FUNCTION: Moves grain, labor, and ritual service from parish households into shrine-temple complexes; moves legitimate authority between ritual corporations and political rulers; moves funerary and salvific care from households into Buddhist clergy; and, at the end of the interval, moves land, offices, and revenues from Buddhist institutions to the Meiji state and the reclassified Shinto priesthood.
% ABSENT_VOICES: Kokugaku purists and kami-supremacy lineages (Ise/Watarai, Yoshida) object that the kami are subordinated within a foreign scheme, but they have no administrative standing until the Restoration. Parish households would have something to say about compulsory dues and the double burden of shrine and temple obligations, but registration systems give them no channel. Buddhist reform critics object to the duplicative ritual economy from the other side. The deities themselves are not agents in the arrangement and cannot speak within it.
% DISAPPEARANCE_RATIONALE: The Meiji separation is the natural experiment: when the orders were enforced, thousands of shrine-temple complexes were dissolved, shrine clergy were laicized or reassigned, Buddhist images were removed from shrines and sometimes destroyed, and land and revenues were reassigned. Households reorganized their ritual lives into Shinto lifecycle rites and Buddhist funerals. None of this suggests the arrangement was inert; its removal required state power and produced violence.
% FOUNDING_PROBLEM: How to hold a local kami cult system and a universal soteriological religion inside one polity without either suppressing local cults (and losing their legitimating power) or allowing incompatible claims about the divine to become politically destabilizing.
% FOUNDING_PROBLEM_CORROBORATION: The Buddhist head temples attest that the problem is live and solved by their administration. Kokugaku scholars and post-Meiji Shinto authorities attest that it was a false solution that should have been resolved in the kami's favor. Historians of Japanese religion (Teeuwen, Rambelli, Kuroda, Grapard) attest from outside the benefiting parties that the ambiguity was managed rather than resolved, and that the modern settlement reproduced the problem in a new form, Shinto lifecycle rites alongside Buddhist funerals.
narrative_ontology:disappearance_verdict(shinbutsu_coexistence_commitment__incoherent_bundle_reading, world_rearranges).
narrative_ontology:founding_problem_status(shinbutsu_coexistence_commitment__incoherent_bundle_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(shinbutsu_coexistence_commitment__incoherent_bundle_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(shinbutsu_coexistence_commitment__incoherent_bundle_reading, 'none', 1).
narrative_ontology:epsilon_provenance(shinbutsu_coexistence_commitment__incoherent_bundle_reading, 0.65, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(shinbutsu_coexistence_commitment__incoherent_bundle_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(shinbutsu_coexistence_commitment__incoherent_bundle_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(shinbutsu_coexistence_commitment__incoherent_bundle_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored from the historical record independently of the claimed type, and are not tuned to produce it. Extractiveness is substantial and generally rising: the arrangement combined dues, compulsory registration, and monopolies on funerary and salvific services with real services, and it peaked in the Edo period when temple registration bound households legally to Buddhist institutions. Suppression also peaks late: the arrangement's persistence depended on administrative control of clergy and on keeping the categorical question from being adjudicated, and its termination required coercive reordering in 1868, including forced laicization of shrine clergy and localized destruction of Buddhist property. Theater ratio rises slowly and ends near one-half, a diagnostic signal about how much of the late honji suijaku discourse was ritual maintenance rather than doctrinal work, not a verdict. Accessibility collapse is moderate because separatist alternatives (Watarai Shinto, Yoshida Shinto, kokugaku) were thinkable and periodically asserted but institutionally marginal. Resistance is moderate and comes from several directions at once. All three tracked metrics share one time grid, so every value is authored at every examined time point.
 *
 * PERSPECTIVAL GAP:
 *   Seats diverge sharply, and the engine computes that divergence from power, exit, and role data rather than from this prose. From the head-temple seat the arrangement is a working coordination of cult and doctrine administered for everyone's benefit. From the parish household seat the same structure is a compulsory double levy with no voice in what the kami or buddhas are. From the shrine priesthood seat it is at once protection and humiliation: their sanctuaries are administered by the tradition that doctrinally subordinates their deities. From the kokugaku seat it is a corruption to be destroyed, and from the Meiji state's seat a jurisdictional tangle to be settled by decree. The analytical seat sees all of these as positions within one structure.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiary declarations: the Buddhist head-temple establishment and the imperial court draw legitimacy, revenue, and administrative authority from the arrangement, so they sit toward the beneficiary end. Victim declarations: parish households and hereditary shrine priesthoods bear its costs - dues, labor, legal registration, doctrinal subordination - and so sit toward the target end, with households furthest because their exit is legally constrained by registration. The shrine priesthood is genuinely dual, a payer that also holds ritual office, which is why its seat is authored as payer with a secondary beneficiary role instead of being forced into one bucket. The Meiji state is authored as an agenda-setter rather than a beneficiary because it reorganizes the constraint at the end of the interval; its capture of the reorganized position is a late fact of the story, while the long-run receipt of the arrangement's gains is the head-temple establishment, which is why gain_flow names that seat.
 *
 * MANDATROPHY ANALYSIS:
 *   Mandatrophy asks whether a mandate has outlived its function. Under this reading the mandate was never unified enough to expire cleanly. The doctrinal mandate - honji suijaku as an account of what the kami are - had lost explanatory credibility well before 1868, while the administrative mandate - who performs which rite and who is registered where - remained functional. That split is why the arrangement did not simply wither and why it had to be broken by decree. The classification also guards against two misreadings. Treating the arrangement as pure extraction would ignore the real services and the genuine coordination of incompatible commitments. Treating it as pure coordination would ignore compulsory registration, dues, and the administrative subordination of shrine clergy. The R5 interview records the mismatch honestly: the founding problem is contested among the parties, while the disappearance verdict is world_rearranges because removing the arrangement reorganized the entire ritual economy.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_disagreement_location,
    'This constraint is the incoherent_bundle_reading of the shinbutsu_coexistence_commitment kernel. Where is the disagreement with the sibling readings located structurally, and what would a sibling reading change?',
    'Compare the three readings'' constraints: syncretic_fusion_reading asserts a shared ontology produced by honji suijaku; domain_partition_reading asserts a functional division of existential domains without ontological unification; this reading asserts that neither ontology nor stable partition was achieved and that ambiguity was maintained by institutional power. Resolution requires evidence about whether pre-Meiji actors could consistently answer whether kami and buddhas were the same, different, or domain-partitioned across contexts.',
    'If actors could answer consistently, this reading''s central claim fails and one of the siblings is favored; if answers varied systematically by institution and context and were never reconciled, this reading holds.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_disagreement_location, conceptual, 'Kernel-reading location: no shared ontology versus unified ontology versus functional partition.').

omega_variable(
    meiji_separation_revealed_or_created,
    'Did the 1868 separation orders reveal a pre-existing incoherence, or create the disjunction that later scholars describe?',
    'Pre-1868 sources: shrine-temple records showing unresolved jurisdictional conflicts, instances of both honji and reverse-honji suijaku in the same institution, and evidence about whether ordinary worshippers experienced the two systems as one or as distinct.',
    'If the pre-Meiji system was operationally coherent and the separation produced the disjunction, this constraint''s claimed type should shift toward rope or scaffold; if the incoherence was already structural, the tangled_rope claim stands and the Meiji state merely forced a resolution.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(meiji_separation_revealed_or_created, empirical, 'Whether the Meiji separation revealed or produced the disjunction.').

omega_variable(
    ambiguity_coordination_or_cover,
    'Was the maintained ambiguity a genuine coordination device or a cover for extraction by the temple establishment?',
    'Compare dues and obligations borne by parish households against the services received, and examine whether the separatist alternatives (Ise Shinto, Yoshida Shinto, kokugaku) would have improved lay welfare or merely transferred the extraction to a different priesthood.',
    'If ambiguity was mostly cover, the constraint tends toward snare; if it mostly let incompatible communities share a ritual world at moderate cost, the tangled_rope reading is supported.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(ambiguity_coordination_or_cover, empirical, 'Coordination versus cover for the ambiguity-maintenance.').

omega_variable(
    honji_suijaku_direction_reversal,
    'Did honji suijaku stabilize the kami-buddha relation, or did the reverse formulation (kami as original ground, buddhas as traces) show that the scheme could not fix the ontological order?',
    'Chronological survey of shrine-temple lineages and their doctrinal positions; locate institutions that asserted both directions in different ritual contexts.',
    'Simultaneous assertion of both directions supports this reading and raises the measured suppression of the categorical question; consistent one-directional practice per context would support the fusion reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(honji_suijaku_direction_reversal, empirical, 'Whether the honji suijaku scheme fixed or failed to fix the ontological order.').

omega_variable(
    cs_framing_doctrine_vs_institution,
    'Is the commitment system best framed as the honji suijaku doctrinal apparatus or as the shrine-temple administrative order?',
    'Determine which body actually adjudicated operative questions: doctrinal scholars, head-temple administrators, or the shogunate''s shrine-temple magistracy.',
    'The doctrinal framing would push authority_grounding toward lineage (a transmitted interpretive tradition), while the institutional framing pushes it toward extraction. The choice changes the commitment-system pattern even though the underlying evidence is shared.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(cs_framing_doctrine_vs_institution, conceptual, 'Two framings of the kernel: doctrine versus institution.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(shinbutsu_coexistence_commitment__incoherent_bundle_reading, 794, 1868).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(shinbutsu_incoherent_bundle_tr_t794, shinbutsu_coexistence_commitment__incoherent_bundle_reading, theater_ratio, 794, 0.14).
narrative_ontology:measurement(shinbutsu_incoherent_bundle_tr_t1100, shinbutsu_coexistence_commitment__incoherent_bundle_reading, theater_ratio, 1100, 0.2).
narrative_ontology:measurement(shinbutsu_incoherent_bundle_tr_t1300, shinbutsu_coexistence_commitment__incoherent_bundle_reading, theater_ratio, 1300, 0.28).
narrative_ontology:measurement(shinbutsu_incoherent_bundle_tr_t1500, shinbutsu_coexistence_commitment__incoherent_bundle_reading, theater_ratio, 1500, 0.34).
narrative_ontology:measurement(shinbutsu_incoherent_bundle_tr_t1650, shinbutsu_coexistence_commitment__incoherent_bundle_reading, theater_ratio, 1650, 0.4).
narrative_ontology:measurement(shinbutsu_incoherent_bundle_tr_t1750, shinbutsu_coexistence_commitment__incoherent_bundle_reading, theater_ratio, 1750, 0.44).
narrative_ontology:measurement(shinbutsu_incoherent_bundle_tr_t1868, shinbutsu_coexistence_commitment__incoherent_bundle_reading, theater_ratio, 1868, 0.48).

% Extraction over time
narrative_ontology:measurement(shinbutsu_incoherent_bundle_be_t794, shinbutsu_coexistence_commitment__incoherent_bundle_reading, base_extractiveness, 794, 0.34).
narrative_ontology:measurement(shinbutsu_incoherent_bundle_be_t1100, shinbutsu_coexistence_commitment__incoherent_bundle_reading, base_extractiveness, 1100, 0.46).
narrative_ontology:measurement(shinbutsu_incoherent_bundle_be_t1300, shinbutsu_coexistence_commitment__incoherent_bundle_reading, base_extractiveness, 1300, 0.56).
narrative_ontology:measurement(shinbutsu_incoherent_bundle_be_t1500, shinbutsu_coexistence_commitment__incoherent_bundle_reading, base_extractiveness, 1500, 0.51).
narrative_ontology:measurement(shinbutsu_incoherent_bundle_be_t1650, shinbutsu_coexistence_commitment__incoherent_bundle_reading, base_extractiveness, 1650, 0.59).
narrative_ontology:measurement(shinbutsu_incoherent_bundle_be_t1750, shinbutsu_coexistence_commitment__incoherent_bundle_reading, base_extractiveness, 1750, 0.62).
narrative_ontology:measurement(shinbutsu_incoherent_bundle_be_t1868, shinbutsu_coexistence_commitment__incoherent_bundle_reading, base_extractiveness, 1868, 0.65).

% Suppression requirement over time
narrative_ontology:measurement(shinbutsu_incoherent_bundle_su_t794, shinbutsu_coexistence_commitment__incoherent_bundle_reading, suppression_requirement, 794, 0.3).
narrative_ontology:measurement(shinbutsu_incoherent_bundle_su_t1100, shinbutsu_coexistence_commitment__incoherent_bundle_reading, suppression_requirement, 1100, 0.42).
narrative_ontology:measurement(shinbutsu_incoherent_bundle_su_t1300, shinbutsu_coexistence_commitment__incoherent_bundle_reading, suppression_requirement, 1300, 0.55).
narrative_ontology:measurement(shinbutsu_incoherent_bundle_su_t1500, shinbutsu_coexistence_commitment__incoherent_bundle_reading, suppression_requirement, 1500, 0.48).
narrative_ontology:measurement(shinbutsu_incoherent_bundle_su_t1650, shinbutsu_coexistence_commitment__incoherent_bundle_reading, suppression_requirement, 1650, 0.64).
narrative_ontology:measurement(shinbutsu_incoherent_bundle_su_t1750, shinbutsu_coexistence_commitment__incoherent_bundle_reading, suppression_requirement, 1750, 0.67).
narrative_ontology:measurement(shinbutsu_incoherent_bundle_su_t1868, shinbutsu_coexistence_commitment__incoherent_bundle_reading, suppression_requirement, 1868, 0.7).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(shinbutsu_coexistence_commitment__incoherent_bundle_reading, identity_coordination).
narrative_ontology:affects_constraint(shinbutsu_coexistence_commitment__incoherent_bundle_reading, syncretic_fusion_reading).
narrative_ontology:affects_constraint(shinbutsu_coexistence_commitment__incoherent_bundle_reading, domain_partition_reading).

% DUAL FORMULATION NOTE:
% The shinbutsu_coexistence_commitment kernel is decomposed into three linked readings: syncretic_fusion_reading, domain_partition_reading, and this incoherent_bundle_reading. They share a referent (the pre-Meiji kami-buddha settlement) but differ in what they assert about its ontology, so they are separate constraints with separate epsilon values, linked by network edges rather than merged into one story.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
