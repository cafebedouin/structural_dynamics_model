% ============================================================================
% CONSTRAINT STORY: copyright_constitutional_mandate__corporate_enclosure_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-05
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_copyright_constitutional_mandate__corporate_enclosure_reading, []).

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
 *   constraint_id: copyright_constitutional_mandate__corporate_enclosure_reading
 *   human_readable: Maximal-Protection Copyright Term Regime (Corporate Enclosure Reading)
 *   domain: intellectual_property/constitutional_law/political_economy
 *
 * SUMMARY:
 *   In the corporate-enclosure reading, the intellectual-property clause's
 *   grant of an exclusive right is a vested property entitlement, and
 *   'limited Times' is a floor satisfied by any finite term; maximal
 *   protection is therefore the constitutional default and a term of
 *   ninety-five years is compliance rather than concession. The regime this
 *   reading describes has a real core: it defines transferable rights over
 *   non-rival works, funds licensing markets, and gives authors and
 *   publishers a legal object they can sell. Around that core it has
 *   accumulated term extensions that always arrive before expiration,
 *   criminal penalties for circumvention, platform-scale takedown machinery,
 *   and a fair-use doctrine that has narrowed as licensing markets have
 *   grown. The constraint is claimed as a tangled rope: a genuine
 *   coordination function carrying asymmetric extraction that requires active
 *   enforcement to hold. Its beneficiaries are the corporate catalog holders;
 *   its payers are the derivative creators, educators, and archivists who
 *   cannot do their work without crossing it.
 *
 * KEY AGENTS:
 *   - - major_studio_catalog_holders: Primary beneficiary (institutional/arbitrage) - collects extension rents from the oldest catalogs
 *   - - recording_label_consortium: Beneficiary (institutional/constrained) - licensing and statutory-damage revenue, bound to the regime's continuity
 *   - - legacy_publishing_estates: Beneficiary (organized/mobile) - song-catalog licensing income with less enforcement leverage
 *   - - copyright_legislative_committees: Agenda setter (institutional/arbitrage) - sets term length and anti-circumvention rules
 *   - - copyright_office: Agenda setter (institutional/mobile) - administers registration and the triennial exemption theater
 *   - - platform_intermediaries: Agenda setter (organized/mobile) - runs notice-and-takedown and content filtering in exchange for liability shields
 *   - - derivative_creators: Primary target (moderate/constrained) - bears licensing costs, takedown risk, and statutory damages
 *   - - educators: Target (moderate/constrained) - clearance costs and narrow teaching exceptions
 *   - - archivists: Target (organized/constrained) - preservation copying and DRM circumvention exposure
 *   - - open_culture_communities: Excluded (organized/constrained) - would argue for the public domain but is absent from negotiations
 *   - - constitutional_courts: Analytical observer (institutional/analytical) - reviews term challenges under deferential review
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(copyright_constitutional_mandate__corporate_enclosure_reading, 0.78).
domain_priors:suppression_score(copyright_constitutional_mandate__corporate_enclosure_reading, 0.72).
domain_priors:theater_ratio(copyright_constitutional_mandate__corporate_enclosure_reading, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(copyright_constitutional_mandate__corporate_enclosure_reading, extractiveness, 0.78).
narrative_ontology:constraint_metric(copyright_constitutional_mandate__corporate_enclosure_reading, suppression_requirement, 0.72).
narrative_ontology:constraint_metric(copyright_constitutional_mandate__corporate_enclosure_reading, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(copyright_constitutional_mandate__corporate_enclosure_reading, accessibility_collapse, 0.58).
narrative_ontology:constraint_metric(copyright_constitutional_mandate__corporate_enclosure_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(copyright_constitutional_mandate__corporate_enclosure_reading, tangled_rope).
narrative_ontology:human_readable(copyright_constitutional_mandate__corporate_enclosure_reading, "Maximal-Protection Copyright Term Regime (Corporate Enclosure Reading)").
narrative_ontology:topic_domain(copyright_constitutional_mandate__corporate_enclosure_reading, "intellectual_property/constitutional_law/political_economy").

domain_priors:requires_active_enforcement(copyright_constitutional_mandate__corporate_enclosure_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(copyright_constitutional_mandate__corporate_enclosure_reading, '89f219cd-e3d3-4196-a3d1-53fe553dcdeb').
narrative_ontology:cs_kernel_codification('89f219cd-e3d3-4196-a3d1-53fe553dcdeb', fixed_text).
narrative_ontology:cs_authority_grounding('89f219cd-e3d3-4196-a3d1-53fe553dcdeb', extraction).
narrative_ontology:cs_interpretation_layer_present('89f219cd-e3d3-4196-a3d1-53fe553dcdeb').
narrative_ontology:cs_reading_relation('89f219cd-e3d3-4196-a3d1-53fe553dcdeb', copyright_constitutional_mandate__public_scaffold_reading, influences).
narrative_ontology:cs_reading_relation('89f219cd-e3d3-4196-a3d1-53fe553dcdeb', copyright_constitutional_mandate__judicial_ambiguity_reading, coexists_with).
narrative_ontology:cs_axiom('89f219cd-e3d3-4196-a3d1-53fe553dcdeb', foundational, copyright_is_vested_property_right).
narrative_ontology:cs_axiom_status(copyright_is_vested_property_right, holdable).
narrative_ontology:cs_axiom_grounding('89f219cd-e3d3-4196-a3d1-53fe553dcdeb', copyright_is_vested_property_right, deontological).
narrative_ontology:cs_axiom('89f219cd-e3d3-4196-a3d1-53fe553dcdeb', foundational, finite_term_satisfies_limited_times).
narrative_ontology:cs_axiom_status(finite_term_satisfies_limited_times, holdable).
narrative_ontology:cs_axiom_grounding('89f219cd-e3d3-4196-a3d1-53fe553dcdeb', finite_term_satisfies_limited_times, conventional).
narrative_ontology:cs_axiom('89f219cd-e3d3-4196-a3d1-53fe553dcdeb', secondary, maximal_protection_increases_authorship).
narrative_ontology:cs_axiom_status(maximal_protection_increases_authorship, holdable).
narrative_ontology:cs_axiom_grounding('89f219cd-e3d3-4196-a3d1-53fe553dcdeb', maximal_protection_increases_authorship, instrumental).
narrative_ontology:cs_reference_frame('89f219cd-e3d3-4196-a3d1-53fe553dcdeb', maximal_protection_property_baseline).
narrative_ontology:cs_drift_state('89f219cd-e3d3-4196-a3d1-53fe553dcdeb', post_digital_extension_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('89f219cd-e3d3-4196-a3d1-53fe553dcdeb', '').
narrative_ontology:cs_kernel_id(copyright_constitutional_mandate__corporate_enclosure_reading, copyright_constitutional_mandate).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(copyright_constitutional_mandate__corporate_enclosure_reading, major_studio_catalog_holders).
narrative_ontology:constraint_beneficiary(copyright_constitutional_mandate__corporate_enclosure_reading, recording_label_consortium).
narrative_ontology:constraint_beneficiary(copyright_constitutional_mandate__corporate_enclosure_reading, legacy_publishing_estates).
narrative_ontology:constraint_victim(copyright_constitutional_mandate__corporate_enclosure_reading, derivative_creators).
narrative_ontology:constraint_victim(copyright_constitutional_mandate__corporate_enclosure_reading, educators).
narrative_ontology:constraint_victim(copyright_constitutional_mandate__corporate_enclosure_reading, archivists).
narrative_ontology:constraint_vindicates(copyright_constitutional_mandate__corporate_enclosure_reading, copyright_as_vested_property_entitlement).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hold the oldest and most valuable film and television libraries. Every term extension keeps works that would otherwise have passed into the public domain under exclusive control, turning a future public asset into a licensable one. They lobby for extension and stronger enforcement, license their catalogs to streaming services, and collect statutory damages in infringement suits. Exit is not a live question for them: the arrangement is the asset, and they can move licensing across jurisdictions with little friction.
narrative_ontology:constraint_stakeholder(copyright_constitutional_mandate__corporate_enclosure_reading, major_studio_catalog_holders, beneficiary,
    institutional, generational, arbitrage, global).

% Own or administer master recordings and publishing interests for the largest record companies. They collect mechanical, performance, and synchronization revenue, press platforms to filter uploads, and support criminal enforcement of circumvention. Their income is tightly bound to the licensing regime's continuity, so they sit inside it with less mobility than the studios even though the regime works in their favor.
narrative_ontology:constraint_stakeholder(copyright_constitutional_mandate__corporate_enclosure_reading, recording_label_consortium, beneficiary,
    institutional, generational, constrained, global).

% Manage song catalogs inherited from composers and their heirs. They earn licensing income from covers, performances, and synchronization placements, and they depend on collective licensing organizations more than on their own enforcement capacity. They benefit from extension while holding less leverage over the legislative process than the studios or labels.
narrative_ontology:constraint_stakeholder(copyright_constitutional_mandate__corporate_enclosure_reading, legacy_publishing_estates, beneficiary,
    organized, generational, mobile, national).

% Set the statutory term, enact anti-circumvention provisions, ratify treaties that impose minimum terms, and hold hearings where rights holders testify. They could shorten the term or refuse extension, but concentrated lobbying and campaign support from rights holders make that costly; their discretion is real and has never been exercised against the regime.
narrative_ontology:constraint_stakeholder(copyright_constitutional_mandate__corporate_enclosure_reading, copyright_legislative_committees, agenda_setter,
    institutional, generational, arbitrage, national).

% Register claims, maintain ownership records, run the triennial rulemaking that grants narrow and temporary exemptions from the anti-circumvention ban, and advise Congress. The exemption process releases pressure at the edges without reopening the term, and the office's operations depend on registration fees and cooperation from rights holders.
narrative_ontology:constraint_stakeholder(copyright_constitutional_mandate__corporate_enclosure_reading, copyright_office, agenda_setter,
    institutional, generational, mobile, national).

% Operate the takedown and content-identification systems through which copyright is enforced at scale, and receive liability shields in exchange. They set de facto policy about what is removed and what survives, bear compliance costs, and shape the terms on which creators reach audiences.
narrative_ontology:constraint_stakeholder(copyright_constitutional_mandate__corporate_enclosure_reading, platform_intermediaries, agenda_setter,
    organized, biographical, mobile, global).

% Make adaptations, translations, fan works, remixes, and other works that necessarily build on existing expression. They must license or risk takedown and statutory damages, and fair use is uncertain and expensive to litigate. They cannot leave the arrangement: their work is derivative by nature, so every project begins inside someone else's rights.
narrative_ontology:constraint_stakeholder(copyright_constitutional_mandate__corporate_enclosure_reading, derivative_creators, payer,
    moderate, biographical, constrained, national).

% Teach with texts, images, films, and software. Teaching exceptions are narrow, digital distribution multiplies copies, and clearing permissions consumes budgets. Individual teachers are isolated and weakly represented compared with the licensing bodies they negotiate with.
narrative_ontology:constraint_stakeholder(copyright_constitutional_mandate__corporate_enclosure_reading, educators, payer,
    moderate, biographical, constrained, national).

% Preserve the historical record, which requires copying at scale, migrating across formats, and sometimes circumventing technical protection measures. Library and archive exemptions are narrow and conditional, orphan works cannot be cleared, and much of what is preserved remains legally unavailable for decades. They steward a future public domain they cannot currently deliver.
narrative_ontology:constraint_stakeholder(copyright_constitutional_mandate__corporate_enclosure_reading, archivists, payer,
    organized, generational, constrained, national).

% Advocate for shorter terms, a robust public domain, and open licensing. They would object that ninety-five years turns the public domain into a museum of the commercially irrelevant, but they have no seat at the term negotiations, and the constituency most affected, the future public, cannot speak at all.
narrative_ontology:constraint_stakeholder(copyright_constitutional_mandate__corporate_enclosure_reading, open_culture_communities, excluded,
    organized, generational, constrained, global).

% Review constitutional challenges to the term and to anti-circumvention. They have treated 'limited Times' as a matter of legislative discretion under rationality review, so the arrangement is rarely examined on the merits; their doctrine is what makes the other seats' positions stable.
narrative_ontology:constraint_stakeholder(copyright_constitutional_mandate__corporate_enclosure_reading, constitutional_courts, observer,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(copyright_constitutional_mandate__corporate_enclosure_reading, major_studio_catalog_holders).
narrative_ontology:fixing_cost_class(copyright_constitutional_mandate__corporate_enclosure_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Defines a transferable bundle of exclusive rights over non-rival expressive works, so that authors, publishers, and platforms can license, sell, and enforce claims without bilateral negotiation over every copy, and so that creation with high fixed costs can be financed by a defined exclusivity window.
% TRANSFER_FUNCTION: Moves exclusive control over reproduction, distribution, adaptation, and circumvention from creators to rights holders, increasingly consolidated corporate owners, for the life of the term; and moves licensing fees and statutory damages from users, educators, archivists, and derivative creators to those holders.
% ABSENT_VOICES: The future public and the not-yet-conceived authors who would build on the enclosed corpus have no seat at all; open-culture communities and disability-access advocates are excluded from term negotiations. They would object that ninety-five years makes the public domain a museum of the commercially irrelevant, and that nobody speaks for the unborn user.
% DISAPPEARANCE_RATIONALE: If the term regime and its enforcement vanished overnight, publishing, film financing, music licensing, and platform distribution would reorganize within months: catalog valuations would collapse toward first-publication markets, archival and educational access would expand immediately, and the shock would resemble a major asset-class repricing. The world rearranges regardless of what one believes about the long-run effect on creation.
% FOUNDING_PROBLEM: Eighteenth-century London book trade: stationers held perpetual control over copies, and the 1710 Statute of Anne sought to encourage authorship while ending perpetual monopoly. The U.S. constitutional clause carried the same compromise, securing exclusive rights but only for limited times.
% FOUNDING_PROBLEM_CORROBORATION: Outside the beneficiary set, legal historians attest the anti-monopoly origin, empirical intellectual-property economists attest that term extension has shown no measurable incentive effect, the Eldred dissent attests that the constitutional purpose has been outrun by the term, and archivists and educators attest the practical enclosure. The rights holders themselves attest that the problem is still live, citing piracy and investment risk; no independent party corroborates that reading of the current regime.
narrative_ontology:disappearance_verdict(copyright_constitutional_mandate__corporate_enclosure_reading, world_rearranges).
narrative_ontology:founding_problem_status(copyright_constitutional_mandate__corporate_enclosure_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(copyright_constitutional_mandate__corporate_enclosure_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(copyright_constitutional_mandate__corporate_enclosure_reading, 'none', 1).
narrative_ontology:epsilon_provenance(copyright_constitutional_mandate__corporate_enclosure_reading, 0.78, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(copyright_constitutional_mandate__corporate_enclosure_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(copyright_constitutional_mandate__corporate_enclosure_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(copyright_constitutional_mandate__corporate_enclosure_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics describe the standing arrangement, not the reading's preferred alternative. Extractiveness (0.78 at the end of the interval): the term has been extended at every expiration horizon (14+14 years in 1790, 42 in 1831, 56 in 1909, life+50 in 1976, life+70 and 95 years from publication in 1998); circumvention is criminalized; statutory damages reach $150,000 per work; fair use narrowed in Warhol v. Goldsmith (2023). Suppression (0.72): enforcement runs through criminal referral, platform filtering, and litigation cost rather than consent, and the suppression_requirement series rises as the enforcement machinery matures (notice-and-takedown after 1998, EU Article 17 after 2019, automated content identification in the 2020s). Theater (0.30): the 'limited Times' recital, registration formalities, and the triennial exemption proceedings are performative relative to the operative protection, yet the licensing and distribution core is functional, so the ratio stays moderate. Accessibility collapse (0.58): open licenses, fair use, and the public domain remain available as alternatives, but they are uncertain and shrinking. Resistance (0.55): open-access, remix, and AI-training disputes generate real opposition, though it is fragmented. The claim (tangled_rope) and the metrics are independently authored; the claim states my structural belief that a genuine coordination function coexists with asymmetric extraction, and if the engine computes a snare-type seat for derivative creators or archivists, that divergence is the measurement rather than an error. The measurement series span a thirty-year window (t=0..30, roughly 1994-2024) and share one seven-point grid so no series inherits an end-state value at an earlier time point.
 *
 * PERSPECTIVAL GAP:
 *   The studio seat and the derivative-creator seat occupy the same statute but opposite structures. For the studio, the term is a title deed: each year of extension is an asset, enforcement is a service it pays for, and exit is irrelevant. For the derivative creator, the same term is a permission wall with statutory damages behind it: licensing is costly, fair use is uncertain, and takedown is automatic. The archivist experiences the regime as a preservation hazard, the educator as a clearance budget, the platform as a compliance cost plus liability shield, the excluded community as an unaccountable enclosure. The court sees only a rational-basis question. The engine computes these seat differences from power, exit, and role; this commentary does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries (studio catalog holders, label consortium, publishing estates) sit near the beneficiary end: the arrangement subsidizes them with rents. Victims (derivative creators, educators, archivists) sit near the target end: they pay licensing fees, bear legal risk, and cannot exit their dependence on existing expression. Within the victim set, derivative creators sit nearest the full-target end because exit is nearly impossible, their work being inherently derivative, and the penalties they face are criminal and statutory; educators and archivists have somewhat more institutional room through exceptions and organizational representation. Open-culture communities are excluded rather than declared as payers, so their directionality falls to the engine's fallback, and the court is analytical. No directionality overrides are authored: overrides key on power atom, and the institutional set here contains both beneficiaries and the legislature, so a single override would misclassify one of them.
 *
 * MANDATROPHY ANALYSIS:
 *   The 'limited Times' mandate has atrophied at the margin: the clause has never been allowed to bind for commercially valuable works, so the sunset functions as theater while the licensing core remains a genuine tangled rope. A piton reading is available for the sunset margin, since the clause is maintained ceremonially and no party is hurt enough to force expiration while beneficiaries are content, but not for the whole constraint, because the coordination core is real and active. Classifying the whole arrangement as a snare would erase the coordination function; classifying it as a rope would erase the asymmetric rents. The claim/metric split lets the engine measure whether specific seats experience pure extraction even while the aggregate structure retains coordination.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the constitutional constraint located within the copyright kernel, and which reading does this story instantiate?',
    'Cross-reading comparison: compile this story alongside copyright_constitutional_mandate__public_scaffold_reading and copyright_constitutional_mandate__judicial_ambiguity_reading, holding the referent (the standing term regime) fixed, and compare the authored values, beneficiary sets, and commitment-system structure from each reading''s own lights.',
    'This story instantiates the corporate_enclosure_reading. Under the public_scaffold_reading the constraint relocates to the progress clause and the beneficiary set inverts, with the public domain as intended beneficiary and corporate holders as a liability rather than a design beneficiary; under the judicial_ambiguity_reading the operative constraint is deferential review and the term becomes a rational-basis object. Epsilon is reading-indexed: this story authors 0.78 for the standing arrangement, and sibling readings may author different values without contradiction.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Which reading of the copyright kernel this constraint instantiates, and where the readings diverge structurally.').

omega_variable(
    term_extension_incentive_effect,
    'Does extending the term (life+50 to life+70; 75 to 95 years) measurably increase the production of new works?',
    'Empirical study of creation rates for works whose older term was near expiration, comparison of creation around extension dates, and the economics literature on term extension.',
    'If the incentive effect is null, the extension is a pure rent transfer to existing rights holders and the instrumental justification for maximal protection collapses; if positive, the enclosure reading gains normative support. The classification of the extension margin shifts between tangled_rope, coordination plus extraction, and snare, extraction with an incentive cover story.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(term_extension_incentive_effect, empirical, 'Whether term extension produces more creation or only more rent.').

omega_variable(
    limited_times_justiciability,
    'Is ''limited Times'' a judicially enforceable constraint on Congress, or a non-justiciable political question?',
    'Doctrine tracking: Eldred v. Ashcroft (2003) and any subsequent term challenge, plus the Copyright Office''s and lower courts'' treatment of the clause as a floor.',
    'If non-justiciable, this reading''s operative content is de facto perpetual protection behind a formal finite term, which is piton-like at the sunset margin; if justiciable, the maximal-protection reading is bounded and the term regime could reclassify as a scaffold with a functioning sunset.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(limited_times_justiciability, conceptual, 'Whether the limited-times clause can bind the legislature at all.').

omega_variable(
    nominal_sunset_mechanism,
    'Does the ''limited times'' clause ever bind, given that each approach to expiration has been met with extension?',
    'Track the extension record at each expiration horizon (1790: 14+14; 1831: 42; 1909: 56; 1976: life+50; 1998: life+70 and 95 from publication) and test whether any horizon has ever been allowed to lapse for commercially valuable works.',
    'If every horizon is extended, the clause is theatrical and the regime is perpetual in fact for valuable works, making the sunset margin a piton rather than a scaffold. If an extension is ever refused, the sunset is live and the scaffold reading becomes available.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(nominal_sunset_mechanism, empirical, 'Whether the constitutional sunset has ever actually bound.').

omega_variable(
    creator_share_of_extension_rents,
    'Of the rents produced by term extension, what share reaches individual creators rather than corporate catalog owners?',
    'Royalty accounting and catalog-ownership data, reversion and termination records, and comparison of author-signed contracts with corporate accounting.',
    'If creators capture little, the authorship-incentive justification functions as a cover story for corporate enclosure and the beneficiary weighting should shift further toward corporate holders; if creators capture substantially, the reading''s critique is weakened.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(creator_share_of_extension_rents, empirical, 'Whether extension rents reach authors or only corporate holders.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(copyright_constitutional_mandate__corporate_enclosure_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(copy_tr_t0, copyright_constitutional_mandate__corporate_enclosure_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(copy_tr_t5, copyright_constitutional_mandate__corporate_enclosure_reading, theater_ratio, 5, 0.22).
narrative_ontology:measurement(copy_tr_t10, copyright_constitutional_mandate__corporate_enclosure_reading, theater_ratio, 10, 0.24).
narrative_ontology:measurement(copy_tr_t15, copyright_constitutional_mandate__corporate_enclosure_reading, theater_ratio, 15, 0.26).
narrative_ontology:measurement(copy_tr_t20, copyright_constitutional_mandate__corporate_enclosure_reading, theater_ratio, 20, 0.27).
narrative_ontology:measurement(copy_tr_t25, copyright_constitutional_mandate__corporate_enclosure_reading, theater_ratio, 25, 0.29).
narrative_ontology:measurement(copy_tr_t30, copyright_constitutional_mandate__corporate_enclosure_reading, theater_ratio, 30, 0.3).

% Extraction over time
narrative_ontology:measurement(copy_be_t0, copyright_constitutional_mandate__corporate_enclosure_reading, base_extractiveness, 0, 0.62).
narrative_ontology:measurement(copy_be_t5, copyright_constitutional_mandate__corporate_enclosure_reading, base_extractiveness, 5, 0.65).
narrative_ontology:measurement(copy_be_t10, copyright_constitutional_mandate__corporate_enclosure_reading, base_extractiveness, 10, 0.68).
narrative_ontology:measurement(copy_be_t15, copyright_constitutional_mandate__corporate_enclosure_reading, base_extractiveness, 15, 0.71).
narrative_ontology:measurement(copy_be_t20, copyright_constitutional_mandate__corporate_enclosure_reading, base_extractiveness, 20, 0.74).
narrative_ontology:measurement(copy_be_t25, copyright_constitutional_mandate__corporate_enclosure_reading, base_extractiveness, 25, 0.76).
narrative_ontology:measurement(copy_be_t30, copyright_constitutional_mandate__corporate_enclosure_reading, base_extractiveness, 30, 0.78).

% Suppression requirement over time
narrative_ontology:measurement(copy_su_t0, copyright_constitutional_mandate__corporate_enclosure_reading, suppression_requirement, 0, 0.48).
narrative_ontology:measurement(copy_su_t5, copyright_constitutional_mandate__corporate_enclosure_reading, suppression_requirement, 5, 0.53).
narrative_ontology:measurement(copy_su_t10, copyright_constitutional_mandate__corporate_enclosure_reading, suppression_requirement, 10, 0.58).
narrative_ontology:measurement(copy_su_t15, copyright_constitutional_mandate__corporate_enclosure_reading, suppression_requirement, 15, 0.62).
narrative_ontology:measurement(copy_su_t20, copyright_constitutional_mandate__corporate_enclosure_reading, suppression_requirement, 20, 0.66).
narrative_ontology:measurement(copy_su_t25, copyright_constitutional_mandate__corporate_enclosure_reading, suppression_requirement, 25, 0.69).
narrative_ontology:measurement(copy_su_t30, copyright_constitutional_mandate__corporate_enclosure_reading, suppression_requirement, 30, 0.72).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(copyright_constitutional_mandate__corporate_enclosure_reading, resource_allocation).
narrative_ontology:affects_constraint(copyright_constitutional_mandate__corporate_enclosure_reading, copyright_constitutional_mandate__public_scaffold_reading).
narrative_ontology:affects_constraint(copyright_constitutional_mandate__corporate_enclosure_reading, copyright_constitutional_mandate__judicial_ambiguity_reading).

% DUAL FORMULATION NOTE:
% The copyright_constitutional_mandate kernel decomposes into three readings with distinct authored values, beneficiary sets, and commitment-system structure: corporate_enclosure_reading (this story), public_scaffold_reading, and judicial_ambiguity_reading. Each is invariant on its own referent; comparing them requires holding the standing term regime fixed while reading each story's values from its own lights.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
