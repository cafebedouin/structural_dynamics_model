% ============================================================================
% CONSTRAINT STORY: notability_guidelines__deletionist_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-10
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_notability_guidelines__deletionist_reading, []).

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
 *   constraint_id: notability_guidelines__deletionist_reading
 *   human_readable: Notability Guidelines as Epistemic Quality Filter (Deletionist Reading)
 *   domain: digital_commons_governance/knowledge_infrastructure
 *
 * SUMMARY:
 *   English Wikipedia's notability guidelines determine what may have a
 *   standalone article: a subject qualifies only if independent, reliable
 *   secondary sources cover it. This story is the deletionist reading of the
 *   notability_guidelines kernel: the standard as a necessary epistemic
 *   quality filter that keeps an open commons from degrading into an
 *   indiscriminate directory, with readership as beneficiary and spam and
 *   vanity content excluded justly. It is one reading among several of the
 *   same persisting commitment and is generated as a clean, Îµ-invariant
 *   constraint in its own right: the inclusionist reading (the standard as
 *   gatekeeping that excludes under-documented knowledge) and the
 *   deliberative reading (the standard as an evolving product of deletion
 *   deliberation) are separate constraints, not perspectives folded into this
 *   one. The claimed type and the metrics are authored independently: the
 *   reading claims rope, while the metrics record what the record shows,
 *   including the real costs borne by creators of marginal topics. The
 *   reading's own account is not reconciled to those metrics here.
 *
 * KEY AGENTS:
 *   - - encyclopedia_readership: Primary beneficiary (moderate/mobile) â receives a curated commons, pays nothing directly
 *   - - good_faith_creators_of_marginal_topics: Primary target (powerless/constrained) â labor removed, sourcing burden borne
 *   - - oral_knowledge_communities: Excluded target (powerless/trapped) â knowledge outside the evidentiary standard, no seat
 *   - - afd_participants: Agenda setters (organized/mobile) â administer the standard in practice, gain standing
 *   - - administrator_closers: Enforcers (institutional/constrained) â perform deletions, answer to community and Arbitration Committee
 *   - - wikimedia_foundation: Institutional beneficiary (institutional/constrained) â credibility and reduced legal exposure
 *   - - biography_subjects: Dual-positioned beneficiary/payer (powerless/trapped) â privacy versus documentation
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(notability_guidelines__deletionist_reading, 0.34).
domain_priors:suppression_score(notability_guidelines__deletionist_reading, 0.36).
domain_priors:theater_ratio(notability_guidelines__deletionist_reading, 0.28).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(notability_guidelines__deletionist_reading, extractiveness, 0.34).
narrative_ontology:constraint_metric(notability_guidelines__deletionist_reading, suppression_requirement, 0.36).
narrative_ontology:constraint_metric(notability_guidelines__deletionist_reading, theater_ratio, 0.28).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(notability_guidelines__deletionist_reading, accessibility_collapse, 0.42).
narrative_ontology:constraint_metric(notability_guidelines__deletionist_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(notability_guidelines__deletionist_reading, rope).
narrative_ontology:human_readable(notability_guidelines__deletionist_reading, "Notability Guidelines as Epistemic Quality Filter (Deletionist Reading)").
narrative_ontology:topic_domain(notability_guidelines__deletionist_reading, "digital_commons_governance/knowledge_infrastructure").

domain_priors:requires_active_enforcement(notability_guidelines__deletionist_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(notability_guidelines__deletionist_reading, '0c833210-4ab1-4c62-83b5-7f9e48ee56ea').
narrative_ontology:cs_kernel_codification('0c833210-4ab1-4c62-83b5-7f9e48ee56ea', formalized).
narrative_ontology:cs_authority_grounding('0c833210-4ab1-4c62-83b5-7f9e48ee56ea', practice).
narrative_ontology:cs_interpretation_layer_present('0c833210-4ab1-4c62-83b5-7f9e48ee56ea').
narrative_ontology:cs_reading_relation('0c833210-4ab1-4c62-83b5-7f9e48ee56ea', notability_guidelines__inclusionist_reading, coexists_with).
narrative_ontology:cs_reading_relation('0c833210-4ab1-4c62-83b5-7f9e48ee56ea', notability_guidelines__deliberative_reading, coexists_with).
narrative_ontology:cs_axiom('0c833210-4ab1-4c62-83b5-7f9e48ee56ea', foundational, entry_filter_prevents_commons_degradation).
narrative_ontology:cs_axiom_status(entry_filter_prevents_commons_degradation, holdable).
narrative_ontology:cs_axiom_grounding('0c833210-4ab1-4c62-83b5-7f9e48ee56ea', entry_filter_prevents_commons_degradation, empirically_contingent).
narrative_ontology:cs_axiom('0c833210-4ab1-4c62-83b5-7f9e48ee56ea', foundational, third_party_coverage_is_auditable_proxy).
narrative_ontology:cs_axiom_status(third_party_coverage_is_auditable_proxy, holdable).
narrative_ontology:cs_axiom_grounding('0c833210-4ab1-4c62-83b5-7f9e48ee56ea', third_party_coverage_is_auditable_proxy, conventional).
narrative_ontology:cs_axiom('0c833210-4ab1-4c62-83b5-7f9e48ee56ea', secondary, subjective_importance_as_inclusion_basis).
narrative_ontology:cs_axiom_status(subjective_importance_as_inclusion_basis, overridden).
narrative_ontology:cs_axiom_grounding('0c833210-4ab1-4c62-83b5-7f9e48ee56ea', subjective_importance_as_inclusion_basis, conventional).
narrative_ontology:cs_reference_frame('0c833210-4ab1-4c62-83b5-7f9e48ee56ea', quality_filter_framework).
narrative_ontology:cs_drift_state('0c833210-4ab1-4c62-83b5-7f9e48ee56ea', contemporary_platform_era, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('0c833210-4ab1-4c62-83b5-7f9e48ee56ea', '').
narrative_ontology:cs_kernel_id(notability_guidelines__deletionist_reading, notability_guidelines).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(notability_guidelines__deletionist_reading, encyclopedia_readership).
narrative_ontology:constraint_beneficiary(notability_guidelines__deletionist_reading, wikimedia_foundation).
narrative_ontology:constraint_beneficiary(notability_guidelines__deletionist_reading, biography_subjects).
narrative_ontology:constraint_victim(notability_guidelines__deletionist_reading, good_faith_creators_of_marginal_topics).
narrative_ontology:constraint_victim(notability_guidelines__deletionist_reading, oral_knowledge_communities).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(notability_guidelines__deletionist_reading, biography_subjects).
narrative_ontology:constraint_vindicates(notability_guidelines__deletionist_reading, encyclopedia_is_not_an_indiscriminate_collection).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Volunteers who patrol new pages and deletion listings, nominate articles, and argue keep or delete. Their collective judgment calibrates what the written standard means in practice, and the process gives their views standing in the community. They gain influence over the commons's contents and spend unpaid hours reading policy and checking sources; they can stop at any time, but many stay because the work is part of how they understand their role in the project.
narrative_ontology:constraint_stakeholder(notability_guidelines__deletionist_reading, afd_participants, agenda_setter,
    organized, biographical, mobile, global).

% Hold the technical authority to delete, restore, protect, and block. They read deletion discussions, weigh arguments against policy, and close them, and they answer to the community and to the Arbitration Committee for contested closes. The role carries the actual coercive action of the standard, since pages disappear when they act, along with the workload of a corps whose numbers are shrinking; they are bound by the policy text and cannot freely walk away without abandoning the role's duties.
narrative_ontology:constraint_stakeholder(notability_guidelines__deletionist_reading, administrator_closers, agenda_setter,
    institutional, generational, constrained, global).

% Arrive at articles, not at processes. They receive a main space filtered by the standard: fewer promotional pages, fewer unverifiable biographies, more consistent sourcing. Nothing flows from them to the process except indirect legitimacy; they can leave for any other knowledge source at no cost, and most never see a deletion discussion.
narrative_ontology:constraint_stakeholder(notability_guidelines__deletionist_reading, encyclopedia_readership, beneficiary,
    moderate, biographical, mobile, global).

% Write about subjects whose documentation is thin: local figures, non-Anglophone topics, technical niches, subjects whose sources are offline or in archives. They carry the burden of demonstrating coverage, often discover the deletion process only after their page is nominated, and lose their labor when the article is removed. Their exits are to stop writing, to write elsewhere, or to spend more uncompensated time defending pages.
narrative_ontology:constraint_stakeholder(notability_guidelines__deletionist_reading, good_faith_creators_of_marginal_topics, payer,
    powerless, biographical, constrained, global).

% Hold knowledge transmitted without the independent written secondary coverage the standard requires. They are not present in deletion discussions or policy debates; their knowledge enters the commons only through outsiders who write about them, and it can be removed when those outsiders' documentation is judged insufficient. They bear the cost of an evidentiary bar calibrated to written, archived sources and have no seat from which to contest it in its own terms.
narrative_ontology:constraint_stakeholder(notability_guidelines__deletionist_reading, oral_knowledge_communities, payer,
    powerless, generational, trapped, global).
narrative_ontology:stakeholder_secondary_role(notability_guidelines__deletionist_reading, oral_knowledge_communities, excluded).

% Hosts the platform and carries legal exposure for what the main space publishes: biography, defamation, copyright. It benefits from a curation standard that limits liability and sustains the brand's credibility, though it neither writes nor closes deletions. It is bound to the platform's continuation and to the community's self-governance, which constrains unilateral changes it could make to the standard.
narrative_ontology:constraint_stakeholder(notability_guidelines__deletionist_reading, wikimedia_foundation, beneficiary,
    institutional, generational, constrained, global).

% Are the people that biographies document. Where an article on a private person is deleted they gain privacy and lose documentation; where one is kept they gain documentation and lose privacy, and they can be discussed in deletion debates they did not join. They cannot leave being the subject of a page or of its deletion discussion, and their participation is limited to the tools available to a non-editor.
narrative_ontology:constraint_stakeholder(notability_guidelines__deletionist_reading, biography_subjects, beneficiary,
    powerless, biographical, trapped, global).
narrative_ontology:stakeholder_secondary_role(notability_guidelines__deletionist_reading, biography_subjects, payer).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(notability_guidelines__deletionist_reading, diffuse).
narrative_ontology:fixing_cost_class(notability_guidelines__deletionist_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a single, checkable inclusion standard for an open commons: because anyone can add anything, the project needs a shared evidentiary bar (independent third-party coverage) that patrollers, closers, and creators can all apply, so that content decisions are auditable, reversible, and not reducible to any one editor's taste.
% TRANSFER_FUNCTION: Moves editorial labor and attention: contributor work is removed from the commons when it fails the bar, reader attention is redirected to content with external documentation, and adjudication authority over what counts as knowledge is transferred to the editors who run the deletion process and the administrators who close it.
% ABSENT_VOICES: Communities whose knowledge is transmitted orally or held in non-English, unarchived forms; article subjects who cannot edit and are represented by others; readers of removed niche topics, who never learn what was deleted. They would contest the source-dependence of the standard but are not seated in the discussions that decide it.
% DISAPPEARANCE_RATIONALE: If the notability standard and its deletion machinery vanished overnight, new-page patrol, deletion discussions, and draftification would lose their governing criterion; main space would rapidly fill with promotional and unverifiable pages, factions would fight over ad hoc criteria, and administrative effort would be reallocated to page-by-page edit wars. The encyclopedia's content profile would visibly change within months.
% FOUNDING_PROBLEM: An open wiki that anyone can edit fills with vanity pages, spam, original research, and unverifiable claims, turning a reference work into an indiscriminate directory and undermining its credibility as a source.
% FOUNDING_PROBLEM_CORROBORATION: New-page patrol logs, deletion-discussion volume, and the foundation's own research on deletion and editor retention corroborate that the founding problem was real and continuous. Deletionist editors and administrators attest it is still live; independent researchers, inclusionist editors, and systemic-bias studies attest that much of it is now handled by other mechanisms (edit filters, pending changes, conflict-of-interest policy) and that the standard's remaining costs fall unevenly across topic provenance and source language. No source outside the benefiting parties attests that the current form of the standard is the minimal necessary remedy.
narrative_ontology:disappearance_verdict(notability_guidelines__deletionist_reading, world_rearranges).
narrative_ontology:founding_problem_status(notability_guidelines__deletionist_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(notability_guidelines__deletionist_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(notability_guidelines__deletionist_reading, 'none', 1).
narrative_ontology:epsilon_provenance(notability_guidelines__deletionist_reading, 0.34, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(notability_guidelines__deletionist_reading_tests).
:- end_tests(notability_guidelines__deletionist_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at a moderate 0.34, rising gently across the interval: most exclusions target low-value content, but the burden of proof falls asymmetrically on creators, and the removal of unsourced but good-faith work is a real transfer. Suppression is 0.36: enforcement is real (pages are deleted, drafts rejected, editors blocked) but transparent and contestable, and many exits exist outside the commons (other wikis, draft space, user space). Theater is 0.28 and rising: a growing share of deletion activity is procedural ritual (perfunctory policy-citing votes, relisting churn, closes that ratify rather than judge) rather than substantive evaluation. Accessibility collapse is 0.42: once the standard is understood, alternatives inside the commons largely close, while alternatives outside it remain open. Resistance is 0.55: the standard is continuously contested by inclusionist editors, reform proposals, and arbitration cases. The three temporal series share one grid [0,4,8,12,16,20], so no metric is sampled at a point where another was not authored.
 *
 * PERSPECTIVAL GAP:
 *   The seats should compute differently. From the deletion participant's seat the standard is a craft of judgment they exercise and a source of standing; from the marginal-topic creator's seat the same machinery is an opaque tribunal that removes work after a week they may not know about; from the readership seat it is invisible because it works; from the biography subject's seat it is visibility management performed about them without them; from the excluded community's seat it is not experienced as a process at all, since there is no door to knock on in their own terms. The administrator's seat sits between: they perform the coercive act while being bound by the policy text and by the community's review of their closes.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries of the standing arrangement are readership (quality preservation), the hosting foundation (credibility and reduced legal exposure), and biography subjects (privacy protection when pages are removed). They should sit near the beneficiary end, with readers nearest (they pay nothing), the foundation slightly inward (it bears liability), and subjects more symmetric (deletion gives privacy and takes documentation). The declared victims are creators of marginal topics, who invest labor that can be removed and carry the sourcing burden (constrained exit, nearer the target end), and oral-knowledge communities, who have no seat and whose knowledge is excluded by an evidentiary bar calibrated to written archives (trapped, nearest the full-target end). Deletion participants and administrators are deliberately not declared as either: they exercise authority and carry unpaid labor at once, and since overrides are keyed to power atom rather than to a named seat, an override could not separate the foundation from the administrator corps. The atom-level fallback is therefore accepted rather than patched.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandatrophy question is whether the founding problem has been solved by other means while the institution persists. This reading says no: unverifiable, promotional, and original-research content is still generated in volume (now machine-generated too), and the standard remains the only general-purpose bar for main-space inclusion. The inclusionist reading says yes: edit filters, pending changes, blacklists, conflict-of-interest policy, and new-page patrol handle the flood, and what remains is the unequal distribution of who must prove themselves. The authored founding-problem status is contested and mandatrophy_resolved is false, with the open question recorded as an omega rather than decided by metric values. The classification matters because a pure-extraction label would misread a real coordination core, while a pure-coordination label would hide the asymmetric burden.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_boundary,
    'This constraint is the deletionist reading of the notability_guidelines kernel. Where exactly does the disagreement with the inclusionist and deliberative readings sit, and is it empirical or normative?',
    'Cross-reading comparison of the same standing arrangement under different Îµ assessments, plus outcome data by topic provenance, source language, and creator tenure; the normative half requires an explicit RfC on what the standard is for.',
    'If exclusion costs fall on identifiable communities, the reading''s no-victim account is an empirical claim that can fail; if costs are diffuse and mitigable by sourcing, the quality-filter account holds.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_boundary, conceptual, 'Whether the disagreement across kernel readings is empirical (who bears cost) or normative (what the standard is for).').

omega_variable(
    sourcing_bias_in_deletion_outcomes,
    'Do coverage-based deletion outcomes depend on topic provenance (Global South, oral knowledge, non-English documentation) rather than on content quality?',
    'Deletion outcome analysis joined to subject region and source language, compared against new-page patrol and draftification rates, plus subject-specific guideline coverage by region.',
    'Systematic dependence would show the standard''s cost is not confined to spam and vanity, converting part of the excluded set from ''justly filtered'' to ''victim-bearing'', and raising this reading''s authored extractiveness.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(sourcing_bias_in_deletion_outcomes, empirical, 'Whether the quality filter''s burdens track documentation availability rather than quality.').

omega_variable(
    inertia_vs_live_function,
    'Has the founding problem (spam, vanity, original research in an open wiki) been substantially solved by other means, leaving the standard as an inertial institution?',
    'Measure what fraction of deletions target promotional or unverifiable content that edit filters, pending changes, blacklists, and conflict-of-interest policy would have caught anyway; compare with wikis that have weaker notability standards but stronger patrolling.',
    'If mostly redundant, the constraint is closer to a degraded institution than a live coordination mechanism; if the standard still catches what nothing else does, the coordination account holds.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(inertia_vs_live_function, empirical, 'Whether the filter still does work no other mechanism does, or persists by inertia.').

omega_variable(
    afd_participation_concentration,
    'How concentrated is participation in deletion discussions? If a small cadre dominates nominations and votes, does the standard coordinate the commons or a subgroup''s taste?',
    'Distribution of deletion activity per editor and per topic, plus agreement rates between closers and participant majorities.',
    'High concentration weakens the community-coordination interpretation and raises the effective power of the agenda-setting seat; low concentration supports the standard as a genuinely shared filter.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(afd_participation_concentration, empirical, 'Whether the standard is administered by a broad community or a self-selected cadre.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(notability_guidelines__deletionist_reading, 0, 20).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(nota_tr_t0, notability_guidelines__deletionist_reading, theater_ratio, 0, 0.12).
narrative_ontology:measurement(nota_tr_t4, notability_guidelines__deletionist_reading, theater_ratio, 4, 0.15).
narrative_ontology:measurement(nota_tr_t8, notability_guidelines__deletionist_reading, theater_ratio, 8, 0.18).
narrative_ontology:measurement(nota_tr_t12, notability_guidelines__deletionist_reading, theater_ratio, 12, 0.22).
narrative_ontology:measurement(nota_tr_t16, notability_guidelines__deletionist_reading, theater_ratio, 16, 0.25).
narrative_ontology:measurement(nota_tr_t20, notability_guidelines__deletionist_reading, theater_ratio, 20, 0.28).

% Extraction over time
narrative_ontology:measurement(nota_be_t0, notability_guidelines__deletionist_reading, base_extractiveness, 0, 0.26).
narrative_ontology:measurement(nota_be_t4, notability_guidelines__deletionist_reading, base_extractiveness, 4, 0.28).
narrative_ontology:measurement(nota_be_t8, notability_guidelines__deletionist_reading, base_extractiveness, 8, 0.3).
narrative_ontology:measurement(nota_be_t12, notability_guidelines__deletionist_reading, base_extractiveness, 12, 0.32).
narrative_ontology:measurement(nota_be_t16, notability_guidelines__deletionist_reading, base_extractiveness, 16, 0.33).
narrative_ontology:measurement(nota_be_t20, notability_guidelines__deletionist_reading, base_extractiveness, 20, 0.34).

% Suppression requirement over time
narrative_ontology:measurement(nota_su_t0, notability_guidelines__deletionist_reading, suppression_requirement, 0, 0.26).
narrative_ontology:measurement(nota_su_t4, notability_guidelines__deletionist_reading, suppression_requirement, 4, 0.3).
narrative_ontology:measurement(nota_su_t8, notability_guidelines__deletionist_reading, suppression_requirement, 8, 0.34).
narrative_ontology:measurement(nota_su_t12, notability_guidelines__deletionist_reading, suppression_requirement, 12, 0.37).
narrative_ontology:measurement(nota_su_t16, notability_guidelines__deletionist_reading, suppression_requirement, 16, 0.38).
narrative_ontology:measurement(nota_su_t20, notability_guidelines__deletionist_reading, suppression_requirement, 20, 0.36).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(notability_guidelines__deletionist_reading, information_standard).
narrative_ontology:affects_constraint(notability_guidelines__deletionist_reading, notability_guidelines__inclusionist_reading).
narrative_ontology:affects_constraint(notability_guidelines__deletionist_reading, notability_guidelines__deliberative_reading).

% DUAL FORMULATION NOTE:
% Constraint family for kernel notability_guidelines: three readings of one persisting commitment (the notability standard). This story is the deletionist reading. The readings are linked rather than merged because each instantiates a structurally distinct constraint with its own Îµ: the same standing arrangement is assessed from different seats (OQ-26), so the family members are comparable but not interchangeable. The deletionist standard is upstream of its critiques in the sense that the inclusionist and deliberative positions are defined against the practice it establishes.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
