% ============================================================================
% CONSTRAINT STORY: notability_guidelines__deliberative_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-25
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_notability_guidelines__deliberative_reading, []).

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
    narrative_ontology:suppression_profile/2,
    narrative_ontology:coordination_type/2,
    constraint_indexing:constraint_classification/3,
    constraint_indexing:directionality_override/3,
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
 *   constraint_id: notability_guidelines__deliberative_reading
 *   human_readable: Wikipedia Notability Boundary as Perpetual Deliberation (AfD negotiation process)
 *   domain: digital commons governance / knowledge infrastructure / platform constitutionalism
 *
 * SUMMARY:
 *   Wikipedia's notability guideline (WP:N) is conventionally stated as a
 *   test: a topic merits an article if it has received significant coverage
 *   in reliable, independent secondary sources. This story is one reading of
 *   that kernel. The deliberative reading takes the guideline to be the
 *   standing record of a negotiation rather than a criterion applied to
 *   articles: the operative boundary is produced article by article at
 *   Articles for Deletion (AfD), revised through Requests for Comment, and
 *   reopened whenever a new source ecology (digital-native outlets,
 *   non-English databases, oral and community archives) makes the inherited
 *   line feel wrong. On this reading notability is an output of the process,
 *   not an input to it, and boundary negotiation is the mechanism by which
 *   the commons stays both open and legible. The arrangement is claimed as a
 *   governance scaffold: its legitimacy rests on the provisionality of every
 *   closure (deletion review, re-nomination, guideline amendment), not on the
 *   current rule text. The same structure can be read otherwise: the
 *   deletionist reading treats the standard as an epistemic quality filter,
 *   and the inclusionist reading treats it as a gatekeeping apparatus that
 *   excludes marginalized knowledge. Metrics below are authored from the
 *   deliberative seat and describe the arrangement's operation over the
 *   interval, not the reading's hopes for it.
 *
 * KEY AGENTS:
 *   - administrator_closers: agenda setters (organized power, mobile exit) who convert argument into binding boundary decisions
 *   - policy_fluent_editors: beneficiaries and secondary agenda setters (moderate power) whose citation fluency buys weight in the negotiation
 *   - article_subjects: targets (powerless, trapped) whose public footprint is adjudicated in a forum they are discouraged from entering
 *   - new_editors_without_policy_fluency: targets (powerless, constrained) whose work is the raw material of the negotiation and who mostly leave
 *   - wikimedia_foundation: beneficiary (institutional power, arbitrage exit) of a quality boundary it does not administer
 *   - article_readers: beneficiaries (powerless, mobile) of the curated commons, with no seat in the negotiation
 *   - underrepresented_knowledge_communities: excluded (powerless, constrained) because the evidentiary standard presupposes digitized, English-language sourcing
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(notability_guidelines__deliberative_reading, 0.55).
domain_priors:suppression_score(notability_guidelines__deliberative_reading, 0.5).
domain_priors:theater_ratio(notability_guidelines__deliberative_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(notability_guidelines__deliberative_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(notability_guidelines__deliberative_reading, suppression_requirement, 0.5).
narrative_ontology:constraint_metric(notability_guidelines__deliberative_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(notability_guidelines__deliberative_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(notability_guidelines__deliberative_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(notability_guidelines__deliberative_reading, scaffold).
narrative_ontology:human_readable(notability_guidelines__deliberative_reading, "Wikipedia Notability Boundary as Perpetual Deliberation (AfD negotiation process)").
narrative_ontology:topic_domain(notability_guidelines__deliberative_reading, "digital commons governance / knowledge infrastructure / platform constitutionalism").

domain_priors:requires_active_enforcement(notability_guidelines__deliberative_reading).
narrative_ontology:has_sunset_clause(notability_guidelines__deliberative_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(notability_guidelines__deliberative_reading, '34fa280e-6313-429e-b431-1cd41177884d').
narrative_ontology:cs_kernel_codification('34fa280e-6313-429e-b431-1cd41177884d', distributed).
narrative_ontology:cs_authority_grounding('34fa280e-6313-429e-b431-1cd41177884d', practice).
narrative_ontology:cs_interpretation_layer_present('34fa280e-6313-429e-b431-1cd41177884d').
narrative_ontology:cs_reading_relation('34fa280e-6313-429e-b431-1cd41177884d', notability_guidelines__deletionist_reading, coexists_with).
narrative_ontology:cs_reading_relation('34fa280e-6313-429e-b431-1cd41177884d', notability_guidelines__inclusionist_reading, influences).
narrative_ontology:cs_axiom('34fa280e-6313-429e-b431-1cd41177884d', foundational, notability_is_output_of_revisable_deliberation).
narrative_ontology:cs_axiom_status(notability_is_output_of_revisable_deliberation, holdable).
narrative_ontology:cs_axiom_grounding('34fa280e-6313-429e-b431-1cd41177884d', notability_is_output_of_revisable_deliberation, conventional).
narrative_ontology:cs_axiom('34fa280e-6313-429e-b431-1cd41177884d', secondary, exclusion_is_participation_defect_not_structural_gatekeeping).
narrative_ontology:cs_axiom_status(exclusion_is_participation_defect_not_structural_gatekeeping, holdable).
narrative_ontology:cs_axiom_grounding('34fa280e-6313-429e-b431-1cd41177884d', exclusion_is_participation_defect_not_structural_gatekeeping, empirically_contingent).
narrative_ontology:cs_reference_frame('34fa280e-6313-429e-b431-1cd41177884d', open_revisable_consensus_boundary).
narrative_ontology:cs_drift_state('34fa280e-6313-429e-b431-1cd41177884d', platform_era_afd_backlog, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('34fa280e-6313-429e-b431-1cd41177884d', '').
narrative_ontology:cs_kernel_id(notability_guidelines__deliberative_reading, notability_guidelines).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(notability_guidelines__deliberative_reading, wikimedia_foundation).
narrative_ontology:constraint_beneficiary(notability_guidelines__deliberative_reading, policy_fluent_editors).
narrative_ontology:constraint_beneficiary(notability_guidelines__deliberative_reading, article_readers).
narrative_ontology:constraint_victim(notability_guidelines__deliberative_reading, article_subjects).
narrative_ontology:constraint_victim(notability_guidelines__deliberative_reading, new_editors_without_policy_fluency).
narrative_ontology:constraint_vindicates(notability_guidelines__deliberative_reading, consensus_fallibilism).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Reads AfD threads, weighs policy citations against source evidence, and closes each discussion with a determination that binds the article's fate. Closures stack into precedent: a run of delete closures on a topic teaches nominators what will survive. Can stop closing at any time, and can be desysopped or sanctioned for bad closures, but cannot change the standard unilaterally.
narrative_ontology:constraint_stakeholder(notability_guidelines__deliberative_reading, administrator_closers, agenda_setter,
    organized, biographical, mobile, global).

% Knows the acronyms, the essay shortcuts, and the phrasing closers recognize. Drafts and amends the guideline at RfCs, nominates and defends at AfD. An argument from this seat carries more weight than an identical argument from a newcomer. Collects influence disproportionate to its numbers, and also spends the unpaid hours the process runs on.
narrative_ontology:constraint_stakeholder(notability_guidelines__deliberative_reading, policy_fluent_editors, beneficiary,
    moderate, biographical, mobile, global).
narrative_ontology:stakeholder_secondary_role(notability_guidelines__deliberative_reading, policy_fluent_editors, agenda_setter).

% Their biography, company, or work is argued over in public by strangers. Conflict-of-interest norms discourage them from joining the discussion, and any participation is read as advocacy. Whatever the outcome, the thread is durable and searchable; a deletion removes their public footprint from the commons while the debate record persists. They cannot opt out of being the topic.
narrative_ontology:constraint_stakeholder(notability_guidelines__deliberative_reading, article_subjects, payer,
    powerless, biographical, trapped, global).

% Write in good faith, find the article nominated, and arrive to defend it in plain language. A keep opinion without a policy citation is discounted or struck; the citation grammar has to be learned on the spot. Many leave Wikipedia after the experience, and the ones who stay usually learn to sound like the fluent editors. Their work is the raw material the boundary is negotiated over.
narrative_ontology:constraint_stakeholder(notability_guidelines__deliberative_reading, new_editors_without_policy_fluency, payer,
    powerless, biographical, constrained, global).

% Hosts the servers and carries the legal exposure for what the community keeps or deletes. Benefits from a volunteer-run quality boundary it does not have to administer. Can alter the negotiation indirectly by changing tools, terms, or platform features, but mostly declines to adjudicate content. Its exit is arbitrage: it could reconfigure the platform without leaving it.
narrative_ontology:constraint_stakeholder(notability_guidelines__deliberative_reading, wikimedia_foundation, beneficiary,
    institutional, generational, arbitrage, global).

% Read the resulting encyclopedia and never see the discussions that shaped it. Receive a curated commons, and inherit its gaps. Can read elsewhere at no cost, which is why the process's legitimacy matters more than its efficiency. Hold no seat in the negotiation.
narrative_ontology:constraint_stakeholder(notability_guidelines__deliberative_reading, article_readers, beneficiary,
    powerless, biographical, mobile, global).

% Hold bodies of knowledge whose sourcing is oral, non-English, or not digitized. The evidentiary standard asks for significant coverage in reliable sources, which measures the source ecology they happen to have. They would object that the negotiation treats their knowledge as unverifiable. Rarely in the room: participation presupposes English-language wiki fluency, free time, and familiarity with forum culture.
narrative_ontology:constraint_stakeholder(notability_guidelines__deliberative_reading, underrepresented_knowledge_communities, excluded,
    powerless, generational, constrained, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(notability_guidelines__deliberative_reading, diffuse).
narrative_ontology:fixing_cost_class(notability_guidelines__deliberative_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Aggregates dispersed judgments about source reliability and subject significance into per-article determinations, and keeps the inclusion boundary responsive to new source ecologies, without a central authority. It solves the collective-action problem of maintaining one shared standard across millions of articles and thousands of contributors.
% TRANSFER_FUNCTION: Moves unpaid labor and attention from participants into per-article verdicts; moves control over article survival (and the public visibility that rides on it) from article subjects into the community's custody; converts the deleted work of newcomers into examples that teach the citation grammar. Fluency buys weight in the conversion, not ownership of the product, which the readership consumes.
% ABSENT_VOICES: Article subjects are structurally discouraged from speaking by conflict-of-interest norms; contributors whose sourcing is oral, non-English, or not digitized rarely reach the discussion; readers never see it. They would object that significant coverage in reliable sources measures the source ecology they happen to have, not the significance of the knowledge.
% DISAPPEARANCE_RATIONALE: If WP:N and AfD vanished overnight, the boundary work would not stop; it would migrate to speedy deletion, proposed deletion, page protection, and edit warring, and the encyclopedia would either fill with unsourced promotional material or revert to arbitrary administrator fiat. The negotiation is load-bearing; only its venue is contingent.
% FOUNDING_PROBLEM: Wikipedia needed to decide what belongs in an encyclopedia anyone can edit, without a central authority, and without collapsing into either indiscriminacy or closedness.
% FOUNDING_PROBLEM_CORROBORATION: Outside the benefiting seats: peer-reviewed analyses of Wikipedia editor retention (the rise-and-decline literature) attest that deletion and reversion mechanisms correlate with newcomer departure; independent scholars of peer production and the Foundation's own community-health metrics attest that the problem recurs in new forms (paid editing, biographical harm, non-English sourcing). Deletionist and inclusionist participants attest opposite statuses, which is itself the contested state. No outside source attests this reading's specific claim that negotiation is the mechanism; that is an interpretation of the same evidence, recorded in the omega reading_contest_location.
narrative_ontology:disappearance_verdict(notability_guidelines__deliberative_reading, world_rearranges).
narrative_ontology:founding_problem_status(notability_guidelines__deliberative_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(notability_guidelines__deliberative_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(notability_guidelines__deliberative_reading, 'none', 1).
narrative_ontology:epsilon_provenance(notability_guidelines__deliberative_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(notability_guidelines__deliberative_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(notability_guidelines__deliberative_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(notability_guidelines__deliberative_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.55: the labor and exposure the process consumes are substantial, but its product is a public good most participants accept, so it is neither pure coordination nor pure extraction. Theater ratio is 0.45: a large share of AfD activity is citation ritual, pile-on opinion, and closure by summary judgment, yet closures causally determine outcomes and the guideline does adapt (notability sub-guidelines, source-reliability rulings), so the ratio stays below the substitution line but is rising. Suppression is 0.5: deletion is enforced (recreated pages are speedily deleted, titles are salted, canvassing is sanctioned) while voluntary exit and appeal remain available. Accessibility collapse is 0.45: once the machinery is understood, alternatives (deletion review, draftification, forking) persist but are costly to use. Resistance is 0.55: inclusionist pushback, subject complaints, and editor decline are real without displacing the process. The sunset claim is the reading's core: each closure is appealable, the guideline is amendable, draftification is time-limited. Whether that sunset ever fires is a separate question (omega scaffold_or_tangled_rope). The measurement series shares one grid (2001 to 2024, eight points) so every tracked metric is authored at every examined time; extraction and theatricality both rise as the process professionalizes.
 *
 * PERSPECTIVAL GAP:
 *   The seats do not see the same object. A closer sees a queue of arguments to weigh and a consensus to discern; a fluent participant sees a game of citation whose rules are learnable; a newcomer sees a verdict delivered in a vocabulary they do not speak; an article subject sees a tribunal about their life conducted by strangers; the Foundation sees a quality-control system it does not have to run; readers see nothing at all. The engine computes these divergences from power, exit, and role; the authored claim does not settle them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: the Foundation (quality and legal cover without administration, institutional power, arbitrage exit), policy-fluent editors (weight in boundary setting), and readers (a curated commons, no participation). Targets: article subjects (powerless, trapped, so the derivation places them nearest the full-target end because they cannot exit being the topic) and new editors without fluency (powerless, constrained: they can leave, and most do, but leaving costs them the work they came to contribute). The excluded community is structurally absent rather than coordinated. One override is declared: the moderate power atom is set to d = 0.45 because the only moderate seat, policy-fluent editors, appears as a beneficiary yet bears the unpaid labor the process runs on; the structural derivation from a beneficiary role with mobile exit would otherwise place them far too near the beneficiary end. Closers are organized-power agenda setters who also absorb labor and blame; no override is declared for them because their role already reads as administrative rather than target.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate of the notability boundary was to keep an open encyclopedia both open and coherent. The classification problem is that the same machinery delivers the coordination and the extraction, so the story can slide into either pure extraction or pure coordination depending on which evidence is admitted. The deliberative reading keeps both in view: it claims scaffold because the arrangement justifies itself by transition (every closure revisable), while the metrics record real enforcement and real costs, so the engine may compute a more extractive seat-level type. The receipt surface is authored independently: gains are diffuse - no seat captures the extraction's surplus; fluency buys weight, not ownership - and the cost of fixing the arrangement is prohibitive relative to any single fixer's capacity. That combination is the inertia signature the framework exists to detect, and it is exactly why the scaffold claim must be tested against the temporal series rather than asserted. If theater keeps rising while boundary outcomes stop responding to argument, the honest reclassification is theatrical maintenance; if costs persist when access is equalized, it is coordinate-and-extract. The omega variables record both possibilities.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    scaffold_or_tangled_rope,
    'Is the deliberative arrangement a transitional scaffold justified by its revisability, or a tangled rope that coordinates while extracting asymmetrically under active enforcement?',
    'Compare the extraction borne by payers when procedural access is equalized (for example, a trial period in which newcomers'' arguments receive the same closure weight as fluent editors''). If costs persist, the extraction is structural to the coordination; if they fall, it was a procedural defect.',
    'If tangled rope, the reading''s self-description as provisional coordination is a cover for a stable extraction regime and the sunset claim is aspirational rather than operative.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(scaffold_or_tangled_rope, conceptual, 'Claimed scaffold versus coordinate-and-extract structure.').

omega_variable(
    reading_contest_location,
    'Where is the disagreement among the deliberative, deletionist, and inclusionist readings located?',
    'Each sibling reading authors its own epsilon over the same referent (the standing AfD/WP:N arrangement). Comparing the family separates disagreement about mechanism (negotiation vs. filter vs. gatekeeping) from disagreement about value.',
    'Determines whether family members differ in structure or only in evaluation, and whether the scaffold claim is a description or a normative preference.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(reading_contest_location, conceptual, 'Committer structure: one kernel, three readings; the disagreement concerns what the mechanism is.').

omega_variable(
    participation_composition_effect,
    'Do AfD outcomes track argument quality, or participant composition and fluency?',
    'Statistical analysis of closure outcomes controlling for argument quality and participant set; comparison of discussions with matched arguments but different participants.',
    'If composition dominates, the negotiation is substantially ritual and the authored theater ratio is understated; if quality dominates, the scaffold claim gains support. A finding that outcomes no longer respond to argument at all would push the story toward theatrical maintenance.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(participation_composition_effect, empirical, 'Whether the negotiation is epistemic or demographic.').

omega_variable(
    blp_subject_cost_measurement,
    'What costs do article subjects, especially living persons, bear from public deletion deliberation?',
    'Interviews or surveys with subjects of kept and deleted articles; comparison of search visibility and harassment reports around AfD periods.',
    'If large, extraction is concentrated on the powerless seat, the directionality of article_subjects approaches full target, and the tangled-rope alternative is strengthened.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(blp_subject_cost_measurement, empirical, 'Unmeasured costs on the least powerful seat.').

omega_variable(
    suppression_internalized_vs_structural,
    'When newcomers leave after a deletion, is that suppression structural (barriers) or internalized (they conclude their work did not deserve to exist)?',
    'Follow-up with departed editors: whether they return when invited, and whether they report believing the deletion was correct.',
    'If internalized, effective suppression persists after procedural barriers are removed and is higher than the structural measure suggests.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_internalized_vs_structural, empirical, 'Structural versus internalized suppression mechanism.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(notability_guidelines__deliberative_reading, 2001, 2024).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(nota_tr_t2001, notability_guidelines__deliberative_reading, theater_ratio, 2001, 0.1).
narrative_ontology:measurement(nota_tr_t2004, notability_guidelines__deliberative_reading, theater_ratio, 2004, 0.15).
narrative_ontology:measurement(nota_tr_t2007, notability_guidelines__deliberative_reading, theater_ratio, 2007, 0.22).
narrative_ontology:measurement(nota_tr_t2010, notability_guidelines__deliberative_reading, theater_ratio, 2010, 0.3).
narrative_ontology:measurement(nota_tr_t2013, notability_guidelines__deliberative_reading, theater_ratio, 2013, 0.36).
narrative_ontology:measurement(nota_tr_t2017, notability_guidelines__deliberative_reading, theater_ratio, 2017, 0.42).
narrative_ontology:measurement(nota_tr_t2021, notability_guidelines__deliberative_reading, theater_ratio, 2021, 0.44).
narrative_ontology:measurement(nota_tr_t2024, notability_guidelines__deliberative_reading, theater_ratio, 2024, 0.45).

% Extraction over time
narrative_ontology:measurement(nota_be_t2001, notability_guidelines__deliberative_reading, base_extractiveness, 2001, 0.18).
narrative_ontology:measurement(nota_be_t2004, notability_guidelines__deliberative_reading, base_extractiveness, 2004, 0.28).
narrative_ontology:measurement(nota_be_t2007, notability_guidelines__deliberative_reading, base_extractiveness, 2007, 0.38).
narrative_ontology:measurement(nota_be_t2010, notability_guidelines__deliberative_reading, base_extractiveness, 2010, 0.45).
narrative_ontology:measurement(nota_be_t2013, notability_guidelines__deliberative_reading, base_extractiveness, 2013, 0.49).
narrative_ontology:measurement(nota_be_t2017, notability_guidelines__deliberative_reading, base_extractiveness, 2017, 0.52).
narrative_ontology:measurement(nota_be_t2021, notability_guidelines__deliberative_reading, base_extractiveness, 2021, 0.54).
narrative_ontology:measurement(nota_be_t2024, notability_guidelines__deliberative_reading, base_extractiveness, 2024, 0.55).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(notability_guidelines__deliberative_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(notability_guidelines__deliberative_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(notability_guidelines__deliberative_reading, notability_guidelines__deletionist_reading).
narrative_ontology:affects_constraint(notability_guidelines__deliberative_reading, notability_guidelines__inclusionist_reading).

% DUAL FORMULATION NOTE:
% Constraint family from one kernel (notability_guidelines): three readings share the referent, the standing WP:N/AfD arrangement, and differ in mechanism. This member (deliberative_reading) is linked to both siblings because its evidence (participation narrowing, citation ritual) is what the inclusionist reading cites and what the deletionist reading must answer. Each member authors its own epsilon; the family is compared, never averaged.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(notability_guidelines__deliberative_reading, moderate, 0.45).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
