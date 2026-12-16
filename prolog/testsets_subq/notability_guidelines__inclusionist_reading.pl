% ============================================================================
% CONSTRAINT STORY: notability_guidelines__inclusionist_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-10
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_notability_guidelines__inclusionist_reading, []).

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
 *   constraint_id: notability_guidelines__inclusionist_reading
 *   human_readable: Wikipedia Notability Guideline as Structural Gatekeeping (Inclusionist Reading)
 *   domain: digital_commons_governance/knowledge_infrastructure
 *
 * SUMMARY:
 *   Wikipedia's notability guideline (WP:N) is one of the platform's
 *   constitutional texts: a topic merits a standalone article only if
 *   independent, reliable sources have covered it. This story is the
 *   inclusionist reading of that kernel. On this reading the apparatus is a
 *   gatekeeping structure whose operation correlates admissible knowledge
 *   with the publishing power of its origin: oral, indigenous, Global South,
 *   and non-institutionally credentialed knowledge is excluded not because it
 *   is untrue but because it has not passed through the institutions the
 *   guideline treats as reliable. The reading does not deny that a general
 *   encyclopedia needs an inclusion criterion; it denies that the present
 *   criterion's persistence is explained by the criterion's quality. The
 *   deletionist and deliberative readings are separate constraints over the
 *   same policy text, linked through the network section; this story is only
 *   the inclusionist reading and does not average across them.
 *
 * KEY AGENTS:
 *   - wikimedia_editorial_core: agenda setter (organized power, constrained exit) - administers WP:N through article patrol, speedy deletion, AfD closures, and deletion review
 *   - wikimedia_foundation: agenda setter and beneficiary (institutional power, constrained exit) - hosts the platform, funds bias research, delegates content policy
 *   - institutional_knowledge_producers: primary beneficiary (institutional power, mobile exit) - their output arrives pre-certified as reliable sourcing
 *   - legacy_academic_publishers: beneficiary (institutional power, mobile exit) - journals and indexes define the citable record
 *   - oral_knowledge_communities: primary target (powerless, trapped) - their knowledge has no print record and no seat in deletion debates
 *   - global_south_editors: target (powerless, constrained) - sourcing requirements are calibrated to collections they cannot reach
 *   - unaffiliated_subject_experts: target (moderate power, constrained) - expertise inadmissible in its own voice
 *   - underrepresented_topic_editors: target (moderate power, constrained) - contest deletion nominations for thinly sourced subjects
 *   - non_english_wikipedia_communities: excluded (organized power, constrained) - their source norms are subordinated to an English-language list
 *   - knowledge_equity_researchers: analytical observer (analytical power, analytical exit) - document disproportionate deletion
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(notability_guidelines__inclusionist_reading, 0.72).
domain_priors:suppression_score(notability_guidelines__inclusionist_reading, 0.68).
domain_priors:theater_ratio(notability_guidelines__inclusionist_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(notability_guidelines__inclusionist_reading, extractiveness, 0.72).
narrative_ontology:constraint_metric(notability_guidelines__inclusionist_reading, suppression_requirement, 0.68).
narrative_ontology:constraint_metric(notability_guidelines__inclusionist_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(notability_guidelines__inclusionist_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(notability_guidelines__inclusionist_reading, resistance, 0.58).

% --- Constraint claim ---
narrative_ontology:constraint_claim(notability_guidelines__inclusionist_reading, snare).
narrative_ontology:human_readable(notability_guidelines__inclusionist_reading, "Wikipedia Notability Guideline as Structural Gatekeeping (Inclusionist Reading)").
narrative_ontology:topic_domain(notability_guidelines__inclusionist_reading, "digital_commons_governance/knowledge_infrastructure").

domain_priors:requires_active_enforcement(notability_guidelines__inclusionist_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(notability_guidelines__inclusionist_reading, '2cc47fb6-2eab-443a-9ce4-d4ac5311eab9').
narrative_ontology:cs_kernel_codification('2cc47fb6-2eab-443a-9ce4-d4ac5311eab9', formalized).
narrative_ontology:cs_authority_grounding('2cc47fb6-2eab-443a-9ce4-d4ac5311eab9', extraction).
narrative_ontology:cs_interpretation_layer_present('2cc47fb6-2eab-443a-9ce4-d4ac5311eab9').
narrative_ontology:cs_reading_relation('2cc47fb6-2eab-443a-9ce4-d4ac5311eab9', notability_guidelines__deletionist_reading, coexists_with).
narrative_ontology:cs_reading_relation('2cc47fb6-2eab-443a-9ce4-d4ac5311eab9', notability_guidelines__deliberative_reading, influences).
narrative_ontology:cs_axiom('2cc47fb6-2eab-443a-9ce4-d4ac5311eab9', foundational, source_recognition_is_power_conditioned).
narrative_ontology:cs_axiom_status(source_recognition_is_power_conditioned, holdable).
narrative_ontology:cs_axiom_grounding('2cc47fb6-2eab-443a-9ce4-d4ac5311eab9', source_recognition_is_power_conditioned, empirically_contingent).
narrative_ontology:cs_axiom('2cc47fb6-2eab-443a-9ce4-d4ac5311eab9', secondary, knowledge_holders_are_authoritative_about_their_own_record).
narrative_ontology:cs_axiom_status(knowledge_holders_are_authoritative_about_their_own_record, holdable).
narrative_ontology:cs_axiom_grounding('2cc47fb6-2eab-443a-9ce4-d4ac5311eab9', knowledge_holders_are_authoritative_about_their_own_record, deontological).
narrative_ontology:cs_reference_frame('2cc47fb6-2eab-443a-9ce4-d4ac5311eab9', expansive_source_ontology).
narrative_ontology:cs_drift_state('2cc47fb6-2eab-443a-9ce4-d4ac5311eab9', contemporary_generative_content_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('2cc47fb6-2eab-443a-9ce4-d4ac5311eab9', '').
narrative_ontology:cs_kernel_id(notability_guidelines__inclusionist_reading, notability_guidelines).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(notability_guidelines__inclusionist_reading, institutional_knowledge_producers).
narrative_ontology:constraint_beneficiary(notability_guidelines__inclusionist_reading, legacy_academic_publishers).
narrative_ontology:constraint_victim(notability_guidelines__inclusionist_reading, oral_knowledge_communities).
narrative_ontology:constraint_victim(notability_guidelines__inclusionist_reading, global_south_editors).
narrative_ontology:constraint_victim(notability_guidelines__inclusionist_reading, unaffiliated_subject_experts).
narrative_ontology:constraint_victim(notability_guidelines__inclusionist_reading, underrepresented_topic_editors).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(notability_guidelines__inclusionist_reading, wikimedia_foundation).
narrative_ontology:constraint_vindicates(notability_guidelines__inclusionist_reading, credentialed_source_epistemology).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers notability through article patrol, speedy-deletion tagging, AfD nominations and closures, and deletion review. Justifies the apparatus as protecting verifiability and keeping the commons from filling with unverifiable self-promotion. Its members volunteer their labor and hold the policy memory that decides which topics survive; leaving the project means abandoning a stake in the encyclopedia they maintain.
narrative_ontology:constraint_stakeholder(notability_guidelines__inclusionist_reading, wikimedia_editorial_core, agenda_setter,
    organized, generational, constrained, global).

% Hosts the infrastructure and holds the trademark and fundraising relationship, while formally delegating content policy to the volunteer community. It funds research that documents systemic bias, yet has declined to impose a sourcing standard on the community. It collects reputational and financial benefit from the encyclopedia's standing as legitimate knowledge without bearing the cost of the exclusion the standing rests on.
narrative_ontology:constraint_stakeholder(notability_guidelines__inclusionist_reading, wikimedia_foundation, agenda_setter,
    institutional, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(notability_guidelines__inclusionist_reading, wikimedia_foundation, beneficiary).

% Universities, think tanks, museums, and government agencies whose publications arrive pre-certified as reliable sources. They do not administer the notability apparatus and rarely appear in deletion debates, but their output is the currency the apparatus accepts, so every citation cycle reconfirms their epistemic authority. Alternative forms of knowledge production do not compete with them on the same terms inside the encyclopedia, and they can walk away from Wikipedia without losing anything.
narrative_ontology:constraint_stakeholder(notability_guidelines__inclusionist_reading, institutional_knowledge_producers, beneficiary,
    institutional, generational, mobile, global).

% Commercial and society publishers whose journals, indexes, and paywalls define what the apparatus counts as a citable record. Their gatekeeping is upstream of Wikipedia's: a topic is notable when their record says so. They bear none of the enforcement cost and collect citation capital from every article that must cite them in order to survive.
narrative_ontology:constraint_stakeholder(notability_guidelines__inclusionist_reading, legacy_academic_publishers, beneficiary,
    institutional, generational, mobile, global).

% Communities whose knowledge is transmitted through speech, practice, and community memory rather than print. When their history appears in the encyclopedia it is usually mediated by outsider ethnographers; when they edit directly, their testimony is treated as original research or a conflict of interest. The deletion of an article about their knowledge is not something they are notified of or invited to contest, and there is no comparable venue to move to.
narrative_ontology:constraint_stakeholder(notability_guidelines__inclusionist_reading, oral_knowledge_communities, payer,
    powerless, generational, trapped, regional).

% Editors working from places with thin library access, intermittent connectivity, and little institutional affiliation. Sourcing requirements are calibrated to collections they cannot reach, so their articles on local topics are deleted for lacking precisely what their location prevents them from obtaining. They can leave, but leaving cedes the record of their region to outsiders.
narrative_ontology:constraint_stakeholder(notability_guidelines__inclusionist_reading, global_south_editors, payer,
    powerless, biographical, constrained, global).

% Independent researchers, local historians, and practitioners who hold real knowledge of a topic but have no library proxy, no DOI-minting affiliation, and no press office. Their expertise is inadmissible in its own voice and counts only after passing through a credentialed venue. They carry the labor of hunting sources the apparatus will accept, and the frustration of having their topic deleted anyway.
narrative_ontology:constraint_stakeholder(notability_guidelines__inclusionist_reading, unaffiliated_subject_experts, payer,
    moderate, biographical, constrained, national).

% Experienced editors who work on subjects that are well documented in aggregate but thinly sourced per subject: women scientists, minority artists, non-Western philosophy. They contest AfD nominations repeatedly with mixed results, and they report that the same evidentiary standard is applied differently to topics inside the canon. They stay because leaving abandons the subjects.
narrative_ontology:constraint_stakeholder(notability_guidelines__inclusionist_reading, underrepresented_topic_editors, payer,
    moderate, biographical, constrained, global).

% Volunteers building encyclopedias in other languages, whose local sourcing norms are routinely subordinated to a reliable-sources list maintained largely by English-language editors. They would argue for a plural source ontology, but they are not in the room where the guideline is written; their content becomes notable upstream only once an English-language source has noticed it first.
narrative_ontology:constraint_stakeholder(notability_guidelines__inclusionist_reading, non_english_wikipedia_communities, excluded,
    organized, generational, constrained, global).

% Scholars and Wikimedia-commissioned researchers who measure deletion rates by topic, region, and author demographics. They document that articles on women, Global South topics, and indigenous subjects are nominated and deleted disproportionately, but their findings enter the community as reports and RfCs rather than as binding constraints on the apparatus.
narrative_ontology:constraint_stakeholder(notability_guidelines__inclusionist_reading, knowledge_equity_researchers, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(notability_guidelines__inclusionist_reading, institutional_knowledge_producers).
narrative_ontology:fixing_cost_class(notability_guidelines__inclusionist_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: A general encyclopedia must decide what belongs in it: without an inclusion criterion it becomes an indiscriminate mirror of everything anyone asserts. Notability, proxied by third-party coverage, is the mechanism by which the community answers 'has anyone other than the author found this worth recording?' and ties inclusion to verifiability.
% TRANSFER_FUNCTION: Moves epistemic authority and the labor of proof. The burden of demonstrating worth falls on editors and knowledge communities, who must convert what they know into what credentialed publishers have already printed; in the opposite direction citation capital and institutional authority flow to the academic and publishing sectors whose record defines the standard. The community's unpaid patrol labor is also converted into the encyclopedia's reputation.
% ABSENT_VOICES: The knowledge holders themselves: oral-tradition communities, non-English encyclopedias, and unaffiliated experts are rarely present in the AfD discussions that decide their topics. Those discussions run in English, in policy shorthand, over seven-day windows, and require source access to contest. They would argue for a plural source ontology if they were invited.
% DISAPPEARANCE_RATIONALE: If WP:N and its enforcement vanished overnight, the deletion apparatus would stop, thousands of marginal-topic articles would survive, the citation monopoly of the sourcing economy would loosen, and the editorial core would have to invent a different boundary criterion within weeks. The encyclopedia's content would change substantially, while the underlying need to distinguish verifiable from unverifiable content would remain.
% FOUNDING_PROBLEM: Early Wikipedia filled with vanity pages, spam, unverifiable claims, and topics no one had written about, and the community had no principled way to decide what belonged in a general encyclopedia.
% FOUNDING_PROBLEM_CORROBORATION: The editorial core attests that the problem is still live, citing spam, promotion, and now machine-generated content. Outside the beneficiary set, Wikimedia-commissioned bias research, academic deletion-pattern studies, and the testimony of Global South and indigenous-knowledge contributors attest that the apparatus now addresses a narrower problem than the one it was built for, while non-English encyclopedia communities attest that their sourcing norms are subordinated. No party disputes that indiscriminate inclusion was a real founding problem; the contest is whether the present apparatus still solves it or has become the thing it was built to prevent.
narrative_ontology:disappearance_verdict(notability_guidelines__inclusionist_reading, world_rearranges).
narrative_ontology:founding_problem_status(notability_guidelines__inclusionist_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(notability_guidelines__inclusionist_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(notability_guidelines__inclusionist_reading, 'none', 1).
narrative_ontology:epsilon_provenance(notability_guidelines__inclusionist_reading, 0.72, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(notability_guidelines__inclusionist_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(notability_guidelines__inclusionist_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(notability_guidelines__inclusionist_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored as the inclusionist reading sees the standing arrangement. Extractiveness is 0.72 because the sourcing requirement converts unpaid knowledge labor and community testimony into a record whose authority is owned upstream. Suppression is 0.68 because the mechanism works less by force than by removing alternatives - an article deleted from the dominant encyclopedia has no equivalent venue with comparable reach - and by making contestation require source access and policy fluency. Theater is 0.42 because the verifiability function is real, but a growing share of patrol and closure activity adjudicates source-status rather than truth. Accessibility collapse is 0.55 because alternatives such as other wikis and community archives exist yet are practically inaccessible at scale. Resistance is 0.58 because inclusionist editors, Wikimedia-funded researchers, and Global South communities actively contest nominations with mixed outcomes. The claimed type (snare) is the reading's structural claim, authored independently of these metrics; the tangled_rope alternative (real coordination plus asymmetric extraction) is the principal uncertainty and is carried in omegas rather than resolved by tuning. The temporal series share one six-point grid (0, 6, 12, 18, 24, 30): the sourcing regime has hardened over the interval through subject-specific notability standards, automated sourcing checks, and the arrival of machine-generated content, so extractiveness and suppression requirement rise together while theater rises more slowly. The cs_structure drift records the same history: practice has drifted substantially from an expansive source ontology, and the authority structure does not acknowledge the drift as drift.
 *
 * PERSPECTIVAL GAP:
 *   From the agenda-setter seat the same structure reads as stewardship: a volunteer community doing the unpaid work of keeping an encyclopedia verifiable, with the sourcing requirement as the only line between testimony and assertion. From the payer seats it reads as an enforced boundary they did not write and cannot appeal without adopting the gatekeeper's language. The engine computes this divergence from role, power, and exit declarations; no seat's perception is authored as a classification. The sharpest gap is between unaffiliated_subject_experts and the editorial core: the experts hold real knowledge and moderate standing, but only the core has the option of deciding what counts as evidence.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiary declarations set low d for institutional_knowledge_producers and legacy_academic_publishers: they collect epistemic authority from the arrangement without administering it, and they are mobile because their authority exists outside Wikipedia. Victim declarations set high d for oral_knowledge_communities and global_south_editors: they bear the costs, and their trapped or constrained exit options push them toward the full-target end. The editorial core is an agenda setter rather than a declared beneficiary; it pays labor and receives status, so it sits nearer the middle, distinguished from the payers by choosing the rule. The Foundation's position is dual and would sit between them if derived separately. No directionality overrides are declared: the structural derivation from roles plus exit options is expected to carry these relationships, and the residual ambiguity over whether the core or the institutional publishers capture the extraction is recorded as an omega and reflected in gain_flow.
 *
 * MANDATROPHY ANALYSIS:
 *   The arrangement is a hybrid at the level of the whole, and the corpus must not flatten that: WP:N does coordinate something real, namely deciding what belongs in a general reference work, and it does extract asymmetrically, since the burden of proof falls on those whose knowledge lacks credentialed documentation. The classification question is whether the coordination is the function and the extraction the overhead, or the extraction the function and the coordination the cover. The inclusionist reading answers the second; the deletionist reading answers the first; the deliberative reading holds that the distinction is renegotiated case by case. Because claimed type and metrics are authored independently, the engine can compute a seat-level pattern that disagrees with the claim, and that disagreement is the measurement: a structure whose payers are powerless and trapped while its beneficiaries are mobile and institutional does not produce consent even if it produces coordination. Mandatrophy resolution here means deciding whether the founding problem of indiscriminate inclusion is still live; the R5 fields record it as contested rather than dead, which is an honest refusal to resolve the question by assertion.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_under_determination,
    'This constraint is one reading of the notability_guidelines kernel. Would the deletionist or deliberative reading instantiate a structurally different constraint over the same policy text?',
    'Compare deletion outcomes with source availability for marginalized topics holding article quality fixed; if outcomes are predicted by source-credentialing rather than verifiability, the inclusionist reading is supported, and if outcomes track quality assessments, the deletionist reading is.',
    'Under the deletionist reading the same referent has much lower extractiveness and classifies as a coordination constraint; under the deliberative reading the seat divergence between discussants and closers dominates. This story''s claim is the inclusionist classification only.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_under_determination, conceptual, 'Committer under-determination: three readings of one notability kernel.').

omega_variable(
    coordination_extraction_severability,
    'Can an inclusion standard preserve the encyclopedia''s verifiability coordination without credentialing knowledge through institutional publishing?',
    'Natural experiments where projects adopted broader source ontologies (non-English Wikipedias accepting local newspapers, oral-history archives, community repositories) with measured quality and vandalism outcomes.',
    'If separable, the present apparatus is extraction riding on a coordination function (snare). If inseparable, part of the measured extraction is the price of coordination (tangled_rope) and the claim should be revised.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(coordination_extraction_severability, conceptual, 'Whether WP:N''s coordination and extraction components are structurally separable.').

omega_variable(
    founding_problem_liveness_under_generative_flood,
    'With machine-generated text now cheap, is the indiscriminate-inclusion problem the guideline was built for more live than ever, and does that shift the classification toward scaffold or rope?',
    'Measure the share of deleted content that is machine-generated spam versus human-authored marginalized-topic content; if deletions overwhelmingly target spam the enforcement serves the founding problem, if they target the latter it serves exclusion.',
    'If the founding problem is live and the apparatus targets it, the constraint is a strained coordination mechanism rather than a snare; if the apparatus targets marginalized knowledge while citing spam, the snare classification strengthens.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(founding_problem_liveness_under_generative_flood, empirical, 'Whether the founding problem remains live in the generative-content era.').

omega_variable(
    suppression_structural_vs_internalized,
    'Is the suppression experienced by marginalized contributors structural (deletions, sourcing barriers) or internalized (preemptive self-censorship, adopting the gatekeeper''s judgment that one''s topic is not notable)?',
    'Post-exit trajectory: whether contributors who leave for other platforms or archives continue to apply the notability standard to their own work, plus surveys of topics never created versus topics deleted.',
    'If internalized, effective suppression is higher than the structural measure suggests, since the constraint travels with the contributor after exit, and the constraint classifies nearer the full-target end.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_structural_vs_internalized, empirical, 'Structural versus internalized suppression mechanism.').

omega_variable(
    beneficiary_capture_location,
    'Does the extraction accrue to institutional knowledge producers, whose record is validated as the standard, or to the editorial core, whose members hold the authority to define knowledge?',
    'Trace who converts the constraint into durable capital: citation advantage for indexed publications, career and status returns for core editors, or revenue for publishers.',
    'If the core captures, gain_flow should name wikimedia_editorial_core and the constraint reads more like a governance rent; if institutional producers capture, the gatekeeping serves an external knowledge hierarchy.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(beneficiary_capture_location, empirical, 'Where the constraint''s gains are received.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(notability_guidelines__inclusionist_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(nota_tr_t0, notability_guidelines__inclusionist_reading, theater_ratio, 0, 0.1).
narrative_ontology:measurement(nota_tr_t6, notability_guidelines__inclusionist_reading, theater_ratio, 6, 0.16).
narrative_ontology:measurement(nota_tr_t12, notability_guidelines__inclusionist_reading, theater_ratio, 12, 0.24).
narrative_ontology:measurement(nota_tr_t18, notability_guidelines__inclusionist_reading, theater_ratio, 18, 0.3).
narrative_ontology:measurement(nota_tr_t24, notability_guidelines__inclusionist_reading, theater_ratio, 24, 0.36).
narrative_ontology:measurement(nota_tr_t30, notability_guidelines__inclusionist_reading, theater_ratio, 30, 0.42).

% Extraction over time
narrative_ontology:measurement(nota_be_t0, notability_guidelines__inclusionist_reading, base_extractiveness, 0, 0.4).
narrative_ontology:measurement(nota_be_t6, notability_guidelines__inclusionist_reading, base_extractiveness, 6, 0.5).
narrative_ontology:measurement(nota_be_t12, notability_guidelines__inclusionist_reading, base_extractiveness, 12, 0.57).
narrative_ontology:measurement(nota_be_t18, notability_guidelines__inclusionist_reading, base_extractiveness, 18, 0.63).
narrative_ontology:measurement(nota_be_t24, notability_guidelines__inclusionist_reading, base_extractiveness, 24, 0.68).
narrative_ontology:measurement(nota_be_t30, notability_guidelines__inclusionist_reading, base_extractiveness, 30, 0.72).

% Suppression requirement over time
narrative_ontology:measurement(nota_su_t0, notability_guidelines__inclusionist_reading, suppression_requirement, 0, 0.42).
narrative_ontology:measurement(nota_su_t6, notability_guidelines__inclusionist_reading, suppression_requirement, 6, 0.5).
narrative_ontology:measurement(nota_su_t12, notability_guidelines__inclusionist_reading, suppression_requirement, 12, 0.56).
narrative_ontology:measurement(nota_su_t18, notability_guidelines__inclusionist_reading, suppression_requirement, 18, 0.61).
narrative_ontology:measurement(nota_su_t24, notability_guidelines__inclusionist_reading, suppression_requirement, 24, 0.65).
narrative_ontology:measurement(nota_su_t30, notability_guidelines__inclusionist_reading, suppression_requirement, 30, 0.68).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(notability_guidelines__inclusionist_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(notability_guidelines__inclusionist_reading, notability_guidelines__deletionist_reading).
narrative_ontology:affects_constraint(notability_guidelines__inclusionist_reading, notability_guidelines__deliberative_reading).

% DUAL FORMULATION NOTE:
% WP:N is a single policy text that decomposes into three structurally distinct readings: deletionist (quality filter, low extraction), deliberative (negotiation process, moderate extraction, high seat divergence), and inclusionist (gatekeeping apparatus, high extraction). They share a referent but not an epsilon; each is a separate constraint linked here. This story is the inclusionist reading.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
