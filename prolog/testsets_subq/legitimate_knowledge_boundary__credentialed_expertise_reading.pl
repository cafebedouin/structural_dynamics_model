% ============================================================================
% CONSTRAINT STORY: legitimate_knowledge_boundary__credentialed_expertise_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_legitimate_knowledge_boundary__credentialed_expertise_reading, []).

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
 *   constraint_id: legitimate_knowledge_boundary__credentialed_expertise_reading
 *   human_readable: Credentialed Peer Review as the Legitimate Knowledge Boundary
 *   domain: epistemology/science and technology studies/political theory
 *
 * SUMMARY:
 *   This story instantiates the credentialed expertise reading of the
 *   legitimate knowledge boundary: legitimate knowledge is methodologically
 *   rigorous inquiry validated by credentialed peer review. The arrangement
 *   it describes is the contemporary apparatus of journals, editorial boards,
 *   funding panels, and credentialing committees that decides which claims
 *   enter the record and who is competent to produce them. This is one
 *   reading of a contested kernel, generated cleanly: the sibling readings
 *   are other constraints, not parts of this one. The reading's structural
 *   shape is high barriers to entry, centralized gatekeeping, asymmetric
 *   enforcement of methodological rigor, and consensus treated as a
 *   truth-proxy.
 *
 * KEY AGENTS:
 *   - editorial_boards_and_funding_panels: agenda setter (institutional/arbitrage) - administers the boundary and sets the criteria
 *   - established_credentialed_scholars: beneficiary (organized/mobile) - hold the credential and the deference it produces
 *   - journal_and_index_publishers: beneficiary (institutional/arbitrage) - own the certification brands and their revenue
 *   - knowledge_consuming_public: beneficiary and secondary payer (organized/constrained) - receives filtered knowledge, funds it, has no seat
 *   - early_career_researchers: payer (moderate/constrained) - supply the labor and bear the precarity
 *   - heterodox_and_interdisciplinary_scholars: payer (moderate/constrained) - judged by the paradigm they depart from
 *   - experiential_and_community_knowledge_holders: excluded (powerless/trapped) - knowers without a seat
 *   - science_studies_and_meta_research_scholars: analytical observer - study the arrangement's operation
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(legitimate_knowledge_boundary__credentialed_expertise_reading, 0.58).
domain_priors:suppression_score(legitimate_knowledge_boundary__credentialed_expertise_reading, 0.66).
domain_priors:theater_ratio(legitimate_knowledge_boundary__credentialed_expertise_reading, 0.34).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(legitimate_knowledge_boundary__credentialed_expertise_reading, extractiveness, 0.58).
narrative_ontology:constraint_metric(legitimate_knowledge_boundary__credentialed_expertise_reading, suppression_requirement, 0.66).
narrative_ontology:constraint_metric(legitimate_knowledge_boundary__credentialed_expertise_reading, theater_ratio, 0.34).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(legitimate_knowledge_boundary__credentialed_expertise_reading, accessibility_collapse, 0.7).
narrative_ontology:constraint_metric(legitimate_knowledge_boundary__credentialed_expertise_reading, resistance, 0.4).

% --- Constraint claim ---
narrative_ontology:constraint_claim(legitimate_knowledge_boundary__credentialed_expertise_reading, tangled_rope).
narrative_ontology:human_readable(legitimate_knowledge_boundary__credentialed_expertise_reading, "Credentialed Peer Review as the Legitimate Knowledge Boundary").
narrative_ontology:topic_domain(legitimate_knowledge_boundary__credentialed_expertise_reading, "epistemology/science and technology studies/political theory").

domain_priors:requires_active_enforcement(legitimate_knowledge_boundary__credentialed_expertise_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(legitimate_knowledge_boundary__credentialed_expertise_reading, '842a4a5f-6847-46d4-9425-cff468745f19').
narrative_ontology:cs_kernel_codification('842a4a5f-6847-46d4-9425-cff468745f19', formalized).
narrative_ontology:cs_authority_grounding('842a4a5f-6847-46d4-9425-cff468745f19', expertise).
narrative_ontology:cs_interpretation_layer_present('842a4a5f-6847-46d4-9425-cff468745f19').
narrative_ontology:cs_reading_relation('842a4a5f-6847-46d4-9425-cff468745f19', legitimate_knowledge_boundary__experiential_pluralism_reading, coexists_with).
narrative_ontology:cs_reading_relation('842a4a5f-6847-46d4-9425-cff468745f19', legitimate_knowledge_boundary__hybrid_coproduction_reading, influences).
narrative_ontology:cs_axiom('842a4a5f-6847-46d4-9425-cff468745f19', foundational, credentialed_peer_validation_is_necessary_for_legitimacy).
narrative_ontology:cs_axiom_status(credentialed_peer_validation_is_necessary_for_legitimacy, holdable).
narrative_ontology:cs_axiom_grounding('842a4a5f-6847-46d4-9425-cff468745f19', credentialed_peer_validation_is_necessary_for_legitimacy, conventional).
narrative_ontology:cs_axiom('842a4a5f-6847-46d4-9425-cff468745f19', foundational, expert_consensus_tracks_truth).
narrative_ontology:cs_axiom_status(expert_consensus_tracks_truth, holdable).
narrative_ontology:cs_axiom_grounding('842a4a5f-6847-46d4-9425-cff468745f19', expert_consensus_tracks_truth, empirically_contingent).
narrative_ontology:cs_reference_frame('842a4a5f-6847-46d4-9425-cff468745f19', credentialed_method_validation).
narrative_ontology:cs_drift_state('842a4a5f-6847-46d4-9425-cff468745f19', contemporary_replication_and_open_science_era, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('842a4a5f-6847-46d4-9425-cff468745f19', '').
narrative_ontology:cs_kernel_id(legitimate_knowledge_boundary__credentialed_expertise_reading, legitimate_knowledge_boundary).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(legitimate_knowledge_boundary__credentialed_expertise_reading, established_credentialed_scholars).
narrative_ontology:constraint_beneficiary(legitimate_knowledge_boundary__credentialed_expertise_reading, journal_and_index_publishers).
narrative_ontology:constraint_beneficiary(legitimate_knowledge_boundary__credentialed_expertise_reading, knowledge_consuming_public).
narrative_ontology:constraint_victim(legitimate_knowledge_boundary__credentialed_expertise_reading, early_career_researchers).
narrative_ontology:constraint_victim(legitimate_knowledge_boundary__credentialed_expertise_reading, heterodox_and_interdisciplinary_scholars).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(legitimate_knowledge_boundary__credentialed_expertise_reading, knowledge_consuming_public).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Selects reviewers, sets methodological checklists, and decides which submissions and grants pass. Administers the boundary between knowledge and non-knowledge, and can change the criteria, but is itself recruited from the credentialed population those criteria certify. Bears little of the arrangement's cost and can move among journals, panels, and institutions.
narrative_ontology:constraint_stakeholder(legitimate_knowledge_boundary__credentialed_expertise_reading, editorial_boards_and_funding_panels, agenda_setter,
    institutional, generational, arbitrage, global).

% Hold the credentials the arrangement issues. Their claims enter review presumed competent, and they receive invitations, editorial power, and deference. They perform review as unpaid labor but also exercise the gatekeeping that protects their standing; they can move among institutions while keeping the credential.
narrative_ontology:constraint_stakeholder(legitimate_knowledge_boundary__credentialed_expertise_reading, established_credentialed_scholars, beneficiary,
    organized, biographical, mobile, global).

% Own the venues and brand names through which certification flows, collecting subscription and article-processing revenue without conducting review themselves. Their position depends on the credential's scarcity value, and they could redeploy capital into other information businesses.
narrative_ontology:constraint_stakeholder(legitimate_knowledge_boundary__credentialed_expertise_reading, journal_and_index_publishers, beneficiary,
    institutional, generational, arbitrage, global).

% Receives claims already sorted by credibility and funds the research base through taxes. Absorbs the cost of unreviewed error when the filter fails and of processing charges passed through in prices. Has no seat at the standards table; the only exit is to distrust the whole output.
narrative_ontology:constraint_stakeholder(legitimate_knowledge_boundary__credentialed_expertise_reading, knowledge_consuming_public, beneficiary,
    organized, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(legitimate_knowledge_boundary__credentialed_expertise_reading, knowledge_consuming_public, payer).

% Need publications to obtain positions. They do much of the reviewing and revision labor, wait through long cycles, and have no appeal against an anonymous adverse judgment. Leaving academia is possible but costly; inside it their dependence on gatekeepers is close to total.
narrative_ontology:constraint_stakeholder(legitimate_knowledge_boundary__credentialed_expertise_reading, early_career_researchers, payer,
    moderate, biographical, constrained, global).

% Work whose methods do not match the disciplinary template. Reviewers are drawn from the paradigm their work challenges, so rigor is judged by the standard it departs from. They can conform, move to the margins, or leave; their work is often labeled low rigor without being shown wrong.
narrative_ontology:constraint_stakeholder(legitimate_knowledge_boundary__credentialed_expertise_reading, heterodox_and_interdisciplinary_scholars, payer,
    moderate, biographical, constrained, global).

% Hold practical, clinical, and community knowledge validated by sustained use rather than credentialed review. Their claims are admitted only when translated by a credentialed author, and they cannot sit on the panels that judge them. They would contest the boundary if they had a seat; they are structurally outside it.
narrative_ontology:constraint_stakeholder(legitimate_knowledge_boundary__credentialed_expertise_reading, experiential_and_community_knowledge_holders, excluded,
    powerless, generational, trapped, local).

% Study the arrangement's actual operation: reviewer reliability, gatekeeping effects, and the social production of consensus. They take no direct share of the extraction and publish in the same venues, though studies that challenge the arrangement meet higher review friction.
narrative_ontology:constraint_stakeholder(legitimate_knowledge_boundary__credentialed_expertise_reading, science_studies_and_meta_research_scholars, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(legitimate_knowledge_boundary__credentialed_expertise_reading, established_credentialed_scholars).
narrative_ontology:fixing_cost_class(legitimate_knowledge_boundary__credentialed_expertise_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Screens claims for methodological error, standardizes reporting, allocates credibility, and certifies who is competent to produce further claims, so a reader can trust a reviewed finding without re-deriving it.
% TRANSFER_FUNCTION: Moves deference, career access, grant funding, and publication revenue from early-career and uncredentialed producers to established gatekeepers and the publishers who own the review apparatus, in exchange for certification.
% ABSENT_VOICES: Experiential and community knowledge holders would contest the premise that validity must be certified by credentialed strangers; they are absent because speaking requires credentials the arrangement itself issues. Also underrepresented: scholars without institutional affiliation or article-processing funds, who cannot enter the review conversation at all.
% DISAPPEARANCE_RATIONALE: Hiring, tenure, grant allocation, and major publishers' revenue are all indexed to peer-reviewed publication; if the boundary vanished overnight, universities and funders would have to invent another allocation mechanism within a hiring cycle, and readers would temporarily lose the sorting that lets them treat a published claim differently from a preprint.
% FOUNDING_PROBLEM: At scale no reader can verify every claim; without a filter, fraud, error, and irreproducible work would be indistinguishable from reliable findings, and competence could not be certified among strangers.
% FOUNDING_PROBLEM_CORROBORATION: Meta-research and science-studies scholarship, from outside the beneficiary set, attest that peer review's reliability at catching error is modest while its gatekeeping effect is strong, and that the founding problem has partly shifted from filtering claims to allocating credibility. Editorial bodies and funders attest the filtering problem remains live with no accepted alternative. Community knowledge holders attest that the problem was never only filtering but also who is permitted to know.
narrative_ontology:disappearance_verdict(legitimate_knowledge_boundary__credentialed_expertise_reading, world_rearranges).
narrative_ontology:founding_problem_status(legitimate_knowledge_boundary__credentialed_expertise_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(legitimate_knowledge_boundary__credentialed_expertise_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(legitimate_knowledge_boundary__credentialed_expertise_reading, 'none', 1).
narrative_ontology:epsilon_provenance(legitimate_knowledge_boundary__credentialed_expertise_reading, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(legitimate_knowledge_boundary__credentialed_expertise_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(legitimate_knowledge_boundary__credentialed_expertise_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(legitimate_knowledge_boundary__credentialed_expertise_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The arrangement does two things at once, which is why it is authored as a tangled rope rather than a rope or a snare. It coordinates: submissions are screened for error, reporting is standardized, and a reader can treat a reviewed claim as more trustworthy than an unreviewed one without re-deriving it. It also extracts: the credential that certifies competence is issued by the same population it certifies, early-career researchers bear the labor and the precarity, heterodox work is judged by the paradigm it departs from, and publishers capture revenue from a brand built on unpaid review. Extractiveness (0.58) is moderate-high because the transfer is real but the coordination is not fictional; suppression (0.66) is higher because the arrangement controls access to jobs, funding, and publication, so alternatives are not merely unrewarded but structurally unavailable; accessibility_collapse (0.7) records that once the boundary is understood, non-credentialed knowledge is discounted rather than evaluated; resistance (0.4) records the real but partial counter-pressure from open science, preprints, and community-based research. Theater (0.34) is moderate: review does filter, but a growing share of activity (metrics, branding, salami-sliced publication) maintains the credential's scarcity rather than the knowledge it certifies. The measurement series are authored on one shared grid (0,10,20,30,40,50) so no metric is sampled on a different time base, and the final values equal the base_properties scalars.
 *
 * PERSPECTIVAL GAP:
 *   From the agenda-setter seat the arrangement is a genuine coordination achievement: someone must decide what counts, and the people best positioned to decide are those trained in the method. From the payer seats the same structure is a gate with no appeal, administered by anonymous judges drawn from their competitors. From the excluded seat the boundary does not appear as a decision procedure at all but as a wall: knowledge is admitted only after a credentialed intermediary translates it. The engine computes these as different seats over one structure; the authored claim does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   Established credentialed scholars and publishers are beneficiaries with easy exit, so they sit near the beneficiary end: the constraint subsidizes their authority and revenue. Early-career and heterodox scholars are victims with constrained exit, so they sit near the target end: the constraint extracts their labor and discounts their work. The public is a beneficiary with a secondary payer position, which places it near the middle. Experiential holders are excluded rather than positioned: their cost is real but unregistered by the arrangement's accounting, which is exactly what exclusion means.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem (filtering unreliable claims at scale) is contested rather than dead: the problem is real, but whether this arrangement still solves it better than alternatives is disputed. The classification keeps the two functions separate. Reading the arrangement as pure rope would hide the gatekeeping rents and the asymmetric exposure of early-career and heterodox scholars. Reading it as pure snare would erase the real screening work that makes a reviewed claim more trustworthy than an unreviewed one. If the screening function keeps atrophying while the credentialing function is maintained, the constraint drifts toward theatrical maintenance; the R5 status is left contested because the evidence supports both a live filtering problem and a shifted function.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_locus,
    'Is the constraint the methodological standard itself, or the credentialing institution that administers it? This reading takes the credentialing institution as primary.',
    'Compare cases where rigorous method is practiced outside credentialed institutions (citizen science, industry labs, community research) with cases where credentialed review operates on weak method, and observe which factor actually controls legitimacy judgments.',
    'If method is autonomous of the credential, the publisher and elite beneficiaries drop out and the constraint moves toward rope; if the credential controls legitimacy, the extraction structure stands as authored.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_locus, conceptual, 'Framing under-determination between method-as-standard and credential-as-gate.').

omega_variable(
    experiential_pluralism_counterfactual,
    'What would the experiential_pluralism sibling reading change structurally?',
    'Generate the sibling reading and diff the structural fields: the sibling admits experiential and community knowledge holders as beneficiaries with mobile exit, and treats method as one validator among several.',
    'Under the sibling''s structure epsilon falls and the beneficiary set widens; under this reading experiential holders stay excluded and trapped and extraction stays concentrated on the gatekeeping seats.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(experiential_pluralism_counterfactual, conceptual, 'Committer structure: the structural delta to the sibling reading.').

omega_variable(
    peer_review_reliability,
    'Does credentialed peer review filter error and irreproducibility better than the alternatives it displaces (preprints with post-publication review, open review, community validation)?',
    'Meta-research comparing error and retraction detection across review regimes, plus natural experiments from journals that adopted open or post-publication review.',
    'If peer review is no better than alternatives, the coordination half is mostly cover and the constraint moves toward snare; if it is substantially better, the extraction is partly the price of real coordination.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(peer_review_reliability, empirical, 'Whether the coordination function is real and superior to its alternatives.').

omega_variable(
    consensus_truth_proxy,
    'Is expert consensus a reliable proxy for truth, or does it track the paradigm commitments and interests of the credentialed community?',
    'Analysis of consensus reversals and of the lag between consensus and evidence, compared across differently structured gatekeeping regimes.',
    'If consensus is a weak truth-proxy, treating it as a criterion adds extraction beyond coordination; if strong, the arrangement is closer to coordination.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(consensus_truth_proxy, empirical, 'Whether consensus tracks truth or community commitments.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(legitimate_knowledge_boundary__credentialed_expertise_reading, 0, 50).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(legi_tr_t0, legitimate_knowledge_boundary__credentialed_expertise_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement(legi_tr_t10, legitimate_knowledge_boundary__credentialed_expertise_reading, theater_ratio, 10, 0.22).
narrative_ontology:measurement(legi_tr_t20, legitimate_knowledge_boundary__credentialed_expertise_reading, theater_ratio, 20, 0.26).
narrative_ontology:measurement(legi_tr_t30, legitimate_knowledge_boundary__credentialed_expertise_reading, theater_ratio, 30, 0.29).
narrative_ontology:measurement(legi_tr_t40, legitimate_knowledge_boundary__credentialed_expertise_reading, theater_ratio, 40, 0.32).
narrative_ontology:measurement(legi_tr_t50, legitimate_knowledge_boundary__credentialed_expertise_reading, theater_ratio, 50, 0.34).

% Extraction over time
narrative_ontology:measurement(legi_be_t0, legitimate_knowledge_boundary__credentialed_expertise_reading, base_extractiveness, 0, 0.44).
narrative_ontology:measurement(legi_be_t10, legitimate_knowledge_boundary__credentialed_expertise_reading, base_extractiveness, 10, 0.49).
narrative_ontology:measurement(legi_be_t20, legitimate_knowledge_boundary__credentialed_expertise_reading, base_extractiveness, 20, 0.53).
narrative_ontology:measurement(legi_be_t30, legitimate_knowledge_boundary__credentialed_expertise_reading, base_extractiveness, 30, 0.56).
narrative_ontology:measurement(legi_be_t40, legitimate_knowledge_boundary__credentialed_expertise_reading, base_extractiveness, 40, 0.57).
narrative_ontology:measurement(legi_be_t50, legitimate_knowledge_boundary__credentialed_expertise_reading, base_extractiveness, 50, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(legi_su_t0, legitimate_knowledge_boundary__credentialed_expertise_reading, suppression_requirement, 0, 0.48).
narrative_ontology:measurement(legi_su_t10, legitimate_knowledge_boundary__credentialed_expertise_reading, suppression_requirement, 10, 0.55).
narrative_ontology:measurement(legi_su_t20, legitimate_knowledge_boundary__credentialed_expertise_reading, suppression_requirement, 20, 0.6).
narrative_ontology:measurement(legi_su_t30, legitimate_knowledge_boundary__credentialed_expertise_reading, suppression_requirement, 30, 0.63).
narrative_ontology:measurement(legi_su_t40, legitimate_knowledge_boundary__credentialed_expertise_reading, suppression_requirement, 40, 0.65).
narrative_ontology:measurement(legi_su_t50, legitimate_knowledge_boundary__credentialed_expertise_reading, suppression_requirement, 50, 0.66).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(legitimate_knowledge_boundary__credentialed_expertise_reading, identity_coordination).
narrative_ontology:affects_constraint(legitimate_knowledge_boundary__credentialed_expertise_reading, legitimate_knowledge_boundary__experiential_pluralism_reading).
narrative_ontology:affects_constraint(legitimate_knowledge_boundary__credentialed_expertise_reading, legitimate_knowledge_boundary__hybrid_coproduction_reading).

% DUAL FORMULATION NOTE:
% This constraint is one member of the legitimate_knowledge_boundary family. The credentialed expertise reading (this story) treats the credentialed community as the validator; experiential pluralism widens the validator set to lived experience and community; hybrid co-production requires both. The epsilon values differ because the beneficiary and victim sets differ across readings: this reading keeps experiential holders excluded, while the siblings admit them. The three are linked rather than merged into one story, per the epsilon-invariance principle.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
