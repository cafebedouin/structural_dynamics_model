% ============================================================================
% CONSTRAINT STORY: living_language_status__native_generation_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_living_language_status__native_generation_reading, []).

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
 *   constraint_id: living_language_status__native_generation_reading
 *   human_readable: Native Generational Transmission as the Criterion of a Living Language
 *   domain: sociolinguistics/religious_studies/nationalism_studies
 *
 * SUMMARY:
 *   This story is one reading of the living_language_status kernel: the
 *   native_generation_reading holds that a language is living only when
 *   native speakers transmit it generationally as a mother tongue in daily
 *   life, and that liturgical recitation without child learners is the
 *   preservation of a corpse. It is the criterion behind the Hebrew revival's
 *   ideology, Irish and Welsh school language policy, prayer-call language
 *   politics in Turkey, and the operational frameworks of UNESCO,
 *   Ethnologue/EGIDS, and ISO 639-3. The reading's structural delta: it
 *   confers legitimacy on secular nationalist movements that ground
 *   sovereignty in a vernacular nation, and it withdraws recognition from
 *   communities whose inherited language lives in ritual, scripture, and
 *   scholarship (Syriac and other Aramaic churches, Coptic, Ge'ez, Sanskrit
 *   pandit traditions, Latin-Mass communities, pre-revival Hebrew religious
 *   society). Îµ is moderate rather than high because the criterion does
 *   track the strongest empirical predictor of language loss and is not mere
 *   cover. The sibling readings (liturgical_preservation_reading,
 *   literary_continuity_reading) are separate constraints with separate Îµ,
 *   not alternative measurements of this one.
 *
 * KEY AGENTS:
 *   - secular_nationalist_movement: beneficiary and secondary agenda_setter (organized/mobile) - gains legitimacy from the vernacular criterion
 *   - state_language_planners: agenda_setter (institutional/constrained) - administers the classification through census, schooling, and statute
 *   - liturgical_only_communities: payer (moderate/constrained) - receive the death verdict while their use continues
 *   - clergy_liturgical_reciters: payer (organized/identity_locked) - carry the register and are classified as non-speakers
 *   - vernacular_dialect_families: payer (powerless/constrained) - perform the transmission the criterion claims to measure, in varieties it devalues
 *   - heritage_diaspora_members: excluded (moderate/constrained) - classified before they can contest
 *   - academic_sociolinguists: analytical observer (analytical/analytical) - build and criticize the frameworks
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(living_language_status__native_generation_reading, 0.48).
domain_priors:suppression_score(living_language_status__native_generation_reading, 0.38).
domain_priors:theater_ratio(living_language_status__native_generation_reading, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(living_language_status__native_generation_reading, extractiveness, 0.48).
narrative_ontology:constraint_metric(living_language_status__native_generation_reading, suppression_requirement, 0.38).
narrative_ontology:constraint_metric(living_language_status__native_generation_reading, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(living_language_status__native_generation_reading, accessibility_collapse, 0.35).
narrative_ontology:constraint_metric(living_language_status__native_generation_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(living_language_status__native_generation_reading, tangled_rope).
narrative_ontology:human_readable(living_language_status__native_generation_reading, "Native Generational Transmission as the Criterion of a Living Language").
narrative_ontology:topic_domain(living_language_status__native_generation_reading, "sociolinguistics/religious_studies/nationalism_studies").

domain_priors:requires_active_enforcement(living_language_status__native_generation_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(living_language_status__native_generation_reading, 'c69fb923-41d4-46f6-9faf-31b924a78b5e').
narrative_ontology:cs_kernel_codification('c69fb923-41d4-46f6-9faf-31b924a78b5e', distributed).
narrative_ontology:cs_authority_grounding('c69fb923-41d4-46f6-9faf-31b924a78b5e', distributed).
narrative_ontology:cs_reading_relation('c69fb923-41d4-46f6-9faf-31b924a78b5e', living_language_status__liturgical_preservation_reading, forecloses).
narrative_ontology:cs_reading_relation('c69fb923-41d4-46f6-9faf-31b924a78b5e', living_language_status__literary_continuity_reading, influences).
narrative_ontology:cs_axiom('c69fb923-41d4-46f6-9faf-31b924a78b5e', foundational, mother_tongue_transmission_defines_vitality).
narrative_ontology:cs_axiom_status(mother_tongue_transmission_defines_vitality, holdable).
narrative_ontology:cs_axiom_grounding('c69fb923-41d4-46f6-9faf-31b924a78b5e', mother_tongue_transmission_defines_vitality, empirically_contingent).
narrative_ontology:cs_axiom('c69fb923-41d4-46f6-9faf-31b924a78b5e', foundational, ritual_recitation_without_l1_learners_is_not_vitality).
narrative_ontology:cs_axiom_status(ritual_recitation_without_l1_learners_is_not_vitality, holdable).
narrative_ontology:cs_axiom_grounding('c69fb923-41d4-46f6-9faf-31b924a78b5e', ritual_recitation_without_l1_learners_is_not_vitality, conventional).
narrative_ontology:cs_reference_frame('c69fb923-41d4-46f6-9faf-31b924a78b5e', maternal_transmission_baseline).
narrative_ontology:cs_drift_state('c69fb923-41d4-46f6-9faf-31b924a78b5e', contemporary_heritage_multilingual_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('c69fb923-41d4-46f6-9faf-31b924a78b5e', '').
narrative_ontology:cs_kernel_id(living_language_status__native_generation_reading, living_language_status).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(living_language_status__native_generation_reading, secular_nationalist_movement).
narrative_ontology:constraint_victim(living_language_status__native_generation_reading, liturgical_only_communities).
narrative_ontology:constraint_victim(living_language_status__native_generation_reading, vernacular_dialect_families).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(living_language_status__native_generation_reading, clergy_liturgical_reciters).
narrative_ontology:constraint_vindicates(living_language_status__native_generation_reading, mother_tongue_primacy_doctrine).
narrative_ontology:constraint_vindicates(living_language_status__native_generation_reading, linguistic_sovereignty_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Holds that a nation is constituted by its vernacular and that a language without child learners is a nation without a future. Campaigns for official status, state schooling, and census categories built on mother-tongue transmission; the Hebrew revival is its paradigm exhibit and standing proof. It gains legitimacy every time a language is certified living on this criterion, and loses nothing when a ritual community is certified dead. It could shift emphasis to a literary or heritage criterion without abandoning its project, which is why its relationship to any single criterion is mobile.
narrative_ontology:constraint_stakeholder(living_language_status__native_generation_reading, secular_nationalist_movement, beneficiary,
    organized, generational, mobile, national).
narrative_ontology:stakeholder_secondary_role(living_language_status__native_generation_reading, secular_nationalist_movement, agenda_setter).

% Ministries, census bureaus, standardization bodies, and international assessment programs that operationalize the criterion: they write the questions that decide who counts as a speaker, allocate school budgets and official status on the answers, and staff the committees that adjudicate. They present themselves as neutral technicians, but their jurisdiction, budgets, and authority grow with the criterion's reach. They are bound by legislation and international frameworks and cannot unilaterally change the classification.
narrative_ontology:constraint_stakeholder(living_language_status__native_generation_reading, state_language_planners, agenda_setter,
    institutional, generational, constrained, national).

% Communities whose inherited language is carried in ritual, scripture, and scholarship rather than in the household: Syriac and other Aramaic churches, Coptic Orthodox communities, Ethiopian Orthodox Ge'ez users, Sanskrit pandit traditions, Latin-Mass traditionalists, and pre-revival Hebrew religious society. Under the criterion they are classed as curators of a dead or dying language regardless of how continuous their use is. Recognition, school funding, and sometimes legal language status flow away from them; some have moved to vernacular liturgy and lost the register in the process, others have kept it at the cost of everyday relevance.
narrative_ontology:constraint_stakeholder(living_language_status__native_generation_reading, liturgical_only_communities, payer,
    moderate, civilizational, constrained, global).

% Priests, cantors, and reciters whose competence is the living carrier of the liturgical register. Their expertise is reclassified from transmission to curation; they must answer census instruments as non-speakers while being the only people who can read the tradition's core texts. The register is the substance of their office, so abandoning it means abandoning the office - the lock is on the identity, not merely on the job.
narrative_ontology:constraint_stakeholder(living_language_status__native_generation_reading, clergy_liturgical_reciters, payer,
    organized, civilizational, identity_locked, global).

% Households that actually do transmit the language, often in a variety the standard does not recognize (Arabic dialects against Fusha, Javanese speech levels, regional Quechua or Welsh varieties against the standard). They perform the unpaid daily labor of transmission and are held responsible for its failure, while schools and standardization bodies devalue what is spoken at home. Their transmission is the very thing the criterion claims to measure, yet they have no seat at the table where the measure is set.
narrative_ontology:constraint_stakeholder(living_language_status__native_generation_reading, vernacular_dialect_families, payer,
    powerless, biographical, constrained, regional).

% Second- and third-generation members who keep the language in home ritual and community events without daily use. The criterion has already answered for them - not living, not speakers - so they are rarely consulted when the language's status is set, even though the classification determines whether they get classes, recognition, or funding at all.
narrative_ontology:constraint_stakeholder(living_language_status__native_generation_reading, heritage_diaspora_members, excluded,
    moderate, biographical, constrained, continental).

% Researchers who build the vitality frameworks (Fishman's GIDS, UNESCO's nine factors, Ethnologue's EGIDS, ISO 639-3). Neither the institutional gainer nor the institutional bearer, but their frameworks carry formal authority. They disagree among themselves about whether the binary is valid; many are the criterion's sharpest critics and many are its technical architects.
narrative_ontology:constraint_stakeholder(living_language_status__native_generation_reading, academic_sociolinguists, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(living_language_status__native_generation_reading, secular_nationalist_movement).
narrative_ontology:fixing_cost_class(living_language_status__native_generation_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared operational test for an otherwise elastic question - is a language living? Without one, every state, church, and community can assert vitality in its own interest. The test tracks the empirically strongest predictor of language loss (disruption of intergenerational transmission), which lets census bureaus, education ministries, and international protection programs coordinate on comparable categories.
% TRANSFER_FUNCTION: Moves legitimacy, official status, education budgets, and international recognition from communities whose use is ritual, classical, or non-daily to the vernacular nation-state and its certifying institutions; and within vernacular communities it moves authority from families and local varieties to the standardized register and the bodies that certify it.
% ABSENT_VOICES: Liturgical-only communities are spoken about more than heard in the forums that set vitality criteria; heritage diaspora members and sign-language communities would object that the mother-tongue-in-daily-life test silently encodes a hearing, family-based, spoken norm. They are absent because the criterion has already classified them as non-living, which removes their standing to contest the classification.
% DISAPPEARANCE_RATIONALE: If the criterion vanished overnight, census language questions, endangerment lists, school language policies, and official-language statutes would lose their operational basis: Aramaic, Coptic, Ge'ez, and Sanskrit communities would re-enter the category of living languages, protection funding would have to be reallocated on some other basis, and nationalist language projects would lose the yardstick that certifies their sovereignty. Daily transmission practices would not change instantly; the classification and the allocation built on it would.
% FOUNDING_PROBLEM: How to determine whether a language is living in a way that is comparable across communities and usable by states and international bodies for protection policy.
% FOUNDING_PROBLEM_CORROBORATION: Academic sociolinguistics corroborates the empirical core from outside the benefiting parties: intergenerational transmission remains the strongest predictor of loss in UNESCO's and Ethnologue's frameworks. Liturgical communities, classical-register scholars, and sign-language researchers contest the inference from predictor to verdict, attesting from their own seats that centuries of continuous ritual use preserve competence and identity; no party that benefits from the criterion attests that its binary is false, which is itself signal about where the corroboration comes from.
narrative_ontology:disappearance_verdict(living_language_status__native_generation_reading, world_rearranges).
narrative_ontology:founding_problem_status(living_language_status__native_generation_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(living_language_status__native_generation_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(living_language_status__native_generation_reading, 'none', 1).
narrative_ontology:epsilon_provenance(living_language_status__native_generation_reading, 0.48, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(living_language_status__native_generation_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(living_language_status__native_generation_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(living_language_status__native_generation_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored as descriptively true of the constraint's operation, independent of the claimed type. Îµ = 0.48 at the end of the interval: the criterion does real work (it identifies transmission disruption, the strongest predictor of loss) while transferring recognition and resources to the vernacular nation-state and to institutional certifiers. Suppression = 0.38: today mostly institutional (census categories, school language, funding formulas) rather than coercive, but historically coercive (prayer-call language bans, anti-religious campaigns, boarding-school punishment of indigenous languages, the Yiddish-Hebrew struggle). Theater = 0.30: some vitality assessment is performative - counts that never change allocation - but much is functional. Accessibility collapse = 0.35: alternatives (plural indices, heritage-speaker categories, sign-language recognition, liturgical continuity as a vitality dimension) are available and articulated. Resistance = 0.45: churches, classical scholars, and minority-language advocates push back, and some have won accommodations. The three series share ONE time grid (t = 0, 20, 40, 60, 80, 100, 120; roughly 1905-2025) so no metric's end-state value is substituted at earlier points: extractiveness and suppression both peak mid-century as state language regimes hardened, then decline as coercive enforcement gave way to classificatory administration and as multicultural frameworks added factors, with suppression falling faster than extractiveness.
 *
 * PERSPECTIVAL GAP:
 *   From the nationalist movement's seat the criterion is a rescue technology: it told a generation without a spoken language that it could have one, and it protects minorities from being told their language is safe while children stop learning it. From the liturgical community's seat the same criterion pronounces a verdict of death in advance and then withdraws the schools, recognition, and status that might have sustained the language - the verdict is partially self-fulfilling. From the transmitting family's seat it conscripts unpaid domestic labor and then devalues the variety actually spoken at home. From the planner's seat it is a technical mandate; from the academic's, a tractable proxy they did not necessarily endorse. The engine computes each seat's classification from the structural data; the authored claim adjudicates none of them.
 *
 * DIRECTIONALITY LOGIC:
 *   secular_nationalist_movement sits at the beneficiary end: it collects legitimacy, holds a mobile relationship to any particular criterion, and can shift to literary or heritage frames without abandoning its project. liturgical_only_communities and clergy_liturgical_reciters sit at the target end: they bear the verdict, and the clergy are identity-locked because the register is the substance of their office. vernacular_dialect_families are targets despite being the very transmitters the criterion claims to measure, because the standard they are judged against is not the variety they speak. state_language_planners are an institutional seat with a constrained exit; the structural derivation treats such a seat as roughly symmetric, but the planners' jurisdiction and budgets are constituted by the criterion, so an explicit override sets d = 0.35 (beneficiary-leaning). heritage_diaspora_members are classified before they can contest.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate was to make 'is this language living?' answerable in a comparable way, and that problem is contested rather than dead: it survives wherever policy actually directs resources to languages children still learn. Two misreadings are blocked. Reading this as pure extraction would ignore that transmission disruption really is the strongest predictor of loss and that the criterion has been used to defend minorities against states. Reading it as pure coordination would ignore that the recognition it distributes is distributed largely by and to states, that the communities receiving the death verdict have no standing to appeal it, and that the standard register often belongs to the same institutions that denounce the families' speech. The tangled-rope classification records both functions operating through the same structure, and requires active enforcement because the classification is maintained by census instruments, school systems, and legal language-status regimes rather than by natural fact.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This constraint is one reading of the living_language_status kernel: which structural element do the sibling readings disagree on, and what would change if a sibling were adopted?',
    'Hold the empirical facts about a community fixed and apply each reading''s criterion: native_generation (child learners), liturgical_preservation (continuous ritual use), literary_continuity (new work). Readings that disagree on identical facts are readings of one kernel, and the disagreement is located in the criterion, not in the evidence.',
    'If the kernel resolves toward liturgical preservation, this story''s payer seats become beneficiaries and its Îµ falls sharply; if toward native generation, the liturgical reading''s claim to vitality is foreclosed. Classification of any given community flips with the reading, which is why they are authored as separate constraints.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Kernel-reading location: the criterion, not the facts, is what the readings contest.').

omega_variable(
    institutional_transmission_durability,
    'Can a language remain fully functional for centuries on institutional transmission (temple, monastery, court, school) without family L1 learners?',
    'Comparative historical cases: Latin''s scholarly life, Sanskrit''s pandit transmission, Ge''ez and Coptic liturgical continuity, Tamil''s diglossic split. Measure whether new complex texts and new competent users are produced over long periods without household acquisition.',
    'If institutional transmission can sustain functionality indefinitely, the ''corpse'' verdict is premature and the cost imposed on liturgical communities is greater than the moderate Îµ records. If institutional transmission only preserves a fixed corpus, the reading''s empirical core strengthens.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(institutional_transmission_durability, empirical, 'Whether institutional transmission is preservation of a corpse or a slower form of vitality.').

omega_variable(
    diglossia_standard_ownership,
    'When a community transmits a vernacular variety while ''the language'' is identified with a classical standard (Arabic dialects vs. Fusha, Javanese levels, Katharevousa vs. Dhimotiki), who owns the language and which variety does the mother-tongue criterion count?',
    'Census and education data on which variety is actually acquired in the home, cross-referenced with which variety the state certifies and funds.',
    'If home varieties count, the criterion certifies abundant vitality and the liturgical register is a second language for everyone. If only the standard counts, native transmission of ''the language'' is near zero and the liturgical reading is vindicated from the opposite direction. Either way the binary collapses for diglossic communities.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(diglossia_standard_ownership, conceptual, 'Standard vs. vernacular ownership in diglossic speech communities.').

omega_variable(
    transmission_suppression_mechanism,
    'When families stop transmitting a language under stigma, is the suppression structural (schools, law, employment) or internalized (shame, self-blame, fusion of the home variety with backwardness)?',
    'Post-removal trajectory: if transmission resumes once coercive institutions are removed, suppression was structural; if it does not, the suppression has been internalized in the families themselves.',
    'If internalized, the constraint''s effective suppression is higher than the structural measure suggests, and the criterion is partly measuring the consequences of past coercion as if they were natural death - which raises the reading''s effective extraction.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(transmission_suppression_mechanism, empirical, 'Structural vs. internalized suppression of intergenerational transmission.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(living_language_status__native_generation_reading, 0, 120).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(livi_tr_t0, living_language_status__native_generation_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(livi_tr_t20, living_language_status__native_generation_reading, theater_ratio, 20, 0.24).
narrative_ontology:measurement(livi_tr_t40, living_language_status__native_generation_reading, theater_ratio, 40, 0.33).
narrative_ontology:measurement(livi_tr_t60, living_language_status__native_generation_reading, theater_ratio, 60, 0.38).
narrative_ontology:measurement(livi_tr_t80, living_language_status__native_generation_reading, theater_ratio, 80, 0.36).
narrative_ontology:measurement(livi_tr_t100, living_language_status__native_generation_reading, theater_ratio, 100, 0.32).
narrative_ontology:measurement(livi_tr_t120, living_language_status__native_generation_reading, theater_ratio, 120, 0.3).

% Extraction over time
narrative_ontology:measurement(livi_be_t0, living_language_status__native_generation_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(livi_be_t20, living_language_status__native_generation_reading, base_extractiveness, 20, 0.38).
narrative_ontology:measurement(livi_be_t40, living_language_status__native_generation_reading, base_extractiveness, 40, 0.47).
narrative_ontology:measurement(livi_be_t60, living_language_status__native_generation_reading, base_extractiveness, 60, 0.55).
narrative_ontology:measurement(livi_be_t80, living_language_status__native_generation_reading, base_extractiveness, 80, 0.54).
narrative_ontology:measurement(livi_be_t100, living_language_status__native_generation_reading, base_extractiveness, 100, 0.51).
narrative_ontology:measurement(livi_be_t120, living_language_status__native_generation_reading, base_extractiveness, 120, 0.48).

% Suppression requirement over time
narrative_ontology:measurement(livi_su_t0, living_language_status__native_generation_reading, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(livi_su_t20, living_language_status__native_generation_reading, suppression_requirement, 20, 0.45).
narrative_ontology:measurement(livi_su_t40, living_language_status__native_generation_reading, suppression_requirement, 40, 0.58).
narrative_ontology:measurement(livi_su_t60, living_language_status__native_generation_reading, suppression_requirement, 60, 0.62).
narrative_ontology:measurement(livi_su_t80, living_language_status__native_generation_reading, suppression_requirement, 80, 0.52).
narrative_ontology:measurement(livi_su_t100, living_language_status__native_generation_reading, suppression_requirement, 100, 0.44).
narrative_ontology:measurement(livi_su_t120, living_language_status__native_generation_reading, suppression_requirement, 120, 0.38).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(living_language_status__native_generation_reading, identity_coordination).
narrative_ontology:affects_constraint(living_language_status__native_generation_reading, living_language_status__liturgical_preservation_reading).
narrative_ontology:affects_constraint(living_language_status__native_generation_reading, living_language_status__literary_continuity_reading).

% DUAL FORMULATION NOTE:
% The living_language_status kernel decomposes into three readings with distinct Îµ and distinct beneficiary/victim sets: native_generation (this story), liturgical_preservation, and literary_continuity. They share the kernel's question but not its answer, and per the Îµ-invariance principle they are separate constraints rather than one constraint with a measurement parameter. This reading influences the other two because the mother-tongue criterion is the institutionally dominant instrument in census, schooling, and funding, which sets the environment in which the other readings are asserted.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(living_language_status__native_generation_reading, institutional, 0.35).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
