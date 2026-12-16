% ============================================================================
% CONSTRAINT STORY: orthographic_legitimacy_kernel__continuity_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_orthographic_legitimacy_kernel__continuity_reading, []).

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
    narrative_ontology:measurement_basis/2,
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
 *   constraint_id: orthographic_legitimacy_kernel__continuity_reading
 *   human_readable: Orthographic Continuity as the Basis of Legitimacy (continuity reading of the orthographic legitimacy kernel)
 *   domain: political_linguistics/state_formation/commitment_systems
 *
 * SUMMARY:
 *   This story is one reading of the orthographic legitimacy kernel,
 *   instantiating the continuity reading: the claim that an orthographic
 *   order is legitimate only insofar as it preserves access to the
 *   historical, religious, and literary corpus a community inherits. Its
 *   paradigm case is the Turkish alphabet reform of 1928, which replaced the
 *   Arabic-based Ottoman script with a Latin alphabet and made public writing
 *   in the old script a criminal offence. The continuity reading does not
 *   dispute that mass literacy followed; it disputes that the ledger is
 *   thereby balanced. Post-reform generations are literate in a script that
 *   cannot read their grandparents, and the six-century corpus - Qur'anic
 *   commentary, divan poetry, court registers, waqf deeds, novels - survives
 *   as an archive for specialists. The reading emphasizes loss rather than
 *   extraction: it sees no profiteer, only an irreversible severance. The
 *   authored structural data record something more ambivalent, and the
 *   divergence between the reading's loss-narrative and the metrics is
 *   deliberate: there is a real coordination gain (one teachable, printable
 *   standard), there are concentrated beneficiaries (the state apparatus, the
 *   new literary class, the religious authority that became the only gate to
 *   the old corpus), and there is active enforcement behind the settlement.
 *   Whether the severance is best described as a loss with no capturer or as
 *   an extraction with a capturer is the central open question, carried as an
 *   omega. The reading is one of three: the modernist reading locates
 *   legitimacy in the rupture itself, and the instrumentalist reading locates
 *   it in measurable literacy and administrative efficiency.
 *
 * KEY AGENTS:
 *   - republican_state_apparatus: agenda setter and beneficiary (institutional/arbitrage) - wrote, enforces, and may revise the script settlement; collects administrative legibility
 *   - latin_script_literary_class: beneficiary (organized/constrained) - professional capital invested in the post-1928 canon
 *   - diyanet_religious_establishment: beneficiary and secondary agenda setter (institutional/arbitrage) - holds the only public path to Arabic-script literacy
 *   - post_reform_generations: primary target (powerless/trapped) - literate in a script severed from the inherited corpus
 *   - ottoman_corpus_scholarly_heirs: target (moderate/identity_locked) - a transmission niche without reproduction
 *   - religious_traditionalist_constituency: target (organized/constrained) - bore the coercive phase, now contests the curriculum
 *   - non_turkish_arabic_script_communities: excluded (powerless/trapped) - lost their writing systems to the same law
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(orthographic_legitimacy_kernel__continuity_reading, 0.32).
domain_priors:suppression_score(orthographic_legitimacy_kernel__continuity_reading, 0.45).
domain_priors:theater_ratio(orthographic_legitimacy_kernel__continuity_reading, 0.46).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(orthographic_legitimacy_kernel__continuity_reading, extractiveness, 0.32).
narrative_ontology:constraint_metric(orthographic_legitimacy_kernel__continuity_reading, suppression_requirement, 0.45).
narrative_ontology:constraint_metric(orthographic_legitimacy_kernel__continuity_reading, theater_ratio, 0.46).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(orthographic_legitimacy_kernel__continuity_reading, accessibility_collapse, 0.82).
narrative_ontology:constraint_metric(orthographic_legitimacy_kernel__continuity_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(orthographic_legitimacy_kernel__continuity_reading, tangled_rope).
narrative_ontology:human_readable(orthographic_legitimacy_kernel__continuity_reading, "Orthographic Continuity as the Basis of Legitimacy (continuity reading of the orthographic legitimacy kernel)").
narrative_ontology:topic_domain(orthographic_legitimacy_kernel__continuity_reading, "political_linguistics/state_formation/commitment_systems").

domain_priors:requires_active_enforcement(orthographic_legitimacy_kernel__continuity_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(orthographic_legitimacy_kernel__continuity_reading, '73132455-c220-456c-b93a-3b5f1c1681ec').
narrative_ontology:cs_kernel_codification('73132455-c220-456c-b93a-3b5f1c1681ec', fixed_text).
narrative_ontology:cs_authority_grounding('73132455-c220-456c-b93a-3b5f1c1681ec', lineage).
narrative_ontology:cs_interpretation_layer_present('73132455-c220-456c-b93a-3b5f1c1681ec').
narrative_ontology:cs_reading_relation('73132455-c220-456c-b93a-3b5f1c1681ec', orthographic_legitimacy_kernel__modernist_reading, forecloses).
narrative_ontology:cs_reading_relation('73132455-c220-456c-b93a-3b5f1c1681ec', orthographic_legitimacy_kernel__instrumentalist_reading, influences).
narrative_ontology:cs_axiom('73132455-c220-456c-b93a-3b5f1c1681ec', foundational, historical_corpus_access_grounds_legitimacy).
narrative_ontology:cs_axiom_status(historical_corpus_access_grounds_legitimacy, holdable).
narrative_ontology:cs_axiom_grounding('73132455-c220-456c-b93a-3b5f1c1681ec', historical_corpus_access_grounds_legitimacy, deontological).
narrative_ontology:cs_axiom('73132455-c220-456c-b93a-3b5f1c1681ec', secondary, script_rupture_imposes_irreversible_transmission_loss).
narrative_ontology:cs_axiom_status(script_rupture_imposes_irreversible_transmission_loss, holdable).
narrative_ontology:cs_axiom_grounding('73132455-c220-456c-b93a-3b5f1c1681ec', script_rupture_imposes_irreversible_transmission_loss, empirically_contingent).
narrative_ontology:cs_reference_frame('73132455-c220-456c-b93a-3b5f1c1681ec', living_corpus_transmission).
narrative_ontology:cs_drift_state('73132455-c220-456c-b93a-3b5f1c1681ec', post_reform_century, gap(practice_drift, severe, false)).
narrative_ontology:cs_created_at('73132455-c220-456c-b93a-3b5f1c1681ec', '').
narrative_ontology:cs_kernel_id(orthographic_legitimacy_kernel__continuity_reading, orthographic_legitimacy_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(orthographic_legitimacy_kernel__continuity_reading, republican_state_apparatus).
narrative_ontology:constraint_beneficiary(orthographic_legitimacy_kernel__continuity_reading, latin_script_literary_class).
narrative_ontology:constraint_beneficiary(orthographic_legitimacy_kernel__continuity_reading, diyanet_religious_establishment).
narrative_ontology:constraint_victim(orthographic_legitimacy_kernel__continuity_reading, post_reform_generations).
narrative_ontology:constraint_victim(orthographic_legitimacy_kernel__continuity_reading, ottoman_corpus_scholarly_heirs).
narrative_ontology:constraint_victim(orthographic_legitimacy_kernel__continuity_reading, religious_traditionalist_constituency).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Wrote the 1928 alphabet law, criminalized public writing in the Arabic-based script, built the school system that teaches only the Latin alphabet, and decides through curriculum whether Ottoman is available at all. It relaxed the ban on religious Arabic instruction after 1950 and has adjusted the rules repeatedly since. It holds the option to change the settlement and collects the administrative dividend of a population that can read what the state writes.
narrative_ontology:constraint_stakeholder(orthographic_legitimacy_kernel__continuity_reading, republican_state_apparatus, agenda_setter,
    institutional, generational, arbitrage, national).
narrative_ontology:stakeholder_secondary_role(orthographic_legitimacy_kernel__continuity_reading, republican_state_apparatus, beneficiary).

% Writers, publishers, journalists, and academics whose reputations and incomes are invested in the post-1928 canon. They do not run the settlement but they defend it publicly. Learning Ottoman costs them years and returns nothing professionally, so even though the old corpus sits in public archives, leaving the new canon is expensive for them.
narrative_ontology:constraint_stakeholder(orthographic_legitimacy_kernel__continuity_reading, latin_script_literary_class, beneficiary,
    organized, biographical, constrained, national).

% The state religious authority, founded in 1924, administers mosque instruction, imam-hatip schools, and theology faculties - the only public institutions that still teach the Arabic script. It operates under state supervision and holds both scripts at once, which lets it move between them. The severance raises the value of its position: it is the gate through which the old corpus can still be reached.
narrative_ontology:constraint_stakeholder(orthographic_legitimacy_kernel__continuity_reading, diyanet_religious_establishment, beneficiary,
    institutional, generational, arbitrage, national).
narrative_ontology:stakeholder_secondary_role(orthographic_legitimacy_kernel__continuity_reading, diyanet_religious_establishment, agenda_setter).

% Everyone schooled after 1928. They gained mass literacy in a script that prints cheaply - the reform's real coordination gain - and inherited a six-century written tradition they cannot read: divan poetry, court registers, waqf deeds, Qur'anic commentary, their own grandparents' documents. Recovering it takes years of specialized study the school system does not offer. They have no vote on the script and no practical way out of the limit.
narrative_ontology:constraint_stakeholder(orthographic_legitimacy_kernel__continuity_reading, post_reform_generations, payer,
    powerless, biographical, trapped, national).

% Ottomanists, calligraphers, archivists, and the descendants of the ulema and scribal class. Their institutions were closed or absorbed in 1924-1928, and their professional identity is constituted through the corpus. They now work in universities, archives, museums, and mosque schools - niches that preserve transmission without reproducing it. Leaving would mean abandoning what defines them; staying means token budgets and a narrow audience. Their transliteration work is what keeps the severance from surfacing as an open crisis.
narrative_ontology:constraint_stakeholder(orthographic_legitimacy_kernel__continuity_reading, ottoman_corpus_scholarly_heirs, payer,
    moderate, biographical, identity_locked, national).

% Practicing Muslims for whom the Arabic script is the script of the Qur'an rather than a heritage preference. They bore the coercive phase - bans, arrests, the Turkish-language call to prayer between 1932 and 1950 - and now operate in a partly permissive environment where Arabic is taught for worship but Ottoman is not taught at all. They can object publicly, and do, but they cannot make the corpus readable for anyone else.
narrative_ontology:constraint_stakeholder(orthographic_legitimacy_kernel__continuity_reading, religious_traditionalist_constituency, payer,
    organized, generational, constrained, national).

% Kurdish, Arabic, and Persian speakers whose written languages used the same banned script. The 1928 law removed their writing from public life along with Ottoman Turkish, and Kurdish writing was prohibited explicitly in the following decade. They would have objected to the reform's whole framing, were not consulted, and were not admitted to the conversation later.
narrative_ontology:constraint_stakeholder(orthographic_legitimacy_kernel__continuity_reading, non_turkish_arabic_script_communities, excluded,
    powerless, biographical, trapped, regional).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(orthographic_legitimacy_kernel__continuity_reading, republican_state_apparatus).
narrative_ontology:fixing_cost_class(orthographic_legitimacy_kernel__continuity_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a single written standard for a whole polity: one alphabet taught in every school, set in one type case, shared by administration, press, commerce, and record-keeping - coordinating literacy across a population that had been overwhelmingly illiterate in a script controlled by a small scribal class.
% TRANSFER_FUNCTION: Moves control over the written word from the religious-scribal establishment to the state school system and its credentialed graduates; moves access to the pre-1928 corpus from a literate elite and its oral clients to a narrow specialist class; and moves the cost onto later generations as an inheritance they cannot read.
% ABSENT_VOICES: Kurdish, Arabic, and Persian speakers were never consulted and lost their writing systems to the same law. Also absent: the pre-1928 dead, who cannot object, and the corpus itself, which cannot speak in a script no one reads. The unlettered rural majority had the least say and the most to gain from the reform.
% DISAPPEARANCE_RATIONALE: If the settlement vanished overnight, every school, printing house, archive catalogue, legal form, and street sign would have to change, and the literate population would be illiterate in a day. The coordination function is real - which is why the continuity reading argues about access rather than about restoring the Arabic script wholesale.
% FOUNDING_PROBLEM: The early Republic faced a population that was roughly nine-tenths illiterate, a written register far removed from spoken Turkish, a printing and administrative apparatus dependent on a scribal class, and an imperial-religious order from which the new state wanted a decisive break.
% FOUNDING_PROBLEM_CORROBORATION: Literacy statistics corroborate that the problem was real: about 10% before 1928, above 90% by the 2000s. No party outside the benefiting set attests that the settlement is still required for literacy - comparative evidence from Japan, Korea, Israel, and Arabic-script states shows mass literacy is achievable in other scripts. That the severance imposes a large cost is attested by Ottomanists, archivists, calligraphers, and religious scholars, all outside the state-beneficiary set, though the size of the cost is disputed.
narrative_ontology:disappearance_verdict(orthographic_legitimacy_kernel__continuity_reading, world_rearranges).
narrative_ontology:founding_problem_status(orthographic_legitimacy_kernel__continuity_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(orthographic_legitimacy_kernel__continuity_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(orthographic_legitimacy_kernel__continuity_reading, 'none', 1).
narrative_ontology:epsilon_provenance(orthographic_legitimacy_kernel__continuity_reading, 0.32, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(orthographic_legitimacy_kernel__continuity_reading_tests).
:- end_tests(orthographic_legitimacy_kernel__continuity_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored low (0.32) not because the loss is small but because it is a stock rather than a flow: the severance happened once, and what continues is the maintenance of a pedagogical foreclosure, not a stream of rents. That is why the base_extractiveness series declines from 0.58 at the reform to 0.32 at the century mark while the accumulated loss compounds - each cohort inherits less. The theater ratio rises (0.12 to 0.46) because the reform's literacy justification was functional in 1928 and becomes increasingly performative as literacy saturates and comparative evidence (Japanese, Korean, Hebrew, and Arabic-script literacies) accumulates; what remains of the argument that the old script is unteachable is identity maintenance. Suppression declines from 0.90 to 0.45: the coercive phase (criminal bans, the Turkish call to prayer 1932-1950) relaxed after 1950, but pedagogical suppression persists because the school system still does not teach Ottoman. Accessibility collapse is high (0.82): the alternative has effectively closed - full return is not a live policy anywhere, and partial access requires years of specialized study. Resistance is 0.55: religious conservatives, Kurdish and Arabic speakers, and Ottomanist philologists push from different directions and rarely coalition. All three tracked metrics share one time grid so no row is backfilled from a story-level scalar.
 *
 * PERSPECTIVAL GAP:
 *   From the state's seat this is a literacy revolution with an administrative dividend; from the post-reform generation's seat it is an unreadable inheritance and a school career that never mentioned what was missing; from the scholarly heir's seat it is an identity wound dressed as a curriculum decision; from the Diyanet's seat it is an expanded gatekeeping role; from the Kurdish, Arabic, and Persian speaker's seat it is the same law that erased their writing. The engine computes these seats separately from power, exit, and role - the authored claim does not adjudicate among them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries receive low d (the state apparatus, the Latin-script literary class, the Diyanet): the settlement subsidizes their position. Victims receive high d (post-reform generations, trapped; the scholarly heirs, identity-locked; the religious constituency, constrained): the settlement costs them and they cannot arbitrage out. The state is both administrator and beneficiary - it holds the option to revise the rule and has exercised it - so it sits nearest the beneficiary end despite being the agenda setter. The Diyanet is the genuine arbitrageur: it operates in both scripts and gains from a severance it did not cause. The non-Turkish communities are excluded rather than coordinated; their exclusion is what the 1928 enforcement actually produced, and their directionality should sit near the target end despite their having no seat at the table.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandatrophy here is split. The reform's founding problem - mass illiteracy in a hard-to-mechanize script tied to a scribal class - is largely solved; the arrangement persists on identity grounds and institutional interest, which is why founding_problem_status is contested rather than live. The continuity apparatus, by contrast, is the atrophied one: Ottoman is taught as a niche, calligraphy as heritage, and the corpus is reproduced mainly through transliteration. I did not declare mandatrophy_resolved on the story because the script settlement still does genuine coordination work, so the declaration would overstate the case, while the continuity tradition's own institutions sit closer to vestige. The classification prevents the two errors the reading invites - mistaking the loss for pure extraction (no rent stream exists) and mistaking the coordination gain for full legitimacy (the coordination does not require the severance).
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    reading_committer_structure,
    'Where exactly does this reading disagree with its siblings - in the facts of the 1928 settlement, in the criterion of legitimacy, or in what counts as the cost?',
    'Structural comparison with orthographic_legitimacy_kernel__modernist_reading and orthographic_legitimacy_kernel__instrumentalist_reading. A sibling reading would change the declared beneficiary set: the modernist reading would keep the state as agenda setter but relocate legitimacy in the rupture itself, and the instrumentalist reading would re-declare post_reform_generations as beneficiaries rather than payers because their literacy is the measured outcome.',
    'If the disagreement is over the criterion rather than the facts, no further data can adjudicate between readings and the kernel is a genuine normative split; if it is over the facts (did the script change cause illiteracy, was the loss severe), evidence could move parties between readings.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(reading_committer_structure, conceptual, 'Records that this story is one reading of the orthographic legitimacy kernel and locates the disagreement.').

omega_variable(
    severance_as_loss_or_captured_extraction,
    'Is the post-1928 severance a loss with no capturer (mountain-like, epsilon near zero) or an extraction received by the state and the new literary class?',
    'Trace the clerical monopoly on writing before and after 1928: who could produce, read, and authenticate documents, and who can now.',
    'If there is no capturer, the constraint is a transmission barrier and the remedy is reparative pedagogy; if captured, it is a coordination-plus-extraction structure and the remedy is redistributive. This story authors epsilon = 0.32 - a flow measure - because the loss is a stock that compounds while the extraction rate declines.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(severance_as_loss_or_captured_extraction, conceptual, 'Whether the severance is best modelled as loss without a beneficiary or as extraction with one.').

omega_variable(
    ottoman_diglossia_and_pre_reform_literacy,
    'How much access did the pre-1928 arrangement actually provide, given roughly 10% literacy and a written register heavily Persianized and Arabicized?',
    'Historical literacy data, register-distance measures between Ottoman prose and spoken Turkish, and the social distribution of readers and of those read to.',
    'If access was already elite, the continuity reading''s loss is a loss to a narrow scholarly class rather than a mass dispossession, and the harm is smaller than the reading claims; if the scribal class served a broader oral-literate public through documents and recitation, the harm is larger.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(ottoman_diglossia_and_pre_reform_literacy, empirical, 'How much real access the old script regime delivered.').

omega_variable(
    suppression_coercive_or_pedagogical,
    'Is the constraint''s suppression now coercive or structural-pedagogical?',
    'Post-1950 legal relaxation shows coercion declined; test whether access would recover without coercion given that the school system still does not teach Ottoman.',
    'If structural, the exit stays trapped even in a permissive legal environment and suppression should be read as pedagogical rather than punitive; if coercive enforcement was the operative mechanism, removing the remaining restrictions would restore transmission.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(suppression_coercive_or_pedagogical, empirical, 'Whether the suppression that persists is enforcement or curriculum.').

omega_variable(
    barrier_and_regime_decomposition,
    'Are the script-transmission barrier (a fact about mutually unintelligible scripts) and the enforced Latin-script settlement one constraint or two?',
    'Epsilon-invariance test: assess the same story under two observables - years of study needed to read the corpus (barrier) versus who is denied curriculum access and who benefits (settlement). If epsilon differs sharply, decompose into two linked stories.',
    'The barrier component would classify as a natural limit with negligible extraction and near-total accessibility collapse; the settlement component classifies as coordination plus extraction. This story keeps them together and claims the latter; decomposition would split the claimed type.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(barrier_and_regime_decomposition, conceptual, 'Whether the physical transmission barrier and the script settlement are one constraint or two.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(orthographic_legitimacy_kernel__continuity_reading, 0, 96).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(orth_tr_t0, orthographic_legitimacy_kernel__continuity_reading, theater_ratio, 0, 0.12).
narrative_ontology:measurement_basis(orth_tr_t0, observed).
narrative_ontology:measurement(orth_tr_t16, orthographic_legitimacy_kernel__continuity_reading, theater_ratio, 16, 0.18).
narrative_ontology:measurement_basis(orth_tr_t16, observed).
narrative_ontology:measurement(orth_tr_t32, orthographic_legitimacy_kernel__continuity_reading, theater_ratio, 32, 0.25).
narrative_ontology:measurement_basis(orth_tr_t32, observed).
narrative_ontology:measurement(orth_tr_t48, orthographic_legitimacy_kernel__continuity_reading, theater_ratio, 48, 0.32).
narrative_ontology:measurement_basis(orth_tr_t48, observed).
narrative_ontology:measurement(orth_tr_t64, orthographic_legitimacy_kernel__continuity_reading, theater_ratio, 64, 0.38).
narrative_ontology:measurement_basis(orth_tr_t64, observed).
narrative_ontology:measurement(orth_tr_t80, orthographic_legitimacy_kernel__continuity_reading, theater_ratio, 80, 0.43).
narrative_ontology:measurement_basis(orth_tr_t80, observed).
narrative_ontology:measurement(orth_tr_t96, orthographic_legitimacy_kernel__continuity_reading, theater_ratio, 96, 0.46).
narrative_ontology:measurement_basis(orth_tr_t96, observed).

% Extraction over time
narrative_ontology:measurement(orth_be_t0, orthographic_legitimacy_kernel__continuity_reading, base_extractiveness, 0, 0.58).
narrative_ontology:measurement_basis(orth_be_t0, observed).
narrative_ontology:measurement(orth_be_t16, orthographic_legitimacy_kernel__continuity_reading, base_extractiveness, 16, 0.48).
narrative_ontology:measurement_basis(orth_be_t16, observed).
narrative_ontology:measurement(orth_be_t32, orthographic_legitimacy_kernel__continuity_reading, base_extractiveness, 32, 0.42).
narrative_ontology:measurement_basis(orth_be_t32, observed).
narrative_ontology:measurement(orth_be_t48, orthographic_legitimacy_kernel__continuity_reading, base_extractiveness, 48, 0.38).
narrative_ontology:measurement_basis(orth_be_t48, observed).
narrative_ontology:measurement(orth_be_t64, orthographic_legitimacy_kernel__continuity_reading, base_extractiveness, 64, 0.35).
narrative_ontology:measurement_basis(orth_be_t64, observed).
narrative_ontology:measurement(orth_be_t80, orthographic_legitimacy_kernel__continuity_reading, base_extractiveness, 80, 0.33).
narrative_ontology:measurement_basis(orth_be_t80, observed).
narrative_ontology:measurement(orth_be_t96, orthographic_legitimacy_kernel__continuity_reading, base_extractiveness, 96, 0.32).
narrative_ontology:measurement_basis(orth_be_t96, observed).

% Suppression requirement over time
narrative_ontology:measurement(orth_su_t0, orthographic_legitimacy_kernel__continuity_reading, suppression_requirement, 0, 0.9).
narrative_ontology:measurement_basis(orth_su_t0, observed).
narrative_ontology:measurement(orth_su_t16, orthographic_legitimacy_kernel__continuity_reading, suppression_requirement, 16, 0.82).
narrative_ontology:measurement_basis(orth_su_t16, observed).
narrative_ontology:measurement(orth_su_t32, orthographic_legitimacy_kernel__continuity_reading, suppression_requirement, 32, 0.68).
narrative_ontology:measurement_basis(orth_su_t32, observed).
narrative_ontology:measurement(orth_su_t48, orthographic_legitimacy_kernel__continuity_reading, suppression_requirement, 48, 0.6).
narrative_ontology:measurement_basis(orth_su_t48, observed).
narrative_ontology:measurement(orth_su_t64, orthographic_legitimacy_kernel__continuity_reading, suppression_requirement, 64, 0.55).
narrative_ontology:measurement_basis(orth_su_t64, observed).
narrative_ontology:measurement(orth_su_t80, orthographic_legitimacy_kernel__continuity_reading, suppression_requirement, 80, 0.49).
narrative_ontology:measurement_basis(orth_su_t80, observed).
narrative_ontology:measurement(orth_su_t96, orthographic_legitimacy_kernel__continuity_reading, suppression_requirement, 96, 0.45).
narrative_ontology:measurement_basis(orth_su_t96, observed).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(orthographic_legitimacy_kernel__continuity_reading, information_standard).
narrative_ontology:affects_constraint(orthographic_legitimacy_kernel__continuity_reading, orthographic_legitimacy_kernel__modernist_reading).
narrative_ontology:affects_constraint(orthographic_legitimacy_kernel__continuity_reading, orthographic_legitimacy_kernel__instrumentalist_reading).

% DUAL FORMULATION NOTE:
% Constraint family decomposition of the orthographic legitimacy kernel. This continuity reading sets the burden the sibling readings must answer: the modernist reading must show the rupture was legitimate in itself, and the instrumentalist reading must show the measured literacy gain outweighs the transmission loss. Each reading carries its own epsilon over the same standing arrangement (the post-1928 settlement), so comparison across the family is a comparison of readings, not of different constraints.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
