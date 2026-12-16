% ============================================================================
% CONSTRAINT STORY: kjv_text_1611__revisable_translation_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_kjv_text_1611__revisable_translation_reading, []).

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
 *   constraint_id: kjv_text_1611__revisable_translation_reading
 *   human_readable: KJV as Revisable Translation: Textual Criticism and the Vernacular Bible Market
 *   domain: religious/textual-criticism/theology
 *
 * SUMMARY:
 *   A vernacular Bible is not only a text; it is an arrangement of
 *   institutions, credentials, copyrights, and reading habits. This story
 *   follows one reading of the 1611 King James Version: the reading that
 *   treats it as historically important but improvable. On this reading the
 *   KJV's textual base rested on a small number of late Greek manuscripts,
 *   and since 1611 older witnesses and a much deeper knowledge of the
 *   biblical languages have changed what can be known about the original
 *   documents. The reading therefore holds that revision is justified, and
 *   its institutional embodiment is the modern critical-text and translation
 *   enterprise: editorial committees produce the base text, seminaries
 *   credential the interpreters, publishers sell the resulting translations,
 *   and vernacular agencies carry the method abroad. The constraint is not
 *   the KJV itself but the arrangement that keeps a translation tradition
 *   revisable; the question this story measures is who pays for that
 *   arrangement and who collects from it.
 *
 * KEY AGENTS:
 *   - critical_text_scholars: agenda setter and epistemic beneficiary (institutional/constrained) - edit the critical text and adjudicate variants
 *   - bible_publishing_houses: material beneficiary (powerful/mobile) - hold translation copyrights and capture the market
 *   - seminary_credentialing_institutions: institutional beneficiary (institutional/constrained) - reproduce the standards through credentialing
 *   - lay_congregants: payer and incidental beneficiary (powerless/constrained) - buy the translations and receive the text
 *   - local_pastors: payer (moderate/constrained) - must choose a pulpit text between seminary training and congregational preference
 *   - kjv_preferring_communities: excluded and paying (organized/identity_locked) - hold the received text and are characterized as schismatic or ignorant
 *   - global_vernacular_translators: downstream payer (moderate/constrained) - depend on metropolitan base texts and translation theory
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(kjv_text_1611__revisable_translation_reading, 0.42).
domain_priors:suppression_score(kjv_text_1611__revisable_translation_reading, 0.3).
domain_priors:theater_ratio(kjv_text_1611__revisable_translation_reading, 0.44).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(kjv_text_1611__revisable_translation_reading, extractiveness, 0.42).
narrative_ontology:constraint_metric(kjv_text_1611__revisable_translation_reading, suppression_requirement, 0.3).
narrative_ontology:constraint_metric(kjv_text_1611__revisable_translation_reading, theater_ratio, 0.44).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(kjv_text_1611__revisable_translation_reading, accessibility_collapse, 0.25).
narrative_ontology:constraint_metric(kjv_text_1611__revisable_translation_reading, resistance, 0.48).

% --- Constraint claim ---
narrative_ontology:constraint_claim(kjv_text_1611__revisable_translation_reading, tangled_rope).
narrative_ontology:human_readable(kjv_text_1611__revisable_translation_reading, "KJV as Revisable Translation: Textual Criticism and the Vernacular Bible Market").
narrative_ontology:topic_domain(kjv_text_1611__revisable_translation_reading, "religious/textual-criticism/theology").

domain_priors:requires_active_enforcement(kjv_text_1611__revisable_translation_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(kjv_text_1611__revisable_translation_reading, '74313f3f-e952-4168-9f19-2eb072247849').
narrative_ontology:cs_kernel_codification('74313f3f-e952-4168-9f19-2eb072247849', fixed_text).
narrative_ontology:cs_authority_grounding('74313f3f-e952-4168-9f19-2eb072247849', expertise).
narrative_ontology:cs_interpretation_layer_present('74313f3f-e952-4168-9f19-2eb072247849').
narrative_ontology:cs_reading_relation('74313f3f-e952-4168-9f19-2eb072247849', kjv_text_1611__exclusive_inspiration_reading, forecloses).
narrative_ontology:cs_reading_relation('74313f3f-e952-4168-9f19-2eb072247849', kjv_text_1611__functional_equivalence_reading, coexists_with).
narrative_ontology:cs_axiom('74313f3f-e952-4168-9f19-2eb072247849', foundational, manuscript_evidence_overrides_received_text).
narrative_ontology:cs_axiom_status(manuscript_evidence_overrides_received_text, holdable).
narrative_ontology:cs_axiom_grounding('74313f3f-e952-4168-9f19-2eb072247849', manuscript_evidence_overrides_received_text, empirically_contingent).
narrative_ontology:cs_axiom('74313f3f-e952-4168-9f19-2eb072247849', secondary, kjv_authority_is_historical_not_providential).
narrative_ontology:cs_axiom_status(kjv_authority_is_historical_not_providential, holdable).
narrative_ontology:cs_axiom_grounding('74313f3f-e952-4168-9f19-2eb072247849', kjv_authority_is_historical_not_providential, conventional).
narrative_ontology:cs_reference_frame('74313f3f-e952-4168-9f19-2eb072247849', revisable_scholarly_translation_framework).
narrative_ontology:cs_drift_state('74313f3f-e952-4168-9f19-2eb072247849', contemporary_english_bible_market, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('74313f3f-e952-4168-9f19-2eb072247849', '').
narrative_ontology:cs_kernel_id(kjv_text_1611__revisable_translation_reading, kjv_text_1611).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(kjv_text_1611__revisable_translation_reading, bible_publishing_houses).
narrative_ontology:constraint_beneficiary(kjv_text_1611__revisable_translation_reading, critical_text_scholars).
narrative_ontology:constraint_beneficiary(kjv_text_1611__revisable_translation_reading, seminary_credentialing_institutions).
narrative_ontology:constraint_victim(kjv_text_1611__revisable_translation_reading, lay_congregants).
narrative_ontology:constraint_victim(kjv_text_1611__revisable_translation_reading, local_pastors).
narrative_ontology:constraint_victim(kjv_text_1611__revisable_translation_reading, kjv_preferring_communities).
narrative_ontology:constraint_victim(kjv_text_1611__revisable_translation_reading, global_vernacular_translators).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(kjv_text_1611__revisable_translation_reading, lay_congregants).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Sit on the editorial committees that produce the critical Greek text and the major English translation committees. They adjudicate variant readings, write the apparatus, and their consensus defines the base text nearly every modern translation follows. Their standing depends on peer review, seminary appointments, and the credibility of the method; departing from the consensus means departing from the career.
narrative_ontology:constraint_stakeholder(kjv_text_1611__revisable_translation_reading, critical_text_scholars, agenda_setter,
    institutional, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(kjv_text_1611__revisable_translation_reading, critical_text_scholars, beneficiary).

% Hold the copyrights on modern translations and sell them into a market segmented by confessional identity, reading level, and format. They license the scholarly product, set the price, and decide which editions reach congregational shelves. Their cost of switching from one translation to another is low, which is why continuous edition production is worth more to them than any single text.
narrative_ontology:constraint_stakeholder(kjv_text_1611__revisable_translation_reading, bible_publishing_houses, beneficiary,
    powerful, biographical, mobile, global).

% Train and certify the people who will interpret and teach the text, reproduce the critical method across generations, and grant or withhold the credentials on which pastoral employment depends. They bear accreditation costs and are constrained by denominational politics, but they are the gate through which every interpreter passes.
narrative_ontology:constraint_stakeholder(kjv_text_1611__revisable_translation_reading, seminary_credentialing_institutions, beneficiary,
    institutional, generational, constrained, national).

% Buy the Bibles, receive whichever translation is announced from the pulpit, and absorb the price of each new edition. They gain an intelligible text in their own language and lose a stable one; their choice is bounded by what publishers stock and what their church adopts. Individually they have little power, and leaving one congregation usually lands them in another with the same shelf.
narrative_ontology:constraint_stakeholder(kjv_text_1611__revisable_translation_reading, lay_congregants, payer,
    powerless, biographical, constrained, local).
narrative_ontology:stakeholder_secondary_role(kjv_text_1611__revisable_translation_reading, lay_congregants, beneficiary).

% Must choose the pulpit Bible and the curriculum, balancing seminary formation against what the congregation will accept. They are blamed both for switching and for failing to switch, and they answer to a denomination, a board, and a pew. Their options are to stay with a familiar text, adopt a newer one, or carry several at once.
narrative_ontology:constraint_stakeholder(kjv_text_1611__revisable_translation_reading, local_pastors, payer,
    moderate, biographical, constrained, local).

% Hold the 1611 text as the received English Bible and worship from it. They are described by the surrounding institutions as ignorant or schismatic, are not represented on editorial committees, and bear the social cost of that classification. Their identity is fused with the text; leaving it would mean leaving the community and its reading of Scripture, not simply changing a book.
narrative_ontology:constraint_stakeholder(kjv_text_1611__revisable_translation_reading, kjv_preferring_communities, payer,
    organized, generational, identity_locked, national).
narrative_ontology:stakeholder_secondary_role(kjv_text_1611__revisable_translation_reading, kjv_preferring_communities, excluded).

% Translate into languages other than English, downstream of critical texts, lexicons, and translation theory produced by the English-speaking academy. They are paid poorly, depend on donor funding and on Western agencies, and have little voice in deciding the base text they render. Their work is where the method meets the largest number of readers.
narrative_ontology:constraint_stakeholder(kjv_text_1611__revisable_translation_reading, global_vernacular_translators, payer,
    moderate, biographical, constrained, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(kjv_text_1611__revisable_translation_reading, bible_publishing_houses).
narrative_ontology:fixing_cost_class(kjv_text_1611__revisable_translation_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Sustains a shared, philologically vetted base text and translation methodology so that English-speaking readers can have an accurate and intelligible Bible without each congregation redoing textual criticism; it also coordinates which manuscripts, lexicons, and translation theories count as evidence.
% TRANSFER_FUNCTION: Moves money and deference from congregants and pastors to publishers and credentialed scholars: purchasers pay for each new translation, and interpretive authority passes from the received text and its ecclesiastical custodians to the academic-critical establishment.
% ABSENT_VOICES: KJV-preferring communities and majority-text (Byzantine-priority) scholars sit on no editorial committee; they would argue that the critical text's eclecticism is a methodological choice rather than a neutral result, and that the translation market sells theological identities. Vernacular translators outside the Anglophone academy and the manuscript witnesses themselves are also not in the room.
% DISAPPEARANCE_RATIONALE: If the critical-text and translation enterprise vanished overnight, the editorial committees, the translation copyrights, the seminary curricula, and the donor-funded vernacular agencies would all have to be rebuilt. Readers would fall back on the KJV and on privately circulating texts. The rearrangement would not be catastrophic, but it would be immediate and would redistribute interpretive authority back toward ecclesiastical custody.
% FOUNDING_PROBLEM: In 1611 English readers needed a Bible in their own tongue; the KJV was made from the best manuscripts then available in England, the Textus Receptus tradition resting on a small number of late Greek witnesses. Since then older witnesses (Codex Sinaiticus, Vaticanus, the papyri) and a far deeper knowledge of Koine Greek and Hebrew have been recovered, which is the problem this reading says the KJV cannot solve on its own.
% FOUNDING_PROBLEM_CORROBORATION: The critical-edition committees attest the problem from inside the enterprise, publishing their apparatus and reasoning; historians of the book and independent philologists attest the 1611 situation from outside the benefiting parties, and media economists attest the modern translation market's segmentation. KJV-preferring communities dispute that the problem is a problem at all, holding the received text to be the answer rather than the defect.
narrative_ontology:disappearance_verdict(kjv_text_1611__revisable_translation_reading, world_rearranges).
narrative_ontology:founding_problem_status(kjv_text_1611__revisable_translation_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(kjv_text_1611__revisable_translation_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(kjv_text_1611__revisable_translation_reading, 'none', 1).
narrative_ontology:epsilon_provenance(kjv_text_1611__revisable_translation_reading, 0.42, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(kjv_text_1611__revisable_translation_reading_tests).
:- end_tests(kjv_text_1611__revisable_translation_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The claimed type is tangled_rope and the metrics are authored independently of that claim. Extractiveness is 0.42: the arrangement moves real value (money from purchasers, deference from congregations to credentialed specialists), but most of the daily activity is genuine philological work someone would have to do either way. Suppression is 0.30, lower than in an exclusive-inspiration regime, because this reading is anti-monopoly in the text itself: no one can stop you owning a KJV and the alternatives are on the shelf. What remains is soft coercion - hiring, tenure, publishing contracts, and the social cost of being identified with the wrong text. Theater is 0.44 and rising across the interval because the translation market rewards novelty as much as accuracy: revised editions are marketed as scholarly advances, and a share of edition churn is product differentiation. Accessibility collapse is 0.25: exits are abundant, which is why this reading is measurably less coercive than its siblings. Resistance is 0.48, carried almost entirely by KJV-preferring communities and majority-text scholars who reject the critical text's method. The temporal series share one grid (decade offsets from 1611): suppression declines as state-enforced uniformity gives way to market and credential mediation, while extractiveness and theater rise as the publishing complex substitutes continuous edition production for ecclesiastical custody. The boltzmann coordination type is declared information_standard because the constraint's primary function is coordinating a shared text and translation standard; identity_coordination is a competing characterization, but the dominant function is the one whose failure would most directly break the arrangement.
 *
 * PERSPECTIVAL GAP:
 *   From the editorial committee's seat the arrangement looks like disinterested correction of transmitted error: the text is a public good and the committee is its custodian. From the pew the same arrangement looks like a shelf of competing products with a rotating authority behind them; the pastor who announces a switch is not handing over a neutral text but a particular committee's judgment. From the KJV-preferring seat the arrangement is a dispossession: what was received as the English Bible is reclassified as a period piece. The engine computes per-seat classifications from power, exit options, and role; the divergence between the institutional seat and the powerless seat is a structural fact and not evidence of anyone's bad faith.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries declared: bible_publishing_houses, critical_text_scholars, seminary_credentialing_institutions. Victims declared: lay_congregants, local_pastors, kjv_preferring_communities, global_vernacular_translators. The derivation puts the publisher and scholarly seats toward the beneficiary end (low d) and the congregational and vernacular seats toward the target end (high d). One override is declared at the powerless atom: lay congregants are simultaneously declared victims (they pay for every edition) and real beneficiaries (they receive an accurate, intelligible text), so the derived target value would overstate what they lose; d=0.45 places them at symmetry. No override is needed elsewhere: the KJV-preferring communities are identity-locked and their high d is structurally correct even though what they lose is status and belonging more than money.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate of the revisable-translation enterprise was the correction of an inadequate received text. That mandate is at least partly dead: the critical text is now standard, and the machinery that produced it has become a market in which confessional segmentation, not manuscript evidence, determines most new editions. The classification does not collapse to pure extraction, though: the coordination function is real, the apparatus is public, and the alternative (a fixed text) demonstrably served readers badly for centuries. The tangled_rope claim is exactly the statement that both are true at once. The genealogy fields record a contested mismatch rather than a capture flag: founding_problem_status is contested, not dead, because the reading's defenders attest a live problem (continuing manuscript discovery) while its critics attest a solved one - and with disappearance_verdict world_rearranges the zombie/capture flag is not asserted.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_identity,
    'Which reading of the KJV kernel does this constraint instantiate, and at which structural element do the sibling readings diverge?',
    'Hold the kernel fixed and compare the authored constraints: the exclusive_inspiration_reading grounds authority in providential preservation of the received text, the functional_equivalence_reading grounds it in communicative purpose, and this reading grounds it in evidential revisability. The divergence is read off cs_structure.authority_grounding and the beneficiary sets, not off the text itself.',
    'If the kernel were instead read as one fixed text with a single authoritative interpretation, this constraint would carry higher suppression and higher extractiveness; as a reading it carries low suppression because a dissatisfied reader can simply take another edition.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_identity, conceptual, 'Committer structure: this is the revisable_translation_reading of kernel kjv_text_1611; the readings disagree at authority_grounding.').

omega_variable(
    critical_text_neutrality,
    'Is the modern critical text a neutral product of manuscript evidence, or does it encode the methodological and theological preferences of a small editorial committee?',
    'Compare an independently constituted committee''s blind re-editing; test whether the same criteria applied to theologically loaded variants (Mark 16:9-20, the pericope adulterae, 1 John 5:7) yield consistent decisions; compare Byzantine-priority, Textus Receptus, and eclectic editions on the same passages.',
    'If the critical text is not neutral, the scholars'' arbiter role is partly extractive rather than coordinative and the lay seat''s directionality moves toward the full-target end.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(critical_text_neutrality, empirical, 'Whether the critical text is evidence or committee judgment.').

omega_variable(
    market_vs_coordination,
    'Is the proliferation of English translations a genuine service to differently situated reading communities, or product differentiation extracting from a captive market?',
    'Price and margin analysis across translations; test whether new editions track demonstrable textual or linguistic improvement rather than confessional segmentation; observe whether congregations switch for reasons independent of accuracy.',
    'If mostly differentiation, the publisher seat''s d falls and the constraint moves toward snare; if mostly genuine, toward rope.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(market_vs_coordination, empirical, 'Whether translation plurality coordinates readers or segments a market.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(kjv_text_1611__revisable_translation_reading, 0, 40).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(kjv__tr_t0, kjv_text_1611__revisable_translation_reading, theater_ratio, 0, 0.15).
narrative_ontology:measurement(kjv__tr_t8, kjv_text_1611__revisable_translation_reading, theater_ratio, 8, 0.17).
narrative_ontology:measurement(kjv__tr_t16, kjv_text_1611__revisable_translation_reading, theater_ratio, 16, 0.21).
narrative_ontology:measurement(kjv__tr_t24, kjv_text_1611__revisable_translation_reading, theater_ratio, 24, 0.27).
narrative_ontology:measurement(kjv__tr_t32, kjv_text_1611__revisable_translation_reading, theater_ratio, 32, 0.36).
narrative_ontology:measurement(kjv__tr_t40, kjv_text_1611__revisable_translation_reading, theater_ratio, 40, 0.44).

% Extraction over time
narrative_ontology:measurement(kjv__be_t0, kjv_text_1611__revisable_translation_reading, base_extractiveness, 0, 0.25).
narrative_ontology:measurement(kjv__be_t8, kjv_text_1611__revisable_translation_reading, base_extractiveness, 8, 0.27).
narrative_ontology:measurement(kjv__be_t16, kjv_text_1611__revisable_translation_reading, base_extractiveness, 16, 0.3).
narrative_ontology:measurement(kjv__be_t24, kjv_text_1611__revisable_translation_reading, base_extractiveness, 24, 0.34).
narrative_ontology:measurement(kjv__be_t32, kjv_text_1611__revisable_translation_reading, base_extractiveness, 32, 0.38).
narrative_ontology:measurement(kjv__be_t40, kjv_text_1611__revisable_translation_reading, base_extractiveness, 40, 0.42).

% Suppression requirement over time
narrative_ontology:measurement(kjv__su_t0, kjv_text_1611__revisable_translation_reading, suppression_requirement, 0, 0.72).
narrative_ontology:measurement(kjv__su_t8, kjv_text_1611__revisable_translation_reading, suppression_requirement, 8, 0.64).
narrative_ontology:measurement(kjv__su_t16, kjv_text_1611__revisable_translation_reading, suppression_requirement, 16, 0.55).
narrative_ontology:measurement(kjv__su_t24, kjv_text_1611__revisable_translation_reading, suppression_requirement, 24, 0.45).
narrative_ontology:measurement(kjv__su_t32, kjv_text_1611__revisable_translation_reading, suppression_requirement, 32, 0.36).
narrative_ontology:measurement(kjv__su_t40, kjv_text_1611__revisable_translation_reading, suppression_requirement, 40, 0.3).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(kjv_text_1611__revisable_translation_reading, information_standard).
narrative_ontology:affects_constraint(kjv_text_1611__revisable_translation_reading, kjv_text_1611__exclusive_inspiration_reading).
narrative_ontology:affects_constraint(kjv_text_1611__revisable_translation_reading, kjv_text_1611__functional_equivalence_reading).

% DUAL FORMULATION NOTE:
% The KJV kernel is decomposed into three readings that share a text but not a structure. This story is the revisable_translation_reading, linked to the exclusive_inspiration_reading (authority as providential preservation) and the functional_equivalence_reading (authority as communicative purpose). They are not one constraint seen from three angles: their epsilon values, beneficiary sets, and authority groundings differ. The evidential claim made here is cited downstream by the functional-equivalence reading as support for translation pluralism, and is contested by the exclusive-inspiration reading, which is why the edges run from this reading to both.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(kjv_text_1611__revisable_translation_reading, powerless, 0.45).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
