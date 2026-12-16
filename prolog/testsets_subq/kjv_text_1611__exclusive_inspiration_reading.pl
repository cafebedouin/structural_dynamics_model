% ============================================================================
% CONSTRAINT STORY: kjv_text_1611__exclusive_inspiration_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-25
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_kjv_text_1611__exclusive_inspiration_reading, []).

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
    narrative_ontology:measurement_basis/2,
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
 *   constraint_id: kjv_text_1611__exclusive_inspiration_reading
 *   human_readable: KJV-Only Exclusive Inspiration of the 1611 English Bible
 *   domain: religious/textual-critical/theological
 *
 * SUMMARY:
 *   The exclusive-inspiration reading holds that the King James Version of
 *   1611 is the only inspired and inerrant English Bible and that every other
 *   English translation is a corrupted derivative. It grounds the KJV's
 *   standing in a providential preservation of the received Greek and Hebrew
 *   text and in the KJV's own status as the preserved Word of God in English.
 *   The reading is administered by KJV-Only pastors, seminaries, and
 *   publishers who certify which text, edition, and doctrine count as
 *   authentic, and it governs lay congregants whose scripture, community, and
 *   salvation framework are bound to that certification. The constraint's own
 *   account of itself is that it merely describes what God's Word is; the
 *   metrics authored here describe an actively enforced institutional
 *   arrangement in which the arbiter's judgment does much of the work the
 *   text is said to do on its own.
 *
 * KEY AGENTS:
 *   - kjv_only_clergy: agenda setter and gain receiver (institutional/constrained) â certifies which English text is scripture
 *   - kjv_publishing_houses: commercial beneficiary (organized/mobile) â sells the authorized editions and curricula
 *   - modern_translation_readers: primary target (moderate/constrained) â told their text is corrupt
 *   - vernacular_translation_missionaries: target (moderate/constrained) â required to translate from a translation
 *   - textual_critics: target with real exit (organized/mobile) â named as the source of corruption
 *   - lay_kjv_congregants: target with fused identity (powerless/identity_locked) â bound by community, family, and salvation framework
 *   - non_english_speaking_congregations: excluded (powerless/trapped) â no seat where the standard is set
 *   - translation_studies_scholars: analytical observer (analytical/analytical) â sees the structure from outside
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(kjv_text_1611__exclusive_inspiration_reading, 0.66).
domain_priors:suppression_score(kjv_text_1611__exclusive_inspiration_reading, 0.78).
domain_priors:theater_ratio(kjv_text_1611__exclusive_inspiration_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(kjv_text_1611__exclusive_inspiration_reading, extractiveness, 0.66).
narrative_ontology:constraint_metric(kjv_text_1611__exclusive_inspiration_reading, suppression_requirement, 0.78).
narrative_ontology:constraint_metric(kjv_text_1611__exclusive_inspiration_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(kjv_text_1611__exclusive_inspiration_reading, accessibility_collapse, 0.62).
narrative_ontology:constraint_metric(kjv_text_1611__exclusive_inspiration_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(kjv_text_1611__exclusive_inspiration_reading, tangled_rope).
narrative_ontology:human_readable(kjv_text_1611__exclusive_inspiration_reading, "KJV-Only Exclusive Inspiration of the 1611 English Bible").
narrative_ontology:topic_domain(kjv_text_1611__exclusive_inspiration_reading, "religious/textual-critical/theological").

domain_priors:requires_active_enforcement(kjv_text_1611__exclusive_inspiration_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(kjv_text_1611__exclusive_inspiration_reading, '414a9ea9-5839-4b47-9933-5915d8b784df').
narrative_ontology:cs_kernel_codification('414a9ea9-5839-4b47-9933-5915d8b784df', fixed_text).
narrative_ontology:cs_authority_grounding('414a9ea9-5839-4b47-9933-5915d8b784df', extraction).
narrative_ontology:cs_interpretation_layer_present('414a9ea9-5839-4b47-9933-5915d8b784df').
narrative_ontology:cs_reading_relation('414a9ea9-5839-4b47-9933-5915d8b784df', kjv_text_1611__revisable_translation_reading, forecloses).
narrative_ontology:cs_reading_relation('414a9ea9-5839-4b47-9933-5915d8b784df', kjv_text_1611__functional_equivalence_reading, influences).
narrative_ontology:cs_axiom('414a9ea9-5839-4b47-9933-5915d8b784df', foundational, english_kjv_carries_autographic_authority).
narrative_ontology:cs_axiom_status(english_kjv_carries_autographic_authority, holdable).
narrative_ontology:cs_axiom_grounding('414a9ea9-5839-4b47-9933-5915d8b784df', english_kjv_carries_autographic_authority, theological).
narrative_ontology:cs_axiom('414a9ea9-5839-4b47-9933-5915d8b784df', secondary, critical_text_translations_are_corrupt).
narrative_ontology:cs_axiom_status(critical_text_translations_are_corrupt, holdable).
narrative_ontology:cs_axiom_grounding('414a9ea9-5839-4b47-9933-5915d8b784df', critical_text_translations_are_corrupt, empirically_contingent).
narrative_ontology:cs_reference_frame('414a9ea9-5839-4b47-9933-5915d8b784df', providential_preservation_of_received_text).
narrative_ontology:cs_drift_state('414a9ea9-5839-4b47-9933-5915d8b784df', post_critical_text_consensus, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('414a9ea9-5839-4b47-9933-5915d8b784df', '').
narrative_ontology:cs_kernel_id(kjv_text_1611__exclusive_inspiration_reading, kjv_text_1611).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(kjv_text_1611__exclusive_inspiration_reading, kjv_only_clergy).
narrative_ontology:constraint_beneficiary(kjv_text_1611__exclusive_inspiration_reading, kjv_publishing_houses).
narrative_ontology:constraint_victim(kjv_text_1611__exclusive_inspiration_reading, modern_translation_readers).
narrative_ontology:constraint_victim(kjv_text_1611__exclusive_inspiration_reading, textual_critics).
narrative_ontology:constraint_victim(kjv_text_1611__exclusive_inspiration_reading, vernacular_translation_missionaries).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(kjv_text_1611__exclusive_inspiration_reading, lay_kjv_congregants).
narrative_ontology:constraint_vindicates(kjv_text_1611__exclusive_inspiration_reading, verbal_plenary_inspiration).
narrative_ontology:constraint_vindicates(kjv_text_1611__exclusive_inspiration_reading, providential_textual_preservation).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Pastors, seminary faculty, and movement leaders who teach that the 1611 English Bible is the only inspired English scripture and who certify which text, edition, and doctrine count as authentic. They receive tithes, institutional standing, and the authority to settle textual disputes for their congregations. Leaving would mean renouncing a doctrine their ministry, and often their sense of salvation, is built on, so exit exists but is expensive.
narrative_ontology:constraint_stakeholder(kjv_text_1611__exclusive_inspiration_reading, kjv_only_clergy, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(kjv_text_1611__exclusive_inspiration_reading, kjv_only_clergy, beneficiary).

% Publishers of authorized editions, study helps, curricula, and devotional material. They collect revenue from the exclusive arrangement, but their capital and catalogues are not bound to it: they could print other translations if the market moved. Their position is profitable rather than captive.
narrative_ontology:constraint_stakeholder(kjv_text_1611__exclusive_inspiration_reading, kjv_publishing_houses, beneficiary,
    organized, biographical, mobile, global).

% People who read or worship from the NIV, ESV, NASB, or other modern versions and are told their text is corrupt or second-rate. They bear the cost of being treated as less serious readers of scripture while still using the translations that match the languages they actually understand. Switching to the 1611 text is possible, but it means reading archaic English, so every option costs something.
narrative_ontology:constraint_stakeholder(kjv_text_1611__exclusive_inspiration_reading, modern_translation_readers, payer,
    moderate, biographical, constrained, global).

% Translators working in languages with no 1611-English equivalent. Their work is judged illegitimate unless it is derived from the English text, which often means translating a translation instead of working from Greek and Hebrew. They depend on supporting churches, many of which hold the exclusive doctrine, for funding, and cannot easily refuse the conditions attached to it.
narrative_ontology:constraint_stakeholder(kjv_text_1611__exclusive_inspiration_reading, vernacular_translation_missionaries, payer,
    moderate, biographical, constrained, global).

% Scholars who reconstruct the Greek and Hebrew text from manuscripts. Their discipline is named as the source of corruption, their conclusions are refused in exclusive-text institutions, and they are sometimes named personally as agents of apostasy. Most of them are employed outside those institutions, so they can largely leave the relationship, which limits what it costs them.
narrative_ontology:constraint_stakeholder(kjv_text_1611__exclusive_inspiration_reading, textual_critics, payer,
    organized, generational, mobile, global).

% Ordinary members who hear the 1611 text read, memorize it, and are taught that other Bibles are corrupted. They carry the costs of limited comprehension of archaic English and of a scripture whose authority rests on someone else's certification. Leaving would mean losing their church, often their family, and in their own understanding their standing with God, so staying is not experienced as a choice.
narrative_ontology:constraint_stakeholder(kjv_text_1611__exclusive_inspiration_reading, lay_kjv_congregants, payer,
    powerless, biographical, identity_locked, local).

% Communities whose first language is not English. What counts as an inspired text is settled in English, by English-speaking leaders, without them in the room; they receive whatever translation is authorized for them, or none. They have the most at stake in a standard tied to one language and no seat where it is decided.
narrative_ontology:constraint_stakeholder(kjv_text_1611__exclusive_inspiration_reading, non_english_speaking_congregations, excluded,
    powerless, generational, trapped, global).

% Researchers who study how translation theories shape what a community believes it is reading. They neither collect from the arrangement nor bear its costs directly; they can describe the structure from outside it.
narrative_ontology:constraint_stakeholder(kjv_text_1611__exclusive_inspiration_reading, translation_studies_scholars, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(kjv_text_1611__exclusive_inspiration_reading, kjv_only_clergy).
narrative_ontology:fixing_cost_class(kjv_text_1611__exclusive_inspiration_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Keeps a single English text stable across congregations so that memorized verses, liturgical responses, cross-references, and doctrinal proof-texts resolve identically for every member, and so that disputes about what scripture says can be settled by pointing to a shared page.
% TRANSFER_FUNCTION: Moves interpretive authority, tithes, publishing revenue, and institutional legitimacy from lay readers, working translators, and textual scholars to the clergy and publishers who certify which English text is scripture.
% ABSENT_VOICES: Non-English-speaking congregations, lay and women members whose interpretive judgment is not admitted to doctrinal adjudication, and Greek and Hebrew scholars working outside the movement. They would argue that autographic authority has been quietly relocated from the original-language texts to a 1611 English translation, and they are not seated where that is decided.
% DISAPPEARANCE_RATIONALE: Congregations organized around the exclusive text would have to renegotiate what they read; seminaries and publishers built on the certification role would lose it; families divided over which Bible is legitimate would no longer be divided on those grounds. The community would not continue unchanged, because the shared text that anchors its worship would become one option among others.
% FOUNDING_PROBLEM: English Protestants needed a trustworthy vernacular scripture, an answer to the charge that vernacular translation corrupts the Word, and a text that could be read aloud uniformly in a national church.
% FOUNDING_PROBLEM_CORROBORATION: KJV-Only organizations attest that the problem is still live, citing critical-text corruption in modern versions. Outside the benefiting parties, textual critics and the manuscript record attest that it is solved: the 1611 text's base rests on a small number of late manuscripts, while far older witnesses have since been recovered. The 1611 translators' own preface, 'The Translators to the Reader,' corroborates neither party fully, since it explicitly anticipated further revision, which sits badly with the claim of finality.
narrative_ontology:disappearance_verdict(kjv_text_1611__exclusive_inspiration_reading, world_rearranges).
narrative_ontology:founding_problem_status(kjv_text_1611__exclusive_inspiration_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(kjv_text_1611__exclusive_inspiration_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(kjv_text_1611__exclusive_inspiration_reading, 'none', 1).
narrative_ontology:epsilon_provenance(kjv_text_1611__exclusive_inspiration_reading, 0.66, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(kjv_text_1611__exclusive_inspiration_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(kjv_text_1611__exclusive_inspiration_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(kjv_text_1611__exclusive_inspiration_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.66: the arrangement's central product is certification of what counts as scripture, and the certified text is not the one most English speakers can read most easily. Suppression is higher, 0.78, because the position is maintained largely by declaring other texts illegitimate rather than by outperforming them, and because the cost of dissent falls on people whose community, employment, and salvation framework are at stake. Theater is moderate at 0.45: genuine philological work exists in the movement, but a large share of its output defends a text that was itself standardized by an eighteenth-century editor whose readings differ from the 1611 printing in thousands of places. Accessibility collapse is 0.62 because, once the doctrine is accepted, alternatives stop appearing as alternatives; resistance is 0.55, lower than suppression, because the people best placed to resist inside the community are the ones who bear its costs. The temporal series runs on one shared grid of years from 1611 to 2026, with the 1662 settlement, the 1881 revision, the interwar fundamentalist controversies, the 1978 inerrancy debates and NIV release, and the 2011 anniversary as inflection points.
 *
 * PERSPECTIVAL GAP:
 *   From the clergy seat the arrangement is a ministry of preservation: a stable text is delivered to people who need one, and the doctrinal boundary protects them from error. From the lay congregant's seat the same structure is the terms of belonging: the text is authoritative because a leader certifies it, and disagreement is experienced not as a different reading but as a spiritual condition. From the translator's seat it is a professional penalty; from the publisher's seat a market. The engine computes these per-seat differences from power and exit options; the narrative records only what each seat can see from where it stands.
 *
 * DIRECTIONALITY LOGIC:
 *   The clergy are declared agenda setters because they administer the standard, but they also receive what it produces: institutional standing, revenue, and the authority to settle textual disputes. A derivation from role alone would place them near neutral administration, so the override to d = 0.12 records that at this constraint the institutional seat is the gain receiver rather than a disinterested enforcer. Modern translation readers, vernacular translators, and textual critics are declared victims and sit at the target end, with different exit options: the readers are constrained, the missionaries are constrained by funding, the critics are mobile. Publishers benefit commercially but can leave, so their relationship is milder than the clergy's. Non-English congregations are excluded rather than directed: they are not in the conversation at all.
 *
 * MANDATROPHY ANALYSIS:
 *   The tempting misclassification runs in both directions. Reading this as pure extraction would ignore that a shared text really does coordinate: cross-references resolve, memorization transfers across generations, and a congregation of a thousand people can discuss the same sentence. Reading it as pure coordination would ignore that the shared text is shared by excluding the texts most people can actually read, and that the exclusion is enforced by institutions whose standing depends on it. The tangled_rope claim holds both at once: a genuine coordination service delivered through an asymmetric gatekeeping structure. Whether the gatekeeping is separable from the coordination is the open question recorded in the omegas; if it is separable, the coordination half would survive the removal of the exclusive claim and the measured extraction should be attributed to the institution rather than to the text.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement between the exclusive-inspiration reading and its sibling readings located: in the authority claim of the text, in translation philosophy, or in the revisability of the received text?',
    'Compare the axiom sets of the three readings of kernel kjv_text_1611 and check which structural element each reading actually denies in the others.',
    'If the disagreement is located in translation philosophy rather than inspiration doctrine, the measured extraction is attributable to institutional gatekeeping rather than to a textual claim, and the classification shifts toward the extraction pole.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Locating the kernel disagreement between the three readings.').

omega_variable(
    sibling_reading_structural_delta,
    'What would the sibling readings change structurally, and would they keep or dissolve the KJV-Only arbiter seat?',
    'Author the sibling constraints on the same kernel and compare beneficiary/victim sets and stakeholder seats.',
    'Both sibling readings move modern translation users out of the victim set and remove the clergy''s sole-arbiter role; if either reproduces the same coordination function with lower extraction, the extraction measured here is not coordination cost.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(sibling_reading_structural_delta, conceptual, 'Structural delta between this reading and its siblings.').

omega_variable(
    which_1611_text_is_inspired,
    'Which English text is the inspired one: the 1611 first edition, the 1769 standardized edition, or whatever received text a given congregation uses?',
    'The editions differ in thousands of readings. Check which edition each body actually certifies and whether the certifying body, rather than the text, is doing the authority work.',
    'If no edition is consistently identified, the authority of ''the inspired text'' resolves to the arbiter''s judgment, which increases measured extraction and weakens the natural-fact reading of the constraint.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(which_1611_text_is_inspired, empirical, 'Identification of the inspired text among differing KJV editions.').

omega_variable(
    coordination_benefit_vs_gatekeeping,
    'Does the exclusive text produce a measurable coordination benefit (shared memorization, liturgical stability, doctrinal consistency) that would be lost under a plural-translation regime?',
    'Compare congregations under exclusive-text regimes with those under plural-translation regimes for reference stability, memorization rates, and frequency of doctrinal dispute.',
    'If the coordination benefit is small relative to the gatekeeping cost, the constraint sits nearer the extraction pole; if large, a substantial part of the measured extraction is the price of a real coordination service.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(coordination_benefit_vs_gatekeeping, empirical, 'Whether the exclusive text buys real coordination or only gatekeeping.').

omega_variable(
    congregant_identity_lock,
    'Is the lay congregant''s exit constraint external (community, family, employment) or internalized (the text fused with the person''s salvation and selfhood)?',
    'Track what happens to congregants who leave: if the sense of being cut off from scripture persists after the community is left, the lock is internalized rather than structural.',
    'If internalized, the effective suppression on that seat is higher than the structural measure suggests, and the seat''s directionality sits nearer the full-target end.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(congregant_identity_lock, empirical, 'Structural versus internalized exit constraint for lay congregants.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(kjv_text_1611__exclusive_inspiration_reading, 1611, 2026).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(kjv__tr_t1611, kjv_text_1611__exclusive_inspiration_reading, theater_ratio, 1611, 0.08).
narrative_ontology:measurement_basis(kjv__tr_t1611, observed).
narrative_ontology:measurement(kjv__tr_t1662, kjv_text_1611__exclusive_inspiration_reading, theater_ratio, 1662, 0.12).
narrative_ontology:measurement_basis(kjv__tr_t1662, observed).
narrative_ontology:measurement(kjv__tr_t1769, kjv_text_1611__exclusive_inspiration_reading, theater_ratio, 1769, 0.14).
narrative_ontology:measurement_basis(kjv__tr_t1769, observed).
narrative_ontology:measurement(kjv__tr_t1881, kjv_text_1611__exclusive_inspiration_reading, theater_ratio, 1881, 0.22).
narrative_ontology:measurement_basis(kjv__tr_t1881, observed).
narrative_ontology:measurement(kjv__tr_t1930, kjv_text_1611__exclusive_inspiration_reading, theater_ratio, 1930, 0.27).
narrative_ontology:measurement_basis(kjv__tr_t1930, observed).
narrative_ontology:measurement(kjv__tr_t1978, kjv_text_1611__exclusive_inspiration_reading, theater_ratio, 1978, 0.35).
narrative_ontology:measurement_basis(kjv__tr_t1978, observed).
narrative_ontology:measurement(kjv__tr_t2011, kjv_text_1611__exclusive_inspiration_reading, theater_ratio, 2011, 0.42).
narrative_ontology:measurement_basis(kjv__tr_t2011, observed).
narrative_ontology:measurement(kjv__tr_t2026, kjv_text_1611__exclusive_inspiration_reading, theater_ratio, 2026, 0.45).
narrative_ontology:measurement_basis(kjv__tr_t2026, projected).

% Extraction over time
narrative_ontology:measurement(kjv__be_t1611, kjv_text_1611__exclusive_inspiration_reading, base_extractiveness, 1611, 0.28).
narrative_ontology:measurement_basis(kjv__be_t1611, observed).
narrative_ontology:measurement(kjv__be_t1662, kjv_text_1611__exclusive_inspiration_reading, base_extractiveness, 1662, 0.34).
narrative_ontology:measurement_basis(kjv__be_t1662, observed).
narrative_ontology:measurement(kjv__be_t1769, kjv_text_1611__exclusive_inspiration_reading, base_extractiveness, 1769, 0.37).
narrative_ontology:measurement_basis(kjv__be_t1769, observed).
narrative_ontology:measurement(kjv__be_t1881, kjv_text_1611__exclusive_inspiration_reading, base_extractiveness, 1881, 0.44).
narrative_ontology:measurement_basis(kjv__be_t1881, observed).
narrative_ontology:measurement(kjv__be_t1930, kjv_text_1611__exclusive_inspiration_reading, base_extractiveness, 1930, 0.5).
narrative_ontology:measurement_basis(kjv__be_t1930, observed).
narrative_ontology:measurement(kjv__be_t1978, kjv_text_1611__exclusive_inspiration_reading, base_extractiveness, 1978, 0.57).
narrative_ontology:measurement_basis(kjv__be_t1978, observed).
narrative_ontology:measurement(kjv__be_t2011, kjv_text_1611__exclusive_inspiration_reading, base_extractiveness, 2011, 0.62).
narrative_ontology:measurement_basis(kjv__be_t2011, observed).
narrative_ontology:measurement(kjv__be_t2026, kjv_text_1611__exclusive_inspiration_reading, base_extractiveness, 2026, 0.66).
narrative_ontology:measurement_basis(kjv__be_t2026, projected).

% Suppression requirement over time
narrative_ontology:measurement(kjv__su_t1611, kjv_text_1611__exclusive_inspiration_reading, suppression_requirement, 1611, 0.18).
narrative_ontology:measurement_basis(kjv__su_t1611, observed).
narrative_ontology:measurement(kjv__su_t1662, kjv_text_1611__exclusive_inspiration_reading, suppression_requirement, 1662, 0.36).
narrative_ontology:measurement_basis(kjv__su_t1662, observed).
narrative_ontology:measurement(kjv__su_t1769, kjv_text_1611__exclusive_inspiration_reading, suppression_requirement, 1769, 0.38).
narrative_ontology:measurement_basis(kjv__su_t1769, observed).
narrative_ontology:measurement(kjv__su_t1881, kjv_text_1611__exclusive_inspiration_reading, suppression_requirement, 1881, 0.5).
narrative_ontology:measurement_basis(kjv__su_t1881, observed).
narrative_ontology:measurement(kjv__su_t1930, kjv_text_1611__exclusive_inspiration_reading, suppression_requirement, 1930, 0.56).
narrative_ontology:measurement_basis(kjv__su_t1930, observed).
narrative_ontology:measurement(kjv__su_t1978, kjv_text_1611__exclusive_inspiration_reading, suppression_requirement, 1978, 0.66).
narrative_ontology:measurement_basis(kjv__su_t1978, observed).
narrative_ontology:measurement(kjv__su_t2011, kjv_text_1611__exclusive_inspiration_reading, suppression_requirement, 2011, 0.73).
narrative_ontology:measurement_basis(kjv__su_t2011, observed).
narrative_ontology:measurement(kjv__su_t2026, kjv_text_1611__exclusive_inspiration_reading, suppression_requirement, 2026, 0.78).
narrative_ontology:measurement_basis(kjv__su_t2026, projected).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(kjv_text_1611__exclusive_inspiration_reading, identity_coordination).
narrative_ontology:affects_constraint(kjv_text_1611__exclusive_inspiration_reading, kjv_text_1611__functional_equivalence_reading).
narrative_ontology:affects_constraint(kjv_text_1611__exclusive_inspiration_reading, kjv_text_1611__revisable_translation_reading).

% DUAL FORMULATION NOTE:
% Constraint family for kernel kjv_text_1611: this exclusive-inspiration reading (high extraction, enforced single-text authority), the revisable-translation reading (moderate extraction, the KJV as improvable historical text), and the functional-equivalence reading (lower extraction, plural translations serving distinct purposes). They share a kernel but differ in extractiveness by a wide margin because the standing arrangement each describes has a different beneficiary and victim structure. This reading influences the others by changing the legitimacy conditions under which their positions must be argued.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(kjv_text_1611__exclusive_inspiration_reading, institutional, 0.12).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
