% ============================================================================
% CONSTRAINT STORY: jurisprudential_method_kernel__hanbali_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-05
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_jurisprudential_method_kernel__hanbali_reading, []).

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
 *   constraint_id: jurisprudential_method_kernel__hanbali_reading
 *   human_readable: Hanbali Textualist Legal Method â Literal Revelation, Companion Precedent, Unanimous Consensus
 *   domain: religious/legal/epistemological
 *
 * SUMMARY:
 *   Ahmad ibn Hanbal's method restricts legal derivation to the plain text of
 *   the Qur'an and the authentic hadith, the opinions of the Companions, and
 *   the consensus of the community only when unanimous; analogical reasoning
 *   (qiyas) and juristic preference (istihsan) are declared bid'ah,
 *   innovations that seat human judgment where divine command belongs. The
 *   method has a genuine coordination function: under a fixed revelation with
 *   no living legislator it supplies a shareable rule for what counts as a
 *   valid legal argument and a test for resolving disputes. It also
 *   concentrates interpretive authority in a scholarly class that administers
 *   the text, and it bears hardest on those whose norms are not textual
 *   (customary communities) and those whose method is reason (ahl al-ra'y,
 *   Mu'tazila). The claim/metric gap is deliberate: the reading presents
 *   itself as the restoration of pure revelation-following, while the
 *   authored metrics describe a substantially extractive, actively enforced
 *   institution. This story is one reading of the jurisprudential-method
 *   kernel; the hanafi, maliki, and shafii readings are separate constraints
 *   linked through the network.
 *
 * KEY AGENTS:
 *   - textualist_ulama: Primary beneficiary (organized/constrained) â administer the method and collect its interpretive authority
 *   - rationalist_jurists: Primary target (moderate/constrained) â their method is declared an impermissible innovation
 *   - customary_practice_communities: Primary target (powerless/constrained) â their practice has no textual seat
 *   - abbasid_caliphate: Early institutional patron and enforcer (institutional/arbitrage)
 *   - saudi_state: Contemporary institutional patron and enforcer (institutional/constrained)
 *   - ordinary_muslims: Secondary beneficiary and payer (powerless/constrained)
 *   - islamic_legal_historians: Analytical observer (analytical/analytical)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(jurisprudential_method_kernel__hanbali_reading, 0.68).
domain_priors:suppression_score(jurisprudential_method_kernel__hanbali_reading, 0.66).
domain_priors:theater_ratio(jurisprudential_method_kernel__hanbali_reading, 0.35).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(jurisprudential_method_kernel__hanbali_reading, extractiveness, 0.68).
narrative_ontology:constraint_metric(jurisprudential_method_kernel__hanbali_reading, suppression_requirement, 0.66).
narrative_ontology:constraint_metric(jurisprudential_method_kernel__hanbali_reading, theater_ratio, 0.35).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(jurisprudential_method_kernel__hanbali_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(jurisprudential_method_kernel__hanbali_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(jurisprudential_method_kernel__hanbali_reading, tangled_rope).
narrative_ontology:human_readable(jurisprudential_method_kernel__hanbali_reading, "Hanbali Textualist Legal Method â Literal Revelation, Companion Precedent, Unanimous Consensus").
narrative_ontology:topic_domain(jurisprudential_method_kernel__hanbali_reading, "religious/legal/epistemological").

domain_priors:requires_active_enforcement(jurisprudential_method_kernel__hanbali_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(jurisprudential_method_kernel__hanbali_reading, '64df6fc8-4d48-4e54-921d-c15abf7b5908').
narrative_ontology:cs_kernel_codification('64df6fc8-4d48-4e54-921d-c15abf7b5908', fixed_text).
narrative_ontology:cs_authority_grounding('64df6fc8-4d48-4e54-921d-c15abf7b5908', lineage).
narrative_ontology:cs_interpretation_layer_present('64df6fc8-4d48-4e54-921d-c15abf7b5908').
narrative_ontology:cs_reading_relation('64df6fc8-4d48-4e54-921d-c15abf7b5908', jurisprudential_method_kernel__hanafi_reading, forecloses).
narrative_ontology:cs_reading_relation('64df6fc8-4d48-4e54-921d-c15abf7b5908', jurisprudential_method_kernel__maliki_reading, influences).
narrative_ontology:cs_reading_relation('64df6fc8-4d48-4e54-921d-c15abf7b5908', jurisprudential_method_kernel__shafii_reading, coexists_with).
narrative_ontology:cs_axiom('64df6fc8-4d48-4e54-921d-c15abf7b5908', foundational, no_analogical_extension_beyond_transmitted_text).
narrative_ontology:cs_axiom_status(no_analogical_extension_beyond_transmitted_text, holdable).
narrative_ontology:cs_axiom_grounding('64df6fc8-4d48-4e54-921d-c15abf7b5908', no_analogical_extension_beyond_transmitted_text, deontological).
narrative_ontology:cs_axiom('64df6fc8-4d48-4e54-921d-c15abf7b5908', foundational, consensus_binds_only_when_unanimous).
narrative_ontology:cs_axiom_status(consensus_binds_only_when_unanimous, holdable).
narrative_ontology:cs_axiom_grounding('64df6fc8-4d48-4e54-921d-c15abf7b5908', consensus_binds_only_when_unanimous, conventional).
narrative_ontology:cs_reference_frame('64df6fc8-4d48-4e54-921d-c15abf7b5908', salaf_transmitted_text_and_unanimity).
narrative_ontology:cs_drift_state('64df6fc8-4d48-4e54-921d-c15abf7b5908', contemporary_madhhab_state_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('64df6fc8-4d48-4e54-921d-c15abf7b5908', '').
narrative_ontology:cs_kernel_id(jurisprudential_method_kernel__hanbali_reading, jurisprudential_method_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(jurisprudential_method_kernel__hanbali_reading, textualist_ulama).
narrative_ontology:constraint_victim(jurisprudential_method_kernel__hanbali_reading, rationalist_jurists).
narrative_ontology:constraint_victim(jurisprudential_method_kernel__hanbali_reading, customary_practice_communities).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(jurisprudential_method_kernel__hanbali_reading, ordinary_muslims).
narrative_ontology:constraint_victim(jurisprudential_method_kernel__hanbali_reading, ordinary_muslims).
narrative_ontology:constraint_vindicates(jurisprudential_method_kernel__hanbali_reading, revelational_sufficiency_doctrine).
narrative_ontology:constraint_vindicates(jurisprudential_method_kernel__hanbali_reading, unanimity_consensus_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% They hold and transmit the method: they determine which hadith are authentic, which Companion opinions are authoritative, and what the plain text requires. The arrangement gives them interpretive standing, teaching posts, endowments, and judicial office. Leaving the method would mean abandoning the community and the career that sustains them, though the plural market for legal authority gives them a narrow alternative path.
narrative_ontology:constraint_stakeholder(jurisprudential_method_kernel__hanbali_reading, textualist_ulama, beneficiary,
    organized, generational, constrained, continental).
narrative_ontology:stakeholder_secondary_role(jurisprudential_method_kernel__hanbali_reading, textualist_ulama, agenda_setter).

% Their method (analogical reasoning, juristic preference, rational theology) is declared an innovation that corrupts the kernel. They may abandon it, teach quietly, or attach to a ruler who prefers them; their arguments are heard only where the agenda setter permits. In the mihna they briefly held state power over the textualists, and afterwards they were on the receiving side of it.
narrative_ontology:constraint_stakeholder(jurisprudential_method_kernel__hanbali_reading, rationalist_jurists, payer,
    moderate, biographical, constrained, continental).

% Rural, tribal, and newly converted communities whose norms (marriage arrangements, land custom, local dispute resolution) predate or sit outside the text. Under the textualist method their practice has no seat unless it can be shown to be Companion practice. They live under the resulting law but cannot argue in its terms.
narrative_ontology:constraint_stakeholder(jurisprudential_method_kernel__hanbali_reading, customary_practice_communities, payer,
    powerless, generational, constrained, regional).

% The imperial authority that appointed judges and enforced decisions. It ran the mihna against the textualists, then honored their founder, and it endowed the teaching institutions in which the school consolidated. It needs the scholars' legitimacy and can switch which school it elevates.
narrative_ontology:constraint_stakeholder(jurisprudential_method_kernel__hanbali_reading, abbasid_caliphate, agenda_setter,
    institutional, generational, arbitrage, continental).

% A modern state whose religious establishment is Hanbali-derived: courts, the council of senior scholars, and the religious police. It enforces the school's rulings as law while also pressing it toward codification and toward positions the state needs. The scholars provide legitimacy; the state provides money, courts, and coercion, and it cannot easily leave the alliance that constitutes it.
narrative_ontology:constraint_stakeholder(jurisprudential_method_kernel__hanbali_reading, saudi_state, agenda_setter,
    institutional, generational, constrained, national).

% They receive legal determinacy: a shareable answer to what the text requires and a rule for resolving disputes. They also pay for it with a narrowed argumentative space and with the enforcement apparatus that maintains the establishment. Their exit is constrained because the alternative is a different legal world, not a different service provider.
narrative_ontology:constraint_stakeholder(jurisprudential_method_kernel__hanbali_reading, ordinary_muslims, beneficiary,
    powerless, biographical, constrained, global).
narrative_ontology:stakeholder_secondary_role(jurisprudential_method_kernel__hanbali_reading, ordinary_muslims, payer).

% They study the school's formation, its texts, and its relationship to state power. They are not parties: they neither collect nor pay, and their position lets them compare the school's self-presentation with its institutional record.
narrative_ontology:constraint_stakeholder(jurisprudential_method_kernel__hanbali_reading, islamic_legal_historians, observer,
    analytical, civilizational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(jurisprudential_method_kernel__hanbali_reading, textualist_ulama).
narrative_ontology:fixing_cost_class(jurisprudential_method_kernel__hanbali_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Solves the problem of legal determinacy under a fixed revealed text with no living legislator: it specifies what counts as a valid derivation (text, Companion precedent, unanimous consensus) so that judges, muftis, and the community can reach shareable answers to novel cases without a sovereign to settle them.
% TRANSFER_FUNCTION: Moves interpretive authority and the material perquisites that follow it (judicial appointment, teaching positions, endowments, state religious offices) from reason-oriented jurists and customary communities to the textualist scholarly class; and moves the cost of indeterminacy onto those whose practice has no textual warrant.
% ABSENT_VOICES: Customary-practice communities (rural, tribal, newly converted peoples, and within family law often women), whose norms have no textual seat and who are governed but not heard; the rationalist jurists were present but declared heretical rather than answered. Both would argue for admitting practice and reason as sources if they had a seat.
% DISAPPEARANCE_RATIONALE: Islamic legal practice would reorganize around the surviving schools' methods within a generation: analogical reasoning would return as the default for novel cases, state codes claiming Hanbali derivation would need a new basis, and the scholarly class whose authority rests on the textualist method would lose its monopoly. The revealed texts would remain; the method of deriving from them would change.
% FOUNDING_PROBLEM: In an expanding polity with a fixed revelation, how are novel cases decided without a legislator? The arrangement's answer was to restrict derivation to the transmitted text, Companion practice, and unanimous consensus, on the theory that analogical extension would substitute human preference for divine intent.
% FOUNDING_PROBLEM_CORROBORATION: Outside the textualist beneficiary class: the other three schools attest the problem of extension is real while disputing that analogy corrupts; Mu'tazili and ahl al-ra'y jurists attest the problem is better solved by reason; modern legal historians document the imperial and institutional context of the school's formation. Within the tradition's own fold, later Hanbali jurists who used analogy and public-welfare reasoning corroborate that the rejection was always contested.
narrative_ontology:disappearance_verdict(jurisprudential_method_kernel__hanbali_reading, world_rearranges).
narrative_ontology:founding_problem_status(jurisprudential_method_kernel__hanbali_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(jurisprudential_method_kernel__hanbali_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(jurisprudential_method_kernel__hanbali_reading, 'none', 1).
narrative_ontology:epsilon_provenance(jurisprudential_method_kernel__hanbali_reading, 0.68, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(jurisprudential_method_kernel__hanbali_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(jurisprudential_method_kernel__hanbali_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(jurisprudential_method_kernel__hanbali_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Base extractiveness is 0.68 because the method's cost is real but mediated: it does not transfer money directly, it transfers interpretive standing and imposes a derivation cost on every legal claim that cannot be phrased in textual terms. Suppression is 0.66 because persistence has repeatedly depended on active exclusion of alternatives (the mihna run against the Hanbalis, later Hanbali street enforcement in Baghdad, contemporary state enforcement of Hanbali-derived codes), not merely persuasion. Theater is 0.35: the legal work is largely functional, but a growing share of contemporary activity is institutional performance. Accessibility collapse is 0.5: the method declares alternatives invalid, yet rival schools remain practically available, so collapse is partial. Resistance is 0.6: the reading has met continuous argument from other schools and from within its own tradition. All three temporal metrics share one time grid, so no metric is sampled on a different grid; the 935 spike records the Baghdad enforcement era, and the modern rise records the state alliance.
 *
 * PERSPECTIVAL GAP:
 *   From the textualist ulama's seat the arrangement is the preservation of revelation; their Ï computes near the beneficiary end because they collect standing and office while bearing little of the cost of indeterminacy. From the rationalist jurists' seat the same structure is an argumentative exclusion order: their reasoning is not refuted but ruled inadmissible, and their Ï computes near the target end. The customary communities never appear as parties at all; their exclusion is structural, which is why the access-collapse figure rather than the suppression figure carries their cost. The two state seats share a power atom but sit differently: the Abbasid state flogged the school's founder and later endowed its teaching (hence arbitrage), while the Saudi state is constituted in alliance with it and cannot easily leave (hence constrained).
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: textualist_ulama. Victims: rationalist_jurists and customary_practice_communities. The derivation should give the ulama a low d (they receive standing and offices and have a real though constrained exit through the plural market for legal authority) and the victims a high d (they bear the costs and their exit is constrained by the fact that the alternative is a whole social world). Ordinary Muslims sit near symmetric: they receive legal determinacy and pay for it with a narrowed argumentative space and with the enforcement costs of the establishment. Both state seats derive neutral d because receiving legitimacy and providing enforcement are not separable at the power-atom granularity the derivation uses; no override is authored because an override keyed to 'institutional' would apply to both and therefore would not distinguish them.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether this reading is a tangled rope (genuine coordination plus asymmetric extraction) or a snare (coordination as cover). Evidence for tangled rope: the method actually produces answers to novel questions, participation is real, and the school survived long periods without state power, which a pure extraction mechanism would not. Evidence for snare: the unanimity requirement makes consensus circular, since dissenters are excluded by definition, so part of the coordination is manufactured. Founding-problem status is authored as contested rather than dead: the problem of extending a fixed text is live, and the anti-analogy mandate is disputed even inside the tradition, where later Hanbali jurists used analogy and public-welfare reasoning extensively. That is the honest record: not a zombie institution but a live and contested one.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_under_determination,
    'Is the kernel the revealed text itself or the interpretive tradition stabilized above it, and would the sibling readings classify differently because of structure or because each locates the kernel differently?',
    'Author the hanafi, maliki, and shafii readings against the same schema and compare per-seat classifications across the family.',
    'If the readings'' Îµ values converge, the reading choice does no structural work and the kernel dominates; if they diverge widely, the reading is the primary variable and cross-reading comparison must say so.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_under_determination, conceptual, 'This is one reading of a contested kernel; framing under-determination.').

omega_variable(
    qiyas_rejection_practice_gap,
    'Does declaring analogical reasoning impermissible actually eliminate it, or does it reappear under other names (the text''s evident meaning, public welfare, presumption of continuity)?',
    'Survey the school''s substantive rulings for cases with no direct text and check whether the stated grounds are analogical in structure even when not labeled as such.',
    'If analogy persists under other names, the measured extractiveness attaches to the labeling regime rather than to the reasoning it claims to exclude, and the constraint is better described as boundary maintenance than as a derivation method.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(qiyas_rejection_practice_gap, empirical, 'Whether the anti-analogy mandate is a real exclusion or a renaming.').

omega_variable(
    unanimity_consensus_construction,
    'Is the claimed unanimous consensus an empirical record of agreement, or a scholarly construction that excludes dissenting voices by defining only some opinions as admissible?',
    'Compare the participants named in classical consensus claims with the jurists and communities who actually dissented in the same period.',
    'If consensus is constructed, the coordination function is partly circular and the exclusion of rationalist jurists is built into the consensus rule itself; that raises the extraction measure and pushes the seat toward a snare classification.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(unanimity_consensus_construction, empirical, 'Whether unanimity is recorded or stipulated.').

omega_variable(
    state_patronage_dependence,
    'Does the reading persist because of state patronage, or because of community-level transmission that would survive without it?',
    'Compare institutional vitality in periods and places without state power against those with it (pre-Wahhabi communities, minority communities, non-state Salafi networks).',
    'If it survives without the state, suppression is lower than the coercion record suggests and the coordination reading is strengthened; if it depends on the state, the arrangement is closer to a state-backed snare and the beneficiary seat should include the state.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(state_patronage_dependence, empirical, 'State-backed versus community-backed persistence.').

omega_variable(
    suppression_mechanism_ambiguity,
    'Is the measured suppression structural (state and institutional coercion) or internalized (the governed accept the method as divine and police themselves)?',
    'Post-relaxation trajectory: if compliance and self-censure persist after formal enforcement is removed, the suppression is partly internalized.',
    'If internalized, effective suppression is higher than the structural measure suggests, the governed''s exit options are worse than ''constrained'', and the target seats'' Ï rises.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(suppression_mechanism_ambiguity, empirical, 'Structural versus internalized suppression of alternatives.').

omega_variable(
    authority_grounding_framing,
    'Does the school''s authority come from lineage (transmission from the salaf) or from extraction (a scholarly class preventing kernel revision because its standing depends on the text remaining unrevised)?',
    'Test whether authority survives when the interpretive monopoly is broken (rival schools holding courts, modern codification bypassing the ulama): lineage predicts survival through community, extraction predicts collapse with monopoly.',
    'If extraction is the operative grounding, the interpretation layer should be read as a buffer protecting the scholarly class rather than a transmission chain, and the classification shifts from tangled rope toward snare.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(authority_grounding_framing, conceptual, 'Lineage versus extraction as the authority''s operative grounding.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(jurisprudential_method_kernel__hanbali_reading, 780, 2020).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(juri_tr_t780, jurisprudential_method_kernel__hanbali_reading, theater_ratio, 780, 0.1).
narrative_ontology:measurement(juri_tr_t855, jurisprudential_method_kernel__hanbali_reading, theater_ratio, 855, 0.12).
narrative_ontology:measurement(juri_tr_t935, jurisprudential_method_kernel__hanbali_reading, theater_ratio, 935, 0.26).
narrative_ontology:measurement(juri_tr_t1100, jurisprudential_method_kernel__hanbali_reading, theater_ratio, 1100, 0.22).
narrative_ontology:measurement(juri_tr_t1300, jurisprudential_method_kernel__hanbali_reading, theater_ratio, 1300, 0.28).
narrative_ontology:measurement(juri_tr_t1744, jurisprudential_method_kernel__hanbali_reading, theater_ratio, 1744, 0.2).
narrative_ontology:measurement(juri_tr_t1925, jurisprudential_method_kernel__hanbali_reading, theater_ratio, 1925, 0.26).
narrative_ontology:measurement(juri_tr_t2020, jurisprudential_method_kernel__hanbali_reading, theater_ratio, 2020, 0.35).

% Extraction over time
narrative_ontology:measurement(juri_be_t780, jurisprudential_method_kernel__hanbali_reading, base_extractiveness, 780, 0.42).
narrative_ontology:measurement(juri_be_t855, jurisprudential_method_kernel__hanbali_reading, base_extractiveness, 855, 0.48).
narrative_ontology:measurement(juri_be_t935, jurisprudential_method_kernel__hanbali_reading, base_extractiveness, 935, 0.57).
narrative_ontology:measurement(juri_be_t1100, jurisprudential_method_kernel__hanbali_reading, base_extractiveness, 1100, 0.54).
narrative_ontology:measurement(juri_be_t1300, jurisprudential_method_kernel__hanbali_reading, base_extractiveness, 1300, 0.6).
narrative_ontology:measurement(juri_be_t1744, jurisprudential_method_kernel__hanbali_reading, base_extractiveness, 1744, 0.68).
narrative_ontology:measurement(juri_be_t1925, jurisprudential_method_kernel__hanbali_reading, base_extractiveness, 1925, 0.62).
narrative_ontology:measurement(juri_be_t2020, jurisprudential_method_kernel__hanbali_reading, base_extractiveness, 2020, 0.68).

% Suppression requirement over time
narrative_ontology:measurement(juri_su_t780, jurisprudential_method_kernel__hanbali_reading, suppression_requirement, 780, 0.2).
narrative_ontology:measurement(juri_su_t855, jurisprudential_method_kernel__hanbali_reading, suppression_requirement, 855, 0.25).
narrative_ontology:measurement(juri_su_t935, jurisprudential_method_kernel__hanbali_reading, suppression_requirement, 935, 0.55).
narrative_ontology:measurement(juri_su_t1100, jurisprudential_method_kernel__hanbali_reading, suppression_requirement, 1100, 0.4).
narrative_ontology:measurement(juri_su_t1300, jurisprudential_method_kernel__hanbali_reading, suppression_requirement, 1300, 0.5).
narrative_ontology:measurement(juri_su_t1744, jurisprudential_method_kernel__hanbali_reading, suppression_requirement, 1744, 0.5).
narrative_ontology:measurement(juri_su_t1925, jurisprudential_method_kernel__hanbali_reading, suppression_requirement, 1925, 0.55).
narrative_ontology:measurement(juri_su_t2020, jurisprudential_method_kernel__hanbali_reading, suppression_requirement, 2020, 0.66).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(jurisprudential_method_kernel__hanbali_reading, information_standard).
narrative_ontology:affects_constraint(jurisprudential_method_kernel__hanbali_reading, jurisprudential_method_kernel__hanafi_reading).
narrative_ontology:affects_constraint(jurisprudential_method_kernel__hanbali_reading, jurisprudential_method_kernel__maliki_reading).
narrative_ontology:affects_constraint(jurisprudential_method_kernel__hanbali_reading, jurisprudential_method_kernel__shafii_reading).

% DUAL FORMULATION NOTE:
% The jurisprudential method kernel is decomposed into four readings (hanafi, hanbali, maliki, shafii). They share the same revealed-text kernel but ground legal extension differently: reason (hanafi), Medinan practice (maliki), a four-tier hierarchy ending in analogy (shafii), and transmission plus unanimity only (hanbali). Each is authored as its own constraint with its own Îµ because the readings differ in how much the method extracts and from whom.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
