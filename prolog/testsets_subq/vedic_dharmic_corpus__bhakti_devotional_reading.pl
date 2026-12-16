% ============================================================================
% CONSTRAINT STORY: vedic_dharmic_corpus__bhakti_devotional_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_vedic_dharmic_corpus__bhakti_devotional_reading, []).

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
    narrative_ontology:suppression_profile/2,
    narrative_ontology:coordination_type/2,
    constraint_indexing:constraint_classification/3,
    narrative_ontology:constraint_stakeholder/7,
    narrative_ontology:stakeholder_secondary_role/3,
    narrative_ontology:disappearance_verdict/2,
    narrative_ontology:founding_problem_status/2,
    narrative_ontology:stakeholder_gain_flow/2,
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
 *   constraint_id: vedic_dharmic_corpus__bhakti_devotional_reading
 *   human_readable: Bhakti Devotional Access Reading of the Vedic-Dharmic Corpus
 *   domain: religious/social-stratification/interpretive-legitimacy
 *
 * SUMMARY:
 *   This story is one reading of the vedic_dharmic_corpus kernel: the bhakti
 *   devotional reading, which holds that sincere devotion rather than birth
 *   determines spiritual authority and that direct access to the divine
 *   bypasses caste qualification. It is generated as a clean,
 *   epsilon-invariant constraint in its own right; the hereditary-monopoly
 *   and reformist-egalitarian readings are separate constraints in separate
 *   files, not qualifications folded into this one. The reading's
 *   institutional carriers are the bhakti sampradayas, which genuinely opened
 *   worship, teaching, and community to avarna and women devotees while
 *   retaining hereditary Brahmin officiants, sanctum restrictions, and
 *   gender-based ritual office in many temples. The reading therefore
 *   coordinates devotional life across caste lines and simultaneously leaves
 *   a residual caste order in place. The claimed type (rope) is the type
 *   believed structurally true of the reading's coordination function; the
 *   authored metrics describe actual operation, including the residual
 *   extraction, and the engine computes per-seat types from the structural
 *   data.
 *
 * KEY AGENTS:
 *   - bhakti_sampradaya_leadership: agenda setter (organized/constrained) - administers initiation and worship, draws authority from the claim
 *   - avarna_devotees: primary target (powerless/constrained) - gain devotional access, bear residual ritual exclusion
 *   - women_devotees: target (powerless/constrained) - admitted to practice, excluded from ritual office
 *   - hereditary_brahmin_priesthood: institutional agenda setter (institutional/constrained) - controls temple ritual, loses exclusive authority
 *   - savarna_devotees: beneficiary (moderate/mobile) - gain devotional access without losing caste privilege
 *   - anti_caste_movements: excluded (organized/constrained) - press for abolition of hereditary priesthood, not seated in doctrinal councils
 *   - constitutional_courts: analytical observer (institutional/analytical) - adjudicate temple entry and denominational rights
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(vedic_dharmic_corpus__bhakti_devotional_reading, 0.4).
domain_priors:suppression_score(vedic_dharmic_corpus__bhakti_devotional_reading, 0.3).
domain_priors:theater_ratio(vedic_dharmic_corpus__bhakti_devotional_reading, 0.28).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(vedic_dharmic_corpus__bhakti_devotional_reading, extractiveness, 0.4).
narrative_ontology:constraint_metric(vedic_dharmic_corpus__bhakti_devotional_reading, suppression_requirement, 0.3).
narrative_ontology:constraint_metric(vedic_dharmic_corpus__bhakti_devotional_reading, theater_ratio, 0.28).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(vedic_dharmic_corpus__bhakti_devotional_reading, accessibility_collapse, 0.32).
narrative_ontology:constraint_metric(vedic_dharmic_corpus__bhakti_devotional_reading, resistance, 0.52).

% --- Constraint claim ---
narrative_ontology:constraint_claim(vedic_dharmic_corpus__bhakti_devotional_reading, rope).
narrative_ontology:human_readable(vedic_dharmic_corpus__bhakti_devotional_reading, "Bhakti Devotional Access Reading of the Vedic-Dharmic Corpus").
narrative_ontology:topic_domain(vedic_dharmic_corpus__bhakti_devotional_reading, "religious/social-stratification/interpretive-legitimacy").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(vedic_dharmic_corpus__bhakti_devotional_reading, '9654848a-152c-4030-aa6f-fe7deeabdfde').
narrative_ontology:cs_kernel_codification('9654848a-152c-4030-aa6f-fe7deeabdfde', fixed_text).
narrative_ontology:cs_authority_grounding('9654848a-152c-4030-aa6f-fe7deeabdfde', practice).
narrative_ontology:cs_interpretation_layer_present('9654848a-152c-4030-aa6f-fe7deeabdfde').
narrative_ontology:cs_reading_relation('9654848a-152c-4030-aa6f-fe7deeabdfde', vedic_dharmic_corpus__hereditary_monopoly_reading, coexists_with).
narrative_ontology:cs_reading_relation('9654848a-152c-4030-aa6f-fe7deeabdfde', vedic_dharmic_corpus__reformist_egalitarian_reading, influences).
narrative_ontology:cs_axiom('9654848a-152c-4030-aa6f-fe7deeabdfde', foundational, sincere_bhakti_supersedes_birth_authority).
narrative_ontology:cs_axiom_status(sincere_bhakti_supersedes_birth_authority, holdable).
narrative_ontology:cs_axiom_grounding('9654848a-152c-4030-aa6f-fe7deeabdfde', sincere_bhakti_supersedes_birth_authority, theological).
narrative_ontology:cs_axiom('9654848a-152c-4030-aa6f-fe7deeabdfde', secondary, direct_devotional_access_without_priestly_mediation).
narrative_ontology:cs_axiom_status(direct_devotional_access_without_priestly_mediation, holdable).
narrative_ontology:cs_axiom_grounding('9654848a-152c-4030-aa6f-fe7deeabdfde', direct_devotional_access_without_priestly_mediation, deontological).
narrative_ontology:cs_reference_frame('9654848a-152c-4030-aa6f-fe7deeabdfde', devotional_sincerity_as_authority_source).
narrative_ontology:cs_drift_state('9654848a-152c-4030-aa6f-fe7deeabdfde', contemporary_temple_entry_jurisprudence, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('9654848a-152c-4030-aa6f-fe7deeabdfde', '').
narrative_ontology:cs_kernel_id(vedic_dharmic_corpus__bhakti_devotional_reading, vedic_dharmic_corpus).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(vedic_dharmic_corpus__bhakti_devotional_reading, bhakti_sampradaya_leadership).
narrative_ontology:constraint_beneficiary(vedic_dharmic_corpus__bhakti_devotional_reading, savarna_devotees).
narrative_ontology:constraint_victim(vedic_dharmic_corpus__bhakti_devotional_reading, avarna_devotees).
narrative_ontology:constraint_victim(vedic_dharmic_corpus__bhakti_devotional_reading, women_devotees).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(vedic_dharmic_corpus__bhakti_devotional_reading, avarna_devotees).
narrative_ontology:constraint_beneficiary(vedic_dharmic_corpus__bhakti_devotional_reading, women_devotees).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers initiation, teaching, and congregational worship in devotional lineages that hold sincere devotion to outrank birth. Draws authority, followers, and material support from the claim, while often retaining hereditary Brahmin officiants for temple rites and defending its own lineage hierarchy. Leaving the tradition would cost its leaders their institutional identity and livelihood.
narrative_ontology:constraint_stakeholder(vedic_dharmic_corpus__bhakti_devotional_reading, bhakti_sampradaya_leadership, agenda_setter,
    organized, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(vedic_dharmic_corpus__bhakti_devotional_reading, bhakti_sampradaya_leadership, beneficiary).

% Find in devotional communities a form of worship, dignity, and teaching open to them without birth qualification, but remain largely barred from priestly office, inner sanctums, and ritual authority. The community is often their primary source of meaning, so exit would mean abandoning it; the residual exclusions are costs they still carry.
narrative_ontology:constraint_stakeholder(vedic_dharmic_corpus__bhakti_devotional_reading, avarna_devotees, payer,
    powerless, biographical, constrained, regional).
narrative_ontology:stakeholder_secondary_role(vedic_dharmic_corpus__bhakti_devotional_reading, avarna_devotees, beneficiary).

% Admitted to devotional singing, service, and often teaching, yet generally excluded from formal ritual office and from many sanctums. Their practice is celebrated as exemplary devotion while institutional authority remains male and often hereditary.
narrative_ontology:constraint_stakeholder(vedic_dharmic_corpus__bhakti_devotional_reading, women_devotees, payer,
    powerless, biographical, constrained, regional).
narrative_ontology:stakeholder_secondary_role(vedic_dharmic_corpus__bhakti_devotional_reading, women_devotees, beneficiary).

% Controls ritual procedure, purity rules, and access to many temples. The devotional claim erodes their exclusive spiritual authority and can reduce their ritual income, though they retain the power to refuse entry and to define who may officiate. Their standing is tied to the hereditary order the devotional reading contests.
narrative_ontology:constraint_stakeholder(vedic_dharmic_corpus__bhakti_devotional_reading, hereditary_brahmin_priesthood, agenda_setter,
    institutional, generational, constrained, national).

% Participate in devotional practice without surrendering caste privilege; can move between the devotional community and the social advantages of birth. The reading gives them spiritual access without imposing the costs it places on those born outside the twice-born order.
narrative_ontology:constraint_stakeholder(vedic_dharmic_corpus__bhakti_devotional_reading, savarna_devotees, beneficiary,
    moderate, biographical, mobile, regional).

% Reject the devotional reading as a partial emancipation that leaves ritual hierarchy intact; would press for the abolition of hereditary priesthood and temple exclusion, but are not admitted to the doctrinal councils that define devotional authority.
narrative_ontology:constraint_stakeholder(vedic_dharmic_corpus__bhakti_devotional_reading, anti_caste_movements, excluded,
    organized, generational, constrained, national).

% Adjudicate disputes over temple entry, priestly appointment, and denominational rights. Treat the devotional claim as one interpretation among the readings of the corpus, weighing it against equality guarantees; they can alter enforcement but do not administer worship.
narrative_ontology:constraint_stakeholder(vedic_dharmic_corpus__bhakti_devotional_reading, constitutional_courts, observer,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(vedic_dharmic_corpus__bhakti_devotional_reading, diffuse).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Organizes worship, teaching, and community around devotional sincerity rather than birth, allowing excluded groups to participate in religious life without hereditary priestly mediation.
% TRANSFER_FUNCTION: Moves spiritual authority and the labor of worship from hereditary priests toward devotional teachers and congregations; moves donations, deference, and service from devotees toward sampradaya leadership; leaves residual ritual exclusion as a cost borne by avarna and women devotees.
% ABSENT_VOICES: Avarna devotees denied priestly office and women denied ritual authority are seated only as payers, rarely in the councils that define devotional doctrine. Anti-caste movements object that the reading legitimizes hierarchy it could dissolve, but are structurally excluded from those councils. Hereditary priests' objections to devotional leveling are also largely absent from the reading's self-description.
% DISAPPEARANCE_RATIONALE: If the devotional reading vanished overnight, its communities would lose the doctrinal warrant for cross-caste participation, temple access would contract toward birth-based rules, and the sampradayas would have to reconstitute their authority on another basis; the social order would rearrange around hereditary ritual monopoly.
% FOUNDING_PROBLEM: Birth-based exclusion from religious practice and spiritual authority: large populations were barred from worship, teaching, and ritual office by varna status.
% FOUNDING_PROBLEM_CORROBORATION: Avarna and women devotees, and constitutional courts adjudicating temple-entry cases, attest that birth- and gender-based exclusion from ritual office persists. The sampradaya leadership attests the doctrinal claim but is an interested party; independent legal records and the testimony of excluded practitioners corroborate the ongoing problem.
narrative_ontology:disappearance_verdict(vedic_dharmic_corpus__bhakti_devotional_reading, world_rearranges).
narrative_ontology:founding_problem_status(vedic_dharmic_corpus__bhakti_devotional_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(vedic_dharmic_corpus__bhakti_devotional_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(vedic_dharmic_corpus__bhakti_devotional_reading, 'none', 1).
narrative_ontology:epsilon_provenance(vedic_dharmic_corpus__bhakti_devotional_reading, 0.4, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(vedic_dharmic_corpus__bhakti_devotional_reading_tests).
:- end_tests(vedic_dharmic_corpus__bhakti_devotional_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate (0.40): the reading delivers real access but does not eliminate ritual exclusion, and the devotional institutions that carry it depend on the surrounding caste order for liturgy and legitimacy. Suppression is low-to-moderate (0.30) because the reading is primarily a coordination norm rather than a coercive apparatus; the coercive elements (sanctum restrictions, priestly refusal) are inherited from the temple order rather than generated by devotional doctrine. Theater ratio (0.28) reflects the gap between public inclusivity and retained ritual monopoly. Accessibility collapse (0.32) is low-to-moderate: alternatives exist (reformist movements, other religious traditions, secular exit), but community and identity make exit costly. Resistance (0.52) comes from hereditary ritual authorities and from internalized caste norms. The measurement series run on one shared grid (0, 6, 12, 18, 24, 30) with slowly rising extractiveness and theater ratio as devotional institutions consolidated property and ritual arrangements. The identity-coordination function is genuine: devotional membership and authority are identity-constituted. But identity framing can also cover extraction, and the residual exclusion is not dissolved by the coordination function.
 *
 * PERSPECTIVAL GAP:
 *   From the sampradaya leadership's seat the arrangement is a genuine devotional coordination it built and maintains, with caste restrictions belonging to a temple order it does not control. From the avarna and women devotees' seats the same arrangement is conditional inclusion: access to worship without access to authority. Savarna devotees experience it as purely additive. The hereditary priesthood experiences it as erosion of its monopoly. The engine computes these divergences from power, exit, and the beneficiary/victim declarations; the claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are the sampradaya leadership and savarna devotees: they collect legitimacy, support, or spiritual access with little of the cost. Victims are avarna and women devotees: they bear the residual exclusion, and their exit is constrained by community, identity, and the absence of equally meaningful alternatives, which pushes their effective directionality toward the target end. The leadership is organized but constrained by orthodox ritual dependencies; savarna devotees have the most mobile exit and sit nearest the beneficiary end. No single seat captures the residual extraction: the priesthood, the sampradaya leadership, and caste-privileged patrons each receive part of it, so the receipt is diffuse. No directionality overrides are declared because the derivation from beneficiary/victim declarations and exit options captures the structure.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification problem is to avoid two errors. The first is reading bhakti as pure coordination because its doctrine is egalitarian, which would hide the residual extraction borne by avarna and women devotees. The second is reading it as pure extraction because caste hierarchy persists, which would hide the genuine coordination it provides and the real devotion of its participants. Moderate extractiveness with a claimed rope captures the hybrid: a real coordination function that has not outlived its mandate, carrying an inherited extraction it did not create but does reproduce. The R5 genealogy is live rather than dead: the founding problem, birth-based exclusion from religious authority, persists, so the arrangement is not a zombie; it is an incomplete solution.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    bhakti_access_scope,
    'Does the bhakti reading''s access extend to ritual office and sanctum entry, or only to congregational worship and teaching?',
    'Comparative institutional study of sampradayas that ordain non-Brahmins and open sanctums versus those that retain hereditary officiants.',
    'If access is confined to congregational practice, the victim set remains large and effective extraction is higher; if it reaches ritual office, the constraint approaches pure coordination.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(bhakti_access_scope, empirical, 'Scope of devotional access: congregational practice versus ritual office.').

omega_variable(
    kernel_reading_location,
    'Where does this reading locate authority in the vedic_dharmic_corpus kernel, and what would a sibling reading change structurally?',
    'Compare this reading against hereditary_monopoly_reading and reformist_egalitarian_reading on the authority locus: birth, devotional sincerity, or constitutional reason.',
    'The hereditary reading would make Brahmin lineages the beneficiary and avarna devotees the victims; the reformist reading would shift authority to legal-rational institutions. This reading''s rope classification holds only while authority is located in devotional practice rather than ritual office.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Kernel-reading location: birth versus devotion versus constitutional reason.').

omega_variable(
    suppression_internalization,
    'Is the residual exclusion borne by avarna and women devotees structural (temple rules, priestly refusal) or internalized (devotees accepting restricted roles as spiritually appropriate)?',
    'Post-exclusion trajectory: if devotees continue to accept restricted roles after formal barriers are removed, the suppression is partly internalized.',
    'If internalized, effective suppression is higher than the structural measure suggests and the coordination reading is more compromised.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_internalization, empirical, 'Structural versus internalized residual exclusion.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(vedic_dharmic_corpus__bhakti_devotional_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(vedi_tr_t0, vedic_dharmic_corpus__bhakti_devotional_reading, theater_ratio, 0, 0.12).
narrative_ontology:measurement(vedi_tr_t6, vedic_dharmic_corpus__bhakti_devotional_reading, theater_ratio, 6, 0.16).
narrative_ontology:measurement(vedi_tr_t12, vedic_dharmic_corpus__bhakti_devotional_reading, theater_ratio, 12, 0.2).
narrative_ontology:measurement(vedi_tr_t18, vedic_dharmic_corpus__bhakti_devotional_reading, theater_ratio, 18, 0.23).
narrative_ontology:measurement(vedi_tr_t24, vedic_dharmic_corpus__bhakti_devotional_reading, theater_ratio, 24, 0.26).
narrative_ontology:measurement(vedi_tr_t30, vedic_dharmic_corpus__bhakti_devotional_reading, theater_ratio, 30, 0.28).

% Extraction over time
narrative_ontology:measurement(vedi_be_t0, vedic_dharmic_corpus__bhakti_devotional_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(vedi_be_t6, vedic_dharmic_corpus__bhakti_devotional_reading, base_extractiveness, 6, 0.32).
narrative_ontology:measurement(vedi_be_t12, vedic_dharmic_corpus__bhakti_devotional_reading, base_extractiveness, 12, 0.35).
narrative_ontology:measurement(vedi_be_t18, vedic_dharmic_corpus__bhakti_devotional_reading, base_extractiveness, 18, 0.37).
narrative_ontology:measurement(vedi_be_t24, vedic_dharmic_corpus__bhakti_devotional_reading, base_extractiveness, 24, 0.39).
narrative_ontology:measurement(vedi_be_t30, vedic_dharmic_corpus__bhakti_devotional_reading, base_extractiveness, 30, 0.4).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(vedic_dharmic_corpus__bhakti_devotional_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(vedic_dharmic_corpus__bhakti_devotional_reading, identity_coordination).
narrative_ontology:affects_constraint(vedic_dharmic_corpus__bhakti_devotional_reading, vedic_dharmic_corpus__hereditary_monopoly_reading).
narrative_ontology:affects_constraint(vedic_dharmic_corpus__bhakti_devotional_reading, vedic_dharmic_corpus__reformist_egalitarian_reading).

% DUAL FORMULATION NOTE:
% The vedic_dharmic_corpus kernel decomposes into three readings with structurally distinct epsilon values: the hereditary_monopoly_reading treats birth as the authority source (high extraction for avarna, beneficiary = Brahmin lineages), the reformist_egalitarian_reading relocates authority to constitutional reason (assessed against the standing ritual order), and this bhakti_devotional_reading locates authority in devotional sincerity (moderate extraction around 0.40; the victim set shrinks but residual ritual exclusion persists). They are linked because they share the kernel text but differ in where authority is located.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
