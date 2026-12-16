% ============================================================================
% CONSTRAINT STORY: lausanne_minority_protections__restrictive_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-25
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_lausanne_minority_protections__restrictive_reading, []).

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
 *   constraint_id: lausanne_minority_protections__restrictive_reading
 *   human_readable: Lausanne Minority Protection Limited to Individual Worship (Restrictive Reading)
 *   domain: international_law/religious_governance/minority_rights
 *
 * SUMMARY:
 *   The Lausanne Peace Treaty of 1923 contains the surviving legal framework
 *   for the non-Muslim communities left in Turkey after the population
 *   exchange. Articles 38-44 promise free exercise of religion and the right
 *   of religious communities to establish and maintain institutions, Article
 *   40 names churches, synagogues, cemeteries and other religious
 *   establishments, and Article 35 provides that minority rights may be
 *   exercised under domestic legislation. This constraint is the reading in
 *   which the guarantees reduce to individual worship: the treaty secures a
 *   person's right to pray, while institutional autonomy, property ownership
 *   and theological education remain ordinary domestic matters. Under that
 *   reading the communities keep liturgy but lose the institutional capacity
 *   that makes liturgy transmissible - legal personality, title to property,
 *   and the ability to train clergy. The reading has been enacted through the
 *   1936 declaration regime for foundations, the 1971 closure of Halki, and
 *   the refusal to recognize the Patriarchate's corporate status; it is the
 *   operative reading of the Turkish administration and judiciary.
 *
 * KEY AGENTS:
 *   - turkish_foundations_authority: administers minority foundations and classifies their property against the 1936 declarations (agenda_setter/beneficiary, institutional/arbitrage)
 *   - turkish_treasury: residual title-holder of classified-out property (beneficiary, institutional/arbitrage)
 *   - ecumenical_patriarchate: Greek Orthodox Patriarchate at Fener, denied legal personality (payer, moderate/identity_locked)
 *   - greek_orthodox_foundations: parish and school foundations losing property (payer, powerless/trapped)
 *   - armenian_and_syriac_foundations: same regime, less visibility (payer, powerless/trapped)
 *   - clergy_formation_aspirants: priesthood candidates blocked by the seminary closure (payer, powerless/constrained)
 *   - minority_community_laity: individual worshippers holding only the worship right (excluded, moderate/constrained)
 *   - turkish_courts: apply general law to religious institutions and control the pace of remedies (agenda_setter, institutional/arbitrage)
 *   - european_court_of_human_rights: returns individual properties, cannot change the reading (observer, institutional/analytical)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(lausanne_minority_protections__restrictive_reading, 0.82).
domain_priors:suppression_score(lausanne_minority_protections__restrictive_reading, 0.78).
domain_priors:theater_ratio(lausanne_minority_protections__restrictive_reading, 0.55).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(lausanne_minority_protections__restrictive_reading, extractiveness, 0.82).
narrative_ontology:constraint_metric(lausanne_minority_protections__restrictive_reading, suppression_requirement, 0.78).
narrative_ontology:constraint_metric(lausanne_minority_protections__restrictive_reading, theater_ratio, 0.55).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(lausanne_minority_protections__restrictive_reading, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(lausanne_minority_protections__restrictive_reading, resistance, 0.58).

% --- Constraint claim ---
narrative_ontology:constraint_claim(lausanne_minority_protections__restrictive_reading, snare).
narrative_ontology:human_readable(lausanne_minority_protections__restrictive_reading, "Lausanne Minority Protection Limited to Individual Worship (Restrictive Reading)").
narrative_ontology:topic_domain(lausanne_minority_protections__restrictive_reading, "international_law/religious_governance/minority_rights").

domain_priors:requires_active_enforcement(lausanne_minority_protections__restrictive_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(lausanne_minority_protections__restrictive_reading, '0d24c0fc-aeae-42e3-a0c7-2ebcfe42e733').
narrative_ontology:cs_kernel_codification('0d24c0fc-aeae-42e3-a0c7-2ebcfe42e733', fixed_text).
narrative_ontology:cs_authority_grounding('0d24c0fc-aeae-42e3-a0c7-2ebcfe42e733', extraction).
narrative_ontology:cs_interpretation_layer_present('0d24c0fc-aeae-42e3-a0c7-2ebcfe42e733').
narrative_ontology:cs_reading_relation('0d24c0fc-aeae-42e3-a0c7-2ebcfe42e733', lausanne_minority_protections__expansive_reading, forecloses).
narrative_ontology:cs_reading_relation('0d24c0fc-aeae-42e3-a0c7-2ebcfe42e733', lausanne_minority_protections__guarantor_reading, influences).
narrative_ontology:cs_axiom('0d24c0fc-aeae-42e3-a0c7-2ebcfe42e733', foundational, treaty_guarantees_are_individual_worship_rights).
narrative_ontology:cs_axiom_status(treaty_guarantees_are_individual_worship_rights, holdable).
narrative_ontology:cs_axiom_grounding('0d24c0fc-aeae-42e3-a0c7-2ebcfe42e733', treaty_guarantees_are_individual_worship_rights, conventional).
narrative_ontology:cs_axiom('0d24c0fc-aeae-42e3-a0c7-2ebcfe42e733', foundational, institutional_religious_capacity_is_domestic_jurisdiction).
narrative_ontology:cs_axiom_status(institutional_religious_capacity_is_domestic_jurisdiction, holdable).
narrative_ontology:cs_axiom_grounding('0d24c0fc-aeae-42e3-a0c7-2ebcfe42e733', institutional_religious_capacity_is_domestic_jurisdiction, conventional).
narrative_ontology:cs_reference_frame('0d24c0fc-aeae-42e3-a0c7-2ebcfe42e733', individual_worship_only_baseline).
narrative_ontology:cs_drift_state('0d24c0fc-aeae-42e3-a0c7-2ebcfe42e733', contemporary_post_ecthr_jurisprudence, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('0d24c0fc-aeae-42e3-a0c7-2ebcfe42e733', '').
narrative_ontology:cs_kernel_id(lausanne_minority_protections__restrictive_reading, lausanne_minority_protections).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(lausanne_minority_protections__restrictive_reading, turkish_foundations_authority).
narrative_ontology:constraint_beneficiary(lausanne_minority_protections__restrictive_reading, turkish_treasury).
narrative_ontology:constraint_victim(lausanne_minority_protections__restrictive_reading, ecumenical_patriarchate).
narrative_ontology:constraint_victim(lausanne_minority_protections__restrictive_reading, greek_orthodox_foundations).
narrative_ontology:constraint_victim(lausanne_minority_protections__restrictive_reading, armenian_and_syriac_foundations).
narrative_ontology:constraint_victim(lausanne_minority_protections__restrictive_reading, clergy_formation_aspirants).
narrative_ontology:constraint_vindicates(lausanne_minority_protections__restrictive_reading, secular_state_supervision_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the community foundations that hold minority church, school and hospital property. It approves acquisitions, repairs, budgets and trustee slates, and measures each foundation's assets against the single 1936 declaration it was once required to file. A foundation cannot buy, sell or repair property without its consent, and its classification decisions determine which buildings remain with a community and which do not. It writes the rules it applies and bears none of their cost.
narrative_ontology:constraint_stakeholder(lausanne_minority_protections__restrictive_reading, turkish_foundations_authority, agenda_setter,
    institutional, generational, arbitrage, national).
narrative_ontology:stakeholder_secondary_role(lausanne_minority_protections__restrictive_reading, turkish_foundations_authority, beneficiary).

% Holds title to immovable property classified as outside a foundation's 1936 declaration, or that has otherwise lapsed to the state. It rents, transfers or leaves dormant the buildings involved, some of them churches, schools and monasteries. It does none of the administering; it receives the resulting assets and whatever income they yield.
narrative_ontology:constraint_stakeholder(lausanne_minority_protections__restrictive_reading, turkish_treasury, beneficiary,
    institutional, generational, arbitrage, national).

% The Greek Orthodox Patriarchate of Constantinople, seated at Fener. Turkish law does not recognize it as a legal person: it holds no charter, its 'ecumenical' title is treated as an ecclesiastical rank with no legal effect, and its clergy must be Turkish citizens. It can conduct worship, but it cannot own property in its own name, cannot litigate as an institution over its own assets, and cannot train clergy inside Turkey. Its historic seat is inseparable from what it claims to be, so leaving is not an option in the way it is for an ordinary organization.
narrative_ontology:constraint_stakeholder(lausanne_minority_protections__restrictive_reading, ecumenical_patriarchate, payer,
    moderate, generational, identity_locked, global).

% Parish, school and hospital foundations of the Greek Orthodox community in Istanbul, Imbros and Tenedos. After decades of restricted board elections and property losses they operate under a partial reform regime: some properties were returned after 2011, most were not. Their membership shrinks through emigration and age, and each foundation's survival turns on classification decisions it can contest only slowly and at high cost.
narrative_ontology:constraint_stakeholder(lausanne_minority_protections__restrictive_reading, greek_orthodox_foundations, payer,
    powerless, biographical, trapped, regional).

% Armenian Patriarchate foundations in Istanbul and Syriac Orthodox foundations centered on Tur Abdin. They meet the same declaration-and-trusteeship regime without the international visibility of the Greek Patriarchate. Syriac monasteries have also faced cadastral decisions assigning their land to the Treasury and to neighboring villages, litigated over years while the monastic community stays in place.
narrative_ontology:constraint_stakeholder(lausanne_minority_protections__restrictive_reading, armenian_and_syriac_foundations, payer,
    powerless, biographical, trapped, regional).

% People preparing for the priesthood, including Greek Orthodox candidates for a Patriarchate that requires Turkish citizens. The Halki Theological Seminary on Heybeliada has been closed since 1971 under the requirement that higher religious education be integrated into the state university system. Candidates study in Greece, Germany or the United States when they can, and return to a clergy shortage no domestic institution can relieve.
narrative_ontology:constraint_stakeholder(lausanne_minority_protections__restrictive_reading, clergy_formation_aspirants, payer,
    powerless, biographical, constrained, national).

% Individual members of the Greek, Armenian and Syriac communities. They hold the worship right that this reading protects: they can attend liturgy. They do not hold the institutional levers; foundation governance is set by statute, the treaty interpretation is not theirs to make, and most of them can emigrate to kin communities abroad in a way that the institutions cannot.
narrative_ontology:constraint_stakeholder(lausanne_minority_protections__restrictive_reading, minority_community_laity, excluded,
    moderate, biographical, constrained, local).

% Hear property and status cases involving minority foundations and the Patriarchate. Their settled practice applies general civil and foundations law to religious institutions and treats the Lausanne provisions as individual rights rather than corporate ones. Their rulings are also the domestic remedies that international bodies require applicants to exhaust before review, which gives them control over the pace of any external challenge.
narrative_ontology:constraint_stakeholder(lausanne_minority_protections__restrictive_reading, turkish_courts, agenda_setter,
    institutional, generational, arbitrage, national).

% Reviews applications from minority foundations and the Patriarchate against Turkey. It has found property-rights violations in foundation cases and recognizes collective dimensions of religious manifestation in its case law, but its remedy is case-specific: it can return a particular building, not reopen a seminary or confer legal personality. Its judgments feed the domestic reform process unevenly and slowly.
narrative_ontology:constraint_stakeholder(lausanne_minority_protections__restrictive_reading, european_court_of_human_rights, observer,
    institutional, generational, analytical, continental).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(lausanne_minority_protections__restrictive_reading, turkish_foundations_authority).
narrative_ontology:fixing_cost_class(lausanne_minority_protections__restrictive_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a legal channel for non-Muslim worship in Turkey after the 1923 population exchange and anchors the parallel protection of the Muslim minority in Western Thrace; it also keeps the surviving church, school and hospital foundations running as worship, education and charity providers.
% TRANSFER_FUNCTION: Moves institutional capacity - title to property, legal personality, control over theological formation - from non-Muslim religious institutions to the Turkish foundations administration and Treasury, in exchange for tolerating individual worship.
% ABSENT_VOICES: The laity of the minority communities, who bear the institutional consequences but do not sit where the treaty's meaning is decided; the clergy candidates who cannot be trained at home; the Armenian and Syriac foundations whose disputes are litigated without the Greek Patriarchate's visibility; and the Greek state as the counterpart party under the reciprocity question. The Patriarchate itself appears only as a party that must obtain consent letters, not as an author of the rules.
% DISAPPEARANCE_RATIONALE: If the restrictive reading vanished overnight, the Patriarchate would acquire recognized legal personality, dozens of foundation properties would return or be compensated, the seminary could reopen, and the foundations administration would lose a large domain. Communities' schools, hospitals and clergy formation would reorganize around institutions that can own, hire and teach. Worship would continue, but carried by different institutions.
% FOUNDING_PROBLEM: After the Ottoman collapse and the 1923 exchange, the non-Muslim communities remaining in Istanbul and the southeast needed a legal framework to keep their religious institutions functioning, and the new Turkish state needed a settlement ending the capitulations and securing protection for Muslims in Greece.
% FOUNDING_PROBLEM_CORROBORATION: The Turkish state attests that the founding problem is solved by equal citizenship under general law, so no separate minority regime is needed. International law scholars, the European Court's case law, the Patriarchate and the minority foundations attest that the problem - functional continuity of religious institutions - remains live, citing the closed seminary and the absence of legal personality. No party outside the state apparatus that administers the foundations supports the claim that the problem is dead.
narrative_ontology:disappearance_verdict(lausanne_minority_protections__restrictive_reading, world_rearranges).
narrative_ontology:founding_problem_status(lausanne_minority_protections__restrictive_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(lausanne_minority_protections__restrictive_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(lausanne_minority_protections__restrictive_reading, 'none', 1).
narrative_ontology:epsilon_provenance(lausanne_minority_protections__restrictive_reading, 0.82, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(lausanne_minority_protections__restrictive_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(lausanne_minority_protections__restrictive_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(lausanne_minority_protections__restrictive_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is high (0.82) because the reading removes the three capacities that decide whether a religious institution reproduces itself across generations - legal personality, title to property, and domestic clergy formation - while leaving worship intact. What is taken is not liturgy but institutional continuity, which is why the arrangement can look compliant from outside. Suppression (0.78) is legal-administrative rather than violent: registration decisions, trusteeship approvals, court rulings, and the education-law basis of the seminary closure. Theater (0.55) is moderate and rising because the treaty text is recited while operative decisions are made under general foundations and education law, and the post-2011 property returns added a reform vocabulary without changing the core reading. Accessibility collapse (0.6) is partial: international litigation, EU conditionality and domestic review remain possible, but each addresses individual properties or individual rights, not the reading. Resistance (0.58) is real but cannot reach exit-level pressure. The temporal series share one grid (1923, 1936, 1942, 1964, 1971, 1999, 2013, 2024) so no end-state value is projected backward: the 1936 declaration regime, the 1942 wealth tax, the 1964 expulsions and the 1971 closure each raised extractiveness and suppression; the 1999-2013 reform period lowered them modestly; post-2016 administrative tightening raised suppression again while Halki stayed closed.
 *
 * PERSPECTIVAL GAP:
 *   From the Foundations Authority's seat the arrangement is ordinary administrative rationality: unregistered property cannot belong to anyone, budgets must be audited, and general law applies equally to all citizens. From the Patriarchate's seat the same acts are the dismantling of an institution older than the Turkish state, carried out through procedures under which no single decision looks like confiscation. From the laity's seat worship continues, and the treaty might appear to be working. The engine computes these differences from power and exit; the prose only names what each seat would say.
 *
 * DIRECTIONALITY LOGIC:
 *   The Foundations Authority and the Treasury are beneficiaries: property title and administrative jurisdiction flow to them and they bear none of the constraint's costs, so their directionality sits near the beneficiary end despite their institutional power. The Patriarchate, the foundations and the clergy aspirants are targets: they bear the costs with trapped or identity-locked exits, which pushes them toward the full-target end. The laity sits near symmetric - worship is secured for them, institutional life is not. The European Court is analytical and roughly neutral. The courts are institutional actors whose rulings reproduce the arrangement; they sit toward the beneficiary end through their freedom to select and pace claims, without being declared beneficiaries, since they do not collect the property.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem was post-imperial: secure religious minorities and end the capitulations regime. The treaty's coordination function was real. The restrictive reading converts a coordination settlement into an extractive arrangement: the institutional capacities that made the communities self-reproducing are removed while the individual right is celebrated as full compliance. Classifying it as a snare rather than a rope depends on finding that the coordination function (worship) does not require withholding the rest: if property, formation and personality were separable from the worship function, the arrangement is extraction riding on coordination. The Halki omega probes exactly this. If the closure is a neutral application of education law, part of the measured extraction is ordinary legal cost and the structure moves toward tangled rope.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_scope,
    'This constraint instantiates the restrictive_reading of the lausanne_minority_protections kernel; is the disagreement it locates - Article 35''s domestic-legislation clause against the institutional guarantees of Articles 38-44 - the only place the kernel can be contested, or do sibling readings locate the split elsewhere?',
    'Compare against the sibling constraints lausanne_minority_protections__expansive_reading and lausanne_minority_protections__guarantor_reading: the expansive reading would change the victim set (the Patriarchate would hold recognized legal personality and a reopened seminary), while the guarantor reading would move authority to guarantor states and European institutions, changing the authority set rather than the property mechanism.',
    'If the siblings locate the disagreement elsewhere, this file''s metrics describe a narrower slice of the kernel than its classification suggests, and the family must be compared across all three readings rather than read one at a time.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_scope, conceptual, 'Whether this reading locates the kernel''s disagreement exhaustively.').

omega_variable(
    reciprocity_framework,
    'Are the treaty''s protections for the Greek minority in Istanbul reciprocal with Greece''s treatment of its Muslim minority, as Turkish state practice has argued, or are they unilateral commitments independent of Greece''s conduct?',
    'Archival study of the 1922-23 Lausanne negotiations and of the diplomatic notes exchanged since, plus comparison with the exchange protocol''s treatment of the populations exempted from the exchange (Istanbul Greeks, Western Thrace Muslims).',
    'If reciprocal, the Greek state apparatus is a structural beneficiary of the same constraint and the Patriarchate''s directionality shifts: it is a hostage of a bilateral relation rather than a direct target of a unilateral regime. If unilateral, the extraction is attributable to one state and the guarantor reading gains force.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(reciprocity_framework, empirical, 'Whether minority protection is reciprocal or unilateral.').

omega_variable(
    legal_personality_of_patriarchate,
    'Did the treaty and Ottoman legal continuity confer legal personality on the Patriarchate itself, distinct from the foundations that hold its property?',
    'Travaux preparatoires of Articles 38-44, comparison with the Ottoman millet system''s treatment of the Patriarchate, and the Turkish Court of Cassation''s rulings on its status.',
    'If personality was conferred, property taken from the Patriarchate is a direct treaty violation and the Patriarchate moves from victim of administration to victim of nullification; if not, the property regime''s extractiveness is less clearly a breach and more clearly an ordinary consequence of the reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(legal_personality_of_patriarchate, conceptual, 'Whether the Patriarchate holds corporate legal personality.').

omega_variable(
    halki_closure_legal_basis,
    'Is the Halki Theological Seminary''s closure a neutral application of general education law (higher religious education must be part of a state university), or a measure aimed at preventing Orthodox theological formation in Turkey?',
    'Comparison with the treatment of other private religious schools, ministry correspondence, and the conditions the state has attached to reopening offers that the Patriarchate has rejected.',
    'If neutral, part of the measured extractiveness is the ordinary cost of the legal order and the structure moves toward tangled rope; if aimed, the closure is the core of the arrangement and the victims'' directionality strengthens.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(halki_closure_legal_basis, empirical, 'The legal basis of the seminary closure.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(lausanne_minority_protections__restrictive_reading, 1923, 2024).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(laus_tr_t1923, lausanne_minority_protections__restrictive_reading, theater_ratio, 1923, 0.2).
narrative_ontology:measurement(laus_tr_t1936, lausanne_minority_protections__restrictive_reading, theater_ratio, 1936, 0.3).
narrative_ontology:measurement(laus_tr_t1942, lausanne_minority_protections__restrictive_reading, theater_ratio, 1942, 0.3).
narrative_ontology:measurement(laus_tr_t1964, lausanne_minority_protections__restrictive_reading, theater_ratio, 1964, 0.38).
narrative_ontology:measurement(laus_tr_t1971, lausanne_minority_protections__restrictive_reading, theater_ratio, 1971, 0.42).
narrative_ontology:measurement(laus_tr_t1999, lausanne_minority_protections__restrictive_reading, theater_ratio, 1999, 0.48).
narrative_ontology:measurement(laus_tr_t2013, lausanne_minority_protections__restrictive_reading, theater_ratio, 2013, 0.58).
narrative_ontology:measurement(laus_tr_t2024, lausanne_minority_protections__restrictive_reading, theater_ratio, 2024, 0.55).

% Extraction over time
narrative_ontology:measurement(laus_be_t1923, lausanne_minority_protections__restrictive_reading, base_extractiveness, 1923, 0.45).
narrative_ontology:measurement(laus_be_t1936, lausanne_minority_protections__restrictive_reading, base_extractiveness, 1936, 0.58).
narrative_ontology:measurement(laus_be_t1942, lausanne_minority_protections__restrictive_reading, base_extractiveness, 1942, 0.66).
narrative_ontology:measurement(laus_be_t1964, lausanne_minority_protections__restrictive_reading, base_extractiveness, 1964, 0.77).
narrative_ontology:measurement(laus_be_t1971, lausanne_minority_protections__restrictive_reading, base_extractiveness, 1971, 0.84).
narrative_ontology:measurement(laus_be_t1999, lausanne_minority_protections__restrictive_reading, base_extractiveness, 1999, 0.83).
narrative_ontology:measurement(laus_be_t2013, lausanne_minority_protections__restrictive_reading, base_extractiveness, 2013, 0.79).
narrative_ontology:measurement(laus_be_t2024, lausanne_minority_protections__restrictive_reading, base_extractiveness, 2024, 0.82).

% Suppression requirement over time
narrative_ontology:measurement(laus_su_t1923, lausanne_minority_protections__restrictive_reading, suppression_requirement, 1923, 0.42).
narrative_ontology:measurement(laus_su_t1936, lausanne_minority_protections__restrictive_reading, suppression_requirement, 1936, 0.55).
narrative_ontology:measurement(laus_su_t1942, lausanne_minority_protections__restrictive_reading, suppression_requirement, 1942, 0.62).
narrative_ontology:measurement(laus_su_t1964, lausanne_minority_protections__restrictive_reading, suppression_requirement, 1964, 0.72).
narrative_ontology:measurement(laus_su_t1971, lausanne_minority_protections__restrictive_reading, suppression_requirement, 1971, 0.76).
narrative_ontology:measurement(laus_su_t1999, lausanne_minority_protections__restrictive_reading, suppression_requirement, 1999, 0.7).
narrative_ontology:measurement(laus_su_t2013, lausanne_minority_protections__restrictive_reading, suppression_requirement, 2013, 0.66).
narrative_ontology:measurement(laus_su_t2024, lausanne_minority_protections__restrictive_reading, suppression_requirement, 2024, 0.78).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(lausanne_minority_protections__restrictive_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(lausanne_minority_protections__restrictive_reading, lausanne_minority_protections__expansive_reading).
narrative_ontology:affects_constraint(lausanne_minority_protections__restrictive_reading, lausanne_minority_protections__guarantor_reading).

% DUAL FORMULATION NOTE:
% Family decomposition of the Lausanne minority-protection kernel: the restrictive, expansive and guarantor readings are separate constraints with distinct extractiveness, victim and authority sets, linked here as a family. Each story is invariant on its own reading.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
