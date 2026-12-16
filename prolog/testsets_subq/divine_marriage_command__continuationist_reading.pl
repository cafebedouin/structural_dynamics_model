% ============================================================================
% CONSTRAINT STORY: divine_marriage_command__continuationist_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_divine_marriage_command__continuationist_reading, []).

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
 *   constraint_id: divine_marriage_command__continuationist_reading
 *   human_readable: Divine Marriage Command, Continuationist Reading: Plural Sealing Abides, Manifesto as Prudential Suspension
 *   domain: religious/commitment_system/political_theology
 *
 * SUMMARY:
 *   This constraint is the continuationist reading of the divine marriage
 *   command: plural sealing remains doctrinally valid, the 1890 Manifesto is
 *   a prudential suspension of practice under federal duress rather than a
 *   rescission, and the legal order is an external constraint on the church
 *   rather than a source of revelation. The arrangement it describes is the
 *   post-Manifesto settlement: Doctrine and Covenants 132 remains canon,
 *   Official Declaration 1 is also canon, the sealing ordinance remains
 *   central, and members who enter or maintain plural unions are
 *   excommunicated. The settlement genuinely coordinates covenant family life
 *   across a global membership (records, ordinances, sealing for the dead, a
 *   line of authority), and it also concentrates in the hierarchy the
 *   authority to administer a command it disciplines others for obeying.
 *   Fundamentalist communities claim continuity with the original revelation
 *   and are treated by the institution as schismatic; the federal state
 *   treats the Manifesto as compliance.
 *
 * KEY AGENTS:
 *   - mainline_lds_hierarchy: agenda setter and beneficiary (institutional/constrained) - administers the canon, the sealings, and the discipline
 *   - plural_marriage_practitioners: primary payer (powerless/identity_locked) - excommunicated for keeping the command
 *   - fundamentalist_mormon_communities: payer (organized/constrained) - claim continuity with the original revelation
 *   - plural_wives_and_children: payer and secondary beneficiary (powerless/constrained) - bear dependency, sealing asymmetry, and raid exposure
 *   - us_federal_polygamy_enforcement: external agenda setter (institutional/mobile) - criminalized plural marriage and conditioned statehood on the settlement
 *   - monogamous_lds_membership: beneficiary (organized/mobile) - receives full standing under the settlement
 *   - restoration_scholars: analytical observer (analytical/analytical)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(divine_marriage_command__continuationist_reading, 0.55).
domain_priors:suppression_score(divine_marriage_command__continuationist_reading, 0.5).
domain_priors:theater_ratio(divine_marriage_command__continuationist_reading, 0.55).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(divine_marriage_command__continuationist_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(divine_marriage_command__continuationist_reading, suppression_requirement, 0.5).
narrative_ontology:constraint_metric(divine_marriage_command__continuationist_reading, theater_ratio, 0.55).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(divine_marriage_command__continuationist_reading, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(divine_marriage_command__continuationist_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(divine_marriage_command__continuationist_reading, tangled_rope).
narrative_ontology:human_readable(divine_marriage_command__continuationist_reading, "Divine Marriage Command, Continuationist Reading: Plural Sealing Abides, Manifesto as Prudential Suspension").
narrative_ontology:topic_domain(divine_marriage_command__continuationist_reading, "religious/commitment_system/political_theology").

domain_priors:requires_active_enforcement(divine_marriage_command__continuationist_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(divine_marriage_command__continuationist_reading, '0b786897-3680-4dab-b6e9-10f346556d3e').
narrative_ontology:cs_kernel_codification('0b786897-3680-4dab-b6e9-10f346556d3e', fixed_text).
narrative_ontology:cs_authority_grounding('0b786897-3680-4dab-b6e9-10f346556d3e', lineage).
narrative_ontology:cs_interpretation_layer_present('0b786897-3680-4dab-b6e9-10f346556d3e').
narrative_ontology:cs_reading_relation('0b786897-3680-4dab-b6e9-10f346556d3e', divine_marriage_command__substitutionist_reading, forecloses).
narrative_ontology:cs_reading_relation('0b786897-3680-4dab-b6e9-10f346556d3e', divine_marriage_command__coercion_visibility_reading, influences).
narrative_ontology:cs_axiom('0b786897-3680-4dab-b6e9-10f346556d3e', foundational, plural_sealing_command_abides).
narrative_ontology:cs_axiom_status(plural_sealing_command_abides, holdable).
narrative_ontology:cs_axiom_grounding('0b786897-3680-4dab-b6e9-10f346556d3e', plural_sealing_command_abides, theological).
narrative_ontology:cs_axiom('0b786897-3680-4dab-b6e9-10f346556d3e', foundational, manifesto_binds_practice_not_doctrine).
narrative_ontology:cs_axiom_status(manifesto_binds_practice_not_doctrine, holdable).
narrative_ontology:cs_axiom_grounding('0b786897-3680-4dab-b6e9-10f346556d3e', manifesto_binds_practice_not_doctrine, conventional).
narrative_ontology:cs_reference_frame('0b786897-3680-4dab-b6e9-10f346556d3e', plural_sealing_command_fully_authorized).
narrative_ontology:cs_drift_state('0b786897-3680-4dab-b6e9-10f346556d3e', post_manifesto_settlement, gap(practice_drift, severe, true)).
narrative_ontology:cs_created_at('0b786897-3680-4dab-b6e9-10f346556d3e', '').
narrative_ontology:cs_kernel_id(divine_marriage_command__continuationist_reading, divine_marriage_command).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(divine_marriage_command__continuationist_reading, mainline_lds_hierarchy).
narrative_ontology:constraint_beneficiary(divine_marriage_command__continuationist_reading, monogamous_lds_membership).
narrative_ontology:constraint_victim(divine_marriage_command__continuationist_reading, plural_marriage_practitioners).
narrative_ontology:constraint_victim(divine_marriage_command__continuationist_reading, fundamentalist_mormon_communities).
narrative_ontology:constraint_victim(divine_marriage_command__continuationist_reading, plural_wives_and_children).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(divine_marriage_command__continuationist_reading, plural_wives_and_children).
narrative_ontology:constraint_victim(divine_marriage_command__continuationist_reading, monogamous_lds_membership).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Holds the sealing keys and the interpretive authority over Doctrine and Covenants 132 and Official Declaration 1. It issued the 1890 and 1904 Manifestos, disciplines members for plural cohabitation or new plural sealings, and administers a temple system in which a man may be sealed to more than one woman while a woman may be sealed to only one man. It receives tithes, loyalty, and legal legitimacy, and its leaders describe the doctrine as unchanged and the practice as directed by revelation.
narrative_ontology:constraint_stakeholder(divine_marriage_command__continuationist_reading, mainline_lds_hierarchy, agenda_setter,
    institutional, generational, constrained, global).

% Lives under the settlement's marriage norm and gains full temple standing, social respectability, and a clear path to sealing without legal exposure. It also pays tithes and submits to worthiness interviews, and it is bound by the sealing asymmetry that falls more heavily on women.
narrative_ontology:constraint_stakeholder(divine_marriage_command__continuationist_reading, monogamous_lds_membership, beneficiary,
    organized, biographical, mobile, global).
narrative_ontology:stakeholder_secondary_role(divine_marriage_command__continuationist_reading, monogamous_lds_membership, payer).

% Entered or maintained plural unions under the command; after the Second Manifesto they faced excommunication, loss of temple blessings, and in some periods criminal prosecution and flight. Their covenant identity is fused with the practice, so leaving means surrendering their sealing claims and often their families. They regard themselves as keeping a divine command that the institution still canonizes.
narrative_ontology:constraint_stakeholder(divine_marriage_command__continuationist_reading, plural_marriage_practitioners, payer,
    powerless, biographical, identity_locked, regional).

% Organized communities such as the Apostolic United Brethren, the FLDS, and the Kingston group that claim continuity with Joseph Smith's revelation and regard the mainline church as having broken with it. They are excommunicated from the mainline church, subject to raids and receivership (Short Creek 1953, Texas 2008), and they also exercise their own internal authority over members' marriages and property.
narrative_ontology:constraint_stakeholder(divine_marriage_command__continuationist_reading, fundamentalist_mormon_communities, payer,
    organized, generational, constrained, regional).

% Sealed into plural unions and raised in them. They receive the community's material support and the covenant status the reading regards as exalted; they also carry economic dependency, a sealing that cannot be transferred to another husband, and exposure to raids, custody actions, and expulsion. Their formal voice in the terms of the union is limited by the communities' patriarchal administration.
narrative_ontology:constraint_stakeholder(divine_marriage_command__continuationist_reading, plural_wives_and_children, payer,
    powerless, biographical, constrained, regional).
narrative_ontology:stakeholder_secondary_role(divine_marriage_command__continuationist_reading, plural_wives_and_children, beneficiary).

% Criminalized plural marriage, disenfranchised and imprisoned practitioners, dissolved the church's incorporation and escheated its property under the Edmunds-Tucker Act, and conditioned Utah statehood on the settlement. It treats the Manifesto as compliance. It has since prosecuted only fundamentalist communities, and it imposes the legal constraint that the continuationist reading treats as duress rather than revelation.
narrative_ontology:constraint_stakeholder(divine_marriage_command__continuationist_reading, us_federal_polygamy_enforcement, agenda_setter,
    institutional, generational, mobile, national).

% Reconstruct the documentary record of post-Manifesto sealings, the drafting of the Manifesto, and the disciplinary files. Their findings corroborate or contest each reading's account; they sit neither inside the covenant nor inside the hierarchy's discipline.
narrative_ontology:constraint_stakeholder(divine_marriage_command__continuationist_reading, restoration_scholars, observer,
    analytical, biographical, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(divine_marriage_command__continuationist_reading, mainline_lds_hierarchy).
narrative_ontology:fixing_cost_class(divine_marriage_command__continuationist_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a single covenant framework for marriage and family across a global membership: standardized sealing ordinances, genealogical records, and a line of authority that adjudicates who is bound to whom across generations, including for the dead.
% TRANSFER_FUNCTION: Moves conformity, tithes, and interpretive authority up to the hierarchy; moves stigma, excommunication, sealing insecurity, legal risk, and property exposure down to practitioners and their families; delivers legal legitimacy and political acceptance to the institution and to the state that demanded the settlement.
% ABSENT_VOICES: Plural wives and children who did not set the terms of their unions or of the settlement; fundamentalist claimants whose continuity case is adjudicated by an institution they regard as apostate; and the dead, whose proxy sealings are administered without their consent. The reading's own absent voice is the post-Manifesto couple whose sealing was authorized in secret and then disavowed.
% DISAPPEARANCE_RATIONALE: If the settlement vanished overnight, sealing administration, temple practice, the canon (Doctrine and Covenants 132 and Official Declaration 1), inheritance and family records, and the existence of the fundamentalist movements would all reorganize; the hierarchy's disciplinary machinery would lose one of its central objects, and the state's marriage law would face renewed open plural-marriage claims.
% FOUNDING_PROBLEM: How can a restoration movement hold a patriarchal plural-sealing command as divine while the surrounding legal order criminalizes and dissolves it?
% FOUNDING_PROBLEM_CORROBORATION: Attested outside the hierarchy by federal case law (Reynolds v. United States 1879, the Edmunds-Tucker Act, the Smoot hearings) and by archival historians who document post-Manifesto sealings. No one inside the hierarchy corroborates the continuationist claim that the command remains valid in practice: the reading rests on the canon's silence and the sealing policy's residue rather than on institutional confirmation, and that absence is itself signal.
narrative_ontology:disappearance_verdict(divine_marriage_command__continuationist_reading, world_rearranges).
narrative_ontology:founding_problem_status(divine_marriage_command__continuationist_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(divine_marriage_command__continuationist_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(divine_marriage_command__continuationist_reading, 'none', 1).
narrative_ontology:epsilon_provenance(divine_marriage_command__continuationist_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(divine_marriage_command__continuationist_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(divine_marriage_command__continuationist_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(divine_marriage_command__continuationist_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Claim and metrics are authored independently. The claimed type is tangled rope because the constraint has both a real coordination function (sealing administration, family adjudication, a shared covenant framework) and asymmetric extraction enforced by discipline; a rope claim would ignore the excommunications and a snare claim would ignore the genuine coordination. Extractiveness 0.55: substantial but partial, since most governed members receive real services while practitioners and plural families bear the concentrated costs. Suppression 0.5: ecclesiastical discipline now, plus the historical federal coercion. Theater 0.55: as open practice disappears, an increasing share of the constraint's activity is the maintenance of a canonized command that cannot be practiced and of a sealing asymmetry that is administered rather than argued. Accessibility collapse 0.6: leaving the covenant means losing sealing claims and often family ties. Resistance 0.45: practitioners resisted by continuing the practice, and fundamentalist movements organized. The Boltzmann coordination type is attachment_coordination because the constraint's core function is the maintenance of marriage and sealing bonds; the enforcement machinery is downstream of that bond. Temporal series share one grid (0, 25, 50, 75, 100, 130 = 1890, 1915, 1940, 1965, 1990, 2020) so no metric is sampled at a point another metric lacks; extractiveness peaks at 25 (Second Manifesto, Smoot hearings, mass excommunication), suppression declines as federal enforcement ends while ecclesiastical enforcement continues, and theater rises as the doctrine becomes canonical residue. Final series values match the base scalars.
 *
 * PERSPECTIVAL GAP:
 *   Seats should compute differently. The hierarchy experiences the arrangement as stewardship under law: it has kept the doctrine and ended the practice, and it bears legal and institutional risk. Practitioners experience the same structure as one-sided enforcement: the institution retains the command, collects loyalty, and excludes those who act on it. Plural wives experience covenant status together with dependency and a sealing they cannot transfer. Fundamentalist communities experience the institution as apostate and the settlement as betrayal. The federal state experiences the arrangement as successful policy. The engine computes each seat's type from power, exit, and the beneficiary/victim structure; this reading does not adjudicate those divergences.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: the hierarchy (institutional, constrained exit, collects tithes and sealing authority, so low d) and the monogamous membership (organized, mobile, receives full standing, so low d, though it pays conformity). Targets: plural practitioners (powerless, identity-locked, so d near the target end), fundamentalist communities (organized, constrained), and plural wives and children (powerless, constrained). The federal enforcement seat is neither beneficiary nor target of the ecclesiastical constraint: it is the external enforcer, and its derived d sits near symmetric. No directionality override is declared: the beneficiary/victim declarations plus the exits already separate the seats, and an override keyed to the institutional power atom would blur the hierarchy and the state together rather than distinguish them.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandatrophy question is whether the settlement's mandate has outlived its function. On the continuationist reading the enforcement persists without a permitted practice: the institution maintains a command it disciplines others for keeping. That is the profile of a degraded constraint, but the honest type is not piton: a piton has no seat that captures the extraction, and here the hierarchy does capture it (tithes, loyalty, sealing authority, legal standing). Nor is it a pure snare: the sealing coordination is real and the membership receives it. Tangled rope keeps both facts: the same structure coordinates covenant families and extracts from those who take the covenant literally. If the sealing asymmetry were shown to be purely administrative residue, the extraction share would fall and the type would move toward rope; if the coordination were shown to be cover for institutional revenue, it would move toward snare. The omegas hold those branches open.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    manifesto_status_kernel_location,
    'Does the 1890 Manifesto suspend the plural command''s practice under duress, or supersede the command itself?',
    'Compare the reading''s structural consequences with the documentary record: the continued canonicity of Doctrine and Covenants 132, Woodruff''s own statements, sealing ledgers showing post-Manifesto plural sealings, and the later sealing policy in which men may be sealed to more than one woman and women to one man.',
    'If suspension, plural practitioners are faithful payers of an external constraint and the hierarchy''s discipline is extraction; if supersession, the hierarchy is the legitimate interpreter and practitioners are in schism. Both the victim set and the claimed type change.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(manifesto_status_kernel_location, conceptual, 'Where the kernel''s readings disagree: the Manifesto''s status.').

omega_variable(
    duress_causation_record,
    'Was the Manifesto causally produced by federal coercion (Edmunds-Tucker, escheat, imprisonment), and did post-Manifesto plural sealings continue with hierarchical authorization?',
    'Archival work on the First Presidency''s records, the 1904 Smoot hearings, post-1890 sealing ledgers, and the Second Manifesto''s disciplinary files.',
    'Strong evidence of duress plus authorized continuation supports the continuationist claim that the command was never rescinded; evidence of independent revelatory direction supports the substitutionist reading. Either way it bears on whether the extraction is fairly attributed to the hierarchy.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(duress_causation_record, empirical, 'Causal role of coercion and the extent of authorized continuation.').

omega_variable(
    consent_and_voice_in_plural_unions,
    'Is a plural wife''s participation covenant consent, or does structural dependency make consent unavailable?',
    'Exit-trajectory data from plural communities, comparison with nineteenth-century Utah divorce records, and interviews conducted independently of the communities'' own administration.',
    'If consent is structurally unavailable, the victim set expands to include plural wives as such and the coercion-visibility sibling''s account gains force; if it is available, the continuationist account of covenant participation stands and plural wives are beneficiaries who bear costs.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(consent_and_voice_in_plural_unions, conceptual, 'Consent versus dependency in plural unions.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(divine_marriage_command__continuationist_reading, 0, 130).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(divi_tr_t0, divine_marriage_command__continuationist_reading, theater_ratio, 0, 0.15).
narrative_ontology:measurement_basis(divi_tr_t0, observed).
narrative_ontology:measurement(divi_tr_t25, divine_marriage_command__continuationist_reading, theater_ratio, 25, 0.25).
narrative_ontology:measurement_basis(divi_tr_t25, observed).
narrative_ontology:measurement(divi_tr_t50, divine_marriage_command__continuationist_reading, theater_ratio, 50, 0.35).
narrative_ontology:measurement_basis(divi_tr_t50, observed).
narrative_ontology:measurement(divi_tr_t75, divine_marriage_command__continuationist_reading, theater_ratio, 75, 0.45).
narrative_ontology:measurement_basis(divi_tr_t75, observed).
narrative_ontology:measurement(divi_tr_t100, divine_marriage_command__continuationist_reading, theater_ratio, 100, 0.5).
narrative_ontology:measurement_basis(divi_tr_t100, observed).
narrative_ontology:measurement(divi_tr_t130, divine_marriage_command__continuationist_reading, theater_ratio, 130, 0.55).
narrative_ontology:measurement_basis(divi_tr_t130, observed).

% Extraction over time
narrative_ontology:measurement(divi_be_t0, divine_marriage_command__continuationist_reading, base_extractiveness, 0, 0.48).
narrative_ontology:measurement_basis(divi_be_t0, observed).
narrative_ontology:measurement(divi_be_t25, divine_marriage_command__continuationist_reading, base_extractiveness, 25, 0.62).
narrative_ontology:measurement_basis(divi_be_t25, observed).
narrative_ontology:measurement(divi_be_t50, divine_marriage_command__continuationist_reading, base_extractiveness, 50, 0.58).
narrative_ontology:measurement_basis(divi_be_t50, observed).
narrative_ontology:measurement(divi_be_t75, divine_marriage_command__continuationist_reading, base_extractiveness, 75, 0.55).
narrative_ontology:measurement_basis(divi_be_t75, observed).
narrative_ontology:measurement(divi_be_t100, divine_marriage_command__continuationist_reading, base_extractiveness, 100, 0.52).
narrative_ontology:measurement_basis(divi_be_t100, observed).
narrative_ontology:measurement(divi_be_t130, divine_marriage_command__continuationist_reading, base_extractiveness, 130, 0.55).
narrative_ontology:measurement_basis(divi_be_t130, observed).

% Suppression requirement over time
narrative_ontology:measurement(divi_su_t0, divine_marriage_command__continuationist_reading, suppression_requirement, 0, 0.85).
narrative_ontology:measurement_basis(divi_su_t0, observed).
narrative_ontology:measurement(divi_su_t25, divine_marriage_command__continuationist_reading, suppression_requirement, 25, 0.9).
narrative_ontology:measurement_basis(divi_su_t25, observed).
narrative_ontology:measurement(divi_su_t50, divine_marriage_command__continuationist_reading, suppression_requirement, 50, 0.75).
narrative_ontology:measurement_basis(divi_su_t50, observed).
narrative_ontology:measurement(divi_su_t75, divine_marriage_command__continuationist_reading, suppression_requirement, 75, 0.7).
narrative_ontology:measurement_basis(divi_su_t75, observed).
narrative_ontology:measurement(divi_su_t100, divine_marriage_command__continuationist_reading, suppression_requirement, 100, 0.6).
narrative_ontology:measurement_basis(divi_su_t100, observed).
narrative_ontology:measurement(divi_su_t130, divine_marriage_command__continuationist_reading, suppression_requirement, 130, 0.5).
narrative_ontology:measurement_basis(divi_su_t130, observed).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(divine_marriage_command__continuationist_reading, attachment_coordination).
narrative_ontology:affects_constraint(divine_marriage_command__continuationist_reading, divine_marriage_command__substitutionist_reading).
narrative_ontology:affects_constraint(divine_marriage_command__continuationist_reading, divine_marriage_command__coercion_visibility_reading).

% DUAL FORMULATION NOTE:
% The divine_marriage_command kernel decomposes into structurally distinct readings because the same canonized texts support different epsilon: a reading in which the command remains valid and the settlement extracts from practitioners, a reading in which monogamy is the doctrine and practitioners are in schism, and a reading in which the Manifesto's legitimacy rests on institutional survival. This reading forecloses the substitutionist account (the command cannot both remain valid and be superseded) and influences the coercion-visibility account by denying that survival necessity confers doctrinal legitimacy, without foreclosing it as a description of what the institution did.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
