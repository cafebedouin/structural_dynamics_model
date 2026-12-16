% ============================================================================
% CONSTRAINT STORY: divine_marriage_command__coercion_visibility_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_divine_marriage_command__coercion_visibility_reading, []).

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
 *   constraint_id: divine_marriage_command__coercion_visibility_reading
 *   human_readable: Hierarchical Administration of the Divine Marriage Command (Coercion Visibility)
 *   domain: religious/political_theology
 *
 * SUMMARY:
 *   The divine marriage command as administered by the LDS hierarchy:
 *   scripture (D&C 132) commands plural marriage, the 1890 Manifesto declares
 *   it discontinued under federal pressure, and the authority structure
 *   afterward administers monogamy while retaining sealing power. This story
 *   reads the arrangement as one in which the Manifesto is an acknowledged
 *   response to federal coercion and the church's theological legitimacy
 *   rests on institutional survival necessity. The epsilon referent is the
 *   standing arrangement under contest (the hierarchical administration of
 *   marriage form), assessed by this reading's lights, not the arrangement
 *   the reading would prefer.
 *
 * KEY AGENTS:
 *   - apostolic_leadership: Primary agenda setter (institutional/generational) - administers the command, issues the Manifesto, survives the transition
 *   - federal_enforcement_apparatus: External coercer (institutional/mobile) - sets the legal conditions that force the Manifesto
 *   - plural_wives: Primary target (powerless/identity_locked) - bears the household and identity costs
 *   - clandestine_wives: Primary target (powerless/trapped) - bears secrecy without legal recourse
 *   - plural_husbands_and_cohabs: Secondary target (moderate/constrained) - bears prosecution and hiding
 *   - continuationist_faction: Excluded voice (moderate/constrained) - disputes the revelatory status of the Manifesto
 *   - utah_member_majority: Mixed seat (moderate/constrained) - bears the siege, gains the settlement
 *   - historians_and_archivists: Analytical observer (analytical/analytical) - reconstructs the record
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(divine_marriage_command__coercion_visibility_reading, 0.66).
domain_priors:suppression_score(divine_marriage_command__coercion_visibility_reading, 0.8).
domain_priors:theater_ratio(divine_marriage_command__coercion_visibility_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(divine_marriage_command__coercion_visibility_reading, extractiveness, 0.66).
narrative_ontology:constraint_metric(divine_marriage_command__coercion_visibility_reading, suppression_requirement, 0.8).
narrative_ontology:constraint_metric(divine_marriage_command__coercion_visibility_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(divine_marriage_command__coercion_visibility_reading, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(divine_marriage_command__coercion_visibility_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(divine_marriage_command__coercion_visibility_reading, tangled_rope).
narrative_ontology:human_readable(divine_marriage_command__coercion_visibility_reading, "Hierarchical Administration of the Divine Marriage Command (Coercion Visibility)").
narrative_ontology:topic_domain(divine_marriage_command__coercion_visibility_reading, "religious/political_theology").

domain_priors:requires_active_enforcement(divine_marriage_command__coercion_visibility_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(divine_marriage_command__coercion_visibility_reading, 'd4cfa45c-a890-4694-8784-bb52b0895a11').
narrative_ontology:cs_kernel_codification('d4cfa45c-a890-4694-8784-bb52b0895a11', fixed_text).
narrative_ontology:cs_authority_grounding('d4cfa45c-a890-4694-8784-bb52b0895a11', extraction).
narrative_ontology:cs_interpretation_layer_present('d4cfa45c-a890-4694-8784-bb52b0895a11').
narrative_ontology:cs_reading_relation('d4cfa45c-a890-4694-8784-bb52b0895a11', divine_marriage_command__continuationist_reading, coexists_with).
narrative_ontology:cs_reading_relation('d4cfa45c-a890-4694-8784-bb52b0895a11', divine_marriage_command__substitutionist_reading, influences).
narrative_ontology:cs_axiom('d4cfa45c-a890-4694-8784-bb52b0895a11', foundational, manifesto_binds_as_coerced_administrative_response).
narrative_ontology:cs_axiom_status(manifesto_binds_as_coerced_administrative_response, holdable).
narrative_ontology:cs_axiom_grounding('d4cfa45c-a890-4694-8784-bb52b0895a11', manifesto_binds_as_coerced_administrative_response, empirically_contingent).
narrative_ontology:cs_axiom('d4cfa45c-a890-4694-8784-bb52b0895a11', foundational, authority_legitimacy_rests_on_institutional_survival).
narrative_ontology:cs_axiom_status(authority_legitimacy_rests_on_institutional_survival, holdable).
narrative_ontology:cs_axiom_grounding('d4cfa45c-a890-4694-8784-bb52b0895a11', authority_legitimacy_rests_on_institutional_survival, instrumental).
narrative_ontology:cs_axiom('d4cfa45c-a890-4694-8784-bb52b0895a11', secondary, non_revelatory_inputs_can_shift_binding_doctrine).
narrative_ontology:cs_axiom_status(non_revelatory_inputs_can_shift_binding_doctrine, holdable).
narrative_ontology:cs_axiom_grounding('d4cfa45c-a890-4694-8784-bb52b0895a11', non_revelatory_inputs_can_shift_binding_doctrine, conventional).
narrative_ontology:cs_reference_frame('d4cfa45c-a890-4694-8784-bb52b0895a11', survival_conditioned_authority).
narrative_ontology:cs_drift_state('d4cfa45c-a890-4694-8784-bb52b0895a11', contemporary, gap(repudiation_pressure, substantial, false)).
narrative_ontology:cs_created_at('d4cfa45c-a890-4694-8784-bb52b0895a11', '').
narrative_ontology:cs_kernel_id(divine_marriage_command__coercion_visibility_reading, divine_marriage_command).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(divine_marriage_command__coercion_visibility_reading, apostolic_leadership).
narrative_ontology:constraint_victim(divine_marriage_command__coercion_visibility_reading, plural_wives).
narrative_ontology:constraint_victim(divine_marriage_command__coercion_visibility_reading, clandestine_wives).
narrative_ontology:constraint_victim(divine_marriage_command__coercion_visibility_reading, plural_husbands_and_cohabs).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(divine_marriage_command__coercion_visibility_reading, utah_member_majority).
narrative_ontology:constraint_victim(divine_marriage_command__coercion_visibility_reading, utah_member_majority).
narrative_ontology:constraint_vindicates(divine_marriage_command__coercion_visibility_reading, prophetic_authority_survives_doctrinal_reversal).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Holds the sealing keys and the power to declare what the marriage command requires. Issues the 1890 Manifesto under federal pressure, keeps authorizing plural sealings in private, and after 1904 disciplines those who continue. Its own members face prosecution and prison; the survival of the institution is the condition of its authority.
narrative_ontology:constraint_stakeholder(divine_marriage_command__coercion_visibility_reading, apostolic_leadership, agenda_setter,
    institutional, generational, constrained, national).

% Married into plural households as a religious duty, with salvation understood to depend on the sealing. Bears childbirth, household labor, and economic dependence, and has few socially legitimate alternatives: leaving means losing eternal family standing and community.
narrative_ontology:constraint_stakeholder(divine_marriage_command__coercion_visibility_reading, plural_wives, payer,
    powerless, biographical, identity_locked, regional).

% Sealed after 1890 in secret ceremonies, often to older leaders and sometimes without a legal marriage. Cannot claim the status publicly, has no legal recourse if abandoned, and lives with the institution's public denial of the arrangement.
narrative_ontology:constraint_stakeholder(divine_marriage_command__coercion_visibility_reading, clandestine_wives, payer,
    powerless, biographical, trapped, regional).

% Men who entered plural marriage and faced fines, prison, loss of suffrage and office, and property seizure; many lived under aliases in hiding. They gained household labor and standing from the arrangement while carrying its legal risk, and could stop only by abandoning families.
narrative_ontology:constraint_stakeholder(divine_marriage_command__coercion_visibility_reading, plural_husbands_and_cohabs, payer,
    moderate, biographical, constrained, regional).

% Congress, the courts, and federal prosecutors criminalize plural marriage, disincorporate the church, take its property into receivership, and condition office and statehood on anti-polygamy oaths. It can escalate or relax enforcement and does not bear the costs it imposes.
narrative_ontology:constraint_stakeholder(divine_marriage_command__coercion_visibility_reading, federal_enforcement_apparatus, agenda_setter,
    institutional, generational, mobile, national).

% Holds that the Manifesto is a prudential suspension rather than a rescission and continues plural sealings, some with apostolic authorization. Is later excommunicated or marginalized, and its descendants form fundamentalist communities. It would object that the Manifesto is not revelation, but it is not in the room where the official account is written.
narrative_ontology:constraint_stakeholder(divine_marriage_command__coercion_visibility_reading, continuationist_faction, excluded,
    moderate, generational, constrained, regional).

% Ordinary Latter-day Saints, most of them monogamous, who take anti-polygamy test oaths, lose women's suffrage in 1887, and wait decades for statehood. They bear the stigma and the legal siege, and gain from statehood and the settlement once the Manifesto is accepted.
narrative_ontology:constraint_stakeholder(divine_marriage_command__coercion_visibility_reading, utah_member_majority, payer,
    moderate, biographical, constrained, regional).
narrative_ontology:stakeholder_secondary_role(divine_marriage_command__coercion_visibility_reading, utah_member_majority, beneficiary).

% Reconstructs the record from diaries, court files, sealing records, and oral testimony. Has no power to change the arrangement, but can make the coercion and the covert practice visible.
narrative_ontology:constraint_stakeholder(divine_marriage_command__coercion_visibility_reading, historians_and_archivists, observer,
    analytical, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(divine_marriage_command__coercion_visibility_reading, apostolic_leadership).
narrative_ontology:fixing_cost_class(divine_marriage_command__coercion_visibility_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Coordinates marriage, sealing, inheritance, and household formation for a community whose cosmology makes eternal family bonds central: it settles who is bound to whom, transmits religious legitimacy across generations, and provides a shared order for kinship, property, and care.
% TRANSFER_FUNCTION: Moves women's domestic and reproductive labor, property, and religious standing toward the male hierarchy and the institutional church. After 1890 it also moves the legal risk and the burden of secrecy onto households while the institution keeps the property, the records, and the authority to define what the command requires.
% ABSENT_VOICES: Plural wives and clandestine wives were largely absent from the councils that ended or continued the practice; continuationists who read the Manifesto as prudential were later excluded from the official account; fundamentalist descendants were excommunicated. Women who petitioned against plural marriage and women who defended it both had less standing than the priesthood.
% DISAPPEARANCE_RATIONALE: If the sealing authority and the marriage command vanished overnight, LDS family structure, temple practice, inheritance, and the church's political standing would reorganize; the post-Manifesto covert system would lose both its cover and its meaning.
% FOUNDING_PROBLEM: How a church can maintain a scripturally commanded marriage form under a legal order that criminalizes it, while preserving both the command's authority and the institution's existence.
% FOUNDING_PROBLEM_CORROBORATION: Federal statutes and court records, the 1904-1907 Smoot hearings, independent historians' compilations of post-Manifesto sealing records, Woodruff's own statements, and the testimony of plural wives attest the coercion and the continued practice. The leadership attests that the Manifesto was revelation. No source outside the leadership attests that plural marriage ended in 1890.
narrative_ontology:disappearance_verdict(divine_marriage_command__coercion_visibility_reading, world_rearranges).
narrative_ontology:founding_problem_status(divine_marriage_command__coercion_visibility_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(divine_marriage_command__coercion_visibility_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(divine_marriage_command__coercion_visibility_reading, 'none', 1).
narrative_ontology:epsilon_provenance(divine_marriage_command__coercion_visibility_reading, 0.66, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(divine_marriage_command__coercion_visibility_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(divine_marriage_command__coercion_visibility_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(divine_marriage_command__coercion_visibility_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is authored at 0.66 because the authority determines marriage form for salvation and the costs fall on households: women's labor, secrecy, illegal status, discipline. Suppression is higher at 0.80 because compliance is maintained by church courts, sealing control, and federal prosecution before 1890, and by secrecy and discipline after. Theater is moderate at 0.42 but the series peaks above 0.5 around 1894-1900, when public monogamy and private plural sealings ran in parallel; that peak is authored honestly rather than smoothed, since the post-Manifesto period is the clearest case of a publicly declared rule diverging from administered practice. Accessibility collapse (0.60) reflects the identity lock of sealing; resistance (0.55) reflects federal enforcement, women's petitions, and continuationist dissent. The claimed type is tangled_rope: the marriage order does real coordinating work and the same structure extracts from the households it coordinates. All three tracked metrics share one time grid (0, 6, 10, 14, 20, 24, 30) so no metric is sampled where another is not.
 *
 * PERSPECTIVAL GAP:
 *   From the apostolic seat the arrangement is stewardship: keys must be preserved and accommodation is a burden borne for the institution. From the plural wife's seat it binds identity to a relationship she cannot exit without losing eternal family standing. From the clandestine wife's seat it is concealment without legal recourse. From the federal seat it is a social evil to be legislated out. From the continuationist seat it is a betrayal presented as revelation. The engine computes these seat differences from power and exit; the reading does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   apostolic_leadership is declared beneficiary: it collects authority and institutional survival and has constrained exit because it cannot abandon the institution, so its directionality sits near the beneficiary end. plural_wives (identity_locked), clandestine_wives (trapped), and plural_husbands_and_cohabs (constrained) are declared victims, so they sit near the target end, with clandestine wives nearest full target because their exit is most closed. The federal enforcement apparatus is a coercer: it sets the conditions but is not part of the extraction relation, so it is declared neither beneficiary nor victim and its directionality falls to the default for its power atom.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate (binding families and transmitting a sacred order) is real, and the extraction rides on it. If the arrangement were pure coordination, the post-Manifesto covert continuation would have no explanation, since a genuine revelatory closure would not need secret sealings. If it were pure extraction, the durable families, the women who defended plural marriage, and the community's continued attachment would have no explanation. Tangled_rope records both. The survival-necessity reading is the test of the mandate's atrophy: if legitimacy is purely survival-based, the mandate has outlived its function and the arrangement drifts toward piton or snare; if the sealing order still does coordinating work, the mandate is live. The story leaves that open (founding_problem_status contested).
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_identity,
    'This is one reading of the divine_marriage_command kernel; what would the sibling readings change structurally, and is the disagreement located in authority grounding, victim set, or epsilon?',
    'Compile all three readings and compare their authority_grounding, beneficiary and victim sets, and epsilon over the same referent (the hierarchical administration of marriage form).',
    'If the readings differ only in framing with identical structural data they collapse to one constraint with an observer axis; if their epsilon and victim sets differ they are distinct constraints linked by the kernel.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_identity, conceptual, 'Committer structure: coercion_visibility_reading against continuationist and substitutionist siblings.').

omega_variable(
    manifesto_causal_attribution,
    'How much of the 1890 Manifesto is attributable to federal coercion and institutional survival, and how much to independent revelatory development?',
    'Woodruff''s diaries and public statements, the timing relative to the Edmunds-Tucker escheat proceedings and statehood negotiations, and the post-Manifesto sealing records.',
    'Strong coercion attribution supports this reading''s survival-grounded authority and its extractiveness; weak attribution supports a lineage-grounded reading and lowers epsilon.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(manifesto_causal_attribution, empirical, 'Causal weights of coercion versus revelation in the Manifesto.').

omega_variable(
    legitimacy_consequence_of_coercion_input,
    'If coercion is valid input to doctrinal change, can the authority structure retain its legitimacy claim?',
    'Observe official historiography and member retention after documentary disclosures; measure the gap between the revelatory account and the archival record.',
    'Admission moves authority_grounding toward extraction and raises suppression; denial preserves lineage grounding but leaves the gap unacknowledged.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(legitimacy_consequence_of_coercion_input, conceptual, 'Legitimacy crisis risk if coercion is admitted as valid input.').

omega_variable(
    post_manifesto_practice_extent,
    'How extensive and how leadership-authorized was plural marriage after 1890?',
    'Sealing records, temple records, Smoot-hearing testimony, and the purge lists after the 1904 Second Manifesto.',
    'High continuation raises theater_ratio (public declaration versus administered practice) and shifts the victim set from open plural households to clandestine wives.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(post_manifesto_practice_extent, empirical, 'Extent of post-Manifesto plural sealings.').

omega_variable(
    women_agency_versus_coercion,
    'Were plural wives consenting agents within their theological framework, or victims of structural coercion?',
    'Read women''s own writings, petitions, and divorce records; separate the theological frame from material dependence.',
    'Substantial agency lowers epsilon and narrows the victim set; dominant coercion raises both.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(women_agency_versus_coercion, conceptual, 'Agency versus victimhood of plural wives.').

omega_variable(
    internalized_vs_structural_suppression,
    'Is the suppression borne by plural wives structural (law, economic dependence, secrecy) or internalized (the conviction that the sealing is essential to salvation)?',
    'Post-exit trajectories: compare women who left plural marriages or the church with women who stayed.',
    'If internalized, effective suppression is higher than the structural measure suggests and persists after legal coercion ends.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(internalized_vs_structural_suppression, empirical, 'Structural versus internalized suppression in plural households.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(divine_marriage_command__coercion_visibility_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(divi_tr_t0, divine_marriage_command__coercion_visibility_reading, theater_ratio, 0, 0.1).
narrative_ontology:measurement(divi_tr_t6, divine_marriage_command__coercion_visibility_reading, theater_ratio, 6, 0.16).
narrative_ontology:measurement(divi_tr_t10, divine_marriage_command__coercion_visibility_reading, theater_ratio, 10, 0.34).
narrative_ontology:measurement(divi_tr_t14, divine_marriage_command__coercion_visibility_reading, theater_ratio, 14, 0.48).
narrative_ontology:measurement(divi_tr_t20, divine_marriage_command__coercion_visibility_reading, theater_ratio, 20, 0.54).
narrative_ontology:measurement(divi_tr_t24, divine_marriage_command__coercion_visibility_reading, theater_ratio, 24, 0.48).
narrative_ontology:measurement(divi_tr_t30, divine_marriage_command__coercion_visibility_reading, theater_ratio, 30, 0.42).

% Extraction over time
narrative_ontology:measurement(divi_be_t0, divine_marriage_command__coercion_visibility_reading, base_extractiveness, 0, 0.56).
narrative_ontology:measurement(divi_be_t6, divine_marriage_command__coercion_visibility_reading, base_extractiveness, 6, 0.62).
narrative_ontology:measurement(divi_be_t10, divine_marriage_command__coercion_visibility_reading, base_extractiveness, 10, 0.68).
narrative_ontology:measurement(divi_be_t14, divine_marriage_command__coercion_visibility_reading, base_extractiveness, 14, 0.72).
narrative_ontology:measurement(divi_be_t20, divine_marriage_command__coercion_visibility_reading, base_extractiveness, 20, 0.71).
narrative_ontology:measurement(divi_be_t24, divine_marriage_command__coercion_visibility_reading, base_extractiveness, 24, 0.68).
narrative_ontology:measurement(divi_be_t30, divine_marriage_command__coercion_visibility_reading, base_extractiveness, 30, 0.66).

% Suppression requirement over time
narrative_ontology:measurement(divi_su_t0, divine_marriage_command__coercion_visibility_reading, suppression_requirement, 0, 0.58).
narrative_ontology:measurement(divi_su_t6, divine_marriage_command__coercion_visibility_reading, suppression_requirement, 6, 0.72).
narrative_ontology:measurement(divi_su_t10, divine_marriage_command__coercion_visibility_reading, suppression_requirement, 10, 0.8).
narrative_ontology:measurement(divi_su_t14, divine_marriage_command__coercion_visibility_reading, suppression_requirement, 14, 0.86).
narrative_ontology:measurement(divi_su_t20, divine_marriage_command__coercion_visibility_reading, suppression_requirement, 20, 0.84).
narrative_ontology:measurement(divi_su_t24, divine_marriage_command__coercion_visibility_reading, suppression_requirement, 24, 0.88).
narrative_ontology:measurement(divi_su_t30, divine_marriage_command__coercion_visibility_reading, suppression_requirement, 30, 0.8).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(divine_marriage_command__coercion_visibility_reading, identity_coordination).
narrative_ontology:affects_constraint(divine_marriage_command__coercion_visibility_reading, divine_marriage_command__continuationist_reading).
narrative_ontology:affects_constraint(divine_marriage_command__coercion_visibility_reading, divine_marriage_command__substitutionist_reading).

% DUAL FORMULATION NOTE:
% One kernel (divine_marriage_command), three readings compiled as separate constraints: continuationist (suspension under duress), substitutionist (superseding revelation), coercion-visibility (survival-grounded authority). Each reading has its own epsilon, beneficiary and victim structure, and authority_grounding; they are linked for contamination propagation, not merged.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
