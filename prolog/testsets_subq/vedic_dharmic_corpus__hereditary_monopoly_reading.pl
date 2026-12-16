% ============================================================================
% CONSTRAINT STORY: vedic_dharmic_corpus__hereditary_monopoly_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_vedic_dharmic_corpus__hereditary_monopoly_reading, []).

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
 *   constraint_id: vedic_dharmic_corpus__hereditary_monopoly_reading
 *   human_readable: Hereditary Brahmin Monopoly on Vedic Ritual and Interpretive Authority
 *   domain: religious/social-stratification
 *
 * SUMMARY:
 *   This constraint is the hereditary-monopoly reading of the
 *   vedic_dharmic_corpus kernel: ritual and interpretive authority derive
 *   from birth into Brahmin lineage, and varna hierarchy is treated as
 *   divinely ordained and textually prescribed. It is ONE reading of that
 *   kernel; the bhakti devotional reading relocates authority to sincere
 *   devotion and the reformist egalitarian reading relocates it to
 *   rational-constitutional critique. The story describes the standing
 *   arrangement this reading legitimizes: a decentralized but actively
 *   enforced system in which a small hereditary class controls the
 *   interpretation and performance of the Vedic corpus, supported by temple
 *   endowments, the ritual economy, and social sanction. The claimed type is
 *   tangled_rope because the arrangement performs a real coordination
 *   function (corpus transmission, ritual standardization, calendrical
 *   knowledge) while routing its costs to Dalit communities, Shudra artisan
 *   castes, and women.
 *
 * KEY AGENTS:
 *   - brahmin_priestly_lineages: primary agenda-setter and beneficiary (organized/arbitrage) - hereditary interpreters and ritual specialists
 *   - temple_trust_authorities: institutional agenda-setter and beneficiary (institutional/constrained) - administer endowments and appointments
 *   - dalit_communities: primary target (powerless/trapped) - excluded from temple, learning, and office
 *   - shudra_artisan_castes: target (powerless/constrained) - subordinate but integrated labor and ritual clients
 *   - women_of_all_varnas: target (powerless/constrained) - excluded from Vedic learning and office across varnas
 *   - bhakti_renunciant_movements: excluded alternative (organized/constrained) - devotion over birth
 *   - anti_caste_reform_movement: excluded challenger (organized/constrained) - legal and political contestation
 *   - colonial_and_postcolonial_state: observer and statutory administrator (institutional/analytical) - oversight and adjudication
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(vedic_dharmic_corpus__hereditary_monopoly_reading, 0.65).
domain_priors:suppression_score(vedic_dharmic_corpus__hereditary_monopoly_reading, 0.7).
domain_priors:theater_ratio(vedic_dharmic_corpus__hereditary_monopoly_reading, 0.35).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(vedic_dharmic_corpus__hereditary_monopoly_reading, extractiveness, 0.65).
narrative_ontology:constraint_metric(vedic_dharmic_corpus__hereditary_monopoly_reading, suppression_requirement, 0.7).
narrative_ontology:constraint_metric(vedic_dharmic_corpus__hereditary_monopoly_reading, theater_ratio, 0.35).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(vedic_dharmic_corpus__hereditary_monopoly_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(vedic_dharmic_corpus__hereditary_monopoly_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(vedic_dharmic_corpus__hereditary_monopoly_reading, tangled_rope).
narrative_ontology:human_readable(vedic_dharmic_corpus__hereditary_monopoly_reading, "Hereditary Brahmin Monopoly on Vedic Ritual and Interpretive Authority").
narrative_ontology:topic_domain(vedic_dharmic_corpus__hereditary_monopoly_reading, "religious/social-stratification").

domain_priors:requires_active_enforcement(vedic_dharmic_corpus__hereditary_monopoly_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(vedic_dharmic_corpus__hereditary_monopoly_reading, '6f3bc953-032b-489c-a0f6-41ae6c397b03').
narrative_ontology:cs_kernel_codification('6f3bc953-032b-489c-a0f6-41ae6c397b03', fixed_text).
narrative_ontology:cs_authority_grounding('6f3bc953-032b-489c-a0f6-41ae6c397b03', lineage).
narrative_ontology:cs_interpretation_layer_present('6f3bc953-032b-489c-a0f6-41ae6c397b03').
narrative_ontology:cs_reading_relation('6f3bc953-032b-489c-a0f6-41ae6c397b03', vedic_dharmic_corpus__bhakti_devotional_reading, coexists_with).
narrative_ontology:cs_reading_relation('6f3bc953-032b-489c-a0f6-41ae6c397b03', vedic_dharmic_corpus__reformist_egalitarian_reading, influences).
narrative_ontology:cs_axiom('6f3bc953-032b-489c-a0f6-41ae6c397b03', foundational, birth_confers_interpretive_authority).
narrative_ontology:cs_axiom_status(birth_confers_interpretive_authority, holdable).
narrative_ontology:cs_axiom_grounding('6f3bc953-032b-489c-a0f6-41ae6c397b03', birth_confers_interpretive_authority, theological).
narrative_ontology:cs_axiom('6f3bc953-032b-489c-a0f6-41ae6c397b03', foundational, scriptural_prescription_overrides_rational_critique).
narrative_ontology:cs_axiom_status(scriptural_prescription_overrides_rational_critique, holdable).
narrative_ontology:cs_axiom_grounding('6f3bc953-032b-489c-a0f6-41ae6c397b03', scriptural_prescription_overrides_rational_critique, conventional).
narrative_ontology:cs_axiom('6f3bc953-032b-489c-a0f6-41ae6c397b03', secondary, women_and_shudras_ineligible_for_vedic_recitation).
narrative_ontology:cs_axiom_status(women_and_shudras_ineligible_for_vedic_recitation, holdable).
narrative_ontology:cs_axiom_grounding('6f3bc953-032b-489c-a0f6-41ae6c397b03', women_and_shudras_ineligible_for_vedic_recitation, theological).
narrative_ontology:cs_reference_frame('6f3bc953-032b-489c-a0f6-41ae6c397b03', varnashrama_dharma_order).
narrative_ontology:cs_drift_state('6f3bc953-032b-489c-a0f6-41ae6c397b03', contemporary_constitutional_era, gap(authority_erosion, substantial, false)).
narrative_ontology:cs_created_at('6f3bc953-032b-489c-a0f6-41ae6c397b03', '').
narrative_ontology:cs_kernel_id(vedic_dharmic_corpus__hereditary_monopoly_reading, vedic_dharmic_corpus).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(vedic_dharmic_corpus__hereditary_monopoly_reading, brahmin_priestly_lineages).
narrative_ontology:constraint_beneficiary(vedic_dharmic_corpus__hereditary_monopoly_reading, temple_trust_authorities).
narrative_ontology:constraint_victim(vedic_dharmic_corpus__hereditary_monopoly_reading, dalit_communities).
narrative_ontology:constraint_victim(vedic_dharmic_corpus__hereditary_monopoly_reading, shudra_artisan_castes).
narrative_ontology:constraint_victim(vedic_dharmic_corpus__hereditary_monopoly_reading, women_of_all_varnas).
narrative_ontology:constraint_vindicates(vedic_dharmic_corpus__hereditary_monopoly_reading, varnashrama_dharma_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hereditary families claiming exclusive qualification to recite, teach, and perform Vedic ritual. They staff temples, transmit the corpus within the household, adjudicate ritual disputes, and receive fees, offerings, and endowed land. Marriage rules and the absence of any outsider route into priestly office reproduce their position.
narrative_ontology:constraint_stakeholder(vedic_dharmic_corpus__hereditary_monopoly_reading, brahmin_priestly_lineages, agenda_setter,
    organized, generational, arbitrage, national).
narrative_ontology:stakeholder_secondary_role(vedic_dharmic_corpus__hereditary_monopoly_reading, brahmin_priestly_lineages, beneficiary).

% Boards and trusts that administer temple endowments, appoint priests, and control the ritual economy. They are legally constrained by temple-entry and nondiscrimination statutes yet often continue hereditary appointment practices. Their revenue comes from devotees, and their authority comes from custody of the institution.
narrative_ontology:constraint_stakeholder(vedic_dharmic_corpus__hereditary_monopoly_reading, temple_trust_authorities, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(vedic_dharmic_corpus__hereditary_monopoly_reading, temple_trust_authorities, beneficiary).

% Communities formerly classified as untouchable, excluded from temple precincts, Vedic learning, and priestly office, and historically confined to polluting labor. They bear the stigma, restricted access, and retaliation for transgression, and have produced the strongest rejection movements. Exit would mean abandoning community, and it has rarely bought access.
narrative_ontology:constraint_stakeholder(vedic_dharmic_corpus__hereditary_monopoly_reading, dalit_communities, payer,
    powerless, generational, trapped, national).

% Artisan and service castes ranked below the twice-born. They support the ritual economy through labor and payments and are denied Vedic recitation, while remaining dependent on Brahmin priests for life-cycle rites. Their position is subordinate but integrated rather than excluded.
narrative_ontology:constraint_stakeholder(vedic_dharmic_corpus__hereditary_monopoly_reading, shudra_artisan_castes, payer,
    powerless, biographical, constrained, regional).

% Excluded from Vedic learning and priestly office regardless of varna. In Brahmin households they share lineage status but not interpretive authority, and their ritual role is largely domestic and auxiliary. Their costs cut across caste positions, which makes their situation different from that of any single caste group.
narrative_ontology:constraint_stakeholder(vedic_dharmic_corpus__hereditary_monopoly_reading, women_of_all_varnas, payer,
    powerless, biographical, constrained, national).

% Devotional and renunciant lineages claiming direct access to the divine without caste qualification. The hereditary authorities do not recognize them as interpreters of the Vedic corpus, though some have been partially absorbed into temple traditions. They are a live alternative that the constraint does not suppress entirely.
narrative_ontology:constraint_stakeholder(vedic_dharmic_corpus__hereditary_monopoly_reading, bhakti_renunciant_movements, excluded,
    organized, generational, constrained, regional).

% Organized Ambedkarite, Periyarite, and reformist movements that reject birth-based authority and press for temple entry, legal equality, and de-ritualization. They are excluded from theological authority but have changed the legal environment in which the constraint operates.
narrative_ontology:constraint_stakeholder(vedic_dharmic_corpus__hereditary_monopoly_reading, anti_caste_reform_movement, excluded,
    organized, generational, constrained, national).

% Courts and legislatures that adjudicate between hereditary religious authority and fundamental rights, and statutory bodies that administer temple endowments. They do not perform ritual, but their rulings determine which enforcement practices remain lawful.
narrative_ontology:constraint_stakeholder(vedic_dharmic_corpus__hereditary_monopoly_reading, colonial_and_postcolonial_state, observer,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(vedic_dharmic_corpus__hereditary_monopoly_reading, brahmin_priestly_lineages).
narrative_ontology:fixing_cost_class(vedic_dharmic_corpus__hereditary_monopoly_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Preserves and transmits an oral corpus of extraordinary size with high fidelity across millennia, standardizes ritual procedure and calendrical knowledge across a decentralized society, and supplies life-cycle rites and a shared normative vocabulary.
% TRANSFER_FUNCTION: Moves ritual fees, temple offerings, endowed land, and surplus labor from devotee and lower-caste households (including women's labor) to hereditary priestly lineages and temple trusts; moves interpretive authority upward, away from lower castes and women.
% ABSENT_VOICES: Dalit communities, Shudra artisans, and women are excluded from interpretive forums; bhakti and anti-caste movements are excluded from theological authority. They would contest the birth criterion, the purity code, and the distribution of the ritual economy.
% DISAPPEARANCE_RATIONALE: If the hereditary monopoly vanished overnight, life-cycle rites, temple income, marriage rules, personal law, and professional priesthood would reorganize. Ritual knowledge would survive in other institutions, but hereditary control of interpretation and the ritual economy built on it would not.
% FOUNDING_PROBLEM: How to preserve and transmit an unrecorded sacred corpus and maintain ritual correctness across a dispersed, pre-literate society without centralized authority.
% FOUNDING_PROBLEM_CORROBORATION: Hereditary lineages attest that transmission still requires qualified custodians. Independent textual scholars, bhakti lineages, and anti-caste movements attest that fidelity no longer requires hereditary monopoly (print, philology, open recitation) and that the monopoly now serves extraction. Constitutional courts have adjudicated temple-entry and appointment disputes from outside the beneficiary set.
narrative_ontology:disappearance_verdict(vedic_dharmic_corpus__hereditary_monopoly_reading, world_rearranges).
narrative_ontology:founding_problem_status(vedic_dharmic_corpus__hereditary_monopoly_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(vedic_dharmic_corpus__hereditary_monopoly_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(vedic_dharmic_corpus__hereditary_monopoly_reading, 'none', 1).
narrative_ontology:epsilon_provenance(vedic_dharmic_corpus__hereditary_monopoly_reading, 0.65, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(vedic_dharmic_corpus__hereditary_monopoly_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(vedic_dharmic_corpus__hereditary_monopoly_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(vedic_dharmic_corpus__hereditary_monopoly_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored independently of the claim. Extractiveness is 0.65: surplus flows through ritual fees, endowed land, and a monopoly on interpretation that no outsider can enter. Suppression is 0.70: persistence depends on active exclusion from temple precincts, recitation, and priestly office, backed by social sanction and, historically, legal disability. Theater ratio is 0.35: ritual work is functionally real, but a growing share of priestly activity is the maintenance of status and appointment rather than the performance of the rite's stated purpose. Accessibility collapse is 0.55: bhakti, renunciant, conversion, and reform exits existed and were taken, but none conferred Vedic interpretive authority. Resistance is 0.60: anti-caste and reformist movements have sustained a serious challenge. Temporal measurements run on a single shared six-point grid: the mid-interval peak models the mature temple economy, the post-reform dip models legal abolition, and the terminal values model the persistence of hereditary appointments, endowments, and informal enforcement.
 *
 * PERSPECTIVAL GAP:
 *   From the Brahmin lineage seat the arrangement looks like the maintenance of dharma and the burden of an unbroken transmission; from Dalit, Shudra, and women's seats the same structure looks like enforced exclusion from learning and from the proceeds of the ritual economy. Temple trusts experience themselves as custodians constrained by statute, while the state sees a conflict between religious freedom and equality. The engine computes per-seat classifications from the structural data; the authored claim does not adjudicate among these views.
 *
 * DIRECTIONALITY LOGIC:
 *   Brahmin lineages are declared beneficiaries: they collect fees, endowments, and authority, and their arbitrage-grade exit (the authority travels with them) should derive a low d near the beneficiary end. Temple trusts also collect but are statutorily constrained, so they should derive a middling d. Dalit communities (trapped), Shudra artisan castes (constrained), and women of all varnas (constrained) are declared victims: they bear the costs and cannot exit without abandoning community or household, so they should sit near the target end (high d). Bhakti and reform movements are excluded rather than coordinated; their exit is real but does not confer interpretive authority. No overrides are authored because beneficiary/victim declarations plus exit options already distinguish the seats.
 *
 * MANDATROPHY ANALYSIS:
 *   The corpus-preservation function that founded the arrangement has been substantially displaced by print, digital archives, and secular philology, and the ritual economy's coordination role could be performed by non-hereditary specialists. Yet the arrangement persists through endowments, personal law, and kinship. That is a mandatrophy shape, but the constraint is claimed tangled_rope rather than piton because extraction is still actively enforced and concentrated, and rather than rope because the coordination function is not what the payers receive. If the founding problem were shown to be dead while the arrangement persists, the R5 mismatch check would flag capture.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    suppression_mechanism_ambiguity,
    'Is the suppression exercised by the hereditary order primarily structural (temple exclusion, legal disability, economic dependence) or internalized (purity beliefs, shame, self-policing)?',
    'Post-reform trajectories: whether caste stigma and ritual anxiety persist after legal barriers are removed, measured through exit and conversion patterns, intermarriage rates, and testimony from those who leave.',
    'If substantially internalized, the constraint''s effective suppression is higher than the structural measure and survives legal abolition; if structural, legal and institutional reform would dissolve most of it.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_ambiguity, empirical, 'Structural versus internalized suppression mechanism.').

omega_variable(
    coordination_extraction_separability,
    'Is hereditary lineage transmission necessary for the fidelity of Vedic transmission, or is it a rent-collecting layer atop a coordination function that other institutions can perform?',
    'Compare transmission fidelity across hereditary, monastic, and modern scholarly channels, and test whether textual and ritual knowledge has survived outside hereditary custody.',
    'If separable, most of the extraction is rent; if inseparable, part of epsilon is the price of the coordination itself.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(coordination_extraction_separability, empirical, 'Whether the coordination and extraction components are structurally separable.').

omega_variable(
    natural_law_vs_constructed_legitimation,
    'Is the varna order a divinely ordained cosmic order, or a constructed hierarchy that benefits its interpreters?',
    'Historical-critical analysis of the corpus''s composition layers, together with the documented flexibility of varna in practice (mobility, hypergamy, regional variation).',
    'If constructed, the constraint is more snare-like than the claimed tangled_rope; if genuinely natural, the reading would move toward mountain.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(natural_law_vs_constructed_legitimation, conceptual, 'Natural-law versus constructed-legitimation reading of varna.').

omega_variable(
    kernel_reading_contest,
    'Which reading of the kernel is authoritative: birth (this reading), devotion (bhakti), or rational-constitutional critique (reformist)?',
    'Not empirically resolvable; it depends on normative commitments. Track how each reading cites the same corpus and what each would change in the beneficiary and victim structure.',
    'The bhakti reading would relocate authority to devotees of any caste; the reformist reading would relocate it to constitutional and rational criteria. Either would restructure the beneficiary and victim sets and change epsilon.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(kernel_reading_contest, conceptual, 'This story is one reading of the vedic_dharmic_corpus kernel; sibling readings relocate the qualification criterion.').

omega_variable(
    brahmin_women_split_position,
    'Are women of Brahmin households beneficiaries of caste status, victims of gender exclusion, or both?',
    'Disaggregate by dimension (status, property, ritual authority) and compare women''s ritual roles across regions and traditions.',
    'If treated as beneficiaries, the victim set shrinks and epsilon falls; if as victims, gender exclusion is part of the extraction.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(brahmin_women_split_position, conceptual, 'The split position of Brahmin women between caste status and gender exclusion.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(vedic_dharmic_corpus__hereditary_monopoly_reading, 0, 50).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(vedi_tr_t0, vedic_dharmic_corpus__hereditary_monopoly_reading, theater_ratio, 0, 0.14).
narrative_ontology:measurement(vedi_tr_t10, vedic_dharmic_corpus__hereditary_monopoly_reading, theater_ratio, 10, 0.2).
narrative_ontology:measurement(vedi_tr_t20, vedic_dharmic_corpus__hereditary_monopoly_reading, theater_ratio, 20, 0.28).
narrative_ontology:measurement(vedi_tr_t30, vedic_dharmic_corpus__hereditary_monopoly_reading, theater_ratio, 30, 0.32).
narrative_ontology:measurement(vedi_tr_t40, vedic_dharmic_corpus__hereditary_monopoly_reading, theater_ratio, 40, 0.34).
narrative_ontology:measurement(vedi_tr_t50, vedic_dharmic_corpus__hereditary_monopoly_reading, theater_ratio, 50, 0.35).

% Extraction over time
narrative_ontology:measurement(vedi_be_t0, vedic_dharmic_corpus__hereditary_monopoly_reading, base_extractiveness, 0, 0.56).
narrative_ontology:measurement(vedi_be_t10, vedic_dharmic_corpus__hereditary_monopoly_reading, base_extractiveness, 10, 0.64).
narrative_ontology:measurement(vedi_be_t20, vedic_dharmic_corpus__hereditary_monopoly_reading, base_extractiveness, 20, 0.72).
narrative_ontology:measurement(vedi_be_t30, vedic_dharmic_corpus__hereditary_monopoly_reading, base_extractiveness, 30, 0.7).
narrative_ontology:measurement(vedi_be_t40, vedic_dharmic_corpus__hereditary_monopoly_reading, base_extractiveness, 40, 0.64).
narrative_ontology:measurement(vedi_be_t50, vedic_dharmic_corpus__hereditary_monopoly_reading, base_extractiveness, 50, 0.65).

% Suppression requirement over time
narrative_ontology:measurement(vedi_su_t0, vedic_dharmic_corpus__hereditary_monopoly_reading, suppression_requirement, 0, 0.56).
narrative_ontology:measurement(vedi_su_t10, vedic_dharmic_corpus__hereditary_monopoly_reading, suppression_requirement, 10, 0.64).
narrative_ontology:measurement(vedi_su_t20, vedic_dharmic_corpus__hereditary_monopoly_reading, suppression_requirement, 20, 0.72).
narrative_ontology:measurement(vedi_su_t30, vedic_dharmic_corpus__hereditary_monopoly_reading, suppression_requirement, 30, 0.72).
narrative_ontology:measurement(vedi_su_t40, vedic_dharmic_corpus__hereditary_monopoly_reading, suppression_requirement, 40, 0.66).
narrative_ontology:measurement(vedi_su_t50, vedic_dharmic_corpus__hereditary_monopoly_reading, suppression_requirement, 50, 0.7).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(vedic_dharmic_corpus__hereditary_monopoly_reading, identity_coordination).
narrative_ontology:affects_constraint(vedic_dharmic_corpus__hereditary_monopoly_reading, vedic_dharmic_corpus__bhakti_devotional_reading).
narrative_ontology:affects_constraint(vedic_dharmic_corpus__hereditary_monopoly_reading, vedic_dharmic_corpus__reformist_egalitarian_reading).

% DUAL FORMULATION NOTE:
% Constraint family: vedic_dharmic_corpus. The same kernel supports the hereditary-monopoly reading (this story), the bhakti devotional reading, and the reformist egalitarian reading. Each reading is a separate constraint with its own epsilon, beneficiary/victim structure, and authority criterion; the hereditary reading is the institutionally dominant upstream member and the siblings respond to it. Reading-level edges are authored in cs_structure.reading_relations.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
