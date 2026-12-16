% ============================================================================
% CONSTRAINT STORY: qwerty_persistence_mechanism__beneficiary_extraction_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_qwerty_persistence_mechanism__beneficiary_extraction_reading, []).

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
 *   constraint_id: qwerty_persistence_mechanism__beneficiary_extraction_reading
 *   human_readable: QWERTY Layout Maintained by Incumbent Manufacturers and Typing Schools
 *   domain: economic_history/technology_studies
 *
 * SUMMARY:
 *   The QWERTY key arrangement is the dominant interface for Latin-script
 *   typewriters and, later, computer keyboards. The standing arrangement is
 *   not just the key map but the manufacturing, instruction, and placement
 *   network that reproduces it: machine tooling cut for the layout, schools
 *   that teach touch typing on it, employers who hire the graduates, and
 *   purchasers who buy machines for trained operators. The account authored
 *   here is that the arrangement persisted because the consolidated
 *   manufacturers and the typing schools that sold QWERTY-specific
 *   instruction defended their training investments and market position:
 *   alternative arrangements were kept out of the manufacturing and placement
 *   network, and the switching costs borne by operators and purchasers were
 *   maintained by that exclusion rather than by the layout's demonstrated
 *   mechanical superiority. The metrics are authored independently of the
 *   claimed type: the standard does real coordination work and also carries
 *   asymmetric capture toward the incumbents.
 *
 * KEY AGENTS:
 *   - union_typewriter_combine: primary agenda-setter and beneficiary (institutional/arbitrage) â administers the standard and collects machine rents
 *   - incumbent_typing_schools: beneficiary (organized/constrained) â sells QWERTY-specific instruction and placement
 *   - qwerty_trained_typists: secondary beneficiary and cost-bearer (powerless/constrained) â employable through the standard, locked by it
 *   - smaller_typewriter_makers: payer (moderate/trapped) â shut out of the trained-operator market
 *   - alternative_layout_proponents: payer and excluded voice (moderate/constrained) â designs never admitted to the network
 *   - commercial_and_government_purchasers: payer (organized/constrained) â buy the equipment and the wage premium
 *   - standards_and_ergonomics_researchers: analytical observer (institutional/analytical) â measure and codify the existing arrangement
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(qwerty_persistence_mechanism__beneficiary_extraction_reading, 0.62).
domain_priors:suppression_score(qwerty_persistence_mechanism__beneficiary_extraction_reading, 0.64).
domain_priors:theater_ratio(qwerty_persistence_mechanism__beneficiary_extraction_reading, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(qwerty_persistence_mechanism__beneficiary_extraction_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(qwerty_persistence_mechanism__beneficiary_extraction_reading, suppression_requirement, 0.64).
narrative_ontology:constraint_metric(qwerty_persistence_mechanism__beneficiary_extraction_reading, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(qwerty_persistence_mechanism__beneficiary_extraction_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(qwerty_persistence_mechanism__beneficiary_extraction_reading, resistance, 0.4).

% --- Constraint claim ---
narrative_ontology:constraint_claim(qwerty_persistence_mechanism__beneficiary_extraction_reading, tangled_rope).
narrative_ontology:human_readable(qwerty_persistence_mechanism__beneficiary_extraction_reading, "QWERTY Layout Maintained by Incumbent Manufacturers and Typing Schools").
narrative_ontology:topic_domain(qwerty_persistence_mechanism__beneficiary_extraction_reading, "economic_history/technology_studies").

domain_priors:requires_active_enforcement(qwerty_persistence_mechanism__beneficiary_extraction_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(qwerty_persistence_mechanism__beneficiary_extraction_reading, '5a5f1ede-27de-4023-978a-f367ce98103f').
narrative_ontology:cs_kernel_codification('5a5f1ede-27de-4023-978a-f367ce98103f', implicit).
narrative_ontology:cs_authority_grounding('5a5f1ede-27de-4023-978a-f367ce98103f', extraction).
narrative_ontology:cs_interpretation_layer_present('5a5f1ede-27de-4023-978a-f367ce98103f').
narrative_ontology:cs_reading_relation('5a5f1ede-27de-4023-978a-f367ce98103f', qwerty_persistence_mechanism__naturalization_reading, influences).
narrative_ontology:cs_reading_relation('5a5f1ede-27de-4023-978a-f367ce98103f', qwerty_persistence_mechanism__lock_in_reading, coexists_with).
narrative_ontology:cs_axiom('5a5f1ede-27de-4023-978a-f367ce98103f', foundational, incumbent_training_capital_drives_layout_persistence).
narrative_ontology:cs_axiom_status(incumbent_training_capital_drives_layout_persistence, holdable).
narrative_ontology:cs_axiom_grounding('5a5f1ede-27de-4023-978a-f367ce98103f', incumbent_training_capital_drives_layout_persistence, empirically_contingent).
narrative_ontology:cs_axiom('5a5f1ede-27de-4023-978a-f367ce98103f', secondary, qwerty_switching_costs_are_incumbent_constructed).
narrative_ontology:cs_axiom_status(qwerty_switching_costs_are_incumbent_constructed, holdable).
narrative_ontology:cs_axiom_grounding('5a5f1ede-27de-4023-978a-f367ce98103f', qwerty_switching_costs_are_incumbent_constructed, empirically_contingent).
narrative_ontology:cs_reference_frame('5a5f1ede-27de-4023-978a-f367ce98103f', incumbent_administered_mechanical_standard).
narrative_ontology:cs_drift_state('5a5f1ede-27de-4023-978a-f367ce98103f', electronic_keyboard_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('5a5f1ede-27de-4023-978a-f367ce98103f', '').
narrative_ontology:cs_kernel_id(qwerty_persistence_mechanism__beneficiary_extraction_reading, qwerty_persistence_mechanism).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(qwerty_persistence_mechanism__beneficiary_extraction_reading, union_typewriter_combine).
narrative_ontology:constraint_beneficiary(qwerty_persistence_mechanism__beneficiary_extraction_reading, incumbent_typing_schools).
narrative_ontology:constraint_beneficiary(qwerty_persistence_mechanism__beneficiary_extraction_reading, qwerty_trained_typists).
narrative_ontology:constraint_victim(qwerty_persistence_mechanism__beneficiary_extraction_reading, smaller_typewriter_makers).
narrative_ontology:constraint_victim(qwerty_persistence_mechanism__beneficiary_extraction_reading, alternative_layout_proponents).
narrative_ontology:constraint_victim(qwerty_persistence_mechanism__beneficiary_extraction_reading, commercial_and_government_purchasers).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(qwerty_persistence_mechanism__beneficiary_extraction_reading, qwerty_trained_typists).
narrative_ontology:constraint_vindicates(qwerty_persistence_mechanism__beneficiary_extraction_reading, meritocratic_standard_selection_thesis).
narrative_ontology:constraint_vindicates(qwerty_persistence_mechanism__beneficiary_extraction_reading, scientific_keyboard_efficiency_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% The consolidated manufacturing combine that controlled a dominant share of American typewriter production and the patents covering the QWERTY key arrangement. It set the de facto standard, sold machines to offices and schools, and supported the instruction that made its layout the trained skill employers expected. Because it administered the standard collectively, it could have moved the layout at will relative to any other party; it kept the layout because its tooling, dealer network, and training relationships were invested in it.
narrative_ontology:constraint_stakeholder(qwerty_persistence_mechanism__beneficiary_extraction_reading, union_typewriter_combine, agenda_setter,
    institutional, generational, arbitrage, national).

% Commercial and manufacturer-affiliated schools that taught QWERTY touch typing and placed trained operators with employers. Their curricula, teaching staff, and textbooks were QWERTY-specific, and their placement relationships depended on employers expecting the same layout. Teaching an alternative would have meant retraining their own instructors and stepping outside the placement network that gave their certificates value.
narrative_ontology:constraint_stakeholder(qwerty_persistence_mechanism__beneficiary_extraction_reading, incumbent_typing_schools, beneficiary,
    organized, biographical, constrained, national).

% Operators whose marketable skill was QWERTY typing speed. The standard gave their skill value at every employer that bought the same machines, and at the same time made the skill worthless elsewhere without unpaid retraining. They had no voice in the layout and could not change it individually; they could only choose which employer's machines to type on.
narrative_ontology:constraint_stakeholder(qwerty_persistence_mechanism__beneficiary_extraction_reading, qwerty_trained_typists, beneficiary,
    powerless, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(qwerty_persistence_mechanism__beneficiary_extraction_reading, qwerty_trained_typists, payer).

% Independent manufacturers selling machines with alternative key arrangements, including single-case and 'scientific' layouts. Their machines could not be sold into offices whose operators were trained on QWERTY, and they could not fund a rival training and placement network at the scale of the incumbents. Their realistic choices were to imitate the incumbent layout, license it, or leave the market.
narrative_ontology:constraint_stakeholder(qwerty_persistence_mechanism__beneficiary_extraction_reading, smaller_typewriter_makers, payer,
    moderate, biographical, trapped, national).

% Inventors and efficiency researchers who designed and tested alternative key arrangements and argued that the standard was mechanically and ergonomically poor. Their evidence was heard in limited venues such as military trials and university studies, but their layouts were not admitted to the commercial manufacturing, training, or placement networks. They could publish, patent, and petition; they could not put trained operators in front of their machines.
narrative_ontology:constraint_stakeholder(qwerty_persistence_mechanism__beneficiary_extraction_reading, alternative_layout_proponents, payer,
    moderate, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(qwerty_persistence_mechanism__beneficiary_extraction_reading, alternative_layout_proponents, excluded).

% Offices, railways, and government agencies that bought machines and hired operators. They paid for the standard in equipment and in the wage premium commanded by QWERTY-trained labor, and any switch would have meant retraining an entire establishment and replacing its machines at once. Individually they could choose a different machine; collectively they could not choose a different labor market.
narrative_ontology:constraint_stakeholder(qwerty_persistence_mechanism__beneficiary_extraction_reading, commercial_and_government_purchasers, payer,
    organized, biographical, constrained, national).

% Standards committees and ergonomics researchers who measure typing efficiency and codify the key arrangement. They can publish comparative studies and set technical standards, but the arrangement they study was fixed in the market and in the operator population long before they sat down, and their standards mostly ratify what already exists.
narrative_ontology:constraint_stakeholder(qwerty_persistence_mechanism__beneficiary_extraction_reading, standards_and_ergonomics_researchers, observer,
    institutional, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(qwerty_persistence_mechanism__beneficiary_extraction_reading, union_typewriter_combine).
narrative_ontology:fixing_cost_class(qwerty_persistence_mechanism__beneficiary_extraction_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: A single key arrangement lets a typist trained anywhere operate a machine made anywhere, lets manufacturers share tooling and repair networks, and lets instruction be standardized: a classic interface-coordination good.
% TRANSFER_FUNCTION: Moves the returns on typing-specific human capital and machine sales toward the consolidated manufacturers and the schools that credential QWERTY operators, paid by purchasers and by operators who absorb retraining costs to leave the standard.
% ABSENT_VOICES: Alternative-layout inventors and ergonomists, and the operators who would have gained from a better arrangement, were kept out of the commercial training and manufacturing network; their evidence entered only through limited military and academic channels.
% DISAPPEARANCE_RATIONALE: If QWERTY and its training and manufacturing network vanished overnight, touch-typing curricula, machine tooling, operator labor markets, and office purchasing would all have to re-coordinate on some other arrangement; the coordination function is real even though the specific layout's mechanical rationale is obsolete.
% FOUNDING_PROBLEM: Early mechanical typewriters jammed when adjacent typebars rose together, and a fragmented machine market gave offices no standard operator skill; a shared layout was needed for a saleable machine and a trainable workforce.
% FOUNDING_PROBLEM_CORROBORATION: Manufacturers and typing schools attest the problem as still live (training and compatibility). Outside the benefiting parties, economic historians in the path-dependence tradition attest lock-in; alternative-layout designers and the military efficiency trials attest that the layout problem was solved poorly; critics of the lock-in thesis attest that the market outcome was not clearly inefficient. The parties do not agree on whether the founding problem is solved, obsolete, or still governing.
narrative_ontology:disappearance_verdict(qwerty_persistence_mechanism__beneficiary_extraction_reading, world_rearranges).
narrative_ontology:founding_problem_status(qwerty_persistence_mechanism__beneficiary_extraction_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(qwerty_persistence_mechanism__beneficiary_extraction_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(qwerty_persistence_mechanism__beneficiary_extraction_reading, 'none', 1).
narrative_ontology:epsilon_provenance(qwerty_persistence_mechanism__beneficiary_extraction_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(qwerty_persistence_mechanism__beneficiary_extraction_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(qwerty_persistence_mechanism__beneficiary_extraction_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(qwerty_persistence_mechanism__beneficiary_extraction_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The claimed type is tangled rope because the QWERTY standard does genuine coordination work (a shared interface for operators, machines, instruction, and repair) while the same structure directs returns to the manufacturers and schools that controlled training and distribution. The metrics are authored as descriptive facts, not as a target for the claim: extractiveness 0.62 (substantial rents captured through training capital and market position, not total expropriation), suppression 0.64 (market exclusion and control of placement rather than force), theater ratio 0.30 (efficiency claims and typing contests were partly promotional, but the machines did work), accessibility collapse 0.45 (alternatives existed, were patented, and could be tested, but could not reach the training and dealer network), resistance 0.40 (rival makers and ergonomists pushed back without distribution). The temporal series runs on one shared grid (1873, 1882, 1892, 1910, 1932, 1944) for all three tracked metrics: extractiveness and suppression rise with the 1890s consolidation and the spread of commercial typing schools, and both plateau after the alternative layouts reached military testing, which was absorbed rather than accommodated. The endpoint values equal the base properties.
 *
 * PERSPECTIVAL GAP:
 *   From the combine's seat the layout is infrastructure it built and maintains, and the returns are compensation for tooling and market development. From the independent manufacturer's seat the same network is a closed distribution channel: the machines are comparable but the trained operators are not available. From the typist's seat the standard is at once the source of employability and the reason retraining is unpaid. The engine computes these per-seat divergences from the declared structural data; the claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   The combine is the structural beneficiary: it collects machine and training rents, administers the standard, and has arbitrage-grade freedom to keep or change it, so its d sits near the beneficiary end. The schools collect QWERTY-specific tuition but are constrained by their own curricula and placement relationships, so their d sits lower-moderate. Trained typists are beneficiaries of the network with constrained exit and no control over the layout, so their d sits near symmetric, pulled toward the target end by unpaid retraining exposure. Independent manufacturers, alternative-layout proponents, and purchasers pay and cannot exit, so their d sits near the target end. No explicit overrides are declared: the beneficiary and victim declarations plus exit options already carry the structure.
 *
 * MANDATROPHY ANALYSIS:
 *   The layout's mechanical mandate (preventing typebar jams) is dead on modern keyboards, which alone would suggest an atrophied residue maintained by inertia. But the coordination mandate (a shared interface for training, manufacturing, and repair) is still live, and the returns are still captured by identifiable beneficiaries. The classification therefore stays tangled rope rather than piton: what remains is not theatrical maintenance of a dead function but a working standard whose returns are distributed asymmetrically. Conversely, the real coordination function is why this is not a pure snare: the standard delivers a genuine interface good, and the extraction rides on top of it. The receipt surface records the combine as the seat the gains accrue to, and fixing as prohibitive: switching the standard would require coordinated retraining of the operator population, retooling manufacturing, and rewriting instruction, while the benefit of switching is itself contested.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    suppression_versus_competition,
    'Did incumbent manufacturers and schools actively foreclose alternative layouts, or did the alternatives fail in open competition?',
    'Archival examination of manufacturer conduct (patent pooling, dealer contracts, school affiliation agreements) and of the reception of the military efficiency trials.',
    'Established suppression raises extractiveness toward the pure-extraction end; established open competition collapses the asymmetric-extraction claim and moves the constraint toward the naturalization reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_versus_competition, empirical, 'Whether alternative layouts were suppressed or outcompeted.').

omega_variable(
    artificial_switching_cost_share,
    'What share of QWERTY''s switching cost is incumbent-constructed (training capital, dealer networks, school contracts) rather than intrinsic coordination cost?',
    'Comparative cost accounting of retraining and retooling under a mandated alternative, net of the coordination benefit any standard provides regardless of which layout is chosen.',
    'A large artificial share supports substantial effective extraction for the payer seats; a small share means most of the cost is the price of any standard and the extraction is minor.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(artificial_switching_cost_share, conceptual, 'Decomposition of switching costs into artificial and intrinsic components.').

omega_variable(
    kernel_reading_location,
    'Where is the disagreement among the readings of the qwerty_persistence_mechanism kernel located: in the explanation of persistence, in the efficiency of the alternative, or in the agency of incumbents?',
    'Compare the structural data of this beneficiary_extraction_reading with the sibling naturalization_reading and lock_in_reading: which fields differ (beneficiary set, suppression, extractiveness) and which are shared (the standard''s coordination function).',
    'If the readings differ only over the efficiency of the alternative, the extraction claim is not doing independent work; if they differ over incumbent agency, the suppression evidence decides between them.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Committer structure: location of the disagreement within the QWERTY kernel.').

omega_variable(
    typist_beneficiary_or_bearer,
    'Are trained typists beneficiaries of the standard''s persistence or bearers of its costs?',
    'Compare operator wages and retraining costs across regions and periods where alternative layouts were available.',
    'If typists are net bearers, the beneficiary set narrows to manufacturers and schools and the extraction is more asymmetric; if net beneficiaries, the standard''s coordination benefit is broader.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(typist_beneficiary_or_bearer, empirical, 'Dual position of QWERTY-trained operators.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(qwerty_persistence_mechanism__beneficiary_extraction_reading, 1873, 1944).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(qwer_tr_t1873, qwerty_persistence_mechanism__beneficiary_extraction_reading, theater_ratio, 1873, 0.1).
narrative_ontology:measurement(qwer_tr_t1882, qwerty_persistence_mechanism__beneficiary_extraction_reading, theater_ratio, 1882, 0.15).
narrative_ontology:measurement(qwer_tr_t1892, qwerty_persistence_mechanism__beneficiary_extraction_reading, theater_ratio, 1892, 0.22).
narrative_ontology:measurement(qwer_tr_t1910, qwerty_persistence_mechanism__beneficiary_extraction_reading, theater_ratio, 1910, 0.26).
narrative_ontology:measurement(qwer_tr_t1932, qwerty_persistence_mechanism__beneficiary_extraction_reading, theater_ratio, 1932, 0.29).
narrative_ontology:measurement(qwer_tr_t1944, qwerty_persistence_mechanism__beneficiary_extraction_reading, theater_ratio, 1944, 0.3).

% Extraction over time
narrative_ontology:measurement(qwer_be_t1873, qwerty_persistence_mechanism__beneficiary_extraction_reading, base_extractiveness, 1873, 0.25).
narrative_ontology:measurement(qwer_be_t1882, qwerty_persistence_mechanism__beneficiary_extraction_reading, base_extractiveness, 1882, 0.38).
narrative_ontology:measurement(qwer_be_t1892, qwerty_persistence_mechanism__beneficiary_extraction_reading, base_extractiveness, 1892, 0.5).
narrative_ontology:measurement(qwer_be_t1910, qwerty_persistence_mechanism__beneficiary_extraction_reading, base_extractiveness, 1910, 0.58).
narrative_ontology:measurement(qwer_be_t1932, qwerty_persistence_mechanism__beneficiary_extraction_reading, base_extractiveness, 1932, 0.61).
narrative_ontology:measurement(qwer_be_t1944, qwerty_persistence_mechanism__beneficiary_extraction_reading, base_extractiveness, 1944, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(qwer_su_t1873, qwerty_persistence_mechanism__beneficiary_extraction_reading, suppression_requirement, 1873, 0.2).
narrative_ontology:measurement(qwer_su_t1882, qwerty_persistence_mechanism__beneficiary_extraction_reading, suppression_requirement, 1882, 0.3).
narrative_ontology:measurement(qwer_su_t1892, qwerty_persistence_mechanism__beneficiary_extraction_reading, suppression_requirement, 1892, 0.48).
narrative_ontology:measurement(qwer_su_t1910, qwerty_persistence_mechanism__beneficiary_extraction_reading, suppression_requirement, 1910, 0.58).
narrative_ontology:measurement(qwer_su_t1932, qwerty_persistence_mechanism__beneficiary_extraction_reading, suppression_requirement, 1932, 0.62).
narrative_ontology:measurement(qwer_su_t1944, qwerty_persistence_mechanism__beneficiary_extraction_reading, suppression_requirement, 1944, 0.64).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(qwerty_persistence_mechanism__beneficiary_extraction_reading, information_standard).
narrative_ontology:affects_constraint(qwerty_persistence_mechanism__beneficiary_extraction_reading, qwerty_persistence_mechanism__naturalization_reading).
narrative_ontology:affects_constraint(qwerty_persistence_mechanism__beneficiary_extraction_reading, qwerty_persistence_mechanism__lock_in_reading).

% DUAL FORMULATION NOTE:
% The qwerty_persistence_mechanism kernel is decomposed into three readings that share the same referent (the standing QWERTY arrangement) but author different structural data: the naturalization reading finds fair selection of an adequate standard, the lock-in reading finds decentralized path dependence, and this beneficiary-extraction reading finds incumbent maintenance. The readings are linked as a family; evidence that weakens one strengthens the others.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
