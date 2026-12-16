% ============================================================================
% CONSTRAINT STORY: constitutional_authority_boundary__parliamentary_primacy_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_constitutional_authority_boundary__parliamentary_primacy_reading, []).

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
 *   constraint_id: constitutional_authority_boundary__parliamentary_primacy_reading
 *   human_readable: Parliamentary Primacy over Constitutional Meaning
 *   domain: constitutional law / political philosophy / institutional design
 *
 * SUMMARY:
 *   This story is one reading of the constitutional_authority_boundary
 *   kernel: parliamentary primacy. In this reading the constitutional text,
 *   where it exists, is subordinate to the sovereign legislature, which
 *   retains final authority to define constitutional meaning through ordinary
 *   or entrenched legislation. Courts may interpret and may declare, but
 *   their declarations do not bind. The reading is the inheritance of
 *   Westminster constitutionalism and remains a live design option (New
 *   Zealand, Israel's pre-1995 settlement, Canada's notwithstanding clause,
 *   the continuing UK debate). Sibling readings assign final authority to
 *   courts (judicial supremacy) or distribute it across branches (coordinate
 *   construction). The claim/metric gap is modest but deliberate: the
 *   constraint is claimed as a tangled rope (real coordination plus
 *   asymmetric extraction held in place by active enforcement) while
 *   extractiveness is authored low-moderate, reflecting that the arrangement
 *   governs mostly by consent and accountability rather than coercion.
 *
 * KEY AGENTS:
 *   - elected_legislature: agenda setter and institutional beneficiary (institutional/arbitrage) â holds final authority and can revise the arrangement itself
 *   - governing_majority_coalition: beneficiary (organized/mobile) â the transient wielder of finality
 *   - democratic_electorate: beneficiary (organized/mobile) â the reading's designated check on the legislature
 *   - constitutional_courts: constrained target (institutional/constrained) â interprets but cannot bind
 *   - rights_claimants: primary target (powerless/trapped) â bears the cost without a binding remedy
 *   - parliamentary_opposition: target (organized/constrained) â outvoted, with no independent forum
 *   - non_citizen_residents: excluded (powerless/trapped) â governed, unrepresented, with no forum at all
 *   - constitutional_scholars: analytical observer (analytical/analytical) â supplies the vocabulary for both defenses and critiques
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(constitutional_authority_boundary__parliamentary_primacy_reading, 0.25).
domain_priors:suppression_score(constitutional_authority_boundary__parliamentary_primacy_reading, 0.48).
domain_priors:theater_ratio(constitutional_authority_boundary__parliamentary_primacy_reading, 0.32).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(constitutional_authority_boundary__parliamentary_primacy_reading, extractiveness, 0.25).
narrative_ontology:constraint_metric(constitutional_authority_boundary__parliamentary_primacy_reading, suppression_requirement, 0.48).
narrative_ontology:constraint_metric(constitutional_authority_boundary__parliamentary_primacy_reading, theater_ratio, 0.32).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(constitutional_authority_boundary__parliamentary_primacy_reading, accessibility_collapse, 0.35).
narrative_ontology:constraint_metric(constitutional_authority_boundary__parliamentary_primacy_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(constitutional_authority_boundary__parliamentary_primacy_reading, tangled_rope).
narrative_ontology:human_readable(constitutional_authority_boundary__parliamentary_primacy_reading, "Parliamentary Primacy over Constitutional Meaning").
narrative_ontology:topic_domain(constitutional_authority_boundary__parliamentary_primacy_reading, "constitutional law / political philosophy / institutional design").

domain_priors:requires_active_enforcement(constitutional_authority_boundary__parliamentary_primacy_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(constitutional_authority_boundary__parliamentary_primacy_reading, '4583ad44-e067-4ce2-8d17-34d1fef7844e').
narrative_ontology:cs_kernel_codification('4583ad44-e067-4ce2-8d17-34d1fef7844e', fixed_text).
narrative_ontology:cs_authority_grounding('4583ad44-e067-4ce2-8d17-34d1fef7844e', lineage).
narrative_ontology:cs_interpretation_layer_present('4583ad44-e067-4ce2-8d17-34d1fef7844e').
narrative_ontology:cs_reading_relation('4583ad44-e067-4ce2-8d17-34d1fef7844e', constitutional_authority_boundary__judicial_supremacy_reading, forecloses).
narrative_ontology:cs_reading_relation('4583ad44-e067-4ce2-8d17-34d1fef7844e', constitutional_authority_boundary__coordinate_construction_reading, influences).
narrative_ontology:cs_axiom('4583ad44-e067-4ce2-8d17-34d1fef7844e', foundational, legislative_finality_over_constitutional_meaning).
narrative_ontology:cs_axiom_status(legislative_finality_over_constitutional_meaning, holdable).
narrative_ontology:cs_axiom_grounding('4583ad44-e067-4ce2-8d17-34d1fef7844e', legislative_finality_over_constitutional_meaning, conventional).
narrative_ontology:cs_axiom('4583ad44-e067-4ce2-8d17-34d1fef7844e', foundational, electoral_accountability_suffices_for_rights_guard).
narrative_ontology:cs_axiom_status(electoral_accountability_suffices_for_rights_guard, holdable).
narrative_ontology:cs_axiom_grounding('4583ad44-e067-4ce2-8d17-34d1fef7844e', electoral_accountability_suffices_for_rights_guard, instrumental).
narrative_ontology:cs_reference_frame('4583ad44-e067-4ce2-8d17-34d1fef7844e', westminster_legislative_supremacy).
narrative_ontology:cs_drift_state('4583ad44-e067-4ce2-8d17-34d1fef7844e', contemporary_rights_era, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('4583ad44-e067-4ce2-8d17-34d1fef7844e', '').
narrative_ontology:cs_kernel_id(constitutional_authority_boundary__parliamentary_primacy_reading, constitutional_authority_boundary).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(constitutional_authority_boundary__parliamentary_primacy_reading, elected_legislature).
narrative_ontology:constraint_beneficiary(constitutional_authority_boundary__parliamentary_primacy_reading, governing_majority_coalition).
narrative_ontology:constraint_beneficiary(constitutional_authority_boundary__parliamentary_primacy_reading, democratic_electorate).
narrative_ontology:constraint_victim(constitutional_authority_boundary__parliamentary_primacy_reading, constitutional_courts).
narrative_ontology:constraint_victim(constitutional_authority_boundary__parliamentary_primacy_reading, rights_claimants).
narrative_ontology:constraint_victim(constitutional_authority_boundary__parliamentary_primacy_reading, parliamentary_opposition).
narrative_ontology:constraint_vindicates(constitutional_authority_boundary__parliamentary_primacy_reading, parliamentary_sovereignty_doctrine).
narrative_ontology:constraint_vindicates(constitutional_authority_boundary__parliamentary_primacy_reading, democratic_legitimacy_principle).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Holds final authority over the meaning of the constitution: it may amend, reinterpret, or simply legislate against a judicial reading, and its statute is the operative settlement. It can reshape the courts that interpret it (jurisdiction, composition, workload) by ordinary or entrenched process, and can therefore rewrite the terms of the arrangement itself. Legislators describe this as democratic self-government; critics describe it as the majority judging the limits of its own power.
narrative_ontology:constraint_stakeholder(constitutional_authority_boundary__parliamentary_primacy_reading, elected_legislature, agenda_setter,
    institutional, generational, arbitrage, national).

% The coalition that commands the chamber at a given time is the effective user of legislative finality: it decides when constitutional meaning is settled, when courts will be overridden, and which rights questions stay open. Its hold is temporary (it can lose an election), but while it lasts its access to the interpretive power is direct and its preferences determine outcomes.
narrative_ontology:constraint_stakeholder(constitutional_authority_boundary__parliamentary_primacy_reading, governing_majority_coalition, beneficiary,
    organized, immediate, mobile, national).

% Is the ultimate audience: the reading holds that the check on the legislature is electoral, so the electorate's judgment is the real guardian of the constitutional order. Its influence is coarse-grained and periodic, and a bare majority of the moment may benefit while dispersed minorities inside it do not; it can replace a government but cannot easily alter the arrangement that government administers.
narrative_ontology:constraint_stakeholder(constitutional_authority_boundary__parliamentary_primacy_reading, democratic_electorate, beneficiary,
    organized, biographical, mobile, national).

% Interpret the constitution and may declare legislation inconsistent, but their declarations do not bind: the legislature may ignore, amend, or reverse them, and may alter jurisdiction or composition if the courts press too hard. Judges can resign or issue reasoned dissent, but cannot exit the arrangement while remaining judges, and their institutional standing depends on compliance with a settlement they do not control.
narrative_ontology:constraint_stakeholder(constitutional_authority_boundary__parliamentary_primacy_reading, constitutional_courts, payer,
    institutional, generational, constrained, national).

% Bring constitutional claims against legislation that burdens them and find that the final decision belongs to the same body that enacted the burden. They have no binding remedy, and the electoral remedy is unavailable in practice to dispersed, unpopular, or small minorities. They bear the cost of the arrangement individually and immediately, and their only lever is persuasion of a majority that has no reason to constrain itself.
narrative_ontology:constraint_stakeholder(constitutional_authority_boundary__parliamentary_primacy_reading, rights_claimants, payer,
    powerless, biographical, trapped, national).

% Contests the majority inside the chamber and can win elections, but while out of power has no independent forum to which to appeal an interpretation it regards as abusive. Its remedy is future electoral success, which gives it an interest in the arrangement only when it expects to hold it, and gives the sitting majority an interest in it only while it holds it.
narrative_ontology:constraint_stakeholder(constitutional_authority_boundary__parliamentary_primacy_reading, parliamentary_opposition, payer,
    organized, biographical, constrained, national).

% Are governed by the legislature's constitutional settlement but cannot vote for it, and under this reading there is no court that can bind the legislature on their behalf. They would have standing to object to the arrangement if a forum existed that could hear them; none does, and their objection is not represented anywhere in the structure.
narrative_ontology:constraint_stakeholder(constitutional_authority_boundary__parliamentary_primacy_reading, non_citizen_residents, excluded,
    powerless, biographical, trapped, national).

% Compare systems and trace doctrine across jurisdictions, describing the same arrangement as democratic constitutionalism or as majoritarian capture depending on the comparator. They neither collect from nor bear the costs of the arrangement, but supply the vocabulary in which both its defenders and its critics argue.
narrative_ontology:constraint_stakeholder(constitutional_authority_boundary__parliamentary_primacy_reading, constitutional_scholars, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(constitutional_authority_boundary__parliamentary_primacy_reading, elected_legislature).
narrative_ontology:fixing_cost_class(constitutional_authority_boundary__parliamentary_primacy_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Settles who has the last word on constitutional meaning, so that legislation and constitutional dispute have a single authoritative forum rather than an inter-branch standoff. It also supplies a democratic feedback channel: a government that overreaches can be replaced, and a constitutional settlement can be revised without needing a supermajority of judges.
% TRANSFER_FUNCTION: Moves final interpretive authority from the judiciary to the elected legislature (and, within it, to the governing majority), and with it the power to define the scope of rights, the meaning of the constitutional text, and the remedies available against legislation. Costs flow from constitutional claimants, opposition minorities, and the courts toward the legislative majority.
% ABSENT_VOICES: Non-citizen residents, future generations, and dispersed minorities who cannot form an electoral majority; also the constitutional text itself as an independent constraint on the majority. They would object that the majority is the judge of the limits of its own power. Courts can speak for them but cannot bind; non-residents have no vote and no remedy.
% DISAPPEARANCE_RATIONALE: Strong-form judicial review would re-emerge almost immediately: courts would begin to invalidate legislation, rights claimants would litigate instead of lobbying, the legislative agenda would shift, and constitutional settlements would be determined in courtrooms rather than chambers. The courts, parties, and rights organizations already exist in latent form and would reorganize around the new final arbiter.
% FOUNDING_PROBLEM: How to settle constitutional disagreement without either inter-branch deadlock or a counter-majoritarian court able to override the democratic will; historically also the problem of royal and executive prerogative, and of courts as instruments of a non-representative sovereign.
% FOUNDING_PROBLEM_CORROBORATION: The legislature attests the founding problem is still live (democratic deficit of judicial review, judicial overreach). Courts, rights claimants, and comparative constitutional scholars outside the benefiting parties attest that under this arrangement the problem has inverted: the majority now defines the limits of its own power, and the historical justification (executive prerogative) no longer matches the present distribution of interpretive authority. Westminster-model experience with rights statutes supports both readings in part.
narrative_ontology:disappearance_verdict(constitutional_authority_boundary__parliamentary_primacy_reading, world_rearranges).
narrative_ontology:founding_problem_status(constitutional_authority_boundary__parliamentary_primacy_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(constitutional_authority_boundary__parliamentary_primacy_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(constitutional_authority_boundary__parliamentary_primacy_reading, 'none', 1).
narrative_ontology:epsilon_provenance(constitutional_authority_boundary__parliamentary_primacy_reading, 0.25, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(constitutional_authority_boundary__parliamentary_primacy_reading_tests).
:- end_tests(constitutional_authority_boundary__parliamentary_primacy_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.25: for most subjects the arrangement coordinates (it settles who decides) and costs little, while for constitutional claimants, opposition minorities, and the courts it is directly extractive. Suppression is 0.48 because the alternative (judicial supremacy) is not physically barred but institutionally foreclosed: courts cannot enforce their own supremacy, and the legislature controls jurisdiction, composition, and remedy. Theater is 0.32 because declarations of inconsistency and constitutional texts keep operating as a layer that shapes argument but rarely binds. Accessibility collapse is 0.35: the alternative model is globally dominant and actively advocated, so it stays thinkable and available. Resistance is 0.55: courts, claimants, and international human-rights institutions push back continuously. The temporal series runs on one shared six-point grid over the interval 0-80 and shows all three tracked metrics rising together: as rights-era judicialization normalizes the alternative, legislative primacy must be actively maintained rather than assumed, and both its enforcement intensity and its performative layer grow.
 *
 * PERSPECTIVAL GAP:
 *   The seats diverge sharply. From the legislature's seat the arrangement is democratic coordination that it administers; from the rights claimant's seat the same structure is cost without remedy. Courts sit between: institutionally powerful but structurally subordinate, they experience the arrangement as a standing invitation to advise and a standing prohibition on deciding. Non-citizen residents experience it as governance without any seat at all. The engine computes these divergences from the seat data; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries (legislature, governing coalition, electorate) receive the interpretive authority or its products and sit near the beneficiary end: the legislature can rewrite the constraint at will (arbitrage), the coalition and the electorate are mobile. Victims bear the costs: claimants are trapped (no binding remedy, no effective electoral remedy), courts are constrained (they keep office but not final authority), the opposition is constrained (it may win later). Non-citizen residents are excluded rather than targeted: governed but unrepresented, with no forum. Scholars are analytical: neither collecting nor paying. Receipt of the gains is assigned to the legislature as the durable seat; the incumbent coalition is its transient occupant, which the institutional_vs_incumbent_beneficiary omega records as an open question.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding mandate of parliamentary primacy was to prevent non-representative power (crown, executive, unelected courts) from settling constitutional meaning. If that problem is now dead while the arrangement persists as majority power over minorities, the constraint has drifted toward mandatrophy: an atrophied justification maintained by the incumbency of its beneficiaries. This story does not declare that drift resolved. founding_problem_status is contested because the legislature attests the problem is live and the courts and claimants attest it has inverted. The classification distinguishes the two possibilities: if the arrangement still solves the coordination problem it is a tangled rope; if the coordination story is now only cover for majority extraction, the same structure is a snare. The rights_protection_efficacy omega is the empirical question on which the distinction turns.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_contest_location,
    'Where does the parliamentary_primacy_reading diverge structurally from its siblings judicial_supremacy_reading and coordinate_construction_reading within kernel constitutional_authority_boundary?',
    'Compare the three readings'' seat structures: each assigns final interpretive authority to a different seat (legislature, courts, distributed across branches) and therefore carries a different beneficiary and victim set.',
    'If the readings differ only in which seat is final, they are three readings of one kernel sharing a referent; if they differ in the underlying coordination problem, the kernel decomposition should be revised.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_contest_location, conceptual, 'Location of the kernel contest for the parliamentary primacy reading.').

omega_variable(
    advisory_review_constraint_power,
    'Does easily-overridden judicial review actually constrain the legislature, or is it purely advisory in practice?',
    'Track the override rate of judicial declarations of inconsistency (UK Human Rights Act, NZ Bill of Rights, Canadian notwithstanding clause) and whether they change legislative behavior.',
    'If declarations are routinely honored, the arrangement is closer to weak-form review and suppression is overstated; if routinely ignored, the reading''s structure is confirmed as legislative finality with a performative judicial layer.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(advisory_review_constraint_power, empirical, 'Whether non-binding judicial declarations constrain in practice.').

omega_variable(
    rights_protection_efficacy,
    'Does electoral accountability suffice to protect constitutional rights in the absence of strong-form review?',
    'Comparative empirical study of rights outcomes in parliamentary-supremacy systems versus judicial-review systems, focusing on dispersed minorities who cannot form electoral majorities.',
    'If electoral remedies are systematically inadequate, extractiveness is understated and the claim shifts from tangled_rope toward snare; if adequate, the reading''s low-epsilon claim is vindicated.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(rights_protection_efficacy, empirical, 'Whether elections substitute for judicial review as a rights guard.').

omega_variable(
    institutional_vs_incumbent_beneficiary,
    'Do the gains of interpretive finality accrue to the legislature as a durable institution or to the incumbent governing coalition that wields it?',
    'Observe whether a change of governing coalition reverses the use of finality, for example whether an opposition once in government begins to defend judicial review it previously attacked.',
    'If the benefit is purely incumbent-relative, the constraint is better modeled as partisan capture; if institutional, the legislature itself is the durable beneficiary and gain_flow should stay with it.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(institutional_vs_incumbent_beneficiary, conceptual, 'Whether the beneficiary is the institution or its current majority.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(constitutional_authority_boundary__parliamentary_primacy_reading, 0, 80).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(cons_tr_t0, constitutional_authority_boundary__parliamentary_primacy_reading, theater_ratio, 0, 0.1).
narrative_ontology:measurement(cons_tr_t16, constitutional_authority_boundary__parliamentary_primacy_reading, theater_ratio, 16, 0.14).
narrative_ontology:measurement(cons_tr_t32, constitutional_authority_boundary__parliamentary_primacy_reading, theater_ratio, 32, 0.18).
narrative_ontology:measurement(cons_tr_t48, constitutional_authority_boundary__parliamentary_primacy_reading, theater_ratio, 48, 0.23).
narrative_ontology:measurement(cons_tr_t64, constitutional_authority_boundary__parliamentary_primacy_reading, theater_ratio, 64, 0.28).
narrative_ontology:measurement(cons_tr_t80, constitutional_authority_boundary__parliamentary_primacy_reading, theater_ratio, 80, 0.32).

% Extraction over time
narrative_ontology:measurement(cons_be_t0, constitutional_authority_boundary__parliamentary_primacy_reading, base_extractiveness, 0, 0.14).
narrative_ontology:measurement(cons_be_t16, constitutional_authority_boundary__parliamentary_primacy_reading, base_extractiveness, 16, 0.16).
narrative_ontology:measurement(cons_be_t32, constitutional_authority_boundary__parliamentary_primacy_reading, base_extractiveness, 32, 0.19).
narrative_ontology:measurement(cons_be_t48, constitutional_authority_boundary__parliamentary_primacy_reading, base_extractiveness, 48, 0.21).
narrative_ontology:measurement(cons_be_t64, constitutional_authority_boundary__parliamentary_primacy_reading, base_extractiveness, 64, 0.23).
narrative_ontology:measurement(cons_be_t80, constitutional_authority_boundary__parliamentary_primacy_reading, base_extractiveness, 80, 0.25).

% Suppression requirement over time
narrative_ontology:measurement(cons_su_t0, constitutional_authority_boundary__parliamentary_primacy_reading, suppression_requirement, 0, 0.28).
narrative_ontology:measurement(cons_su_t16, constitutional_authority_boundary__parliamentary_primacy_reading, suppression_requirement, 16, 0.31).
narrative_ontology:measurement(cons_su_t32, constitutional_authority_boundary__parliamentary_primacy_reading, suppression_requirement, 32, 0.35).
narrative_ontology:measurement(cons_su_t48, constitutional_authority_boundary__parliamentary_primacy_reading, suppression_requirement, 48, 0.39).
narrative_ontology:measurement(cons_su_t64, constitutional_authority_boundary__parliamentary_primacy_reading, suppression_requirement, 64, 0.44).
narrative_ontology:measurement(cons_su_t80, constitutional_authority_boundary__parliamentary_primacy_reading, suppression_requirement, 80, 0.48).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(constitutional_authority_boundary__parliamentary_primacy_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(constitutional_authority_boundary__parliamentary_primacy_reading, constitutional_authority_boundary__judicial_supremacy_reading).
narrative_ontology:affects_constraint(constitutional_authority_boundary__parliamentary_primacy_reading, constitutional_authority_boundary__coordinate_construction_reading).

% DUAL FORMULATION NOTE:
% Constraint family constitutional_authority_boundary: three readings of one kernel, differing in which seat holds final interpretive authority. Parliamentary primacy and judicial supremacy are inverse assignments of the same authority and therefore foreclose one another within a single framework; coordinate construction is neither, holding that no seat is final. The family shares a referent (the standing arrangement for settling constitutional meaning) while each reading instantiates a distinct constraint with its own beneficiary and victim structure.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
