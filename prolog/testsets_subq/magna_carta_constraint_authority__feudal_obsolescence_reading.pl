% ============================================================================
% CONSTRAINT STORY: magna_carta_constraint_authority__feudal_obsolescence_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_magna_carta_constraint_authority__feudal_obsolescence_reading, []).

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
 *   constraint_id: magna_carta_constraint_authority__feudal_obsolescence_reading
 *   human_readable: Magna Carta as Feudal Compact: Atrophied Constitutional Restraint
 *   domain: legal/political/constitutional
 *
 * SUMMARY:
 *   The constraint under contest is the authority of Magna Carta over modern
 *   sovereignty structures. This story instantiates ONE reading of the kernel
 *   magna_carta_constraint_authority: the feudal_obsolescence_reading. It
 *   holds that the 1215 charter was a baronial compact addressing
 *   13th-century feudal grievances (scutage and tallage, disseisin and
 *   imprisonment without judgment, forest exactions, wardship and marriage)
 *   with no binding authority over modern sovereignty: whatever remains on
 *   the statute book is ordinary statute that Parliament may repeal, and the
 *   ceremonial invocation is a legitimating symbol, not a restraint. The
 *   sibling readings are separate constraints, not part of this one:
 *   living_constitutionalism_reading (inherited due process binding all
 *   subsequent rulers through precedent and evolutionary interpretation) and
 *   parliamentary_sovereignty_reading (restraints absorbed into statute,
 *   revisable by Parliament). Per the epsilon-invariance principle, this file
 *   models only this reading. Epsilon is assessed over the standing
 *   arrangement under contest (the charter's claimed authority over
 *   sovereignty) as this reading sees it, not over the reading's endorsed
 *   alternative (a bare ceremonial symbol), which would otherwise drive
 *   epsilon toward zero for every reading that wants the charter demoted.
 *
 * KEY AGENTS:
 *   - crown_executive: beneficiary (institutional/arbitrage) - receives symbolic legitimacy and unconstrained discretion
 *   - parliament: agenda setter (institutional/mobile) - holds the surviving statute, may repeal
 *   - appellate_courts: agenda setter (institutional/mobile) - control the charter's operative meaning
 *   - popular_constitutionalists: target (organized/constrained) - bear reliance costs
 *   - juridical_restraint_advocates: target (moderate/constrained) - bear doctrinal costs
 *   - due_process_claimants: target (powerless/trapped) - bear the sharp end
 *   - medieval_legal_historians: analytical observer (analytical/analytical)
 *   - noncitizen_detainees: excluded (powerless/trapped)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(magna_carta_constraint_authority__feudal_obsolescence_reading, 0.55).
domain_priors:suppression_score(magna_carta_constraint_authority__feudal_obsolescence_reading, 0.42).
domain_priors:theater_ratio(magna_carta_constraint_authority__feudal_obsolescence_reading, 0.8).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(magna_carta_constraint_authority__feudal_obsolescence_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(magna_carta_constraint_authority__feudal_obsolescence_reading, suppression_requirement, 0.42).
narrative_ontology:constraint_metric(magna_carta_constraint_authority__feudal_obsolescence_reading, theater_ratio, 0.8).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(magna_carta_constraint_authority__feudal_obsolescence_reading, accessibility_collapse, 0.38).
narrative_ontology:constraint_metric(magna_carta_constraint_authority__feudal_obsolescence_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(magna_carta_constraint_authority__feudal_obsolescence_reading, piton).
narrative_ontology:human_readable(magna_carta_constraint_authority__feudal_obsolescence_reading, "Magna Carta as Feudal Compact: Atrophied Constitutional Restraint").
narrative_ontology:topic_domain(magna_carta_constraint_authority__feudal_obsolescence_reading, "legal/political/constitutional").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(magna_carta_constraint_authority__feudal_obsolescence_reading, '391a5370-80f1-44b1-b1bf-215f0bfe8863').
narrative_ontology:cs_kernel_codification('391a5370-80f1-44b1-b1bf-215f0bfe8863', fixed_text).
narrative_ontology:cs_authority_grounding('391a5370-80f1-44b1-b1bf-215f0bfe8863', lineage).
narrative_ontology:cs_interpretation_layer_present('391a5370-80f1-44b1-b1bf-215f0bfe8863').
narrative_ontology:cs_reading_relation('391a5370-80f1-44b1-b1bf-215f0bfe8863', magna_carta_constraint_authority__living_constitutionalism_reading, forecloses).
narrative_ontology:cs_reading_relation('391a5370-80f1-44b1-b1bf-215f0bfe8863', magna_carta_constraint_authority__parliamentary_sovereignty_reading, influences).
narrative_ontology:cs_axiom('391a5370-80f1-44b1-b1bf-215f0bfe8863', foundational, magna_carta_is_feudal_grievance_settlement).
narrative_ontology:cs_axiom_status(magna_carta_is_feudal_grievance_settlement, holdable).
narrative_ontology:cs_axiom_grounding('391a5370-80f1-44b1-b1bf-215f0bfe8863', magna_carta_is_feudal_grievance_settlement, empirically_contingent).
narrative_ontology:cs_axiom('391a5370-80f1-44b1-b1bf-215f0bfe8863', foundational, no_binding_authority_over_modern_sovereignty).
narrative_ontology:cs_axiom_status(no_binding_authority_over_modern_sovereignty, holdable).
narrative_ontology:cs_axiom_grounding('391a5370-80f1-44b1-b1bf-215f0bfe8863', no_binding_authority_over_modern_sovereignty, conventional).
narrative_ontology:cs_reference_frame('391a5370-80f1-44b1-b1bf-215f0bfe8863', feudal_baronial_compact).
narrative_ontology:cs_drift_state('391a5370-80f1-44b1-b1bf-215f0bfe8863', modern_sovereignty_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('391a5370-80f1-44b1-b1bf-215f0bfe8863', '').
narrative_ontology:cs_kernel_id(magna_carta_constraint_authority__feudal_obsolescence_reading, magna_carta_constraint_authority).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(magna_carta_constraint_authority__feudal_obsolescence_reading, crown_executive).
narrative_ontology:constraint_victim(magna_carta_constraint_authority__feudal_obsolescence_reading, popular_constitutionalists).
narrative_ontology:constraint_victim(magna_carta_constraint_authority__feudal_obsolescence_reading, juridical_restraint_advocates).
narrative_ontology:constraint_victim(magna_carta_constraint_authority__feudal_obsolescence_reading, due_process_claimants).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Holds and exercises governing discretion. Invokes the charter at state occasions and in constitutional rhetoric, but no operative decision is constrained by it: no court derives an executable limit from chapter 29, and Parliament may legislate over any surviving clause. The charter costs this seat nothing and lends its authority to what the seat already does.
narrative_ontology:constraint_stakeholder(magna_carta_constraint_authority__feudal_obsolescence_reading, crown_executive, beneficiary,
    institutional, generational, arbitrage, national).

% Holds the surviving 1297 clauses as ordinary statute and may amend or repeal them; most clauses were repealed long ago. Administers the charter's legal status and therefore controls whether any clause has operative force at all. Bears little of the cost of either keeping or removing it.
narrative_ontology:constraint_stakeholder(magna_carta_constraint_authority__feudal_obsolescence_reading, parliament, agenda_setter,
    institutional, generational, mobile, national).

% Interpret the charter when it is cited. Their practice treats it as a respected historical reference: quoted in rhetoric, rarely supporting a holding, never overriding statute. Their interpretive authority decides what the charter means in practice, and they are the gate through which claimants must pass.
narrative_ontology:constraint_stakeholder(magna_carta_constraint_authority__feudal_obsolescence_reading, appellate_courts, agenda_setter,
    institutional, generational, mobile, national).

% Treat chapters 29 and 40 as a live popular inheritance that binds government. They invest in charter-based advocacy and see their claims absorbed into ceremonial citation rather than relief. Their reliance is the cost they bear; the charter returns no operative protection in exchange.
narrative_ontology:constraint_stakeholder(magna_carta_constraint_authority__feudal_obsolescence_reading, popular_constitutionalists, payer,
    organized, biographical, constrained, national).

% Judges and lawyers who argue due process and legality from the charter's text. Their doctrinal effort is discounted by colleagues who treat the source as antiquarian, and the restraint they defend is delivered, when it is delivered, by statutory frameworks that Parliament can revise. They pay in professional effort and in the erosion of the interpretive resources they maintain.
narrative_ontology:constraint_stakeholder(magna_carta_constraint_authority__feudal_obsolescence_reading, juridical_restraint_advocates, payer,
    moderate, biographical, constrained, national).

% Detained or threatened persons who cite chapter 29 in court. The citation does not alter their treatment: the operative law is statutory and discretionary, and their liberty turns on decisions the charter does not reach. They bear the sharp end of the gap between the charter's promise and its enforcement.
narrative_ontology:constraint_stakeholder(magna_carta_constraint_authority__feudal_obsolescence_reading, due_process_claimants, payer,
    powerless, immediate, trapped, national).

% Reconstruct the 1215 to 1225 context from the engrossments, the reissues, and chancery rolls. They document the baronial grievances (taxation, disseisin, forest exactions, wardship) and are the external corroborators of the feudal reading. They neither pay nor collect under the charter's modern authority.
narrative_ontology:constraint_stakeholder(magna_carta_constraint_authority__feudal_obsolescence_reading, medieval_legal_historians, observer,
    analytical, generational, analytical, global).

% Subject to executive detention. The interpretive community that controls the charter's meaning does not extend its protections to them in practice, and they have no voice in how it is read. They would contest its scope if they were admitted to the conversation.
narrative_ontology:constraint_stakeholder(magna_carta_constraint_authority__feudal_obsolescence_reading, noncitizen_detainees, excluded,
    powerless, immediate, trapped, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(magna_carta_constraint_authority__feudal_obsolescence_reading, diffuse).
narrative_ontology:fixing_cost_class(magna_carta_constraint_authority__feudal_obsolescence_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Supplies a shared symbolic reference for lawful government and due process: courts, parliament, and citizens can point to one text as a common touchstone for claims about the limits of power, and ceremonial continuity marks constitutional transitions without requiring a new founding.
% TRANSFER_FUNCTION: Moves legitimacy and deference toward the governing institutions that invoke the charter, and moves the costs of disappointed reliance toward those who cite it: subjects, claimants, and jurists spend effort and expectation on a text that returns no operative protection, while the state receives the appearance of being constitutionally bounded without being bounded. No seat captures the wasted reliance as a rent; the benefit side is non-rival symbolic capital.
% ABSENT_VOICES: Those excluded from the 1215 compact itself (unfree tenants, women, the unpropertied) and their successors, plus non-citizens subject to detention: they would contest both the charter's original scope and its contemporary meaning, but they sit outside the interpretive community that decides what it means.
% DISAPPEARANCE_RATIONALE: Under this reading, repealing the surviving clauses would end a ceremony and remove a rhetorical anchor from due-process argument, but no sovereignty structure would rearrange: the operative limits are statutory and conventional. Popular constitutionalists and some courts hold otherwise, that a live restraint would be lost, and the parties dispute which is true.
% FOUNDING_PROBLEM: The 1215 baronial grievances against royal unilateralism within the feudal order: scutage and arbitrary tallage, imprisonment and disseisin without judgment, forest exactions, and the king's override of custom. The compact was struck among the already-privileged to bind the king's discretion on their own terms.
% FOUNDING_PROBLEM_CORROBORATION: Medieval historians working from the 1215 engrossment, the 1217 and 1225 reissues, and chancery rolls attest the feudal-grievance origin from outside the beneficiary set. The claim that the founding problem remains live is attested chiefly by popular constitutionalists and by courts that cite the charter rhetorically; under this reading, no source outside the symbolic interest attests an operative sovereignty-constraint problem.
narrative_ontology:disappearance_verdict(magna_carta_constraint_authority__feudal_obsolescence_reading, contested).
narrative_ontology:founding_problem_status(magna_carta_constraint_authority__feudal_obsolescence_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(magna_carta_constraint_authority__feudal_obsolescence_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(magna_carta_constraint_authority__feudal_obsolescence_reading, 'none', 1).
narrative_ontology:epsilon_provenance(magna_carta_constraint_authority__feudal_obsolescence_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(magna_carta_constraint_authority__feudal_obsolescence_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(magna_carta_constraint_authority__feudal_obsolescence_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(magna_carta_constraint_authority__feudal_obsolescence_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored as descriptively true of the charter's modern operation, independently of the claimed type. Theater ratio is high (0.80) because the visible activity around the charter is ceremony, citation, and commemoration rather than operative restraint. Extractiveness is moderate (0.55): the transfer is real but small per capita, borne by those who invest in the charter's promise (claimants, jurists, popular constitutionalists) and by the doctrinal resources diverted from enforceable remedies. Suppression is moderate (0.42), not from the charter itself but from the interpretive regime that controls its meaning: courts receive charter arguments as antiquarian, and the ceremonial framing delegitimizes serious invocation. Accessibility collapse is low-moderate (0.38) because alternatives (statute, human rights instruments, habeas, political organizing) remain available; resistance is moderate (0.45) from popular constitutionalists and restraint advocates. The claimed type is piton: the function has atrophied, the institution remains by inertia and theatrical maintenance, and no seat concentrates the extraction - the costs are a deadweight loss of reliance, not a transfer to a capturer. If the engine's structural computation reads the crown_executive beneficiary as concentrated capture, it will compute a snare-flavored seat; that divergence is exactly the measurement recorded in the piton_or_snare omega. Coordination type is identity_coordination: what the charter coordinates now is membership in a constitutional tradition and continuity across constitutional moments, and the reading's claim is precisely that identity coordination is all that remains.
 *
 * PERSPECTIVAL GAP:
 *   From the Crown's seat the charter is a benign inheritance that costs nothing and burnishes continuity. From the claimant's seat it is a promise that fails at the point of need: the citation does not alter detention. From the court's seat it is a respected but non-dispositive historical source whose meaning the court controls. From the historian's seat it is a 13th-century settlement whose modern meaning is an accretion. The same constraint, four relationships: near-beneficiary for the Crown, near-target for the claimant, mid for the court, analytical for the historian.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiary and victim declarations drive the derivation. crown_executive is declared beneficiary (symbolic subsidy, unconstrained discretion, arbitrage-grade ability to reinterpret), so it sits near the beneficiary end. popular_constitutionalists, juridical_restraint_advocates, and due_process_claimants are declared victims: they bear reliance costs, doctrinal costs, and liberty costs respectively, and their exit options range from constrained to trapped, which pushes them toward the target end (the claimant, trapped and powerless, sits nearest 1.0). parliament and appellate_courts are agenda setters, not beneficiaries: they administer the text and could change it, and their directionality sits near the middle. The historians are analytical. No overrides are authored: the derivation from roles and exit already captures the differentiation, and the institutional seats' residual ambiguity is recorded in commentary rather than patched with an override.
 *
 * MANDATROPHY ANALYSIS:
 *   The charter's mandate has outlived its function under this reading: the problem it was built for (binding a 13th-century king within the feudal order) is gone, while the arrangement persists as ceremony. The R5 interview is answered with status contested and disappearance contested: the parties dispute both whether the founding problem is live and what disappearance would change. That combination deliberately avoids the dead/world_rearranges mismatch that flags a zombie institution, because under this reading the persistence is inertia rather than capture, and the disagreement about its liveness is genuine. Claiming piton rather than rope prevents mislabeling ceremonial coordination as real restraint; claiming piton rather than snare prevents mislabeling inertia as extraction for a capturer. The snare alternative is preserved as an omega rather than suppressed.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where does the disagreement among the readings of the Magna Carta kernel actually sit: in the 1215 historical facts, in the legal effect of the surviving text, or in the normative authority the charter is taken to carry?',
    'Separate the three questions: history is settled from chancery records and engrossments; legal effect is settled from case law and the statute book; normative authority is settled by argument. This reading concedes the text is cited but denies it binds, locating the disagreement in the third question.',
    'If the disagreement is normative, the sibling readings are not refuted by historical evidence; they are different commitments about what the charter''s survival means, and the kernel family should be read as parallel constraints rather than a sequence of corrections.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Location of the kernel disagreement across readings').

omega_variable(
    piton_or_snare,
    'Is the ceremonial authority of the charter an atrophied institution with diffuse, uncaptured benefit (piton), or does the obsolescence story actively extract for a concentrated beneficiary, chiefly executive discretion (snare)?',
    'Check whether any seat''s benefit tracks the charter''s authority: if executive discretion measurably depends on the charter''s legitimating effect (for example, where repeal would constrain conduct), the snare read wins; if repeal would change only ceremony, the piton read wins.',
    'Resolution moves the claimed type between piton and snare and moves gain_flow between ''diffuse'' and a named seat; it does not change the victim set.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(piton_or_snare, conceptual, 'Piton inertia versus snare capture for the charter''s symbolic authority').

omega_variable(
    charter_dependence_measurement,
    'What observable decides whether the charter binds: frequency of citation, dependence of a holding on a charter clause, or Parliament''s power to repeal the surviving clauses?',
    'Code a century of citations by type (rhetorical cite, supporting cite, dispositive reliance) and compare against the statute book''s surviving clauses; a citation-heavy but holding-light record supports this reading.',
    'If any holdings are dispositive on charter clauses, extractiveness falls and the constraint moves toward rope for the claimant seats; if none are, this reading is corroborated.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(charter_dependence_measurement, empirical, 'Which observable establishes the charter''s bindingness').

omega_variable(
    reliance_cost_measurement,
    'What do charter-citing claimants actually lose when the charter fails to protect them?',
    'Track charter-based detention and property challenges: compare outcomes for claimants who cite the charter against the operative statutory route they could have used, including time and cost.',
    'If reliance costs are near zero because the statutory route is equivalent, extractiveness falls; if the charter citation displaces better remedies, extractiveness rises.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(reliance_cost_measurement, empirical, 'Measured cost of reliance on the charter''s promise').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(magna_carta_constraint_authority__feudal_obsolescence_reading, 0, 800).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(magn_tr_t0, magna_carta_constraint_authority__feudal_obsolescence_reading, theater_ratio, 0, 0.1).
narrative_ontology:measurement(magn_tr_t160, magna_carta_constraint_authority__feudal_obsolescence_reading, theater_ratio, 160, 0.22).
narrative_ontology:measurement(magn_tr_t320, magna_carta_constraint_authority__feudal_obsolescence_reading, theater_ratio, 320, 0.38).
narrative_ontology:measurement(magn_tr_t480, magna_carta_constraint_authority__feudal_obsolescence_reading, theater_ratio, 480, 0.55).
narrative_ontology:measurement(magn_tr_t640, magna_carta_constraint_authority__feudal_obsolescence_reading, theater_ratio, 640, 0.7).
narrative_ontology:measurement(magn_tr_t800, magna_carta_constraint_authority__feudal_obsolescence_reading, theater_ratio, 800, 0.8).

% Extraction over time
narrative_ontology:measurement(magn_be_t0, magna_carta_constraint_authority__feudal_obsolescence_reading, base_extractiveness, 0, 0.2).
narrative_ontology:measurement(magn_be_t160, magna_carta_constraint_authority__feudal_obsolescence_reading, base_extractiveness, 160, 0.28).
narrative_ontology:measurement(magn_be_t320, magna_carta_constraint_authority__feudal_obsolescence_reading, base_extractiveness, 320, 0.38).
narrative_ontology:measurement(magn_be_t480, magna_carta_constraint_authority__feudal_obsolescence_reading, base_extractiveness, 480, 0.45).
narrative_ontology:measurement(magn_be_t640, magna_carta_constraint_authority__feudal_obsolescence_reading, base_extractiveness, 640, 0.51).
narrative_ontology:measurement(magn_be_t800, magna_carta_constraint_authority__feudal_obsolescence_reading, base_extractiveness, 800, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(magn_su_t0, magna_carta_constraint_authority__feudal_obsolescence_reading, suppression_requirement, 0, 0.1).
narrative_ontology:measurement(magn_su_t160, magna_carta_constraint_authority__feudal_obsolescence_reading, suppression_requirement, 160, 0.16).
narrative_ontology:measurement(magn_su_t320, magna_carta_constraint_authority__feudal_obsolescence_reading, suppression_requirement, 320, 0.24).
narrative_ontology:measurement(magn_su_t480, magna_carta_constraint_authority__feudal_obsolescence_reading, suppression_requirement, 480, 0.31).
narrative_ontology:measurement(magn_su_t640, magna_carta_constraint_authority__feudal_obsolescence_reading, suppression_requirement, 640, 0.37).
narrative_ontology:measurement(magn_su_t800, magna_carta_constraint_authority__feudal_obsolescence_reading, suppression_requirement, 800, 0.42).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(magna_carta_constraint_authority__feudal_obsolescence_reading, identity_coordination).
narrative_ontology:affects_constraint(magna_carta_constraint_authority__feudal_obsolescence_reading, magna_carta_constraint_authority__living_constitutionalism_reading).
narrative_ontology:affects_constraint(magna_carta_constraint_authority__feudal_obsolescence_reading, magna_carta_constraint_authority__parliamentary_sovereignty_reading).

% DUAL FORMULATION NOTE:
% Constraint family decomposition of the Magna Carta kernel: this story (feudal_obsolescence_reading) holds the charter to be a feudal compact with no binding authority over modern sovereignty; the living_constitutionalism_reading holds inherited due process binds through precedent and evolutionary interpretation; the parliamentary_sovereignty_reading holds the restraints survive only as statute, revisable by Parliament. The three have distinct epsilon values over the same standing arrangement and are linked here rather than merged into one story.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
