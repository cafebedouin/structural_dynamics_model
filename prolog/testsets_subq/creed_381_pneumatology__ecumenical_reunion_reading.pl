% ============================================================================
% CONSTRAINT STORY: creed_381_pneumatology__ecumenical_reunion_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_creed_381_pneumatology__ecumenical_reunion_reading, []).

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
    narrative_ontology:suppression_profile/2,
    narrative_ontology:coordination_type/2,
    constraint_indexing:constraint_classification/3,
    narrative_ontology:constraint_stakeholder/7,
    narrative_ontology:disappearance_verdict/2,
    narrative_ontology:founding_problem_status/2,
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
 *   constraint_id: creed_381_pneumatology__ecumenical_reunion_reading
 *   human_readable: Bilateral Recognition of Regional Pneumatological Formulae (Ecumenical Reunion Reading)
 *   domain: historical_theology/ecclesiastical_authority/commitment_systems
 *
 * SUMMARY:
 *   The 381 creed confesses that the Spirit proceeds from the Father; the
 *   Latin West later interpolated the Filioque, and the East has treated that
 *   interpolation as a canonical and doctrinal breach. This story is one
 *   reading of the creed_381_pneumatology kernel: the
 *   ecumenical_reunion_reading. It holds that the Filioque and the Byzantine
 *   mono-procession can both be legitimate regional theological expressions
 *   within a single communion, and that the authority to settle the question
 *   belongs to bilateral recognition rather than to unilateral imposition by
 *   either side. The reading is a commitment-system constraint: the kernel is
 *   a fixed text, the interpreting authority is the lived practice of the
 *   churches in dialogue, and the framework is transitional by design, its
 *   sunset being the restored communion it exists to enable. Its
 *   extractiveness is low because it transfers recognition rather than rents;
 *   its suppression is low because participation is voluntary; its theater
 *   ratio is moderate and rising because the volume of agreed statements has
 *   outrun the communion they describe. Sibling readings of the same kernel
 *   are the filioque_reading and the monoprocession_reading, which are
 *   separate constraints with their own epsilon values.
 *
 * KEY AGENTS:
 *   - bilateral_ecclesial_magisteria: agenda setter (institutional/constrained) - convenes the dialogue and authorizes agreed statements
 *   - ecumenical_reunion_advocates: beneficiary (organized/constrained) - the theologians and leaders whose work the framework validates
 *   - doctrinal_maximalists: payer (organized/identity_locked) - those whose exclusive claims the framework reclassifies as regional options
 *   - lay_faithful_in_mixed_communities: payer (powerless/constrained) - those who live with the practical ambiguity of the agreements
 *   - oriental_orthodox_churches: excluded (organized/constrained) - outside the bilateral table but affected by any 381 settlement
 *   - ecumenical_historians: analytical observer (analytical/analytical) - reconstruct the documentary record every other seat cites
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(creed_381_pneumatology__ecumenical_reunion_reading, 0.22).
domain_priors:suppression_score(creed_381_pneumatology__ecumenical_reunion_reading, 0.12).
domain_priors:theater_ratio(creed_381_pneumatology__ecumenical_reunion_reading, 0.35).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(creed_381_pneumatology__ecumenical_reunion_reading, extractiveness, 0.22).
narrative_ontology:constraint_metric(creed_381_pneumatology__ecumenical_reunion_reading, suppression_requirement, 0.12).
narrative_ontology:constraint_metric(creed_381_pneumatology__ecumenical_reunion_reading, theater_ratio, 0.35).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(creed_381_pneumatology__ecumenical_reunion_reading, accessibility_collapse, 0.3).
narrative_ontology:constraint_metric(creed_381_pneumatology__ecumenical_reunion_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(creed_381_pneumatology__ecumenical_reunion_reading, scaffold).
narrative_ontology:human_readable(creed_381_pneumatology__ecumenical_reunion_reading, "Bilateral Recognition of Regional Pneumatological Formulae (Ecumenical Reunion Reading)").
narrative_ontology:topic_domain(creed_381_pneumatology__ecumenical_reunion_reading, "historical_theology/ecclesiastical_authority/commitment_systems").

narrative_ontology:has_sunset_clause(creed_381_pneumatology__ecumenical_reunion_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(creed_381_pneumatology__ecumenical_reunion_reading, '061272b2-bb9a-4b83-be82-a6071f3bc3b8').
narrative_ontology:cs_kernel_codification('061272b2-bb9a-4b83-be82-a6071f3bc3b8', fixed_text).
narrative_ontology:cs_authority_grounding('061272b2-bb9a-4b83-be82-a6071f3bc3b8', practice).
narrative_ontology:cs_interpretation_layer_present('061272b2-bb9a-4b83-be82-a6071f3bc3b8').
narrative_ontology:cs_reading_relation('061272b2-bb9a-4b83-be82-a6071f3bc3b8', creed_381_pneumatology__filioque_reading, influences).
narrative_ontology:cs_reading_relation('061272b2-bb9a-4b83-be82-a6071f3bc3b8', creed_381_pneumatology__monoprocession_reading, influences).
narrative_ontology:cs_axiom('061272b2-bb9a-4b83-be82-a6071f3bc3b8', foundational, bilateral_recognition_grounds_doctrinal_authority).
narrative_ontology:cs_axiom_status(bilateral_recognition_grounds_doctrinal_authority, holdable).
narrative_ontology:cs_axiom_grounding('061272b2-bb9a-4b83-be82-a6071f3bc3b8', bilateral_recognition_grounds_doctrinal_authority, conventional).
narrative_ontology:cs_axiom('061272b2-bb9a-4b83-be82-a6071f3bc3b8', foundational, regional_pneumatological_expressions_are_legitimate).
narrative_ontology:cs_axiom_status(regional_pneumatological_expressions_are_legitimate, holdable).
narrative_ontology:cs_axiom_grounding('061272b2-bb9a-4b83-be82-a6071f3bc3b8', regional_pneumatological_expressions_are_legitimate, theological).
narrative_ontology:cs_axiom('061272b2-bb9a-4b83-be82-a6071f3bc3b8', secondary, uniform_formula_required_for_communion).
narrative_ontology:cs_axiom_status(uniform_formula_required_for_communion, overridden).
narrative_ontology:cs_axiom_grounding('061272b2-bb9a-4b83-be82-a6071f3bc3b8', uniform_formula_required_for_communion, conventional).
narrative_ontology:cs_reference_frame('061272b2-bb9a-4b83-be82-a6071f3bc3b8', communion_in_legitimate_diversity).
narrative_ontology:cs_drift_state('061272b2-bb9a-4b83-be82-a6071f3bc3b8', contemporary_ecumenical_era, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('061272b2-bb9a-4b83-be82-a6071f3bc3b8', '').
narrative_ontology:cs_kernel_id(creed_381_pneumatology__ecumenical_reunion_reading, creed_381_pneumatology).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(creed_381_pneumatology__ecumenical_reunion_reading, ecumenical_reunion_advocates).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(creed_381_pneumatology__ecumenical_reunion_reading, doctrinal_maximalists).
narrative_ontology:constraint_victim(creed_381_pneumatology__ecumenical_reunion_reading, lay_faithful_in_mixed_communities).
narrative_ontology:constraint_vindicates(creed_381_pneumatology__ecumenical_reunion_reading, bilateral_recognition_over_unilateral_imposition).
narrative_ontology:constraint_vindicates(creed_381_pneumatology__ecumenical_reunion_reading, legitimate_regional_theological_pluralism).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% The Roman dicastery for Christian unity and the Ecumenical Patriarchate's synodal offices convene the dialogue, authorize the agreed statements, and decide what may be put before the churches. They manage a process they did not invent and cannot complete alone: each side must keep its own traditionalists on board while offering the other enough recognition to make communion plausible. Withdrawal is formally possible but would forfeit six decades of accumulated ecumenical capital.
narrative_ontology:constraint_stakeholder(creed_381_pneumatology__ecumenical_reunion_reading, bilateral_ecclesial_magisteria, agenda_setter,
    institutional, generational, constrained, global).

% Theologians, commission members, and church leaders who argue for mutual recognition. Every agreement that treats the other tradition as legitimate validates their work, funds their commissions, and secures them a standing role in a future reunited church. Their influence depends on magisterial sponsorship; they have no authority to enact what they propose, and a change of bishop can end their mandate.
narrative_ontology:constraint_stakeholder(creed_381_pneumatology__ecumenical_reunion_reading, ecumenical_reunion_advocates, beneficiary,
    organized, generational, constrained, global).

% Traditionalist theologians, clergy, and faithful on both sides who hold that the other formula is not a legitimate expression but a doctrinal error. The pluralist arrangement reclassifies their exclusive claim as one regional option among others, which they experience as a relativization of the faith rather than a reconciliation. Leaving is not available to them in any ordinary sense: the commitment the arrangement reclassifies is what constitutes their identity, and to abandon it would be to abandon the confession that defines them.
narrative_ontology:constraint_stakeholder(creed_381_pneumatology__ecumenical_reunion_reading, doctrinal_maximalists, payer,
    organized, generational, identity_locked, global).

% Laypeople, especially in diaspora and mixed-marriage communities, who live with the practical consequences: divergent liturgical customs, uncertain sacramental discipline, and instructions that change before they are understood. They carry the cost of ambiguity without being party to the negotiations; their choice is to remain in a parish whose practice may shift, or to move to one that will not.
narrative_ontology:constraint_stakeholder(creed_381_pneumatology__ecumenical_reunion_reading, lay_faithful_in_mixed_communities, payer,
    powerless, biographical, constrained, local).

% The non-Chalcedonian churches, which are not party to a bilateral East-West settlement over the 381 creed. They hold their own Trinitarian formulations and would object that a two-party agreement speaks for a communion that never accepted Chalcedon. They are in dialogue with both parties but outside this table.
narrative_ontology:constraint_stakeholder(creed_381_pneumatology__ecumenical_reunion_reading, oriental_orthodox_churches, excluded,
    organized, generational, constrained, global).

% Historians of dogma and canonists who reconstruct how the Filioque entered the creed, how the East received it, and what each formulation meant in its own context. They have no stake in the outcome, but they supply the documentary evidence that either vindicates or undermines the pluralist reading, and every other seat cites them.
narrative_ontology:constraint_stakeholder(creed_381_pneumatology__ecumenical_reunion_reading, ecumenical_historians, observer,
    analytical, civilizational, analytical, universal).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared rule for eucharistic communion between two communions that have used divergent pneumatological formulae for a millennium: each church keeps its received formula while recognizing the other's as a legitimate expression of the same faith, so that altar fellowship does not require either side to surrender its tradition first.
% TRANSFER_FUNCTION: Moves doctrinal jurisdiction and legitimacy: from a single adjudicating see, or a single confessional standard, to a bilateral recognition process jointly administered by the two communions. It also moves the burden of proof from the adherents of the non-standard formula to the party seeking to impose a formula universally.
% ABSENT_VOICES: The Oriental Orthodox churches stand outside a bilateral East-West settlement and would have their own pneumatology neither represented nor consulted; traditionalist clergy and faithful on both sides reject the pluralist premise but are represented only as objectors, not as negotiating parties; the lay faithful of mixed diaspora communities are not at the table at all.
% DISAPPEARANCE_RATIONALE: If the bilateral-recognition framework vanished overnight, the communions would revert to unilateral formula imposition and broken communion: the Filioque would again function as a test of orthodoxy in the West and the 381 text as a test of orthodoxy in the East, and the dialogue apparatus, the mutual sacramental concessions, and the institutional relationships built on the framework would collapse back into the pre-1965 separation.
% FOUNDING_PROBLEM: Unilateral creedal amendment and counter-accusations of heresy produced mutual anathemas and a thousand-year breach of communion: the West interpolated the Filioque into a creed the East treats as inviolable conciliar text, and each side read the other's formula as a denial of the Trinity's order. The framework was built to restore communion without requiring either communion to abandon its received theology.
% FOUNDING_PROBLEM_CORROBORATION: Attested outside the beneficiary set by the documentary record of both communions: the Aachen insertion of the Filioque (809) and Rome's later adoption, the 1054 mutual excommunications, Vatican II's Unitatis Redintegratio, the 1965 lifting of the anathemas, and the 1995 Common Declaration of John Paul II and Bartholomew I. The Oriental Orthodox observers attest a different founding problem, the Chalcedonian division, that this bilateral process does not address. The ecumenical advocates' own account is not counted as corroboration.
narrative_ontology:disappearance_verdict(creed_381_pneumatology__ecumenical_reunion_reading, world_rearranges).
narrative_ontology:founding_problem_status(creed_381_pneumatology__ecumenical_reunion_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(creed_381_pneumatology__ecumenical_reunion_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(creed_381_pneumatology__ecumenical_reunion_reading, 'none', 1).
narrative_ontology:epsilon_provenance(creed_381_pneumatology__ecumenical_reunion_reading, 0.22, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(creed_381_pneumatology__ecumenical_reunion_reading_tests).
:- end_tests(creed_381_pneumatology__ecumenical_reunion_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.22: the framework's transfers are jurisdictional and recognitive rather than material, and the extraction that exists is the shift of doctrinal agenda-setting from local and confessional bodies to bilateral commissions, plus the cost imposed on those whose exclusive claims are reclassified. Suppression is 0.12: there is no coercive enforcement, communion is voluntary, and no one is compelled to accept the agreement. Theater ratio is 0.35: a substantial share of the activity is document production and symbolic gesture, and the ratio rises across the interval as agreed statements accumulate faster than sacramental communion. Accessibility collapse is 0.30: the alternatives (continued separation, unilateral formula imposition, or a unilateral settlement) remain available and are actively advocated. Resistance is 0.45: maximalists on both sides resist the pluralist premise, and some jurisdictions refuse the agreed statements. The measurement series share one time grid (0, 12, 24, 36, 48, 60, modeling 1965-2025) so every tracked metric is authored at every examined point; the final values match the base properties.
 *
 * PERSPECTIVAL GAP:
 *   From the magisterial seat the framework is fiduciary coordination: a process that keeps two communions talking and administers recognition. From the advocates' seat it is the vindication of a vocation. From the maximalists' seat the same structure is a relativization of the deposit of faith, and the reciprocity that looks like fairness from above looks like betrayal from within. From the lay seat in mixed communities it is a distant clerical negotiation whose outputs arrive as changed instructions. The engine computes each seat from the structural data; this story does not assign perceptions.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: the ecumenical advocates, who gain standing and validation from each act of mutual recognition. Payers: the doctrinal maximalists, whose identity is bound to the exclusive claim the framework reclassifies (identity_locked exit), and the lay faithful in mixed communities, who bear the practical costs of ambiguity with no negotiating power. No victim groups are declared: the framework's transfers are recognition and jurisdiction rather than rents, and the payers' costs are diffuse coordination costs rather than a systematic transfer from a captured group. The payer-or-victim status of the maximalists is carried as an open omega rather than settled here. The magisteria sit between: they administer the process and gain agenda-setting authority, but they are constrained by their own constituencies and can lose legitimacy by moving too fast or too slow. The receipt surface is not authored: no seat demonstrably captures the framework's gains, and asserting either a capturer or a diffuse receipt would overstate what the story establishes.
 *
 * MANDATROPHY ANALYSIS:
 *   The framework's mandate is the restoration of communion, and it has not been achieved. The classification therefore has to distinguish a transitional coordination still doing work from a self-perpetuating dialogue apparatus. The coordination function is real: mutual recognition, sacramental concessions, and documentary convergence on the meaning of the procession. But the theater ratio rises across the interval and the founding problem is still live, so the arrangement cannot yet be read as a mandate outliving its function. If the founding problem were declared dead while the parties still insisted on the framework's necessity, that combination would be the capture signature; the R5 interview records the founding problem as live and corroborated from outside the beneficiary set.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_status,
    'This constraint is one reading of the creed_381_pneumatology kernel (the ecumenical_reunion_reading). What would the sibling readings change structurally, and where is the disagreement located?',
    'Compare against the sibling constraints creed_381_pneumatology__filioque_reading and creed_381_pneumatology__monoprocession_reading: the same kernel text is read with different beneficiary sets, different authority groundings, and different pressure on the other communion''s formula.',
    'If the kernel is better read through a sibling, this reading''s low extractiveness and its beneficiary set (ecumenical advocates) would shift toward magisterial authority concentration (filioque_reading) or toward treating the Western formula as a canonical breach requiring removal (monoprocession_reading).',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_status, conceptual, 'Committer structure: one reading of the 381 pneumatology kernel among three, differing in beneficiaries, authority grounding, and pressure on the other formula.').

omega_variable(
    pluralism_vs_indifferentism,
    'Does recognizing both formulae as legitimate regional expressions preserve the doctrinal content of the creed, or does it empty the claim of content?',
    'An agreed hermeneutic of dogmatic formulation (the distinction between the meaning of a dogma and its linguistic expression), tested by whether the churches can state the same faith in each formula in a shared act.',
    'If the formulae cannot be shown to converge in meaning, the framework''s extractiveness rises: it would be trading truth for peace, and the payers'' costs would be better read as a transfer from the maximalists to the advocates than as coordination.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(pluralism_vs_indifferentism, conceptual, 'Whether mutual recognition is genuine interpretation or capitulation to ambiguity.').

omega_variable(
    reception_by_the_faithful,
    'Will the faithful of both communions receive a bilateral agreement that treats the other formula as legitimate?',
    'Synodal and parish reception processes; observation of whether the agreed statements are taught, ignored, or contested in catechesis and liturgy.',
    'Non-reception would leave the framework as a magisterial agreement without ecclesial body, raising the theater ratio toward the performative and reducing the coordination benefit to the elite level.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(reception_by_the_faithful, empirical, 'Whether the reunion framework is received by the churches or remains an elite agreement.').

omega_variable(
    payer_or_victim_status,
    'Are the doctrinal maximalists bearing a diffuse coordination cost, or are they targets of the framework''s transfer of doctrinal jurisdiction?',
    'Track whether the framework becomes binding (a magisterial agreement with canonical consequences) or remains advisory; if binding, the maximalists'' cost becomes a transfer with identifiable beneficiaries.',
    'If it is a transfer, the constraint acquires a declared victim set and a more asymmetric structure; if it is coordination, it remains a transitional framework with diffuse payers.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(payer_or_victim_status, empirical, 'Whether the payers'' costs are coordination costs or extraction.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(creed_381_pneumatology__ecumenical_reunion_reading, 0, 60).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(cree_tr_t0, creed_381_pneumatology__ecumenical_reunion_reading, theater_ratio, 0, 0.12).
narrative_ontology:measurement(cree_tr_t12, creed_381_pneumatology__ecumenical_reunion_reading, theater_ratio, 12, 0.16).
narrative_ontology:measurement(cree_tr_t24, creed_381_pneumatology__ecumenical_reunion_reading, theater_ratio, 24, 0.22).
narrative_ontology:measurement(cree_tr_t36, creed_381_pneumatology__ecumenical_reunion_reading, theater_ratio, 36, 0.27).
narrative_ontology:measurement(cree_tr_t48, creed_381_pneumatology__ecumenical_reunion_reading, theater_ratio, 48, 0.31).
narrative_ontology:measurement(cree_tr_t60, creed_381_pneumatology__ecumenical_reunion_reading, theater_ratio, 60, 0.35).

% Extraction over time
narrative_ontology:measurement(cree_be_t0, creed_381_pneumatology__ecumenical_reunion_reading, base_extractiveness, 0, 0.1).
narrative_ontology:measurement(cree_be_t12, creed_381_pneumatology__ecumenical_reunion_reading, base_extractiveness, 12, 0.13).
narrative_ontology:measurement(cree_be_t24, creed_381_pneumatology__ecumenical_reunion_reading, base_extractiveness, 24, 0.16).
narrative_ontology:measurement(cree_be_t36, creed_381_pneumatology__ecumenical_reunion_reading, base_extractiveness, 36, 0.18).
narrative_ontology:measurement(cree_be_t48, creed_381_pneumatology__ecumenical_reunion_reading, base_extractiveness, 48, 0.2).
narrative_ontology:measurement(cree_be_t60, creed_381_pneumatology__ecumenical_reunion_reading, base_extractiveness, 60, 0.22).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(creed_381_pneumatology__ecumenical_reunion_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(creed_381_pneumatology__ecumenical_reunion_reading, identity_coordination).
narrative_ontology:affects_constraint(creed_381_pneumatology__ecumenical_reunion_reading, creed_381_pneumatology__filioque_reading).
narrative_ontology:affects_constraint(creed_381_pneumatology__ecumenical_reunion_reading, creed_381_pneumatology__monoprocession_reading).

% DUAL FORMULATION NOTE:
% One constraint family over the creed_381_pneumatology kernel: the filioque_reading and monoprocession_reading each treat one formula as normative for the whole church, so each carries the burden of imposing a formula on the other's adherents; this ecumenical_reunion_reading instead treats both as legitimate regional expressions and grounds authority in bilateral recognition, which is why its extractiveness is low and its coordination function is mutual recognition rather than conformity.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
