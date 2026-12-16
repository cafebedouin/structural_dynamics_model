% ============================================================================
% CONSTRAINT STORY: creed_381_pneumatology__monoprocession_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_creed_381_pneumatology__monoprocession_reading, []).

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
    constraint_indexing:directionality_override/3,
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
 *   constraint_id: creed_381_pneumatology__monoprocession_reading
 *   human_readable: Monoprocession Inviolability of the 381 Creed
 *   domain: historical_theology/ecclesiastical_authority/commitment_systems
 *
 * SUMMARY:
 *   The 381 Creed is the Church's received Trinitarian grammar, and the norm
 *   that it may not be altered without ecumenical consent is the procedure
 *   that protects it. This story follows the monoprocession reading of that
 *   kernel: the Spirit proceeds from the Father alone, the creed is
 *   inviolable without an ecumenical council, and the unilateral Western
 *   addition of the Filioque constitutes breach. The arrangement is
 *   maintained by the Eastern autocephalous churches, whose legitimacy rests
 *   on custody of the undivided creed and whose polity is preserved by the
 *   rule that no single see may legislate for all. It is not free: the norm
 *   fixes the boundary of communion for a millennium, and the costs of that
 *   boundary fall on the communities that live across it. Metrics are
 *   authored as descriptively true of the standing arrangement; the claimed
 *   type is what I believe structurally true of it, authored independently of
 *   what the metrics compute.
 *
 * KEY AGENTS:
 *   - eastern_autocephalous_churches: primary beneficiary (organized/constrained) â collect legitimacy from custody of the creed and from the conciliar polity the norm protects
 *   - papal_magisterium: the see the norm aims to bind and the seat that routes around it (institutional/arbitrage) â holds the Filioque as dogma and can act without the East's consent
 *   - eastern_catholic_churches: boundary community (moderate/constrained) â bear costs from both sides' boundary maintenance
 *   - florentine_unionist_clergy: historical payer (moderate/trapped) â signed the union and were repudiated
 *   - ecumenical_dialogue_commission: analytical observer (analytical/analytical) â studies the dispute without canonical authority
 *   - lay_faithful_of_both_communions: excluded (powerless/constrained) â bear the division without a seat at the councils that define it
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(creed_381_pneumatology__monoprocession_reading, 0.7).
domain_priors:suppression_score(creed_381_pneumatology__monoprocession_reading, 0.52).
domain_priors:theater_ratio(creed_381_pneumatology__monoprocession_reading, 0.35).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(creed_381_pneumatology__monoprocession_reading, extractiveness, 0.7).
narrative_ontology:constraint_metric(creed_381_pneumatology__monoprocession_reading, suppression_requirement, 0.52).
narrative_ontology:constraint_metric(creed_381_pneumatology__monoprocession_reading, theater_ratio, 0.35).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(creed_381_pneumatology__monoprocession_reading, accessibility_collapse, 0.48).
narrative_ontology:constraint_metric(creed_381_pneumatology__monoprocession_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(creed_381_pneumatology__monoprocession_reading, tangled_rope).
narrative_ontology:human_readable(creed_381_pneumatology__monoprocession_reading, "Monoprocession Inviolability of the 381 Creed").
narrative_ontology:topic_domain(creed_381_pneumatology__monoprocession_reading, "historical_theology/ecclesiastical_authority/commitment_systems").

domain_priors:requires_active_enforcement(creed_381_pneumatology__monoprocession_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(creed_381_pneumatology__monoprocession_reading, '91d834f6-a1bd-470f-a5a1-ba23d0d53f4b').
narrative_ontology:cs_kernel_codification('91d834f6-a1bd-470f-a5a1-ba23d0d53f4b', fixed_text).
narrative_ontology:cs_authority_grounding('91d834f6-a1bd-470f-a5a1-ba23d0d53f4b', lineage).
narrative_ontology:cs_interpretation_layer_present('91d834f6-a1bd-470f-a5a1-ba23d0d53f4b').
narrative_ontology:cs_reading_relation('91d834f6-a1bd-470f-a5a1-ba23d0d53f4b', creed_381_pneumatology__filioque_reading, forecloses).
narrative_ontology:cs_reading_relation('91d834f6-a1bd-470f-a5a1-ba23d0d53f4b', creed_381_pneumatology__ecumenical_reunion_reading, influences).
narrative_ontology:cs_axiom('91d834f6-a1bd-470f-a5a1-ba23d0d53f4b', foundational, spiration_from_father_alone).
narrative_ontology:cs_axiom_status(spiration_from_father_alone, holdable).
narrative_ontology:cs_axiom_grounding('91d834f6-a1bd-470f-a5a1-ba23d0d53f4b', spiration_from_father_alone, theological).
narrative_ontology:cs_axiom('91d834f6-a1bd-470f-a5a1-ba23d0d53f4b', foundational, creed_revision_requires_ecumenical_consent).
narrative_ontology:cs_axiom_status(creed_revision_requires_ecumenical_consent, holdable).
narrative_ontology:cs_axiom_grounding('91d834f6-a1bd-470f-a5a1-ba23d0d53f4b', creed_revision_requires_ecumenical_consent, conventional).
narrative_ontology:cs_reference_frame('91d834f6-a1bd-470f-a5a1-ba23d0d53f4b', nicene_constantinopolitan_settlement).
narrative_ontology:cs_drift_state('91d834f6-a1bd-470f-a5a1-ba23d0d53f4b', post_filioque_reception, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('91d834f6-a1bd-470f-a5a1-ba23d0d53f4b', '').
narrative_ontology:cs_kernel_id(creed_381_pneumatology__monoprocession_reading, creed_381_pneumatology).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(creed_381_pneumatology__monoprocession_reading, eastern_autocephalous_churches).
narrative_ontology:constraint_victim(creed_381_pneumatology__monoprocession_reading, eastern_catholic_churches).
narrative_ontology:constraint_victim(creed_381_pneumatology__monoprocession_reading, florentine_unionist_clergy).
narrative_ontology:constraint_vindicates(creed_381_pneumatology__monoprocession_reading, conciliar_reception_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Recite the 381 creed without the Filioque and hold that only an ecumenical council may alter it. Custody of the undivided creed grounds their jurisdictional independence and their standing to speak for the Church, so accepting the Western form would mean accepting a see outside their communion as a legitimate legislator. Their exit is constrained: any one of them could enter communion with Rome, but only at the price of the legitimacy that constitutes it as autocephalous, and any concession would split them internally.
narrative_ontology:constraint_stakeholder(creed_381_pneumatology__monoprocession_reading, eastern_autocephalous_churches, beneficiary,
    organized, generational, constrained, continental).

% Teaches and legislates in the Latin communion, where the Filioque is dogma and has been recited in the creed for a millennium. It treats the Eastern norm as an obstacle to unity rather than as a binding limit on itself, and it can act without the East's consent by appealing to its own authority to clarify doctrine. Its exit is effectively arbitrage: it routes around the requirement of ecumenical consent by holding a different account of where that authority sits, and it has done so.
narrative_ontology:constraint_stakeholder(creed_381_pneumatology__monoprocession_reading, papal_magisterium, agenda_setter,
    institutional, civilizational, arbitrage, global).

% Use an Eastern liturgy and theology while in communion with Rome. They live inside both boundary claims: the Orthodox synods treat their communion as a departure, while the Latin church treats their tradition as an acceptable expression. They carry the everyday cost of the norm's boundary maintenance as suspicion from both sides, and their exit is constrained because leaving either communion would mean abandoning part of their own tradition.
narrative_ontology:constraint_stakeholder(creed_381_pneumatology__monoprocession_reading, eastern_catholic_churches, payer,
    moderate, biographical, constrained, regional).

% The bishops and theologians who signed the union of Florence in 1439 and returned to a capital that repudiated it. They accepted the Latin formulation under imperial pressure, were then treated as traitors by their own church, and were treated by the Latin side as having conceded. Their exit was trapped: they could not make the union stick at home and could not restore the pre-union status.
narrative_ontology:constraint_stakeholder(creed_381_pneumatology__monoprocession_reading, florentine_unionist_clergy, payer,
    moderate, biographical, trapped, regional).

% Bilateral theological commissions examine the Filioque's history and its possible reconciliation. They hold no canonical authority: their work becomes real only if the sees receive it. They observe the structure from a seat with no stake in the outcome, and their exit is analytical because they can propose but never decide.
narrative_ontology:constraint_stakeholder(creed_381_pneumatology__monoprocession_reading, ecumenical_dialogue_commission, observer,
    analytical, generational, analytical, global).

% Recite the creed in one form or the other and bear the practical costs of the division: no intercommunion, competing sacraments, and a religious identity inherited from a dispute they did not set. They have no seat in the synods or councils that define the norm, and their exit is constrained because changing confession would cost them family and community.
narrative_ontology:constraint_stakeholder(creed_381_pneumatology__monoprocession_reading, lay_faithful_of_both_communions, excluded,
    powerless, biographical, constrained, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(creed_381_pneumatology__monoprocession_reading, eastern_autocephalous_churches).
narrative_ontology:fixing_cost_class(creed_381_pneumatology__monoprocession_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a single, stable Trinitarian formula and a procedure for revising it (ecumenical consent) across many autocephalous sees with no central legislature, so that communion tracks a shared confession rather than the will of the strongest see.
% TRANSFER_FUNCTION: Moves doctrinal legitimacy and the burden of the breach: legitimacy is withheld from the Latin magisterium and conferred on the sees that keep the creed; the resulting division is paid for by the boundary communities (Eastern Catholics, unionist clergy) and by the laity of both communions who cannot commune.
% ABSENT_VOICES: The lay faithful of both communions, who bear the division but hold no seat in the synods or the councils; the Eastern Catholic communities, who would want the norm to admit the Western form as a lawful expression but are not heard in the Orthodox synodal process; and Western theologians who themselves doubt the Filioque's normative status but have no standing in the East's canonical procedure.
% DISAPPEARANCE_RATIONALE: If the inviolability norm vanished overnight, the Filioque would likely be received across the East within a generation; the autocephalous sees' legitimacy, grounded in custody of the undivided creed, would lose its keystone; communion would be renegotiated on terms set by whichever see could act fastest; and the boundary communities would be either reabsorbed or abandoned. Neither the doctrinal landscape nor the jurisdictional map would stay the same.
% FOUNDING_PROBLEM: The fourth-century Trinitarian controversies left the Church with contested God-talk and no agreed procedure for settling it. The 381 creed supplied the formula, and the practice of ecumenical consent supplied the procedure, so that no single see could reopen the settlement for everyone.
% FOUNDING_PROBLEM_CORROBORATION: The papal magisterium corroborates that the founding problem existed but attests it is dead, holding that the Filioque is dogma and its clarification legitimate while permitting recitation of the creed without it. Conciliar historians outside the beneficiary set corroborate the 381 settlement's original context. Within the East, only the benefiting sees attest that the norm remains live; no source outside the beneficiary set attests it as live rather than as an obstacle.
narrative_ontology:disappearance_verdict(creed_381_pneumatology__monoprocession_reading, world_rearranges).
narrative_ontology:founding_problem_status(creed_381_pneumatology__monoprocession_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(creed_381_pneumatology__monoprocession_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(creed_381_pneumatology__monoprocession_reading, 'none', 1).
narrative_ontology:epsilon_provenance(creed_381_pneumatology__monoprocession_reading, 0.7, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(creed_381_pneumatology__monoprocession_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(creed_381_pneumatology__monoprocession_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(creed_381_pneumatology__monoprocession_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.70) is high because the norm's operation is as much about jurisdictional legitimacy and boundary maintenance as about the shared formula: it confers standing on the sees that keep the creed and withholds it from those that changed it. Suppression (0.52) is moderate: modern enforcement is canonical and liturgical (communion boundaries, synodal censure) rather than coercive, though the same norm was enforced with state-backed coercion in earlier periods. Theater ratio (0.35) is moderate: recitation and liturgical custody are functional, while a substantial share of polemical and diplomatic activity asserts positions neither side expects the other to accept. Accessibility collapse (0.48) is moderate: the alternatives (accepting the Western form, negotiated reunion, transferring jurisdiction) stay visible even where they are costly. Resistance (0.55) is real, from the Latin communion and from unionist parties inside the East. The claim, tangled_rope, is that the arrangement does genuine coordination work and simultaneously imposes asymmetric costs that require active enforcement to hold. It is not claimed as mountain: the creed's fixity is a human conciliar decision, not a natural fact, and it has identifiable beneficiaries. It is not claimed as rope: the costs are not borne evenly, and the Latin claim is subordinated rather than coordinated.
 *
 * PERSPECTIVAL GAP:
 *   From the autocephalous sees' seat, the norm is the Church's constitution: the creed is the common inheritance and consent is what makes a council ecumenical. From the papal magisterium's seat, the same norm is an obstacle that freezes a first-millennium procedure against the Church's continuing discernment. From the boundary communities' seat, it is a machine that consumes them while the two great communions defend their positions. The engine computes these divergences from the seats' structural data; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   The beneficiary seat (eastern_autocephalous_churches) sits near the beneficiary end: the norm subsidizes its legitimacy and jurisdictional independence. The payer seats (eastern_catholic_churches, florentine_unionist_clergy) sit near the target end: they bear the boundary's cost without running it. The institutional seat (papal_magisterium) would derive near the beneficiary end from power and arbitrage exit alone, but it is precisely the party whose claim the norm denies; an override places the institutional atom at 0.45 (symmetric) so that the derivation does not read the West's institutional strength as benefit. The lay seat is powerless and constrained: it carries the division without a canonical voice, which is recorded under absent_voices rather than as a class of victim, since it also inherits the identity the norm protects.
 *
 * MANDATROPHY ANALYSIS:
 *   Mandatrophy would be mislabeled here in either direction. If the coordination function were dead and only boundary maintenance remained, the arrangement would be a piton: kept up by inertia, with no one benefiting enough to fix it and no one hurt enough to try. But the coordination function is not dead: the sees actually use the creed and the consent norm in their mutual recognition, and the beneficiaries actively maintain it. Conversely, reading the costs alone would suggest a snare: but the same structure that burdens the boundary communities also protects every see from unilateral legislation by any other, which is why the Latin see's own claim is the thing most constrained. The tangled_rope claim records both facts and prevents either mislabeling.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_relativity,
    'Is the monoprocession norm the kernel itself, or one party''s reading of a commitment that the sibling readings read differently?',
    'Kernel-level comparison: check whether the sibling readings share the same persisting commitment (the 381 text and its authority) while instantiating different constraints. The filioque_reading can quote the same 381 text (the Son is not absent from the Greek patristic formulas, which speak of the Spirit proceeding ''through'' the Son), which would show that the readings share a kernel rather than being different kernels.',
    'If the siblings share the kernel, this constraint''s high Îµ is reading-indexed rather than a property of the kernel; the kernel itself would then classify near mountain or rope and the extraction would be located in the readings that contest it.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_relativity, conceptual, 'Whether the monoprocession norm is the kernel or one reading of it.').

omega_variable(
    foreclosure_location,
    'Does the inviolability norm foreclose the Filioque as doctrine only, or also as a tolerated Western theologoumenon?',
    'Compare synodal condemnations (which treat the Filioque as heresy) with reunion negotiations (which have discussed it as a theologoumenon) and with the liturgical canonization of the boundary.',
    'If only the doctrinal status is foreclosed, the filioque_reading coexists with this reading and the relation should be coexists_with rather than forecloses; if the theologoumenon is foreclosed too, the readings are foreclosing and this constraint''s extraction is higher.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(foreclosure_location, conceptual, 'Where exactly the foreclosure of the Filioque is located.').

omega_variable(
    polity_benefit_vs_jurisdictional_interest,
    'Is the decentralized polity preserved by this norm a genuine coordination good, or the jurisdictional interest of the autocephalous sees dressed as conciliar principle?',
    'Observe whether the same sees accept conciliar constraints when their own prerogatives are at stake (autocephaly disputes, diptychs) and whether they would accept a genuine ecumenical council''s revision if it went against them.',
    'If the polity is a cover, extraction is higher and the beneficiary set is the hierarchy rather than the churches; if genuine, the coordination function is real and the extraction is confined to the boundary disputes.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(polity_benefit_vs_jurisdictional_interest, empirical, 'Whether the conciliar polity is function or cover story.').

omega_variable(
    suppression_internalization,
    'Is the suppression this norm exerts structural (canonical penalties, communion boundaries) or internalized (the believer''s sense that the Western form is a betrayal)?',
    'Post-exit trajectory: whether Eastern Catholic and diaspora faithful carry the norm''s suppression with them after leaving the canonical jurisdiction.',
    'If internalized, the effective suppression is higher than the structural measure suggests and the lay seats'' directionality shifts toward the full-target end.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_internalization, empirical, 'Structural versus internalized suppression mechanism.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(creed_381_pneumatology__monoprocession_reading, 381, 2025).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(cree_tr_t381, creed_381_pneumatology__monoprocession_reading, theater_ratio, 381, 0.08).
narrative_ontology:measurement(cree_tr_t589, creed_381_pneumatology__monoprocession_reading, theater_ratio, 589, 0.14).
narrative_ontology:measurement(cree_tr_t1054, creed_381_pneumatology__monoprocession_reading, theater_ratio, 1054, 0.22).
narrative_ontology:measurement(cree_tr_t1439, creed_381_pneumatology__monoprocession_reading, theater_ratio, 1439, 0.42).
narrative_ontology:measurement(cree_tr_t1965, creed_381_pneumatology__monoprocession_reading, theater_ratio, 1965, 0.26).
narrative_ontology:measurement(cree_tr_t2025, creed_381_pneumatology__monoprocession_reading, theater_ratio, 2025, 0.35).

% Extraction over time
narrative_ontology:measurement(cree_be_t381, creed_381_pneumatology__monoprocession_reading, base_extractiveness, 381, 0.3).
narrative_ontology:measurement(cree_be_t589, creed_381_pneumatology__monoprocession_reading, base_extractiveness, 589, 0.45).
narrative_ontology:measurement(cree_be_t1054, creed_381_pneumatology__monoprocession_reading, base_extractiveness, 1054, 0.58).
narrative_ontology:measurement(cree_be_t1439, creed_381_pneumatology__monoprocession_reading, base_extractiveness, 1439, 0.65).
narrative_ontology:measurement(cree_be_t1965, creed_381_pneumatology__monoprocession_reading, base_extractiveness, 1965, 0.55).
narrative_ontology:measurement(cree_be_t2025, creed_381_pneumatology__monoprocession_reading, base_extractiveness, 2025, 0.7).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(creed_381_pneumatology__monoprocession_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(creed_381_pneumatology__monoprocession_reading, identity_coordination).
narrative_ontology:affects_constraint(creed_381_pneumatology__monoprocession_reading, creed_381_pneumatology__filioque_reading).
narrative_ontology:affects_constraint(creed_381_pneumatology__monoprocession_reading, creed_381_pneumatology__ecumenical_reunion_reading).

% DUAL FORMULATION NOTE:
% The kernel creed_381_pneumatology decomposes into readings that share one text and instantiate different constraints: the monoprocession reading (this file: Father alone, inviolability without ecumenical consent), the filioque reading (double procession with magisterial clarification), and the ecumenical reunion reading (both forms as regional expressions with bilateral recognition). Their Îµ values differ because each assesses a different standing arrangement by its own lights, not because the text differs.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(creed_381_pneumatology__monoprocession_reading, institutional, 0.45).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
