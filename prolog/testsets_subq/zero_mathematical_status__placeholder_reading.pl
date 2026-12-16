% ============================================================================
% CONSTRAINT STORY: zero_mathematical_status__placeholder_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_zero_mathematical_status__placeholder_reading, []).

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
 *   constraint_id: zero_mathematical_status__placeholder_reading
 *   human_readable: Zero as Place-Marker Without Arithmetic Status
 *   domain: history_of_mathematics/philosophy_of_mathematics/conceptual_history
 *
 * SUMMARY:
 *   A place-value notation needs a way to record an empty column, and the
 *   cheapest way is a mark that means 'no rods here' rather than a quantity.
 *   This story is the arrangement that follows from taking that mark at its
 *   word: zero is admitted into the written numeral and kept out of the
 *   arithmetic signature. Table-makers gain an indefinitely extensible
 *   notation, calendar astronomers gain a legible cycle, rod calculators
 *   shift columns without ever operating on the gap, and the authority that
 *   certifies numberhood keeps its ontology intact. Algebraists who need an
 *   additive identity write their rules case by case, ledger keepers
 *   reconcile a blank against a verbal record, and the question of division
 *   by an empty place has no seat at all. The claim and the metrics are
 *   authored independently: I take the structure to be a hybrid of
 *   coordination and asymmetric cost, and the metrics describe intermediate
 *   extraction with enforcement concentrated where the ontological settlement
 *   is defended. The time axis is a normalized index over the documented
 *   history of the arrangement, with 0 near the earliest sexagesimal tables
 *   and 100 at the modern settlement where numerals are strings and the digit
 *   is a syntactic marker.
 *
 * KEY AGENTS:
 *   - sexagesimal_table_scribes: administers the place-value notation (organized/constrained) â maintains the empty column as a gap and gains an extensible notation
 *   - academy_authorities: certifies numberhood (institutional/arbitrage) â holds the ontological settlement and collects its legitimacy
 *   - algebraic_practitioners: bears the case-split (moderate/constrained) â needs an additive identity and an absorbing element
 *   - merchant_accounting_houses: reconciles blanks against verbal records (organized/constrained) â bears the ambiguity of the empty place
 *   - rod_calculus_computists: computes by column shifting (organized/mobile) â collects the notation's efficiency without the case-split
 *   - calendar_astronomers: reads cyclic tallies (organized/mobile) â uses the sign as a period marker, never as an operand
 *   - division_by_zero_inquirers: excluded questioners (powerless/trapped) â ask what division by an empty place yields and have no seat
 *   - historians_and_philosophers_of_mathematics: analytical observer (analytical/analytical) â reconstructs the seats from tablets, manuscripts, and rule-lists
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(zero_mathematical_status__placeholder_reading, 0.45).
domain_priors:suppression_score(zero_mathematical_status__placeholder_reading, 0.34).
domain_priors:theater_ratio(zero_mathematical_status__placeholder_reading, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(zero_mathematical_status__placeholder_reading, extractiveness, 0.45).
narrative_ontology:constraint_metric(zero_mathematical_status__placeholder_reading, suppression_requirement, 0.34).
narrative_ontology:constraint_metric(zero_mathematical_status__placeholder_reading, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(zero_mathematical_status__placeholder_reading, accessibility_collapse, 0.4).
narrative_ontology:constraint_metric(zero_mathematical_status__placeholder_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(zero_mathematical_status__placeholder_reading, tangled_rope).
narrative_ontology:human_readable(zero_mathematical_status__placeholder_reading, "Zero as Place-Marker Without Arithmetic Status").
narrative_ontology:topic_domain(zero_mathematical_status__placeholder_reading, "history_of_mathematics/philosophy_of_mathematics/conceptual_history").

domain_priors:requires_active_enforcement(zero_mathematical_status__placeholder_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(zero_mathematical_status__placeholder_reading, '96f3b72a-242a-4a33-9187-63ad0a5aa5df').
narrative_ontology:cs_kernel_codification('96f3b72a-242a-4a33-9187-63ad0a5aa5df', formalized).
narrative_ontology:cs_authority_grounding('96f3b72a-242a-4a33-9187-63ad0a5aa5df', practice).
narrative_ontology:cs_interpretation_layer_present('96f3b72a-242a-4a33-9187-63ad0a5aa5df').
narrative_ontology:cs_reading_relation('96f3b72a-242a-4a33-9187-63ad0a5aa5df', zero_mathematical_status__parmenidean_rejection, influences).
narrative_ontology:cs_reading_relation('96f3b72a-242a-4a33-9187-63ad0a5aa5df', zero_mathematical_status__number_reading, coexists_with).
narrative_ontology:cs_axiom('96f3b72a-242a-4a33-9187-63ad0a5aa5df', foundational, zero_marks_absence_not_quantity).
narrative_ontology:cs_axiom_status(zero_marks_absence_not_quantity, holdable).
narrative_ontology:cs_axiom_grounding('96f3b72a-242a-4a33-9187-63ad0a5aa5df', zero_marks_absence_not_quantity, conventional).
narrative_ontology:cs_axiom('96f3b72a-242a-4a33-9187-63ad0a5aa5df', foundational, notation_valid_without_arithmetic_status).
narrative_ontology:cs_axiom_status(notation_valid_without_arithmetic_status, holdable).
narrative_ontology:cs_axiom_grounding('96f3b72a-242a-4a33-9187-63ad0a5aa5df', notation_valid_without_arithmetic_status, instrumental).
narrative_ontology:cs_reference_frame('96f3b72a-242a-4a33-9187-63ad0a5aa5df', positional_notation_primacy).
narrative_ontology:cs_drift_state('96f3b72a-242a-4a33-9187-63ad0a5aa5df', contemporary_formal_semantics, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('96f3b72a-242a-4a33-9187-63ad0a5aa5df', '').
narrative_ontology:cs_kernel_id(zero_mathematical_status__placeholder_reading, zero_mathematical_status).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(zero_mathematical_status__placeholder_reading, sexagesimal_table_scribes).
narrative_ontology:constraint_beneficiary(zero_mathematical_status__placeholder_reading, academy_authorities).
narrative_ontology:constraint_beneficiary(zero_mathematical_status__placeholder_reading, rod_calculus_computists).
narrative_ontology:constraint_beneficiary(zero_mathematical_status__placeholder_reading, calendar_astronomers).
narrative_ontology:constraint_victim(zero_mathematical_status__placeholder_reading, algebraic_practitioners).
narrative_ontology:constraint_victim(zero_mathematical_status__placeholder_reading, merchant_accounting_houses).
narrative_ontology:constraint_vindicates(zero_mathematical_status__placeholder_reading, positional_notation_sufficiency).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Keeps the astronomical and administrative tables of a sexagesimal place-value tradition. An empty column is written as a gap or as an intercalary sign, and the sign is never carried into a computation: it records that a power of sixty is missing, not how many of them there are. The rules of what may be written in a column are reproduced by this seat, and its tables are the working instrument of the whole tradition. It gains a compact notation that extends to any magnitude without anyone having to assert that the gap is a thing.
narrative_ontology:constraint_stakeholder(zero_mathematical_status__placeholder_reading, sexagesimal_table_scribes, agenda_setter,
    organized, generational, constrained, regional).

% Certifies what counts as a number in the philosophical schools and later in the university curriculum. It holds the authority to say that nothing is not a number, and every table written under that authority reproduces the settlement. What flows to it is legitimacy rather than computational surplus: the calculators get their tables and the account of number stays intact. Its own standing is bound to the settlement it administers, so it can move between the ontological and the practical register without losing either.
narrative_ontology:constraint_stakeholder(zero_mathematical_status__placeholder_reading, academy_authorities, beneficiary,
    institutional, generational, arbitrage, regional).

% Solves equations in which a term vanishes, and must therefore state its rules case by case: what holds when the unknown term is absent, when a coefficient is absent, when the two sides are equal. Each missing case is a separate rule and a separate demonstration, and every new degree multiplies them. It needs an additive identity and an absorbing element, and it cannot get either from a scheme in which the empty place is not an operand. It bears the case-split.
narrative_ontology:constraint_stakeholder(zero_mathematical_status__placeholder_reading, algebraic_practitioners, payer,
    moderate, biographical, constrained, continental).

% Keeps ledgers in which a settled balance and an unrecorded entry must be told apart: a debtor who owes nothing is not the same as a man about whom nothing was written. Where the empty place carries no value, the two collapse into the same blank, so this seat maintains a parallel verbal record and reconciles it against the numerals. It pays in duplicated bookkeeping.
narrative_ontology:constraint_stakeholder(zero_mathematical_status__placeholder_reading, merchant_accounting_houses, payer,
    organized, biographical, constrained, regional).

% Lays out counting rods in columns on a board. An empty column is simply a column with no rods in it, and multiplication and division proceed by shifting columns rather than by operating on the empty one. The gap is handled operationally, so the scheme is fully usable from this seat, and there is little reason to demand an arithmetic zero. It collects the notation's efficiency without paying the case-split.
narrative_ontology:constraint_stakeholder(zero_mathematical_status__placeholder_reading, rod_calculus_computists, beneficiary,
    organized, biographical, mobile, regional).

% Counts days in cyclic positional tallies where the zero sign marks the completion of a period rather than an amount. The sign is a glyph with a place in the sequence; the sequence closes and restarts without the glyph ever being added or multiplied. This seat gets a well-defined cycle and a legible date, and never needs the sign as an operand.
narrative_ontology:constraint_stakeholder(zero_mathematical_status__placeholder_reading, calendar_astronomers, beneficiary,
    organized, generational, mobile, regional).

% Asks what a column divided by an empty column yields. The tradition answers evasively and inconsistently, and the question is not admitted as a legitimate line of work: there is no seat at which it could be settled, no rule-list that treats it as a real case rather than a lapse. It holds no authority to change what may be written.
narrative_ontology:constraint_stakeholder(zero_mathematical_status__placeholder_reading, division_by_zero_inquirers, excluded,
    powerless, biographical, trapped, regional).

% Reconstructs from tablets, manuscripts, and rule-lists which seats treated the empty place as a value and which treated it as a gap. Its evidence is the notation itself and the rules that were written down. It can see the whole structure from outside without bearing either the case-split or the certification burden.
narrative_ontology:constraint_stakeholder(zero_mathematical_status__placeholder_reading, historians_and_philosophers_of_mathematics, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(zero_mathematical_status__placeholder_reading, diffuse).
narrative_ontology:fixing_cost_class(zero_mathematical_status__placeholder_reading, cheap).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a compact, indefinitely extensible positional notation in which any magnitude is written with a bounded set of signs, and in which an empty place is recorded without committing the writer to an entity that is nothing.
% TRANSFER_FUNCTION: Moves computational labor between seats: it relieves table-makers, rod calculators, and calendar astronomers of magnitude-by-magnitude bookkeeping, and shifts the cost of algebraic closure onto the practitioners who need an additive identity and an absorbing element, and the cost of blank-ambiguity onto ledger keepers.
% ABSENT_VOICES: The inquirers who would ask what division by an empty place yields are structurally excluded: the question has no seat, no rule-list, and no authority to settle it. Ledger keepers and algebraists object from inside, but they object in workarounds and case-lists rather than at the table where the notation's rules are fixed.
% DISAPPEARANCE_RATIONALE: If the empty-place convention vanished overnight, every place-value scheme would collapse into a magnitude-based or word-based tally: astronomical tables, cyclic calendars, rod computation, and merchant ledgers would all have to be rebuilt around a different way of recording absence, and the case-split burden on algebraists would shift shape rather than disappear.
% FOUNDING_PROBLEM: How to record an empty position in a place-value scheme without asserting that 'nothing' is a thing that exists and can be operated on.
% FOUNDING_PROBLEM_CORROBORATION: Historians of mathematics reconstruct the notation problem from tablets and manuscripts outside the beneficiary seats, and the algebraists' own case-by-case rule-lists (Indian and Arabic) attest the closure cost from outside the table-making tradition. The formal treatment of numerals as strings attests the surviving syntactic half. No party inside the table-making tradition attests that the arithmetic half was ever theirs to solve, and none attests that it is settled.
narrative_ontology:disappearance_verdict(zero_mathematical_status__placeholder_reading, world_rearranges).
narrative_ontology:founding_problem_status(zero_mathematical_status__placeholder_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(zero_mathematical_status__placeholder_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(zero_mathematical_status__placeholder_reading, 'none', 1).
narrative_ontology:epsilon_provenance(zero_mathematical_status__placeholder_reading, 0.45, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(zero_mathematical_status__placeholder_reading_tests).
:- end_tests(zero_mathematical_status__placeholder_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.45: the arrangement delivers a working positional notation and withholds arithmetic closure, so it is neither a pure coordination standard nor a pure denial. Suppression sits at 0.34: the mechanism is not physical coercion but the policing of what may be written as a number; it peaks at 0.54 where the ontological settlement is institutionally consolidated and declines to 0.34 as rule-lists accumulate and the denial loses authority. Theater is 0.30: the performative part is the insistence that the empty place is 'nothing' while it is used as a position carrying a value, and the functional part is the notation itself. Accessibility collapse is 0.40: alternatives were never fully closed, since any calculator can handle a gap informally and the rod tradition demonstrates a fully workable scheme. Resistance is 0.45: the case-split practitioners and the ledger keepers push back, and the Indian and Arabic rule-lists are the recorded form of that push. All three tracked metrics share one six-point grid, so every metric carries an authored value at every examined time point rather than inheriting an end-state scalar.
 *
 * PERSPECTIVAL GAP:
 *   From the scribal seat the arrangement is simply notation: a gap is a gap and the tables run. From the algebraists' seat the same arrangement is a denial: the identity they need is withheld by a rule about what may be written. From the merchants' seat it is an ambiguity in the ledger. From the academy's seat it is the integrity of number preserved. From the excluded inquirers' seat it is a silence. These are not disagreements about facts but different positions inside one structure, and the engine computes them from the seats rather than from this prose.
 *
 * DIRECTIONALITY LOGIC:
 *   The scribal seat administers the notation and gets its efficiency (beneficiary, organized, constrained). The academy gets legitimacy (beneficiary, institutional, arbitrage). Rod calculators and calendar astronomers are near-full beneficiaries with mobile exit, since they can compute without ever touching the empty place as an operand. Algebraists and ledger keepers are the targets: they bear the case-split and the duplicated bookkeeping with constrained exit, so they sit near the target end. The one override is institutional to 0.35: the academy's standing is bound to the settlement it administers, so the derivation's near-zero value (beneficiary plus arbitrage exit) overstates its subsidy, and it is closer to symmetric than to full beneficiary.
 *
 * MANDATROPHY ANALYSIS:
 *   Read from a single seat, the arrangement invites two mislabels. From the scribal seat it looks like a pure coordination standard: the notation works and everyone who uses it gains. From the algebraists' seat it looks like pure extraction: the closure they need is withheld by an ontological rule with no operational content. The hybrid classification keeps both, because both are structurally true of the same scheme: the coordination is load-bearing for astronomy, calendars, rod computation, and ledgers, and the cost is distributed to specific seats by the same rules that deliver the coordination. The mandate question is left open rather than resolved: the notation function is live, the denial of arithmetic status has largely atrophied in arithmetic while surviving in formal syntax, and I do not claim the mandate is exhausted.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    placeholder_number_underdetermination,
    'Is the distinction between a place-marker and a number a structural fact about zero, or a convention of the notation that can be drawn either way?',
    'Formal comparison of arithmetic signatures: a system with the empty place but no identity constant versus a system with a distinguished constant and its defining equations, checking whether every computation available in the first is available in the second.',
    'If the distinction is merely conventional, the cost attributed to the arrangement is an artifact of presentation rather than a real denial of closure; if structural, the case-split is intrinsic to the scheme.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(placeholder_number_underdetermination, conceptual, 'Whether placeholder and number are distinct roles or two presentations of one role.').

omega_variable(
    kernel_reading_relocation,
    'This story is one reading of the zero_mathematical_status kernel: how does the classification move under the sibling readings?',
    'Compare against zero_mathematical_status__number_reading and zero_mathematical_status__parmenidean_rejection: the number reading adds an identity constant and an absorbing element to the signature and relocates cost toward whoever must handle division by zero; the parmenidean rejection removes the notation itself and relocates cost onto the table-makers.',
    'Under the number reading the case-split cost falls sharply; under the parmenidean rejection it rises because the notation itself is denied. The disagreement is located at whether the empty place is admitted as a term in the arithmetic signature.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_relocation, conceptual, 'Where the three readings of the zero kernel differ structurally.').

omega_variable(
    trailing_place_information_loss,
    'Does a purely place-holding zero lose information at the end of a numeral, where no following digit fixes the position?',
    'Grammar analysis of positional numerals without a valued zero digit: compare strings that denote different magnitudes and are indistinguishable under the placeholder scheme.',
    'If the loss is real, part of the cost is borne by every user of the notation rather than only by the case-splitting practitioners, and extraction is higher than the algebraists'' burden alone suggests.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(trailing_place_information_loss, empirical, 'Whether the placeholder reading is informationally incomplete at the end of a numeral.').

omega_variable(
    division_by_zero_pressure,
    'Is the denial of arithmetic status sustained by the need to keep division total, rather than by ontology alone?',
    'Trace the rules the tradition writes for division involving zero: if they are inconsistent or evasive, the denial is doing operational work rather than only ontological work.',
    'If division is the binding constraint, admitting zero as a number does not remove the cost; it relocates the cost to the partiality of division.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(division_by_zero_pressure, conceptual, 'Whether division totality is the real function of denying zero numberhood.').

omega_variable(
    modern_placeholder_survival_scope,
    'How far does the placeholder reading remain live in formal syntax and machine representation?',
    'Survey of formal grammar and representation conventions: whether the digit is treated as one symbol among digits and numerals as strings, independently of the arithmetic value assigned to them.',
    'A large surviving scope means the arrangement is an active constraint with its own beneficiaries rather than a historical residue; a small one means the modern measurements should be read as decay rather than equilibrium.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(modern_placeholder_survival_scope, empirical, 'The extent to which the placeholder reading persists in modern formal practice.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(zero_mathematical_status__placeholder_reading, 0, 100).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(zero_tr_t0, zero_mathematical_status__placeholder_reading, theater_ratio, 0, 0.24).
narrative_ontology:measurement(zero_tr_t20, zero_mathematical_status__placeholder_reading, theater_ratio, 20, 0.36).
narrative_ontology:measurement(zero_tr_t40, zero_mathematical_status__placeholder_reading, theater_ratio, 40, 0.34).
narrative_ontology:measurement(zero_tr_t60, zero_mathematical_status__placeholder_reading, theater_ratio, 60, 0.32).
narrative_ontology:measurement(zero_tr_t80, zero_mathematical_status__placeholder_reading, theater_ratio, 80, 0.3).
narrative_ontology:measurement(zero_tr_t100, zero_mathematical_status__placeholder_reading, theater_ratio, 100, 0.3).

% Extraction over time
narrative_ontology:measurement(zero_be_t0, zero_mathematical_status__placeholder_reading, base_extractiveness, 0, 0.5).
narrative_ontology:measurement(zero_be_t20, zero_mathematical_status__placeholder_reading, base_extractiveness, 20, 0.58).
narrative_ontology:measurement(zero_be_t40, zero_mathematical_status__placeholder_reading, base_extractiveness, 40, 0.55).
narrative_ontology:measurement(zero_be_t60, zero_mathematical_status__placeholder_reading, base_extractiveness, 60, 0.5).
narrative_ontology:measurement(zero_be_t80, zero_mathematical_status__placeholder_reading, base_extractiveness, 80, 0.46).
narrative_ontology:measurement(zero_be_t100, zero_mathematical_status__placeholder_reading, base_extractiveness, 100, 0.45).

% Suppression requirement over time
narrative_ontology:measurement(zero_su_t0, zero_mathematical_status__placeholder_reading, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(zero_su_t20, zero_mathematical_status__placeholder_reading, suppression_requirement, 20, 0.54).
narrative_ontology:measurement(zero_su_t40, zero_mathematical_status__placeholder_reading, suppression_requirement, 40, 0.48).
narrative_ontology:measurement(zero_su_t60, zero_mathematical_status__placeholder_reading, suppression_requirement, 60, 0.4).
narrative_ontology:measurement(zero_su_t80, zero_mathematical_status__placeholder_reading, suppression_requirement, 80, 0.36).
narrative_ontology:measurement(zero_su_t100, zero_mathematical_status__placeholder_reading, suppression_requirement, 100, 0.34).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(zero_mathematical_status__placeholder_reading, information_standard).
narrative_ontology:affects_constraint(zero_mathematical_status__placeholder_reading, zero_mathematical_status__parmenidean_rejection).
narrative_ontology:affects_constraint(zero_mathematical_status__placeholder_reading, zero_mathematical_status__number_reading).

% DUAL FORMULATION NOTE:
% The zero_mathematical_status kernel decomposes into three readings sharing one referent (the sign for the empty place) and differing on whether it is a term in the arithmetic signature: the rejection denies it existence, the placeholder reading admits it in notation only, the number reading admits it as a term. Their extractiveness differs by construction: the rejection concentrates cost on the table-makers, the placeholder reading splits it between table-makers and case-splitting practitioners, and the number reading relocates it to whoever must handle division by zero.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(zero_mathematical_status__placeholder_reading, institutional, 0.35).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
