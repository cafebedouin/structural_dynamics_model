% ============================================================================
% CONSTRAINT STORY: statute_of_anne_ip_foundation__entangled_event_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_statute_of_anne_ip_foundation__entangled_event_reading, []).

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
    narrative_ontology:stakeholder_secondary_role/3,
    narrative_ontology:stakeholder_non_agent/2,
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
 *   constraint_id: statute_of_anne_ip_foundation__entangled_event_reading
 *   human_readable: Statute of Anne Copyright Foundation as an Entangled Conceptual-Institutional Event
 *   domain: legal/intellectual_property/institutional_economics
 *
 * SUMMARY:
 *   The Statute of Anne (8 Anne c. 19, 1710) is the kernel from which modern
 *   Anglo-American copyright descends, and this story is the
 *   entangled_event_reading of that kernel: the statute is a single event
 *   with two inseparable dimensions, conceptual and institutional, neither
 *   reducible to the other. In one act the copy became something an author
 *   could hold in law, and the machinery of registration, deposit, price
 *   adjudication, and enforcement was installed around it; the long title
 *   itself vests copies in authors or purchasers of such copies in one
 *   breath. The reading's structural delta is that intellectual property is
 *   both made thinkable and first held in the same act, with no clean
 *   separation: the beneficiary is ambiguous (authors nominal, publishers
 *   practical) and conceptual clarity is the non-agent cost-bearer. The
 *   interval runs from enactment (0 = 1710) to the House of Lords settlement
 *   in Donaldson v. Becket (64 = 1774), across which the London trade's
 *   perpetual claims rose and were broken. The sibling readings in this
 *   family are the conceptual_emergence_reading (the statute created a new
 *   conceptual space: copyright as a limited regulatory tool for learning
 *   rather than perpetual property) and the
 *   institutional_reallocation_reading (the statute reallocated existing
 *   rights from the Stationers' Company to authors, changing who occupied the
 *   institutional space). All three share the kernel and the record; they
 *   differ on what the 1710 event was.
 *
 * KEY AGENTS:
 *   - London book trade: practical beneficiary (organized/constrained) - acquires copies from authors, holds them for the term, litigates for perpetuity
 *   - Authors: nominal beneficiary (moderate/constrained) - vested with the copy at origin, usually assigns it before earning
 *   - Stationers' Company: agenda setter (organized/constrained) - administers the register the statute makes a condition of title
 *   - Reading public: payer (powerless/constrained) - pays term prices, receives deposit libraries and the public domain
 *   - Scottish printers: payer (organized/constrained) - reprint market criminalized by the statute, later litigants against perpetuity
 *   - Common-law courts: agenda setter (institutional/constrained) - construe whether common-law copyright survives the statute
 *   - Conceptual clarity: non-agent cost-bearer (powerless/analytical) - the distinctions the entangled event spends
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(statute_of_anne_ip_foundation__entangled_event_reading, 0.55).
domain_priors:suppression_score(statute_of_anne_ip_foundation__entangled_event_reading, 0.4).
domain_priors:theater_ratio(statute_of_anne_ip_foundation__entangled_event_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(statute_of_anne_ip_foundation__entangled_event_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(statute_of_anne_ip_foundation__entangled_event_reading, suppression_requirement, 0.4).
narrative_ontology:constraint_metric(statute_of_anne_ip_foundation__entangled_event_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(statute_of_anne_ip_foundation__entangled_event_reading, accessibility_collapse, 0.42).
narrative_ontology:constraint_metric(statute_of_anne_ip_foundation__entangled_event_reading, resistance, 0.5).

% --- Constraint claim ---
narrative_ontology:constraint_claim(statute_of_anne_ip_foundation__entangled_event_reading, tangled_rope).
narrative_ontology:human_readable(statute_of_anne_ip_foundation__entangled_event_reading, "Statute of Anne Copyright Foundation as an Entangled Conceptual-Institutional Event").
narrative_ontology:topic_domain(statute_of_anne_ip_foundation__entangled_event_reading, "legal/intellectual_property/institutional_economics").

domain_priors:requires_active_enforcement(statute_of_anne_ip_foundation__entangled_event_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(statute_of_anne_ip_foundation__entangled_event_reading, 'd2e067cd-f6a9-4bcd-b2e1-9961b9ed1600').
narrative_ontology:cs_kernel_codification('d2e067cd-f6a9-4bcd-b2e1-9961b9ed1600', fixed_text).
narrative_ontology:cs_authority_grounding('d2e067cd-f6a9-4bcd-b2e1-9961b9ed1600', extraction).
narrative_ontology:cs_interpretation_layer_present('d2e067cd-f6a9-4bcd-b2e1-9961b9ed1600').
narrative_ontology:cs_reading_relation('d2e067cd-f6a9-4bcd-b2e1-9961b9ed1600', statute_of_anne_ip_foundation__conceptual_emergence_reading, influences).
narrative_ontology:cs_reading_relation('d2e067cd-f6a9-4bcd-b2e1-9961b9ed1600', statute_of_anne_ip_foundation__institutional_reallocation_reading, coexists_with).
narrative_ontology:cs_axiom('d2e067cd-f6a9-4bcd-b2e1-9961b9ed1600', foundational, conceptual_and_institutional_change_inseparable).
narrative_ontology:cs_axiom_status(conceptual_and_institutional_change_inseparable, holdable).
narrative_ontology:cs_axiom_grounding('d2e067cd-f6a9-4bcd-b2e1-9961b9ed1600', conceptual_and_institutional_change_inseparable, empirically_contingent).
narrative_ontology:cs_axiom('d2e067cd-f6a9-4bcd-b2e1-9961b9ed1600', secondary, authorial_vesting_formal_trade_capture_practical).
narrative_ontology:cs_axiom_status(authorial_vesting_formal_trade_capture_practical, holdable).
narrative_ontology:cs_axiom_grounding('d2e067cd-f6a9-4bcd-b2e1-9961b9ed1600', authorial_vesting_formal_trade_capture_practical, empirically_contingent).
narrative_ontology:cs_reference_frame('d2e067cd-f6a9-4bcd-b2e1-9961b9ed1600', entangled_conceptual_institutional_event).
narrative_ontology:cs_drift_state('d2e067cd-f6a9-4bcd-b2e1-9961b9ed1600', contemporary_copyright_expansion, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('d2e067cd-f6a9-4bcd-b2e1-9961b9ed1600', '').
narrative_ontology:cs_kernel_id(statute_of_anne_ip_foundation__entangled_event_reading, statute_of_anne_ip_foundation).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(statute_of_anne_ip_foundation__entangled_event_reading, london_book_trade).
narrative_ontology:constraint_beneficiary(statute_of_anne_ip_foundation__entangled_event_reading, authors).
narrative_ontology:constraint_victim(statute_of_anne_ip_foundation__entangled_event_reading, reading_public).
narrative_ontology:constraint_victim(statute_of_anne_ip_foundation__entangled_event_reading, scottish_printers).
narrative_ontology:constraint_victim(statute_of_anne_ip_foundation__entangled_event_reading, conceptual_clarity).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(statute_of_anne_ip_foundation__entangled_event_reading, authors).
narrative_ontology:constraint_vindicates(statute_of_anne_ip_foundation__entangled_event_reading, limited_term_public_domain_principle).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Buys copies from authors, registers them at Stationers' Hall, and holds the exclusive printing right for the statutory term; after expiry it litigates for a perpetual common-law right. Collects the price paid by purchasers and drives enforcement against provincial and Scottish reprints. Leaving the arrangement would mean abandoning the only secure title the trade has ever held.
narrative_ontology:constraint_stakeholder(statute_of_anne_ip_foundation__entangled_event_reading, london_book_trade, beneficiary,
    organized, generational, constrained, national).

% The statute vests the copy in them at its origin, but most sell it to a bookseller for a flat payment before the work earns anything. They hold a legal title and little economic power over it; exit means patronage, self-publication, or withholding the manuscript.
narrative_ontology:constraint_stakeholder(statute_of_anne_ip_foundation__entangled_event_reading, authors, beneficiary,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(statute_of_anne_ip_foundation__entangled_event_reading, authors, payer).

% Administers the register that the statute makes a condition of title, collects entry fees, and polices unregistered presses. Its monopoly privileges lapsed in 1695, but the new statute reuses its Hall and its machinery, so its institutional survival depends on the arrangement.
narrative_ontology:constraint_stakeholder(statute_of_anne_ip_foundation__entangled_event_reading, stationers_company, agenda_setter,
    organized, generational, constrained, national).

% Pays the prices set by copy-holders during the term, receives the deposit libraries and the public domain after expiry, and may petition the Archbishop of Canterbury, the Lord Chancellor, and the Bishop of London against unreasonable prices. Cannot set terms and cannot print its own copies.
narrative_ontology:constraint_stakeholder(statute_of_anne_ip_foundation__entangled_event_reading, reading_public, payer,
    powerless, biographical, constrained, national).

% Reprint English books outside the London register; after the 1707 Union they are nominally subject to the statute while Scottish courts and enforcement are contested. Their trade is what the statute criminalizes, and their litigation is what eventually breaks the perpetual claims.
narrative_ontology:constraint_stakeholder(statute_of_anne_ip_foundation__entangled_event_reading, scottish_printers, payer,
    organized, biographical, constrained, regional).

% Adjudicate what the statute leaves open: whether a common-law perpetual copyright survives the statutory term. Chancery grants injunctions for booksellers, the King's Bench affirms perpetuity in 1769, and the House of Lords reverses in 1774. The kernel's meaning is whatever this interpretive layer settles.
narrative_ontology:constraint_stakeholder(statute_of_anne_ip_foundation__entangled_event_reading, common_law_courts, agenda_setter,
    institutional, generational, constrained, national).

% A non-agent cost-bearer: because the statute is at once a new concept and a new institution, the distinctions between property and regulation, and between author and publisher, are spent in the act that creates them. Recorded as this reading's cost-bearer, not as an actor.
narrative_ontology:constraint_stakeholder(statute_of_anne_ip_foundation__entangled_event_reading, conceptual_clarity, payer,
    powerless, generational, analytical, universal).
narrative_ontology:stakeholder_non_agent(statute_of_anne_ip_foundation__entangled_event_reading, conceptual_clarity).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(statute_of_anne_ip_foundation__entangled_event_reading, london_book_trade).
narrative_ontology:fixing_cost_class(statute_of_anne_ip_foundation__entangled_event_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Establishes a single legible, transferable title in printed copies, a registration record, and a statutory term after which the work passes into the public domain; it also supplies deposit copies to libraries and a price-complaint procedure. It coordinates authors, booksellers, printers, and readers around one right instead of guild privilege.
% TRANSFER_FUNCTION: Moves the exclusive copy right from the author, in whom it is vested, to the bookseller who purchases it by assignment; moves book prices from purchasers to the copy-holder during the term; and moves the work itself, at expiry, from private holders to the public domain.
% ABSENT_VOICES: Provincial and Scottish printers, whose reprint trade the statute criminalizes; ordinary purchasers, who have a price-complaint route but no voice in the term or the prices the trade sets; authors without London connections. The conceptual clarity the statute spends is voiced by no contemporary party at all.
% DISAPPEARANCE_RATIONALE: The Stationers' Company and common-law claims to perpetual copyright would reoccupy the field; the limited term and the public domain, which are the statute's durable coordination achievements, would have no other source; and the vesting of copyright in authors would vanish with it. The trade's post-1710 campaign for perpetuity shows the space was actively contested.
% FOUNDING_PROBLEM: The lapse of the Licensing Act in 1695 left the Stationers' Company without its monopoly and the book trade without a secure, enforceable title in copies, while reprinting was unregulated and authorship had no statutory claim.
% FOUNDING_PROBLEM_CORROBORATION: The Stationers' Company and the London booksellers attest the insecurity-of-title problem from inside the benefiting set. Outside it, the Scottish printers' litigated defences, the price-complaint route, and the 1774 House of Lords decision attest that the operative problem for the public was the trade's monopoly. Independent legal historians dispute which problem the Act mainly addressed.
narrative_ontology:disappearance_verdict(statute_of_anne_ip_foundation__entangled_event_reading, world_rearranges).
narrative_ontology:founding_problem_status(statute_of_anne_ip_foundation__entangled_event_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(statute_of_anne_ip_foundation__entangled_event_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(statute_of_anne_ip_foundation__entangled_event_reading, 'none', 1).
narrative_ontology:epsilon_provenance(statute_of_anne_ip_foundation__entangled_event_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(statute_of_anne_ip_foundation__entangled_event_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(statute_of_anne_ip_foundation__entangled_event_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(statute_of_anne_ip_foundation__entangled_event_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored from the historical operation of the standing arrangement, not from the claimed type. extractiveness 0.55: the exclusive right is real, but its economic value flows through assignment to the London trade, and prices during the term are set by copy-holders; the public-domain and deposit functions are genuine coordination, which is why the value is moderate rather than high. suppression 0.40: unregistered printing and foreign importation are punishable and Chancery enforces them, but the statute is not a censorship regime (the Licensing Act lapsed in 1695) and enforcement in Scotland is contested. theater_ratio 0.42: the encouragement-of-learning preamble and the price-complaint machinery are partly functional and partly cover for a trade monopoly; the ratio rises toward 1769 as the trade litigates for perpetuity and falls after 1774. accessibility_collapse 0.42: Scottish reprints, unregistered presses, and common-law claims remained available but were progressively closed by injunction. resistance 0.50: the Scottish trade, price complainants, and eventually the House of Lords contest it. claimed_type is tangled_rope because a real coordination function and an asymmetric transfer run through the same structure and require active enforcement. The measurement grid is shared across all three metrics (0, 14, 28, 40, 50, 59, 64) so no metric is sampled on a different clock: the arc rises to Millar v. Taylor and falls at Donaldson.
 *
 * PERSPECTIVAL GAP:
 *   The same clause seats its parties differently. From the London bookseller's seat the statute is finally a secure charter of title; from the author's seat it is a right that becomes a sale before it becomes an income; from the Scottish printer's seat it is an external enforcement regime; from the reading public's seat it is the price of books with a deferred public domain; from the courts' seat it is an unfinished text. The engine computes each seat's classification from power and exit, so the divergence is structural, not a matter of the prose I wrote.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiary and victim arrays drive the derivation. The London book trade is the practical beneficiary: it acquires and holds copies, so despite running enforcement its d sits near the beneficiary end. Authors are the nominal beneficiaries, but the right is alienated at origin, so an explicit override raises the moderate seat to d = 0.5: they receive the title and a one-time payment and bear the loss of the right's future value. Reading public and Scottish printers are targets (d near 1). The Stationers' Company and the courts are constrained administrators. conceptual_clarity is a non-agent and is excluded from the derivation. The override exists because the automatic derivation from beneficiary-plus-constrained-exit would place authors at the beneficiary end, which misstates a seat whose economic direction is toward the trade.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding mandate was to secure title and encourage learning after the 1695 lapse, and it is not simply dead: the public domain and deposit functions remain live, which is why the arrangement is neither a pure snare nor a piton. But the trade's post-1710 campaign for perpetual copyright shows the mandate outliving its function in the institutional dimension: the title machinery was used to re-enclose what the conceptual dimension opened. Donaldson v. Becket is the resolution event, reasserting the limited term against the trade's extension. The classification prevents two mislabels: pure coordination (rope) would hide the transfer to the trade; pure extraction (snare) would hide the public-domain and deposit functions. Tangled rope is the honest hybrid, and this reading adds that the hybrid is not an accident but the form of the event. Fixing cost is prohibitive for the public side because the entanglement means any repair must change concept and institution at once: the trade could defend the arrangement cheaply, while the public-domain clarification took six decades of litigation.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement between readings of the Statute of Anne kernel located: in what changed (concept), in who holds it (institution), or in whether the two can be separated at all?',
    'Comparative re-reading of the 1710 text, the Stationers'' Hall register, and the common-law copyright litigation against each sibling reading''s predictions; a reading wins where it explains both the ideational and the institutional record without treating one as epiphenomenal.',
    'This constraint instantiates the entangled_event_reading of kernel statute_of_anne_ip_foundation. Under the conceptual_emergence_reading the seat structure would center on authors as creators of a new regulatory concept with the Stationers'' Company as the displaced monopoly; under the institutional_reallocation_reading it would center on authors as transferees and the Stationers'' Company as the loser of rights. If the record shows a temporal gap between concept and institution, this reading''s ambiguous-beneficiary structure resolves into one of those cleaner seat structures.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Kernel-reading under-determination: entangled event versus conceptual-primacy and institutional-primacy readings.').

omega_variable(
    beneficiary_ambiguity_authors_vs_trade,
    'Did the Statute of Anne''s economic value accrue to authors or to the London book trade?',
    'Assignment records, prices paid to authors, booksellers'' accounts, and the distribution of litigation costs and profits across the term.',
    'If the trade captured most of the value, authorial vesting is a formal cover and the reading''s practical-publisher branch is confirmed; if authors retained substantial value, the ambiguity narrows and the seat structure moves toward authors as real beneficiaries.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(beneficiary_ambiguity_authors_vs_trade, empirical, 'Whether the nominal authorial beneficiary is also the economic beneficiary.').

omega_variable(
    conceptual_clarity_victimhood,
    'Is conceptual clarity a genuine cost-bearer of the entangled event or merely an analytic inconvenience for later scholars?',
    'Reconstruct whether contemporaries experienced the property/regulation and author/publisher distinctions as confused, using Chancery pleadings, the common-law copyright debate, and the operation of the price-control clauses.',
    'If genuine, the cost-bearing set includes a non-agent and the reading''s asymmetry is wider; if not, the cost-bearing set is the concrete payers and the entanglement claim is narrower.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(conceptual_clarity_victimhood, conceptual, 'Whether the declared non-agent cost-bearer bears a real cost.').

omega_variable(
    public_domain_durability,
    'Was the statutory public domain a durable coordination benefit or a residual that the trade re-enclosed through common-law claims?',
    'The sequence of Chancery injunctions, Millar v. Taylor (1769), and Donaldson v. Becket (1774), read against the deposit and price-control provisions.',
    'If the public domain was re-enclosed for six decades, extraction should be weighted toward the pre-1774 period and the coordination benefit is later and contingent; if it was durable, the coordination side is stronger.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(public_domain_durability, empirical, 'Whether the public domain was real or provisional.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(statute_of_anne_ip_foundation__entangled_event_reading, 0, 64).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(anne_entangled_tr_t0, statute_of_anne_ip_foundation__entangled_event_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(anne_entangled_tr_t14, statute_of_anne_ip_foundation__entangled_event_reading, theater_ratio, 14, 0.24).
narrative_ontology:measurement(anne_entangled_tr_t28, statute_of_anne_ip_foundation__entangled_event_reading, theater_ratio, 28, 0.3).
narrative_ontology:measurement(anne_entangled_tr_t40, statute_of_anne_ip_foundation__entangled_event_reading, theater_ratio, 40, 0.35).
narrative_ontology:measurement(anne_entangled_tr_t50, statute_of_anne_ip_foundation__entangled_event_reading, theater_ratio, 50, 0.39).
narrative_ontology:measurement(anne_entangled_tr_t59, statute_of_anne_ip_foundation__entangled_event_reading, theater_ratio, 59, 0.45).
narrative_ontology:measurement(anne_entangled_tr_t64, statute_of_anne_ip_foundation__entangled_event_reading, theater_ratio, 64, 0.42).

% Extraction over time
narrative_ontology:measurement(anne_entangled_be_t0, statute_of_anne_ip_foundation__entangled_event_reading, base_extractiveness, 0, 0.42).
narrative_ontology:measurement(anne_entangled_be_t14, statute_of_anne_ip_foundation__entangled_event_reading, base_extractiveness, 14, 0.46).
narrative_ontology:measurement(anne_entangled_be_t28, statute_of_anne_ip_foundation__entangled_event_reading, base_extractiveness, 28, 0.54).
narrative_ontology:measurement(anne_entangled_be_t40, statute_of_anne_ip_foundation__entangled_event_reading, base_extractiveness, 40, 0.6).
narrative_ontology:measurement(anne_entangled_be_t50, statute_of_anne_ip_foundation__entangled_event_reading, base_extractiveness, 50, 0.64).
narrative_ontology:measurement(anne_entangled_be_t59, statute_of_anne_ip_foundation__entangled_event_reading, base_extractiveness, 59, 0.68).
narrative_ontology:measurement(anne_entangled_be_t64, statute_of_anne_ip_foundation__entangled_event_reading, base_extractiveness, 64, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(anne_entangled_su_t0, statute_of_anne_ip_foundation__entangled_event_reading, suppression_requirement, 0, 0.25).
narrative_ontology:measurement(anne_entangled_su_t14, statute_of_anne_ip_foundation__entangled_event_reading, suppression_requirement, 14, 0.3).
narrative_ontology:measurement(anne_entangled_su_t28, statute_of_anne_ip_foundation__entangled_event_reading, suppression_requirement, 28, 0.38).
narrative_ontology:measurement(anne_entangled_su_t40, statute_of_anne_ip_foundation__entangled_event_reading, suppression_requirement, 40, 0.44).
narrative_ontology:measurement(anne_entangled_su_t50, statute_of_anne_ip_foundation__entangled_event_reading, suppression_requirement, 50, 0.5).
narrative_ontology:measurement(anne_entangled_su_t59, statute_of_anne_ip_foundation__entangled_event_reading, suppression_requirement, 59, 0.55).
narrative_ontology:measurement(anne_entangled_su_t64, statute_of_anne_ip_foundation__entangled_event_reading, suppression_requirement, 64, 0.4).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(statute_of_anne_ip_foundation__entangled_event_reading, resource_allocation).
narrative_ontology:affects_constraint(statute_of_anne_ip_foundation__entangled_event_reading, statute_of_anne_ip_foundation__conceptual_emergence_reading).
narrative_ontology:affects_constraint(statute_of_anne_ip_foundation__entangled_event_reading, statute_of_anne_ip_foundation__institutional_reallocation_reading).

% DUAL FORMULATION NOTE:
% The Statute of Anne kernel decomposes into a family of readings linked here: conceptual_emergence (the concept is what changed), institutional_reallocation (the holders are what changed), and entangled_event (the two cannot be separated). They share the kernel and the historical record but author different constraints because each treats a different locus of change as the constraint itself; the entangled reading refuses to let either dimension absorb the other, so its beneficiary and victim structure stays deliberately ambiguous.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(statute_of_anne_ip_foundation__entangled_event_reading, moderate, 0.5).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
