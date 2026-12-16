% ============================================================================
% CONSTRAINT STORY: ip_category_emergence__first_holding_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_ip_category_emergence__first_holding_reading, []).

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
 *   constraint_id: ip_category_emergence__first_holding_reading
 *   human_readable: Statutory Author-Right Claimant Set (Statute of Anne, 1710)
 *   domain: legal_philosophy/intellectual_property/historical_jurisprudence
 *
 * SUMMARY:
 *   One reading of the contested kernel ip_category_emergence. Before 1710
 *   the exclusive right to print a book in England was a Stationers' Company
 *   copy: entered in the Hall register, assigned and inherited among
 *   booksellers, enforced by the guild and by the licensing regime. The
 *   Statute of Anne (8 Anne c. 19, 1710) vested 'the Copies of Printed Books
 *   in the Authors or Purchasers of such Copies' for fourteen years,
 *   renewable once, with price control and deposit of nine copies for
 *   libraries. This reading takes the 1710 event to be an OCCUPANCY CHANGE:
 *   the set of legitimate claimants was re-populated (author-as-rights-holder
 *   entered; the guild's perpetual copy left in form), and the enforcement
 *   beneficiary moved with it. It is not the thinkability reading (that
 *   ownable expression first became legally coherent) and not the seam
 *   reading (that the two accounts are independent or a temporal artifact);
 *   those are separate constraints in the same family. Metrics describe the
 *   standing arrangement 1710-1774 as it actually operated: extraction rising
 *   as booksellers capitalized the statutory right through assignment,
 *   suppression peaking in the Chancery perpetual-injunction era, and theater
 *   declining once Donaldson v. Becket (1774) forced doctrine back toward the
 *   statute.
 *
 * KEY AGENTS:
 *   - authors_writers: nominal claimant and beneficiary (moderate/constrained) - the statute vests the right in them, the market takes it from them
 *   - stationers_company_booksellers: agenda setter and effective beneficiary (organized/constrained) - administer the Register, buy the copies, litigate for perpetuity
 *   - provincial_reprinters: target (moderate/arbitrage) - reprint from jurisdictions English injunctions cannot reach
 *   - hack_writers: target (powerless/trapped) - hold the right for a moment, realize none of it
 *   - journeymen_printers: excluded (powerless/trapped) - produce the copies, have no standing in who owns them
 *   - reading_public: beneficiary and payer (moderate/constrained) - the learning rationale's constituency, the monopoly price's bearer
 *   - parliament: enacting authority (institutional/constrained) - the seat that can rewrite the claimant rule
 *   - chancery_courts: adjudicative authority (institutional/constrained) - enforce beyond the term
 *   - house_of_lords: final appellate authority (institutional/constrained) - settles the claimant set in 1774
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(ip_category_emergence__first_holding_reading, 0.55).
domain_priors:suppression_score(ip_category_emergence__first_holding_reading, 0.45).
domain_priors:theater_ratio(ip_category_emergence__first_holding_reading, 0.35).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(ip_category_emergence__first_holding_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(ip_category_emergence__first_holding_reading, suppression_requirement, 0.45).
narrative_ontology:constraint_metric(ip_category_emergence__first_holding_reading, theater_ratio, 0.35).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(ip_category_emergence__first_holding_reading, accessibility_collapse, 0.4).
narrative_ontology:constraint_metric(ip_category_emergence__first_holding_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(ip_category_emergence__first_holding_reading, tangled_rope).
narrative_ontology:human_readable(ip_category_emergence__first_holding_reading, "Statutory Author-Right Claimant Set (Statute of Anne, 1710)").
narrative_ontology:topic_domain(ip_category_emergence__first_holding_reading, "legal_philosophy/intellectual_property/historical_jurisprudence").

domain_priors:requires_active_enforcement(ip_category_emergence__first_holding_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(ip_category_emergence__first_holding_reading, '83a88531-25c4-46bc-a249-86fb5729e0bf').
narrative_ontology:cs_kernel_codification('83a88531-25c4-46bc-a249-86fb5729e0bf', fixed_text).
narrative_ontology:cs_authority_grounding('83a88531-25c4-46bc-a249-86fb5729e0bf', lineage).
narrative_ontology:cs_interpretation_layer_present('83a88531-25c4-46bc-a249-86fb5729e0bf').
narrative_ontology:cs_reading_relation('83a88531-25c4-46bc-a249-86fb5729e0bf', ip_category_emergence__thinkability_reading, coexists_with).
narrative_ontology:cs_reading_relation('83a88531-25c4-46bc-a249-86fb5729e0bf', ip_category_emergence__synchronic_diachronic_seam, influences).
narrative_ontology:cs_axiom('83a88531-25c4-46bc-a249-86fb5729e0bf', foundational, claimant_set_membership_is_the_ip_unit).
narrative_ontology:cs_axiom_status(claimant_set_membership_is_the_ip_unit, holdable).
narrative_ontology:cs_axiom_grounding('83a88531-25c4-46bc-a249-86fb5729e0bf', claimant_set_membership_is_the_ip_unit, conventional).
narrative_ontology:cs_axiom('83a88531-25c4-46bc-a249-86fb5729e0bf', secondary, author_vesting_1710_shifted_the_enforcement_beneficiary).
narrative_ontology:cs_axiom_status(author_vesting_1710_shifted_the_enforcement_beneficiary, holdable).
narrative_ontology:cs_axiom_grounding('83a88531-25c4-46bc-a249-86fb5729e0bf', author_vesting_1710_shifted_the_enforcement_beneficiary, empirically_contingent).
narrative_ontology:cs_reference_frame('83a88531-25c4-46bc-a249-86fb5729e0bf', statutory_claimant_occupancy).
narrative_ontology:cs_drift_state('83a88531-25c4-46bc-a249-86fb5729e0bf', chancery_perpetual_injunction_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('83a88531-25c4-46bc-a249-86fb5729e0bf', '').
narrative_ontology:cs_kernel_id(ip_category_emergence__first_holding_reading, ip_category_emergence).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(ip_category_emergence__first_holding_reading, authors_writers).
narrative_ontology:constraint_beneficiary(ip_category_emergence__first_holding_reading, stationers_company_booksellers).
narrative_ontology:constraint_beneficiary(ip_category_emergence__first_holding_reading, reading_public).
narrative_ontology:constraint_victim(ip_category_emergence__first_holding_reading, hack_writers).
narrative_ontology:constraint_victim(ip_category_emergence__first_holding_reading, provincial_reprinters).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(ip_category_emergence__first_holding_reading, authors_writers).
narrative_ontology:constraint_victim(ip_category_emergence__first_holding_reading, reading_public).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hold the exclusive right to print their own books at law after 1710 and may sue infringers while they retain it. Most sell the copy outright to a bookseller before publication for a lump sum, so the rent the statute creates passes to the buyer while the author carries the risk of an unsold edition; the successful few (Pope's subscription of the Iliad is the extreme case) capture a share, the rest do not. Exit from the arrangement means not publishing through the London trade, which for a professional writer means not being read.
narrative_ontology:constraint_stakeholder(ip_category_emergence__first_holding_reading, authors_writers, beneficiary,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(ip_category_emergence__first_holding_reading, authors_writers, payer).

% Write for booksellers' syndicates by the sheet for a few guineas, without estate or patron; the statutory right they hold for a moment is assigned before the ink dries and they are paid for the manuscript, not the sale. Debt and Grub Street dependence mean the claimant status the Act gives them is never realized, and the visible exit is the Fleet prison.
narrative_ontology:constraint_stakeholder(ip_category_emergence__first_holding_reading, hack_writers, payer,
    powerless, immediate, trapped, local).

% Administer the Register at Stationers' Hall, which the statute makes a condition of suit, and buy copies from authors. They hold the capital sunk in editions and the guild's old seigneurial claim to print; 1710 strips the guild of perpetual copy in form while leaving them the practical market in assignments. They litigate in Chancery for injunctions beyond the term and lobby Parliament for extension, and their estates in copies are what exit would cost them.
narrative_ontology:constraint_stakeholder(ip_category_emergence__first_holding_reading, stationers_company_booksellers, agenda_setter,
    organized, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(ip_category_emergence__first_holding_reading, stationers_company_booksellers, beneficiary).

% Print cheap editions in Edinburgh, Dublin and the colonies where English injunctions do not run, and sell into England where they can. Their business exists because the statutory term keeps London prices high. They are the target of seizure, forfeiture and Chancery bills; jurisdictional distance is their protection and is exactly what the booksellers are trying to close.
narrative_ontology:constraint_stakeholder(ip_category_emergence__first_holding_reading, provincial_reprinters, payer,
    moderate, biographical, arbitrage, regional).

% Get more printed matter, prices nominally controlled (the Act allows a complaint to the House of Commons over unreasonable prices), and the works permanently once the term expires. Until expiry they pay what the monopoly allows, and they are the constituency for the 'Encouragement of Learning' rationale the trade invokes; their only levers are the price complaint and buying reprints.
narrative_ontology:constraint_stakeholder(ip_category_emergence__first_holding_reading, reading_public, beneficiary,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(ip_category_emergence__first_holding_reading, reading_public, payer).

% Set the type and pull the sheets for the masters, with no standing in the question of who owns the copy. Their labor is the physical production of the thing whose property is being settled, and their wages are set in the trade; they petition Parliament in the Act's first years and are answered with prosecutions of their combinations, not with rights.
narrative_ontology:constraint_stakeholder(ip_category_emergence__first_holding_reading, journeymen_printers, excluded,
    powerless, immediate, trapped, local).

% Enacts 8 Anne c. 19, fixing the term at fourteen years renewable once, adding price control and deposit copies for libraries. It is lobbied by the London booksellers for extension, by Scottish booksellers against enforcement, and by the universities for the deposits. Its members can rewrite the claimant rule at will, which makes it the seat where the occupancy settlement is revisable.
narrative_ontology:constraint_stakeholder(ip_category_emergence__first_holding_reading, parliament, agenda_setter,
    institutional, generational, constrained, national).

% Hear the booksellers' bills and treat the author's right as a common-law property protectable beyond the statutory term, granting injunctions against reprinters through the middle of the century. Their practice, more than the statute, determines what the claimant set can actually enforce, and their business and reputation depend on that jurisdiction.
narrative_ontology:constraint_stakeholder(ip_category_emergence__first_holding_reading, chancery_courts, agenda_setter,
    institutional, generational, constrained, national).

% As final appellate seat, decides in Donaldson v. Becket (1774) whether a common-law right survives the Statute of Anne, voting 22-11 against the perpetual claim while affirming the statutory term. The decision fixes the claimant set for a century: the author's right is the statute's creature and the public domain after expiry is real.
narrative_ontology:constraint_stakeholder(ip_category_emergence__first_holding_reading, house_of_lords, agenda_setter,
    institutional, generational, constrained, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(ip_category_emergence__first_holding_reading, stationers_company_booksellers).
narrative_ontology:fixing_cost_class(ip_category_emergence__first_holding_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Establishes a single public register of who may print a given title, so that an edition can be financed, authorized and identified without every printer duplicating every book. It also converts a perpetual guild privilege into a term-limited right with a price-control mechanism and an eventual public domain, paying a time-limited rent for the production of learning.
% TRANSFER_FUNCTION: Moves the exclusive printing right, and the rent it yields, from authors (in whom the statute vests it) to booksellers (who acquire it by assignment), and moves reading copies from the trade to the public at monopoly prices moderated by a statutory complaint procedure. After expiry it moves the work itself into the public domain.
% ABSENT_VOICES: Journeymen printers, who produce the copies and petitioned Parliament in the Act's first years without standing in the question of who owns them; hack writers, who hold the right for a few guineas a sheet; and Irish and Scottish readers, who depended on the cheap reprints the English trade was trying to suppress. They are outside the room because the claimant question was framed as who holds the copy, never as who makes it or who reads it.
% DISAPPEARANCE_RATIONALE: Remove the statutory claimant rule overnight, as in a world where the Licensing Act had simply been revived, and the Stationers' register continues as a perpetual guild monopoly: no public domain after a term, no price complaint, no authorial claimant to assign. The geography of the trade, the Scottish and Irish reprint economy, the price of books, and the existence of a commons in letters all rearrange; that is what makes this a constraint with parties rather than a natural fact.
% FOUNDING_PROBLEM: The 1695 lapse of the Licensing Act ended the Stationers' control of printing without settling who owned a copy, while printers in England, Scotland and Ireland competed freely; booksellers claimed a perpetual common-law right, the public interest claimed cheap printing and learning, and authors claimed a right to their own manuscripts.
% FOUNDING_PROBLEM_CORROBORATION: The booksellers attest that the founding problem was piracy and insecurity of authorial property; Scottish booksellers, the House of Commons price-control clause, and the Lords' 1774 judgment attest that it was perpetual monopoly. Outside the beneficiary set, secondary historiography (Deazley, Rose, Bently) corroborates the contest rather than either side of it, and no party outside the trade was consulted at the time.
narrative_ontology:disappearance_verdict(ip_category_emergence__first_holding_reading, world_rearranges).
narrative_ontology:founding_problem_status(ip_category_emergence__first_holding_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(ip_category_emergence__first_holding_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(ip_category_emergence__first_holding_reading, 'none', 1).
narrative_ontology:epsilon_provenance(ip_category_emergence__first_holding_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(ip_category_emergence__first_holding_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(ip_category_emergence__first_holding_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(ip_category_emergence__first_holding_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Claim and metrics are authored independently. The claim is tangled_rope: the statute solves a real coordination problem (one register, one claimant per title, price control, release into the public domain after a term) while the same structure moves value from readers, reprinters and authors to the booksellers who buy the copies; it requires active enforcement and names both beneficiaries and victims. Extractiveness is 0.55 rather than higher because the term limit, the price complaint to the Commons and the deposit copies are real counterweights to monopoly rent; it is not lower because assignment, not authorship, captured the returns. Suppression is 0.45: the Licensing Act lapsed in 1695 and the Act's penalties are civil, so this is not the coercion regime of the Star Chamber, but registration as a condition of suit, forfeiture of unsold sheets and Chancery injunctions are positive enforcement. Theater 0.35 reflects the widening gap between the 'Encouragement of Learning' preamble and the litigation for perpetual copyright, which peaked in the injunction era and fell after 1774. Accessibility collapse 0.40: alternatives (common-law perpetuity, Scottish reprinting, assignment) stayed live until 1774. Resistance 0.55 from reprinters, readers and finally the appellate judges. All three tracked metrics share one time grid (0, 13, 26, 38, 51, 64), so no row is back-filled from the story-level scalar. The drift state is marked unacknowledged because the Chancery presented its injunctions as common law, not as a departure from the statute.
 *
 * PERSPECTIVAL GAP:
 *   The agenda-setter seat (Stationers' Company booksellers) and the payer seats (hack writers, provincial reprinters) are structurally asymmetric: the same register that gives the setters a clean title and a litigation forum gives the reprinters a seizure risk and the hacks a wage with no residual. Authors sit in a genuinely dual position - the statute names them claimant while the market passes their claim to the bookseller - so their seat computes between the beneficiary and target poles rather than at either. The 1774 Lords decision resolves the gap in the statute's favor, which lowers the setters' practical power after the interval ends.
 *
 * DIRECTIONALITY LOGIC:
 *   Declared beneficiaries are authors_writers (the statute's named claimant), stationers_company_booksellers (receivers of assigned copies) and reading_public (the learning rationale's constituency and the price-control beneficiary); declared victims are hack_writers and provincial_reprinters. Beneficiaries with usable exits sit nearest the beneficiary end; authors with constrained exit sit closer to symmetric because their nominal benefit is transferred before it is realized. Reprinters are targets with arbitrage-grade jurisdictional exits, which dampens their effective extraction relative to trapped hacks. Journeymen printers are excluded rather than targeted: they are kept out of the claimant question entirely.
 *
 * MANDATROPHY ANALYSIS:
 *   The original mandate of the Stationers' copy was to police the press for the Crown, and it died with the Licensing Act in 1695. The booksellers' post-1710 drive for perpetual copyright is the mandatrophic residue: a licensing apparatus maintained after its function ended, dressed as authorial protection. Treating the arrangement as pure extraction (snare) would mislabel the genuine public-goods coordination the statute performs and the real public domain it created; treating it as pure coordination (rope) would mislabel the assignment capture. Tangled rope is the honest seat, and the R5 mismatch test does not fire a zombie flag because the founding problem is contested rather than dead while the disappearance verdict is world_rearranges. Fixing cost is authored prohibitive: the part that was fixed at all required overturning sixty years of Chancery practice by a 22-11 vote after decades of litigation by Scottish booksellers against concentrated London capital, and the assignment capture was never fixed.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_occupancy_vs_category,
    'Is the 1710 event a membership change in an already-occupied claimant set, or the emergence of a new category of ownable expression?',
    'Compare the incidents of the pre-1710 Stationers'' copy (assignment, bequest, Chancery enforcement) with post-1710 practice: if the copy already functioned as transferable property, the change is occupancy; if new incidents appear only after the statute, it is category emergence.',
    'If occupancy, the thinkability reading''s 1710 discontinuity fails and this reading carries the classification; if category, the reverse. It decides which sibling reading describes the same referent.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_occupancy_vs_category, conceptual, 'Kernel contest: occupancy shift versus category emergence at 1710.').

omega_variable(
    assignment_capture_of_authorial_right,
    'How completely did the assignment market transfer the statutory author-right to booksellers, leaving the named claimant with no rent?',
    'Stationers'' Hall assignment entries and Chancery bill books: count suits brought by assignees versus authors, and compare assignment prices with the sale value of editions.',
    'Near-total capture moves the author seat from beneficiary toward payer and concentrates extraction at the booksellers'' seat; partial capture leaves a real authorial benefit and supports the coordination side.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(assignment_capture_of_authorial_right, empirical, 'Whether the author-right reached authors in substance or only in form.').

omega_variable(
    enforcement_beneficiary_shift,
    'After the Licensing Act''s 1695 lapse, did the enforcement apparatus serve the learning rationale or the perpetual-copyright claim?',
    'Trace who brought and paid for suits (Stationers'' Company versus individual booksellers) and the relief sought (statutory penalties versus common-law perpetual injunctions) across 1710-1774.',
    'If enforcement served the perpetual claim, suppression is higher and the coordination story thinner; if it served registration and price control, the coordination function is genuine.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(enforcement_beneficiary_shift, empirical, 'Whose interest the enforcement machinery actually served.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(ip_category_emergence__first_holding_reading, 0, 64).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(ip_c_tr_t0, ip_category_emergence__first_holding_reading, theater_ratio, 0, 0.24).
narrative_ontology:measurement(ip_c_tr_t13, ip_category_emergence__first_holding_reading, theater_ratio, 13, 0.28).
narrative_ontology:measurement(ip_c_tr_t26, ip_category_emergence__first_holding_reading, theater_ratio, 26, 0.34).
narrative_ontology:measurement(ip_c_tr_t38, ip_category_emergence__first_holding_reading, theater_ratio, 38, 0.38).
narrative_ontology:measurement(ip_c_tr_t51, ip_category_emergence__first_holding_reading, theater_ratio, 51, 0.37).
narrative_ontology:measurement(ip_c_tr_t64, ip_category_emergence__first_holding_reading, theater_ratio, 64, 0.35).

% Extraction over time
narrative_ontology:measurement(ip_c_be_t0, ip_category_emergence__first_holding_reading, base_extractiveness, 0, 0.38).
narrative_ontology:measurement(ip_c_be_t13, ip_category_emergence__first_holding_reading, base_extractiveness, 13, 0.44).
narrative_ontology:measurement(ip_c_be_t26, ip_category_emergence__first_holding_reading, base_extractiveness, 26, 0.49).
narrative_ontology:measurement(ip_c_be_t38, ip_category_emergence__first_holding_reading, base_extractiveness, 38, 0.52).
narrative_ontology:measurement(ip_c_be_t51, ip_category_emergence__first_holding_reading, base_extractiveness, 51, 0.54).
narrative_ontology:measurement(ip_c_be_t64, ip_category_emergence__first_holding_reading, base_extractiveness, 64, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(ip_c_su_t0, ip_category_emergence__first_holding_reading, suppression_requirement, 0, 0.4).
narrative_ontology:measurement(ip_c_su_t13, ip_category_emergence__first_holding_reading, suppression_requirement, 13, 0.44).
narrative_ontology:measurement(ip_c_su_t26, ip_category_emergence__first_holding_reading, suppression_requirement, 26, 0.5).
narrative_ontology:measurement(ip_c_su_t38, ip_category_emergence__first_holding_reading, suppression_requirement, 38, 0.52).
narrative_ontology:measurement(ip_c_su_t51, ip_category_emergence__first_holding_reading, suppression_requirement, 51, 0.49).
narrative_ontology:measurement(ip_c_su_t64, ip_category_emergence__first_holding_reading, suppression_requirement, 64, 0.45).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(ip_category_emergence__first_holding_reading, resource_allocation).
narrative_ontology:affects_constraint(ip_category_emergence__first_holding_reading, ip_category_emergence__thinkability_reading).
narrative_ontology:affects_constraint(ip_category_emergence__first_holding_reading, ip_category_emergence__synchronic_diachronic_seam).

% DUAL FORMULATION NOTE:
% Constraint family ip_category_emergence: three readings of one kernel, linked so that contamination or revision in one propagates to the others. first_holding (occupancy) is the rival account to thinkability at the same 1710 referent, and is upstream of the seam question, which asks whether the two are independent or a temporal artifact. They share the referent arrangement but not epsilon - the readings locate the change differently, which is why they are separate constraints rather than one story with a measurement parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
