% ============================================================================
% CONSTRAINT STORY: copyright_constitutional_mandate__public_scaffold_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_copyright_constitutional_mandate__public_scaffold_reading, []).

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
    narrative_ontology:measurement_basis/2,
    narrative_ontology:coordination_type/2,
    constraint_indexing:constraint_classification/3,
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
 *   constraint_id: copyright_constitutional_mandate__public_scaffold_reading
 *   human_readable: Progress Clause as public-domain scaffold (limited monopoly for public enrichment)
 *   domain: intellectual_property/constitutional_law/political_economy
 *
 * SUMMARY:
 *   The Progress Clause empowers Congress to promote the progress of science
 *   and useful arts by securing for limited times exclusive rights to
 *   authors. This constraint is the public_scaffold_reading of that kernel:
 *   the exclusive right is a means, the growth of the public domain is the
 *   end, and the time limit is the mechanism that returns works to common
 *   use. The reading does not deny that copyright funds creation; it denies
 *   that funding creation is the clause's final purpose. On this reading the
 *   standing arrangement (life plus seventy, ninety-five years for works made
 *   for hire, anti-circumvention rules, platform-based enforcement) has
 *   inverted means and end: each time the limit comes due it has been
 *   extended, and the inflow to the public domain has been repeatedly
 *   postponed while the authority describes every extension as an incentive
 *   measure. The same clause read as a property mandate or as a zone of
 *   legislative discretion is a different constraint with a different
 *   epsilon; the three readings are linked as a family rather than merged
 *   (see network.dual_formulation_note).
 *
 * KEY AGENTS:
 *   - congress_and_copyright_office: agenda setter (institutional/national/constrained) - sets terms and exceptions under treaty constraints
 *   - rights_holding_publishers: primary beneficiary and the seat where gains accrue (institutional/global/arbitrage)
 *   - public_domain: beneficiary, non-agent (powerless/universal/trapped) - collects nothing, grows only on expiration
 *   - working_authors_and_artists: beneficiary with a payer side (moderate/national/constrained) - first owner, usually assigns
 *   - follow_on_creators: payer (moderate/global/constrained) - clearance costs and fair-use uncertainty
 *   - students_and_researchers: payer (powerless/global/constrained) - consume licensed works at set prices
 *   - archives_and_libraries: payer and beneficiary (organized/national/constrained) - stewards of the eventual public domain
 *   - print_disabled_readers: excluded (powerless/global/constrained) - access rests on a negotiated exception
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(copyright_constitutional_mandate__public_scaffold_reading, 0.42).
domain_priors:suppression_score(copyright_constitutional_mandate__public_scaffold_reading, 0.48).
domain_priors:theater_ratio(copyright_constitutional_mandate__public_scaffold_reading, 0.52).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(copyright_constitutional_mandate__public_scaffold_reading, extractiveness, 0.42).
narrative_ontology:constraint_metric(copyright_constitutional_mandate__public_scaffold_reading, suppression_requirement, 0.48).
narrative_ontology:constraint_metric(copyright_constitutional_mandate__public_scaffold_reading, theater_ratio, 0.52).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(copyright_constitutional_mandate__public_scaffold_reading, accessibility_collapse, 0.35).
narrative_ontology:constraint_metric(copyright_constitutional_mandate__public_scaffold_reading, resistance, 0.5).

% --- Constraint claim ---
narrative_ontology:constraint_claim(copyright_constitutional_mandate__public_scaffold_reading, scaffold).
narrative_ontology:human_readable(copyright_constitutional_mandate__public_scaffold_reading, "Progress Clause as public-domain scaffold (limited monopoly for public enrichment)").
narrative_ontology:topic_domain(copyright_constitutional_mandate__public_scaffold_reading, "intellectual_property/constitutional_law/political_economy").

domain_priors:requires_active_enforcement(copyright_constitutional_mandate__public_scaffold_reading).
narrative_ontology:has_sunset_clause(copyright_constitutional_mandate__public_scaffold_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(copyright_constitutional_mandate__public_scaffold_reading, 'c451f071-f015-4b93-80aa-544898b790b9').
narrative_ontology:cs_kernel_codification('c451f071-f015-4b93-80aa-544898b790b9', fixed_text).
narrative_ontology:cs_authority_grounding('c451f071-f015-4b93-80aa-544898b790b9', lineage).
narrative_ontology:cs_interpretation_layer_present('c451f071-f015-4b93-80aa-544898b790b9').
narrative_ontology:cs_reading_relation('c451f071-f015-4b93-80aa-544898b790b9', copyright_constitutional_mandate__corporate_enclosure_reading, coexists_with).
narrative_ontology:cs_reading_relation('c451f071-f015-4b93-80aa-544898b790b9', copyright_constitutional_mandate__judicial_ambiguity_reading, influences).
narrative_ontology:cs_axiom('c451f071-f015-4b93-80aa-544898b790b9', foundational, public_domain_enrichment_is_the_constitutional_end).
narrative_ontology:cs_axiom_status(public_domain_enrichment_is_the_constitutional_end, holdable).
narrative_ontology:cs_axiom_grounding('c451f071-f015-4b93-80aa-544898b790b9', public_domain_enrichment_is_the_constitutional_end, conventional).
narrative_ontology:cs_axiom('c451f071-f015-4b93-80aa-544898b790b9', secondary, monopoly_term_must_track_incentive_necessity).
narrative_ontology:cs_axiom_status(monopoly_term_must_track_incentive_necessity, holdable).
narrative_ontology:cs_axiom_grounding('c451f071-f015-4b93-80aa-544898b790b9', monopoly_term_must_track_incentive_necessity, instrumental).
narrative_ontology:cs_reference_frame('c451f071-f015-4b93-80aa-544898b790b9', limited_monopoly_for_public_enrichment).
narrative_ontology:cs_drift_state('c451f071-f015-4b93-80aa-544898b790b9', contemporary_extension_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('c451f071-f015-4b93-80aa-544898b790b9', '').
narrative_ontology:cs_kernel_id(copyright_constitutional_mandate__public_scaffold_reading, copyright_constitutional_mandate).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(copyright_constitutional_mandate__public_scaffold_reading, public_domain).
narrative_ontology:constraint_beneficiary(copyright_constitutional_mandate__public_scaffold_reading, rights_holding_publishers).
narrative_ontology:constraint_beneficiary(copyright_constitutional_mandate__public_scaffold_reading, working_authors_and_artists).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(copyright_constitutional_mandate__public_scaffold_reading, archives_and_libraries).
narrative_ontology:constraint_victim(copyright_constitutional_mandate__public_scaffold_reading, working_authors_and_artists).
narrative_ontology:constraint_victim(copyright_constitutional_mandate__public_scaffold_reading, follow_on_creators).
narrative_ontology:constraint_victim(copyright_constitutional_mandate__public_scaffold_reading, students_and_researchers).
narrative_ontology:constraint_victim(copyright_constitutional_mandate__public_scaffold_reading, archives_and_libraries).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Sets the term, the exceptions, and the registration machinery. It has extended the term repeatedly (1831, 1909, 1976, 1998) and has never shortened it, describing each extension as an incentive measure while leaving the constitutional limitation to courts that defer. Its own freedom of action is constrained by treaty minimums (Berne, TRIPS, WCT) and by the concentrated industry that funds campaigns, while the beneficiaries of a shorter term are diffuse.
narrative_ontology:constraint_stakeholder(copyright_constitutional_mandate__public_scaffold_reading, congress_and_copyright_office, agenda_setter,
    institutional, generational, constrained, national).

% Hold the economically valuable rights, frequently through assignment and work-for-hire rather than authorship. Collect licence revenue from platforms, libraries, schools, and follow-on creators; advocate for extension; litigate against uses that test the boundary. Exit is easy for them: they can shift where works are registered and released, and choose which catalogues to exploit.
narrative_ontology:constraint_stakeholder(copyright_constitutional_mandate__public_scaffold_reading, rights_holding_publishers, beneficiary,
    institutional, generational, arbitrage, global).

% Not an actor: the shared stock of expression free for anyone to use once terms expire. It collects nothing and lobbies for nothing, yet the arrangement's stated purpose is its growth. It grows only when terms actually expire, and retroactive extension plus the absence of formalities has repeatedly shrunk its inflow.
narrative_ontology:constraint_stakeholder(copyright_constitutional_mandate__public_scaffold_reading, public_domain, beneficiary,
    powerless, civilizational, trapped, universal).
narrative_ontology:stakeholder_non_agent(copyright_constitutional_mandate__public_scaffold_reading, public_domain).

% Create the works the system exists to elicit. They are first owners of the right, but typically assign it to a publisher or employer for distribution and keep a small royalty share. They gain when they retain the right and pay when they must license their own influences and source materials. Exit is constrained: giving up the right means giving up the income attached to it, and open licensing trades income for reach.
narrative_ontology:constraint_stakeholder(copyright_constitutional_mandate__public_scaffold_reading, working_authors_and_artists, beneficiary,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(copyright_constitutional_mandate__public_scaffold_reading, working_authors_and_artists, payer).

% Remixers, documentary makers, translators, teachers preparing materials, and developers building on existing expression. They must clear rights, retain counsel, or rely on fair use, whose boundaries are uncertain and expensive to litigate. They carry licence costs and the risk of statutory damages; their alternative is to use older or openly licensed work, which narrows what they can make.
narrative_ontology:constraint_stakeholder(copyright_constitutional_mandate__public_scaffold_reading, follow_on_creators, payer,
    moderate, biographical, constrained, global).

% Consume the works the right covers: textbooks, journals, films, datasets. They pay prices set well above copying costs, and their institutions pay licence fees on their behalf. They gain from the public domain and from exceptions, and their library's access is fixed by licences they cannot negotiate. Exit is constrained: the required reading is whatever the syllabus and the journal system license.
narrative_ontology:constraint_stakeholder(copyright_constitutional_mandate__public_scaffold_reading, students_and_researchers, payer,
    powerless, biographical, constrained, global).

% Preserve and lend the works and steward much of what will eventually become the public domain. They pay licence fees for digital access, absorb the cost of clearing orphan works, and depend on exceptions (first sale, preservation, interlibrary loan) that rights-holders periodically contest. They are the institution closest to the public domain's interest, but they cannot shorten terms unilaterally.
narrative_ontology:constraint_stakeholder(copyright_constitutional_mandate__public_scaffold_reading, archives_and_libraries, payer,
    organized, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(copyright_constitutional_mandate__public_scaffold_reading, archives_and_libraries, beneficiary).

% Depend on accessible formats that rights-holders control. For decades their access was a matter of charity; now it rests on a negotiated treaty exception that only some countries implement. They sit outside the agenda that sets terms and exceptions, and their needs are handled as a carve-out rather than as part of the purpose.
narrative_ontology:constraint_stakeholder(copyright_constitutional_mandate__public_scaffold_reading, print_disabled_readers, excluded,
    powerless, biographical, constrained, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(copyright_constitutional_mandate__public_scaffold_reading, rights_holding_publishers).
narrative_ontology:fixing_cost_class(copyright_constitutional_mandate__public_scaffold_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Solves the funding problem for expressive works whose copying cost is near zero: it secures a time-limited exclusive right so authors and their investors can recoup production costs, while the same time limit is meant to return works to the common stock where anyone may build on them without clearance. It coordinates investment, attribution, and eventual common access to expression.
% TRANSFER_FUNCTION: Moves control over expression, and the licence revenue that follows from it, from creators and users toward whoever holds the rights at a given moment, often publishers and studios rather than the author, through assignment and work-for-hire. The reading's own account of the intended transfer is the later one: after a limited term, control moves from private holders into the public domain. The reading's complaint is that the second transfer has slowed while the first is immediate.
% ABSENT_VOICES: The future public, which has no lobby in term-extension hearings; the authors of orphan and dormant-catalogue works whose wishes cannot be consulted; users in other countries whose access is set by treaty without representation; and print-disabled readers, whose access has depended on a narrow negotiated exception rather than on the clause's purpose. They pair with the excluded seat and with the non-agent public-domain seat.
% DISAPPEARANCE_RATIONALE: Publishing, film financing, library acquisition, platform licensing, and authors' contracts are all organized around exclusive rights; if those vanished overnight the arrangements would reorganize within the year (toward patronage, commissions, open licensing, or public funding), and the public domain would expand immediately. Under this reading the world would rearrange in the direction of the stated end, which is precisely the reading's point about means and end.
% FOUNDING_PROBLEM: Cheap reproduction made it hard for authors and investors to recoup the cost of creating a work once it was published, while a work once printed could be reprinted by anyone; the arrangement secured a limited exclusive right so creation could be funded, with the residual eventually going to the public.
% FOUNDING_PROBLEM_CORROBORATION: Rights-holders and the Copyright Office attest that the incentive problem is still live and that strong rights are necessary to it. Outside the benefiting parties, public-domain and open-access advocates, library associations, and economic studies of term extension attest that the problem was answered at far shorter terms and that present length serves rent preservation. No seat can attest its own genealogy; the two attestations disagree about whether the problem the arrangement is solving is still the original one.
narrative_ontology:disappearance_verdict(copyright_constitutional_mandate__public_scaffold_reading, world_rearranges).
narrative_ontology:founding_problem_status(copyright_constitutional_mandate__public_scaffold_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(copyright_constitutional_mandate__public_scaffold_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(copyright_constitutional_mandate__public_scaffold_reading, 'none', 1).
narrative_ontology:epsilon_provenance(copyright_constitutional_mandate__public_scaffold_reading, 0.42, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(copyright_constitutional_mandate__public_scaffold_reading_tests).
:- end_tests(copyright_constitutional_mandate__public_scaffold_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate rather than low: by this reading's own measure, licence prices sit well above copying costs, terms run far past any demonstrated incentive need, and clearance costs fall on follow-on creators. It is not near the top because the arrangement does produce something the reading values: a functioning market in works, attribution, and a real if slow flow into the public domain. Suppression is moderate (0.48): enforcement is backed by statutory damages, injunctions, criminal penalties, and platform filtering, but alternatives (older works, open licences, exceptions, public-domain editions) remain available. Theater is above one half at the end of the interval (0.52): an increasing share of the apparatus (term-extension advocacy, digital locks, takedown processing of non-infringing material) defends the revenue position rather than serving the stated purpose. Accessibility collapse is low-ish (0.35) because alternatives do not vanish once the constraint is understood; resistance is moderate (0.5) because open-access, remix, library, and fair-use constituencies actively contest it. The series share one time grid (1710, 1790, 1909, 1976, 1998, 2024) so every metric is authored at every examined point; the trajectory is monotone drift, not a cycle.
 *
 * PERSPECTIVAL GAP:
 *   From the rights-holder and agenda-setter seats the arrangement is a working property system that funds a large industry and distributes works widely; from those seats the extraction measured here is the price of a service. From the follow-on creator, student, and library seats the same rules are a toll booth and a permissions queue. The public-domain seat neither collects nor objects, but it is the seat the clause names and the one with no lobby. The engine computes these seat differences from power, exit options, and beneficiary structure; the reading's claim does not decide them.
 *
 * DIRECTIONALITY LOGIC:
 *   rights_holding_publishers is declared a beneficiary: it holds the rights by assignment and work-for-hire, collects licence revenue, and can move works between jurisdictions (exit: arbitrage), so d sits near the beneficiary end. working_authors_and_artists is a beneficiary with a payer side: first owners who commonly assign and who must clear their own influences, so d is nearer the middle. public_domain is a non-agent beneficiary that captures nothing; it is listed because the reading's stated purpose is its growth, not because it collects. The cost-bearing seats (follow_on_creators, students_and_researchers, archives_and_libraries) are authored as payers, not as victims: this reading treats copyright as a coordination regime whose costs are the intended price of the incentive, and whether those seats are extraction targets or coordination participants is left open in the omega payer_or_victim_ambiguity. No directionality override is declared: the derivation from beneficiary structure and exit options is the accurate description, and its one bluntness (overrides key on power atom, not agent) is documented in that omega.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate question is whether the incentive mandate is dead and the arrangement persists for rent, or whether it is alive and merely mis-tuned. The scaffold reading asserts the second: the sunset is real on paper (limited times) but has been deferred at every opportunity. If the marginal incentive of the added decades is near zero (omega marginal_incentive_of_extended_term), the arrangement is closer to a piton-like residue of a once-coherent scaffold, with the public bearing diffuse costs and rights-holders concentrated gains. If the incentive remains effective, the arrangement is a scaffold with a delayed sunset and the extraction metric reflects a real price. The classification does not pre-judge it: the claim is scaffold, the metrics are authored independently, and the divergence between them is the measurement.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_contest,
    'This story is one reading of kernel copyright_constitutional_mandate; how much of the measured structure belongs to the clause and how much to the reading?',
    'Compare the three readings'' stories for the same kernel (corporate_enclosure_reading, judicial_ambiguity_reading, public_scaffold_reading). Structural elements shared by all three belong to the kernel; elements that differ belong to the reading.',
    'If the beneficiary structure (rights-holding intermediaries as the effective gain-flow seat) appears in all three readings, it is a feature of the standing arrangement rather than of this reading''s lens; if it appears only here, it is lens-dependent.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(kernel_reading_contest, conceptual, 'Kernel-versus-reading attribution of the measured structure.').

omega_variable(
    incentive_vs_enrichment_purpose,
    'Is the constitutional purpose of copyright the incentive to authors or the enrichment of the public domain?',
    'Historical reading of the Progress Clause debates and the early statutes (short terms, formalities), plus doctrinal analysis of cases that treat the public domain as the clause''s object.',
    'If incentive is the purpose, term length is judged by efficacy at eliciting works; if enrichment is the purpose, any term beyond what elicits works is constitutionally suspect and the enclosure reading loses its premise.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(incentive_vs_enrichment_purpose, conceptual, 'Which end the clause''s means serve.').

omega_variable(
    marginal_incentive_of_extended_term,
    'How much additional creation does the term beyond the first decades actually elicit?',
    'Economic studies comparing creation rates across jurisdictions and terms; natural experiments from works entering the public domain; publisher catalogue analysis of revenue by age of work.',
    'If marginal incentive is near zero for the added decades, the extraction measured in the later term is rent rather than coordination cost, and the scaffold''s sunset is overdue rather than pending.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(marginal_incentive_of_extended_term, empirical, 'Whether the later term pays for itself in creation.').

omega_variable(
    payer_or_victim_ambiguity,
    'Are the cost-bearing seats (follow-on creators, students and researchers, libraries) extraction targets or participants in a coordination cost?',
    'Per-seat directionality analysis: compare what each seat receives (access, exception, revenue) with what it pays. The engine settles the structural side from exit options and beneficiary structure; the normative answer may remain contested.',
    'If they are targets, the arrangement computes toward tangled_rope or snare at those seats despite the reading''s scaffold claim; if participants, the scaffold claim holds and the extraction metric reflects the price of coordination.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(payer_or_victim_ambiguity, conceptual, 'Whether cost-bearing seats are extraction targets or coordination participants.').

omega_variable(
    public_domain_measurement,
    'How is the enrichment of the public domain measured, and is the arrangement achieving it?',
    'Count works entering the public domain per year, access and reuse statistics, and the share of cultural output available without clearance.',
    'If inflow slowed while terms lengthened, the stated end is being defeated by the means, supporting the reading''s critique; if inflow is robust, the scaffold is functioning.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(public_domain_measurement, empirical, 'Whether the stated purpose is being achieved.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(copyright_constitutional_mandate__public_scaffold_reading, 1710, 2024).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(copy_tr_t1710, copyright_constitutional_mandate__public_scaffold_reading, theater_ratio, 1710, 0.15).
narrative_ontology:measurement_basis(copy_tr_t1710, observed).
narrative_ontology:measurement(copy_tr_t1790, copyright_constitutional_mandate__public_scaffold_reading, theater_ratio, 1790, 0.16).
narrative_ontology:measurement_basis(copy_tr_t1790, observed).
narrative_ontology:measurement(copy_tr_t1909, copyright_constitutional_mandate__public_scaffold_reading, theater_ratio, 1909, 0.26).
narrative_ontology:measurement_basis(copy_tr_t1909, observed).
narrative_ontology:measurement(copy_tr_t1976, copyright_constitutional_mandate__public_scaffold_reading, theater_ratio, 1976, 0.36).
narrative_ontology:measurement_basis(copy_tr_t1976, observed).
narrative_ontology:measurement(copy_tr_t1998, copyright_constitutional_mandate__public_scaffold_reading, theater_ratio, 1998, 0.46).
narrative_ontology:measurement_basis(copy_tr_t1998, observed).
narrative_ontology:measurement(copy_tr_t2024, copyright_constitutional_mandate__public_scaffold_reading, theater_ratio, 2024, 0.52).
narrative_ontology:measurement_basis(copy_tr_t2024, observed).

% Extraction over time
narrative_ontology:measurement(copy_be_t1710, copyright_constitutional_mandate__public_scaffold_reading, base_extractiveness, 1710, 0.2).
narrative_ontology:measurement_basis(copy_be_t1710, observed).
narrative_ontology:measurement(copy_be_t1790, copyright_constitutional_mandate__public_scaffold_reading, base_extractiveness, 1790, 0.18).
narrative_ontology:measurement_basis(copy_be_t1790, observed).
narrative_ontology:measurement(copy_be_t1909, copyright_constitutional_mandate__public_scaffold_reading, base_extractiveness, 1909, 0.26).
narrative_ontology:measurement_basis(copy_be_t1909, observed).
narrative_ontology:measurement(copy_be_t1976, copyright_constitutional_mandate__public_scaffold_reading, base_extractiveness, 1976, 0.34).
narrative_ontology:measurement_basis(copy_be_t1976, observed).
narrative_ontology:measurement(copy_be_t1998, copyright_constitutional_mandate__public_scaffold_reading, base_extractiveness, 1998, 0.41).
narrative_ontology:measurement_basis(copy_be_t1998, observed).
narrative_ontology:measurement(copy_be_t2024, copyright_constitutional_mandate__public_scaffold_reading, base_extractiveness, 2024, 0.42).
narrative_ontology:measurement_basis(copy_be_t2024, observed).

% Suppression requirement over time
narrative_ontology:measurement(copy_su_t1710, copyright_constitutional_mandate__public_scaffold_reading, suppression_requirement, 1710, 0.15).
narrative_ontology:measurement_basis(copy_su_t1710, observed).
narrative_ontology:measurement(copy_su_t1790, copyright_constitutional_mandate__public_scaffold_reading, suppression_requirement, 1790, 0.2).
narrative_ontology:measurement_basis(copy_su_t1790, observed).
narrative_ontology:measurement(copy_su_t1909, copyright_constitutional_mandate__public_scaffold_reading, suppression_requirement, 1909, 0.25).
narrative_ontology:measurement_basis(copy_su_t1909, observed).
narrative_ontology:measurement(copy_su_t1976, copyright_constitutional_mandate__public_scaffold_reading, suppression_requirement, 1976, 0.32).
narrative_ontology:measurement_basis(copy_su_t1976, observed).
narrative_ontology:measurement(copy_su_t1998, copyright_constitutional_mandate__public_scaffold_reading, suppression_requirement, 1998, 0.42).
narrative_ontology:measurement_basis(copy_su_t1998, observed).
narrative_ontology:measurement(copy_su_t2024, copyright_constitutional_mandate__public_scaffold_reading, suppression_requirement, 2024, 0.48).
narrative_ontology:measurement_basis(copy_su_t2024, observed).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(copyright_constitutional_mandate__public_scaffold_reading, resource_allocation).
narrative_ontology:affects_constraint(copyright_constitutional_mandate__public_scaffold_reading, copyright_constitutional_mandate__corporate_enclosure_reading).
narrative_ontology:affects_constraint(copyright_constitutional_mandate__public_scaffold_reading, copyright_constitutional_mandate__judicial_ambiguity_reading).

% DUAL FORMULATION NOTE:
% This constraint is one of three readings of kernel copyright_constitutional_mandate. The readings share the constitutional text and the standing statutory arrangement but differ in what they take the clause's purpose to be, which changes epsilon and the beneficiary structure. They are linked as a constraint family rather than merged into one story because evaluating the same arrangement through different readings yields different epsilon values, and each reading is a separate constraint under the epsilon-invariance principle.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
