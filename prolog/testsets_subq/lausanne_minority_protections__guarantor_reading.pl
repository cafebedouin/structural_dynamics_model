% ============================================================================
% CONSTRAINT STORY: lausanne_minority_protections__guarantor_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-05
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_lausanne_minority_protections__guarantor_reading, []).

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
    narrative_ontology:suppression_profile/2,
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
 *   constraint_id: lausanne_minority_protections__guarantor_reading
 *   human_readable: Lausanne Minority Protection Guarantee (Guarantor Reading)
 *   domain: international_law/religious_governance/minority_rights
 *
 * SUMMARY:
 *   The Treaty of Lausanne (1923) built a minority-protection regime for the
 *   non-Muslim communities remaining in Turkey after the population exchange,
 *   and reciprocally for the Muslim minority in Greece. This story is about
 *   the guarantor account of that regime: the obligations are internationally
 *   supervised, their interpretation is not the Turkish state's alone, and
 *   guarantor-state diplomacy together with European human rights mechanisms
 *   is the channel through which they are pressed. The channel is thin. The
 *   League of Nations Council named in Article 44 no longer exists, and no
 *   successor institution has compulsory jurisdiction over the regime as a
 *   whole. What remains is a patchwork: bilateral and EU diplomacy,
 *   individual applications to the European Court of Human Rights on
 *   property, legal personality, religious instruction and education, and the
 *   Committee of Ministers' weak execution process. The communities covered
 *   are small and have shrunk under pressure; the institutions that carry
 *   them are legally fragile. The arrangement protects in principle more than
 *   it protects in practice, while the state keeps the administrative
 *   discretion the guarantee was meant to discipline.
 *
 * KEY AGENTS:
 *   - turkish_government: obligated party and domestic administrator (institutional/constrained) â applies general law to the communities and keeps final discretion where external mechanisms are weak
 *   - non_muslim_minority_communities: protected communities (powerless/constrained) â hold the guaranteed rights and bear the uncertainty of their delivery
 *   - ecumenical_patriarchate: institutional claimant (organized/identity_locked) â asserts external standing and cannot relocate its seat
 *   - halki_seminary_clergy_candidates: future clergy without a domestic seminary (powerless/constrained) â absent from the inter-state process
 *   - minority_foundations: property-holding institutions (powerless/trapped) â legal personality contested and property restricted
 *   - western_thrace_muslim_minority: reciprocal protected minority in Greece (powerless/constrained) â its treatment is the counter-lever
 *   - armenian_and_syriac_communities: protected in principle, outside the guarantor channel (powerless/constrained) â no kin-state advocate
 *   - greek_government: guarantor and kin state (institutional/mobile) â invokes the pathway and gains diplomatic capital from it
 *   - european_human_rights_court: external adjudicator (institutional/analytical) â reviews individual applications and cannot enforce the guarantee as such
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(lausanne_minority_protections__guarantor_reading, 0.22).
domain_priors:suppression_score(lausanne_minority_protections__guarantor_reading, 0.2).
domain_priors:theater_ratio(lausanne_minority_protections__guarantor_reading, 0.52).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(lausanne_minority_protections__guarantor_reading, extractiveness, 0.22).
narrative_ontology:constraint_metric(lausanne_minority_protections__guarantor_reading, suppression_requirement, 0.2).
narrative_ontology:constraint_metric(lausanne_minority_protections__guarantor_reading, theater_ratio, 0.52).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(lausanne_minority_protections__guarantor_reading, accessibility_collapse, 0.3).
narrative_ontology:constraint_metric(lausanne_minority_protections__guarantor_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(lausanne_minority_protections__guarantor_reading, scaffold).
narrative_ontology:human_readable(lausanne_minority_protections__guarantor_reading, "Lausanne Minority Protection Guarantee (Guarantor Reading)").
narrative_ontology:topic_domain(lausanne_minority_protections__guarantor_reading, "international_law/religious_governance/minority_rights").

domain_priors:requires_active_enforcement(lausanne_minority_protections__guarantor_reading).
narrative_ontology:has_sunset_clause(lausanne_minority_protections__guarantor_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(lausanne_minority_protections__guarantor_reading, '4532284a-e069-44e0-8564-fad6fb83c030').
narrative_ontology:cs_kernel_codification('4532284a-e069-44e0-8564-fad6fb83c030', fixed_text).
narrative_ontology:cs_authority_grounding('4532284a-e069-44e0-8564-fad6fb83c030', lineage).
narrative_ontology:cs_interpretation_layer_present('4532284a-e069-44e0-8564-fad6fb83c030').
narrative_ontology:cs_reading_relation('4532284a-e069-44e0-8564-fad6fb83c030', lausanne_minority_protections__restrictive_reading, influences).
narrative_ontology:cs_reading_relation('4532284a-e069-44e0-8564-fad6fb83c030', lausanne_minority_protections__expansive_reading, coexists_with).
narrative_ontology:cs_axiom('4532284a-e069-44e0-8564-fad6fb83c030', foundational, lausanne_obligations_are_internationally_guaranteed).
narrative_ontology:cs_axiom_status(lausanne_obligations_are_internationally_guaranteed, holdable).
narrative_ontology:cs_axiom_grounding('4532284a-e069-44e0-8564-fad6fb83c030', lausanne_obligations_are_internationally_guaranteed, conventional).
narrative_ontology:cs_axiom('4532284a-e069-44e0-8564-fad6fb83c030', foundational, domestic_interpretation_is_not_final).
narrative_ontology:cs_axiom_status(domestic_interpretation_is_not_final, holdable).
narrative_ontology:cs_axiom_grounding('4532284a-e069-44e0-8564-fad6fb83c030', domestic_interpretation_is_not_final, conventional).
narrative_ontology:cs_axiom('4532284a-e069-44e0-8564-fad6fb83c030', secondary, league_council_is_the_sole_guarantee_organ).
narrative_ontology:cs_axiom_status(league_council_is_the_sole_guarantee_organ, overridden).
narrative_ontology:cs_axiom_grounding('4532284a-e069-44e0-8564-fad6fb83c030', league_council_is_the_sole_guarantee_organ, conventional).
narrative_ontology:cs_reference_frame('4532284a-e069-44e0-8564-fad6fb83c030', league_guarantee_framework).
narrative_ontology:cs_drift_state('4532284a-e069-44e0-8564-fad6fb83c030', post_league_human_rights_order, gap(authority_erosion, substantial, false)).
narrative_ontology:cs_created_at('4532284a-e069-44e0-8564-fad6fb83c030', '').
narrative_ontology:cs_kernel_id(lausanne_minority_protections__guarantor_reading, lausanne_minority_protections).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(lausanne_minority_protections__guarantor_reading, non_muslim_minority_communities).
narrative_ontology:constraint_beneficiary(lausanne_minority_protections__guarantor_reading, ecumenical_patriarchate).
narrative_ontology:constraint_beneficiary(lausanne_minority_protections__guarantor_reading, western_thrace_muslim_minority).
narrative_ontology:constraint_victim(lausanne_minority_protections__guarantor_reading, minority_foundations).
narrative_ontology:constraint_victim(lausanne_minority_protections__guarantor_reading, halki_seminary_clergy_candidates).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(lausanne_minority_protections__guarantor_reading, non_muslim_minority_communities).
narrative_ontology:constraint_victim(lausanne_minority_protections__guarantor_reading, ecumenical_patriarchate).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the legal order the guarantee is supposed to supervise. It applies general Turkish law to the communities (foundations, schools, clerical residence, legal personality), presents its record as equal citizenship under a secular republic, and argues that the League-era guarantee has lapsed while European courts apply ordinary human-rights standards with a margin of appreciation. Where external mechanisms are weak it keeps final interpretive discretion; it also absorbs international criticism and the occasional adverse judgment.
narrative_ontology:constraint_stakeholder(lausanne_minority_protections__guarantor_reading, turkish_government, agenda_setter,
    institutional, generational, constrained, national).

% Greek Orthodox, Armenian Orthodox, Jewish, Syriac, Catholic and other non-Muslim communities whose schools, places of worship and foundations the Lausanne provisions cover. Their numbers have fallen sharply through emigration under pressure; those who remain hold rights that are internationally guaranteed on paper and domestically administered in practice. Emigration is possible, but it costs community continuity, property and the institutions that make the community persist.
narrative_ontology:constraint_stakeholder(lausanne_minority_protections__guarantor_reading, non_muslim_minority_communities, beneficiary,
    powerless, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(lausanne_minority_protections__guarantor_reading, non_muslim_minority_communities, payer).

% The Greek Orthodox Patriarchate at the Phanar. It claims a universal Orthodox role, but Turkey recognizes neither its legal personality nor its ecumenical title. It speaks in international forums, petitions Strasbourg, and depends on Greek and other guarantor diplomacy. Its seat is historically fixed: relocating would end what it is. Clerical citizenship requirements and the closed seminary bind it in place.
narrative_ontology:constraint_stakeholder(lausanne_minority_protections__guarantor_reading, ecumenical_patriarchate, beneficiary,
    organized, generational, identity_locked, national).
narrative_ontology:stakeholder_secondary_role(lausanne_minority_protections__guarantor_reading, ecumenical_patriarchate, payer).

% People who would train for the Orthodox clergy at the Halki theological school if it were open; it has been closed since 1971 under a general law on private higher education. They study abroad, return to restrictive residence and citizenship conditions, or leave. They have no seat in the diplomatic exchange that decides the school's status.
narrative_ontology:constraint_stakeholder(lausanne_minority_protections__guarantor_reading, halki_seminary_clergy_candidates, payer,
    powerless, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(lausanne_minority_protections__guarantor_reading, halki_seminary_clergy_candidates, excluded).

% Institutions holding the communities' churches, schools and properties. Their legal personality is constrained, property declared in 1936 has been subject to reclaims, and reforms in 2002 and 2008 returned only part. They cannot easily register or dispose of property, and they have no independent political voice; they depend on the same diplomacy as the communities they serve.
narrative_ontology:constraint_stakeholder(lausanne_minority_protections__guarantor_reading, minority_foundations, payer,
    powerless, biographical, trapped, local).

% The Muslim minority of Greece, the reciprocal party of the same treaty structure. It has its own grievances (mufti appointment, association restrictions, school administration), and its treatment is cited by both governments as the measure of the other's compliance. It gains from the guarantee in principle, but its rights are transacted in reciprocity between two states rather than on its own motion.
narrative_ontology:constraint_stakeholder(lausanne_minority_protections__guarantor_reading, western_thrace_muslim_minority, beneficiary,
    powerless, biographical, constrained, regional).

% Communities inside the protected class but outside the guarantor channel: no kin state presses their Lausanne claims the way Greece presses the Patriarchate's. They would have much to say about property, schools and clerical training, but the inter-state and Strasbourg processes are shaped around a different community's institutional claims.
narrative_ontology:constraint_stakeholder(lausanne_minority_protections__guarantor_reading, armenian_and_syriac_communities, excluded,
    powerless, biographical, constrained, national).

% Guarantor and kin state. It raises Patriarchate and minority questions in bilateral and EU diplomacy and supports litigation, while Greece's own treatment of the Western Thrace minority is the counter-lever Turkey cites. It gains diplomatic capital from the issue and can raise or lower the pressure without consulting the communities.
narrative_ontology:constraint_stakeholder(lausanne_minority_protections__guarantor_reading, greek_government, agenda_setter,
    institutional, generational, mobile, national).

% The Strasbourg adjudicator. It reviews individual applications on foundation property, religious instruction and related matters under the European Convention, awards just satisfaction, and leaves the underlying legal structure largely to the respondent state's margin. It does not adjudicate the Lausanne guarantee as such, and its judgments are executed, if at all, through the Committee of Ministers.
narrative_ontology:constraint_stakeholder(lausanne_minority_protections__guarantor_reading, european_human_rights_court, observer,
    institutional, generational, analytical, continental).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(lausanne_minority_protections__guarantor_reading, turkish_government).
narrative_ontology:fixing_cost_class(lausanne_minority_protections__guarantor_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a legally recognized status for the non-Muslim communities of Turkey and the Muslim minority of Greece after the population exchange and the abolition of the millet system: it gives them standing in international law, a reciprocal benchmark for treatment, and an external forum in which grievances can be raised without first persuading the state that administers them.
% TRANSFER_FUNCTION: Moves interpretive authority and diplomatic attention rather than money: from the Turkish state toward international institutions and guarantor capitals, and from the communities toward the states and courts that transact over their status. Where enforcement fails it also moves entitlements (property, education, legal personality) from the community institutions into the state's general law.
% ABSENT_VOICES: The communities are not parties to the inter-state process that decides their status. Armenian and Syriac communities have no kin-state advocate; clergy candidates denied a seminary have no seat; the Muslim minority of Western Thrace appears in Turkish-side discussion mainly as a reciprocity argument; and the Patriarchate speaks as an institution whose legal personality the state does not recognize.
% DISAPPEARANCE_RATIONALE: The communities hold that the Lausanne-specific regime (minority schools, foundation legal basis, reciprocity) would lose its distinct footing and that the international channel would close. The Turkish government and some analysts hold that the regime is largely declaratory and that general human-rights law and domestic statutes already determine outcomes, so little would change. The weak enforcement record supports the second view; the legal distinctness of the Lausanne regime supports the first.
% FOUNDING_PROBLEM: The 1923 settlement left substantial non-Muslim minorities in Turkey and a Muslim minority in Greece after a compulsory population exchange, while the millet system that had organized religious communities was being abolished. The new state's homogenizing project threatened the communities' existence, and no domestic guarantee was credible to them, so the treaty internationalized their protection.
% FOUNDING_PROBLEM_CORROBORATION: The Turkish government attests that the founding problem is solved by equal citizenship and general law; the communities and the Patriarchate attest that it is live. Corroboration from outside the benefiting parties is partial and mixed: the European Court of Human Rights has found violations concerning minority-foundation property (2007-2010), Council of Europe bodies and the US Commission on International Religious Freedom have documented the seminary closure, legal-personality and property restrictions, and independent historians document the pressure record (1934 Thrace events, 1942 capital levy, 1955 riot, 1964 expulsions). None of these attest that the Lausanne guarantee is the operative remedy; they corroborate that the underlying problem persists.
narrative_ontology:disappearance_verdict(lausanne_minority_protections__guarantor_reading, contested).
narrative_ontology:founding_problem_status(lausanne_minority_protections__guarantor_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(lausanne_minority_protections__guarantor_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(lausanne_minority_protections__guarantor_reading, 'none', 1).
narrative_ontology:epsilon_provenance(lausanne_minority_protections__guarantor_reading, 0.22, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(lausanne_minority_protections__guarantor_reading_tests).
:- end_tests(lausanne_minority_protections__guarantor_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored as descriptively true of the guarantee's actual operation, independently of the claimed type. Extractiveness is low (0.22 at the interval end): the guarantee is protective in design and takes little directly from anyone, but it is not zero, because the communities pay in dependence, litigation and uncertainty for a protection that is not deliverable. Suppression is low (0.20): the coercion in the situation belongs to the domestic legal order, not to the guarantee, which suppresses little and enables little. Theater is high (0.52): a large share of supervision is declaratory (reports, resolutions, statements, symbolic visits) while the operative decisions stay domestic. Resistance is substantial (0.60): the Turkish state contests external supervision in doctrine and practice. Accessibility collapse is low (0.30): domestic courts, Strasbourg, diplomacy, reciprocity and emigration all remain available. The series run on one shared grid (0, 20, 40, 60, 80, 100 years since 1923). Extractiveness rises from 0.10 as the League machinery decays and the pressure decades (1934 Thrace events, 1942 capital levy, 1955 riot, 1964 expulsions, 1971 seminary closure) arrive without external remedy, peaks at 0.30 around 1983, and eases to 0.22 as Strasbourg and EU conditionality produce partial remedies. Theater peaks at 0.62 while the guarantee is purely declaratory, falls to 0.45 in the 2000s when adjudication had real effects, and returns to 0.52 as conditionality fades. The guarantee carries a sunset in the conditional sense: its own justification is that it ends when domestic protection becomes credible, and the League-specific mechanism named in the treaty has in fact expired while the obligation has not.
 *
 * PERSPECTIVAL GAP:
 *   Seats compute differently from the same structure. The communities and the Patriarchate hold rights that are internationally guaranteed but domestically administered, and their exit is constrained or identity-locked, so their effective extraction runs near the target end. The Turkish government is duty-bearer and administrator at once: it is the object of the obligations yet keeps the discretion their weak enforcement leaves behind, so it sits asymmetric rather than at either pole. The Greek government is a guarantor with mobile exit: it can raise or drop the issue at low cost to itself. The European Court is an analytical seat with fixed jurisdiction and no enforcement power. The foundations and the clergy candidates are the seats where the guarantee's failure is actually paid.
 *
 * DIRECTIONALITY LOGIC:
 *   The base arrays declare who is protected and who pays. Beneficiaries: the non-Muslim communities, the Patriarchate as their institutional claimant, and the reciprocal Muslim minority of Western Thrace; each receives something from the guarantee (legal standing, protection claims, reciprocity). Victims: the minority foundations, whose legal personality and property are constrained, and the clergy candidates who cannot be trained domestically. Directionality follows: beneficiaries with constrained or identity-locked exit sit near the beneficiary end but not at it, because their costs are real; the foundations and clergy candidates sit near the target end. The Turkish government is declared in neither array; its position is mixed (obligated and advantaged), and no override is authored because a power-atom override would also move the other institutional seats, whose relationships differ. The arrangement's gains are not concentrated in the protected communities: the state keeps the discretion weak enforcement leaves, and the guarantor state keeps the diplomatic capital, which is why the receipt is recorded against the state rather than as diffuse.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem (protecting communities a homogenizing state could absorb) is not dead, but the mandate's machinery is. The guarantee was built for a League system that no longer exists; its successors are partial, so the arrangement survives on institutional inertia and on the legitimacy its protective language supplies. Reading it as pure coordination would mistake protective language for delivered protection; reading it as pure extraction would mistake a genuinely protective legal regime for nothing but cover. The authored type is a support structure with a transitional justification, while the metrics record a high theater ratio and substantial resistance. If the computed seat profile comes out more extractive than the claim, the divergence is the measurement: the guarantee's transitional self-presentation supplies legitimacy to the arrangement it is supposed to supervise, and the receipt of that legitimacy is recorded in gain_flow.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_selector,
    'Which reading of the Lausanne kernel governs its interpretation: international supervision (this story), individual-worship-only with domestic authority, or institutional continuity of pre-1923 governance?',
    'Treaty interpretation under VCLT Articles 31-33 using the travaux preparatoires, subsequent practice by Turkey and the guarantor states, the 1931 PCIJ advisory opinion on the legal personality of communities, and ECtHR jurisprudence on foundation property and religious institutions.',
    'A domestic-authority reading would collapse the external-supervision structure and leave only an interpretive claim of the Turkish legal order; an institutional-continuity reading would give the guarantor pathway substantive content (legal personality, seminary, property) and raise the burden on the state.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_selector, conceptual, 'Committer-axis under-determination: this constraint is one reading (guarantor) of the lausanne_minority_protections kernel, and sibling readings would change the locus of authority and the scope of the protected subject.').

omega_variable(
    enforcement_locus_ambiguity,
    'Does the Article 44 international guarantee survive the League''s dissolution and operate through successor mechanisms (UN Charter, European Convention on Human Rights), or did it lapse with the League?',
    'Subsequent state practice and opinio juris, the handling of minority petitions after 1945, ECtHR dicta touching the Lausanne regime, and archival study of guarantor diplomacy.',
    'If it lapsed, this constraint reduces to the general Convention religious-liberty regime, the reciprocity lever disappears, and the extraction borne by the state is lower than authored; if it survives, Turkey carries distinct treaty obligations enforceable by guarantors.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(enforcement_locus_ambiguity, conceptual, 'Whether the guarantee has a successor enforcement locus or died with its original organ.').

omega_variable(
    echr_compliance_efficacy,
    'Do ECtHR judgments and EU conditionality actually alter Turkish practice on foundation property, legal personality and seminary closure?',
    'Execution-of-judgment dossiers at the Committee of Ministers, before-and-after comparison around the 2008 Foundations Law, and the legislative history of the Halki file.',
    'Low compliance raises the effective theater ratio and the extraction borne by the communities; high compliance lowers both.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(echr_compliance_efficacy, empirical, 'Whether external adjudication translates into domestic change.').

omega_variable(
    guarantor_motive,
    'Is guarantor-state diplomacy aimed at protecting the communities or at extracting leverage in bilateral and EU relations?',
    'Correlate diplomatic activity with unrelated bilateral disputes and with community requests; compare kin-state attention across communities with and without a kin state.',
    'If leverage dominates, the receipt moves from the obligated state to the guarantor states and the communities are hostages rather than protected parties; if protection dominates, the arrangement is closer to genuine coordination.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(guarantor_motive, empirical, 'Whether the guarantor channel serves protection or bargaining.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(lausanne_minority_protections__guarantor_reading, 0, 100).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(laus_tr_t0, lausanne_minority_protections__guarantor_reading, theater_ratio, 0, 0.25).
narrative_ontology:measurement(laus_tr_t20, lausanne_minority_protections__guarantor_reading, theater_ratio, 20, 0.42).
narrative_ontology:measurement(laus_tr_t40, lausanne_minority_protections__guarantor_reading, theater_ratio, 40, 0.55).
narrative_ontology:measurement(laus_tr_t60, lausanne_minority_protections__guarantor_reading, theater_ratio, 60, 0.62).
narrative_ontology:measurement(laus_tr_t80, lausanne_minority_protections__guarantor_reading, theater_ratio, 80, 0.45).
narrative_ontology:measurement(laus_tr_t100, lausanne_minority_protections__guarantor_reading, theater_ratio, 100, 0.52).

% Extraction over time
narrative_ontology:measurement(laus_be_t0, lausanne_minority_protections__guarantor_reading, base_extractiveness, 0, 0.1).
narrative_ontology:measurement(laus_be_t20, lausanne_minority_protections__guarantor_reading, base_extractiveness, 20, 0.16).
narrative_ontology:measurement(laus_be_t40, lausanne_minority_protections__guarantor_reading, base_extractiveness, 40, 0.24).
narrative_ontology:measurement(laus_be_t60, lausanne_minority_protections__guarantor_reading, base_extractiveness, 60, 0.3).
narrative_ontology:measurement(laus_be_t80, lausanne_minority_protections__guarantor_reading, base_extractiveness, 80, 0.26).
narrative_ontology:measurement(laus_be_t100, lausanne_minority_protections__guarantor_reading, base_extractiveness, 100, 0.22).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(lausanne_minority_protections__guarantor_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(lausanne_minority_protections__guarantor_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(lausanne_minority_protections__guarantor_reading, lausanne_minority_protections__restrictive_reading).
narrative_ontology:affects_constraint(lausanne_minority_protections__guarantor_reading, lausanne_minority_protections__expansive_reading).

% DUAL FORMULATION NOTE:
% The Lausanne minority-protection kernel is decomposed into readings that share a referent but differ in what identifies the protected right, so each is a separate constraint with its own extractiveness rather than one story with a measurement parameter. This member is the guarantor reading: external supervision as the locus of authority. The restrictive member locates authority domestically and narrows the protected subject; the expansive member keeps the pre-1923 institutional subject in view.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
