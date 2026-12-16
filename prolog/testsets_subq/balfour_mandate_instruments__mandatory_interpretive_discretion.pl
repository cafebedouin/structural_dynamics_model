% ============================================================================
% CONSTRAINT STORY: balfour_mandate_instruments__mandatory_interpretive_discretion
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_balfour_mandate_instruments__mandatory_interpretive_discretion, []).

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
 *   constraint_id: balfour_mandate_instruments__mandatory_interpretive_discretion
 *   human_readable: Mandatory Interpretive Discretion over the Palestine Mandate
 *   domain: international_law/colonial_administration/state_formation
 *
 * SUMMARY:
 *   The Palestine mandate was conferred at San Remo in 1920 and became
 *   operative in 1923. Its text incorporated the Balfour Declaration in the
 *   preamble and in Articles 2, 4, 6, and 11, while also requiring that the
 *   civil and religious rights of the existing population not be prejudiced
 *   and that self-governing institutions be developed. The same instrument
 *   therefore carried obligations that pull against each other, and it
 *   assigned their day-to-day meaning to the mandatory power, with only an
 *   advisory commission above it. This constraint is the
 *   interpretive-discretion reading of that authority: what governs the
 *   territory is not a settled meaning of the articles but the British
 *   administration's authority to decide their meaning case by case, without
 *   external review. The policy record shows the discretion operating under
 *   an unchanged text: facilitation in the 1920s; restriction after the 1929
 *   riots and the 1930 Passfield paper; reversal in the 1931 MacDonald
 *   letter; a new legal structure after the 1936-39 revolt; the 1939 White
 *   Paper's cap on immigration and land transfer; and the abandonment of that
 *   paper after the war. In each swing the party that decided was also the
 *   party that held the courts, the land registry, the immigration schedule,
 *   and the garrison.
 *
 * KEY AGENTS:
 *   - british_mandatory_administration: agenda setter (institutional/arbitrage) holds interpretation, courts, land registry, immigration schedule, and the garrison
 *   - zionist_agency_leadership: beneficiary in favorable periods (organized/constrained), target after 1939
 *   - arab_higher_committee: organized payer (organized/constrained), denied standing as a consenting party
 *   - palestinian_arab_peasantry: primary target seat (powerless/trapped), bears land and tenancy consequences
 *   - european_jewish_refugees: target of the quota (powerless/trapped)
 *   - palestinian_notable_landowning_class: patronage recipient and land seller (moderate/mobile)
 *   - permanent_mandates_commission: analytical observer (analytical/analytical), advisory only
 *   - league_of_nations_council: formal authorizer (institutional/constrained)
 *   - mandate_security_forces: enforcer (organized/constrained)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(balfour_mandate_instruments__mandatory_interpretive_discretion, 0.58).
domain_priors:suppression_score(balfour_mandate_instruments__mandatory_interpretive_discretion, 0.72).
domain_priors:theater_ratio(balfour_mandate_instruments__mandatory_interpretive_discretion, 0.48).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(balfour_mandate_instruments__mandatory_interpretive_discretion, extractiveness, 0.58).
narrative_ontology:constraint_metric(balfour_mandate_instruments__mandatory_interpretive_discretion, suppression_requirement, 0.72).
narrative_ontology:constraint_metric(balfour_mandate_instruments__mandatory_interpretive_discretion, theater_ratio, 0.48).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(balfour_mandate_instruments__mandatory_interpretive_discretion, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(balfour_mandate_instruments__mandatory_interpretive_discretion, resistance, 0.75).

% --- Constraint claim ---
narrative_ontology:constraint_claim(balfour_mandate_instruments__mandatory_interpretive_discretion, snare).
narrative_ontology:human_readable(balfour_mandate_instruments__mandatory_interpretive_discretion, "Mandatory Interpretive Discretion over the Palestine Mandate").
narrative_ontology:topic_domain(balfour_mandate_instruments__mandatory_interpretive_discretion, "international_law/colonial_administration/state_formation").

domain_priors:requires_active_enforcement(balfour_mandate_instruments__mandatory_interpretive_discretion).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(balfour_mandate_instruments__mandatory_interpretive_discretion, '7199795b-187b-4686-9eae-71fea396f5c5').
narrative_ontology:cs_kernel_codification('7199795b-187b-4686-9eae-71fea396f5c5', fixed_text).
narrative_ontology:cs_authority_grounding('7199795b-187b-4686-9eae-71fea396f5c5', extraction).
narrative_ontology:cs_interpretation_layer_present('7199795b-187b-4686-9eae-71fea396f5c5').
narrative_ontology:cs_reading_relation('7199795b-187b-4686-9eae-71fea396f5c5', balfour_mandate_instruments__jewish_national_home_primacy, coexists_with).
narrative_ontology:cs_reading_relation('7199795b-187b-4686-9eae-71fea396f5c5', balfour_mandate_instruments__dual_obligation_indigenous_rights, influences).
narrative_ontology:cs_axiom('7199795b-187b-4686-9eae-71fea396f5c5', foundational, mandatory_interpretation_is_unreviewable_by_design).
narrative_ontology:cs_axiom_status(mandatory_interpretation_is_unreviewable_by_design, holdable).
narrative_ontology:cs_axiom_grounding('7199795b-187b-4686-9eae-71fea396f5c5', mandatory_interpretation_is_unreviewable_by_design, conventional).
narrative_ontology:cs_axiom('7199795b-187b-4686-9eae-71fea396f5c5', foundational, discretionary_oscillation_allocates_strategic_uncertainty_to_both_communities).
narrative_ontology:cs_axiom_status(discretionary_oscillation_allocates_strategic_uncertainty_to_both_communities, holdable).
narrative_ontology:cs_axiom_grounding('7199795b-187b-4686-9eae-71fea396f5c5', discretionary_oscillation_allocates_strategic_uncertainty_to_both_communities, empirically_contingent).
narrative_ontology:cs_reference_frame('7199795b-187b-4686-9eae-71fea396f5c5', discretionary_trusteeship).
narrative_ontology:cs_drift_state('7199795b-187b-4686-9eae-71fea396f5c5', post_mandate_termination, gap(authority_erosion, severe, true)).
narrative_ontology:cs_created_at('7199795b-187b-4686-9eae-71fea396f5c5', '').
narrative_ontology:cs_kernel_id(balfour_mandate_instruments__mandatory_interpretive_discretion, balfour_mandate_instruments).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(balfour_mandate_instruments__mandatory_interpretive_discretion, british_mandatory_administration).
narrative_ontology:constraint_beneficiary(balfour_mandate_instruments__mandatory_interpretive_discretion, zionist_agency_leadership).
narrative_ontology:constraint_beneficiary(balfour_mandate_instruments__mandatory_interpretive_discretion, palestinian_notable_landowning_class).
narrative_ontology:constraint_victim(balfour_mandate_instruments__mandatory_interpretive_discretion, arab_higher_committee).
narrative_ontology:constraint_victim(balfour_mandate_instruments__mandatory_interpretive_discretion, palestinian_arab_peasantry).
narrative_ontology:constraint_victim(balfour_mandate_instruments__mandatory_interpretive_discretion, european_jewish_refugees).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(balfour_mandate_instruments__mandatory_interpretive_discretion, zionist_agency_leadership).
narrative_ontology:constraint_victim(balfour_mandate_instruments__mandatory_interpretive_discretion, palestinian_notable_landowning_class).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Holds the mandate text, the courts, the land registry, the immigration schedule, and the deciding voice on what the articles require in any dispute. Its officers decide whether a land sale is permitted, how many certificates to issue, whether a disturbance is suppressed as a riot or heard as a grievance, and which community's institutions are recognized. Its authority derives from a League grant it does not expect to be reviewed against, and it can leave the territory when imperial priorities change, as it did in 1948, while those it governs cannot.
narrative_ontology:constraint_stakeholder(balfour_mandate_instruments__mandatory_interpretive_discretion, british_mandatory_administration, agenda_setter,
    institutional, generational, arbitrage, national).

% Conferred the mandate and formally supervises it, but meets as a body of states, several of them imperial powers with mandates of their own. It approves the text, receives annual reports, and could in principle construe the terms, though it almost never rules against a mandatory. Its members' own colonial holdings shape what it is willing to review.
narrative_ontology:constraint_stakeholder(balfour_mandate_instruments__mandatory_interpretive_discretion, league_of_nations_council, agenda_setter,
    institutional, generational, constrained, global).

% Reviews annual reports and petitions forwarded from residents of Palestine. Its members question the mandatory and publish objections that are sometimes sharp, but their opinions are advisory: the Commission cannot order a policy changed, cannot hear witnesses on the ground, and receives only the documents the mandatory chooses to transmit. It is the only body outside Palestine with standing to discuss the mandate's meaning.
narrative_ontology:constraint_stakeholder(balfour_mandate_instruments__mandatory_interpretive_discretion, permanent_mandates_commission, observer,
    analytical, generational, analytical, global).

% The garrison, police, gendarmerie, and special courts that carry the administration's decisions into effect: escorting immigration officers, guarding the land registry, enforcing curfews and collective fines, and putting down the disturbances of 1920, 1921, 1929, 1936-39, and 1945-48. Its officers often disagree with London, and its force must hold two communities who each accuse it of favoring the other.
narrative_ontology:constraint_stakeholder(balfour_mandate_instruments__mandatory_interpretive_discretion, mandate_security_forces, agenda_setter,
    organized, immediate, constrained, national).

% Recognized under Article 4 as the public body advising the administration on building the Jewish national home, it runs schools, rabbinical courts, immigration offices, and a labor economy, and it gains when the mandatory reads the mandate expansively: certificates issued, land transfers approved, its status treated as quasi-official. When the reading contracts, as with the 1930 Passfield paper and the 1939 White Paper, the same text yields the opposite policy, and its available responses are protest, illegal immigration, or force.
narrative_ontology:constraint_stakeholder(balfour_mandate_instruments__mandatory_interpretive_discretion, zionist_agency_leadership, beneficiary,
    organized, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(balfour_mandate_instruments__mandatory_interpretive_discretion, zionist_agency_leadership, payer).

% The Arab political leadership that treated mandate institutions as illegitimate, boycotting the proposed Legislative Council, and bore the consequences: leaders imprisoned, exiled, or banned, and its 1936 general strike answered with military courts. It argues the Arab case from the text itself (Article 22's self-determination, Article 6's protection of the existing population, Article 2's civil rights) and finds that the mandatory can hear the argument and still decide otherwise.
narrative_ontology:constraint_stakeholder(balfour_mandate_instruments__mandatory_interpretive_discretion, arab_higher_committee, payer,
    organized, biographical, constrained, national).

% Tenant farmers, smallholders, and wage laborers who live on land whose disposition is decided above them: registries, transfer ordinances, and court judgments determine whether they keep their plots or become laborers in citrus groves and the Haifa port. They have no standing to appeal the mandate's interpretation outside the mandatory's own courts, and their protests are answered by police and collective fines.
narrative_ontology:constraint_stakeholder(balfour_mandate_instruments__mandatory_interpretive_discretion, palestinian_arab_peasantry, payer,
    powerless, biographical, trapped, local).

% Jews fleeing persecution in Europe who seek entry to Palestine and find admission set by a discretionary quota: the 1939 White Paper caps it at 75,000 over five years and makes the future depend on Arab consent, while the coast guard turns boats back and the Navy intercepts them. They sit in no negotiation that sets the quota, and their alternatives close as one country after another shuts its doors.
narrative_ontology:constraint_stakeholder(balfour_mandate_instruments__mandatory_interpretive_discretion, european_jewish_refugees, payer,
    powerless, immediate, trapped, continental).

% Landowning families, mayors, and religious notables whose standing depends on the administration's recognition: the Supreme Muslim Council's salaries, tax arrangements, and court patronage are dispensed by the mandatory, and sales of land to Jewish purchase funds bring cash. They can move to Beirut, Cairo, or Jerusalem hotels, and they often negotiate with the same administration their tenants confront. The 1936-39 revolt, which they did not control, weakened their authority.
narrative_ontology:constraint_stakeholder(balfour_mandate_instruments__mandatory_interpretive_discretion, palestinian_notable_landowning_class, beneficiary,
    moderate, biographical, mobile, national).
narrative_ontology:stakeholder_secondary_role(balfour_mandate_instruments__mandatory_interpretive_discretion, palestinian_notable_landowning_class, payer).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(balfour_mandate_instruments__mandatory_interpretive_discretion, british_mandatory_administration).
narrative_ontology:fixing_cost_class(balfour_mandate_instruments__mandatory_interpretive_discretion, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a single legal and administrative order over a shared territory: one court system, land registry, currency, postal service, railway and port, police against communal violence, and a petition forum in which both national movements file claims. The mandate's articles set the terms, and the mandatory decides what they require in each case.
% TRANSFER_FUNCTION: Moves legal certainty and bargaining position from both communities to the mandatory administration: immigration permits, land transfer approvals, public employment, and budget shares are allocated by interpretation rather than by a rule either community can invoke; each swing of interpretation (1922, 1930-31, 1939) also shifts expectations, and sometimes land or employment, between the communities and the administration. Customs and tax revenue flow from the population to the administration.
% ABSENT_VOICES: The Palestinian Arab majority, which never consented to the mandate's terms: the 1919 King-Crane report recorded overwhelming Arab opposition to the Balfour policy, and the mandate was conferred at San Remo without Arab participation. European Jewish refugees, whose admission was set by a quota they could not contest while their alternatives closed. And the Permanent Mandates Commission, which could object in writing but not decide. Each is seated above, but none was in the room where the interpretation was made.
% DISAPPEARANCE_RATIONALE: If the discretion vanished overnight, say because an external body held binding interpretive authority, the mandate's articles would have to be construed by someone outside the mandatory: the immigration schedule, the land transfer rules, and the legal status of the Jewish Agency and the Arab community would rest on a different basis, and the path to partition or to a unitary state would run through a different process. The administration's services would continue; the political trajectory would not.
% FOUNDING_PROBLEM: How to administer a former Ottoman territory under League tutelage toward self-government while implementing the Balfour Declaration's promise of a Jewish national home in a country whose existing population was not consulted and rejected the policy. The mandate assigned the mandatory the task of reconciling the two obligations but provided no neutral arbiter between them.
% FOUNDING_PROBLEM_CORROBORATION: The mandatory's own testimony is inside the benefiting seat, and it attests that the problem had become unworkable (Peel Commission 1937; the 1947 referral to the United Nations). Outside that seat, the Permanent Mandates Commission's annual reports and petition files, the Anglo-American Committee of Inquiry (1946), and UNSCOP (1947) attest that the two obligations could not be reconciled by the mandatory's interpretation. Both national movements attest the problem continues in different forms, each denying the other's reading.
narrative_ontology:disappearance_verdict(balfour_mandate_instruments__mandatory_interpretive_discretion, world_rearranges).
narrative_ontology:founding_problem_status(balfour_mandate_instruments__mandatory_interpretive_discretion, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(balfour_mandate_instruments__mandatory_interpretive_discretion, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(balfour_mandate_instruments__mandatory_interpretive_discretion, 'none', 1).
narrative_ontology:epsilon_provenance(balfour_mandate_instruments__mandatory_interpretive_discretion, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(balfour_mandate_instruments__mandatory_interpretive_discretion_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(balfour_mandate_instruments__mandatory_interpretive_discretion, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(balfour_mandate_instruments__mandatory_interpretive_discretion_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate (0.58): the discretion transferred legal certainty and bargaining position to the mandatory, but it also administered a functioning legal and economic order that both communities used, so the constraint neither purely extorts nor merely coordinates. Suppression is high (0.72) because the arrangement's persistence rested on force and on the closure of meaningful exits far more than on consent: disturbances were suppressed with troops, collective fines, and military courts, and there was no appeal outside the mandatory's system. Theater is substantial (0.48) because the tutelage and self-government claims increasingly did the work of justification while the operative decisions were unilateral: by 1939 the promised institutions did not exist and the White Paper's ten-year independence promise was not delivered. Accessibility collapse (0.55) is moderate: alternatives (sovereignty, external arbitration, mass exit) were blocked but not annihilated, and petitions and revolts remained possible. Resistance (0.75) is high: general strikes, two revolts, illegal immigration, and armed campaigns against the mandatory. The measurement series run on one shared time grid (1920, 1922, 1929, 1933, 1936, 1939, 1945, 1948) so that each metric is authored at every examined point; extractiveness peaks in 1939 with the most unilateral interpretive act and declines only as the authority can no longer be enforced, while suppression peaks in the same years and falls as the garrison is withdrawn.
 *
 * PERSPECTIVAL GAP:
 *   The same discretion computes differently by seat because the seats hold different power and exit options. From the mandatory administration's seat it is trusteeship under a League grant, an administrative necessity for applying a text that pulls in two directions, and the authority is reasonable because someone must decide; the seat is institutional, has arbitrage-grade exit, and is nonetheless the party that captures the policy flexibility. From the Zionist Agency's seat in the 1920s-30s, the discretion appears as a patron: certificates are issued, land transfers approved, its institutions recognized. After 1939 the same seat meets the same authority as a target, and its options (protest, illegal immigration, force) are the options of a constrained agent, not a beneficiary. From the Arab Higher Committee's seat the discretion is a third party that can hear its case and then decide against it, with no appeal; organized but constrained, it cannot leave the system except by revolt or exile. From the peasantry's seat, discretion barely appears as discretion: it arrives as a registry entry, a tax demand, a police line, and the seat is powerless and trapped, so it sits nearest the full-target end. The Commission sees the whole file and can decide nothing.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries map to low d (near the beneficiary end): the mandatory administration sets and enforces the interpretation and captures the policy flexibility; the Zionist Agency is a beneficiary for most of the interval, though its organized-and-constrained position pulls it toward the middle; the notables receive patronage, though the revolt erodes it. Victims map to high d (near the target end): the peasantry and the European refugees are both powerless and trapped and sit closest to full target; the Arab Higher Committee is organized but constrained and sits in the middle-high range. No directionality overrides are authored. Overrides are keyed by power atom, and the seats that most need differentiating share atoms: the Agency and the Arab Higher Committee are both 'organized' but sit on opposite sides, so a single override would wrongly merge them. The beneficiary/victim declarations plus exit options already distinguish the seats, and an override would substitute for structural data rather than correct a misderivation.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether the mandate is coordination that both communities lived within or extraction exercised over them. The reading's answer is that the coordination function is real but separable from the interpretive authority: courts, currency, port, railway, and police are a collective good, while the authority to fix the text's meaning is a one-party court, not a shared forum. The test is counterfactual: if an external body had held binding interpretive power, would the administration have collapsed? If it would not, the coordination and the extraction are distinct and the interpretive constraint is a snare; if it would, they are entangled and the arrangement is better typed tangled_rope. That question is carried as the omega coordination_extraction_separability rather than settled by assertion. The classification also avoids the opposite error: it does not treat the mandatory's real administrative services as evidence of consent, nor does it treat the discretion as the only thing happening in the territory. The mandate as administration and the mandate as interpretive authority are different constraints with different Îµ, and this story is about the second.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_underdetermination,
    'Is the operative constraint the mandate text''s settled meaning, or the mandatory''s unreviewable authority to fix that meaning? This story is one reading of kernel balfour_mandate_instruments (reading: mandatory_interpretive_discretion); sibling readings are jewish_national_home_primacy and dual_obligation_indigenous_rights.',
    'Compare policy under an unchanged text: the 1922 facilitation regime, the 1930 Passfield restriction, the 1931 MacDonald reversal, and the 1939 White Paper. If the text fixes meaning, policy should not swing this far without amendment; if the interpreter fixes meaning, the swings are the constraint operating.',
    'If the text fixes meaning, the snare classification overstates extraction and the primacy or dual-obligation reading better models the constraint; if the interpreter fixes meaning, this reading stands and the sibling readings are positions the mandatory could adopt or discard at will.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_underdetermination, conceptual, 'Whether the kernel''s operative constraint is the text or the interpreter.').

omega_variable(
    coordination_extraction_separability,
    'Is the civil-administration coordination function (courts, currency, port, police) separable from the mandatory''s interpretive authority?',
    'Counterfactual test with an external arbiter: if the Permanent Mandates Commission had binding interpretive power, would the administration have continued to function?',
    'If separable, the discretionary authority is extraction riding on a genuine coordination function and the claim is snare; if inseparable, the whole arrangement is better classified tangled_rope.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(coordination_extraction_separability, conceptual, 'Whether the mandate''s coordination and extraction components are structurally separable.').

omega_variable(
    baseline_land_rights_indeterminacy,
    'Did the mandate''s land regime change the Ottoman-Arab baseline of ownership and tenancy, or merely administer it?',
    'Compare Ottoman Land Code titles with the 1920 Transfer of Land Ordinance, the 1921 amendment, the 1940 Land Transfer Regulations, and sale records disaggregated by seller and buyer community.',
    'If the baseline already allowed alienation and the mandate only codified it, peasant dispossession is less attributable to the mandatory; if the mandate liberalized and then restricted, the oscillation itself is the discretionary extraction and the peasant seat''s directionality toward full target is supported.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(baseline_land_rights_indeterminacy, empirical, 'Whether discretionary land regulation altered or administered the pre-existing baseline.').

omega_variable(
    victim_set_symmetry,
    'Do both communities face the same strategic uncertainty under discretion, or is the uncertainty asymmetric?',
    'Measure the 1939 White Paper''s effects on each seat: land restrictions and an immigration cap favorable to the Arab side''s demands, against an immigration cap that sealed European Jews in Europe while extermination unfolded for the Jewish side.',
    'Asymmetry would push the refugee seat to full target and weaken the symmetric ''both communities'' framing of the beneficiaries and victims; symmetry would keep the organized seats near the middle of the directionality range.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(victim_set_symmetry, empirical, 'Whether strategic uncertainty under discretion was symmetric across the two communities.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(balfour_mandate_instruments__mandatory_interpretive_discretion, 1920, 1948).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(balfour_mandate_discretion_tr_t1920, balfour_mandate_instruments__mandatory_interpretive_discretion, theater_ratio, 1920, 0.15).
narrative_ontology:measurement(balfour_mandate_discretion_tr_t1922, balfour_mandate_instruments__mandatory_interpretive_discretion, theater_ratio, 1922, 0.2).
narrative_ontology:measurement(balfour_mandate_discretion_tr_t1929, balfour_mandate_instruments__mandatory_interpretive_discretion, theater_ratio, 1929, 0.26).
narrative_ontology:measurement(balfour_mandate_discretion_tr_t1933, balfour_mandate_instruments__mandatory_interpretive_discretion, theater_ratio, 1933, 0.3).
narrative_ontology:measurement(balfour_mandate_discretion_tr_t1936, balfour_mandate_instruments__mandatory_interpretive_discretion, theater_ratio, 1936, 0.38).
narrative_ontology:measurement(balfour_mandate_discretion_tr_t1939, balfour_mandate_instruments__mandatory_interpretive_discretion, theater_ratio, 1939, 0.46).
narrative_ontology:measurement(balfour_mandate_discretion_tr_t1945, balfour_mandate_instruments__mandatory_interpretive_discretion, theater_ratio, 1945, 0.47).
narrative_ontology:measurement(balfour_mandate_discretion_tr_t1948, balfour_mandate_instruments__mandatory_interpretive_discretion, theater_ratio, 1948, 0.48).

% Extraction over time
narrative_ontology:measurement(balfour_mandate_discretion_be_t1920, balfour_mandate_instruments__mandatory_interpretive_discretion, base_extractiveness, 1920, 0.38).
narrative_ontology:measurement(balfour_mandate_discretion_be_t1922, balfour_mandate_instruments__mandatory_interpretive_discretion, base_extractiveness, 1922, 0.45).
narrative_ontology:measurement(balfour_mandate_discretion_be_t1929, balfour_mandate_instruments__mandatory_interpretive_discretion, base_extractiveness, 1929, 0.5).
narrative_ontology:measurement(balfour_mandate_discretion_be_t1933, balfour_mandate_instruments__mandatory_interpretive_discretion, base_extractiveness, 1933, 0.52).
narrative_ontology:measurement(balfour_mandate_discretion_be_t1936, balfour_mandate_instruments__mandatory_interpretive_discretion, base_extractiveness, 1936, 0.56).
narrative_ontology:measurement(balfour_mandate_discretion_be_t1939, balfour_mandate_instruments__mandatory_interpretive_discretion, base_extractiveness, 1939, 0.62).
narrative_ontology:measurement(balfour_mandate_discretion_be_t1945, balfour_mandate_instruments__mandatory_interpretive_discretion, base_extractiveness, 1945, 0.6).
narrative_ontology:measurement(balfour_mandate_discretion_be_t1948, balfour_mandate_instruments__mandatory_interpretive_discretion, base_extractiveness, 1948, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(balfour_mandate_discretion_su_t1920, balfour_mandate_instruments__mandatory_interpretive_discretion, suppression_requirement, 1920, 0.3).
narrative_ontology:measurement(balfour_mandate_discretion_su_t1922, balfour_mandate_instruments__mandatory_interpretive_discretion, suppression_requirement, 1922, 0.35).
narrative_ontology:measurement(balfour_mandate_discretion_su_t1929, balfour_mandate_instruments__mandatory_interpretive_discretion, suppression_requirement, 1929, 0.55).
narrative_ontology:measurement(balfour_mandate_discretion_su_t1933, balfour_mandate_instruments__mandatory_interpretive_discretion, suppression_requirement, 1933, 0.5).
narrative_ontology:measurement(balfour_mandate_discretion_su_t1936, balfour_mandate_instruments__mandatory_interpretive_discretion, suppression_requirement, 1936, 0.78).
narrative_ontology:measurement(balfour_mandate_discretion_su_t1939, balfour_mandate_instruments__mandatory_interpretive_discretion, suppression_requirement, 1939, 0.85).
narrative_ontology:measurement(balfour_mandate_discretion_su_t1945, balfour_mandate_instruments__mandatory_interpretive_discretion, suppression_requirement, 1945, 0.76).
narrative_ontology:measurement(balfour_mandate_discretion_su_t1948, balfour_mandate_instruments__mandatory_interpretive_discretion, suppression_requirement, 1948, 0.72).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(balfour_mandate_instruments__mandatory_interpretive_discretion, enforcement_mechanism).
narrative_ontology:affects_constraint(balfour_mandate_instruments__mandatory_interpretive_discretion, balfour_mandate_instruments__jewish_national_home_primacy).
narrative_ontology:affects_constraint(balfour_mandate_instruments__mandatory_interpretive_discretion, balfour_mandate_instruments__dual_obligation_indigenous_rights).

% DUAL FORMULATION NOTE:
% One kernel, three readings: this reading locates the operative constraint in the mandatory's unreviewable interpretive authority; jewish_national_home_primacy locates it in the text's transformative directive; dual_obligation_indigenous_rights locates it in the text's protective obligations. Each reading instantiates a different constraint with its own epsilon, victim set, and failure mode; they are linked as a family rather than averaged into one story.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
