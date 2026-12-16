% ============================================================================
% CONSTRAINT STORY: hebrew_living_language__native_generation_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_hebrew_living_language__native_generation_reading, []).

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
    narrative_ontology:measurement_basis/2,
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
 *   constraint_id: hebrew_living_language__native_generation_reading
 *   human_readable: Native-Generation Criterion of Hebrew Vitality
 *   domain: linguistic/cultural/commitment-system
 *
 * SUMMARY:
 *   A mass immigration society without a common vernacular, a sacred language
 *   with a millennium and a half of written and liturgical continuity but no
 *   native speaker base, and a modernist ideology equating a nation with a
 *   spoken tongue: the native-generation criterion was the answer the Yishuv
 *   adopted. It held that Hebrew becomes living only when native speakers
 *   produce daily speech generatively, not when communities recite and study
 *   memorized texts. Instituted through the Hebrew kindergarten, Ivrit
 *   b'Ivrit schooling, the Language Committee (1890/1904), the 1913 campaign
 *   against German instruction at the Technion, the 1922 Mandate recognition,
 *   the 1948 state, and the 1953 Academy, it did real coordination work and
 *   secured itself at real cost to the Yiddish-speaking majority,
 *   Ladino-speaking communities, and Arabic-speaking immigrants. It also
 *   could not be reached by its own strict criterion: the first native cohort
 *   was raised by second-language speakers whose Hebrew was assembled from
 *   liturgy, literature, and deliberate reconstruction.
 *
 * KEY AGENTS:
 *   - hebrew_revival_establishment: agenda setter (institutional/arbitrage) - administers the criterion and collects its authority
 *   - zionist_yishuv_institutions: beneficiary and secondary agenda setter (organized/mobile) - gains a nation-building instrument
 *   - ivrit_native_cohort: beneficiary (moderate/constrained) - enjoys authentic-speaker status, identity fused with the collective
 *   - secular_yiddishist_intelligentsia: payer (organized/constrained) - the largest vernacular public, displaced from the public sphere
 *   - haredi_yiddish_communities: payer (organized/identity_locked) - keeps Yiddish at the cost of marginalization
 *   - judezmo_speakers: payer (powerless/trapped) - no institutional place, no exit
 *   - arabic_speaking_immigrants: payer (powerless/constrained) - vernaculars abandoned under absorption pressure
 *   - diaspora_liturgical_scholars: excluded (moderate/constrained) - maintained Hebrew in the register the criterion discounts
 *   - comparative_revitalization_scholars: observer (analytical/analytical) - full structural view, no stake
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(hebrew_living_language__native_generation_reading, 0.52).
domain_priors:suppression_score(hebrew_living_language__native_generation_reading, 0.58).
domain_priors:theater_ratio(hebrew_living_language__native_generation_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(hebrew_living_language__native_generation_reading, extractiveness, 0.52).
narrative_ontology:constraint_metric(hebrew_living_language__native_generation_reading, suppression_requirement, 0.58).
narrative_ontology:constraint_metric(hebrew_living_language__native_generation_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(hebrew_living_language__native_generation_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(hebrew_living_language__native_generation_reading, resistance, 0.4).

% --- Constraint claim ---
narrative_ontology:constraint_claim(hebrew_living_language__native_generation_reading, tangled_rope).
narrative_ontology:human_readable(hebrew_living_language__native_generation_reading, "Native-Generation Criterion of Hebrew Vitality").
narrative_ontology:topic_domain(hebrew_living_language__native_generation_reading, "linguistic/cultural/commitment-system").

domain_priors:requires_active_enforcement(hebrew_living_language__native_generation_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(hebrew_living_language__native_generation_reading, '8330223a-1028-4c9c-80e9-154425e8d2d8').
narrative_ontology:cs_kernel_codification('8330223a-1028-4c9c-80e9-154425e8d2d8', fixed_text).
narrative_ontology:cs_authority_grounding('8330223a-1028-4c9c-80e9-154425e8d2d8', practice).
narrative_ontology:cs_interpretation_layer_present('8330223a-1028-4c9c-80e9-154425e8d2d8').
narrative_ontology:cs_reading_relation('8330223a-1028-4c9c-80e9-154425e8d2d8', hebrew_living_language__liturgical_continuity_reading, forecloses).
narrative_ontology:cs_reading_relation('8330223a-1028-4c9c-80e9-154425e8d2d8', hebrew_living_language__literary_revival_reading, influences).
narrative_ontology:cs_axiom('8330223a-1028-4c9c-80e9-154425e8d2d8', foundational, native_daily_generation_is_the_vitality_criterion).
narrative_ontology:cs_axiom_status(native_daily_generation_is_the_vitality_criterion, holdable).
narrative_ontology:cs_axiom_grounding('8330223a-1028-4c9c-80e9-154425e8d2d8', native_daily_generation_is_the_vitality_criterion, empirically_contingent).
narrative_ontology:cs_axiom('8330223a-1028-4c9c-80e9-154425e8d2d8', foundational, vernacular_transmission_outweighs_liturgical_continuity).
narrative_ontology:cs_axiom_status(vernacular_transmission_outweighs_liturgical_continuity, holdable).
narrative_ontology:cs_axiom_grounding('8330223a-1028-4c9c-80e9-154425e8d2d8', vernacular_transmission_outweighs_liturgical_continuity, instrumental).
narrative_ontology:cs_reference_frame('8330223a-1028-4c9c-80e9-154425e8d2d8', native_vernacular_transmission).
narrative_ontology:cs_drift_state('8330223a-1028-4c9c-80e9-154425e8d2d8', post_revival_sociolinguistics, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('8330223a-1028-4c9c-80e9-154425e8d2d8', '').
narrative_ontology:cs_kernel_id(hebrew_living_language__native_generation_reading, hebrew_living_language).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(hebrew_living_language__native_generation_reading, hebrew_revival_establishment).
narrative_ontology:constraint_beneficiary(hebrew_living_language__native_generation_reading, zionist_yishuv_institutions).
narrative_ontology:constraint_beneficiary(hebrew_living_language__native_generation_reading, ivrit_native_cohort).
narrative_ontology:constraint_victim(hebrew_living_language__native_generation_reading, secular_yiddishist_intelligentsia).
narrative_ontology:constraint_victim(hebrew_living_language__native_generation_reading, haredi_yiddish_communities).
narrative_ontology:constraint_victim(hebrew_living_language__native_generation_reading, judezmo_speakers).
narrative_ontology:constraint_victim(hebrew_living_language__native_generation_reading, arabic_speaking_immigrants).
narrative_ontology:constraint_vindicates(hebrew_living_language__native_generation_reading, vernacular_primacy_thesis).
narrative_ontology:constraint_vindicates(hebrew_living_language__native_generation_reading, intergenerational_transmission_criterion).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% The Hebrew Language Committee (founded 1890, reorganized 1904) and its successor the Academy of the Hebrew Language (1953, by Knesset statute), together with the teachers' seminaries, kindergarten networks, and textbook authors. It coins vocabulary, sets orthography and pronunciation norms, certifies teachers, and adjudicates what counts as correct Hebrew. It does not bear the costs of the criterion it administers: authority over which speech counts as living flows to it, while the costs fall on speakers whose languages the criterion ranks below.
narrative_ontology:constraint_stakeholder(hebrew_living_language__native_generation_reading, hebrew_revival_establishment, agenda_setter,
    institutional, generational, arbitrage, national).

% The political parties, labor federation, and later the Israeli state that invested in Hebrew schooling, publishing, and workplaces. A single shared vernacular gave them a nation-building instrument no diaspora language could supply, and posts in Hebrew education and administration are seats the new language regime rewards. They can shift language policy when it suits them, and have: from the 1913 campaign against German-language instruction at the Technion to the 2018 Nation-State Law.
narrative_ontology:constraint_stakeholder(hebrew_living_language__native_generation_reading, zionist_yishuv_institutions, beneficiary,
    organized, generational, mobile, national).
narrative_ontology:stakeholder_secondary_role(hebrew_living_language__native_generation_reading, zionist_yishuv_institutions, agenda_setter).

% The children raised in Hebrew from the 1900s onward, whose speech became the gold standard of authenticity. They received effortless acquisition, the prestige of being 'real' speakers, and access to every Hebrew institution. Their identity is fused with the language collective, so exit would mean leaving the nation as well as the language; their advantage is real and is tied to a criterion that ranks others below them.
narrative_ontology:constraint_stakeholder(hebrew_living_language__native_generation_reading, ivrit_native_cohort, beneficiary,
    moderate, biographical, constrained, national).

% Yiddish writers, journalists, theater-makers and their readers, the largest Jewish vernacular public of the era. They were told that Yiddish was a foreign diaspora language, faced Hebrew-only schooling and employment in the Yishuv's institutions, and saw their public sphere shrink. They could assimilate into Hebrew at the cost of their audience and inheritance; many did, and the Holocaust later destroyed the demographic base of the alternative.
narrative_ontology:constraint_stakeholder(hebrew_living_language__native_generation_reading, secular_yiddishist_intelligentsia, payer,
    organized, biographical, constrained, national).

% Communities for whom Yiddish is the everyday language and Hebrew the sacred tongue that should not be profaned in daily speech. They were cast as anti-national and foreign by the revival regime and kept Yiddish at the price of institutional marginalization. Exit is unthinkable for them because it would mean abandoning a religiously constituted identity, not merely changing languages.
narrative_ontology:constraint_stakeholder(hebrew_living_language__native_generation_reading, haredi_yiddish_communities, payer,
    organized, generational, identity_locked, national).

% Ladino-speaking Sephardic communities, many of whom already used Hebrew as a spoken lingua franca in the old cities of Jerusalem, Hebron, and Safed. Their Hebrew was traditionally embedded rather than the newly re-generated vernacular the criterion recognized, and their own vernacular was given no institutional place in the new Hebrew order. They had no seat on the language committee and little way to opt their children out of the school system that absorbed them.
narrative_ontology:constraint_stakeholder(hebrew_living_language__native_generation_reading, judezmo_speakers, payer,
    powerless, generational, trapped, national).

% Immigrants from Arabic-speaking (and Aramaic-speaking Kurdish) communities, arriving en masse in the 1950s, absorbed through Hebrew-only schooling, whose vernaculars were treated as markers of a past to be abandoned. Their languages were not taught or supported within the new Hebrew order, and the status hierarchy of the period ranked their communities below the native Hebrew norm. Exit into Hebrew was available; keeping the vernacular for their children was not.
narrative_ontology:constraint_stakeholder(hebrew_living_language__native_generation_reading, arabic_speaking_immigrants, payer,
    powerless, generational, constrained, national).

% Rabbis, paytanim, and yeshiva scholars of the diaspora who composed Hebrew poetry, responsa, and commentary for centuries. The native-generation criterion counts their production as recitation rather than life, so they are not part of the conversation that decides what living Hebrew is. They would argue that the continuity of the language across the diaspora was maintained by them.
narrative_ontology:constraint_stakeholder(hebrew_living_language__native_generation_reading, diaspora_liturgical_scholars, excluded,
    moderate, generational, constrained, global).

% Sociolinguists and historians of language revival who study Hebrew among other cases (Welsh, Catalan, Maori, Cornish) and take testimony from all seats. They neither collect the gains nor bear the costs, and they have the full structural view, which is why they are the seat best able to separate a genuine coordination achievement from a status hierarchy riding on it.
narrative_ontology:constraint_stakeholder(hebrew_living_language__native_generation_reading, comparative_revitalization_scholars, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(hebrew_living_language__native_generation_reading, hebrew_revival_establishment).
narrative_ontology:fixing_cost_class(hebrew_living_language__native_generation_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: A single mutually intelligible vernacular for a mass immigration society assembled from communities with no common everyday tongue, coordinating work, schooling, and public life while anchoring national identity in a language the community already held sacred.
% TRANSFER_FUNCTION: Moves linguistic capital and status from the diaspora vernaculars (Yiddish, Judezmo, Arabic, Aramaic) to the Hebrew-speaking sphere; allocates access to schooling, employment, and political voice by Hebrew competence; transfers prestige from the ritual register to the secular native speaker.
% ABSENT_VOICES: The diaspora liturgical and halakhic scholars who maintained Hebrew productively in the written and ritual register, and the vernacular speakers whose languages were displaced: neither group had a seat when the terms of the revival were set. If present, they would contest the premise that Hebrew was not living before native generation and would demand that recitation and written composition count as generativity.
% DISAPPEARANCE_RATIONALE: Hebrew is the medium of a state's schools, courts, parliament, and labor market. If the criterion vanished overnight, the spoken language would remain, but the institutions that allocate status by native competence, the language establishment's authority, and the school system's language regime would have to reorganize, and the Yiddish, Judezmo, and Arabic seats' relation to the state would shift immediately. Arrangements, not just ideas, depend on it.
% FOUNDING_PROBLEM: How to turn a language of scripture, prayer, and scholarship into a spoken vernacular for a mass immigration society with no common everyday tongue and no native speaker base.
% FOUNDING_PROBLEM_CORROBORATION: The revival establishment attests the problem as ongoing, since Hebrew 'must be defended'. The Haredi and Yiddishist critics (the Yiddishist faction around Chaim Zhitlowsky, the Edah HaCharedit) attest that Hebrew was never not living and that the problem was manufactured to justify displacement. Independent historians and sociolinguists of the revival (the Harshav circle and comparative revival research) attest that the native-speaker problem was largely solved by the 1920s-40s while the ideological apparatus continued. No one outside the benefiting parties attests that the criterion is what produced the vitality.
narrative_ontology:disappearance_verdict(hebrew_living_language__native_generation_reading, world_rearranges).
narrative_ontology:founding_problem_status(hebrew_living_language__native_generation_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(hebrew_living_language__native_generation_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(hebrew_living_language__native_generation_reading, 'none', 1).
narrative_ontology:epsilon_provenance(hebrew_living_language__native_generation_reading, 0.52, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(hebrew_living_language__native_generation_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(hebrew_living_language__native_generation_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(hebrew_living_language__native_generation_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness 0.52: moderate. The criterion transferred linguistic capital to the Hebrew sphere while imposing real losses on other vernacular communities; it is not total expropriation because the shared language is a genuine public good and many immigrants gained access through it. Suppression 0.58: higher than extractiveness because compliance was secured by schooling, institutional employment, press restriction, and status stigma, not persuasion alone; suppression is a raw structural property and is not scaled by directionality or scope (only extractiveness is). Theater 0.42: substantial but not dominant; the Academy's prescriptive output has low uptake in spontaneous speech while the 'Hebrew is alive' narrative is continuously performed in education and public ritual. Accessibility collapse 0.55 and resistance 0.40: alternatives (Yiddish, English, Arabic) remained available in some measure and Yiddishist and Haredi resistance was sustained, so the closure is not total. Temporal series are authored on one shared grid (1881, 1903, 1913, 1922, 1948, 1953, 1990, 2018) so no metric is imputed at another's time points; extractiveness and suppression peak in the mass-immigration and melting-pot period and decline as dominance became irreversible.
 *
 * PERSPECTIVAL GAP:
 *   From the agenda-setter and native-cohort seats the arrangement presents as a rescue: a dead language brought back, with the criterion simply being what 'living' means. From the Yiddishist and Haredi seats the same structure presents as a campaign of delegitimation dressed as linguistics, in which the definition of 'living' was written after the fact to exclude people who had been speaking continuously. The engine computes these seat classifications from the same structural data; the divergence is the measurement, not an averaging error.
 *
 * DIRECTIONALITY LOGIC:
 *   The derivation runs on declared beneficiary/victim positions and exit options. hebrew_revival_establishment and zionist_yishuv_institutions are beneficiaries with arbitrage or mobile exits, so they sit near the beneficiary end (d low, effective extraction damped). ivrit_native_cohort is a beneficiary whose exit is constrained by identity fusion, so it is less advantaged than the institutions but not symmetric. The Yiddishist intelligentsia and Haredi communities are targets: the intelligentsia could assimilate (constrained), while Haredi exit is identity-locked, pushing its d nearer the full-target end. judezmo_speakers are powerless and trapped, so d sits near 1; arabic_speaking_immigrants are powerless but constrained (assimilation available), so slightly below. No override is declared because seats sharing one power atom pull in opposite directions (organized contains one beneficiary and two payer groups), and a single atom-level override would flatten a distinction the derivation already handles through role and exit declarations.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether this is coordination mislabeled as extraction, or extraction mislabeled as coordination. A pure rope verdict would erase the documented status hierarchy and vernacular displacement; a pure snare verdict would erase the genuine public good of a shared vernacular and the millions who acquire it at no cost. Tangled rope keeps both: the coordination function is real (mutual intelligibility across a fragmented immigrant society) and the extraction is real (Yiddish, Judezmo, and Arabic speakers bore costs the beneficiaries did not). The piton question is kept as an omega rather than a claim: if the Academy's regulatory output is largely ignored and the establishment persists only ceremonially, the modern-era seat drifts toward vestigial performance while the native-speaker fact remains untouched.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement between the native-generation reading and the liturgical-continuity and literary-revival readings located: in the empirical record of how Hebrew was maintained, or in the definition of what counts as living?',
    'Compare the readings'' axioms against shared evidence: if all readings accept the historical record (Hebrew maintained for centuries through liturgy and letters) and differ only over its significance, the dispute is definitional; if they disagree about the record itself, it is empirical.',
    'If definitional, the classifications cannot be adjudicated by evidence and the kernel''s readings will coexist; if empirical, the strict native-generation criterion can be tested against the maintenance record and possibly refuted.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'One reading of kernel hebrew_living_language; locates the dispute with its siblings.').

omega_variable(
    strict_reachability_break,
    'Did the first native Hebrew cohort emerge from the recitation and literary practices this reading declares non-living, rather than from an unbroken native chain?',
    'Reconstruct the acquisition path of the first native cohort from Ivrit b''Ivrit school records, kindergarten curricula, children''s speech samples, and the register of the literary substrate, and test whether any native transmission existed before the deliberate reconstruction.',
    'If the native chain was bootstrapped from second-language recitation and written Hebrew, the strict ''only native generation'' criterion is self-undermining at its founding point, and the reading must either acknowledge a reachability break or concede that recitation and literature are causally load-bearing.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(strict_reachability_break, empirical, 'Whether the native cohort was reached from recitation rather than continuous native transmission.').

omega_variable(
    yiddish_decline_attribution,
    'How much of Yiddish''s decline in Israel is attributable to the revival regime''s suppression, as opposed to the Holocaust, emigration, and voluntary language shift?',
    'Compare pre-1948 Palestine census language data, post-war immigration cohorts, and the persistence of Yiddish in Haredi communities that resisted assimilation against the policy record of press restriction, schooling, and employment.',
    'If most of the decline is exogenous, the extractiveness attributable to this constraint is lower and the victims'' weight shifts; if Haredi persistence shows Yiddish could survive assimilation pressure when institutionally sheltered, the suppression component is significant.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(yiddish_decline_attribution, empirical, 'Causal attribution of Yiddish decline between suppression and catastrophe.').

omega_variable(
    vernacular_suppression_scope,
    'Is the pressure on Judezmo and Arabic-speaking immigrants an operation of the native-generation criterion, or of a broader assimilation regime that should be a separate constraint?',
    'Distinguish institutional records of language ideology (Hebrew-only schooling, the Academy''s remit) from general absorption policy (housing, employment, the ma''abarot), and test whether Judezmo and Arabic decline tracks Hebrew-language policy or general immigrant discipline.',
    'If separate, this story''s victim set narrows toward Yiddish speakers and a linked assimilation constraint should carry the rest; if the same apparatus operates both, the victim set stands.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(vernacular_suppression_scope, conceptual, 'Whether Sephardi and Mizrahi vernacular loss belongs to this constraint or a sibling.').

omega_variable(
    academy_piton_question,
    'Is the language establishment''s authority still functional regulation, or has it degraded into theatrical maintenance of the ''living language'' narrative?',
    'Measure the uptake of Academy coinages and rulings in spontaneous speech and media against the Academy''s output, and examine certification and professional requirements for actual enforcement effects.',
    'If uptake is negligible, the establishment seat is closer to a vestigial institution and the theater_ratio should be read near the top of its range; if uptake is significant, the establishment is a functioning interpreter and the tangled coordination reading is strengthened.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(academy_piton_question, empirical, 'Whether the Hebrew Academy is functional or performative.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(hebrew_living_language__native_generation_reading, 1881, 2018).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(hebr_tr_t1881, hebrew_living_language__native_generation_reading, theater_ratio, 1881, 0.1).
narrative_ontology:measurement_basis(hebr_tr_t1881, observed).
narrative_ontology:measurement(hebr_tr_t1903, hebrew_living_language__native_generation_reading, theater_ratio, 1903, 0.16).
narrative_ontology:measurement_basis(hebr_tr_t1903, observed).
narrative_ontology:measurement(hebr_tr_t1913, hebrew_living_language__native_generation_reading, theater_ratio, 1913, 0.22).
narrative_ontology:measurement_basis(hebr_tr_t1913, observed).
narrative_ontology:measurement(hebr_tr_t1922, hebrew_living_language__native_generation_reading, theater_ratio, 1922, 0.26).
narrative_ontology:measurement_basis(hebr_tr_t1922, observed).
narrative_ontology:measurement(hebr_tr_t1948, hebrew_living_language__native_generation_reading, theater_ratio, 1948, 0.32).
narrative_ontology:measurement_basis(hebr_tr_t1948, observed).
narrative_ontology:measurement(hebr_tr_t1953, hebrew_living_language__native_generation_reading, theater_ratio, 1953, 0.38).
narrative_ontology:measurement_basis(hebr_tr_t1953, observed).
narrative_ontology:measurement(hebr_tr_t1990, hebrew_living_language__native_generation_reading, theater_ratio, 1990, 0.4).
narrative_ontology:measurement_basis(hebr_tr_t1990, observed).
narrative_ontology:measurement(hebr_tr_t2018, hebrew_living_language__native_generation_reading, theater_ratio, 2018, 0.42).
narrative_ontology:measurement_basis(hebr_tr_t2018, observed).

% Extraction over time
narrative_ontology:measurement(hebr_be_t1881, hebrew_living_language__native_generation_reading, base_extractiveness, 1881, 0.22).
narrative_ontology:measurement_basis(hebr_be_t1881, observed).
narrative_ontology:measurement(hebr_be_t1903, hebrew_living_language__native_generation_reading, base_extractiveness, 1903, 0.32).
narrative_ontology:measurement_basis(hebr_be_t1903, observed).
narrative_ontology:measurement(hebr_be_t1913, hebrew_living_language__native_generation_reading, base_extractiveness, 1913, 0.4).
narrative_ontology:measurement_basis(hebr_be_t1913, observed).
narrative_ontology:measurement(hebr_be_t1922, hebrew_living_language__native_generation_reading, base_extractiveness, 1922, 0.44).
narrative_ontology:measurement_basis(hebr_be_t1922, observed).
narrative_ontology:measurement(hebr_be_t1948, hebrew_living_language__native_generation_reading, base_extractiveness, 1948, 0.52).
narrative_ontology:measurement_basis(hebr_be_t1948, observed).
narrative_ontology:measurement(hebr_be_t1953, hebrew_living_language__native_generation_reading, base_extractiveness, 1953, 0.56).
narrative_ontology:measurement_basis(hebr_be_t1953, observed).
narrative_ontology:measurement(hebr_be_t1990, hebrew_living_language__native_generation_reading, base_extractiveness, 1990, 0.5).
narrative_ontology:measurement_basis(hebr_be_t1990, observed).
narrative_ontology:measurement(hebr_be_t2018, hebrew_living_language__native_generation_reading, base_extractiveness, 2018, 0.52).
narrative_ontology:measurement_basis(hebr_be_t2018, observed).

% Suppression requirement over time
narrative_ontology:measurement(hebr_su_t1881, hebrew_living_language__native_generation_reading, suppression_requirement, 1881, 0.15).
narrative_ontology:measurement_basis(hebr_su_t1881, observed).
narrative_ontology:measurement(hebr_su_t1903, hebrew_living_language__native_generation_reading, suppression_requirement, 1903, 0.3).
narrative_ontology:measurement_basis(hebr_su_t1903, observed).
narrative_ontology:measurement(hebr_su_t1913, hebrew_living_language__native_generation_reading, suppression_requirement, 1913, 0.45).
narrative_ontology:measurement_basis(hebr_su_t1913, observed).
narrative_ontology:measurement(hebr_su_t1922, hebrew_living_language__native_generation_reading, suppression_requirement, 1922, 0.52).
narrative_ontology:measurement_basis(hebr_su_t1922, observed).
narrative_ontology:measurement(hebr_su_t1948, hebrew_living_language__native_generation_reading, suppression_requirement, 1948, 0.62).
narrative_ontology:measurement_basis(hebr_su_t1948, observed).
narrative_ontology:measurement(hebr_su_t1953, hebrew_living_language__native_generation_reading, suppression_requirement, 1953, 0.68).
narrative_ontology:measurement_basis(hebr_su_t1953, observed).
narrative_ontology:measurement(hebr_su_t1990, hebrew_living_language__native_generation_reading, suppression_requirement, 1990, 0.54).
narrative_ontology:measurement_basis(hebr_su_t1990, observed).
narrative_ontology:measurement(hebr_su_t2018, hebrew_living_language__native_generation_reading, suppression_requirement, 2018, 0.58).
narrative_ontology:measurement_basis(hebr_su_t2018, observed).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(hebrew_living_language__native_generation_reading, identity_coordination).
narrative_ontology:affects_constraint(hebrew_living_language__native_generation_reading, hebrew_living_language__liturgical_continuity_reading).
narrative_ontology:affects_constraint(hebrew_living_language__native_generation_reading, hebrew_living_language__literary_revival_reading).

% DUAL FORMULATION NOTE:
% Family decomposition of the colloquial claim 'Hebrew is a living language' under the epsilon-invariance principle: maintenance through recitation, written-literary production, and native generation have different extraction profiles, different victim sets, and different beneficiaries, so they are separate constraints rather than one constraint with a measurement parameter. Sibling constraint_ids are assumed to follow the kernel__reading pattern.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
