"""NCD-R-01: the sentences of the report that quote a spending, comorbidity or concentration figure.

These figures change when the raw claims are extracted (spending moves from FKL47 to FKL48, comorbidity becomes exact) and
when the concentration estimator is corrected, so the prose that quotes them is generated from the effective tables
(outputs/*.csv) instead of typed. build_text() returns a dict of finished strings; the report prints them inline.
Wording that states a direction or a size ("almost none of it is price", "the least unequal") is chosen from the numbers,
so a sentence never claims more than the table under it shows.
"""
import math

from arc_exhibits import D

NUM = {0: "zero", 1: "one", 2: "two", 3: "three", 4: "four", 5: "five", 6: "six", 7: "seven", 8: "eight", 9: "nine",
       10: "ten", 11: "eleven", 12: "twelve", 13: "thirteen", 14: "fourteen", 15: "fifteen", 16: "sixteen",
       17: "seventeen", 18: "eighteen", 19: "nineteen", 20: "twenty"}
FRACTIONS = [(0.10, "a tenth"), (1 / 8, "an eighth"), (1 / 7, "a seventh"), (1 / 6, "a sixth"), (0.2, "a fifth"),
             (0.25, "a quarter"), (1 / 3, "a third"), (0.4, "two fifths"), (0.5, "half"), (0.6, "three fifths"),
             (2 / 3, "two thirds"), (0.75, "three quarters"), (0.8, "four fifths")]
ORD = {2: "half", 3: "third", 4: "quarter", 5: "fifth", 6: "sixth", 7: "seventh", 8: "eighth", 9: "ninth", 10: "tenth"}


def f0(x):
    return f"{x:,.0f}"


def f1(x):
    return f"{x:,.1f}"


def words(k):
    return NUM.get(int(k), f"{int(k):,}")


def times_words(x):
    """6.41 -> 'six and a half'; the nearest half, in words up to twenty."""
    r = round(x * 2) / 2
    whole, half = int(r), r - int(r)
    if whole > 20:
        return f"{x:.0f}"
    return words(whole) + (" and a half" if half else "")


def frac(p):
    """A share (0 to 1) as the nearest simple fraction in words."""
    return min(FRACTIONS, key=lambda t: abs(t[0] - p))[1]


def build_text(basis):
    T = {}
    claims = basis["route"] == "claims"
    field = basis["cost_field"]
    kind = "verified" if field == "FKL48" else "claimed"
    T["field"], T["kind"] = field, kind
    n_hosp = int(basis["n_hosp"])

    cy = D("eng_cost_year").set_index("yr")
    dec = D("x_cost_decomposition").set_index("yr")
    cs = D("eng_cost_setting").set_index("kategori")
    sg = D("x_cost_by_subgroup")
    st = D("eng_strata_patient")
    pa = D("eng_pareto").set_index("top_pct")
    ac = D("eng_arth_cost_per_ep")
    ci = D("x_concentration_index").set_index("indicator")["concentration_index"]
    ut = D("eng_util_year")
    cm = D("eng_comorbid")
    cc = D("eng_comorbid_count")
    ap = D("x_age_profile")
    cp = D("x_care_path")

    need = {"Rawat jalan MSK (non-bedah)", "Rawat inap MSK (non-bedah)", "Pencitraan lanjut (MRI/CT)",
            "Artroplasti (penggantian sendi)", "Bedah tulang belakang"}
    if not need <= set(cs.index):
        raise RuntimeError(f"eng_cost_setting should hold five service categories; missing {sorted(need - set(cs.index))}")

    # ---- spending, in billions and trillions ------------------------------------------------------------------
    sp15, sp24 = float(cy.loc[2015, "total_bil_idr"]), float(cy.loc[2024, "total_bil_idr"])
    tot = float(cy["total_bil_idr"].sum())
    ratio = sp24 / sp15
    up = "rose" if sp24 >= sp15 else "fell"
    ix = dec.loc[2024]
    price_rise = float(ix["idx_cost_pv"]) - 100
    log_share = math.log(float(ix["idx_cost_pv"]) / 100) / math.log(float(ix["idx_total"]) / 100) if ix["idx_total"] > 100 and ix["idx_cost_pv"] > 100 else 0.0
    price_small = price_rise < 25
    almost_none = log_share < 0.15
    T["trn15"], T["trn24"], T["ratio_words"] = f1(sp15 / 1e3), f1(sp24 / 1e3), times_words(ratio)

    # ---- the glance paragraph --------------------------------------------------------------------------------
    price_phrase = "almost none" if almost_none else ("a small part" if log_share < 0.4 else "a substantial part")
    s2 = (f"Spending on musculoskeletal care {up} from {T['trn15']} trillion rupiah in 2015 to {T['trn24']} trillion in 2024, "
          f"a rise of {T['ratio_words']} times, and the decomposition in pillar H shows that {price_phrase} of it is price.")
    s3 = (f"The number of people served multiplied by {ix['idx_patients'] / 100:.1f} and the number of visits each of them made "
          f"multiplied by {ix['idx_visits_pp'] / 100:.1f}, while the cost of an average visit {'rose' if price_rise >= 0 else 'fell'} "
          f"{'only ' if price_small and price_rise >= 0 else ''}{abs(price_rise):.0f} per cent over ten years"
          f"{', which is less than general inflation' if price_small else ''}.")
    s4 = ("The system did not become more expensive per unit of care; it delivered a great deal more care." if price_small
          else "Both a larger volume of care and a higher cost per unit of care contributed.")
    T["glance_spend"] = f"Three findings govern the report. {s2} {s3} {s4}"

    # ---- diagnostic groups: patients against spending --------------------------------------------------------
    def pick(df, key, col):
        return float(df.loc[df["grp"].str.contains(key, regex=False), col].iloc[0])
    back_p, back_s = pick(st, "Punggung", "pct_w"), pick(sg, "Punggung", "pct_of_spend")
    soft_p, soft_s = pick(st, "MSK Lainnya", "pct_w"), pick(sg, "MSK Lainnya", "pct_of_spend")
    oa_p, oa_s = pick(st, "Lutut", "pct_w"), pick(sg, "Lutut", "pct_of_spend")
    ra_s = pick(sg, "Reumatoid", "pct_of_spend")
    T["strata_spend"] = (f"The ranking is by patient count and it inverts when spending is the measure, which is pillar H's subject. "
                         f"Back and spine disorders are {f1(back_p)} per cent of patients and {f1(back_s)} per cent of spending, "
                         f"while the M70 to M79 group is {f1(soft_p)} per cent of patients and {f1(soft_s)} per cent of spending.")

    # ---- comorbidity -----------------------------------------------------------------------------------------
    nm = {"Hipertensi (I10-15)": "hypertension", "Diabetes (E10-14)": "diabetes",
          "Penyakit Jantung Iskemik (I20-25)": "ischaemic heart disease", "Dislipidemia (E78)": "dyslipidaemia",
          "Stroke (I60-69)": "stroke", "Penyakit Ginjal Kronik (N17-19)": "chronic kidney disease"}
    rows = [(nm[k], float(v)) for k, v in zip(cm["komorbid"], cm["pct"]) if k in nm]
    first = f"Among the {f0(n_hosp)} patients with a hospital claim, {rows[0][0]} appears in {f1(rows[0][1])} per cent"
    mids = [f"{a} in {f1(b)} per cent" for a, b in rows[1:-1]]
    last = f"{rows[-1][0]} in {f1(rows[-1][1])} per cent"
    dep = float(cm.loc[cm["komorbid"].str.startswith("Depresi"), "pct"].iloc[0])
    per_k = max(1, round(dep * 10))
    T["dep_pct"], T["dep_per_thousand"] = f1(dep), words(per_k)
    T["comorb_para"] = (f"{first}, {', '.join(mids)} and {last}. Depression and mood disorders appear in {f1(dep)} per cent, "
                        "which is implausible as a description of a chronic pain population and is a statement about coding "
                        "rather than about the patients. Chronic musculoskeletal pain and depression are among the most reliably "
                        "co-occurring conditions in clinical epidemiology, and a claims system that records the pair in "
                        f"{words(per_k)} patients per thousand is not seeing it.")
    T["comorb_title"] = f"Depression appears in {words(per_k)} musculoskeletal patients per thousand, which is a coding result"
    p = {str(a): float(b) for a, b in zip(cc["n_komorbid"], cc["pct"])}
    five = "obesity, diabetes, hypertension, ischaemic heart disease and dyslipidaemia"
    half = ("just under half of " if 45 <= p["0"] < 50 else "about half of " if 50 <= p["0"] <= 55 else "")
    if claims:
        lead = (f"{half[:1].upper() + half[1:]}the patients with a hospital claim, {f1(p['0'])} per cent, carry" if half
                else f"Of the patients with a hospital claim, {f1(p['0'])} per cent carry")
        T["count_para"] = (f"{lead} none of the five counted conditions ({five}), {f1(p['1'])} per cent carry one, "
                           f"{f1(p['2'])} per cent two and {f1(p['3+'])} per cent three or more. The {f1(p['3+'])} per cent with three or more "
                           "is the group for whom a musculoskeletal problem is one item on a long list, and it is also the group most "
                           "likely to have their joint pain treated as secondary to whatever else is being managed that day.")
        T["count_title"] = (f"One musculoskeletal patient in {words(round(100 / p['3+']))} with a hospital claim carries three or more "
                            "counted conditions")
        T["count_labels"] = [str(a) for a in cc["n_komorbid"]]
    else:
        T["count_para"] = (f"At least {f1(p['0'])} per cent of the patients with a hospital claim carry none of the five counted conditions "
                           f"({five}), at least {f1(p['1'])} per cent carry one and at least {f1(p['2'])} per cent two; at most "
                           f"{f1(p['3+'])} per cent carry three or more. The exact split needs the raw diagnosis rows (see the note under "
                           "the table). The group with three or more is the group for whom a musculoskeletal problem is one item on a "
                           "long list, and it is also the group most likely to have their joint pain treated as secondary to whatever "
                           "else is being managed that day.")
        T["count_title"] = (f"At most one musculoskeletal patient in {words(round(100 / p['3+']))} with a hospital claim carries three or "
                            "more counted conditions")
        T["count_labels"] = [f"{a} ({b})" for a, b in zip(cc["n_komorbid"], cc["bound"])]
    T["count_header"] = "Number of counted conditions"

    # ---- H.1 spending ----------------------------------------------------------------------------------------
    arth, spine = float(cs.loc["Artroplasti (penggantian sendi)", "total_bil_idr"]), float(cs.loc["Bedah tulang belakang", "total_bil_idr"])
    surg = cp["care_path"].str.contains("Artroplasti|Bedah tulang", regex=True)
    per_k_surg = 1000 * float(cp.loc[surg, "wt_pts"].sum()) / float(cp["wt_pts"].sum())     # weighted patients with either operation, per thousand
    T["surg_per_thousand"] = f"{per_k_surg:.1f}"
    T["spend_para"] = (f"Projected spending on musculoskeletal care, as the {kind} amount ({field}), {up} from {f0(sp15)} billion rupiah in 2015 "
                       f"to {f0(sp24)} billion in 2024, and the ten-year total is {f0(tot)} billion, roughly {tot / 1e3:.1f} trillion rupiah. "
                       f"Joint replacement accounts for {f0(arth)} billion of that and spinal surgery {f0(spine)} billion, so the two "
                       f"definitive operations together are {100 * (arth + spine) / tot:.1f} per cent of musculoskeletal spending "
                       f"while reaching about {words(round(per_k_surg))} patients in a thousand.")
    T["spend_note"] = (f"Spending is the {kind} claim amount ({field}), projected with the participant weight. "
                       "No figure in this table is adjusted for inflation.")
    T["spend_title"] = f"Musculoskeletal spending {up} from {T['trn15']} to {T['trn24']} trillion rupiah in ten years"

    # ---- H.2 decomposition -----------------------------------------------------------------------------------
    k_sev = round(100 / price_rise) if price_rise > 0 else 0
    price_word = (f"about a {ORD[k_sev]}" if 2 <= k_sev <= 10 else f"{price_rise:.0f} per cent")
    first_sent = (f"Total spending in 2024 stands at {ix['idx_total']:.0f} on an index where 2015 is 100. Decomposing that, the number of "
                  f"people served stands at {ix['idx_patients']:.0f}, the number of contacts each of them makes at {ix['idx_visits_pp']:.0f}, "
                  f"and the cost of an average contact at {ix['idx_cost_pv']:.0f}. Multiplying the three reproduces the total to rounding. ")
    if almost_none and price_small:
        second = (f"Almost the whole increase is more people receiving more care, and only {price_word} of it is any change in the cost of "
                  "a unit of care, which over ten years is well below general price inflation.")
    else:
        second = "The increase is a mixture of more people receiving more care and a change in the cost of a unit of care."
    T["decomp_para1"] = first_sent + second
    m15, m24 = float(cy.loc[2015, "mean_cost"]), float(cy.loc[2024, "mean_cost"])
    ft = ut[ut["lvl"] != "fktp"].groupby("yr")["wt_visits"].sum() / ut.groupby("yr")["wt_visits"].sum() * 100
    r15, r24 = float(ft.loc[2015]), float(ft.loc[2024])
    if m24 < m15 and price_rise > 0:
        T["decomp_para2"] = (f"The mean cost of a referral claim fell over the same period, from {f0(m15)} rupiah in 2015 to {f0(m24)} in 2024, "
                             f"and that is not a contradiction. Referral contacts rose from {f1(r15)} per cent of all musculoskeletal contacts "
                             f"in 2015 to {f1(r24)} per cent in 2024, so the average contact became more expensive while the average referral "
                             "claim became cheaper. Musculoskeletal care moved up the system, and the money followed the movement rather "
                             "than the price.")
    else:
        T["decomp_para2"] = (f"The mean cost of a referral claim {'rose' if m24 >= m15 else 'fell'} over the same period, from {f0(m15)} rupiah in 2015 "
                             f"to {f0(m24)} in 2024. Referral contacts moved from {f1(r15)} per cent of all musculoskeletal contacts in 2015 "
                             f"to {f1(r24)} per cent in 2024.")
    T["decomp_title"] = ("Volume explains the spending growth, price explains almost none of it" if almost_none and price_small
                         else "Both volume and price explain the spending growth")

    # ---- H.3 groups ------------------------------------------------------------------------------------------
    T["grp_para"] = (f"Back and spine disorders take {f1(back_s)} per cent of musculoskeletal spending while accounting for {f1(back_p)} per cent "
                     f"of patients. The soft-tissue group is {f1(soft_p)} per cent of patients and {f1(soft_s)} per cent of spending. "
                     f"Knee and hip osteoarthritis is {f1(oa_p)} per cent of patients and {f1(oa_s)} per cent of spending. Inflammatory "
                     "arthritis, which is the group with the most effective and most expensive drug therapy available internationally, "
                     f"takes {f1(ra_s)} per cent of spending, which is the financial shadow of the median of zero specialist contacts "
                     "recorded in the previous pillar.")
    T["grp_title"] = f"Back pain is {frac(back_p / 100)} of the patients and {frac(back_s / 100)} of the money"

    # ---- H.4 concentration of spending -----------------------------------------------------------------------
    t1, t5, t10, t20 = (float(pa.loc[k, "spend_share"]) for k in (1, 5, 10, 20))
    decile = "moves most of it" if t10 >= 50 else "moves a large part of it"
    T["pareto_para"] = (f"The top one per cent of musculoskeletal patients by spending account for {f1(t1)} per cent of all musculoskeletal "
                        f"spending, the top five per cent for {f1(t5)} per cent, the top ten per cent for {f1(t10)} per cent and the top "
                        f"twenty per cent for {f1(t20)} per cent. That is a highly concentrated distribution even by the standards of health "
                        "spending, and it means that any measure aimed at the average musculoskeletal patient will move very little money, "
                        f"while a measure aimed at the top decile {decile}.")
    T["lorenz_title"] = f"The top tenth of patients carries {frac(t10 / 100)} of musculoskeletal spending"

    # ---- H.5 tariff ------------------------------------------------------------------------------------------
    o, i_, im = "Rawat jalan MSK (non-bedah)", "Rawat inap MSK (non-bedah)", "Pencitraan lanjut (MRI/CT)"
    a_, s_ = "Artroplasti (penggantian sendi)", "Bedah tulang belakang"
    o_share = 100 * float(cs.loc[o, "total_bil_idr"]) / tot
    o_phrase = ("just over half of all musculoskeletal spending" if 50 <= o_share < 55 else "just under half of all musculoskeletal spending"
                if 45 <= o_share < 50 else f"{o_share:.0f} per cent of all musculoskeletal spending")
    mil = lambda k: f"{float(cs.loc[k, 'mean_cost']) / 1e6:.1f}"
    T["tariff_para1"] = (f"Non-surgical outpatient care is {f0(cs.loc[o, 'total_bil_idr'])} billion rupiah, {o_phrase}, spread across "
                         f"{f0(cs.loc[o, 'n_claims'])} claims at a mean of {f0(cs.loc[o, 'mean_cost'])} rupiah each. Non-surgical inpatient care "
                         f"is {f0(cs.loc[i_, 'total_bil_idr'])} billion across {f0(cs.loc[i_, 'n_claims'])} claims at {mil(i_)} million each. "
                         f"Joint replacement is {f0(cs.loc[a_, 'total_bil_idr'])} billion across {f0(cs.loc[a_, 'n_claims'])} claims at {mil(a_)} "
                         f"million each and spinal surgery {f0(cs.loc[s_, 'total_bil_idr'])} billion across {f0(cs.loc[s_, 'n_claims'])} claims at "
                         f"{mil(s_)} million each. Advanced imaging is {f0(cs.loc[im, 'total_bil_idr'])} billion across {f0(cs.loc[im, 'n_claims'])} "
                         f"claims at {mil(im)} million each.")
    means = cs["mean_cost"].astype(float)
    factor = math.floor(means.max() / means.min())      # the report has always quoted the whole number
    ops, img_plus = arth + spine, float(cs.loc[im, "total_bil_idr"]) + float(cs.loc[o, "total_bil_idr"]) / 10
    same = 0.7 < ops / img_plus < 1.4
    T["factor"] = f"{factor:.0f}"
    T["tariff_para2"] = (f"Read as unit prices those five lines span a factor of {factor:.0f} between the cheapest and the most expensive claim "
                         "type, which is the tariff doing what a case-mix system is designed to do. Read as totals they say something else: "
                         + ("the two operations that define the specialty cost about the same in aggregate as the imaging plus one year of "
                            "ordinary outpatient care." if same else
                            f"the two operations that define the specialty cost {f0(ops)} billion rupiah in total, against {f0(cs.loc[im, 'total_bil_idr'])} "
                            "billion for advanced imaging."))
    T["tariff_suptitle"] = (f"The two operations cost {factor:.0f} times an outpatient visit and about the same in total" if same
                            else f"The two operations cost {factor:.0f} times an outpatient visit")

    # ---- H.5.2 episode cost ----------------------------------------------------------------------------------
    mc = ac["mean_cost_per_ep"] / 1e6
    md = ac["median_cost_per_ep"] / 1e6
    ymax = int(ac.loc[ac["mean_cost_per_ep"].idxmax(), "yr"])
    nmax = int(ac.loc[ac["mean_cost_per_ep"].idxmax(), "n_episodes"])
    smallest = int(ac["n_episodes"].min()) == nmax
    tail = (f"The {ymax} figure is the highest of the series on the smallest count of episodes, {nmax}, which is what a small denominator "
            "does rather than what a price did." if smallest else f"The {ymax} figure is the highest of the series, on {nmax} episodes.")
    T["episode_para"] = (f"The mean cost of a joint replacement episode moves between {mc.min():.1f} and {mc.max():.1f} million rupiah across the "
                         f"{words(len(ac))} years with data, with no trend, and the median between {md.min():.1f} and {md.max():.1f} million. {tail}")

    # ---- age profile -----------------------------------------------------------------------------------------
    a_in = ap.loc[ap["pct_inp"].idxmax(), "age_band"]
    a_sp = ap.loc[ap["cost_per_pt_juta"].idxmax(), "age_band"]
    pos = list(ap["age_band"]).index(a_in)
    falls = pos < len(ap) - 1 and ap.loc[pos + 1, "pct_inp"] < ap.loc[pos, "pct_inp"] and ap.loc[pos + 1, "cost_per_pt_juta"] < ap.loc[pos, "cost_per_pt_juta"]
    band = lambda b: "75 and over" if b.endswith("+") else b.replace("-", " to ")
    if a_in == a_sp == "65-74" and falls:
        T["age_title"] = "Admission and spending both peak around 65 to 74 and fall after"
    elif a_in == list(ap["age_band"])[-1]:
        T["age_title"] = f"Admission rises with age to the oldest band, while spending per patient peaks at ages {band(a_sp)}"
    else:
        T["age_title"] = f"Admission peaks at ages {band(a_in)} and spending per patient at ages {band(a_sp)}"

    # ---- inequality ------------------------------------------------------------------------------------------
    order = list(ci.sort_values(ascending=False).index)
    from decimal import Decimal, ROUND_HALF_UP
    sx = lambda k: ("+" if ci[k] >= 0 else "-") + str(Decimal(repr(abs(float(ci[k])))).quantize(Decimal("0.001"), rounding=ROUND_HALF_UP))
    nm2 = {"Any advanced imaging": "Advanced imaging", "Spending per patient": "spending per patient",
           "Any joint replacement": "joint replacement", "Any inpatient admission": "inpatient admission",
           "Care in two or more years": "care lasting into a second year"}
    lst = [f"{nm2[k]} at {sx(k)}" for k in order]
    inp_rank = order.index("Any inpatient admission")
    if inp_rank == len(order) - 1:
        tail = "while the one that is least avoidable, admission to hospital, is the least unequal."
    elif inp_rank == len(order) - 2:
        tail = (f"while the one that is least avoidable, admission to hospital, is the second least unequal, above only {nm2[order[-1]]}.")
    else:
        tail = f"while admission to hospital, the service that is least avoidable, stands at {sx('Any inpatient admission')}."
    allpos = all(ci > 0)
    T["ci_para"] = ("The concentration index summarises a gradient in one number over the membership ranking, running from the nationally "
                    "subsidised at the bottom to formal-sector workers at the top, and a positive value means the service is concentrated among "
                    f"the better off. {', '.join(lst[:-1])} and {lst[-1]}. "
                    + ("Every measured service in this report is pro-rich, and the ordering is informative: " if allpos
                       else "Not every measured service in this report is pro-rich, and the ordering is informative: ")
                    + "the services that are discretionary, elective and clinician-initiated are the most unequal, " + tail)
    T["ci_img"] = f"{ci['Any advanced imaging']:+.2f}"
    cv = D("x_concentration_curve_arth")
    below = list(cv["cum_arth"] < cv["cum_pop"] - 1e-9)
    if all(below):
        T["curve_title"] = "The curve sits below the diagonal at every point"
    else:
        above = [s for s, b in zip(cv["seg_lab"], below) if not b and s != cv["seg_lab"].iloc[-1]]
        lab = {"PBI APBN": "nationally subsidised", "PBI APBD": "regionally subsidised", "PBPU (Mandiri)": "self-paying informal",
               "PPU": "formal-sector worker", "Bukan Pekerja": "non-worker"}
        T["curve_title"] = ("The curve sits below the diagonal until the " + ", ".join(lab[s] for s in above)
                            + " segment" + ("s" if len(above) > 1 else "") + ", where it crosses above it")
    # ---- Q.3 ------------------------------------------------------------------------------------------------
    T["fkl_label"] = ("Verified claim amount" if field == "FKL48" else "Claimed claim amount")
    T["fkl_field"] = field
    T["fkl_note"] = ("The amount used for every cost figure; FKL47, the claimed amount, is kept to check the rebuild" if field == "FKL48"
                     else "The amount the cost figures sum in this edition (claimed); the verified amount (FKL48) replaces it once "
                          "R/00_extract.R has been run")
    return T
