# =============================================================================
# 06_build_reports.py - builds the research report and the client executive summary
# Devi Prasad Samantaray | Roll No. MM2527104 | MBA (DSBA) 2025-2027, BIMM, SBUP
# Run from the project root:  python scripts/06_build_reports.py
# Tables are filled from data/supporting/*.csv (outputs of scripts 01-04), so the
# numbers in the documents match the analysis exactly. PDF export uses MS Word.
# =============================================================================
import os, sys
import pandas as pd
from docx import Document
from docx.shared import Pt, Inches, RGBColor, Cm
from docx.enum.text import WD_ALIGN_PARAGRAPH, WD_BREAK
from docx.enum.table import WD_TABLE_ALIGNMENT
from docx.enum.section import WD_SECTION
from docx.oxml.ns import qn
from docx.oxml import OxmlElement

ROOT = os.path.abspath(os.path.join(os.path.dirname(__file__), ".."))
S = lambda f: pd.read_csv(os.path.join(ROOT, "data", "supporting", f))
FIG = lambda f: os.path.join(ROOT, "output", "charts_and_tables", f)
SHOT = lambda f: os.path.join(ROOT, "output", "dashboard_screenshots", f)
STUDENT, ROLL = "Devi Prasad Samantaray", "MM2527104"
BATCH = "MBA (Data Science and Business Analytics), 2025-2027"
INST = "Balaji Institute of Modern Management (BIMM)"
UNIV = "Sri Balaji University, Pune (SBUP)"
SUBJECT = "Practical Assignment - Financial Analytics (2026-27)"
TITLE = "Equity Portfolio Construction, Performance Attribution and Interactive Dashboard Development using R Shiny"
SUBMITTED = "08 December 2026"
FONT = "Times New Roman"
DASHBOARD_URL = "https://deviprasad1809.shinyapps.io/value-portfolio-dashboard/"   # shinyapps.io (server)
DASHBOARD_URL_ALT = "https://deviprasad1809.github.io/nse-value-portfolio-shiny/"   # GitHub Pages (Shinylive)

perf = S("perf_summary.csv").set_index("scheme")
sel = S("selected_stocks.csv"); sig = S("entry_signals.csv"); W = S("weights.csv"); div = S("diversification.csv").set_index("scheme")
mon = S("monthly_returns.csv"); con = S("contribution.csv"); bf = S("brinson_fachler.csv"); tail = S("tail_risk.csv")
src = S("sources.csv"); sc = S("scorecard.csv"); thesis = S("thesis.csv").set_index("symbol")
P = perf.loc["implemented"]
pc = lambda x, d=2: "n/a" if pd.isna(x) else f"{100*x:.{d}f}%"
f2 = lambda x, d=2: "n/a" if pd.isna(x) else f"{x:,.{d}f}"
inr = lambda x: f"INR {x:,.0f}"
short_sector = lambda x: {"Automobile and Auto Components": "Automobile", "Oil Gas & Consumable Fuels": "Oil & Gas", "Fast Moving Consumer Goods": "FMCG", "Information Technology": "IT"}.get(x, x)
dt = lambda x: "-" if pd.isna(x) else pd.to_datetime(x).strftime("%d-%b-%Y")


# ---------------------------------------------------------------- formatting helpers
def base_doc():
    d = Document()
    for s in d.sections:
        s.top_margin = s.bottom_margin = Cm(2.3); s.left_margin = s.right_margin = Cm(2.3)
    st = d.styles["Normal"]; st.font.name = FONT; st.font.size = Pt(12)
    st.element.rPr.rFonts.set(qn("w:eastAsia"), FONT)
    pf = st.paragraph_format; pf.line_spacing = 1.15; pf.space_after = Pt(6)
    for name, size in (("Heading 1", 14), ("Heading 2", 12), ("Heading 3", 12)):
        h = d.styles[name]; h.font.name = FONT; h.font.size = Pt(size); h.font.bold = True
        h.font.color.rgb = RGBColor(0, 0, 0); h.font.italic = (name == "Heading 3")
        h.element.rPr.rFonts.set(qn("w:asciiTheme"), FONT) if False else None
        rf = h.element.rPr.rFonts; rf.set(qn("w:ascii"), FONT); rf.set(qn("w:hAnsi"), FONT); rf.set(qn("w:eastAsia"), FONT)
        for a in ("w:asciiTheme", "w:hAnsiTheme", "w:eastAsiaTheme", "w:cstheme"):
            if rf.get(qn(a)) is not None: del rf.attrib[qn(a)]
        h.paragraph_format.space_before = Pt(12 if name == "Heading 1" else 8); h.paragraph_format.space_after = Pt(4)
        h.paragraph_format.keep_with_next = True
    return d

def para(d, text, bold_lead=None, align=None, size=None, italic=False, after=None):
    p = d.add_paragraph()
    if bold_lead:
        r = p.add_run(bold_lead); r.bold = True
        if size: r.font.size = Pt(size)
    r = p.add_run(text); r.italic = italic
    if size: r.font.size = Pt(size)
    if align: p.alignment = align
    else: p.alignment = WD_ALIGN_PARAGRAPH.JUSTIFY
    if after is not None: p.paragraph_format.space_after = Pt(after)
    return p

def shade(cell, fill="D9D9D9"):
    tcPr = cell._tc.get_or_add_tcPr(); s = OxmlElement("w:shd")
    s.set(qn("w:val"), "clear"); s.set(qn("w:color"), "auto"); s.set(qn("w:fill"), fill); tcPr.append(s)

def table(d, df, caption=None, widths=None, size=9.5, note=None):
    if caption:
        c = d.add_paragraph(); r = c.add_run(caption); r.bold = True; r.font.size = Pt(10.5)
        c.paragraph_format.space_after = Pt(3); c.paragraph_format.keep_with_next = True
    t = d.add_table(rows=1, cols=len(df.columns)); t.style = "Table Grid"; t.alignment = WD_TABLE_ALIGNMENT.CENTER
    for j, col in enumerate(df.columns):
        cell = t.rows[0].cells[j]; cell.text = ""; r = cell.paragraphs[0].add_run(str(col)); r.bold = True; r.font.size = Pt(size); shade(cell)
    for _, row in df.iterrows():
        cells = t.add_row().cells
        for j, v in enumerate(row):
            cells[j].text = ""; p = cells[j].paragraphs[0]; r = p.add_run("" if pd.isna(v) else str(v)); r.font.size = Pt(size)
            if j > 0 and isinstance(v, str) and (v[:1].isdigit() or v[:1] in "-+") and len(v) < 16: p.alignment = WD_ALIGN_PARAGRAPH.RIGHT
    for row in t.rows:
        for cell in row.cells:
            for p in cell.paragraphs: p.paragraph_format.space_after = Pt(0); p.paragraph_format.line_spacing = 1.0
    if widths:
        for row in t.rows:
            for j, w in enumerate(widths): row.cells[j].width = Cm(w)
    if note:
        n = d.add_paragraph(); r = n.add_run(note); r.font.size = Pt(9); r.italic = True; n.paragraph_format.space_before = Pt(2)
    else:
        d.add_paragraph().paragraph_format.space_after = Pt(0)
    return t

def figure(d, path, caption, width=15.5):
    d.add_picture(path, width=Cm(width)); d.paragraphs[-1].alignment = WD_ALIGN_PARAGRAPH.CENTER
    d.paragraphs[-1].paragraph_format.keep_with_next = True
    c = d.add_paragraph(); r = c.add_run(caption); r.italic = True; r.font.size = Pt(9.5); c.alignment = WD_ALIGN_PARAGRAPH.CENTER

def page_field(par):
    r = par.add_run(); f1 = OxmlElement("w:fldChar"); f1.set(qn("w:fldCharType"), "begin"); r._r.append(f1)
    r2 = par.add_run(); it = OxmlElement("w:instrText"); it.set(qn("xml:space"), "preserve"); it.text = "PAGE"; r2._r.append(it)
    r3 = par.add_run(); f2_ = OxmlElement("w:fldChar"); f2_.set(qn("w:fldCharType"), "end"); r3._r.append(f2_)

def header_footer(sec, label):
    sec.different_first_page_header_footer = True
    hp = sec.header.paragraphs[0]; hp.text = ""; r = hp.add_run(f"{ROLL} | {STUDENT} | {label}"); r.font.size = Pt(9); r.font.name = FONT
    hp.alignment = WD_ALIGN_PARAGRAPH.RIGHT
    fp = sec.footer.paragraphs[0]; fp.text = ""; r = fp.add_run(f"{INST}, {UNIV}    |    Page "); r.font.size = Pt(9); page_field(fp)
    fp.alignment = WD_ALIGN_PARAGRAPH.CENTER

def title_page(d, doc_type):
    for line, sz, b in ((UNIV.upper(), 14, True), (INST, 13, True), ("", 12, False), (SUBJECT, 12, False)):
        p = d.add_paragraph(); r = p.add_run(line); r.font.size = Pt(sz); r.bold = b; p.alignment = WD_ALIGN_PARAGRAPH.CENTER
    for _ in range(4): d.add_paragraph()
    p = d.add_paragraph(); r = p.add_run(TITLE); r.bold = True; r.font.size = Pt(18); p.alignment = WD_ALIGN_PARAGRAPH.CENTER
    p = d.add_paragraph(); r = p.add_run(doc_type); r.font.size = Pt(13); p.alignment = WD_ALIGN_PARAGRAPH.CENTER
    for _ in range(5): d.add_paragraph()
    rows = [("Submitted by", STUDENT), ("Roll number", ROLL), ("Program / batch", BATCH), ("Institute", f"{INST}, {UNIV}"),
            ("Subject", SUBJECT), ("Date of submission", SUBMITTED)]
    t = d.add_table(rows=0, cols=2); t.alignment = WD_TABLE_ALIGNMENT.CENTER
    for k, v in rows:
        c = t.add_row().cells; c[0].text = ""; c[1].text = ""
        r = c[0].paragraphs[0].add_run(k); r.bold = True; c[1].paragraphs[0].add_run(v)
        c[0].width = Cm(4.5); c[1].width = Cm(10.5)
    for _ in range(3): d.add_paragraph()
    p = d.add_paragraph(); r = p.add_run("Historical simulation prepared after the performance window. Every selection, valuation, timing and weighting rule uses only "
                                         "information available on or before the formation date, Friday 31 July 2026. Educational exercise; not investment advice.")
    r.italic = True; r.font.size = Pt(10); p.alignment = WD_ALIGN_PARAGRAPH.CENTER
    d.add_page_break()


# =============================================================================
# RESEARCH REPORT
# =============================================================================
def build_report():
    d = base_doc(); header_footer(d.sections[0], "Financial Analytics Research Report"); title_page(d, "Research Report")
    H = lambda t, l=1: d.add_heading(t, level=l)

    # ---------------------------------------------------------------- 1
    H("1. Executive Summary and Investment Mandate")
    para(d, "The mandate was to build a long-only portfolio of Indian listed equities with a notional capital of INR 20 lakh, a horizon of more than three years "
            "and the NIFTY 50 as benchmark. The eligible universe was the NIFTY 500. The portfolio was formed at the close of Friday 31 July 2026 and its "
            "performance was measured to the last trading session on or before 31 October 2026, which was Friday 30 October 2026.")
    para(d, f"The process ran from the top down and then from the bottom up. Seven sectors were retained after a macro review, leaving {len(sc)} companies. "
            f"Each was scored on a sector-aware scorecard and tested against six gates covering profitability, earnings stability, returns, balance sheet, "
            f"value and liquidity. {int(sc.passes_all.sum())} companies passed every gate and a fixed rule selected eight: LUPIN, TCS, INFY, ITC, ABBOTINDIA, "
            "BPCL, CEATLTD and PFC. A technical rule set the entry date for each stock and a constrained minimum-variance optimiser set the weights.")
    para(d, f"Over the window the implemented portfolio returned {pc(P.cum_return)} against {pc(P.bench_cum_return)} for the NIFTY 50, an active return of "
            f"{pc(P.active_return)} (about {inr(P.active_return*2e6)}). Annualised volatility was {pc(P.vol)} against {pc(P.bench_vol)} for the index, beta was "
            f"{f2(P.beta)} and the maximum drawdown was {pc(P.max_drawdown)}. The Brinson-Fachler analysis places the gain in sector allocation and interaction "
            "rather than in stock selection. With 62 daily observations, none of these differences is statistically significant (Jensen's alpha t-statistic "
            f"{f2(P.jensen_alpha_t)}), and the result should be read as a description of one quarter rather than evidence of skill.")

    # ---------------------------------------------------------------- 2
    H("2. Sector Context and Screening Methodology")
    para(d, "At the formation date the Reserve Bank of India had held the repo rate at 5.25% with a neutral stance (June 2026 policy), while lowering its "
            "FY27 growth projection to 6.6% and raising its inflation projection to 5.1%. The 10-year government bond yield had risen to about 6.85% in July. "
            "According to the NSE factsheet the NIFTY 50 was down 6.68% for the year and traded at 20.8 times earnings and 3.0 times book. Oil-price volatility "
            "linked to West Asia and uncertainty over global trade policy were the main external risks. In that setting, cash-generative and lowly geared "
            "businesses trading below their own valuation history looked better placed than rate-sensitive or highly cyclical sectors.", "Macro view. ")
    para(d, "Financial Services, Information Technology, FMCG, Healthcare, Automobiles and Components, Oil and Gas, and Power were retained for structural "
            "demand, cash generation or defensiveness. Capital Goods and Consumer Services were excluded because valuations stood well above their history; "
            "Metals, Chemicals, Realty and Telecom for cyclicality, competition, rate sensitivity or stretched balance sheets (see Cover_&_Methodology).", "Sector filter. ")
    para(d, "Annual statements for FY2021 to FY2026 were taken from Screener.in, which compiles company filings, and multiples were computed from NSE "
            "closing prices on 31 July 2026. Each criterion was scored from 1 to 5 using within-sector percentile quintiles, so that a multiple is judged "
            "against the company's own sector. For non-financial companies the weights were valuation 30%, quality 25%, balance-sheet strength 20%, growth "
            "15% and governance 10%; financial companies were scored on P/B, P/E, ROE, ROA, leverage and growth instead of EV/EBITDA, ROCE and debt/equity.", "Scorecard. ")
    para(d, "A high score was not enough. A company also had to be profitable with stable operating profit in FY23 to FY26, earn ROCE of at least 15% and "
            "ROE of at least 12%, keep debt/equity at or below 1 (2 for utilities), report positive operating cash flow in four of five years, offer a "
            "margin of safety of at least 10% while trading below its own or its sector's median multiple, and trade at least INR 20 crore a day. The "
            "rule then took the best gate-passing stock in each sector and filled the list to eight by score, with no more than two per sector. Power produced "
            "no qualifier, so the portfolio covers six sectors.", "Gates and selection. ")

    # ---------------------------------------------------------------- 3
    H("3. Company Scorecards and Investment Rationale")
    para(d, "Intrinsic value is the median of three estimates: a two-stage FCFE model (FCFE = EPS x (1 - g/ROE), stage-one growth equal to the five-year EPS "
            "growth capped between 0% and 15%, terminal growth 5%); reversion to the company's own five-year median P/E (P/B for lenders); and the sector "
            "median P/E, or a justified P/B for lenders. The cost of equity is the 6.85% bond yield plus a Blume-adjusted beta times a 6.5% equity risk premium, "
            "bounded between 11% and 16%. The metric, sector median, data period, source and reason behind every score are in the Weighted_Scorecard tab.")
    t1 = sel.sort_values("score", ascending=False)
    table(d, pd.DataFrame({"Stock": t1.symbol, "Sector": t1.sector.map(short_sector),
                           "Score (1-5)": t1.score.map(f2), "P/E": t1.pe.map(lambda x: f2(x, 1)), "Own 5y P/E": t1.pe_5y_median.map(lambda x: f2(x, 1)),
                           "ROE": t1.roe.map(lambda x: pc(x, 1)), "Price 31-Jul": t1.price.map(lambda x: f"{x:,.1f}"), "IV (median)": t1.iv_mid.map(lambda x: f"{x:,.1f}"),
                           "IV range": [f"{a:,.0f}-{b:,.0f}" for a, b in zip(t1.iv_low, t1.iv_high)], "MoS": t1.margin_of_safety.map(lambda x: pc(x, 1))}),
          "Table 1. Selected stocks at formation (FY26 fundamentals; prices and intrinsic values in INR per share)", size=8.5,
          note="Source: Screener.in compilation of company filings; NSE closes via Yahoo Finance; author's calculations. MoS = 1 - price / IV (median).")
    notes = {
        "TCS": ("India's largest IT services firm. Scale and client relationships give ROCE of 63%, no debt and near-full cash conversion. At 17.4 times "
                "earnings against a 27.8 times own median, the price assumes generative AI will erode the business.", "a recovery in discretionary technology spending, large AI and cloud deals, and buybacks",
                "AI-led pricing pressure, a US or European slowdown and US visa or tariff policy", "two years of negative constant-currency growth, or an EBIT margin below 20%"),
        "INFY": ("The second-largest IT services firm, strong in digital, cloud and ERP work. It is debt-free with ROCE of 40% and a dividend yield above 4%, "
                 "yet trades at 15.6 times against a 24.4 times own median.", "large-deal momentum, margin programmes and a policy of returning about 85% of free cash flow",
                 "the same risks as TCS plus higher exposure to discretionary consulting", "guidance cut below zero growth or an operating margin below 19%"),
        "ITC": ("A dominant cigarette business with FMCG, agri and paperboard arms. Cigarette pricing power yields ROCE of 39%, net cash and a 5.2% dividend "
                "yield; at 17 times earnings it is far below the FMCG median of about 43 times.",
                "stable cigarette taxation and margin gains in FMCG", "a sharp tax increase, illicit trade and selling by ESG-constrained foreign investors",
                "cigarette volumes falling more than 5% for two quarters, or a cut in the payout"),
        "ABBOTINDIA": ("Abbott Laboratories' Indian arm, selling branded generics such as Thyronorm in India only. Strong brands give ROE of 35% with no debt; "
                       "at 38 times it trades below its own 47 times median.", "price increases and new products licensed from the parent",
                       "drug price controls, parent-level decisions on royalties and low free float", "sales growth below the Indian pharma market for four quarters"),
        "LUPIN": ("A generic drug maker whose EPS rose from INR 9 (FY23) to INR 117 (FY26) on US complex-generic launches. ROCE is 30% and debt/equity 0.29; "
                  "at 20.7 times it trades well below its 33 times median.",
                  "pipeline approvals and an Indian business growing faster than the market", "US price erosion, FDA warning letters and US tariffs on medicines",
                  "an EBITDA margin back below 18%, or a warning letter at a key US-supplying plant"),
        "BPCL": ("A state-owned refiner with about 23,000 fuel outlets. At 5.4 times earnings, ROE of 28% and a 5.4% dividend yield it is a deep-value income "
                 "stock, held at the 5% floor because of its beta.",
                 "stable crude prices, strong refining margins and LPG compensation", "a crude spike under administered retail prices and windfall taxes",
                 "retail prices frozen while crude stays high for two quarters, or net debt above 3 times EBITDA"),
        "CEATLTD": ("A tyre maker strong in the replacement market, with a growing share of off-highway and export tyres. Brand and distribution give ROCE of "
                    "19%; it trades at 19.9 times against a 24.6 times own median.",
                    "rural and two-wheeler demand recovery, softer rubber prices and export growth", "rubber and crude-linked cost spikes, Chinese imports and rising debt",
                    "a gross margin below 33% for two quarters, or debt/equity above 1.0"),
        "PFC": ("A government-owned power-sector lender and parent of REC, with cheap sovereign-linked funding. At 1.37 times book and ROE of 27% it offered "
                "a 34% margin of safety.",
                "loan demand from renewables and transmission, and better state-utility finances", "concentration in state-utility credit, provisioning rules and rising funding costs",
                "Stage-3 assets above 4%, or capital adequacy below 18%")}
    for s in t1.symbol:
        z = t1[t1.symbol == s].iloc[0]; n = notes[s]
        para(d, f"{n[0]} Catalysts: {n[1]}. Risks: {n[2]}. The thesis would be reconsidered on {n[3]}.",
             bold_lead=f"{s} ({z.company}). ")

    # ---------------------------------------------------------------- 4
    H("4. Technical Timing and Entry")
    para(d, "Fundamentals decided what to own; a technical rule decided only when to buy. The rule was fixed in advance and applied in the same way to every "
            "stock. A buy signal at the close of day t required three conditions: the close above its 200-day average or the 50-day average rising over ten "
            "sessions, so that the portfolio did not buy into a falling trend; RSI(14) below 70, so that it did not chase an overbought move; and MACD(12,26) "
            "above its nine-day signal line, as evidence that selling pressure had eased. Observation began at the 31 July close and the entry price was the "
            "close of the next session, t+1. A stock with no signal within 20 sessions was bought at the close of session 21, because the horizon is long and "
            "timing is only a refinement. Cash awaiting entry earned the T-bill rate, holdings were not rebalanced, and a position was sold at the next close if "
            "it closed 20% or more below its entry price.")
    e = sig.merge(sel[["symbol"]], on="symbol")
    table(d, pd.DataFrame({"Stock": e.symbol, "Close 31-Jul": e.form_close.map(lambda x: f"{x:,.1f}"), "RSI(14)": e.form_rsi14.map(lambda x: f2(x, 1)),
                           "Signal 31-Jul": e.form_signal.map(lambda x: "Yes" if x else "No"), "Signal / observation": e.observation_date.map(dt),
                           "Entry (close)": e.entry_date.map(dt), "Entry price": e.entry_price.map(lambda x: f"{x:,.1f}"),
                           "Basis": e.entry_type.str.replace(" (no signal in 20 sessions)", ""),
                           "Exit": [r if pd.isna(x) else f"{r}, {dt(x)}" for r, x in zip(e.exit_reason, e.exit_date)]}),
          "Table 2. Indicator values at formation and resulting entries", size=8.5,
          note="Indicators are causal: the value on day t uses closes up to day t. Source: Yahoo Finance (NSE closes); author's calculations.")
    para(d, "BPCL and PFC signalled on the formation date and were bought on 3 August; TCS and CEAT signalled in the first week. LUPIN, INFY, ITC and "
            "ABBOTINDIA reached the time stop and were bought on 28 August. PFC breached the stop-loss and was sold on 1 September. Figure 1 shows the chart "
            "evidence for TCS; the same chart for every stock is saved in output/charts_and_tables and shown on the dashboard. The same weights bought on "
            "31 July without the timing rule returned " + pc(perf.loc["implemented_no_timing", "cum_return"]) + ", against " + pc(P.cum_return) + " with it. "
            "Most of that gap came from holding T-bill cash while the time-stop stocks fell 7% to 9% in August, so it is not proof of timing skill.")
    figure(d, FIG("technical_entry_TCS.png"), "Figure 1. TCS: close, 50- and 200-day averages and entry marker (dashed line = formation date)", 14)

    # ---------------------------------------------------------------- 5
    H("5. Portfolio Weights, Diversification and Optimisation")
    para(d, "Weights were estimated from 738 daily returns between 1 August 2023 and 31 July 2026, all before formation. The constraints were long-only, fully "
            "invested, 5% to 25% in any one stock and no more than 30% in any sector. Equal weighting (12.5% each) is the baseline. Constrained minimum variance "
            "was chosen as the implemented portfolio before the window began, because it depends only on the covariance matrix and avoids unreliable estimates "
            "of expected return. The maximum-Sharpe portfolio on the same constrained frontier is reported as the alternative.")
    wt = W.copy()
    tw = pd.DataFrame({"Stock": wt.symbol, "Sector": wt.sector.map(short_sector),
                       "Equal weight": wt.w_equal.map(lambda x: pc(x)), "Minimum variance (implemented)": wt.w_minvar.map(lambda x: pc(x)),
                       "Maximum Sharpe": wt.w_maxsharpe.map(lambda x: pc(x)), "Amount (INR)": wt.amount_inr.map(lambda x: f"{x:,.0f}")})
    tw.loc[len(tw)] = ["Total", "", pc(wt.w_equal.sum()), pc(wt.w_minvar.sum()), pc(wt.w_maxsharpe.sum()), f"{wt.amount_inr.sum():,.0f}"]
    table(d, tw, "Table 3. Baseline and optimised weights", size=9)
    para(d, f"The average pairwise correlation was {f2(div.loc['w_minvar','avg_pairwise_corr'])}, but it was uneven: TCS and INFY had a correlation of 0.75 and "
            "BPCL and PFC 0.51, so the two IT stocks behave almost as one position. The minimum-variance portfolio has an effective number of holdings of "
            f"{f2(div.loc['w_minvar','effective_n'])} (sector effective number {f2(div.loc['w_minvar','sector_effective_n'])}), against 8.0 for equal weight and "
            f"{f2(div.loc['w_maxsharpe','effective_n'])} for maximum Sharpe. It places ITC at the 25% cap, gives large weights to TCS and ABBOTINDIA, and "
            "pushes the high-beta BPCL and PFC to the 5% floor.")
    para(d, "Estimation risk is material. Maximum-Sharpe weights follow trailing mean returns, which are noisy; CEAT's weight moves from 16% with a one-year "
            "look-back to 25% with two years, 10% with three and 23% with five, and BPCL swings between 5% and 25%. Minimum-variance weights are steadier, "
            "with ITC at 25% in every window and TCS between 7% and 24%. The optimiser output is therefore one reasonable answer under stated inputs rather "
            "than a uniquely correct allocation.")
    figure(d, FIG("fig03_correlation_heatmap.png"), "Figure 2. Correlation of daily returns in the estimation window", 11.5)

    # ---------------------------------------------------------------- 6
    H("6. Performance Period, Benchmark, Data and Methodology")
    para(d, "The base value is the closing value on Friday 31 July 2026, with all capital in cash. The first return is Monday 3 August and the last observation "
            "is Friday 30 October 2026, because 31 October 2026 fell on a Saturday. This gives 62 daily returns. The benchmark is the NIFTY 50 price index; its "
            "sector weights for attribution come from the NSE Indices factsheet dated 31 July 2026.")
    para(d, "Prices are closes adjusted for splits and bonuses using the data vendor's adjustment factors. The main series is a price return, which matches "
            "the price-index benchmark; a dividend-inclusive version, using the vendor's adjusted close, returned "
            f"{pc(perf.loc['implemented_total_ret','cum_return'])}. Daily returns are simple (discrete) throughout. The portfolio is valued from share holdings, "
            "so weights drift with prices. Transaction costs are 15 basis points each way. The risk-free rate is 5.26% a year, the cut-off yield of the 91-day "
            "Treasury bill auction in August 2026, converted to a daily rate as (1 + Rf)^(1/252) - 1; the Sortino ratio uses the same rate as its minimum "
            "acceptable return. Volatility, beta, maximum drawdown, historical VaR and ES and the information ratio were recomputed with PerformanceAnalytics "
            "and agree with the project's own functions to at least five decimal places.")

    # ---------------------------------------------------------------- 7
    H("7. Risk and Return Results")
    figure(d, FIG("fig01_portfolio_vs_benchmark_growth.png"), "Figure 3. Growth of INR 20 lakh against the NIFTY 50", 15.5)
    m = mon.copy()
    table(d, pd.DataFrame({"Month": pd.to_datetime(m.month + "-01").dt.strftime("%b-%Y"), "Portfolio": m.port_return.map(pc),
                           "NIFTY 50": m.bench_return.map(pc), "Active": m.active_return.map(pc)}), "Table 4. Monthly returns", size=9.5)
    para(d, "August was weak for the portfolio (-3.23% against -1.24%). PFC fell about 21% and hit its stop-loss, and CEAT and TCS were bought after short "
            "rallies that faded, at prices about 9% and 4% above their 31 July closes. In the September sell-off, when the index lost 6.06%, the low-beta "
            "weighting held the loss to 3.69% as ITC and ABBOTINDIA rose. October's rebound (4.11% against 1.91%) was led by IT, with TCS up about 22% and "
            "INFY about 19% in the month.")
    rows = [("Cumulative return", pc(P.cum_return), pc(P.bench_cum_return)), ("Annualised return", pc(P.ann_return), pc(P.bench_ann_return)),
            ("Annualised volatility", pc(P.vol), pc(P.bench_vol)), ("Beta / R-squared", f"{f2(P.beta)} / {f2(P.r_squared)}", "1.00 / 1.00"),
            ("Maximum drawdown (duration)", f"{pc(P.max_drawdown)} ({int(P.dd_duration)} sessions)", "-"),
            ("Downside deviation (MAR = Rf)", pc(P.downside_dev), "-"), ("Tracking error", pc(P.tracking_error), "-"),
            ("Sharpe ratio", f2(P.sharpe), f2(P.bench_sharpe)), ("Sortino ratio", f2(P.sortino), "-"), ("Treynor ratio", pc(P.treynor), "-"),
            ("Information ratio", f2(P.info_ratio), "-"), ("M-squared (excess over benchmark)", f"{pc(P.m2)} ({pc(P.m2_excess)})", pc(P.bench_ann_return)),
            ("Jensen's alpha, annualised (t, p)", f"{pc(P.jensen_alpha_ann)} ({f2(P.jensen_alpha_t)}, {f2(P.jensen_alpha_p)})", "-")]
    table(d, pd.DataFrame(rows, columns=["Measure", "Portfolio", "NIFTY 50"]), "Table 5. Return, risk and risk-adjusted measures (03-Aug to 30-Oct-2026)",
          size=9.5, widths=[7, 5.5, 3.5])
    para(d, f"Because the market fell, every absolute ratio is negative and the comparison is what matters. The portfolio's Sharpe ratio of {f2(P.sharpe)} is "
            f"less negative than the index's {f2(P.bench_sharpe)}, M-squared exceeds the benchmark return by {pc(P.m2_excess)} at equal volatility, and the "
            f"information ratio is {f2(P.info_ratio)}. A beta of {f2(P.beta)} with an R-squared of only {f2(P.r_squared)} means most of the portfolio's risk was "
            "specific to its stocks rather than driven by the market. The maximum drawdown of -9.21% was reached on 8 October; the portfolio stayed below its "
            "starting value for the whole window, so the drawdown duration is cut off at the window end.")
    figure(d, FIG("fig02_drawdown.png"), "Figure 4. Drawdown from running peak", 15)
    tr = tail.iloc[0]
    table(d, pd.DataFrame([("Historical", pc(tr.var_hist_1d), pc(tr.es_hist_1d), f"{tr.var_hist_1d*2e6:,.0f}", f"{tr.es_hist_1d*2e6:,.0f}"),
                           ("Parametric (normal)", pc(tr.var_param_1d), pc(tr.es_param_1d), f"{tr.var_param_1d*2e6:,.0f}", f"{tr.es_param_1d*2e6:,.0f}"),
                           ("Monte Carlo (20,000 draws)", pc(tr.var_mc_1d), pc(tr.es_mc_1d), f"{tr.var_mc_1d*2e6:,.0f}", f"{tr.es_mc_1d*2e6:,.0f}"),
                           ("Historical, performance window", pc(tail.iloc[1].var_hist_1d), pc(tail.iloc[1].es_hist_1d), f"{tail.iloc[1].var_hist_1d_inr:,.0f}", f"{tail.iloc[1].es_hist_1d_inr:,.0f}")],
                          columns=["Method (estimation window unless stated)", "VaR 95%", "ES 95%", "VaR (INR)", "ES (INR)"]),
          "Table 6. One-day Value at Risk and Expected Shortfall at 95%, implemented weights", size=9.5)
    para(d, "The three-year window is the main basis for tail risk because the performance window holds only 62 returns, about three of them in the 5% tail. "
            "Historical ES is above parametric ES on the long window, which points to fatter tails than the normal distribution allows. With one-, two- and "
            "three-year look-backs the 95% historical VaR is 1.50%, 1.46% and 1.34%, and the 99% VaR is about 2.4%. Scaling to ten days by the square root of "
            "time gives about 4.25%, which assumes independent returns. None of these figures is a reliable forecast of extreme losses.")

    # ---------------------------------------------------------------- 8
    H("8. Contribution Analysis and Brinson-Fachler Attribution")
    c = con.sort_values("contribution", ascending=False)
    table(d, pd.DataFrame({"Stock": c.symbol, "Weight": c.weight.map(pc), "Holding return": c.sleeve_return.map(pc), "Contribution": c.contribution.map(pc),
                           "P&L (INR)": c.pnl_inr.map(lambda x: f"{x:,.0f}")}), "Table 7. Contribution to portfolio return (sums to the portfolio return)", size=9.5)
    para(d, "Each stock's sleeve, including cash held before entry and its transaction costs, is tracked in rupees, and contribution is that sleeve's profit or "
            "loss divided by initial capital, so the contributions add to the portfolio return. TCS (+0.36%) and INFY (+0.29%) contributed most; CEAT (-0.98%), "
            "PFC (-0.88%), LUPIN (-0.74%) and BPCL (-0.69%) cost most. Holding CEAT, PFC and BPCL near the 5% floor limited the damage when each fell 14% to "
            "18%; with equal weights the same eight stocks lost " + pc(perf.loc["equal_weight", "cum_return"]) + ".")
    figure(d, FIG("fig04_stock_contribution.png"), "Figure 5. Contribution of each stock", 13.5)
    b = bf.copy(); b["sector"] = b.sector.map(short_sector)
    table(d, pd.DataFrame({"Sector": b.sector, "wp": b.wp.map(pc), "wb": b.wb.map(pc), "Rp": b.rp.map(pc), "Rb": b.rb.map(pc),
                           "Allocation": b.allocation.map(pc), "Selection": b.selection.map(pc), "Interaction": b.interaction.map(pc), "Total": b.total.map(pc)}),
          "Table 8. Brinson-Fachler attribution against the NIFTY 50, 31-Jul to 30-Oct-2026", size=8.5,
          note="wb: NSE factsheet weights at 31-Jul-2026. Rb: NSE sectoral indices as proxies; 'Other sectors' return backed out so that the benchmark reconciles to the NIFTY 50.")
    aa = pd.read_csv(os.path.join(ROOT, "data", "return_attribution_all_portfolios.csv")); aa = aa[aa.sector == "TOTAL"]
    table(d, pd.DataFrame({"Portfolio": aa.portfolio, "Return": aa.rp.map(pc), "Active": aa.total.map(pc), "Allocation": aa.allocation.map(pc),
                           "Selection": aa.selection.map(pc), "Interaction": aa.interaction.map(pc)}),
          "Table 9. Brinson-Fachler totals for every portfolio version built from the eight stocks", size=9,
          note="Source: data/return_attribution_all_portfolios.csv; stock-level return and risk contributions for each version are in data/risk_return_contribution_all_portfolios.csv. Returns here include the entry cost on 31-Jul for the no-timing version.")
    para(d, f"Allocation is (wp - wb)(Rb,s - Rb), selection is wb(Rp,s - Rb,s) and interaction is (wp - wb)(Rp,s - Rb,s). The three effects sum to the active "
            f"return of {pc(P.active_return)}. Allocation added {pc(bf.allocation.iloc[-1])}: the portfolio held 5% in financials against 36% in the index and "
            f"was overweight healthcare and IT, both of which beat the index. Selection cost {pc(bf.selection.iloc[-1])}, mostly because PFC fell 17.5% while "
            "the financial-services index fell 7.1%, and because the IT pair and the two pharma stocks lagged their sector indices. Interaction added "
            f"{pc(bf.interaction.iloc[-1])}, largely because ITC, at 25% of the portfolio, was flat while the FMCG index fell 11.2%. The sector indices are "
            "proxies and are not identical to the NIFTY 50's own sector sub-portfolios, so the split between effects is approximate. Tracking error was "
            f"{pc(P.tracking_error)} annualised, which is high for a quarter and reflects a portfolio that looks very different from its benchmark.")

    # ---------------------------------------------------------------- 9
    H("9. Dashboard Design, Investor Insights and Limitations")
    para(d, "The R Shiny dashboard (app/app.R, using bslib, plotly and DT) reads the CSV files in the data folder and computes every figure when it runs. A "
            "sidebar sets the portfolio version, date range, sectors, stocks and VaR confidence level, and every panel responds to these filters. The ten panels "
            "are Executive Overview (headline figures, growth chart, mandate and version comparison), Holdings and Rationale (holdings table, sector weights, the "
            "thesis for the selected stock and its technical chart), Performance, Risk and Diversification, Risk-Adjusted Metrics (with definitions), Tail Risk, "
            "Attribution, Optimization, Interactive Filters (the selection as a sub-portfolio with a downloadable table) and Investor Commentary, written "
            "from the data. The styling is grayscale, with colour kept for positive and negative bars.")
    para(d, f"The dashboard is published on shinyapps.io at {DASHBOARD_URL}. A second copy runs as a static Shinylive site on GitHub Pages, "
            f"with R executing in the reader's browser, at {DASHBOARD_URL_ALT}; its first load takes about half a minute. Both read the same "
            "inputs, stored in data/rds/dashboard_data.rds.")
    figure(d, SHOT("01_Executive_Overview.png"), "Figure 6. Dashboard, Executive Overview panel", 15.5)
    para(d, "Four points stand out for an investor. In a falling market the portfolio lost less than the index because its low-beta, low-correlation "
            "construction worked as intended. Over this short window the gain came from sector positioning rather than from picking stocks within sectors. The "
            "weighting method mattered more than the stock list: with the same eight stocks, equal weight lost 6.57% and maximum Sharpe 10.52%. The higher-beta "
            "value stocks were the main source of loss, and one stop-loss was triggered.")
    para(d, "Three months cannot test a three-year value thesis, and ratios, alpha and tail estimates from the window are descriptive only. The universe is "
            "the NIFTY 500 list as published in December 2026, not the July list, which introduces survivorship bias. Fundamentals come from a secondary "
            "compilation and should be checked against annual reports; pledging, auditor remarks and related-party data were not available systematically. "
            "Enterprise value excludes cash. Taxes and market impact are ignored, and the attribution relies on proxy sector indices.", "Limitations. ")

    # ---------------------------------------------------------------- 10
    H("10. Conclusion, Source Log and Disclaimer")
    para(d, f"The exercise followed a complete and reproducible process: a macro and sector filter, a sector-aware scorecard with explicit gates and "
            f"intrinsic values, a rule-based entry, constrained optimisation, and performance, risk and attribution analysis delivered through an interactive "
            f"dashboard. The portfolio beat the NIFTY 50 by {pc(P.active_return)} in a falling market with a beta of {f2(P.beta)}. The margin came from defensive "
            "allocation rather than demonstrated stock-selection skill, and the sample is too short for statistical confidence. The investment cases for the "
            "long-term holdings remain intact. PFC was sold by rule, and under the mandate its capital would be redeployed at the next scheduled review.")
    H("Source log", 2)
    for _, r in src.iterrows():
        p = d.add_paragraph(); p.paragraph_format.left_indent = Cm(0.8); p.paragraph_format.first_line_indent = Cm(-0.8); p.paragraph_format.space_after = Pt(3)
        acc = "" if pd.isna(r.accessed) or r.accessed == "n/a" else f" Accessed {r.accessed}."
        url = "" if pd.isna(r.url) or r.url in ("n/a", "Student assumption") else f" {r.url}."
        run = p.add_run(f"[{r.id}] {r.source}.{url}{acc} Period: {r.period_covered}. Type: {r.type}."); run.font.size = Pt(10)
    H("Disclaimer", 2)
    para(d, "This report is an academic exercise prepared for the Financial Analytics practical assignment at Sri Balaji University, Pune. It is a historical "
            "simulation built after the performance window, using rules fixed on information available on 31 July 2026. It is not investment advice or a "
            "recommendation to buy or sell any security. Figures from secondary sources may contain errors and should be verified against primary filings. "
            "AI tools assisted with coding and drafting; the analysis, choices and conclusions are the author's.", size=11)
    H("Appendix: Supporting files", 2)
    para(d, "Workbook: reports/MM2527104_Devi_Prasad_Samantaray_Screening_Scorecard.xlsx. R scripts: scripts/01-04 (with helpers 00, 05 and 07). Data: data/. "
            f"Dashboard: app/app.R (web links: {DASHBOARD_URL} and {DASHBOARD_URL_ALT}), inputs in data/rds, screenshots in output/dashboard_screenshots. "
            "CSV outputs for all portfolio versions: data/performance_evaluation_master.csv, data/risk_return_contribution_all_portfolios.csv, "
            "data/return_attribution_all_portfolios.csv. Charts and tables: output/charts_and_tables.", size=11)

    f = os.path.join(ROOT, "reports", f"{ROLL}_Devi_Prasad_Samantaray_Research_Report.docx"); d.save(f); return f, d


# =============================================================================
# EXECUTIVE SUMMARY (client-facing, about two pages)
# =============================================================================
def build_summary():
    d = base_doc(); d.styles["Normal"].font.size = Pt(11)
    sec = d.sections[0]; sec.top_margin = sec.bottom_margin = Cm(2.0)
    header_footer(sec, "Executive Summary"); sec.different_first_page_header_footer = False
    p = d.add_paragraph(); r = p.add_run(f"{UNIV}  |  {INST}"); r.font.size = Pt(10); p.alignment = WD_ALIGN_PARAGRAPH.CENTER
    p = d.add_paragraph(); r = p.add_run("Value Equity Portfolio: Executive Summary for the Investor"); r.bold = True; r.font.size = Pt(15); p.alignment = WD_ALIGN_PARAGRAPH.CENTER
    p = d.add_paragraph(); r = p.add_run(f"Prepared by {STUDENT} ({ROLL}), {BATCH}  |  {SUBMITTED}"); r.font.size = Pt(10); p.alignment = WD_ALIGN_PARAGRAPH.CENTER
    H = lambda t: d.add_heading(t, level=2)
    H("Your portfolio in brief")
    para(d, "We invested a notional INR 20 lakh on 31 July 2026 in eight Indian companies that are profitable, carry little debt, generate cash and were "
            "trading below our estimate of their value. The aim is long-term growth over three years or more. The portfolio is measured against the NIFTY 50.")
    k = [("Value on 30-Oct-2026", inr(2e6 * (1 + P.cum_return))), ("Portfolio return", pc(P.cum_return)), ("NIFTY 50 return", pc(P.bench_cum_return)),
         ("Ahead of the index by", pc(P.active_return)), ("Largest fall from peak", pc(P.max_drawdown)), ("Market sensitivity (beta)", f2(P.beta))]
    table(d, pd.DataFrame(k, columns=["Measure (31-Jul to 30-Oct-2026)", "Result"]), None, size=10, widths=[8, 5])
    H("What we own and why")
    c = W.merge(sel[["symbol", "company", "margin_of_safety"]], on="symbol").sort_values("implemented", ascending=False)
    table(d, pd.DataFrame({"Company": c.company, "Sector": c.sector.map(short_sector),
                           "Weight": c.implemented.map(lambda x: pc(x, 1)), "Amount (INR)": c.amount_inr.map(lambda x: f"{x:,.0f}"),
                           "Discount to value": c.margin_of_safety.map(lambda x: pc(x, 0))}), None, size=9.5)
    para(d, "The largest holdings are ITC, TCS and Abbott India: steady, cash-rich businesses whose share prices move less than the market. Lupin and Infosys "
            "add growth at reasonable prices. BPCL, PFC and CEAT are cheaper but more volatile, so each was kept small. Weights were set to keep overall "
            "swings low, with no stock above 25% and no sector above 30%. We bought each stock only when its price trend confirmed the case, or after four "
            "weeks at the latest.")
    H("How the quarter went")
    para(d, "The market fell during the quarter and your portfolio fell less. August was difficult: PFC dropped about 21% and was sold under our 20% loss "
            "limit, and two purchases were made just before short rallies faded. In September the index lost 6.1% while the portfolio lost 3.7%, helped by ITC "
            "and Abbott India. In October the portfolio gained 4.1% against 1.9% for the index, led by TCS and Infosys.")
    para(d, "Most of the advantage came from where we invested rather than which companies we picked within each sector. Holding little in banks and "
            "financials, and more in healthcare, IT and ITC, helped. Within sectors, our choices were mixed: PFC, CEAT and BPCL fell more than their sectors.")
    H("Risk")
    para(d, f"Based on the last three years of prices, on a normal day there is about a 1-in-20 chance of losing more than {inr(tail.iloc[0].var_hist_1d_inr)} "
            f"(about {pc(tail.iloc[0].var_hist_1d)}); on those bad days the average loss would be about {inr(tail.iloc[0].es_hist_1d_inr)}. The main risks are oil "
            "prices, a rise in interest rates, changes in tobacco or drug-price rules, and US trade and technology spending. Two IT holdings tend to move together, "
            "so the portfolio behaves like roughly six independent positions rather than eight.")
    H("What this means for you")
    para(d, "Three months is too short to judge a strategy designed for three years or more, and the lead over the index is not yet statistically meaningful. "
            "The reasons for owning each company remain in place. We will review the holdings, redeploy the cash released by the PFC sale and check each "
            "company against its warning signs at the next scheduled review. The interactive dashboard lets you explore the results by stock, sector and "
            f"date: {DASHBOARD_URL}")
    p = d.add_paragraph(); r = p.add_run("This is an academic historical simulation prepared for coursework at Sri Balaji University, Pune, using information "
                                         "available on 31 July 2026. It is not investment advice. Past performance does not indicate future results.")
    r.italic = True; r.font.size = Pt(9)
    f = os.path.join(ROOT, "reports", f"{ROLL}_Devi_Prasad_Samantaray_Executive_Summary.docx"); d.save(f); return f


def to_pdf(docx_path):
    """Export to PDF through MS Word (PowerShell COM automation); returns the page count."""
    import subprocess
    pdf = docx_path[:-5] + ".pdf"
    ps = (f"$w = New-Object -ComObject Word.Application; $w.Visible = $false; $d = $w.Documents.Open('{docx_path}'); "
          f"$null = $d.Fields.Update(); $d.SaveAs([ref]'{pdf}', [ref]17); $n = $d.ComputeStatistics(2); $d.Close($false); $w.Quit(); $n")
    out = subprocess.run(["powershell", "-NoProfile", "-Command", ps], capture_output=True, text=True)
    return out.stdout.strip() or out.stderr.strip()


if __name__ == "__main__":
    rep, d = build_report(); summ = build_summary()
    body = []; on = False
    for p in d.paragraphs:
        if p.style.name.startswith("Heading 1") and p.text.startswith("1."): on = True
        if p.text.startswith("Source log"): on = False
        if on: body.append(p.text)
    print("Report words (sections 1-10 prose, excl. tables and source log):", len(" ".join(body).split()))
    print("saved", rep); print("saved", summ)
    if "--pdf" in sys.argv:
        print("Report pages:", to_pdf(rep)); print("Summary pages:", to_pdf(summ))
