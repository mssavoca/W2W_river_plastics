"""References added in R1. Metadata from Crossref (checked 29 December 2026) and the CCLEAN project page."""
MAIN = {}
REFS = {
 "haverson": dict(DOI="10.1029/2025WR042595", title="High Frequency Storm Sampling and Analysis of Hysteretic Transport Behavior Offers Insights Into Dynamic Microplastic Activation, Flux and Depletion Within a Peri-Urban Stream", journal="Water Resources Research", abbr="Water Resour. Res.", vol="62", issue="10", page="e2025WR042595", year=2026, au=["Haverson, Lee P.", "Mignanelli, Lisa", "Schneidewind, Uwe", "Krause, Stefan"]),
 "murphy25": dict(DOI="10.1016/j.jenvman.2025.127445", title="Quantifying microplastic fluvial flux from a coastal watershed—A microplastic rating curve approach", journal="Journal of Environmental Management", abbr="J. Environ. Manage.", vol="394", page="127445", year=2025, au=["Murphy-Hagan, Clare", "Gray, Andrew B.", "Singh, Samiksha", "Hapich, Hannah", "Cowger, Win"]),
 "haney": dict(DOI="10.1098/rsta.2023.0023", title="The influence of flow on the amount, retention and loss of plastic pollution in an urban river", journal="Philosophical Transactions of the Royal Society A: Mathematical, Physical and Engineering Sciences", abbr="Philos. Trans. R. Soc., A", vol="383", issue="2307", page="20230023", year=2025, au=["Haney, Jacob", "Zhu, Xia", "Long, Mary", "Schwenk, Bailey A.", "Hoellein, Timothy J.", "Wollheim, Wilfred M.", "Lammers, Richard B.", "Zuidema, Shan", "Rochman, Chelsea M."]),
 "waldschlager": dict(DOI="10.1016/j.earscirev.2022.104021", title="Learning from natural sediments to tackle microplastics challenges: A multidisciplinary perspective", journal="Earth-Science Reviews", abbr="Earth-Sci. Rev.", vol="228", page="104021", year=2022, au=["Waldschläger, Kryss", "Brückner, Muriel Z. M.", "Carney Almroth, Bethanie", "Hackney, Christopher R.", "Adyel, Tanveer Mehedi", "Alimi, Olubukola S.", "Belontz, Sara Lynn", "Cowger, Win", "Doyle, Darragh", "Gray, Andrew", "Kane, Ian", "Kooi, Merel", "Kramer, Matthias", "Lechthaler, Simone", "Michie, Laura", "Nordam, Tor", "Pohl, Florian", "Russell, Catherine", "Thit, Amalie", "Umar, Wajid", "Valero, Daniel", "Varrani, Arianna", "Warrier, Anish Kumar", "Woodall, Lucy C.", "Wu, Nan"]),
 "thornton": dict(DOI="10.1016/j.chemosphere.2023.138875", title="The influence of complex matrices on method performance in extracting and monitoring for microplastics", journal="Chemosphere", abbr="Chemosphere", vol="334", page="138875", year=2023, au=["Thornton Hampton, Leah M.", "De Frond, Hannah", "Gesulga, Kristine", "Kotar, Syd", "Lao, Wenjian", "Matuch, Cindy", "Weisberg, Stephen B.", "Wong, Charles S.", "Brander, Susanne", "Christansen, Silke", "Cook, Cayla R.", "Du, Fangni", "Ghosal, Sutapa", "Gray, Andrew B.", "Hankett, Jeanne", "Helm, Paul A.", "Ho, Kay T.", "Kefela, Timnit", "Lattin, Gwendolyn", "Lusher, Amy", "Mai, Lei", "McNeish, Rachel E.", "Mina, Odette", "Minor, Elizabeth C.", "Primpke, Sebastian", "Rickabaugh, Keith", "Renick, Violet C.", "Singh, Samiksha", "van Bavel, Bert", "Vollnhals, Florian", "Rochman, Chelsea M."]),
 "thiele": dict(DOI="10.1016/j.marpolbul.2019.03.003", title="Evaluation of existing methods to extract microplastics from bivalve tissue: Adapted KOH digestion protocol improves filtration at single-digit pore size", journal="Marine Pollution Bulletin", abbr="Mar. Pollut. Bull.", vol="142", page="384-393", year=2019, au=["Thiele, Christina J.", "Hudson, Malcolm D.", "Russell, Andrea E."]),
 "mint20": dict(DOI="10.1016/j.watres.2020.115723", title="A systems approach to understand microplastic occurrence and variability in Dutch riverine surface waters", journal="Water Research", abbr="Water Res.", vol="176", page="115723", year=2020, au=["Mintenig, S. M.", "Kooi, M.", "Erich, M. W.", "Primpke, S.", "Redondo-Hasselerharm, P. E.", "Dekker, S. C.", "Koelmans, A. A.", "van Wezel, A. P."]),
 "mint25": dict(report=True, web=True, URL="https://github.com/rivm-syso/MicroplasticsERA_water", title="Microplastics in het oppervlaktewater van de Dommel", year=2025, pub="Wageningen University & Research", au=["Mintenig, S. M.", "Hunnestad, A.", "Koelmans, A. A."]),
 "cclean": dict(web=True, URL="https://amarine.com/projects/central-coast-long-term-environmental-assessment-network-cclean-microplastics-pilot-study", title="Central Coast Long-term Environmental Assessment Network (CCLEAN) Microplastics Pilot Study", au=["Applied Marine Sciences, Inc."]),
}
SHARED = {"aban": "38", "white": "39"}   # already in the main reference list

def item(k):
    if k in SHARED: return MAIN[SHARED[k]]
    r = REFS[k]; uid = "r1-" + k
    if r.get("report"): d = {"id": uid, "type": "report", "title": r["title"], "publisher": r["pub"], "issued": {"date-parts": [[r["year"]]]}, "URL": r["URL"], "author": [dict(zip(("family", "given"), a.split(", ", 1))) for a in r["au"]], "accessed": {"date-parts": [[2026, 12, 29]]}}; u = r["URL"]
    elif r.get("web"): d = {"id": uid, "type": "webpage", "title": r["title"], "URL": r["URL"], "author": [{"literal": r["au"][0]}], "accessed": {"date-parts": [[2026, 12, 29]]}}; u = r["URL"]
    else:
        d = {"id": uid, "type": "article-journal", "container-title": r["journal"], "container-title-short": r["abbr"], "DOI": r["DOI"], "page": r["page"], "title": r["title"], "volume": r["vol"], "issued": {"date-parts": [[r["year"]]]},
             "author": [dict(zip(("family", "given"), a.split(", ", 1))) for a in r["au"]], "URL": "https://doi.org/" + r["DOI"]}
        if r.get("issue"): d["issue"] = r["issue"]
        u = d["URL"]
    return {"id": uid, "uris": [u], "itemData": d}

def text(k):
    """Reference in the ACS style used by the document."""
    if k in SHARED: d = MAIN[SHARED[k]]["itemData"]; return fmt([f"{a['family']}, {a.get('given', '')}" for a in d["author"]], d["title"], d.get("container-title-short") or d.get("journalAbbreviation") or d["container-title"], d["issued"]["date-parts"][0][0], d.get("volume"), d.get("issue"), d.get("page"), d.get("DOI"))
    r = REFS[k]
    if r.get("report"): return "; ".join(r["au"]) + f" *{r['title']}*; {r['pub']}, {r['year']}. Data: {r['URL']} (accessed 2026-12-29)."
    if r.get("web"): return f"{r['au'][0]} *{r['title']}*. {r['URL']} (accessed 2026-12-29)."
    return fmt(r["au"], r["title"], r["abbr"], r["year"], r["vol"], r.get("issue"), r["page"], r["DOI"])

def fmt(au, title, j, y, v, iss, pg, doi):
    def ini(a):
        f, g = (a.split(", ", 1) + [""])[:2]; return f"{f}, " + " ".join("-".join(x[0] + "." for x in w.split("-") if x) for w in g.replace(".", ". ").split())
    names = [ini(a) for a in au]; names = names[:10] + ["et al."] if len(names) > 15 else names; title = title.rstrip(".")
    return "; ".join(names).replace("; et al.", "; et al.") + ("" if names[-1].endswith(".") else ".") + f" {title}. *{j}* **{y}**, *{v}*" + (f" ({iss})" if iss else "") + (f", {pg.replace('-', '–')}" if pg else "") + f". https://doi.org/{doi}"
