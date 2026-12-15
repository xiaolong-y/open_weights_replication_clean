"""Export the six quantitative tables directly from the analysis estimates."""
import csv
from decimal import Decimal, ROUND_HALF_UP
from pathlib import Path


def write_table(number, rows):
    path = Path("tables") / f"table_{number}.csv"
    with path.open("w", encoding="utf-8", newline="") as out:
        csv.writer(out, lineterminator="\n").writerows(rows)


def main():
    with open("outputs/claims.csv", encoding="utf-8", newline="") as source:
        values = {r["key"]: Decimal(r["value"]) for r in csv.DictReader(source)}
    Path("tables").mkdir(exist_ok=True)

    def count(key):
        value = values[key]
        if value != int(value):
            raise ValueError(f"{key} is not a count")
        return f"{int(value):,}"

    def point(key):
        rounded = values[key].quantize(Decimal("0.1"), rounding=ROUND_HALF_UP)
        return str(rounded).replace("-", "−")

    def estimate(key):
        return f"{point(key)} ({point(key + '_cr1')})"

    def access(label, key):
        return [label, count(key), count(key + "_observed"),
                count(key + "_missing"), point(key + "_pct")]

    write_table("1", [
        ["Measure and eligible releases", "Yes", "Known", "Missing", "Share (%)"],
        [f"All classified releases from {count('cn5_firms')} Chinese publishers", "", "", "", ""],
        ["Public weights 𝑊", count("cn5_open"), count("cn5_rows"), 0, point("cn5_rate")],
        [f"Among the {count('cn5_open')} public-weight releases", "", "", "", ""],
        access("Epoch unrestricted license 𝑈", "cn5_open_unrestricted"),
        access("Downloadable training code 𝑇", "cn5_open_code"),
        [f"Among the {count('cn5_specialist_open')} public-weight releases by Chinese frontier AI labs",
         "", "", "", ""],
        access("No prior commercial consent clause found 𝑃", "cn5_open_no_approval"),
    ])

    screens = [
        ("All records in the December 12 source file", "frameN"),
        ("In the date window with an eligible domain", "catalogue_rows"),
        ("After duplicate and scope review", "kept"),
        ("With an open or closed classification", "classified"),
        ("Open", "world_open"),
        ("Closed", "nonPublic"),
        ("Chinese or US industry publisher with a single-country attribution", "fresh"),
        ("At least two classified entries", "n2_rows"),
        ("At least five classified entries", "n5_rows"),
        ("At least five entries, with known terms for the outcome comparison", "m_5_weights_n"),
    ]
    write_table("A1", [["Screen", "Catalog entries"]] +
                [[label, count(key)] for label, key in screens])

    rows = [["", "Publishers", "", "Mean open share (%)", "", "Gap"],
            ["Minimum entries", "China", "US", "China", "US", "(points)"]]
    for n, label in [(1, "One"), (2, "Two"), (5, "Five")]:
        key = f"entry{n}"
        rows.append([label, count(key + "cn"), count(key + "us"),
                     point(key + "cnshare"), point(key + "usshare"), point(key + "gap")])
    write_table("A2", rows)

    rows = [["", "China less United States", "", "Difference"],
            ["Outcome", "Diversified", "Frontier AI labs", "between gaps"]]
    for n, panel in [(5, "A. At least five"), (2, "B. At least two")]:
        entries = count(f"m_{n}_weights_n")
        firms = count(f"n{n}_firms")
        rows.append([f"{panel} releases, {entries} entries from {firms} publishers", "", "", ""])
        for key, label in [("weights", "Public weights"), ("unrestricted", "Unrestricted"),
                           ("restricted", "Restricted")]:
            rows.append([label] + [estimate(f"m_{n}_{key}_{term}")
                                   for term in ("div_gap", "spec_gap", "interaction")])
    write_table("A3", rows)

    rows = [["", "May–July 2025", "", "May–July 2026", ""],
            ["Developer and access", "Tokens (%)", "Cost (%)", "Tokens (%)", "Cost (%)"]]
    for region, status in [("China", "open"), ("US", "closed"), ("US", "open"),
                           ("China", "closed"), ("Other", "open"), ("Other", "closed")]:
        rows.append([f"{region}, {status}"] +
                    [point(f"world{region}{status}{metric}{year}")
                     for year in (2025, 2026) for metric in ("total_m", "cost")])
    write_table("A4", rows)

    rows = [["Sample or timing rule", "Firms", "Firm-days", "Raw change", "Adjusted"]]
    for key, label in [("checked_date", "Checked dates, one year"),
                       ("date", "Original catalog dates"), ("high", "Omit disputed locations"),
                       ("half", "180 days on either side"), ("lag", "Omit first 90 days after")]:
        rows.append([label, count(key + "_firms"), count(key + "_days"),
                     point(key + "_raw"), point(key + "_fe")])
    write_table("A5", rows)
    print("Exported tables 1 and A1–A5 from outputs/claims.csv.")


if __name__ == "__main__":
    main()
