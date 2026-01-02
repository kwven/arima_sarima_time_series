import pandas as pd
from pathlib import Path

IN_XLSX = Path("data/raw/Online_Retail.xlsx")
OUT_DIR = Path("data/processed")
OUT_CSV = OUT_DIR / "serie_daily_ca.csv"
OUT_TXT = OUT_DIR / "serie_daily_ca.txt"

# Optional: save cleaning report
OUT_REPORT = OUT_DIR / "cleaning_report.csv"
COUNTRY_FILTER = None

# Country normalization mapping
COUNTRY_MAP = {
    "EIRE": "IRELAND",
}

def normalize_string(s: pd.Series) -> pd.Series:
    # Keep NaN as NaN
    return (s.astype("string")
             .str.strip()
             .str.replace(r"\s+", " ", regex=True))

def normalize_country(s: pd.Series) -> pd.Series:
    s = normalize_string(s).str.upper()
    return s.replace(COUNTRY_MAP)
# main
def main():
    OUT_DIR.mkdir(parents=True, exist_ok=True)

    df = pd.read_excel(IN_XLSX)
    required = {"InvoiceNo", "InvoiceDate", "Quantity", "UnitPrice"}
    missing = required - set(df.columns)
    if missing:
        raise ValueError(f"Missing required columns: {missing}")
    # for our cleaning report 
    report = []

    def log_step(name: str, before: int, after: int):
        report.append({"step": name, "rows_before": before, "rows_after": after, "rows_removed": before - after})

    before = len(df)
    df["InvoiceDate"] = pd.to_datetime(df["InvoiceDate"], errors="coerce")
    df = df.dropna(subset=["InvoiceDate"])
    log_step("drop_missing_InvoiceDate", before, len(df))

    # duplicates 
    before = len(df)
    df = df.drop_duplicates()
    log_step("drop_duplicates", before, len(df))

    # Clean string columns
    if "Description" in df.columns:
        df["Description"] = normalize_string(df["Description"])

    if "Country" in df.columns:
        df["Country"] = normalize_country(df["Country"])

    # Normalize InvoiceNo
    df["InvoiceNo"] = df["InvoiceNo"].astype(str).str.strip()

    # Convert numeric columns safely
    df["Quantity"] = pd.to_numeric(df["Quantity"], errors="coerce")
    df["UnitPrice"] = pd.to_numeric(df["UnitPrice"], errors="coerce")

    before = len(df)
    df = df.dropna(subset=["Quantity", "UnitPrice"])
    log_step("drop_missing_Quantity_or_UnitPrice", before, len(df))

    # Handle cancellations/returns 
    # Cancellations are usually InvoiceNo starting with 'C'
    before = len(df)
    is_cancel = df["InvoiceNo"].str.upper().str.startswith("C")
    df = df[~is_cancel]
    log_step("remove_cancellations_InvoiceNo_C", before, len(df))


    # Remove invalid values depending on mode

    # only positive sales
    before = len(df)
    df = df[(df["Quantity"] > 0) & (df["UnitPrice"] > 0)]
    log_step("keep_only_positive_Quantity_and_UnitPrice", before, len(df))

    # --- Optional country filter ---
    if COUNTRY_FILTER is not None and "Country" in df.columns:
        before = len(df)
        df = df[df["Country"] == COUNTRY_FILTER]
        log_step(f"filter_country_{COUNTRY_FILTER}", before, len(df))

    # Compute revenue 
    df["TotalPrice"] = df["Quantity"] * df["UnitPrice"]

    #  Aggregate daily 
    df["date"] = df["InvoiceDate"].dt.floor("D")
    daily = (df.groupby("date")["TotalPrice"].sum().sort_index())

    # Make series regular (daily frequency)
    daily = daily.asfreq("D")
    daily = daily.fillna(0)

    # --- Export series ---
    out = daily.reset_index()
    out.columns = ["date", "value"]

    out.to_csv(OUT_CSV, index=False)
    out.to_csv(OUT_TXT, index=False) 

    # --- Export report  ---
    pd.DataFrame(report).to_csv(OUT_REPORT, index=False)

    print("Series length (days):", len(out))
    print("Date min:", out["date"].min(), "| Date max:", out["date"].max())
    print("Outputs:")
    print(" -", OUT_CSV)
    print(" -", OUT_TXT)
    print(" -", OUT_REPORT)


if __name__ == "__main__":
    main()
