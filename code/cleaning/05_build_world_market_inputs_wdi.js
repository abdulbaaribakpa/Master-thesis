#!/usr/bin/env node

const fs = require("fs");
const path = require("path");

const projectRoot = process.env.PROJECT_ROOT || path.resolve(__dirname, "..", "..");
const rawDir = path.join(projectRoot, "data", "raw", "world_bank");
const intermediateDir = path.join(projectRoot, "data", "intermediate");

const paths = {
  exportsHtml: path.join(rawDir, "ghana_exports_goods_services_current_usd_page.html"),
  gdppcHtml: path.join(rawDir, "ghana_gdp_per_capita_current_usd_page.html"),
  annualCsv: path.join(intermediateDir, "world_market_1996_2000.csv"),
  summaryCsv: path.join(intermediateDir, "world_market_1996_2000_avg.csv"),
};

const sourceUrls = {
  exports: "https://data.worldbank.org/indicator/NE.EXP.GNFS.CD?locations=GH",
  gdppc: "https://data.worldbank.org/indicator/NY.GDP.PCAP.CD?locations=GH",
};

const startYear = 1996;
const endYear = 2000;
const years = Array.from({ length: endYear - startYear + 1 }, (_, i) => startYear + i);

function getObjectValue(serializedObject, key) {
  for (let i = 1; i < serializedObject.length; i += 2) {
    if (serializedObject[i] === key) return serializedObject[i + 1];
  }
  return undefined;
}

function parseWorldBankHtmlSeries(htmlPath) {
  const html = fs.readFileSync(htmlPath, "utf8");
  const match = html.match(/window\.__data=(.*)<\/script><span/s);
  if (!match) {
    throw new Error(`Could not locate window.__data in ${htmlPath}`);
  }

  const parsed = eval(match[1]);
  const cache = parsed[2];
  const indicatorData = getObjectValue(cache, "indicatorData");
  const ghanaData = getObjectValue(indicatorData, "GH");

  if (!Array.isArray(ghanaData) || ghanaData.length < 3) {
    throw new Error(`Could not locate Ghana indicator data in ${htmlPath}`);
  }

  const firstSeries = ghanaData[2];
  const out = new Map();

  for (let i = 1; i < firstSeries.length; i += 2) {
    const year = firstSeries[i];
    const atom = firstSeries[i + 1];
    let value = null;

    if (Array.isArray(atom) && atom[0] === "^ ") {
      const valuePos = atom.indexOf("^3");
      if (valuePos >= 0) value = atom[valuePos + 1];
    }

    out.set(Number(year), value);
  }

  return out;
}

function formatValue(value) {
  if (value === null || value === undefined || Number.isNaN(value)) return "";
  return String(value);
}

function writeCsv(filePath, rows) {
  if (!rows.length) throw new Error(`No rows to write for ${filePath}`);
  const header = Object.keys(rows[0]);
  const lines = [header.join(",")];

  for (const row of rows) {
    const values = header.map((key) => {
      const raw = row[key];
      const cell = raw === null || raw === undefined ? "" : String(raw);
      return /[",\n]/.test(cell) ? `"${cell.replace(/"/g, '""')}"` : cell;
    });
    lines.push(values.join(","));
  }

  fs.mkdirSync(path.dirname(filePath), { recursive: true });
  fs.writeFileSync(filePath, `${lines.join("\n")}\n`);
}

const exportsSeries = parseWorldBankHtmlSeries(paths.exportsHtml);
const gdppcSeries = parseWorldBankHtmlSeries(paths.gdppcHtml);

const annualRows = years.map((year) => {
  const exportsValue = exportsSeries.get(year);
  const gdppcValue = gdppcSeries.get(year);

  if (exportsValue == null || gdppcValue == null) {
    throw new Error(`Missing value for ${year}`);
  }

  return {
    year,
    exports_goods_services_current_usd: formatValue(exportsValue),
    gdp_per_capita_current_usd: formatValue(gdppcValue),
    n_world_exports_over_gdppc: formatValue(exportsValue / gdppcValue),
  };
});

const avgExports =
  annualRows.reduce((sum, row) => sum + Number(row.exports_goods_services_current_usd), 0) /
  annualRows.length;
const avgGdppc =
  annualRows.reduce((sum, row) => sum + Number(row.gdp_per_capita_current_usd), 0) /
  annualRows.length;
const avgAnnualRatio =
  annualRows.reduce((sum, row) => sum + Number(row.n_world_exports_over_gdppc), 0) /
  annualRows.length;

const summaryRows = [
  {
    country: "Ghana",
    year_window: `${startYear}-${endYear}`,
    exports_avg_current_usd: formatValue(avgExports),
    gdp_per_capita_avg_current_usd: formatValue(avgGdppc),
    n_world_avg_annual_ratio: formatValue(avgAnnualRatio),
    n_world_ratio_of_averages: formatValue(avgExports / avgGdppc),
    exports_source_url: sourceUrls.exports,
    gdppc_source_url: sourceUrls.gdppc,
  },
];

writeCsv(paths.annualCsv, annualRows);
writeCsv(paths.summaryCsv, summaryRows);

console.log(`Wrote ${paths.annualCsv}`);
console.log(`Wrote ${paths.summaryCsv}`);
