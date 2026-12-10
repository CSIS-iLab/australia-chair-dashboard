-- Quotable charts: for every chart image <name>.png, attach the data behind it
-- so the footer script in theme/chart-footer.html can offer a CSV download and
-- say how recent the data are.
--   data-csv     the chart's CSV as an embedded data URI, so the link works
--                wherever the dashboard file is opened. <name>_data.csv
--                (written by '0. Chart data.R') is preferred, then <name>.csv.
--   data-csv-name  file name for the download
--   data-period  the latest period in the CSV that is not in the future
--                ("Data to"), e.g. "June 2026", "2025" or "2025–2026".

local function read_all(path)
  local f = io.open(path, "rb")
  if not f then return nil end
  local s = f:read("a")
  f:close()
  return s
end

local MAX_CSV = 3 * 1024 * 1024   -- larger files are not embedded

-- ASCII letters and digits spelled out: %w follows the system locale and on
-- Windows can let accented bytes through unencoded, garbling the download
local function url_encode(s)
  return (s:gsub("[^A-Za-z0-9%-%._~]", function(c) return string.format("%%%02X", string.byte(c)) end))
end

-- Split one CSV line into fields (handles quoted fields with commas)
local function split_csv(line)
  local out, field, i, inq = {}, {}, 1, false
  line = line:gsub("\r$", "")
  while i <= #line do
    local c = line:sub(i, i)
    if inq then
      if c == '"' then
        if line:sub(i + 1, i + 1) == '"' then field[#field + 1] = '"'; i = i + 1 else inq = false end
      else field[#field + 1] = c end
    elseif c == '"' then inq = true
    elseif c == "," then out[#out + 1] = table.concat(field); field = {}
    else field[#field + 1] = c end
    i = i + 1
  end
  out[#out + 1] = table.concat(field)
  return out
end

local PERIOD_COLS = { date = true, year = true, period = true, month = true, quarter = true,
                      fy = true, ref_fy = true, financial_year = true, filing_year = true,
                      time_period = true }
local MONTHS = { "January", "February", "March", "April", "May", "June", "July",
                 "August", "September", "October", "November", "December" }
local TODAY = os.date("%Y-%m-%d")
local THIS_YEAR = tonumber(os.date("%Y"))

-- Comparable key and label for a period value; nil if not a period or in the future
local function period_of(v)
  v = (v or ""):gsub("^%s+", ""):gsub("%s+$", "")
  local y, m, d = v:match("^(%d%d%d%d)%-(%d%d)%-(%d%d)$")
  if y then
    if v > TODAY then return nil end
    return v, MONTHS[tonumber(m)] .. " " .. y
  end
  local fy1, fy2 = v:match("^(%d%d%d%d)%-(%d%d)$")
  if fy1 then
    if tonumber(fy1) > THIS_YEAR then return nil end
    -- shown with four-digit years and an en dash (CSIS style, Dec 2026): 2024–2025
    return fy1 .. "-07-01", fy1 .. "\u{2013}" .. tostring(tonumber(fy1) + 1)
  end
  -- a financial year already written out in full ("2024–2025" or "2024-2025")
  local fa, fb = v:match("^(%d%d%d%d)[%-\u{2013}]+(%d%d%d%d)$")
  if fa and tonumber(fb) == tonumber(fa) + 1 then
    if tonumber(fa) > THIS_YEAR then return nil end
    return fa .. "-07-01", fa .. "\u{2013}" .. fb
  end
  local q, qy = v:match("^Q([1-4]) (%d%d%d%d)$")
  if q then
    if tonumber(qy) > THIS_YEAR then return nil end
    return qy .. "-" .. string.format("%02d", tonumber(q) * 3) .. "-00", v
  end
  local yr = v:match("^(%d%d%d%d)$") or v:match("^(%d%d%d%d)%.0$")
  if yr then
    if tonumber(yr) > THIS_YEAR then return nil end
    return yr .. "-00-00", yr
  end
  return nil
end

local function latest_period(text)
  local lines = {}
  for l in text:gmatch("[^\n]+") do lines[#lines + 1] = l end
  local best_key, best_lab, months, n_dates
  local function reset() best_key, best_lab, months, n_dates = nil, nil, {}, 0 end
  local function consider(v)
    local k, lab = period_of(v)
    if not k then return end
    local m = (v or ""):match("^%s*%d%d%d%d%-(%d%d)%-%d%d")
    if m then months[tonumber(m)] = true; n_dates = n_dates + 1 end
    if not best_key or k > best_key then best_key, best_lab = k, lab end
  end
  -- Dates that are all quarter starts (Jan, Apr, Jul, Oct) or all quarter ends
  -- are quarterly: say "September quarter 2026", not "July 2026"
  local function label()
    if not best_key or n_dates < 2 then return best_lab end
    local y, m = best_key:match("^(%d%d%d%d)%-(%d%d)%-%d%d$")
    if not y then return best_lab end
    local starts, ends = true, true
    for mm in pairs(months) do
      if mm % 3 ~= 1 then starts = false end
      if mm % 3 ~= 0 then ends = false end
    end
    local MONTHS_ = { "March", "June", "September", "December" }
    if starts then return MONTHS_[(tonumber(m) - 1) // 3 + 1] .. " quarter " .. y end
    if ends then return MONTHS_[tonumber(m) // 3] .. " quarter " .. y end
    return best_lab
  end
  -- A header with a period-like column name; if its rows give no period, try the next
  for h = 1, #lines do
    local f = split_csv(lines[h])
    local cols = {}
    for j, name in ipairs(f) do
      if PERIOD_COLS[(name:lower():gsub("^%s+", ""):gsub("%s+$", ""))] then cols[#cols + 1] = j end
    end
    if #cols > 0 then
      reset()
      for r = h + 1, #lines do
        local row = split_csv(lines[r])
        for _, j in ipairs(cols) do consider(row[j]) end
      end
      if best_key then return label() end
    end
  end
  -- Otherwise rows that start with a period (the export_chart_csv layout)
  reset()
  for _, l in ipairs(lines) do consider(split_csv(l)[1]) end
  return label()
end

-- Alt text for screen readers, written automatically for every chart: the
-- chart's title, its one-line finding (takeaways.tsv, written by the chart
-- scripts; the US$ version is swapped in by the A$/US$ toggle) and where the
-- numbers are. Set as aria-label, which screen readers read in place of the
-- (empty) alt. Charts with no finding get the title and data note only.
local TAKEAWAYS = nil
local function takeaways()
  if TAKEAWAYS then return TAKEAWAYS end
  TAKEAWAYS = {}
  local text = read_all("takeaways.tsv")
  if not text then return TAKEAWAYS end
  for line in text:gmatch("[^\r\n]+") do
    local chart, aud, usd = line:match("^([^\t]+)\t([^\t]*)\t?([^\t]*)$")
    if chart and chart ~= "chart" then TAKEAWAYS[chart] = { aud = aud, usd = usd } end
  end
  return TAKEAWAYS
end

local function alt_text(title, finding, period, has_csv)
  local t = (title ~= "" and title or "chart")
  local parts = { "Chart: " .. t .. (t:match("%.$") and "" or ".") }   -- titles ending "U.S." keep one full stop
  if finding and finding ~= "" then parts[#parts + 1] = finding end
  local tail = {}
  if period then tail[#tail + 1] = "Data to " .. period .. "." end
  if has_csv then tail[#tail + 1] = "Full data in the CSV download below the chart." end
  if #tail > 0 then parts[#parts + 1] = table.concat(tail, " ") end
  return table.concat(parts, " ")
end

function set_alt(img, src, period, has_csv)
  if img.attributes["aria-label"] then return end      -- written by hand in the .qmd
  local title = img.attributes["title"] or ""
  local t = takeaways()[src]
  img.attributes["aria-label"] = alt_text(title, t and t.aud, period, has_csv)
  img.attributes["role"] = "img"
  if t and t.usd and t.usd ~= "" and t.usd ~= t.aud then
    img.attributes["data-aria-aud"] = img.attributes["aria-label"]
    img.attributes["data-aria-usd"] = alt_text(title, t.usd, period, has_csv)
  end
end

function Image(img)
  local src = img.src:gsub("%%20", " ")
  if not src:match("%.png$") or src:match("_usd%.png$") then return nil end
  local stem = src:gsub("%.png$", "")
  local csv_path, csv_text, period
  for _, cand in ipairs({ stem .. "_data.csv", stem .. ".csv" }) do
    local text = read_all(cand)
    if text then
      if not csv_text then csv_path, csv_text = cand, text end
      period = period or latest_period(text)
    end
  end
  -- No date column in the CSV: use the latest period named in the chart's
  -- title or subtitle, written to <name>_period.txt by '0. Chart data.R'
  if not period then
    local p = read_all(stem .. "_period.txt")
    if p then period = p:gsub("%s+$", "") end
  end
  -- A chart script can set the "Data to" text by hand (<name>_period_override.txt),
  -- e.g. when one comparator country has a later year than the countries in focus
  local over = read_all(stem .. "_period_override.txt")
  if over then period = over:gsub("%s+$", "") end
  if period then img.attributes["data-period"] = period end
  if csv_text and #csv_text <= MAX_CSV then
    img.attributes["data-csv"] = "data:text/csv;charset=utf-8," .. url_encode(csv_text)
    img.attributes["data-csv-name"] = csv_path:match("([^/]+)$")
    -- The US$ twin's data (<name>_usd_data.csv), for the download in the US$ view
    local usd_text = read_all(stem .. "_usd_data.csv")
    if usd_text and #usd_text <= MAX_CSV then
      img.attributes["data-csv-usd"] = "data:text/csv;charset=utf-8," .. url_encode(usd_text)
    end
  end
  set_alt(img, src, period, csv_text ~= nil)
  return img
end
