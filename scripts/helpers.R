# scripts/helpers.R - pure resolver + repo-model helpers for vcs-signals.
# Depends on constants from scripts/config.R. No network. The only side effect is write_repo_tables (SQLite).
# Functions are added task-by-task below.

# ---- URL splitting ---------------------------------------------------------
split_urls <- function(field) {
  if (is.null(field) || length(field) == 0) return(character(0))
  x <- field[[1]]
  if (is.na(x) || !nzchar(trimws(x))) return(character(0))
  parts <- trimws(strsplit(x, "[,[:space:]]+")[[1]])
  parts <- sub("^<+", "", parts)
  parts <- sub(">+$", "", parts)
  parts[nzchar(parts)]
}

# ---- internal URL helpers --------------------------------------------------
.domain_of <- function(url) {
  m <- regmatches(url, regexec("^[a-z0-9+.-]+://([^/]+)(/.*)?$", url, ignore.case = TRUE))[[1]]
  if (length(m) < 2) return(list(domain = NA_character_, path = ""))
  host <- sub(":.*$", "", sub("^[^@]*@", "", m[2]))          # strip userinfo and port
  host <- tolower(sub("^www\\.", "", host))
  path <- if (length(m) >= 3) sub("[?#].*$", "", m[3]) else ""
  list(domain = host, path = path)
}

.looks_like_forge <- function(domain) {
  labels <- strsplit(domain, ".", fixed = TRUE)[[1]]
  if (any(labels %in% FORGE_LABEL_TOKENS)) return(TRUE)
  any(vapply(FORGE_SUBSTRINGS, function(s) grepl(s, domain, fixed = TRUE), logical(1)))
}

.is_denied <- function(domain) {
  if (domain %in% NON_REPO_DENYLIST) return(TRUE)
  any(vapply(NON_REPO_SUFFIXES, function(s) endsWith(domain, s), logical(1)))
}

.path_segs <- function(path) {
  segs <- strsplit(path, "/", fixed = TRUE)[[1]]
  segs[nzchar(segs)]
}

# Shared scheme/ssh/bare-domain normalization: given a raw candidate URL string,
# returns list(domain, path) with domain lowercased and www-stripped, or
# list(domain = NA_character_, path = "") if it cannot be normalized to a domain.
.url_domain_path <- function(u) {
  empty <- list(domain = NA_character_, path = "")
  if (is.null(u) || length(u) == 0 || is.na(u) || !nzchar(trimws(u))) return(empty)
  s <- sub(">+$", "", sub("^<+", "", trimws(u)))
  ssh <- regmatches(s, regexec("^git@([^:]+):(.+)$", s))[[1]]
  if (length(ssh) == 3) {
    domain <- tolower(ssh[2]); path <- paste0("/", ssh[3])
  } else {
    s <- sub("^git\\+", "", s, ignore.case = TRUE)
    if (grepl("^//", s)) s <- paste0("https:", s)
    if (!grepl("^[a-z0-9+.-]+://", s, ignore.case = TRUE)) {
      if (grepl("^[a-z0-9.-]+\\.[a-z]{2,}(/|$)", tolower(s))) s <- paste0("https://", s) else return(empty)
    }
    dp <- .domain_of(s); domain <- dp$domain; path <- dp$path
  }
  if (is.na(domain) || !nzchar(domain)) return(empty)
  domain <- sub("^www\\.", "", tolower(domain))
  list(domain = domain, path = path)
}

# Domain-only accessor shared by parse_vcs_url and classify_url.
.url_domain <- function(u) .url_domain_path(u)$domain

# ---- VCS URL parsing -------------------------------------------------------
parse_vcs_url <- function(u) {
  dp <- .url_domain_path(u)
  domain <- dp$domain; path <- dp$path
  if (is.na(domain) || !nzchar(domain)) return(NULL)
  if (endsWith(domain, PAGES_SUFFIX)) return(NULL)            # pages handled by parse_pages_url

  host <- if (domain %in% names(GITLAB_DOMAINS)) "gitlab" else unname(KNOWN_FORGES[domain])
  if (is.na(host)) {
    if (.is_denied(domain)) return(NULL)
    if (.looks_like_forge(domain)) host <- "other" else return(NULL)
  }

  if (host == "gitlab") {
    p <- sub("/-/.*$", "", path)
    p <- sub("/(issues|merge_requests|wiki)(/.*)?$", "", p)
    segs <- .path_segs(p)
    if (length(segs) < 2) return(NULL)
    name <- sub("\\.git$", "", segs[length(segs)])
    owner <- paste(segs[-length(segs)], collapse = "/")
  } else {
    segs <- .path_segs(path)
    if (length(segs) < 2) return(NULL)
    owner <- segs[1]; name <- sub("\\.git$", "", segs[2])
  }
  if (!nzchar(owner) || !nzchar(name)) return(NULL)
  list(host = host, host_domain = domain, owner = owner, name = name)
}

# ---- github.io pages last-resort ------------------------------------------
parse_pages_url <- function(u) {
  if (is.null(u) || length(u) == 0 || is.na(u) || !nzchar(trimws(u))) return(NULL)
  s <- sub(">+$", "", sub("^<+", "", trimws(u)))
  if (!grepl("^[a-z0-9+.-]+://", s, ignore.case = TRUE)) {
    if (grepl("^[a-z0-9.-]+\\.[a-z]{2,}(/|$)", tolower(s))) s <- paste0("https://", s) else return(NULL)
  }
  dp <- .domain_of(s); domain <- dp$domain
  if (is.na(domain) || !endsWith(domain, PAGES_SUFFIX)) return(NULL)
  owner <- sub("\\.github\\.io$", "", domain)
  if (!nzchar(owner)) return(NULL)
  segs <- .path_segs(dp$path)
  name <- if (length(segs) >= 1) sub("\\.git$", "", segs[1]) else paste0(owner, ".github.io")
  list(host = "github", host_domain = "github.com", owner = owner, name = name)
}

# ---- mirror exclusion ------------------------------------------------------
is_mirror <- function(host, owner, name, host_domain) {
  if (!is.null(host_domain) && host_domain %in% MIRROR_DOMAINS) return(TRUE)
  if (!is.null(host) && host == "github" && tolower(owner) %in% MIRROR_GITHUB_OWNERS) return(TRUE)
  FALSE
}

# ---- URL classification (for coverage reporting) ---------------------------
# One of "repo" (parsed and not a mirror), "mirror" (parsed but a read-only
# mirror), "denied" (rejected by the non-repo denylist), or "other" (anything
# else: malformed, non-VCS, NA/empty).
classify_url <- function(u) {
  p <- parse_vcs_url(u)
  if (!is.null(p)) {
    if (is_mirror(p$host, p$owner, p$name, p$host_domain)) return("mirror")
    return("repo")
  }
  domain <- .url_domain(u)
  if (!is.na(domain) && .is_denied(domain)) return("denied")
  "other"
}

# ---- slug + per-package resolution ----------------------------------------
repo_slug <- function(host_domain, owner, name) {
  tolower(paste(host_domain, owner, name, sep = "/"))
}

.as_repo_row <- function(p, resolved_from) {
  data.frame(host = p$host, host_domain = p$host_domain, owner = p$owner,
             name = p$name, resolved_from = resolved_from, stringsAsFactors = FALSE)
}

resolve_repo_for_package <- function(url_raw, bugreports_raw) {
  gather <- function(field, tag) {
    out <- list()
    for (u in split_urls(field)) {
      p <- parse_vcs_url(u)
      if (!is.null(p) && !is_mirror(p$host, p$owner, p$name, p$host_domain)) {
        p$resolved_from <- tag; out[[length(out) + 1L]] <- p
      }
    }
    out
  }
  url_c <- gather(url_raw, "url")
  bug_c <- gather(bugreports_raw, "bugreports")
  direct <- c(url_c, bug_c)

  if (length(direct) == 0) {
    pages <- c(lapply(split_urls(url_raw), parse_pages_url),
               lapply(split_urls(bugreports_raw), parse_pages_url))
    pages <- Filter(function(p) !is.null(p) && !is_mirror(p$host, p$owner, p$name, p$host_domain), pages)
    if (length(pages) == 0) return(NULL)
    return(.as_repo_row(pages[[1]], "pages"))
  }

  url_slugs <- vapply(url_c, function(p) repo_slug(p$host_domain, p$owner, p$name), "")
  bug_slugs <- vapply(bug_c, function(p) repo_slug(p$host_domain, p$owner, p$name), "")
  both <- intersect(url_slugs, bug_slugs)
  if (length(both) > 0) {
    p <- url_c[[which(url_slugs == both[1])[1]]]
    return(.as_repo_row(p, "both"))
  }
  gh <- Filter(function(p) p$host == "github", direct)
  p <- if (length(gh) > 0) gh[[1]] else direct[[1]]
  .as_repo_row(p, p$resolved_from)
}

# ---- repo index ------------------------------------------------------------
build_repo_index <- function(resolved_df) {
  empty_repos <- data.frame(repo_id = character(), host = character(), host_domain = character(),
    owner = character(), name = character(), name_with_owner = character(),
    supported = integer(), n_packages = integer(), stringsAsFactors = FALSE)
  empty_rp <- data.frame(repo_id = character(), package = character(), origin = character(),
    resolved_from = character(), stringsAsFactors = FALSE)
  if (is.null(resolved_df) || nrow(resolved_df) == 0) return(list(repos = empty_repos, repo_packages = empty_rp))

  slug <- repo_slug(resolved_df$host_domain, resolved_df$owner, resolved_df$name)
  first <- !duplicated(slug)
  repos <- data.frame(
    repo_id = slug[first], host = resolved_df$host[first], host_domain = resolved_df$host_domain[first],
    owner = resolved_df$owner[first], name = resolved_df$name[first],
    name_with_owner = paste(resolved_df$owner[first], resolved_df$name[first], sep = "/"),
    supported = as.integer(resolved_df$host[first] %in% SUPPORTED_HOSTS),
    stringsAsFactors = FALSE)
  pk <- paste(resolved_df$package, resolved_df$origin, sep = "\r")
  n <- tapply(pk, slug, function(v) length(unique(v)))
  repos$n_packages <- as.integer(n[repos$repo_id])
  repo_packages <- unique(data.frame(repo_id = slug, package = resolved_df$package,
    origin = resolved_df$origin, resolved_from = resolved_df$resolved_from, stringsAsFactors = FALSE))
  list(repos = repos, repo_packages = repo_packages)
}

# ---- schema + persistence --------------------------------------------------
ensure_repo_schema <- function(con) {
  DBI::dbExecute(con, "CREATE TABLE IF NOT EXISTS repos (
    repo_id TEXT PRIMARY KEY, node_id TEXT, host TEXT NOT NULL, host_domain TEXT NOT NULL,
    owner TEXT NOT NULL, name TEXT NOT NULL, name_with_owner TEXT NOT NULL,
    supported INTEGER NOT NULL, n_packages INTEGER NOT NULL,
    first_seen TEXT NOT NULL, last_seen TEXT NOT NULL, status TEXT NOT NULL DEFAULT 'active')")
  DBI::dbExecute(con, "CREATE TABLE IF NOT EXISTS repo_packages (
    repo_id TEXT NOT NULL, package TEXT NOT NULL, origin TEXT NOT NULL, resolved_from TEXT NOT NULL,
    PRIMARY KEY (repo_id, package, origin))")
  DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_rp_package ON repo_packages(package)")
  DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_repos_host ON repos(host)")
  DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_repos_node_id ON repos(node_id)")
  # Every package-to-repository link this pipeline has seen, including the ones
  # repo_packages has since forgotten. repo_packages is rewritten from today's
  # resolution, so the day CRAN archives a package, or a listed package's URL
  # moves, its row is deleted, and the repository's AI and dev-tooling rows are
  # kept with nothing left that names the package. This table keeps the link.
  #
  # Rows are only ever inserted or widened: first_seen may move earlier and
  # last_seen later, and nothing deletes one. A link stops moving the day the
  # package stops resolving to that repository, so last_seen is also the answer
  # to "until when", to the day for what a daily run saw and to within the gap
  # between copies for a row from the backfill (see LINKS_BACKFILL_PATH).
  # repo_packages keeps meaning today's listed packages, which
  # the universe guard, the rosters and the manifest counts all depend on.
  DBI::dbExecute(con, "CREATE TABLE IF NOT EXISTS repo_package_links (
    repo_id TEXT NOT NULL, package TEXT NOT NULL, origin TEXT NOT NULL,
    first_seen TEXT NOT NULL, last_seen TEXT NOT NULL,
    PRIMARY KEY (repo_id, package, origin))")
  DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_rpl_package ON repo_package_links(package)")
  invisible(TRUE)
}

#' Read and check the committed link backfill, refusing the whole file over any
#' bad row.
#'
#' Every row is checked before any is returned, so a bad row anywhere stops the
#' run and nothing from the file is applied. A reader that skipped the rows it
#' could not use would publish a table that looks complete and is not, and the
#' regression gate would then hold every later build to it. The error names the
#' file line, counting the header as line 1.
#'
#' Fields are counted before parsing because read.csv pads a short row with empty
#' strings and wraps a long one onto a row of its own, and both would then arrive
#' looking like links. The count has to read the file exactly as read.csv does,
#' so it takes no comment character, and it keeps blank lines so that its index
#' is the file line: skipped, a blank line renumbered every line below it. NA is
#' not a missing value here: it is a string a package could be named.
read_links_backfill <- function(path) {
  cols <- c("repo_id", "package", "origin", "first_seen", "last_seen")
  refuse <- function(fmt, ...) stop(sprintf(paste0("link backfill %s: ", fmt), path, ...),
                                    call. = FALSE)
  if (!file.exists(path)) refuse("not found")
  nf <- utils::count.fields(gzfile(path), sep = ",", quote = "\"", comment.char = "",
                            blank.lines.skip = FALSE)
  off <- which(is.na(nf) | nf != length(cols))
  if (length(off) > 0 && identical(nf[off[1]], 0L)) refuse("line %d is blank", off[1])
  if (length(off) > 0)
    refuse("line %d has %s fields, not the 5 fields of %s", off[1],
           if (is.na(nf[off[1]])) "unreadable" else nf[off[1]], paste(cols, collapse = ","))
  df <- utils::read.csv(gzfile(path), colClasses = "character", na.strings = character(0),
                        check.names = FALSE)
  if (!identical(names(df), cols))
    refuse("header is %s, expected %s", paste(names(df), collapse = ","),
           paste(cols, collapse = ","))
  if (nrow(df) == 0) refuse("holds no links, which is a truncated file rather than an empty history")

  line <- seq_len(nrow(df)) + 1L
  first_bad <- function(bad, what) {
    if (any(bad)) refuse("line %d: %s", line[which(bad)[1]], what)
  }
  ymd <- function(x) {
    ok <- grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", x)
    ok[ok] <- !is.na(as.Date(x[ok], format = "%Y-%m-%d")) &
      format(as.Date(x[ok], format = "%Y-%m-%d")) == x[ok]
    ok
  }
  # repo_slug() lowercases, so a repo_id with a capital in it would never join
  # the repos table it claims to name.
  first_bad(!grepl("^[^/[:space:]]+(/[^/[:space:]]+){2,}$", df$repo_id) |
              df$repo_id != tolower(df$repo_id),
            "repo_id must be a lowercase host/owner/name slug as repo_slug() writes it")
  first_bad(!nzchar(df$package) | grepl("[[:space:]]", df$package),
            "package is empty or carries whitespace")
  first_bad(!(df$origin %in% c("cran", "bioc")), "origin must be cran or bioc")
  first_bad(!ymd(df$first_seen), "first_seen is not a YYYY-MM-DD date")
  first_bad(!ymd(df$last_seen), "last_seen is not a YYYY-MM-DD date")
  first_bad(df$first_seen > df$last_seen, "first_seen is after last_seen")
  first_bad(duplicated(df[c("repo_id", "package", "origin")]),
            "the same repo_id, package and origin appear more than once")
  df
}

# Widen or insert, never narrow. The WHERE on the update leaves a row that is
# already at least this wide untouched, so re-applying the backfill on every run
# rewrites nothing.
.upsert_package_links <- function(con, links) {
  if (is.null(links) || nrow(links) == 0) return(invisible(FALSE))
  DBI::dbExecute(con, "INSERT INTO repo_package_links
      (repo_id, package, origin, first_seen, last_seen) VALUES (?,?,?,?,?)
    ON CONFLICT (repo_id, package, origin) DO UPDATE SET
      first_seen = MIN(first_seen, excluded.first_seen),
      last_seen  = MAX(last_seen, excluded.last_seen)
    WHERE excluded.first_seen < first_seen OR excluded.last_seen > last_seen",
    params = list(links$repo_id, links$package, links$origin,
                  links$first_seen, links$last_seen))
  invisible(TRUE)
}

# The day the release first carried links, kept in pipeline_state. Code from
# before the table carries pipeline_state through its seed and its recent shard
# untouched while it drops the table itself, so this is what still says the
# links existed after such a publish. Written once, by the first publish that
# has any.
LINKS_SINCE_KEY <- "repo_package_links_since"
# The same for vcs_repo_name_history.
NAME_HISTORY_SINCE_KEY <- "repo_name_history_since"

.mark_links_published <- function(con, today) {
  if (!DBI::dbExistsTable(con, "repo_package_links") || !DBI::dbExistsTable(con, "pipeline_state"))
    return(invisible(FALSE))
  DBI::dbExecute(con, "INSERT OR IGNORE INTO pipeline_state (key, value)
    SELECT ?, ? WHERE EXISTS (SELECT 1 FROM repo_package_links)",
    params = list(LINKS_SINCE_KEY, today))
  invisible(TRUE)
}

#' Put back the links a publish by older code dropped, or refuse to go on
#' without them.
#'
#' An Actions run started before repo_package_links existed publishes code that
#' does not know the table, and so does a re-run of one however much later,
#' because a re-run runs the commit of its first attempt. The Sunday merges are
#' scheduled for 07:00Z and publish hours later, and the weekly run of 2026-09-13
#' was re-run on 09-15. That code seeds, embeds and exports only the tables it
#' names, so the recent shard and the summary both go out without the table, and
#' the regression gate on neither side can see the loss: it compares the tables
#' present on both sides, and the published side has none. The next run then
#' seeded an empty table, wrote the backfill and today's links into it and
#' published that. Every link recorded since the backfill was cut that no longer
#' resolves was gone, and every one that still did started over on that day.
#'
#' The previous summary is kept on the release for exactly one publish, and the
#' first such publish moves the last summary that had the table into it, so the
#' links are folded back from there, widen-only, as they would be from any
#' published copy. A second publish by older code replaces that too. With no
#' copy left the run stops, because the table published from the backfill alone
#' would be held by the gate as the new truth from then on.
#'
#' Called on the working database straight after it is seeded, before anything
#' writes to the table, which is the last point the loss can still be seen.
restore_package_links <- function(io, con, dir) {
  since <- tryCatch(DBI::dbGetQuery(con, "SELECT value FROM pipeline_state WHERE key = ?",
                                    params = list(LINKS_SINCE_KEY))$value,
                    error = function(e) character(0))
  if (length(since) == 0) return(invisible(character(0)))
  if (DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM repo_package_links")$n > 0)
    return(invisible(character(0)))

  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  need <- c("repo_id", "package", "origin", "first_seen", "last_seen")
  from <- character(0)
  for (asset in c("vcs-signals-summary.db", "vcs-signals-summary-prev.db")) {
    path <- file.path(dir, asset)
    if (!isTRUE(io$download(asset, dir)) || !file.exists(path)) next
    pc <- DBI::dbConnect(RSQLite::SQLite(), path)
    rows <- .gate_rows(pc, "repo_package_links")
    DBI::dbDisconnect(pc)
    if (is.null(rows) || nrow(rows) == 0 || !all(need %in% names(rows))) next
    .upsert_package_links(con, rows[need])
    from <- c(from, asset)
  }
  if (length(from) > 0) {
    message(sprintf(paste0("vcs-signals-recent.db carried no repo_package_links although the ",
                           "release has published them since %s; restored %d from %s"),
                    since[1], DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM repo_package_links")$n,
                    paste(from, collapse = " and ")))
    return(invisible(from))
  }

  msg <- sprintf(paste0(
    "the release has published repo_package_links since %s, but vcs-signals-recent.db carries ",
    "none and neither vcs-signals-summary.db nor vcs-signals-summary-prev.db has a copy to ",
    "restore them from. Code from before the table publishes both shards without it; a re-run ",
    "of an Actions run attempt started before the table existed runs that code, and two such ",
    "publishes leave no copy on the release. Going on would publish the committed backfill and ",
    "today's links as the whole history, and every link recorded since %s that is not in the ",
    "backfill would be lost. The ai-flagged-roster artifact of a weekly AI run carries the summary ",
    "that run started from. Set VCS_ALLOW_REGRESSION=1 on a daily update to accept the loss."),
    since[1], since[1])
  if (identical(Sys.getenv("VCS_ALLOW_REGRESSION"), "1")) {
    warning(msg, call. = FALSE)
    return(invisible(character(0)))
  }
  stop(msg, call. = FALSE)
}

.mark_name_history_published <- function(con, today) {
  if (!DBI::dbExistsTable(con, "vcs_repo_name_history") || !DBI::dbExistsTable(con, "pipeline_state"))
    return(invisible(FALSE))
  DBI::dbExecute(con, "INSERT OR IGNORE INTO pipeline_state (key, value)
    SELECT ?, ? WHERE EXISTS (SELECT 1 FROM vcs_repo_name_history)",
    params = list(NAME_HISTORY_SINCE_KEY, today))
  invisible(TRUE)
}

#' Put back the name history a publish by older code dropped, from the published summary
#' or its previous copy, as restore_package_links does for the links, or stop: a table
#' restarted empty would date no rename before today.
restore_name_history <- function(io, con, dir) {
  since <- tryCatch(DBI::dbGetQuery(con, "SELECT value FROM pipeline_state WHERE key = ?",
                                    params = list(NAME_HISTORY_SINCE_KEY))$value,
                    error = function(e) character(0))
  if (length(since) == 0) return(invisible(character(0)))
  if (DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM vcs_repo_name_history")$n > 0)
    return(invisible(character(0)))
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  cols <- c("node_id", "episode_seq", "name_with_owner", "owner_node_id", "first_seen",
            "last_seen", "first_seen_exact", "ended_on")
  for (asset in c("vcs-signals-summary.db", "vcs-signals-summary-prev.db")) {
    path <- file.path(dir, asset)
    if (!isTRUE(io$download(asset, dir)) || !file.exists(path)) next
    pc <- DBI::dbConnect(RSQLite::SQLite(), path)
    rows <- .gate_rows(pc, "vcs_repo_name_history")
    DBI::dbDisconnect(pc)
    if (is.null(rows) || nrow(rows) == 0 || !all(cols %in% names(rows))) next
    DBI::dbWriteTable(con, "vcs_repo_name_history", rows[cols], append = TRUE)
    message(sprintf(paste0("vcs-signals-recent.db carried no vcs_repo_name_history although the ",
                           "release has published it since %s; restored %d rows from %s"),
                    since[1], nrow(rows), asset))
    return(invisible(asset))
  }
  stop(sprintf(paste0(
    "the release has published vcs_repo_name_history since %s, but vcs-signals-recent.db carries ",
    "none and neither vcs-signals-summary.db nor vcs-signals-summary-prev.db has a copy to restore ",
    "it from. Code from before the table publishes without it. Going on would restart the table and ",
    "lose every rename dated since %s."), since[1], since[1]), call. = FALSE)
}

GITLAB_LICENSE_SINCE_KEY <- "gitlab_license_since"

.mark_gitlab_license_published <- function(con, today) {
  if (!DBI::dbExistsTable(con, "gitlab_license") || !DBI::dbExistsTable(con, "pipeline_state"))
    return(invisible(FALSE))
  DBI::dbExecute(con, "INSERT OR IGNORE INTO pipeline_state (key, value)
    SELECT ?, ? WHERE EXISTS (SELECT 1 FROM gitlab_license)",
    params = list(GITLAB_LICENSE_SINCE_KEY, today))
  invisible(TRUE)
}

#' Put back the GitLab licences a publish by older code dropped, from the published summary or
#' its previous copy, as restore_name_history does for the name history. With no copy left the
#' run goes on with a warning: the next weekly run reads every licence again.
restore_gitlab_license <- function(io, con, dir) {
  since <- tryCatch(DBI::dbGetQuery(con, "SELECT value FROM pipeline_state WHERE key = ?",
                                    params = list(GITLAB_LICENSE_SINCE_KEY))$value,
                    error = function(e) character(0))
  if (length(since) == 0) return(invisible(character(0)))
  if (DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM gitlab_license")$n > 0)
    return(invisible(character(0)))
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  cols <- c("repo_id", "license", "read_on")
  for (asset in c("vcs-signals-summary.db", "vcs-signals-summary-prev.db")) {
    path <- file.path(dir, asset)
    if (!isTRUE(io$download(asset, dir)) || !file.exists(path)) next
    pc <- DBI::dbConnect(RSQLite::SQLite(), path)
    rows <- .gate_rows(pc, "gitlab_license")
    DBI::dbDisconnect(pc)
    if (is.null(rows) || nrow(rows) == 0 || !all(cols %in% names(rows))) next
    DBI::dbWriteTable(con, "gitlab_license", rows[cols], append = TRUE)
    message(sprintf(paste0("vcs-signals-recent.db carried no gitlab_license although the release has ",
                           "published it since %s; restored %d from %s"), since[1], nrow(rows), asset))
    return(invisible(asset))
  }
  message(sprintf(paste0(
    "::warning::the release has published gitlab_license since %s, but vcs-signals-recent.db carries ",
    "none and neither vcs-signals-summary.db nor vcs-signals-summary-prev.db has a copy. Code from ",
    "before the table publishes without it. GitLab licences read empty until the next weekly run."),
    since[1]))
  invisible(character(0))
}

#' `links_backfill`, when given, is a frame read_links_backfill() has already
#' checked. It is applied in the same transaction as today's links on every run,
#' which costs one no-op pass over the table on an ordinary day and puts the
#' backfilled rows back on the day after something reset it.
write_repo_tables <- function(con, repos_df, repo_packages_df, today, links_backfill = NULL) {
  ensure_repo_schema(con)
  existing <- DBI::dbGetQuery(con, "SELECT repo_id, status FROM repos")
  # What the previous run resolved, dated by that run. repo_packages is replaced
  # whole on every run, in the same transaction that sets each of its
  # repositories' last_seen to the run's day, so every row still here is a link
  # sighted on its repository's last_seen. Recording them before the DELETE
  # below changes nothing on a day after a run that kept links, since those rows
  # already reach that day. It is what keeps the days a run that did not keep
  # links saw: the backfill stops at 2026-09-15, and a package that arrived
  # after that and left before the first run with this table was otherwise in
  # no record at all, while a package listed until then had its link end at
  # 2026-09-15. Read before the repos upsert, which moves last_seen to today for
  # every repository seen today, including one a package left yesterday.
  seeded_links <- DBI::dbGetQuery(con,
    "SELECT rp.repo_id, rp.package, rp.origin, r.last_seen AS first_seen, r.last_seen
       FROM repo_packages rp JOIN repos r ON r.repo_id = rp.repo_id
      WHERE r.last_seen IS NOT NULL")
  DBI::dbBegin(con)
  ok <- FALSE
  on.exit(if (!ok) tryCatch(DBI::dbRollback(con), error = function(e) NULL), add = TRUE)
  for (i in seq_len(nrow(repos_df))) {
    r <- repos_df[i, ]
    ex <- existing[existing$repo_id == r$repo_id, ]
    if (nrow(ex) == 0) {
      DBI::dbExecute(con, "INSERT INTO repos
        (repo_id,node_id,host,host_domain,owner,name,name_with_owner,supported,n_packages,first_seen,last_seen,status)
        VALUES (?,?,?,?,?,?,?,?,?,?,?,?)",
        params = list(r$repo_id, NA_character_, r$host, r$host_domain, r$owner, r$name, r$name_with_owner,
                      r$supported, r$n_packages, today, today, "active"))
    } else {
      new_status <- if (ex$status %in% c("gone", "moved")) ex$status else "active"
      DBI::dbExecute(con, "UPDATE repos SET
        host=?,host_domain=?,owner=?,name=?,name_with_owner=?,supported=?,n_packages=?,last_seen=?,status=?
        WHERE repo_id=?",
        params = list(r$host, r$host_domain, r$owner, r$name, r$name_with_owner, r$supported,
                      r$n_packages, today, new_status, r$repo_id))
    }
  }
  gone <- setdiff(existing$repo_id, repos_df$repo_id)
  for (id in gone) {
    DBI::dbExecute(con, "UPDATE repos SET status='retired' WHERE repo_id=? AND status NOT IN ('gone')",
                   params = list(id))
  }
  DBI::dbExecute(con, "DELETE FROM repo_packages")
  if (nrow(repo_packages_df) > 0) {
    DBI::dbExecute(con, "INSERT INTO repo_packages (repo_id,package,origin,resolved_from) VALUES (?,?,?,?)",
      params = list(repo_packages_df$repo_id, repo_packages_df$package,
                    repo_packages_df$origin, repo_packages_df$resolved_from))
  }
  # repo_packages above forgets a package the day it stops resolving; this is the
  # half that does not. Today's links widen to today, links not seen today are
  # left exactly as they were, and nothing here deletes.
  .upsert_package_links(con, seeded_links)
  if (nrow(repo_packages_df) > 0) {
    .upsert_package_links(con, data.frame(
      repo_id = repo_packages_df$repo_id, package = repo_packages_df$package,
      origin = repo_packages_df$origin, first_seen = today, last_seen = today,
      stringsAsFactors = FALSE))
  }
  .upsert_package_links(con, links_backfill)
  DBI::dbCommit(con); ok <- TRUE
  invisible(TRUE)
}

#' Act on node ids the gauge pass could not resolve. Each repo is looked up by
#' owner/name; only one that now answers with a different id (deleted and
#' recreated under the same name) is moved to that id. A repo the lookup cannot
#' find, or finds under the same id, is left as it is, so a transient NOT_FOUND
#' never starts it on the way to 'gone'. Nothing is looked up when there are more
#' ids than the cap, since that reads as a GitHub fault. Returns the counts.
repoint_dead_node_ids <- function(con, io, node_ids, n_gauged) {
  out <- list(dead = length(node_ids), repointed = 0L, skipped = FALSE)
  if (length(node_ids) == 0) return(out)
  cap <- min(UNRESOLVABLE_CAP, max(1L, ceiling(UNRESOLVABLE_CAP_FRAC * n_gauged)))
  if (length(node_ids) > cap) { out$skipped <- TRUE; return(out) }
  rows <- DBI::dbGetQuery(con, sprintf(
    "SELECT repo_id, owner, name, node_id AS old_id FROM repos
      WHERE %s AND status = 'active' AND node_id IN (%s)",
    host_predicate(GITHUB_HOSTS), paste(rep("?", length(node_ids)), collapse = ",")), params = as.list(node_ids))
  if (nrow(rows) == 0) return(out)
  found <- resolve_node_ids(io, rows[, c("repo_id", "owner", "name")])
  found <- merge(found, rows[, c("repo_id", "old_id")], by = "repo_id")
  moved <- found[found$status == "active" & !is.na(found$node_id) & found$node_id != found$old_id, ,
                 drop = FALSE]
  update_repo_node_ids(con, moved[, setdiff(names(moved), "old_id"), drop = FALSE])
  out$repointed <- nrow(moved)
  out
}

#' The log lines and verdict for a gauge pass the deadline cut short: a
#' GitHub Actions warning whenever any repo was not reached, and fail = TRUE
#' when more than UNREACHED_FAIL_FRAC of them were not.
gauge_cut_verdict <- function(n_unreached, n_gauged) {
  if (n_unreached == 0) return(list(lines = character(0), fail = FALSE))
  frac <- n_unreached / max(1, n_gauged)
  fail <- frac > UNREACHED_FAIL_FRAC
  lines <- sprintf("::warning::gauges: %d of %d repos (%.1f%%) not reached before the deadline; they keep their last values",
                   n_unreached, n_gauged, 100 * frac)
  if (fail) lines <- c(lines, sprintf(
    "::error::gauges: more than %.0f%% of repos not reached; failing after publish so the catch-up runs the day again",
    100 * UNREACHED_FAIL_FRAC))
  list(lines = lines, fail = fail)
}

#' Persist resolve_node_ids' lifecycle frame (repo_id, node_id, owner, name,
#' name_with_owner, status) onto the repos dimension: an UPSERT keyed on the
#' frozen repo_id (never re-derived), covering both a fresh id attachment, a
#' rename (owner/name/name_with_owner updated), and a gone repo (node_id
#' NA, status='gone').
update_repo_node_ids <- function(con, resolved) {
  if (is.null(resolved) || nrow(resolved) == 0) return(invisible(TRUE))
  DBI::dbBegin(con)
  ok <- FALSE
  on.exit(if (!ok) tryCatch(DBI::dbRollback(con), error = function(e) NULL), add = TRUE)
  DBI::dbExecute(con,
    "UPDATE repos SET node_id=?, owner=?, name=?, name_with_owner=?, status=? WHERE repo_id=?",
    params = list(resolved$node_id, resolved$owner, resolved$name,
                  resolved$name_with_owner, resolved$status, resolved$repo_id))
  DBI::dbCommit(con); ok <- TRUE
  invisible(TRUE)
}

#' Old repo_id to current repo_id per shared node_id: the current name is the active member with the newest
#' last_seen, then the smallest repo_id; a second active member maps nowhere. Old names come newest first. Pure.
ai_canonical_repo_map <- function(repos) {
  none <- stats::setNames(character(0), character(0))
  need <- c("repo_id", "node_id", "status", "last_seen")
  if (is.null(repos) || !nrow(repos) || !all(need %in% names(repos))) return(none)
  repos <- repos[!is.na(repos$node_id), need, drop = FALSE]
  repos <- repos[repos$node_id %in% repos$node_id[duplicated(repos$node_id)], , drop = FALSE]
  if (!nrow(repos)) return(none)
  out <- lapply(split(repos, repos$node_id), function(g) {
    active <- g$status %in% "active"
    o <- order(ifelse(active, 0L, 1L), g$last_seen, g$repo_id,
               decreasing = c(FALSE, TRUE, FALSE), method = "radix")
    g <- g[o, , drop = FALSE]; active <- active[o]
    stale <- if (any(active)) !active else seq_len(nrow(g)) > 1L
    stats::setNames(rep(g$repo_id[1], sum(stale)), g$repo_id[stale])
  })
  unlist(unname(out))
}

#' Carry every AI table's rows from a renamed repository's old repo_ids to its current one, in one transaction
#' before any partial is folded, so the new name never starts from a first read. A missing table is skipped.
reconcile_ai_identity <- function(con) {
  if (!DBI::dbExistsTable(con, "repos")) return(invisible(FALSE))
  repos <- DBI::dbGetQuery(con, "SELECT repo_id, node_id, status, last_seen FROM repos")
  nodes <- repos$node_id[!is.na(repos$node_id)]
  shared <- repos[repos$node_id %in% nodes[duplicated(nodes)], , drop = FALSE]
  if (!nrow(shared)) return(invisible(FALSE))
  map <- ai_canonical_repo_map(repos)
  DBI::dbWithTransaction(con, {
    if (DBI::dbExistsTable(con, "vcs_ai_signals")) .reconcile_ai_signals(con, shared, map)
    .reconcile_ai_state(con, map)
  })
  invisible(TRUE)
}

# The signals fold, one shared node_id at a time: the old names' rows reduced onto the
# current name, then any empty row filled from an active sibling.
.reconcile_ai_signals <- function(con, shared, map) {
  healed <- 0L; moved <- 0L; merged <- 0L
  # Every column, derived from the table's own shape. This named seven of ten
  # and then deleted the rows and wrote the seven back, so "markers" and both
  # commit counts were destroyed on every merge that folded a renamed repo.
  # The loss was permanent: select_incremental_repos never revisits a repo
  # that is already published, so nothing would have measured them again.
  cols <- paste(sprintf('"%s"', names(.ai_empty_signals())), collapse = ", ")
  for (nid in unique(shared$node_id)) {
    ids <- shared$repo_id[shared$node_id == nid]
    ph <- paste(rep("?", length(ids)), collapse = ",")
    involved <- DBI::dbGetQuery(con, sprintf(
      "SELECT %s FROM vcs_ai_signals WHERE repo_id IN (%s)", cols, ph),
      params = as.list(ids))
    if (nrow(involved) == 0) next
    # Only a slug that is no longer active is a leftover name. Two slugs can both be
    # active when each is named by a different listed package: jpstat and japanstat
    # are one repository, and so are nhdplusTools and hydrogeofetch. Both stay on the
    # AI roster, both are scanned and both are mapped in the summary. Folding every
    # member deleted jpstat's rows on each merge; the weekly confirmation pass then
    # sent rows for jpstat's published keys, which came back as rows carrying a date
    # and nothing else. jpstat lost its summary rollup, nhdplusTools's onset and
    # markers moved to hydrogeofetch, and it repeated every week, which is why the
    # merge log's prior count sat two rows under the published table.
    stale <- intersect(names(map), ids)
    rows <- involved
    if (length(stale)) {
      canonical <- unname(map[stale[1]])
      onto <- involved$repo_id %in% c(canonical, stale)
      folded <- involved[onto, , drop = FALSE]
      folded$repo_id <- rep(canonical, nrow(folded))
      rows <- rbind(involved[!onto, , drop = FALSE],
                    ai_onset_reducer(.ai_empty_signals(), folded))
      moved <- moved + sum(involved$repo_id %in% stale)
      merged <- merged + (nrow(involved) - nrow(rows))
    }
    was_hollow <- sum(.ai_is_hollow(rows))
    rows <- heal_hollow_siblings(rows)
    healed <- healed + (was_hollow - sum(.ai_is_hollow(rows)))
    DBI::dbExecute(con, sprintf("DELETE FROM vcs_ai_signals WHERE repo_id IN (%s)", ph),
                   params = as.list(ids))
    DBI::dbWriteTable(con, "vcs_ai_signals", rows, append = TRUE)
  }
  if (moved > 0L)
    message(sprintf("ai identity: vcs_ai_signals, %d row(s) moved from an old name, %d of them folded into the current name's rows",
                    moved, merged))
  if (healed > 0L)
    message(sprintf("ai identity: filled %d empty row(s) from an active sibling slug", healed))
}

# The weekly read's tables and the model tallies, narrowed to the renamed repositories,
# carried to the current names and written back, with one log line per table that moved rows.
.reconcile_ai_state <- function(con, map) {
  if (!length(map)) return(invisible(0L))
  ids <- unique(c(names(map), unname(map)))
  ph <- paste(rep("?", length(ids)), collapse = ",")
  tables <- Filter(function(t) DBI::dbExistsTable(con, t), c(names(.ai_repo_keys()), "vcs_ai_models"))
  state <- stats::setNames(lapply(tables, function(t) DBI::dbGetQuery(con,
    sprintf('SELECT * FROM "%s" WHERE repo_id IN (%s)', t, ph), params = as.list(ids))), tables)
  carried <- carry_renamed_state(state, map)
  for (t in tables) {
    moved <- sum(state[[t]]$repo_id %in% names(map))
    if (!moved) next
    DBI::dbExecute(con, sprintf('DELETE FROM "%s" WHERE repo_id IN (%s)', t, ph), params = as.list(ids))
    if (nrow(carried[[t]])) DBI::dbWriteTable(con, t, carried[[t]], append = TRUE)
    message(sprintf("ai identity: %s, %d row(s) moved from an old name, %d of them folded into the current name's rows",
                    t, moved, nrow(state[[t]]) - nrow(carried[[t]])))
  }
}

#' Fill each row that carries no evidence from the rows its sibling slugs hold for the
#' same tool. `rows` are the vcs_ai_signals rows of the members of ONE node_id, so every
#' row describes the same GitHub repository and a sibling's evidence is this row's
#' evidence too.
#'
#' The gate dates an empty published row only while its repository is flagged, at the cost
#' of a search, while this fold repairs it at the merge from a sibling's rows for no API budget.
#'
#' Onset, censoring, tiers, markers, authorship and both counts come from the sibling
#' (reduced by the onset rules when two or more siblings have evidence). The filled row
#' keeps the later of its own last_confirmed_date and the sibling's. A row whose siblings
#' are just as empty is left alone, since there is nothing to copy and nothing may be
#' made up.
#'
#' An active sibling holding NO row for a tool is not given one. /insights counts
#' vcs_ai_signals rows and distinct repo_ids straight from the table, so a copy would
#' count the repository a second time on the strength of this function alone. An empty
#' row is already counted as a repository and a detection, so filling it changes neither
#' count, nor the repositories counted per tool. The figures /insights reads from a
#' row's values do move, because the repository then has those values under both slugs.
#' The tier breakdown and the marker kinds take the row out of untiered and unrecorded
#' and count it under the sibling's tiers and kinds. The dated and censored counts, the
#' exact onsets by month and by tool, and the authored and assisted commit sums with
#' their counts of searched repositories take the repository's onset and commits a
#' second time. So does any pair whose slugs are each deep-scanned on their own, as
#' hydrogeofetch was on 2026-09-13 while nhdplusTools still held a full row, and the
#' viewer cannot count such a pair once, because no table the merger takes from the
#' summary carries node_id. A slug without a row gets one the ordinary way, when its own
#' cheap pass flags the tool and the deep scan dates it. Pure.
heal_hollow_siblings <- function(rows) {
  if (is.null(rows) || nrow(rows) < 2) return(rows)
  hollow <- .ai_is_hollow(rows)
  if (!any(hollow) || all(hollow)) return(rows)
  evidence <- setdiff(names(.ai_empty_signals()), c("repo_id", "tool", "last_confirmed_date"))
  for (tl in unique(rows$tool[hollow])) {
    donors <- rows[rows$tool == tl & !hollow, , drop = FALSE]
    if (nrow(donors) == 0) next
    if (nrow(donors) > 1) {
      donors$repo_id <- rep(donors$repo_id[1], nrow(donors))
      donors <- .ai_reduce_group(donors)
    }
    for (i in which(rows$tool == tl & hollow)) {
      for (cn in evidence) rows[[cn]][i] <- donors[[cn]][1]
      lc <- c(rows$last_confirmed_date[i], donors$last_confirmed_date[1])
      lc <- lc[!is.na(lc)]
      rows$last_confirmed_date[i] <- if (length(lc)) max(lc) else NA_character_
    }
  }
  rows
}

# ---- universe guard --------------------------------------------------------
universe_guard <- function(prev_pkgs, prev_repos, curr_pkgs, curr_repos, threshold = 0.10) {
  if (is.null(prev_pkgs) || is.na(prev_pkgs) || prev_pkgs == 0) return(invisible(TRUE))
  if (curr_pkgs < prev_pkgs * (1 - threshold))
    stop(sprintf("universe guard: resolved packages dropped %d -> %d (> %.0f%%); aborting",
                 prev_pkgs, curr_pkgs, threshold * 100))
  if (!is.null(prev_repos) && !is.na(prev_repos) && prev_repos > 0 &&
      curr_repos < prev_repos * (1 - threshold))
    stop(sprintf("universe guard: unique repos dropped %d -> %d (> %.0f%%); aborting",
                 prev_repos, curr_repos, threshold * 100))
  invisible(TRUE)
}

# ---- orchestration helpers (pure) -----------------------------------------
resolve_all <- function(input) {
  rows <- list()
  for (i in seq_len(nrow(input))) {
    r <- resolve_repo_for_package(input$url_raw[i], input$bugreports_raw[i])
    if (!is.null(r)) { r$package <- input$package[i]; r$origin <- input$origin[i]
      rows[[length(rows) + 1L]] <- r }
  }
  if (length(rows) == 0)
    return(data.frame(host = character(), host_domain = character(), owner = character(),
      name = character(), resolved_from = character(), package = character(),
      origin = character(), stringsAsFactors = FALSE))
  do.call(rbind, rows)
}

print_coverage <- function(input, resolved, idx) {
  cat("=== vcs-signals coverage (candidate repos: parsed, unvalidated) ===\n")
  for (org in c("cran", "bioc")) {
    tot <- sum(input$origin == org)
    res <- sum(resolved$origin == org)
    cat(sprintf("  %-5s: %d packages, %d resolved (%.1f%%)\n", org, tot, res, 100 * res / max(tot, 1)))
  }
  cat(sprintf("  unique repos: %d\n", nrow(idx$repos)))
  hb <- table(idx$repos$host)
  if (length(hb)) cat("  by host:", paste(sprintf("%s=%d", names(hb), as.integer(hb)), collapse = ", "), "\n")
  rf <- table(idx$repo_packages$resolved_from)
  if (length(rf)) cat("  resolved_from:", paste(sprintf("%s=%d", names(rf), as.integer(rf)), collapse = ", "), "\n")

  denied_n <- 0L; mirror_n <- 0L
  for (i in seq_len(nrow(input))) {
    cands <- c(split_urls(input$url_raw[i]), split_urls(input$bugreports_raw[i]))
    if (length(cands) == 0) next
    cls <- vapply(cands, classify_url, character(1))
    denied_n <- denied_n + sum(cls == "denied")
    mirror_n <- mirror_n + sum(cls == "mirror")
  }
  cat(sprintf("  candidates dropped (denylist): %d\n", denied_n))
  cat(sprintf("  candidates excluded (mirror): %d\n", mirror_n))
  invisible(NULL)
}

# ---- batching --------------------------------------------------------------
chunk <- function(x, n) {
  if (length(x) == 0) return(list())
  split(x, ceiling(seq_along(x) / n))
}

# ---- series schema + materialization ----------------------------------------
ensure_series_schema <- function(con) {
  DBI::dbExecute(con, "CREATE TABLE IF NOT EXISTS signals_series (
    repo_id TEXT NOT NULL, date TEXT NOT NULL, metric TEXT NOT NULL, value INTEGER NOT NULL,
    PRIMARY KEY (repo_id, date, metric))")
  DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_series_date ON signals_series(date)")
  DBI::dbExecute(con, "CREATE TABLE IF NOT EXISTS series_latest (
    repo_id TEXT NOT NULL, metric TEXT NOT NULL, value INTEGER NOT NULL,
    PRIMARY KEY (repo_id, metric))")
  DBI::dbExecute(con, "CREATE TABLE IF NOT EXISTS vcs_signals_summary (
    package TEXT NOT NULL, origin TEXT NOT NULL, repo_id TEXT,
    stars INTEGER, forks INTEGER, issues_open INTEGER, prs_open INTEGER,
    commits_total INTEGER, contributors_total INTEGER, releases_total INTEGER, last_commit_date TEXT,
    license TEXT, topics TEXT, is_archived INTEGER, trend_30d REAL,
    pr_merge_ratio INTEGER, median_days_to_close_issue INTEGER, median_days_to_close_pr INTEGER,
    median_open_issue_age_days INTEGER, last_release_date TEXT, median_days_between_releases INTEGER,
    ai_markers_detected INTEGER, ai_first_tool TEXT, ai_first_date TEXT,
    ai_tool_count INTEGER, ai_tools TEXT, ai_latest_tool TEXT, ai_latest_date TEXT,
    first_seen TEXT, last_seen TEXT, last_release_tag TEXT, repo_created_at TEXT,
    top_contributor_commits INTEGER, top_contributor_bot INTEGER,
    PRIMARY KEY (package, origin))")
  DBI::dbExecute(con, "CREATE TABLE IF NOT EXISTS pipeline_state (key TEXT PRIMARY KEY, value TEXT)")
  # `markers` is the set of markers that fired, comma-joined the way evidence_tiers
  # beside it already is: "CLAUDE.md,gitignore:.claude". It is what lets a reader ask
  # HOW a package was detected rather than only that it was, and the two spellings
  # distinguish a committed file from an ignore-file entry.
  DBI::dbExecute(con, "CREATE TABLE IF NOT EXISTS vcs_ai_signals (
    repo_id TEXT NOT NULL, tool TEXT NOT NULL, first_seen_date TEXT,
    first_seen_censored INTEGER NOT NULL DEFAULT 0, evidence_tiers TEXT,
    markers TEXT,
    authored INTEGER NOT NULL DEFAULT 0,
    authored_commits INTEGER, assisted_commits INTEGER,
    last_confirmed_date TEXT,
    authored_measured_on TEXT, assisted_measured_on TEXT,
    PRIMARY KEY (repo_id, tool))")
  # A database written before markers existed keeps its rows; the column arrives empty
  # and fills on the next scan. Dropping and rebuilding would discard onset history.
  have <- tryCatch(DBI::dbGetQuery(con, "PRAGMA table_info(vcs_ai_signals)")$name,
                   error = function(e) character(0))
  if (length(have) && !("markers" %in% have)) {
    DBI::dbExecute(con, "ALTER TABLE vcs_ai_signals ADD COLUMN markers TEXT")
  }
  # Nullable on purpose and added the same way: NULL is "no search of that kind
  # ran", which is a different state from a search that ran and matched nothing.
  # A blended "AI commits" column would be wrong either way it rounded, so there
  # are two and nothing sums them.
  for (col in c("authored_commits", "assisted_commits")) {
    if (length(have) && !(col %in% have))
      DBI::dbExecute(con, sprintf("ALTER TABLE vcs_ai_signals ADD COLUMN %s INTEGER", col))
  }
  # The day each derived count was measured, so a later measurement can replace a larger old one.
  for (col in c("authored_measured_on", "assisted_measured_on")) {
    if (length(have) && !(col %in% have))
      DBI::dbExecute(con, sprintf("ALTER TABLE vcs_ai_signals ADD COLUMN %s TEXT", col))
  }
  # Who owns each active GitHub repository now, as the daily gauge query saw it.
  # Keyed by the frozen repo_id; readers count a repository once by node_id.
  DBI::dbExecute(con, "CREATE TABLE IF NOT EXISTS vcs_repo_owner (
    repo_id                 TEXT NOT NULL PRIMARY KEY,
    node_id                 TEXT NOT NULL,
    owner_login_current     TEXT NOT NULL,
    owner_type              TEXT NOT NULL CHECK (owner_type IN ('Organization', 'User')),
    owner_node_id           TEXT NOT NULL,
    name_with_owner_current TEXT NOT NULL,
    observed_on             TEXT NOT NULL) WITHOUT ROWID")
  DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_vro_login ON vcs_repo_owner(owner_login_current COLLATE NOCASE)")
  DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_vro_owner_node ON vcs_repo_owner(owner_node_id)")
  DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_vro_node ON vcs_repo_owner(node_id)")
  # Each repository's name and owner over time, one episode for each period it kept one
  # name and owner, from the same daily gauge answer. Rows are never deleted; a rename
  # lies in (last_seen, ended_on].
  DBI::dbExecute(con, "CREATE TABLE IF NOT EXISTS vcs_repo_name_history (
    node_id          TEXT NOT NULL,
    episode_seq      INTEGER NOT NULL,
    name_with_owner  TEXT NOT NULL,
    owner_node_id    TEXT NOT NULL,
    first_seen       TEXT NOT NULL,
    last_seen        TEXT NOT NULL,
    first_seen_exact INTEGER NOT NULL,
    ended_on         TEXT,
    PRIMARY KEY (node_id, episode_seq),
    CHECK (last_seen >= first_seen),
    CHECK (ended_on IS NULL OR ended_on >= last_seen)) WITHOUT ROWID")
  DBI::dbExecute(con, "CREATE UNIQUE INDEX IF NOT EXISTS ux_vrnh_open
    ON vcs_repo_name_history(node_id) WHERE ended_on IS NULL")
  # Each GitLab repository's licence as the weekly job last read it, NULL where GitLab
  # named none. GitLab's gauge query has no licence, so a summary's GitLab rows read it here.
  DBI::dbExecute(con, "CREATE TABLE IF NOT EXISTS gitlab_license (
    repo_id TEXT PRIMARY KEY, license TEXT, read_on TEXT NOT NULL) WITHOUT ROWID")
  # Dev-tooling presence snapshot, one wide row per repo. WITHOUT ROWID is deliberate (see
  # dev_tooling_create_sql): a repo_id point lookup is a single covering seek. The DDL is
  # config-derived so it cannot drift from classify_dev_tooling.
  DBI::dbExecute(con, dev_tooling_create_sql())
  # CREATE TABLE IF NOT EXISTS is a no-op against a table that already exists, so
  # a marker added to the ruleset never reached a published database: the next
  # merge would then write rows carrying a column the table has no room for.
  # Reconciled generically rather than one ALTER per marker, so the next marker
  # added does not have to remember to come back here.
  dt_have <- tryCatch(DBI::dbGetQuery(con, "PRAGMA table_info(vcs_dev_tooling)")$name,
                      error = function(e) character(0))
  if (length(dt_have)) {
    types <- c(ruleset_version = "TEXT", dev_tooling_column_types())
    for (col in setdiff(names(types), dt_have)) {
      DBI::dbExecute(con, sprintf("ALTER TABLE vcs_dev_tooling ADD COLUMN %s %s", col, types[[col]]))
    }
  }
  # What each vcs_dev_tooling column means, rebuilt from config by every AI merge.
  DBI::dbExecute(con, "CREATE TABLE IF NOT EXISTS vcs_dev_tooling_rules (
    col TEXT NOT NULL, source TEXT NOT NULL, rule TEXT NOT NULL, ruleset_version TEXT NOT NULL,
    PRIMARY KEY (col)) WITHOUT ROWID")
  # The rule inventory, republished on every merge. A tier's breadth is a fact
  # about the ruleset, and until now the viewer asserted it in prose: tier C
  # scans one pattern for one tool while tier D scans 19, so presenting them
  # side by side as comparable channels overstates C. Carrying the inventory as
  # data lets a reader see the denominator instead of being told about it, and
  # it moves with the ruleset rather than drifting from it.
  DBI::dbExecute(con, "CREATE TABLE IF NOT EXISTS vcs_ai_rule_inventory (
    tier TEXT NOT NULL, tool TEXT NOT NULL, ruleset_version TEXT,
    PRIMARY KEY (tier, tool)) WITHOUT ROWID")
  # Which channels found nothing anywhere, and whether anyone has explained it.
  # Published so a consumer can tell a measured zero from a question nobody has
  # answered, instead of rendering both as "0 repos".
  DBI::dbExecute(con, "CREATE TABLE IF NOT EXISTS vcs_ai_silent_channels (
    tier TEXT NOT NULL, tool TEXT NOT NULL, status TEXT NOT NULL,
    reason TEXT, recorded_on TEXT,
    PRIMARY KEY (tier, tool)) WITHOUT ROWID")
  # One row per repository per tool per model. A separate table because the grain
  # differs from vcs_ai_signals, which is one row per repository per tool.
  #
  # family, version and context_window are three separate silences where the
  # trailer did not state them. A NULL context does not mean the default window,
  # it means the trailer said nothing, and most say nothing. provider is only
  # ever filled by Aider, and NULL there means the tool does not state one.
  DBI::dbExecute(con, "CREATE TABLE IF NOT EXISTS vcs_ai_models (
    repo_id TEXT NOT NULL, tool TEXT NOT NULL,
    provider TEXT, family TEXT, version TEXT, context_window TEXT,
    commits INTEGER, first_seen TEXT, last_seen TEXT,
    window_complete INTEGER NOT NULL DEFAULT 1,
    PRIMARY KEY (repo_id, tool, provider, family, version, context_window))")
  # Weekly read state per repository. Producer state: the next run reads it, no page does.
  DBI::dbExecute(con, "CREATE TABLE IF NOT EXISTS vcs_ai_repo_reads (
    repo_id TEXT PRIMARY KEY,
    commits_read_on TEXT, commits_read_through TEXT, commits_ruleset TEXT,
    commits_read INTEGER, commits_window_complete INTEGER, commits_history_complete INTEGER,
    prs_read_on TEXT, prs_newest_created_at TEXT, prs_walk_complete INTEGER,
    prs_walk_started_on TEXT, prs_walk_cursor TEXT,
    accounts_counted_on TEXT,
    last_failed_on TEXT, last_failure TEXT) WITHOUT ROWID")
  # Commits by each tool's accounts: one GraphQL count over its addresses, plus one row
  # per address only REST can count. The sets are disjoint, so a tool's total is their sum.
  DBI::dbExecute(con, "CREATE TABLE IF NOT EXISTS vcs_ai_account_counts (
    repo_id TEXT NOT NULL, tool TEXT NOT NULL, identity_set TEXT NOT NULL,
    commits INTEGER NOT NULL, newest_commit_date TEXT, measured_on TEXT NOT NULL,
    PRIMARY KEY (repo_id, tool, identity_set)) WITHOUT ROWID")
  # The latest answer to every search asked, and every rule a whole-history read matched.
  DBI::dbExecute(con, "CREATE TABLE IF NOT EXISTS vcs_ai_search_log (
    repo_id TEXT NOT NULL, rule_key TEXT NOT NULL, rule_rev INTEGER NOT NULL,
    ruleset_version TEXT NOT NULL, asked_on TEXT NOT NULL,
    outcome TEXT NOT NULL CHECK (outcome IN ('hit','none','refused')),
    total_count INTEGER, verified INTEGER, incomplete INTEGER, first_hit_on TEXT,
    source TEXT NOT NULL CHECK (source IN ('search','read')),
    PRIMARY KEY (repo_id, rule_key)) WITHOUT ROWID")
  # How far each commit search has reached, rolled up from the log for the page.
  DBI::dbExecute(con, "CREATE TABLE IF NOT EXISTS vcs_ai_search_coverage (
    rule_key TEXT PRIMARY KEY, tool TEXT NOT NULL, channel TEXT NOT NULL,
    rule_rev INTEGER NOT NULL, repos_asked INTEGER NOT NULL, repos_hit INTEGER NOT NULL,
    repos_refused INTEGER NOT NULL, repos_read_whole INTEGER NOT NULL,
    last_asked_on TEXT) WITHOUT ROWID")
  # Review tools, kept apart from the tools that wrote the package.
  DBI::dbExecute(con, "CREATE TABLE IF NOT EXISTS vcs_ai_review_signals (
    repo_id TEXT NOT NULL, tool TEXT NOT NULL, first_seen_date TEXT,
    first_seen_censored INTEGER NOT NULL DEFAULT 0, evidence_tiers TEXT,
    markers TEXT, assisted_commits INTEGER, assisted_measured_on TEXT,
    last_confirmed_date TEXT,
    PRIMARY KEY (repo_id, tool)) WITHOUT ROWID")
  # Pull requests from forks that a tool wrote or opened, one row each.
  DBI::dbExecute(con, "CREATE TABLE IF NOT EXISTS vcs_ai_outside_prs (
    repo_id TEXT NOT NULL, pr_number INTEGER NOT NULL, tool TEXT NOT NULL,
    found_via TEXT NOT NULL, created_at TEXT NOT NULL,
    from_fork INTEGER NOT NULL, author_association TEXT NOT NULL,
    last_confirmed_date TEXT NOT NULL,
    PRIMARY KEY (repo_id, pr_number, tool)) WITHOUT ROWID")
  # The day each ruleset was first published, and the page note it carries.
  DBI::dbExecute(con, "CREATE TABLE IF NOT EXISTS vcs_ai_ruleset_history (
    ruleset_version TEXT PRIMARY KEY, first_published_on TEXT NOT NULL, change_key TEXT)
    WITHOUT ROWID")
  invisible(TRUE)
}

#' Date the first publish of a ruleset, once. `keys` names the rulesets that carry a
#' page note; any other version gets a NULL change_key.
record_ruleset_history <- function(con, today, version, keys) {
  key <- if (version %in% names(keys)) unname(keys[[version]]) else NA_character_
  DBI::dbExecute(con, "INSERT OR IGNORE INTO vcs_ai_ruleset_history
    (ruleset_version, first_published_on, change_key) VALUES (?, ?, ?)",
    params = list(version, today, key))
  invisible(NULL)
}

#' Date renames and transfers from today's gauge answer: a node whose name and owner
#' match its open episode extends it, any other closes it and opens the next. A node
#' the answer missed keeps its open episode. Called inside write_repo_owner's transaction.
.write_name_history <- function(con, sn, today) {
  obs <- sn[!is.na(sn$name_with_owner) & !is.na(sn$owner_node_id),
            c("node_id", "name_with_owner", "owner_node_id"), drop = FALSE]
  open <- DBI::dbGetQuery(con, "SELECT node_id, episode_seq, name_with_owner, owner_node_id
                                  FROM vcs_repo_name_history WHERE ended_on IS NULL")
  top <- DBI::dbGetQuery(con, "SELECT node_id, MAX(episode_seq) AS seq
                                 FROM vcs_repo_name_history GROUP BY node_id")
  k <- match(obs$node_id, open$node_id)
  same <- !is.na(k) & obs$name_with_owner == open$name_with_owner[k] &
    obs$owner_node_id == open$owner_node_id[k]
  moved <- !is.na(k) & !same
  if (any(same))
    DBI::dbExecute(con, "UPDATE vcs_repo_name_history SET last_seen = MAX(last_seen, ?)
                          WHERE node_id = ? AND episode_seq = ?",
                   params = list(rep(today, sum(same)), obs$node_id[same], open$episode_seq[k[same]]))
  if (any(moved))
    DBI::dbExecute(con, "UPDATE vcs_repo_name_history SET ended_on = ?
                          WHERE node_id = ? AND episode_seq = ?",
                   params = list(rep(today, sum(moved)), obs$node_id[moved], open$episode_seq[k[moved]]))
  new <- obs[!same, , drop = FALSE]
  if (nrow(new) > 0) {
    seq <- top$seq[match(new$node_id, top$node_id)]
    DBI::dbExecute(con, "INSERT INTO vcs_repo_name_history (node_id, episode_seq, name_with_owner,
                          owner_node_id, first_seen, last_seen, first_seen_exact, ended_on)
                          VALUES (?, ?, ?, ?, ?, ?, ?, NULL)",
                   params = list(new$node_id, ifelse(is.na(seq), 1L, as.integer(seq) + 1L),
                                 new$name_with_owner, new$owner_node_id, rep(today, nrow(new)),
                                 rep(today, nrow(new)), as.integer(moved[!same])))
  }
  list(kept = sum(same), moved = sum(moved), first = sum(is.na(k)))
}

#' Rewrite vcs_repo_owner from today's gauge snapshot in one transaction. A row the
#' snapshot missed stays for OWNER_STALE_DAYS; a repo_id no longer in repo_map goes.
#' vcs_repo_name_history is written in the same transaction from the same snapshot.
write_repo_owner <- function(con, snapshot, repo_map, today) {
  today <- as.Date(today)
  cols <- c("node_id", "name_with_owner", "owner_login", "owner_type", "owner_node_id")
  # Two active repo_ids on one node put that node in the query twice.
  sn <- snapshot[!duplicated(snapshot$node_id), cols, drop = FALSE]
  m <- merge(repo_map[, c("repo_id", "node_id")], sn, by = "node_id")
  has_owner <- !is.na(m$owner_login) & !is.na(m$owner_node_id) & !is.na(m$name_with_owner)
  known_type <- m$owner_type %in% c("Organization", "User")
  keep <- m[has_owner & known_type, , drop = FALSE]
  counts <- list(written = nrow(keep), no_owner = sum(!has_owner),
                 other_type = sum(has_owner & !known_type),
                 not_collected = sum(!(repo_map$node_id %in% sn$node_id)), removed = 0L)

  DBI::dbBegin(con)
  ok <- FALSE
  on.exit(if (!ok) tryCatch(DBI::dbRollback(con), error = function(e) NULL), add = TRUE)
  if (nrow(keep) > 0)
    DBI::dbExecute(con, "INSERT OR REPLACE INTO vcs_repo_owner
      (repo_id, node_id, owner_login_current, owner_type, owner_node_id,
       name_with_owner_current, observed_on) VALUES (?,?,?,?,?,?,?)",
      params = list(keep$repo_id, keep$node_id, keep$owner_login, keep$owner_type,
                    keep$owner_node_id, keep$name_with_owner, rep(format(today), nrow(keep))))
  held <- DBI::dbGetQuery(con, "SELECT repo_id FROM vcs_repo_owner")$repo_id
  unlisted <- setdiff(held, repo_map$repo_id)
  if (length(unlisted) > 0)
    counts$removed <- DBI::dbExecute(con, "DELETE FROM vcs_repo_owner WHERE repo_id = ?",
                                     params = list(unlisted))
  counts$removed <- counts$removed + DBI::dbExecute(con,
    "DELETE FROM vcs_repo_owner WHERE observed_on < ?",
    params = list(format(today - OWNER_STALE_DAYS)))
  names_n <- .write_name_history(con, sn[sn$node_id %in% repo_map$node_id, , drop = FALSE], format(today))
  DBI::dbCommit(con); ok <- TRUE

  cat(sprintf(paste0("repo owners: %d written, %d with no owner returned, %d with another owner type, ",
                     "%d not collected this run, %d removed\n"),
              counts$written, counts$no_owner, counts$other_type, counts$not_collected, counts$removed))
  cat(sprintf("repo names: %d unchanged, %d renamed or moved, %d seen for the first time\n",
              names_n$kept, names_n$moved, names_n$first))
  invisible(counts)
}

# Integer columns of REPO_ATTR_COLS; the rest are text.
.REPO_ATTR_INT <- c("is_archived", "median_days_between_releases")

.repo_attrs_empty <- function() {
  cols <- lapply(stats::setNames(REPO_ATTR_COLS, REPO_ATTR_COLS),
                 function(cn) if (cn %in% .REPO_ATTR_INT) integer() else character())
  as.data.frame(c(list(repo_id = character()), cols), stringsAsFactors = FALSE)
}

#' `df` on repo_id and REPO_ATTR_COLS, a missing column NA of its type. Pure.
.repo_attrs_like <- function(df) {
  empty <- .repo_attrs_empty()
  if (is.null(df) || !nrow(df)) return(empty)
  for (cn in setdiff(names(empty), names(df)))
    df[[cn]] <- if (cn %in% .REPO_ATTR_INT) rep(NA_integer_, nrow(df)) else rep(NA_character_, nrow(df))
  df <- df[names(empty)]
  for (cn in .REPO_ATTR_INT) df[[cn]] <- suppressWarnings(as.integer(df[[cn]]))
  for (cn in setdiff(names(empty), .REPO_ATTR_INT)) df[[cn]] <- as.character(df[[cn]])
  rownames(df) <- NULL
  df
}

#' The prior summary's REPO_ATTR_COLS, one row per repo_id. A column the table lacks, as in a
#' summary written before that column existed, reads NA.
prior_repo_attrs <- function(con) {
  if (!DBI::dbExistsTable(con, "vcs_signals_summary")) return(.repo_attrs_empty())
  have <- DBI::dbGetQuery(con, "PRAGMA table_info(vcs_signals_summary)")$name
  cols <- intersect(c("repo_id", REPO_ATTR_COLS), have)
  df <- DBI::dbGetQuery(con, sprintf("SELECT %s FROM vcs_signals_summary WHERE repo_id IS NOT NULL",
                                     paste(sprintf('"%s"', cols), collapse = ", ")))
  .repo_attrs_like(df[!duplicated(df$repo_id), , drop = FALSE])
}

#' This build's REPO_ATTR_COLS. A collected repository takes `fresh` and keeps its prior
#' cadence; any other keeps its `prior` row. With `reset`, a repository not collected loses
#' its two dates, so a date an older build derived another way is never carried. Pure.
carry_repo_attrs <- function(fresh, prior, reset = FALSE) {
  fresh <- .repo_attrs_like(fresh)
  fresh <- fresh[!duplicated(fresh$repo_id), , drop = FALSE]
  prior <- .repo_attrs_like(prior)
  fresh$median_days_between_releases <-
    prior$median_days_between_releases[match(fresh$repo_id, prior$repo_id)]
  kept <- prior[!(prior$repo_id %in% fresh$repo_id), , drop = FALSE]
  if (isTRUE(reset) && nrow(kept)) {
    kept$last_commit_date <- NA_character_
    kept$last_release_date <- NA_character_
  }
  out <- rbind(fresh, kept)
  rownames(out) <- NULL
  out
}

#' Store the weekly job's licence readings (repo_id, license, read_on). A reading replaces the
#' stored licence, NA included, unless it is older than the stored one; a repository not read
#' keeps its row.
upsert_gitlab_license <- function(con, readings) {
  if (is.null(readings) || !nrow(readings)) return(invisible(0L))
  DBI::dbExecute(con, "INSERT INTO gitlab_license (repo_id, license, read_on) VALUES (?, ?, ?)
    ON CONFLICT (repo_id) DO UPDATE SET license = excluded.license, read_on = excluded.read_on
    WHERE excluded.read_on >= gitlab_license.read_on",
    params = list(readings$repo_id, as.character(readings$license), readings$read_on))
  invisible(nrow(readings))
}

# The GitLab repositories in `con`'s repos table.
gitlab_repo_ids <- function(con)
  DBI::dbGetQuery(con, sprintf("SELECT repo_id FROM repos WHERE %s", host_predicate(GITLAB_HOSTS)))$repo_id

#' `attrs` with each GitLab repository's licence from gitlab_license, NA where none was read.
#' Every other row keeps its own.
apply_gitlab_license <- function(con, attrs) {
  gl <- gitlab_repo_ids(con)
  lic <- DBI::dbGetQuery(con, "SELECT repo_id, license FROM gitlab_license")
  on <- attrs$repo_id %in% gl
  attrs$license[on] <- as.character(lic$license[match(attrs$repo_id[on], lic$repo_id)])
  attrs
}

gauges_to_long <- function(snapshot, repo_map) {
  if (is.null(snapshot) || nrow(snapshot) == 0)
    return(data.frame(repo_id = character(), metric = character(), value = integer(), stringsAsFactors = FALSE))
  m <- merge(snapshot, repo_map[, c("node_id", "repo_id")], by = "node_id")
  out <- list()
  for (metric in FORWARD_METRICS) {
    if (!metric %in% names(m)) next
    v <- m[[metric]]
    keep <- !is.na(v)
    if (any(keep)) out[[metric]] <- data.frame(repo_id = m$repo_id[keep], metric = metric,
                                               value = as.integer(v[keep]), stringsAsFactors = FALSE)
  }
  if (length(out) == 0)
    return(data.frame(repo_id = character(), metric = character(), value = integer(), stringsAsFactors = FALSE))
  do.call(rbind, out)
}

materialize_series <- function(prev_latest, snapshot_long, date) {
  k <- function(rid, met) paste(rid, met, sep = "\r")
  prev <- if (nrow(prev_latest)) setNames(as.integer(prev_latest$value), k(prev_latest$repo_id, prev_latest$metric)) else integer(0)
  changed <- vapply(seq_len(nrow(snapshot_long)), function(i) {
    pv <- prev[k(snapshot_long$repo_id[i], snapshot_long$metric[i])]
    is.null(pv) || is.na(pv) || pv != snapshot_long$value[i]
  }, logical(1))
  r <- snapshot_long[changed, , drop = FALSE]
  list(series_rows = data.frame(repo_id = r$repo_id, date = rep(date, nrow(r)), metric = r$metric,
                                value = as.integer(r$value), stringsAsFactors = FALSE),
       new_latest = snapshot_long)
}

build_signals_summary <- function(latest, series, repos, repo_packages, today,
                                  compute_release_facts = FALSE, ai_signals = NULL,
                                  go_live = NA_character_) {
  ai_roll <- build_ai_rollups(ai_signals)
  ai_lookup <- function(rid, col) {
    v <- ai_roll[[col]][ai_roll$repo_id == rid]
    if (length(v)) v[1] else NA
  }
  if (nrow(repo_packages) == 0)
    return(data.frame(package = character(), origin = character(), repo_id = character(),
      stars = integer(), forks = integer(), issues_open = integer(), prs_open = integer(),
      commits_total = integer(), contributors_total = integer(), releases_total = integer(), last_commit_date = character(),
      license = character(), topics = character(), is_archived = integer(), trend_30d = double(),
      pr_merge_ratio = integer(), median_days_to_close_issue = integer(), median_days_to_close_pr = integer(),
      median_open_issue_age_days = integer(), last_release_date = character(), median_days_between_releases = integer(),
      ai_markers_detected = logical(), ai_first_tool = character(), ai_first_date = character(),
      ai_tool_count = integer(), ai_tools = character(), ai_latest_tool = character(),
      ai_latest_date = character(),
      first_seen = character(), last_seen = character(),
      last_release_tag = character(), repo_created_at = character(),
      top_contributor_commits = integer(), top_contributor_bot = integer(), stringsAsFactors = FALSE))
  val <- function(rid, met) {
    v <- latest$value[latest$repo_id == rid & latest$metric == met]
    if (length(v)) as.integer(v[1]) else NA_integer_
  }
  rel_rows <- function(rid) series[series$repo_id == rid & series$metric == "releases_total", c("date", "value")]
  trend30 <- function(rid) {
    s <- series[series$repo_id == rid & series$metric == "stars", ]
    if (nrow(s) < 2) return(NA_real_)
    s <- s[order(s$date), ]
    cutoff <- as.character(as.Date(today) - 30)
    prior <- s$value[s$date <= cutoff]
    base <- if (length(prior)) prior[length(prior)] else s$value[1]
    now <- s$value[nrow(s)]
    if (is.na(base) || base == 0) return(NA_real_)
    (now - base) / base * 100
  }
  rows <- lapply(seq_len(nrow(repo_packages)), function(i) {
    rid <- repo_packages$repo_id[i]
    ra <- repos[repos$repo_id == rid, ]
    at <- function(col, na) if (nrow(ra) && col %in% names(ra)) ra[[col]][1] else na
    # Cadence needs full history, so only the weekly merge recomputes it; others carry it.
    cadence <- if (compute_release_facts) {
      r <- rel_rows(rid)
      median_days_between_releases(release_rise_dates(r$date, r$value, go_live))
    } else as.integer(at("median_days_between_releases", NA_integer_))
    data.frame(package = repo_packages$package[i], origin = repo_packages$origin[i], repo_id = rid,
      stars = val(rid, "stars"), forks = val(rid, "forks"), issues_open = val(rid, "issues_open"),
      prs_open = val(rid, "prs_open"), commits_total = val(rid, "commits_total"),
      contributors_total = val(rid, "contributors_total"),
      releases_total = val(rid, "releases_total"),
      last_commit_date = if (nrow(ra)) ra$last_commit_date[1] else NA_character_,
      license = if (nrow(ra)) ra$license[1] else NA_character_,
      topics = if (nrow(ra)) ra$topics[1] else NA_character_,
      is_archived = if (nrow(ra)) as.integer(ra$is_archived[1]) else NA_integer_,
      trend_30d = trend30(rid),
      pr_merge_ratio = pr_merge_ratio(val(rid, "prs_merged"), val(rid, "prs_closed")),
      median_days_to_close_issue = val(rid, "median_days_to_close_issue"),
      median_days_to_close_pr = val(rid, "median_days_to_close_pr"),
      median_open_issue_age_days = val(rid, "median_open_issue_age_days"),
      last_release_date = at("last_release_date", NA_character_),
      median_days_between_releases = cadence,
      ai_markers_detected = ai_lookup(rid, "ai_markers_detected"),
      ai_first_tool = ai_lookup(rid, "ai_first_tool"),
      ai_first_date = ai_lookup(rid, "ai_first_date"),
      ai_tool_count = ai_lookup(rid, "ai_tool_count"),
      ai_tools = ai_lookup(rid, "ai_tools"),
      ai_latest_tool = ai_lookup(rid, "ai_latest_tool"),
      ai_latest_date = ai_lookup(rid, "ai_latest_date"),
      first_seen = if (nrow(ra)) ra$first_seen[1] else NA_character_,
      last_seen = if (nrow(ra)) ra$last_seen[1] else NA_character_,
      last_release_tag = at("last_release_tag", NA_character_),
      repo_created_at = at("repo_created_at", NA_character_),
      top_contributor_commits = val(rid, "top_contributor_commits"),
      top_contributor_bot = val(rid, "top_contributor_bot"),
      stringsAsFactors = FALSE)
  })
  do.call(rbind, rows)
}

# ---- derived repo-health signals (pure) ------------------------------------
#' Percent of decided PRs that were merged (merged / (merged + closed)), where
#' `closed` is closed-without-merge. NA (not 0) when no PRs are decided.
pr_merge_ratio <- function(merged, closed) {
  if (is.na(merged) || is.na(closed)) return(NA_integer_)
  denom <- merged + closed
  if (denom == 0) return(NA_integer_)
  as.integer(round(100 * merged / denom))
}

#' The days a repository's release count rose, from its releases_total rows. The first row
#' counts only when it is above 0 and dated before `go_live`, where the backfill dated the
#' first releases; a later row counts when it is above the row before. Pure.
release_rise_dates <- function(dates, values, go_live = NA_character_) {
  ok <- !is.na(dates) & !is.na(values)
  d <- substr(as.character(dates[ok]), 1, 10)
  v <- as.integer(values[ok])
  if (!length(d)) return(character(0))
  o <- order(d); d <- d[o]; v <- v[o]
  first <- isTRUE(v[1] >= 1L && !is.na(go_live) && d[1] < substr(go_live, 1, 10))
  d[c(first, v[-1] > v[-length(v)])]
}

#' Median gap in days between consecutive distinct release dates. NA when fewer
#' than two distinct releases exist.
median_days_between_releases <- function(dates) {
  d <- sort(unique(substr(dates[!is.na(dates)], 1, 10)))
  if (length(d) < 2) return(NA_integer_)
  as.integer(round(stats::median(as.numeric(diff(as.Date(d))))))
}

#' Median open->close duration in days over paired created/closed timestamps;
#' pairs whose close is NA are dropped. NA on an empty set.
median_days_to_close <- function(created, closed) {
  keep <- !is.na(created) & !is.na(closed)
  if (!any(keep)) return(NA_integer_)
  dur <- as.numeric(as.Date(substr(closed[keep], 1, 10)) - as.Date(substr(created[keep], 1, 10)))
  as.integer(round(stats::median(dur)))
}

#' Median age in days of open issues as of `today`. NA on an empty set.
median_open_issue_age <- function(created, today) {
  c0 <- created[!is.na(created)]
  if (!length(c0)) return(NA_integer_)
  age <- as.numeric(as.Date(today) - as.Date(substr(c0, 1, 10)))
  as.integer(round(stats::median(age)))
}

# ---- historical cumulative-series reconstruction -----------------------------
#' Reconstruct a repo's daily-cumulative series from raw creation timestamps
#' for a cumulative connection metric (stars/forks/releases), in any order.
#' One row per distinct UTC calendar day on which the repo gained an item,
#' value = cumulative count as of the end of that day, ordered ascending by
#' date. Pure; sorts defensively so callers need not guarantee ASC input.
#' Every distinct-day row is already a change point (cumulative strictly
#' increases day over day), so the sparse/change-only invariant of
#' signals_series holds by construction.
#'
#' @param repo_id    character scalar
#' @param timestamps character vector of ISO-8601 timestamps (starredAt for
#'   stars, createdAt for forks/releases)
#' @param metric     character scalar stamped onto every row
#' @return data.frame(repo_id, date, metric, value)
reconstruct_cumulative_series <- function(repo_id, timestamps, metric) {
  empty <- data.frame(repo_id = character(), date = character(), metric = character(),
                      value = integer(), stringsAsFactors = FALSE)
  if (is.null(timestamps) || length(timestamps) == 0) return(empty)

  days <- sort(substr(timestamps, 1, 10))
  counts <- table(days)          # names(counts) sorted ascending (ISO dates sort lexicographically)
  dates <- names(counts)
  data.frame(repo_id = rep(repo_id, length(dates)), date = dates, metric = metric,
             value = as.integer(cumsum(as.integer(counts))), stringsAsFactors = FALSE)
}

#' Thin wrapper preserving the stars-only reconstruction for existing callers.
reconstruct_star_series <- function(repo_id, starred_at) {
  reconstruct_cumulative_series(repo_id, starred_at, "stars")
}

#' Reconstruct a repo's daily OPEN-count series (issues_open/prs_open) from
#' raw createdAt/closedAt timestamps, in any order. Builds one +1 event per
#' created item and one -1 event per non-NA closed item (still-open items -
#' including, for prs_open, still-open PRs - contribute no close event),
#' aggregates the net delta per UTC calendar day, and cumulative-sums those
#' per-day deltas in day order to get the running open count.
#'
#' Change-only: a day's running value is emitted only when it differs from
#' the last emitted value (implicitly 0 before the first event), so a day
#' whose creates and closes net to zero - or a day sandwiched between two
#' equal-value days - contributes no row, matching signals_series' sparse
#' invariant. When no item ever closes, this reduces to the same curve
#' reconstruct_cumulative_series would produce from the created timestamps.
#'
#' @param repo_id character scalar
#' @param created character vector of ISO-8601 createdAt timestamps
#' @param closed  character vector, same length as `created`; NA for an item
#'   still open
#' @param metric  character scalar stamped onto every row
#' @return data.frame(repo_id, date, metric, value)
reconstruct_open_series <- function(repo_id, created, closed, metric) {
  empty <- data.frame(repo_id = character(), date = character(), metric = character(),
                      value = integer(), stringsAsFactors = FALSE)
  if (is.null(created) || length(created) == 0) return(empty)

  closed_at <- closed[!is.na(closed)]
  ev_days <- c(substr(created, 1, 10), substr(closed_at, 1, 10))
  ev_delta <- c(rep(1L, length(created)), rep(-1L, length(closed_at)))

  agg <- tapply(ev_delta, ev_days, sum)
  days <- sort(names(agg))
  running <- as.integer(cumsum(as.integer(agg[days])))

  prev <- c(0L, running[-length(running)])
  keep <- running != prev
  if (!any(keep)) return(empty)

  data.frame(repo_id = rep(repo_id, sum(keep)), date = days[keep], metric = metric,
             value = running[keep], stringsAsFactors = FALSE)
}

# ---- shard + manifest helpers ------------------------------------------------
#' Even mod-N index slice: which rows (1-based) of an n-row table belong to
#' shard i (0-based, 0 <= i < N). Used to split a roster across matrix jobs
#' more evenly than a first-letter/name bucket would.
shard_rows <- function(n, i, N) {
  if (n == 0L || N <= 0L) return(integer(0))
  which(((seq_len(n) - 1L) %% N) == i)
}

#' Extract all signals_series rows for a single year.
#'
#' @param con  SQLite connection (working DB with signals_series table)
#' @param year integer
#' @return data.frame(repo_id, date, metric, value)
extract_year_rows <- function(con, year) {
  year_prefix <- sprintf("%04d", as.integer(year))
  DBI::dbGetQuery(
    con,
    "SELECT repo_id, date, metric, value
       FROM signals_series
      WHERE substr(date, 1, 4) = ?
      ORDER BY repo_id, date, metric",
    params = list(year_prefix)
  )
}

#' Extract the rolling N-day window of signals_series rows.
#'
#' @param con         SQLite connection
#' @param today       Date - reference "now"
#' @param window_days integer - how many days back, inclusive of cutoff
#' @return data.frame(repo_id, date, metric, value)
extract_recent_rows <- function(con, today, window_days) {
  cutoff <- format(today - as.integer(window_days), "%Y-%m-%d")
  DBI::dbGetQuery(
    con,
    "SELECT repo_id, date, metric, value
       FROM signals_series
      WHERE date >= ?
      ORDER BY repo_id, date, metric",
    params = list(cutoff)
  )
}

SNAPSHOT_TABLE <- "snapshot"

#' Write a weekly shard's collected (repo_id, commits_total, contributors_total)
#' rows to a fresh SQLite file, for weekly.R and gitlab_weekly.R. Either numeric
#' column may be NA for a given repo (a fetch that failed or was skipped this run).
export_snapshot_shard <- function(path, rows) {
  if (file.exists(path)) unlink(path)
  con <- DBI::dbConnect(RSQLite::SQLite(), path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbExecute(con, "PRAGMA journal_mode=DELETE")
  # A metric the rows do not carry is stored NA, as a fetch that failed would be.
  for (m in setdiff(WEEKLY_METRICS, names(rows))) rows[[m]] <- rep(NA_integer_, nrow(rows))
  cols <- paste(sprintf("%s INTEGER", WEEKLY_METRICS), collapse = ", ")
  DBI::dbExecute(con, sprintf("CREATE TABLE %s (repo_id TEXT PRIMARY KEY, %s)", SNAPSHOT_TABLE, cols))
  if (nrow(rows) > 0) {
    DBI::dbWriteTable(con, SNAPSHOT_TABLE, rows[c("repo_id", WEEKLY_METRICS)], append = TRUE)
  }
  DBI::dbExecute(con, "VACUUM")
  invisible(path)
}

#' Write the given rows into a fresh SQLite file at `path`.
#'
#' Overwrites any existing file. Always creates the signals_series table
#' with the canonical schema and idx_series_date index. Runs VACUUM at end
#' so the file is minimal.
export_series_shard <- function(path, rows) {
  if (file.exists(path)) unlink(path)

  con <- DBI::dbConnect(RSQLite::SQLite(), path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  DBI::dbExecute(con, "PRAGMA journal_mode=DELETE")  # no WAL in published shards

  DBI::dbExecute(con, "CREATE TABLE signals_series (
    repo_id TEXT NOT NULL, date TEXT NOT NULL, metric TEXT NOT NULL, value INTEGER NOT NULL,
    PRIMARY KEY (repo_id, date, metric))")
  DBI::dbExecute(con, "CREATE INDEX idx_series_date ON signals_series(date)")

  if (nrow(rows) > 0) {
    DBI::dbBegin(con)
    DBI::dbExecute(
      con,
      "INSERT INTO signals_series (repo_id, date, metric, value) VALUES (?, ?, ?, ?)",
      params = list(rows$repo_id, rows$date, rows$metric, rows$value)
    )
    DBI::dbCommit(con)
  }

  DBI::dbExecute(con, "VACUUM")
  invisible(NULL)
}

#' Write a minimal SQLite file containing the vcs_signals_summary, repos,
#' repo_packages, and (when supplied) vcs_ai_signals and vcs_dev_tooling
#' tables - the published "summary" shard. `dictionary` holds the rows of
#' data_dictionary; without them the shard has no such table.
export_summary_shard <- function(path, summary_df, repos_df, repo_packages_df,
                                 ai_signals_df = NULL, dev_tooling_df = NULL,
                                 extra = list(), dictionary = NULL) {
  if (file.exists(path)) unlink(path)

  con <- DBI::dbConnect(RSQLite::SQLite(), path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  DBI::dbExecute(con, "PRAGMA journal_mode=DELETE")
  ensure_series_schema(con)
  ensure_repo_schema(con)

  if (nrow(summary_df) > 0) DBI::dbWriteTable(con, "vcs_signals_summary", summary_df, append = TRUE)
  if (nrow(repos_df) > 0) DBI::dbWriteTable(con, "repos", repos_df, append = TRUE)
  if (nrow(repo_packages_df) > 0) DBI::dbWriteTable(con, "repo_packages", repo_packages_df, append = TRUE)
  if (!is.null(ai_signals_df) && nrow(ai_signals_df) > 0)
    DBI::dbWriteTable(con, "vcs_ai_signals", ai_signals_df, append = TRUE)
  if (!is.null(dev_tooling_df) && nrow(dev_tooling_df) > 0)
    DBI::dbWriteTable(con, "vcs_dev_tooling", dev_tooling_df, append = TRUE)

  # Everything else the working database carries for publication, by name.
  # ensure_series_schema() creates these tables here whether or not they hold
  # rows, so a table left out of this step ships EMPTY rather than absent, and
  # a consumer cannot tell that from a table with nothing in it yet.
  for (nm in names(extra)) {
    df <- extra[[nm]]
    if (!is.null(df) && nrow(df) > 0) DBI::dbWriteTable(con, nm, df, append = TRUE)
  }

  if (!is.null(dictionary))
    tryCatch(write_dictionary(con, dictionary), error = .warn_no_dictionary)

  DBI::dbExecute(con, "VACUUM")
  invisible(NULL)
}

# The table only describes the data, so a fault in it is a warning on the run
# and never costs the run its data.
.warn_no_dictionary <- function(e) {
  cat("::warning::data_dictionary not written: ", conditionMessage(e), "\n", sep = "")
  NULL
}

#' The rows of data_dictionary for the summary about to be published: those of
#' dictionary.csv or, when that cannot be read, the `published` ones, so the
#' fault neither empties the table nor counts as a change to publish. NULL when
#' there are none.
dictionary_to_publish <- function(dictionary_csv, published = NULL) {
  # Of a file it cannot open, R gives the reason in a warning beside the error.
  rows <- suppressWarnings(tryCatch(read_dictionary(dictionary_csv), error = .warn_no_dictionary))
  if (is.null(rows)) published else rows
}

#' The rows of data_dictionary in the published summary at `path`, NULL without
#' such a file or table.
published_dictionary <- function(path) {
  if (is.null(path)) return(NULL)
  con <- DBI::dbConnect(RSQLite::SQLite(), path)
  on.exit(DBI::dbDisconnect(con))
  tryCatch(DBI::dbGetQuery(con, "SELECT * FROM data_dictionary ORDER BY rowid"),
           error = function(e) NULL)
}

#' Compute the lowercase hex SHA-256 of a file's exact on-disk bytes.
#'
#' Uses whatever the runner already provides, in preference order:
#'   1. digest  package        (if installed)
#'   2. openssl package        (if installed)
#'   3. sha256sum (coreutils)  - present on the ubuntu-latest CI runner
#'   4. shasum -a 256 (BSD)    - macOS/local fallback
#' No heavy dependency is declared: CI installs only DBI, RSQLite, and
#' testthat, so the coreutils `sha256sum` path is used there. If digest or
#' openssl happen to be present (as on a typical local checkout), that path
#' wins automatically. Distinct from shard_hash()'s md5sum, which is only a
#' cheap change-detection key; this is the published content fingerprint.
file_sha256 <- function(path) {
  if (requireNamespace("digest", quietly = TRUE)) {
    return(tolower(digest::digest(file = path, algo = "sha256")))
  }
  if (requireNamespace("openssl", quietly = TRUE)) {
    con <- file(path, open = "rb")
    on.exit(close(con), add = TRUE)
    return(tolower(as.character(openssl::sha256(con))))
  }
  sha_tool <- Sys.which("sha256sum")
  if (nzchar(sha_tool)) {
    out <- system2(sha_tool, shQuote(path), stdout = TRUE)
    return(tolower(sub("\\s.*$", "", out[1])))
  }
  shasum_tool <- Sys.which("shasum")
  if (nzchar(shasum_tool)) {
    out <- system2(shasum_tool, c("-a", "256", shQuote(path)), stdout = TRUE)
    return(tolower(sub("\\s.*$", "", out[1])))
  }
  stop("No SHA-256 backend found (need one of: digest, openssl, sha256sum, shasum)")
}

#' Build the integrity / completeness core describing a finalized SQLite file.
#'
#' Returns a named list of TOP-LEVEL manifest fields computed from the exact
#' on-disk bytes of `db_path` (call this only after the file is finalized and
#' every connection to it is closed):
#'   * db_filename - basename of the file
#'   * db_bytes    - byte size of the file as a double. Deliberately NOT cast
#'                   to integer: R's integer range is 32-bit and overflows to
#'                   NA (serialized as the string "NA") for files >= ~2 GiB.
#'   * db_sha256   - lowercase hex sha256 of the file's exact bytes
#'   * tables      - named list mapping each user table to its row count
#'                   (sqlite_master type='table', excluding sqlite_% internals)
#'   * complete    - passed through by the caller. complete = the DB holds the
#'                   full, non-partial dataset; freshness is tracked separately
#'                   via the manifest's generated_at and the db_sha256
#'                   fingerprint. A pipeline with a genuine partial/bootstrap
#'                   state would derive this (e.g. remaining == 0) rather than
#'                   pass a constant.
#' The table row counts are enumerated first, the connection is then closed,
#' and only AFTER that are db_bytes/db_sha256 read from the raw file, so no
#' open handle or -wal/-journal sidecar can skew the size or the hash. Lets a
#' downstream merge content-verify the asset it pulls and confirm the expected
#' tables/rows are present.
summary_integrity_core <- function(db_path, complete = TRUE) {
  stopifnot(file.exists(db_path))

  con <- DBI::dbConnect(RSQLite::SQLite(), db_path)
  tables <- tryCatch({
    tbl_names <- DBI::dbGetQuery(con, "
      SELECT name FROM sqlite_master
       WHERE type = 'table' AND name NOT LIKE 'sqlite_%'
       ORDER BY name")$name

    stats::setNames(
      lapply(tbl_names, function(t) {
        DBI::dbGetQuery(con, sprintf('SELECT count(*) AS n FROM "%s"', t))$n
      }),
      tbl_names
    )
  }, finally = DBI::dbDisconnect(con))

  list(
    db_filename = basename(db_path),
    db_bytes    = file.size(db_path),
    db_sha256   = file_sha256(db_path),
    tables      = tables,
    complete    = complete
  )
}

#' Write the manifest.json describing which shards changed this run.
#'
#' Empty arrays are preserved (jsonlite default is to drop them - we force them).
#' `core` (optional) is a named list of TOP-LEVEL fields to merge into the
#' manifest - used to attach the integrity/completeness core built by
#' summary_integrity_core() (db_filename, db_bytes, db_sha256, tables,
#' complete). All existing fields are preserved.
write_manifest <- function(path, changed_shards, tag, summary, core = NULL) {
  obj <- list(
    tag            = tag,
    generated_at   = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    changed_shards = as.list(changed_shards),
    summary        = summary
  )
  if (!is.null(core)) {
    obj <- c(obj, core)  # merge as top-level fields, not nested
  }
  json <- jsonlite::toJSON(obj, auto_unbox = TRUE, pretty = TRUE, null = "null")
  writeLines(json, path)
}

# ---- publisher: change-gate, protect-history, heartbeat --------------------
# Handles this pipeline's shard names (vcs-signals-<YYYY>.db,
# vcs-signals-recent.db, vcs-signals-summary.db) and the signals_series
# schema (repo_id, date, metric, value).

#' Content hash of a single shard file, for change detection across runs.
#'
#' Base R only (no digest dependency): tools::md5sum(path). Returns NA when
#' the file does not exist, so a missing shard never crashes the change-gate.
shard_hash <- function(path) {
  if (!file.exists(path)) return(NA_character_)
  unname(tools::md5sum(path))
}

#' Which shard basenames (present in curr_hashes) are added or modified
#' relative to prev_hashes. A name absent from prev, or present with a
#' different hash, counts as changed; an unchanged name is omitted so a
#' no-op run uploads nothing but the manifest.
changed_shards <- function(prev_hashes, curr_hashes) {
  nm <- names(curr_hashes)
  if (is.null(nm)) return(character(0))
  keep <- vapply(nm, function(n) {
    prior <- unname(prev_hashes[n])
    is.na(prior) || !identical(prior, unname(curr_hashes[n]))
  }, logical(1))
  nm[keep]
}

#' What to say after a required asset could not be downloaded, for the case where
#' the release no longer has it. gh release upload --clobber deletes an asset
#' before it uploads the replacement, so a publish that fails between the two
#' leaves the release without an asset its manifest still names or the next seed
#' still needs. Nothing repairs that: the seed or this pull stops on it in every
#' publisher, run after run, and the stop is the one place that can say where a
#' copy is. A year shard has one on its per-year release, which
#' scripts/mirror-year-tags.sh refreshes after each successful run that changed
#' it. The recent shard and the manifest are kept nowhere else, and the message
#' says so rather than leave someone looking. A transient failure produces the
#' same stop, so the hint is conditional on the release really lacking the asset.
lost_asset_hint <- function(pattern, repo = RELEASE_REPO) {
  lead <- sprintf(paste0(
    " If the release no longer lists %s, a publish that failed part way through its uploads ",
    "deleted it, and every publisher stops here until it is put back."), pattern)
  year <- regmatches(pattern, regexec("^vcs-signals-([0-9]{4})\\.db$", pattern))[[1]][2]
  if (!is.na(year))
    return(sprintf(paste0(
      "%s The per-year release %s keeps the copy mirrored after the last successful run that ",
      "changed it: gh release download %s --repo %s --pattern %s, then ",
      "gh release upload current %s --repo %s --clobber"),
      lead, year, year, repo, pattern, pattern, repo))
  if (identical(pattern, "manifest.json"))
    return(paste0(lead, " No other release keeps a copy of manifest.json. This pull reads only ",
                  "its summary.years, the years whose vcs-signals-<YYYY>.db assets the release holds, ",
                  "and the next publish writes the rest."))
  sprintf("%s No other release keeps a copy of %s.", lead, pattern)
}

#' Pull the prior release's manifest, recent shard, and year shards into
#' `dir`, so the change-gate has something to hash against and accumulated
#' history is never silently discarded by a bad run. A no-op (returns
#' character(0)) when no release exists yet (first ever run). Once the
#' release exists, every listed asset is required: if any cannot be
#' downloaded, stop() rather than proceed with a partial or empty history.
#' The set of year shards to pull is read back from the manifest's own
#' summary$years (written by publish() on every prior run), since this
#' pipeline keeps no separate shard-coverage registry.
protect_history_pull <- function(io, dir) {
  if (!isTRUE(io$release_exists())) return(character(0))

  pull_or_stop <- function(pattern) {
    ok <- isTRUE(io$download(pattern, dir))
    if (!ok) stop(sprintf(
      "release 'current' exists but %s could not be downloaded; aborting to protect accumulated history.%s",
      pattern, lost_asset_hint(pattern)))
    pattern
  }

  pulled <- character(0)
  pulled <- c(pulled, pull_or_stop("manifest.json"))
  pulled <- c(pulled, pull_or_stop("vcs-signals-recent.db"))

  manifest_path <- file.path(dir, "manifest.json")
  manifest <- tryCatch(
    jsonlite::fromJSON(manifest_path, simplifyVector = FALSE),
    error = function(e) NULL)
  years <- tryCatch(as.integer(unlist(manifest$summary$years)), error = function(e) integer(0))
  years <- years[!is.na(years)]

  for (yr in years) {
    pulled <- c(pulled, pull_or_stop(sprintf("vcs-signals-%04d.db", yr)))
  }

  # The summary shard holds no irreplaceable accumulated history (it is
  # fully rebuilt from the working DB every run), so its pull is
  # best-effort: on failure it is simply left out of `pulled`, which makes
  # the change-gate treat it as added (re-uploaded) this run, not fatal.
  if (isTRUE(io$download("vcs-signals-summary.db", dir))) {
    pulled <- c(pulled, "vcs-signals-summary.db")
  }

  pulled
}

#' Copy the working DB's non-series tables into the just-exported recent
#' shard: vcs_signals_summary, repos, repo_packages, series_latest, and
#' pipeline_state. Mirrors bioconductor-downloads' embed_summary, extended
#' to the extra tables this pipeline's recent shard carries.
.embed_recent_tables <- function(con, recent_path) {
  rcon <- DBI::dbConnect(RSQLite::SQLite(), recent_path)
  on.exit(DBI::dbDisconnect(rcon), add = TRUE)
  ensure_series_schema(rcon)
  ensure_repo_schema(rcon)

  copy_table <- function(name) {
    DBI::dbExecute(rcon, sprintf("DELETE FROM %s", name))
    if (DBI::dbExistsTable(con, name)) {
      df <- DBI::dbReadTable(con, name)
      if (nrow(df) > 0) DBI::dbWriteTable(rcon, name, df, append = TRUE)
    }
  }
  for (nm in c("vcs_signals_summary", "repos", "repo_packages",
               "series_latest", "pipeline_state", "vcs_ai_signals", "vcs_dev_tooling",
               # The AI merge writes these weekly and every other publish reads
               # the working DB seeded from this shard. Left out, they return
               # empty on the next daily run, which the regression gate then
               # correctly refuses to publish: the tables must make the round
               # trip or the gate stops the pipeline every Monday.
               SUMMARY_EXTRA_TABLES)) copy_table(nm)
  invisible(NULL)
}

#' Human-readable release notes for the rolling release: coverage, the asset
#' layout, and what changed in the most recent run. GitHub-flavored markdown.
build_release_notes <- function(summary, changed_shards, tag) {
  fmt  <- function(n) format(as.integer(n), big.mark = ",", scientific = FALSE)
  yrs  <- suppressWarnings(as.integer(unlist(summary$years)))
  yrs  <- yrs[!is.na(yrs)]
  yr_range     <- if (length(yrs)) sprintf("%d to %d", min(yrs), max(yrs)) else "none yet"
  data_through <- if (is.null(summary$data_through)) "n/a" else summary$data_through
  changed      <- if (length(changed_shards)) paste0("`", changed_shards, "`", collapse = ", ") else "none this run"
  paste0(
    "# vcs-signals (", tag, ")\n\n",
    "VCS social signals for CRAN and Bioconductor package repositories, refreshed daily.\n\n",
    "## Coverage\n\n",
    "- Packages: ", fmt(summary$packages), "\n",
    "- Repositories: ", fmt(summary$repos), "\n",
    "- Data through: ", data_through, "\n",
    "- Years present: ", yr_range, "\n",
    "- Metrics: stars, forks, open issues, open pull requests, releases; plus topics, license, and archived state\n\n",
    "## Assets\n\n",
    "- `vcs-signals-summary.db` - one row per package with current values (table `vcs_signals_summary`)\n",
    "- `vcs-signals-recent.db` - rolling 400-day series window plus the summary\n",
    "- `vcs-signals-<YYYY>.db` - per-year change-only time series (table `signals_series`: repo_id, date, metric, value)\n",
    "- `manifest.json` - freshness fields and the per-run change list\n\n",
    "## Dates\n\n",
    "- `last_commit_date` is the newest commit on the default branch and `last_release_date` the ",
    "publish time of the newest GitHub release, both ISO-8601 instants. Earlier summaries held the ",
    "last push to any branch and the day the release count was last seen to change.\n\n",
    "## Most recent run\n\n",
    "- Changed shards: ", changed, "\n\n",
    "## Access\n\n",
    "```\ngh release download ", tag, " --repo r-observatory/vcs-signals --pattern \"vcs-signals-summary.db\"\n```\n")
}

#' Export, change-gate, upload, and heartbeat: the full publish step.
#'
#' Pulls prior history (protect_history_pull) so the change-gate has
#' something to hash against, exports the touched year shard(s) plus the
#' recent window (with the non-series tables embedded) plus the summary
#' shard, hashes all of them, and uploads only the shards whose content
#' actually changed (or every shard when force_full is TRUE). A run with no
#' changed shards still rewrites and uploads manifest.json, so the release
#' always has a fresh heartbeat even when nothing else changed.
#'
#' `touched_years` (character vector of "YYYY" strings) restricts which year
#' shards are re-exported this run: forward-only collection only ever writes
#' rows for the current year, but the working DB's signals_series also
#' carries the prior calendar year's spillover (RECENT_WINDOW=400 days), so
#' re-exporting every year present in the working DB - as force_full does -
#' would truncate the prior year's shard down to just its spillover rows,
#' overwriting the complete shard protect_history_pull just downloaded. When
#' force_full is TRUE or touched_years is NULL (unspecified), every year
#' present in the working DB is exported (current behavior, used by
#' full-rebuild runs). Otherwise only the years in touched_years are
#' exported; touched_years = character(0) (a heartbeat run with no new rows)
#' exports no year shard at all. Untouched years' shard files are left as
#' whatever protect_history_pull pulled down, so their hashes match
#' prev_hashes and they are never re-uploaded.
.gate_count <- function(con, q)
  tryCatch(DBI::dbGetQuery(con, q)$n[1], error = function(e) NA_integer_)

.gate_rows <- function(con, t)
  tryCatch(DBI::dbReadTable(con, t), error = function(e) NULL)

.gate_n <- function(con, t)
  .gate_count(con, sprintf('SELECT COUNT(*) AS n FROM "%s"', t))

# Elementwise, and a NULL status is not a claim of anything.
.gate_status_is <- function(x, want) !is.na(x) & x == want

# The first three of `x` and how many more, for a gate message.
.gate_show <- function(x)
  paste(c(utils::head(x, 3), if (length(x) > 3) sprintf("and %d more", length(x) - 3)), collapse = ", ")

# One string per row over the named columns, so two frames can be compared as
# sets. NA is a value here, not a wildcard: three of the model key columns are
# NA for every tool whose trailer names no model, and a join that dropped them
# would exempt most of the table from the only rule that reads it.
.gate_key <- function(df, cols) {
  if (is.null(df) || nrow(df) == 0) return(character(0))
  parts <- lapply(cols, function(k) {
    v <- as.character(df[[k]])
    v[is.na(v)] <- "\001"
    v
  })
  do.call(paste, c(parts, list(sep = "\t")))
}

# The AI state tables keyed by repo_id, with their primary keys. A rename folds their rows
# onto the current name, so the gate counts the published side by key after the same map.
.ai_repo_keys <- function() list(
  vcs_ai_repo_reads = "repo_id",
  vcs_ai_search_log = c("repo_id", "rule_key"),
  vcs_ai_account_counts = c("repo_id", "tool", "identity_set"),
  vcs_ai_review_signals = c("repo_id", "tool"),
  vcs_ai_outside_prs = c("repo_id", "pr_number", "tool"))

# The rows `t` has in `pc`, one per key, with every old repo_id read as the current name the
# outgoing repos table maps it to. NULL when the table cannot be read.
.gate_rows_by_current_name <- function(pc, nc, t, key = .ai_repo_keys()[[t]]) {
  prev <- .gate_rows(pc, t)
  if (is.null(prev) || !all(key %in% names(prev))) return(NULL)
  map <- ai_canonical_repo_map(.gate_rows(nc, "repos"))
  k <- match(prev$repo_id, names(map))
  prev$repo_id[!is.na(k)] <- unname(map[k[!is.na(k)]])
  prev[!duplicated(.gate_key(prev, key)), , drop = FALSE]
}

#' The rule for a table that only ever accumulates.
#'
#' What the gate was written for. A row that is in the published build and not
#' in the outgoing one is a row that was destroyed between them.
#'
#' `tol` is proportional, and it was sized for the tables it was measured on:
#' 2% of 16,128 repositories is 322 rows of genuine roster churn. It is worth
#' saying out loud that this buys a small table nothing at all. At 34 rows the
#' allowance is 0.68 of a row and at 11 rows it is 0.22, so on any table under
#' about fifty rows this is an exact no-decrease rule and a single row leaving
#' refuses the publish. That is right for a table that accumulates and wrong for
#' one that is rebuilt from scratch, which is why the rebuilt ones below state
#' their own invariant instead of inheriting this one.
#'
#' `moved` rows left on purpose for another table, which holds them now, and are not counted as published.
.regress_row_count <- function(t, pc, nc, tol, moved = 0L) {
  a <- .gate_n(pc, t); b <- .gate_n(nc, t)
  if (is.na(a) || is.na(b) || a == 0) return(character(0))
  prev <- if (t %in% names(.ai_repo_keys())) .gate_rows_by_current_name(pc, nc, t)
  if (!is.null(prev)) a <- nrow(prev)
  a <- a - moved
  if (b < a * (1 - tol)) sprintf("%s: %d rows, was %d", t, b, a) else character(0)
}

#' The rule for vcs_ai_outside_prs: the row count, less the pull requests from a project's own branch (from_fork 0)
#' that moved to vcs_ai_signals. One moved only when it is gone from the outgoing table and the row of its repository
#' and tool there has every mark it was found by, a first date no later than the day it was opened and a last one no
#' earlier than its own. One gone without that is refused with no allowance, since nothing else removes these rows. The
#' rest stay under the row count, in the build that moves them too.
#'
#' The first date goes by the day as written, not by the time: the reducer orders dates as written, so it can keep one
#' with an offset that is a little later than the pull request.
#'
#' The outgoing rows are read by current name as well: a daily run renames a repository in repos, and the AI tables keep
#' the old name until the next AI merge.
.regress_outside_prs <- function(pc, nc, tol) {
  t <- "vcs_ai_outside_prs"
  key <- .ai_repo_keys()[[t]]
  prev <- .gate_rows_by_current_name(pc, nc, t)
  held <- .gate_rows_by_current_name(nc, nc, t)
  gone <- prev[prev$from_fork %in% 0L & !(.gate_key(prev, key) %in% .gate_key(held, key)), , drop = FALSE]
  sig <- .gate_rows_by_current_name(nc, nc, "vcs_ai_signals", c("repo_id", "tool"))
  moved <- 0L
  if (NROW(gone) && NROW(sig)) {
    now <- sig[match(paste(gone$repo_id, gone$tool), paste(sig$repo_id, sig$tool)), , drop = FALSE]
    marked <- mapply(function(via, marks) all(via %in% marks),
                     strsplit(gone$found_via, ",", fixed = TRUE), strsplit(now$markers, ",", fixed = TRUE))
    dated <- substr(now$first_seen_date, 1, 10) <= substr(gone$created_at, 1, 10) &
      now$last_confirmed_date >= gone$last_confirmed_date
    moved <- sum(marked & dated, na.rm = TRUE)
    if (moved > 0L) message(sprintf("publish gate: %d pull request(s) from own branches moved to vcs_ai_signals", moved))
  }
  lost <- NROW(gone) - moved
  c(if (lost > 0L) sprintf("%s: %d pull request(s) from own branches are gone and vcs_ai_signals does not hold their marks and days", t, lost),
    .regress_row_count(t, pc, nc, tol, moved))
}

#' The rule for vcs_ai_silent_channels, which reports progress by shrinking.
#'
#' A row asserts that a channel has a detection rule, has produced zero
#' detections anywhere on the roster, and here is the dated human claim about
#' that zero. ai_backfill's merge DELETEs the table and rebuilds it from the
#' channels that are still at zero, so a channel that starts detecting is not in
#' the table at all: the claim is spent, and the row leaving is the answer
#' arriving.
#'
#' The no-decrease rule refused the merge of 2026-08-16 over exactly that. B's
#' devin trailer matched for the first time, on a repository the PR channel had
#' already flagged, which is what the recorded open question had predicted would
#' eventually happen. Eleven rows became ten, the gate read it as data loss, and
#' the only shape progress can take here became the one shape that cannot
#' publish. Growth, meanwhile, is either paperwork (somebody added a row to
#' AI_SILENT_CHANNELS_KNOWN) or a detection breaking, and a break arrives as an
#' unexplained row that ai_canary_check already fails the run over. So there is
#' no row count worth gating on, in either direction.
#'
#' What is worth refusing: the table published empty while recorded zeros stand,
#' and a row this build INTRODUCED that is neither a recorded claim nor an
#' admission that no claim exists. Both mean the builder produced something
#' nobody wrote.
#'
#' Introduced, and not simply present, because of when this table is written
#' against when it is read. Only the weekly AI merge rebuilds it. The daily
#' update seeds every SUMMARY_EXTRA_TABLE verbatim out of the recent shard and
#' publishes it again, so on six days in seven the outgoing table is the
#' previous merge's table, byte for byte, produced by a config that has since
#' moved. The first version of this rule checked every published row against
#' AI_SILENT_CHANNELS_KNOWN as it stands now, and the change that retired
#' B/devin from that list therefore refused the daily republish of the live
#' table: the row was written the week before, when the entry existed, and
#' nothing about the outgoing build was wrong. Worse, it was permanent as a
#' rule, since every future retirement would red every daily run between the
#' edit and the next merge. That is the same refusal-of-a-correct-build this
#' file was opened to remove, reintroduced two functions away from the one it
#' removed.
#'
#' So the ruleset in scope is asked about rows this build put there, and a row
#' carried forward unchanged from the published table is left to the authority
#' it was published under. A merge writing a row nobody recorded is still
#' refused, which is the case that matters: that is the builder inventing a
#' channel, and it arrives as a row that was not in the previous table.
.regress_silent_channels <- function(pc, nc) {
  t <- "vcs_ai_silent_channels"
  a <- .gate_n(pc, t); b <- .gate_n(nc, t)
  if (is.na(a) || is.na(b)) return(character(0))
  out <- character(0)
  if (a > 0 && b == 0)
    out <- c(out, sprintf(paste0("%s: published empty, was %d rows. Every channel answering ",
                                 "at once is a milestone, and a builder that wrote nothing ",
                                 "looks the same from here"), t, a))
  rows <- .gate_rows(nc, t)
  if (is.null(rows) || nrow(rows) == 0) return(out)
  # The three columns every judgement below reads. Against a summary written
  # before status existed, rows$status is NULL, `!recorded & !.gate_status_is(NULL, ...)`
  # is logical(0), the subset comes back empty and the check passes without
  # comment on a table it could not read. A gate that cannot read its table has
  # not cleared it.
  need <- c("tier", "tool", "status")
  absent <- setdiff(need, names(rows))
  if (length(absent) > 0)
    return(c(out, sprintf(paste0("%s: published without %s, so the gate cannot tell a ",
                                 "recorded claim from a row nobody wrote"),
                          t, paste(absent, collapse = ", "))))
  prev_rows <- .gate_rows(pc, t)
  carried <- if (!is.null(prev_rows) && nrow(prev_rows) > 0 &&
                 all(need %in% names(prev_rows)))
    .gate_key(rows, need) %in% .gate_key(prev_rows, need) else rep(FALSE, nrow(rows))
  # A guard that quietly softens when a dependency is missing is how three
  # tables got the wrong rule in the first place, and the first version of this
  # one skipped the whole check when the list was out of scope. With no list,
  # the strict reading is that nothing is recorded, so every introduced row has
  # to say for itself that no claim exists.
  known <- if (exists("AI_SILENT_CHANNELS_KNOWN")) get("AI_SILENT_CHANNELS_KNOWN") else NULL
  recorded <- if (!is.null(known) && nrow(known) > 0)
    paste(rows$tier, rows$tool, sep = "\t") %in%
      paste(known$tier, known$tool, sep = "\t") else rep(FALSE, nrow(rows))
  loose <- rows[!carried & !recorded & !.gate_status_is(rows$status, "unexplained"), ,
                drop = FALSE]
  if (nrow(loose) > 0)
    out <- c(out, sprintf(paste0("%s: %d row(s) this build introduced report a channel ",
                                 "silent on nobody's authority, neither recorded in ",
                                 "AI_SILENT_CHANNELS_KNOWN nor marked unexplained: %s"),
                          t, nrow(loose),
                          paste(loose$tier, loose$tool, sep = "/", collapse = ", ")))
  out
}

#' The rule for vcs_ai_rule_inventory, a catalogue derived from source.
#'
#' Republished whole on every merge from ai_rule_inventory(), so its row count
#' tracks the ruleset rather than the data, and this project retires rules on
#' purpose: .positai and .idx were removed from the inventory because listing
#' markers the classifier never reads made the canary report two channels as
#' silent, and those zeros were then recorded with a reason that was not true.
#' Under a no-decrease rule the next retirement takes 34 channels to 33, which
#' is below 34 * 0.98, and the pipeline stops publishing over a deliberate edit.
#'
#' The invariant is that nothing may be lost that the ruleset still has. A
#' channel may leave the catalogue only when the rule behind it is gone. That
#' still refuses the loss #30 found, where the table shipped as an empty table
#' for weeks because the export step named its arguments one at a time and
#' nobody added this one: zero of thirty-four is not a retirement.
#'
#' Deliberately not "equals ai_rule_inventory() exactly". The inventory is
#' rewritten by the weekly AI merge and the daily update publishes whatever the
#' last merge left, so a rule added on a Monday is legitimately absent from the
#' published catalogue until the merge runs, and an exact-match rule would red
#' every daily run in between.
.regress_rule_inventory <- function(pc, nc) {
  t <- "vcs_ai_rule_inventory"
  prev <- .gate_rows(pc, t); nxt <- .gate_rows(nc, t)
  if (is.null(prev) || is.null(nxt) || nrow(prev) == 0) return(character(0))
  # A guard that quietly softens when a dependency is missing is how three
  # tables got the wrong rule in the first place. With no ruleset in scope this
  # falls back to the strict reading, not to no reading.
  if (!exists("ai_rule_inventory", mode = "function"))
    return(.regress_row_count(t, pc, nc, 0))
  ruleset <- paste(ai_rule_inventory()$tier, ai_rule_inventory()$tool, sep = "\t")
  was  <- paste(prev$tier, prev$tool, sep = "\t")
  have <- paste(nxt$tier, nxt$tool, sep = "\t")
  lost <- setdiff(intersect(was, ruleset), have)
  if (length(lost) == 0) return(character(0))
  sprintf("%s: %d channel(s) the ruleset still has left the catalogue: %s",
          t, length(lost), paste(sub("\t", "/", lost), collapse = ", "))
}

#' The rule for vcs_ai_search_coverage, rebuilt from the log on every merge: a search may
#' leave the table only when its rule has left the ruleset.
.regress_search_coverage <- function(pc, nc) {
  t <- "vcs_ai_search_coverage"
  prev <- .gate_rows(pc, t); nxt <- .gate_rows(nc, t)
  if (is.null(prev) || nrow(prev) == 0) return(character(0))
  if (!exists(".ai_coverage_rules", mode = "function")) return(.regress_row_count(t, pc, nc, 0))
  have <- if (is.null(nxt)) character(0) else nxt$rule_key
  lost <- setdiff(intersect(prev$rule_key, .ai_coverage_rules()$rule_key), have)
  if (!length(lost)) return(character(0))
  sprintf("%s: %d search(es) the ruleset still has left the table: %s",
          t, length(lost), paste(lost, collapse = ", "))
}

#' The rules for vcs_ai_models: what each repository keeps, and how many keep it.
#'
#' The merge keeps one row per model. A week asks only some of a repository's
#' rules, so a search raises a model's stored count and never removes a row, and
#' only a read to the first commit replaces a repository's rows. So a plain total
#' row count is not an invariant here, and the first attempt at this replaced it
#' with a count of repositories carrying model rows and stopped there. That
#' check cannot fire on the merge, where every repository a search touches keeps
#' its rows. Deleting half the model rows while leaving every repository in
#' place produced no finding at all, which is a table with no rule on it.
#'
#' What the row count was worth is per (repository, tool). The scan pages the
#' commit search oldest-first (sort=committer-date, order=asc), so the rows for
#' a pair are a prefix of that pair's history, and a repository's history only
#' grows: a later scan of a pair whose earlier scan reached the end of the
#' history cannot legitimately see fewer models than it did. Every distinct
#' model the published table records for such a pair must still be there.
#'
#' The loss that refuses: config.R records how narrowly this was avoided once
#' already, where the scan asked for a single hit and "asking for a page rather
#' than a single hit turns the same response into the repository's model
#' history". Put AI_SEARCH_PAGE back to 1 and every repository keeps its row and
#' loses its history, which is exactly the shape a repository count waves
#' through.
#'
#' Two exemptions, both because the pair says of itself that it is not a
#' statement about the whole history:
#'
#'   window_complete = 0 means the search reported more hits than the page
#'   carried, so those rows were cut off at whatever page size was in force when
#'   they were written and nothing can be said to be missing from them.
#'
#'   A pair that is gone from the outgoing table entirely is not held. It began
#'   as the throttle, when the merge wrote back only what a search brought and a
#'   refused search dropped the pair until the next scan. The merge now keeps a
#'   pair's rows through a refusal, so a pair leaves only when a read to the
#'   first commit names none of its models.
#'
#' A GitLab repository's rows are not held either: a refusal would stop the GitHub publish, so a
#' GitLab row that vanished is a warning naming it.
#'
#' Exact, with no proportional allowance, because outside those two exemptions
#' there is no ordinary churn to allow for: a search that fails is a refusal and
#' leaves the stored rows in place, so a scan that came back and came back
#' shorter is either the ruleset reading less than it did or the repository's
#' history having been rewritten under it. Both are worth a red run. A rebase
#' over the oldest AI-trailer commits of one repository would refuse a publish,
#' and that is the price of the rule. It is paid once: after the repository has
#' been checked, the row is recorded in AI_MODEL_ROWS_GONE_AT_SOURCE and the
#' rule lets that one row go.
#'
#' The repository count stays alongside it, and it is honest about where it can
#' fire: not on the merge, but on the daily path, where this table has shipped
#' empty for weeks once already (#30) and where a seed step that forgets it
#' takes every repository out at once.
.regress_ai_models <- function(pc, nc, tol) {
  t <- "vcs_ai_models"
  out <- character(0)
  a <- .gate_count(pc, sprintf('SELECT COUNT(DISTINCT repo_id) AS n FROM "%s"', t))
  b <- .gate_count(nc, sprintf('SELECT COUNT(DISTINCT repo_id) AS n FROM "%s"', t))
  if (is.na(a) || is.na(b) || a == 0) return(out)
  if (b < a * (1 - tol))
    out <- c(out, sprintf("%s: %d repositories carry model rows, was %d", t, b, a))

  key <- c("repo_id", "tool", "provider", "family", "version", "context_window")
  prev <- .gate_rows(pc, t); nxt <- .gate_rows(nc, t)
  if (is.null(prev) || nrow(prev) == 0) return(out)
  if (is.null(nxt) || !all(key %in% names(nxt)))
    return(c(out, sprintf(paste0("%s: published without the columns that identify a model ",
                                 "(%s), so the gate cannot say what a repository kept"),
                          t, paste(setdiff(key, names(nxt)), collapse = ", "))))
  # A column present on one side only is a schema difference, and a schema
  # difference is not a regression: the same reading the per-column check below
  # takes. window_complete arrived with a NOT NULL DEFAULT 1, so its absence on
  # the published side means every row was written as a whole window.
  if (!all(key %in% names(prev))) return(out)
  cw <- if ("window_complete" %in% names(prev)) prev$window_complete else 1L
  whole <- is.na(cw) | cw != 0
  pair <- paste(prev$repo_id, prev$tool, sep = "\t")
  still_scanned <- pair %in% unique(paste(nxt$repo_id, nxt$tool, sep = "\t"))
  held <- whole & still_scanned & !(.gate_key(prev, key) %in% .gate_key(nxt, key))
  # A row a history rewrite removed, once checked and recorded in config.R, is not held.
  known <- if (exists("AI_MODEL_ROWS_GONE_AT_SOURCE")) AI_MODEL_ROWS_GONE_AT_SOURCE
  excused <- held & .gate_key(prev, key) %in% .gate_key(known, key)
  if (any(excused))
    message(sprintf("publish gate: %d model row(s) gone at the source and recorded in AI_MODEL_ROWS_GONE_AT_SOURCE: %s",
                    sum(excused), .gate_show(unique(paste(prev$repo_id[excused], prev$tool[excused], sep = "/")))))
  held <- held & !excused
  # So is a row the parser once read from a commit's body, once checked and recorded: the merge drops it.
  misread <- if (exists("AI_MODEL_ROWS_MISREAD")) AI_MODEL_ROWS_MISREAD
  fixed <- held & .gate_key(prev, key) %in% .gate_key(misread, key)
  if (any(fixed))
    message(sprintf("publish gate: %d model row(s) read from a commit's body and recorded in AI_MODEL_ROWS_MISREAD: %s",
                    sum(fixed), .gate_show(unique(paste(prev$repo_id[fixed], prev$tool[fixed], sep = "/")))))
  held <- held & !fixed
  # A GitLab tally comes from GitLab's experimental message search, and refusing it would hold back the
  # GitHub data too, so a GitLab row that vanished is reported and let go.
  gitlab <- held & prev$repo_id %in% tryCatch(gitlab_repo_ids(nc), error = function(e) character(0))
  if (any(gitlab)) {
    g <- prev[gitlab, , drop = FALSE]
    model <- trimws(gsub(" +", " ", do.call(paste, lapply(c("provider", "family", "version", "context_window"),
                                                          function(k) ifelse(is.na(g[[k]]), "", g[[k]])))))
    message(sprintf("::warning::publish gate: %d GitLab model row(s) a whole message search no longer names, published without them: %s",
                    nrow(g), paste(sprintf("%s/%s %s", g$repo_id, g$tool, model), collapse = ", ")))
  }
  held <- held & !gitlab
  if (!any(held)) return(out)
  gone <- prev[held, , drop = FALSE]
  lost <- unique(.gate_key(gone, key))
  named <- unique(paste(gone$repo_id, gone$tool, sep = "/"))
  c(out, sprintf(paste0("%s: %d model row(s) are gone from %d repository/tool pair(s) the ",
                        "outgoing build still scans and the published one had read to the ",
                        "end of: %s"),
                 t, length(lost), length(named),
                 paste(c(utils::head(named, 3), if (length(named) > 3)
                         sprintf("and %d more", length(named) - 3)), collapse = ", ")))
}

#' The rule for repo_package_links, which only ever widens.
#'
#' A row is the one record that a package resolved to a repository, and for a
#' package CRAN has archived or whose URL has moved nothing will ever write it
#' again. So the invariant is exact rather than proportional: every link the
#' published table has must still be there, its first_seen no later and its
#' last_seen no earlier. There is no ordinary churn to allow for. A delisting
#' does not remove a row, it stops that row's last_seen, which is the whole point
#' of the table.
#'
#' The row-count rule the other accumulating tables use would have been worse
#' than none here. 2% of the 16,474 links the backfill carries is 329 rows. The
#' published copies that survive show 80 links lost to a delisting or a moved URL
#' between 2026-08-01 and 2026-09-15, so one build could drop four times what six
#' weeks of that produced and still pass.
#'
#' A merge that seeded before a daily update published and publishes after it
#' does not get this far: publish() finds the release moved and raises it as a
#' conflict before the gate reads anything, and the merge seeds again. Its
#' shape is still the one this rule is exact about. Every link the update
#' advanced would go back to the day before, which the proportional rule lets
#' through, so a build that reached the gate that way from any other cause is
#' refused here and not waved on.
.regress_package_links <- function(pc, nc) {
  t <- "repo_package_links"
  key <- c("repo_id", "package", "origin")
  need <- c(key, "first_seen", "last_seen")
  prev <- .gate_rows(pc, t); nxt <- .gate_rows(nc, t)
  # A published summary without the table is either one from before it or one a
  # publish by older code left, and nothing in the summary tells them apart.
  # restore_package_links does, at the seed, from pipeline_state.
  if (is.null(prev) || nrow(prev) == 0) return(character(0))
  # A schema difference on the published side is not a regression. On the
  # outgoing side it is a table the gate cannot read, and a gate that cannot
  # read its table has not cleared it.
  if (!all(need %in% names(prev))) return(character(0))
  if (is.null(nxt) || !all(need %in% names(nxt)))
    return(sprintf("%s: published without %s, so the gate cannot tell which links were kept",
                   t, paste(setdiff(need, names(nxt)), collapse = ", ")))
  name <- function(df) paste(df$repo_id, df$package, df$origin, sep = "/")
  show <- function(x) paste(c(utils::head(x, 3), if (length(x) > 3)
                                sprintf("and %d more", length(x) - 3)), collapse = ", ")
  out <- character(0)
  m <- match(.gate_key(prev, key), .gate_key(nxt, key))
  gone <- is.na(m)
  if (any(gone))
    out <- c(out, sprintf("%s: %d link(s) the published table has are gone: %s",
                          t, sum(gone), show(name(prev[gone, , drop = FALSE]))))
  kept <- prev[!gone, , drop = FALSE]
  now <- nxt[m[!gone], , drop = FALSE]
  later <- is.na(now$first_seen) | (!is.na(kept$first_seen) & now$first_seen > kept$first_seen)
  if (any(later))
    out <- c(out, sprintf("%s: %d link(s) had first_seen moved later: %s",
                          t, sum(later), show(name(kept[later, , drop = FALSE]))))
  earlier <- is.na(now$last_seen) | (!is.na(kept$last_seen) & now$last_seen < kept$last_seen)
  if (any(earlier))
    out <- c(out, sprintf("%s: %d link(s) had last_seen moved earlier: %s",
                          t, sum(earlier), show(name(kept[earlier, , drop = FALSE]))))
  out
}

#' The rule for vcs_repo_owner: a row may leave only when write_repo_owner's own deletes explain
#' it (no longer an active GitHub repository with a node id, or unseen past OWNER_STALE_DAYS).
.regress_repo_owner <- function(pc, nc) {
  t <- "vcs_repo_owner"
  need <- c("repo_id", "observed_on")
  prev <- .gate_rows(pc, t); nxt <- .gate_rows(nc, t)
  if (is.null(prev) || nrow(prev) == 0 || !all(need %in% names(prev))) return(character(0))
  if (is.null(nxt) || !all(need %in% names(nxt)))
    return(sprintf("%s: published without %s, so the gate cannot tell which owner rows were kept",
                   t, paste(setdiff(need, names(nxt)), collapse = ", ")))
  if (nrow(nxt) == 0) return(sprintf("%s: published empty, was %d rows", t, nrow(prev)))
  show <- function(x) paste(c(utils::head(x, 3), if (length(x) > 3)
                                sprintf("and %d more", length(x) - 3)), collapse = ", ")
  out <- character(0)
  m <- match(prev$repo_id, nxt$repo_id)
  # Only a build seeded from an older copy moves a date back.
  back <- (nxt$observed_on[m] < prev$observed_on) %in% TRUE
  if (any(back))
    out <- c(out, sprintf("%s: %d row(s) had observed_on moved earlier: %s",
                          t, sum(back), show(prev$repo_id[back])))
  # write_repo_owner keeps rows only for active GitHub repositories with a node id.
  # A repos table the gate cannot read explains nothing.
  repos <- .gate_rows(nc, "repos")
  cols <- c("repo_id", "host", "status", "node_id")
  listed <- if (is.null(repos) || !all(cols %in% names(repos))) rep(TRUE, nrow(prev)) else
    prev$repo_id %in% repos$repo_id[repos$host %in% "github" & repos$status %in% "active" &
                                    !is.na(repos$node_id)]
  # The cutoff write_repo_owner deleted by on the day it wrote the outgoing table.
  cutoff <- format(as.Date(max(nxt$observed_on)) - OWNER_STALE_DAYS)
  expired <- (prev$observed_on < cutoff) %in% TRUE
  lost <- is.na(m) & listed & !expired
  if (any(lost))
    out <- c(out, sprintf(paste0("%s: %d row(s) are gone while the repository is still active ",
                                 "and was seen within %d days: %s"),
                          t, sum(lost), OWNER_STALE_DAYS, show(prev$repo_id[lost])))
  out
}

#' The rule for vcs_repo_name_history, which only grows: every published episode is kept,
#' its first_seen never moves later nor its last_seen earlier, and a set ended_on never changes.
.regress_repo_name_history <- function(pc, nc) {
  t <- "vcs_repo_name_history"
  key <- c("node_id", "episode_seq")
  need <- c(key, "first_seen", "last_seen", "ended_on")
  prev <- .gate_rows(pc, t); nxt <- .gate_rows(nc, t)
  if (is.null(prev) || nrow(prev) == 0 || !all(need %in% names(prev))) return(character(0))
  if (is.null(nxt) || !all(need %in% names(nxt)))
    return(sprintf("%s: published without %s, so the gate cannot tell which episodes were kept",
                   t, paste(setdiff(need, names(nxt)), collapse = ", ")))
  name <- function(df) paste(df$node_id, df$episode_seq, sep = "#")
  m <- match(.gate_key(prev, key), .gate_key(nxt, key))
  gone <- is.na(m)
  out <- character(0)
  if (any(gone))
    out <- c(out, sprintf("%s: %d episode(s) the published table has are gone: %s",
                          t, sum(gone), .gate_show(name(prev[gone, , drop = FALSE]))))
  kept <- prev[!gone, , drop = FALSE]
  now <- nxt[m[!gone], , drop = FALSE]
  bad <- list(
    "had first_seen moved later" = is.na(now$first_seen) | now$first_seen > kept$first_seen,
    "had last_seen moved earlier" = is.na(now$last_seen) | now$last_seen < kept$last_seen,
    "had ended_on changed" = !is.na(kept$ended_on) & (is.na(now$ended_on) | now$ended_on != kept$ended_on))
  for (what in names(bad)) if (any(bad[[what]]))
    out <- c(out, sprintf("%s: %d episode(s) %s: %s", t, sum(bad[[what]]), what,
                          .gate_show(name(kept[bad[[what]], , drop = FALSE]))))
  out
}

#' The rule for gitlab_license, which the weekly merge adds to and updates: a licence may change,
#' but a row may leave only once its repository is no longer active.
.regress_gitlab_license <- function(pc, nc) {
  t <- "gitlab_license"
  need <- c("repo_id", "license")
  prev <- .gate_rows(pc, t); nxt <- .gate_rows(nc, t)
  if (is.null(prev) || nrow(prev) == 0 || !all(need %in% names(prev))) return(character(0))
  if (is.null(nxt) || !all(need %in% names(nxt)))
    return(sprintf("%s: published without %s, so the gate cannot tell which licences were kept",
                   t, paste(setdiff(need, names(nxt)), collapse = ", ")))
  # A repos table the gate cannot read explains nothing.
  repos <- .gate_rows(nc, "repos")
  active <- if (is.null(repos) || !all(c("repo_id", "status") %in% names(repos))) rep(TRUE, nrow(prev)) else
    prev$repo_id %in% repos$repo_id[repos$status %in% "active"]
  lost <- !(prev$repo_id %in% nxt$repo_id) & active
  if (!any(lost)) return(character(0))
  sprintf("%s: %d row(s) are gone while the repository is still active: %s",
          t, sum(lost), .gate_show(prev$repo_id[lost]))
}

#' Refuse to publish a summary that lost ground against the one already out.
#'
#' The published summary is a single asset, uploaded with --clobber, so a bad
#' build overwrites the only copy and the previous one is gone. That is fine
#' while every build is at least as complete as the last, and it has not been:
#' reconcile_ai_identity spent months writing back seven of ten columns, so
#' markers and both commit counts were destroyed on every merge that folded a
#' renamed repository, and nothing noticed because nothing compared.
#'
#' Compares each table against an invariant chosen for how that table is
#' produced, and, for the columns that have actually been lost this way, how
#' many rows carry a value. Growth, and a first publish with nothing to compare
#' against, both pass.
#'
#' One rule for every table was never a decision. #30 added three derived tables
#' to the summary shard so they would stop shipping empty, and the loop below
#' walks whatever tables are present on both sides, so all three inherited a
#' no-decrease rule written for vcs_ai_signals. Two of them shrink as a matter
#' of course, and the third counts a window rather than a fact. The rules they
#' have instead are above, each with the loss it does refuse.
#'
#' A rule here may not assume the two sides were produced by the same code. The
#' three AI tables are written by the weekly merge and republished verbatim by
#' every daily update in between, so the published side can predate any edit to
#' the ruleset or to AI_SILENT_CHANNELS_KNOWN, and a rule that measures the
#' published table against the config in front of it refuses six correct builds
#' out of seven. That is not hypothetical: the first attempt at the
#' silent-channel rule did exactly that, and would have refused the daily
#' publish of the table that was live at the time.
#'
#' @return character(0) when the outgoing build is sound, else the reasons.
summary_regressions <- function(prev_path, next_path, tol = 0.02) {
  if (is.null(prev_path) || !file.exists(prev_path)) return(character(0))
  pc <- DBI::dbConnect(RSQLite::SQLite(), prev_path)
  nc <- DBI::dbConnect(RSQLite::SQLite(), next_path)
  on.exit({ DBI::dbDisconnect(pc); DBI::dbDisconnect(nc) }, add = TRUE)

  tbls <- function(con) DBI::dbGetQuery(con,
    "SELECT name FROM sqlite_master WHERE type='table' AND name NOT LIKE 'sqlite_%'")$name
  count <- function(con, q) .gate_count(con, q)
  out <- character(0)

  for (t in intersect(tbls(pc), tbls(nc))) {
    out <- c(out, switch(t,
      vcs_ai_silent_channels = .regress_silent_channels(pc, nc),
      vcs_ai_rule_inventory  = .regress_rule_inventory(pc, nc),
      vcs_ai_models          = .regress_ai_models(pc, nc, tol),
      repo_package_links     = .regress_package_links(pc, nc),
      vcs_ai_search_coverage = .regress_search_coverage(pc, nc),
      vcs_ai_outside_prs     = .regress_outside_prs(pc, nc, tol),
      # Rebuilt from config each merge: a smaller rule set is a ruleset change, not a loss.
      vcs_dev_tooling_rules  = character(0),
      # Rebuilt from dictionary.csv each run: fewer rows is an edit, not a loss.
      data_dictionary        = character(0),
      vcs_repo_owner         = .regress_repo_owner(pc, nc),
      vcs_repo_name_history  = .regress_repo_name_history(pc, nc),
      gitlab_license         = .regress_gitlab_license(pc, nc),
      .regress_row_count(t, pc, nc, tol)))
  }

  # Columns a partial read-modify-write has destroyed before. A row count can
  # hold steady while every value in a column is quietly replaced by NULL, which
  # is exactly what happened, so the count alone would not have caught it.
  #
  # The column has to exist on BOTH sides before the counts mean anything.
  # SQLite resolves a double-quoted name that is not a column as a STRING
  # LITERAL rather than raising, so WHERE "authored_commits" IS NOT NULL is
  # 'authored_commits' IS NOT NULL, which is true for every row. Against a
  # published database written before the column existed, that read as every
  # row carrying a value, and the gate refused a publish over a loss that had
  # not happened. A column present on one side only is a schema difference, and
  # a schema difference is not a regression.
  has_col <- function(con, col) {
    nms <- tryCatch(DBI::dbGetQuery(con, "PRAGMA table_info(vcs_ai_signals)")$name,
                    error = function(e) character(0))
    col %in% nms
  }
  for (col in c("markers", "authored_commits", "assisted_commits")) {
    if (!has_col(pc, col) || !has_col(nc, col)) next
    q <- sprintf('SELECT COUNT(*) AS n FROM vcs_ai_signals WHERE [%s] IS NOT NULL', col)
    a <- count(pc, q); b <- count(nc, q)
    if (is.na(a) || is.na(b) || a == 0) next
    if (b < a * (1 - tol))
      out <- c(out, sprintf("vcs_ai_signals.%s: %d rows carry a value, was %d", col, b, a))
  }
  out
}

# ---- one publisher at a time on release "current" ------------------------------
# Every publisher seeds from the release when its job starts and writes whole
# tables back 15 to 90 minutes later with --clobber, and nothing stopped two of
# them overlapping. The weekly and AI merges share a Sunday cron. On 2026-08-30 and
# 09-06 the AI merge published last from a seed taken before the weekly merge
# published, and the weekly commit and contributor values in series_latest and the
# summary went back a week without a word. On 09-13 the order reversed and the
# regression gate refused the weekly publish, but only because the AI merge's
# gains that week happened to exceed its 2% tolerance, and it called a stale build
# "lost ground". The gate compares against a copy pulled inside publish(), so it
# only ever caught a race by coincidence, in one order of the two.
#
# The generation is what the release holds, fingerprinted by content: one
# "name<TAB>digest" line per asset, sorted, "" for a release with no assets.
# seed_working_db reads it before its first download, and publish() refuses when
# the live release no longer matches it. The manifest alone would not do: it is
# uploaded last, so a publish that died part way (the 502 of 2026-08-20) changes
# assets under an unchanged manifest.
#
# No soft fallback when io cannot answer. A publisher that cannot say what the
# release holds cannot say whether it is about to overwrite someone else.
.release_generation <- function(io) {
  if (!is.function(io$generation))
    stop("io has no generation(): without the release's asset digests there is no way to tell ",
         "whether another publisher replaced them since this build was seeded", call. = FALSE)
  g <- io$generation()
  if (!is.character(g) || length(g) != 1L || is.na(g))
    stop("the release generation did not come back as one string; refusing to go on without it",
         call. = FALSE)
  g
}

# name -> digest for every asset a generation lists.
.generation_assets <- function(generation) {
  if (!nzchar(generation)) return(stats::setNames(character(0), character(0)))
  lines <- strsplit(generation, "\n", fixed = TRUE)[[1]]
  stats::setNames(sub("^[^\t]*\t", "", lines), sub("\t.*$", "", lines))
}

# Asset names added, removed, or holding different bytes between two generations.
.moved_assets <- function(base, now) {
  was <- .generation_assets(base)
  is <- .generation_assets(now)
  nms <- sort(union(names(was), names(is)))
  nms[is.na(was[nms]) | is.na(is[nms]) | was[nms] != is[nms]]
}

#' The condition publish() raises when the release moved after this build was
#' seeded. Its own class, so a merge can seed again on exactly this and on
#' nothing else, and never the "lost ground" wording: the build is stale, and
#' comparing it with what is live says nothing about whether anything was lost.
publish_conflict <- function(stage, base, now) {
  moved <- .moved_assets(base, now)
  structure(class = c("vcs_publish_conflict", "error", "condition"), list(
    message = sprintf(paste0(
      "publish refused %s: another publisher replaced assets on the release after this build ",
      "was seeded (%s). Nothing was uploaded. The build is stale, not short, so it was not ",
      "compared against what is live; seed again from the release as it is now and rebuild."),
      stage, if (length(moved)) paste(moved, collapse = ", ") else "the asset listing changed"),
    call = NULL, moved = moved))
}

.assert_release_unmoved <- function(io, base, stage) {
  now <- .release_generation(io)
  if (!identical(now, base)) stop(publish_conflict(stage, base, now))
  invisible(now)
}

# Runs pull(), a download from the release this build was seeded from. gh release
# upload --clobber deletes an asset before it uploads the new one, so a publisher
# pulling while another is part way through its uploads can find an asset missing.
# That failure says nothing about accumulated history; the release moved, and it
# is raised as the conflict it is, so a merge seeds again instead of going red on
# "could not be downloaded". When the release has not moved, or cannot be read to
# tell, the pull's own error stands.
.pull_or_conflict <- function(io, base, stage, pull) {
  withCallingHandlers(pull(), error = function(e) {
    if (inherits(e, "vcs_publish_conflict")) return()
    now <- tryCatch(.release_generation(io), error = function(e2) base)
    if (!identical(now, base)) stop(publish_conflict(stage, base, now))
  })
}

# Blocks until the release generation has read the same `quiet` times in a row,
# `poll` seconds apart, or `limit` polls have gone by. A conflict is often seen
# while the other publisher is still uploading (its first assets are up and its
# summary and manifest are not), and a seed taken then is refused again after a
# second full rebuild. One asset's upload can show no change in the listing while
# it is in flight, so the quiet period has to outlast the upload of the largest
# asset, the recent shard of about 100 MB. If the release is still changing at
# the limit, the merge seeds anyway and the checks in publish() decide.
.await_release_settled <- function(io, poll = PUBLISH_SETTLE_POLL_S,
                                   quiet = PUBLISH_SETTLE_QUIET_READS,
                                   limit = PUBLISH_SETTLE_MAX_READS) {
  sleep <- if (is.function(io$sleep)) io$sleep else Sys.sleep
  last <- .release_generation(io)
  same <- 0L
  for (i in seq_len(limit)) {
    sleep(poll)
    now <- .release_generation(io)
    if (identical(now, last)) {
      same <- same + 1L
      if (same >= quiet) return(invisible(TRUE))
    } else {
      last <- now
      same <- 0L
    }
  }
  message(sprintf("release 'current' was still changing after %d reads %gs apart; seeding again anyway",
                  limit + 1L, poll))
  invisible(FALSE)
}

#' Run fn, and once more from the top if it was refused as a conflict.
#'
#' Only for a caller whose fn seeds its working database again and rebuilds from
#' inputs already on local disk, which the three merges do: the shards are
#' downloaded artifacts, seed_working_db unlinks the working database first, and
#' the fold, the reducer and the INSERT OR IGNOREs give the same result run twice.
#' run_update is not one: its gauges were collected in memory over an hour and a
#' half, and a second pass would be a second collection. Any other error passes
#' straight through on the first attempt, and the last conflict is the error the
#' run fails with. Before running fn again it waits for the release read through
#' io to stop changing (.await_release_settled), so the second seed is not taken
#' from a publish that is still going up.
retry_on_publish_conflict <- function(io, fn, attempts = 2L, poll = PUBLISH_SETTLE_POLL_S,
                                      quiet = PUBLISH_SETTLE_QUIET_READS,
                                      limit = PUBLISH_SETTLE_MAX_READS) {
  for (i in seq_len(attempts)) {
    conflict <- NULL
    value <- tryCatch(fn(), vcs_publish_conflict = function(e) { conflict <<- e; NULL })
    if (is.null(conflict)) return(invisible(value))
    if (i < attempts) {
      message(conditionMessage(conflict),
              sprintf(paste0("\nWaiting for the release to stop changing, then seeding again ",
                             "and rebuilding (attempt %d of %d)."), i + 1L, attempts))
      .await_release_settled(io, poll = poll, quiet = quiet, limit = limit)
    }
  }
  stop(conflict)
}

# After the last upload: the release must now be exactly what it was at seed time,
# with every asset this run uploaded holding the bytes it sent. The checks before
# uploading cannot close the minute or two the uploads themselves take, so this
# can only detect a mixture of two builds, not prevent one, and it says which
# assets to look at. Read again after short waits before concluding, so a listing
# served a moment behind the upload does not fail a run that published correctly.
# A read that fails is treated the same way: by then the data is out, and a red
# run skips the release notes and the year-tag mirror and, for the daily update,
# sends the catch-up round to collect and publish everything again. Only when the
# last read also fails does the run stop, saying the uploads went through.
.confirm_publish_landed <- function(io, base, uploaded, waits = PUBLISH_CONFIRM_WAITS_S) {
  sleep <- if (is.function(io$sleep)) io$sleep else Sys.sleep
  uploaded <- unique(uploaded)
  sent <- stats::setNames(paste0("sha256:", vapply(uploaded, file_sha256, character(1))),
                          basename(uploaded))
  was <- .generation_assets(base)
  problems <- function() {
    now <- .generation_assets(.release_generation(io))
    mine <- names(sent)
    replaced <- mine[is.na(now[mine]) | now[mine] != sent]
    others <- setdiff(union(names(was), names(now)), mine)
    moved <- others[is.na(was[others]) | is.na(now[others]) | was[others] != now[others]]
    c(sprintf("%s does not hold the file this run uploaded", replaced),
      sprintf("%s changed although this run did not upload it", moved))
  }
  look <- function() tryCatch(problems(), error = function(e) e)
  found <- look()
  for (w in waits) {
    if (is.character(found) && !length(found)) break
    sleep(w)
    found <- look()
  }
  if (inherits(found, "error")) {
    stop(sprintf(paste0(
      "this run's uploads went through, but the release could not be read back to confirm that ",
      "no other publisher interleaved with them: %s"), conditionMessage(found)), call. = FALSE)
  }
  if (length(found)) {
    stop(sprintf(paste0(
      "publish interleaved with another publisher: this run's uploads went through, but the ",
      "release is not what it was seeded from plus what this run sent:\n  %s\n",
      "The release may now hold parts of two builds.%s"),
      paste(found, collapse = "\n  "),
      if ("vcs-signals-summary-prev.db" %in% names(sent))
        " vcs-signals-summary-prev.db holds the summary this run replaced." else ""),
      call. = FALSE)
  }
  invisible(NULL)
}

#' base_generation is the release generation the working database was seeded
#' from (attr(seed_working_db(...), "generation")). It has no default on purpose:
#' a publish that does not know what it was built from cannot know it is about to
#' overwrite a newer release.
publish <- function(io, con, out_dir, tag, source_kind, force_full = FALSE, touched_years = NULL,
                    purged_metrics = character(0), dictionary_csv = DICTIONARY_PATH,
                    base_generation = stop("publish() needs base_generation, the release ",
                                           "generation its working database was seeded from")) {
  if (!is.character(base_generation) || length(base_generation) != 1L || is.na(base_generation))
    stop("publish() needs base_generation as one string, the release generation its working ",
         "database was seeded from", call. = FALSE)
  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
  t0 <- Sys.time()
  step <- function(msg) cat(sprintf("publish: %s (%.1f min)\n", msg,
                                    as.numeric(difftime(Sys.time(), t0, units = "mins"))))

  # Pulled on every path, including force_full. The old exemption assumed a full
  # rebuild had nothing to protect, which is true of a fresh release and false of
  # the one case that actually sets it: update.yml exposes FORCE_FULL_REBUILD
  # against the live release, where the working database holds only the
  # RECENT_WINDOW tail. Exporting every year from that tail rewrote each year
  # shard with a fragment of itself and uploaded it with --clobber, and the
  # per-year archive tags were mirrored from the same run, so no copy survived.
  #
  # This pull is also the regression gate's switch: the gate compares against the
  # summary it fetches. It used to sit inside tryCatch(..., error = character(0)),
  # so a download that failed read as "nothing has ever been published": no
  # summary, no gate, and every shard counted as changed and uploaded over the top.
  # The generation already tells a release with no assets from a pull that failed,
  # so the one pull skipped is the one with nothing to fetch, and any other failure
  # stops the publish. A failure while the release is being replaced underneath is
  # reported as the conflict it is, so a merge seeds again instead of failing.
  pulled <- if (!nzchar(base_generation)) character(0) else
    .pull_or_conflict(io, base_generation, "while pulling the published state",
                      function() protect_history_pull(io, out_dir))

  # Before the gate reads anything. If the release moved after this build was
  # seeded, the build is stale, and comparing it with the newer release would
  # either refuse it as "lost ground" (09-13) or, in the other order, find nothing
  # to object to and publish last week's values over this week's (08-30, 09-06).
  .assert_release_unmoved(io, base_generation, "after pulling the published state")

  # The summary pull inside protect_history_pull is best effort, from when the
  # summary held nothing that could not be rebuilt. It is now the gate's baseline
  # and the only published copy of the onset history, and a summary the release
  # lists but this run could not fetch switched the gate off exactly as above.
  if ("vcs-signals-summary.db" %in% names(.generation_assets(base_generation)) &&
      !("vcs-signals-summary.db" %in% pulled))
    stop("release 'current' lists vcs-signals-summary.db but it could not be downloaded; ",
         "the regression gate would have nothing to compare against, so nothing is published",
         call. = FALSE)

  step(sprintf("pulled %d published assets", length(pulled)))
  prev_names <- setdiff(pulled, "manifest.json")
  prev_hashes <- stats::setNames(
    vapply(prev_names, function(nm) shard_hash(file.path(out_dir, nm)), character(1)),
    prev_names)

  # protect_history_pull downloads the published shards into out_dir, and the
  # export below writes over the summary in place. Copy it aside first so the
  # outgoing build can be compared against what is currently live.
  prev_summary_path <- NULL
  pulled_summary <- file.path(out_dir, "vcs-signals-summary.db")
  if ("vcs-signals-summary.db" %in% prev_names && file.exists(pulled_summary)) {
    prev_summary_path <- file.path(out_dir, "_prev-summary.db")
    file.copy(pulled_summary, prev_summary_path, overwrite = TRUE)
  }

  all_years <- DBI::dbGetQuery(con, "SELECT DISTINCT substr(date, 1, 4) AS yr FROM signals_series WHERE date IS NOT NULL ORDER BY yr")$yr
  years <- as.integer(if (isTRUE(force_full) || is.null(touched_years)) all_years else touched_years)

  # Fold what is already published back into the working database before any
  # year is re-exported. backfill.R has done this for its own path since the
  # truncation was first understood; doing it here means no caller can skip it.
  # INSERT OR IGNORE dedupes on the (repo_id, date, metric) primary key, so the
  # recent-window overlap costs nothing and the working rows win.
  for (ys in list.files(out_dir, pattern = "^vcs-signals-[0-9]{4}\\.db$", full.names = TRUE)) {
    ycon <- tryCatch(DBI::dbConnect(RSQLite::SQLite(), ys), error = function(e) NULL)
    if (is.null(ycon)) next
    yrows <- tryCatch(
      if (DBI::dbExistsTable(ycon, "signals_series")) DBI::dbReadTable(ycon, "signals_series") else NULL,
      error = function(e) NULL)
    DBI::dbDisconnect(ycon)
    # A metric the caller deliberately purged must not be resurrected by the
    # fold. Retiring a mis-named metric is the one case where the published
    # history is meant to lose rows, and it is the caller who knows that.
    if (!is.null(yrows) && nrow(yrows) > 0 && length(purged_metrics) > 0)
      yrows <- yrows[!(yrows$metric %in% purged_metrics), , drop = FALSE]
    if (!is.null(yrows) && nrow(yrows) > 0)
      DBI::dbExecute(con,
        "INSERT OR IGNORE INTO signals_series (repo_id, date, metric, value) VALUES (?,?,?,?)",
        params = list(yrows$repo_id, yrows$date, yrows$metric, yrows$value))
  }

  step("folded the published years into the working database")
  # Recomputed after the fold: a year that exists only in the published history
  # must be re-exported complete rather than dropped.
  all_years <- DBI::dbGetQuery(con, "SELECT DISTINCT substr(date, 1, 4) AS yr FROM signals_series WHERE date IS NOT NULL ORDER BY yr")$yr
  years <- as.integer(if (isTRUE(force_full) || is.null(touched_years)) all_years else touched_years)

  shard_names <- character(0)
  for (yr in years) {
    shard <- sprintf("vcs-signals-%04d.db", yr)
    export_series_shard(file.path(out_dir, shard), extract_year_rows(con, yr))
    shard_names <- c(shard_names, shard)
  }

  today <- Sys.Date()
  recent_shard <- "vcs-signals-recent.db"
  recent_path <- file.path(out_dir, recent_shard)
  recent_rows <- extract_recent_rows(con, today, RECENT_WINDOW)
  export_series_shard(recent_path, recent_rows)
  # Before the embed, so the recent shard the next run seeds from says so.
  .mark_links_published(con, format(today))
  .mark_name_history_published(con, format(today))
  .mark_gitlab_license_published(con, format(today))
  .embed_recent_tables(con, recent_path)
  shard_names <- c(shard_names, recent_shard)

  step(sprintf("exported %d series shards", length(shard_names)))
  summary_df <- if (DBI::dbExistsTable(con, "vcs_signals_summary")) DBI::dbReadTable(con, "vcs_signals_summary") else data.frame()
  repos_df   <- if (DBI::dbExistsTable(con, "repos")) DBI::dbReadTable(con, "repos") else data.frame()
  rp_df      <- if (DBI::dbExistsTable(con, "repo_packages")) DBI::dbReadTable(con, "repo_packages") else data.frame()
  ai_df      <- if (DBI::dbExistsTable(con, "vcs_ai_signals")) DBI::dbReadTable(con, "vcs_ai_signals") else data.frame()
  dev_df     <- if (DBI::dbExistsTable(con, "vcs_dev_tooling")) DBI::dbReadTable(con, "vcs_dev_tooling") else data.frame()

  # Read by name from a single declared list, so adding a table to the pipeline
  # does not also require remembering to add it here. Three tables shipped empty
  # because this step took one explicit argument per table and nobody added
  # theirs.
  extra_df <- stats::setNames(lapply(SUMMARY_EXTRA_TABLES, function(nm)
    if (DBI::dbExistsTable(con, nm)) DBI::dbReadTable(con, nm) else NULL),
    SUMMARY_EXTRA_TABLES)

  summary_shard <- "vcs-signals-summary.db"
  summary_path <- file.path(out_dir, summary_shard)
  published_rows <- published_dictionary(prev_summary_path)
  dictionary <- dictionary_to_publish(dictionary_csv, published_rows)
  export_summary <- function(path, dictionary)
    export_summary_shard(path, summary_df, repos_df, rp_df, ai_df, dev_df,
                         extra = extra_df, dictionary = dictionary)
  export_summary(summary_path, dictionary)

  # The previous build, when protect_history_pull fetched one, is still on disk
  # under its own name only until export_summary_shard overwrites it, so the
  # comparison happens here against the copy kept aside.
  if (!is.null(prev_summary_path) && file.exists(prev_summary_path)) {
    regressions <- summary_regressions(prev_summary_path, summary_path)
    if (length(regressions) > 0 && !identical(Sys.getenv("VCS_ALLOW_REGRESSION"), "1")) {
      stop(sprintf(paste0("publish refused: the outgoing summary lost ground against the ",
                          "published one:\n  %s\nThe published asset is uploaded with --clobber ",
                          "and there is no prior copy to fall back to. Set VCS_ALLOW_REGRESSION=1 ",
                          "to publish anyway."),
                   paste(regressions, collapse = "\n  ")), call. = FALSE)
    }
  }
  shard_names <- c(shard_names, summary_shard)
  step("exported the summary and passed the regression gate")

  # Integrity/completeness core for the PRIMARY published db a downstream
  # merge consumes (vcs-signals-summary.db). export_summary_shard() above has
  # already VACUUMed and closed its connection, so the file is finalized;
  # summary_integrity_core() enumerates its tables/counts, disconnects, and
  # only then hashes the raw bytes. complete = TRUE (not derived): the summary
  # shard is unconditionally a full, non-partial rebuild every run - publish()
  # reads the working DB's complete vcs_signals_summary/repos/repo_packages
  # tables (update.R rebuilds vcs_signals_summary with a DELETE + full rewrite;
  # backfill/weekly merge from the complete working history) - so there is no
  # partial/bootstrap/remaining state to derive from. Freshness is tracked
  # separately by the manifest's generated_at plus the db_sha256 fingerprint.
  summary_core <- summary_integrity_core(summary_path, complete = TRUE)

  curr_hashes <- stats::setNames(
    vapply(shard_names, function(nm) shard_hash(file.path(out_dir, nm)), character(1)),
    shard_names)

  changed <- if (isTRUE(force_full)) shard_names else changed_shards(prev_hashes, curr_hashes)

  # One generation of rollback for the summary, kept before the live asset is
  # clobbered. The regression gate above stops a build that visibly lost ground;
  # this is for the one that gets past it, because gh release upload --clobber
  # leaves no other copy of the accumulated onset history.
  #
  # Deliberately one generation, not a rotation: the pipeline publishes daily, so
  # this covers "the last publish broke it", which is the case someone actually
  # notices. A bad build that survives unnoticed for several days will have
  # overwritten this too, and a rotation would only move that boundary rather
  # than remove it. The manifest records which build this is a copy of so a
  # reader can tell what they would be rolling back to.
  #
  # A summary in which only the descriptions changed holds the published data, so
  # it must not take the place of the older data in that copy. Exported with the
  # published descriptions, such a summary is the published file byte for byte.
  only_text <- summary_shard %in% changed && !identical(as.list(dictionary), as.list(published_rows)) &&
    tryCatch({
      as_published <- tempfile(fileext = ".db")
      on.exit(unlink(as_published), add = TRUE)
      export_summary(as_published, published_rows)
      identical(shard_hash(as_published), unname(prev_hashes[summary_shard]))
    }, error = function(e) FALSE)

  # Checked again immediately before the first upload: the export, the hashing and
  # the gate above take minutes on the real tables, and a publish that lands in
  # that time is as much a conflict as one that landed before the pull.
  .assert_release_unmoved(io, base_generation, "before uploading")
  uploaded <- character(0)
  upload <- function(path) {
    io$upload(path)
    uploaded <<- c(uploaded, path)
  }

  prev_asset <- NULL
  if (!is.null(prev_summary_path) && file.exists(prev_summary_path) &&
      "vcs-signals-summary.db" %in% changed && !only_text) {
    prev_asset <- file.path(out_dir, "vcs-signals-summary-prev.db")
    if (file.copy(prev_summary_path, prev_asset, overwrite = TRUE)) {
      upload(prev_asset)
    } else {
      prev_asset <- NULL
      warning("could not stage the previous summary; publishing without a rollback copy")
    }
  }

  for (nm in changed) upload(file.path(out_dir, nm))
  step(sprintf("uploaded %d changed assets", length(uploaded)))

  # I6: the manifest's years list is a UNION of the prior manifest's years
  # (read back here, before it is overwritten below) with the years touched
  # this run, so the manifest stays a complete index of every published year
  # shard rather than shrinking to just this run's touched year(s) - matters
  # most for a heartbeat run, whose own `years` is empty. No prior manifest
  # (first-ever run) just means this run's years stand alone.
  manifest_path <- file.path(out_dir, "manifest.json")
  prior_years <- integer(0)
  if (file.exists(manifest_path)) {
    prior_manifest <- tryCatch(jsonlite::fromJSON(manifest_path, simplifyVector = FALSE),
                               error = function(e) NULL)
    prior_years <- tryCatch(as.integer(unlist(prior_manifest$summary$years)), error = function(e) integer(0))
    prior_years <- prior_years[!is.na(prior_years)]
  }

  data_through <- if (nrow(recent_rows) > 0) max(recent_rows$date) else NULL
  summary_block <- list(
    source_kind  = source_kind,
    last_checked = format(today),
    data_through = data_through,
    years        = as.list(sort(unique(c(prior_years, years)))),
    packages     = nrow(summary_df),
    repos        = nrow(repos_df))

  # What the rollback copy actually is, so a reader can tell whether it predates
  # the damage they are recovering from. Absent when no copy was kept.
  if (!is.null(prev_asset) && file.exists(prev_asset)) {
    summary_block$previous_summary <- list(
      asset  = "vcs-signals-summary-prev.db",
      sha256 = file_sha256(prev_asset),
      bytes  = file.size(prev_asset))
  }
  write_manifest(manifest_path, changed, tag, summary_block, core = summary_core)
  upload(manifest_path)
  .confirm_publish_landed(io, base_generation, uploaded)

  writeLines(build_release_notes(summary_block, changed, tag),
             file.path(out_dir, "release_notes.md"))

  invisible(list(changed_shards = changed, shards = shard_names))
}
