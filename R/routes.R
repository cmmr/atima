#______________________________________________________________________________
#' The route table: every request atima answers, in one place.
#'
#' See `route()` for the meaning of each field. API routes are POSTs under
#' `/api/<area>/<action>`; their arguments arrive as a JSON object, or as a
#' multipart form when a file is uploaded. `viewer` and `editor` refer to the
#' project that is open in the caller's session. `account = TRUE` means the
#' caller must be signed in, and `rule` names a check on the arguments; the
#' permission model as a whole is described in `R/access.R`. An `admin` route
#' is for administrators, whatever project they have open.
#'
#' The lane is `compute` for anything that may read a BIOM file or call
#' mieco, and `fast` for work that only touches the database. A `compute`
#' handler hands that work to a worker process as a `job()`. Routes marked
#' `supersede = TRUE` are those where only a session's latest request
#' matters: a new one cancels the one before it.
#'
#' @return A list of `route` objects, in matching order.
#' @noRd
route_table <- function () {

  # Arguments that DataTables sends with every server-side page request.
  dt_args <- list(
    columns = arg_json(optional = TRUE),
    draw    = arg_int(min = 0L, default = 1L),
    start   = arg_int(min = 0L, default = 0L),
    length  = arg_int(min = 1L, max = 1000L, default = 10L),
    search  = arg_json(optional = TRUE),
    order   = arg_json(optional = TRUE) )

  list(

    #__________________________________________________________________________
    # Sessions

    # `referrer` is the page that sent the browser here, if another site
    # did. It is only looked at by usage monitoring, on a shared server.
    route("POST /api/session/init", "api_init_session", "public", "compute", usage = "visit", args = list(
      access_key = arg_string(max = 40L, optional = TRUE),
      referrer   = arg_string(max = 2000L, optional = TRUE),
      resume     = arg_string(max = 64L, optional = TRUE) )),

    route("POST /api/session/heartbeat", "api_heartbeat", "session", "fast"),

    route("POST /api/session/abort", "api_abort", "session", "fast"),


    #__________________________________________________________________________
    # Is the server able to work? For whatever watches over it: a container's
    # health check, a load balancer, a monitor. Those send a GET, so this is
    # the one API route that is not a POST. It starts no session and sets no
    # cookie (`R/health.R`).

    route("GET /api/health", "api_health", "public", "fast"),


    #__________________________________________________________________________
    # Accounts (`R/accounts.R`). These only exist when the server has them.
    # Passwords are checked by a worker; `arg_secret()` keeps them, and the
    # tokens of the links sent by email, out of logs and errors. The routes
    # need the caller's tab session, which a guest has too and another web
    # site cannot use, so nobody can be signed in from elsewhere.

    route("POST /api/account/sign_in", "api_sign_in", "session", "compute", modes = "accounts", args = list(
      email    = arg_email(),
      password = arg_secret(min = 1L, max = 200L) )),

    route("POST /api/account/register", "api_account_register", "session", "compute", modes = "accounts", args = list(
      email       = arg_email(),
      full_name   = arg_string(max = 100L),
      affiliation = arg_string(max = 100L),
      password    = arg_secret(min = 1L, max = 200L) )),

    route("POST /api/account/forgot", "api_account_forgot", "session", "fast", modes = "accounts", args = list(
      email = arg_email() )),

    # The links sent by email: what one is for, and using it.
    route("POST /api/account/link", "api_account_link", "session", "fast", modes = "accounts", args = list(
      token = arg_secret(min = 1L, max = 100L) )),

    route("POST /api/account/verify", "api_account_verify", "session", "compute", modes = "accounts", args = list(
      token    = arg_secret(min = 1L, max = 100L),
      password = arg_secret(min = 1L, max = 200L) )),

    route("POST /api/account/verify_email", "api_account_verify_email", "session", "fast", modes = "accounts", args = list(
      token = arg_secret(min = 1L, max = 100L) )),

    route("POST /api/account/reset", "api_account_reset", "session", "compute", modes = "accounts", args = list(
      token    = arg_secret(min = 1L, max = 100L),
      password = arg_secret(min = 1L, max = 200L) )),

    # The signed-in person's own account.
    route("POST /api/account/update", "api_account_update", "session", "fast", account = TRUE, modes = "accounts", args = list(
      full_name   = arg_string(max = 100L),
      affiliation = arg_string(max = 100L) )),

    route("POST /api/account/password", "api_account_password", "session", "compute", account = TRUE, modes = "accounts", args = list(
      password     = arg_secret(min = 1L, max = 200L),
      new_password = arg_secret(min = 1L, max = 200L) )),

    route("POST /api/account/email", "api_account_email", "session", "compute", account = TRUE, modes = "accounts", args = list(
      email    = arg_email(),
      password = arg_secret(min = 1L, max = 200L) )),

    route("POST /api/account/sign_out", "api_sign_out", "session", "fast", modes = "accounts"),

    route("POST /api/account/details", "api_account_details", "session", "fast", account = TRUE, modes = "accounts"),


    #__________________________________________________________________________
    # The open project

    route("POST /api/project/upload", "api_upload_biom", "session", "compute", usage = "upload", args = list(
      biom_file = arg_file() )),

    # With `check`, the file is read and what it would change is said, but
    # nothing is changed (the browser asks before samples or columns go).
    route("POST /api/project/upload_component", "api_upload_component", "viewer", "compute", usage = "upload", args = list(
      component      = arg_choice(c("metadata", "taxonomy", "tree")),
      component_file = arg_file(),
      check          = arg_bool(default = FALSE) )),

    # The project's tree, drawn by mieco's plot_tree() in one of its layouts.
    # What the analysis pages offer, for the search box (`R/search.R`).
    route("POST /api/search/index", "api_search_index", "session", "compute"),

    # The pages, plots, tests, methods and metrics the caller starred, in
    # every project (`R/stars.R`).
    route("POST /api/stars/list", "api_stars_list", "session", "fast"),
    # A person's preferences (`R/prefs.R`).
    route("POST /api/prefs/set", "api_prefs_set", "session", "fast", args = list(
      key   = arg_string(min = 1L, max = 40L),
      value = arg_json(optional = TRUE) )),

    route("POST /api/stars/set", "api_stars_set", "session", "fast", args = list(
      on   = arg_bool(),
      page = arg_string(max = 60L, pattern = "^[a-z0-9-]+$", optional = TRUE),
      plot = arg_string(max = 80L, pattern = "^[A-Za-z0-9_.]+/[A-Za-z0-9_.]+$", optional = TRUE),
      area = arg_string(max = 40L, pattern = "^[a-z_]+$", optional = TRUE),
      param  = arg_string(max = 60L, pattern = "^[A-Za-z0-9_.]+$", optional = TRUE),
      choice = arg_string(max = 80L, pattern = "^[A-Za-z0-9_.+-]+$", optional = TRUE) )),

    route("POST /api/project/tree_plot", "api_tree_plot", "viewer", "compute", args = list(
      type   = arg_string(max = 40L, pattern = "^[a-z]+$", optional = TRUE),
      labels = arg_choice(c("auto", "all", "none"), default = "auto") )),

    # The project's state: its data type, the roles of its columns and the
    # preparation every page starts from (`R/project-state.R`). Like the
    # data, it is kept in the working copy until the project is saved.
    route("POST /api/project/state", "api_project_state", "viewer", "compute", usage = "manage", args = list(
      state = arg_state() )),

    # How many samples the preparation dialog's choices keep, and their
    # read totals, for it to say how many a depth keeps.
    # What the values of the table look like (Settings > Counts).
    route("POST /api/project/counts", "api_project_counts", "viewer", "compute"),

    route("POST /api/project/depths", "api_project_depths", "viewer", "compute", args = list(
      samples = arg_prep_samples(optional = TRUE, default = list()) )),

    # The working copy's title and description (Settings > Description).
    route("POST /api/project/details", "api_project_details", "editor", "compute", args = list(
      title       = arg_string(min = 3L, max = 100L, optional = TRUE),
      description = arg_html(max = 5000L, optional = TRUE) )),

    route("POST /api/project/save", "api_save", "editor", "compute", usage = "save", args = list(
      title       = arg_string(min = 3L, max = 100L),
      description = arg_html(max = 5000L) )),

    route("POST /api/project/save_as", "api_save_as", "viewer", "compute", usage = "save", args = list(
      title       = arg_string(min = 3L, max = 100L),
      description = arg_html(max = 5000L) )),

    route("POST /api/project/new_key", "api_new_key", "editor", "fast", usage = "share"),

    route("POST /api/project/publish", "api_publish", "editor", "compute", usage = "publish", account = TRUE, args = list(
      is_public     = arg_bool(),
      public_key    = arg_string(min = 4L, max = 20L, pattern = public_key_pattern, optional = TRUE),
      collection_id = arg_int(min = 1L, optional = TRUE) )),

    # `source`: the saved project, or the caller's working copy (the
    # metadata, taxonomy and tree as the browser shows them).
    route("POST /api/project/export", "api_export", "viewer", "compute", usage = "export", args = list(
      what   = arg_choice(export_whats),
      format = arg_choice(c("json", "hdf5", "tab"), default = "json"),
      source = arg_choice(c("saved", "copy"), default = "saved") )),


    #__________________________________________________________________________
    # The project tree. These act on whichever node is named, so the `tree`
    # rule checks that each node belongs to the caller; `tree_edit` also
    # asks for editing rights on a project node.

    route("POST /api/tree/select", "api_tree_select", "session", "compute", usage = "open", rule = "tree", args = list(
      node_id = arg_node("PG") )),

    route("POST /api/tree/create", "api_tree_create", "session", "fast", usage = "manage", rule = "tree", args = list(
      node_id = arg_node("CP", root = TRUE) )),

    route("POST /api/tree/rename", "api_tree_rename", "session", "fast", usage = "manage", rule = "tree_edit", args = list(
      node_id = arg_node("CP"),
      text    = arg_string(min = 3L, max = 100L) )),

    route("POST /api/tree/leave", "api_tree_leave", "session", "fast", usage = "manage", rule = "tree", args = list(
      node_id = arg_node("P") )),

    route("POST /api/tree/delete", "api_tree_delete", "session", "fast", usage = "manage", rule = "tree_edit", args = list(
      node_id = arg_node("CP") )),

    # A deleted project is kept for `trash_days`; until then its editors
    # can list and restore it.
    route("POST /api/tree/deleted", "api_tree_deleted", "session", "fast"),

    route("POST /api/tree/restore", "api_tree_restore", "session", "fast", usage = "manage", rule = "tree_restore", args = list(
      node_id = arg_node("P") )),

    route("POST /api/tree/move", "api_tree_move", "session", "fast", usage = "manage", rule = "tree", args = list(
      node_id        = arg_node("CP"),
      parent_node_id = arg_node("C", root = TRUE) )),


    #__________________________________________________________________________
    # The public tree: the collections (folders) that public projects are
    # listed under, which belong to nobody. Administrators arrange it. The
    # `public_tree` rule checks that each node named is a public collection
    # or a public project, so nothing of a user's own tree can be reached
    # through these routes; and the routes above never reach a public
    # collection, because it is nobody's.

    route("POST /api/public/create", "api_public_create", "admin", "fast", rule = "public_tree", args = list(
      parent_node_id = arg_node("C", root = TRUE),
      text           = arg_string(min = 3L, max = 100L) )),

    route("POST /api/public/rename", "api_public_rename", "admin", "fast", rule = "public_tree", args = list(
      node_id = arg_node("C"),
      text    = arg_string(min = 3L, max = 100L) )),

    route("POST /api/public/delete", "api_public_delete", "admin", "fast", rule = "public_tree", args = list(
      node_id = arg_node("C") )),

    route("POST /api/public/move", "api_public_move", "admin", "fast", rule = "public_tree", args = list(
      node_id        = arg_node("CG"),
      parent_node_id = arg_node("C", root = TRUE) )),


    #__________________________________________________________________________
    # Sharing the open project with other users. Only for people who are
    # signed in, so not at all when the server has no accounts. The `grant`
    # rule decides whose access the caller may change, and how.

    route("POST /api/sharing/user_search", "api_sharing_user_search", "session", "fast", account = TRUE, modes = "accounts", args = list(
      query = arg_string(min = 1L, max = 99L, pattern = "^[A-Za-z0-9@_ .,\\-]+$") )),

    route("POST /api/sharing/editors", "api_get_editors", "viewer", "fast", account = TRUE, modes = "accounts"),

    route("POST /api/sharing/list", "api_sharing_with", "viewer", "fast", account = TRUE, modes = "accounts"),

    route("POST /api/sharing/update", "api_update_permissions", "viewer", "fast", usage = "share", account = TRUE, modes = "accounts", rule = "grant", args = list(
      user_id     = arg_int(min = 1L),
      permissions = arg_choice(c("none", "view", "edit", "any")) )),


    #__________________________________________________________________________
    # Importing projects from an older atima (`R/legacy.R`). For people with
    # an account: what is imported lands in their project tree. The old
    # email address and password are checked by a worker against a file
    # the administrator registered; `arg_secret()` keeps the password out
    # of logs and errors.

    route("POST /api/legacy/sources", "api_legacy_sources", "session", "fast", account = TRUE),

    # Once per sign-in: does the signed-in person's own email address have
    # projects there that did not come over by themselves? It takes no
    # address, and no password.
    route("POST /api/legacy/offer", "api_legacy_offer", "session", "fast", account = TRUE),

    route("POST /api/legacy/list", "api_legacy_list", "session", "compute", account = TRUE, args = list(
      source   = arg_string(min = 1L, max = 40L, pattern = "^[a-z0-9]+$"),
      email    = arg_string(min = 3L, max = 255L),
      password = arg_secret(min = 1L, max = 200L) )),

    # An import runs in the background: `start` hands the server a list
    # of projects and returns, `status` says how far it has come.
    route("POST /api/legacy/start", "api_legacy_start", "session", "compute", usage = "import", account = TRUE, args = list(
      source   = arg_string(min = 1L, max = 40L, pattern = "^[a-z0-9]+$"),
      email    = arg_string(min = 3L, max = 255L),
      password = arg_secret(min = 1L, max = 200L),
      projects = arg_strings(pattern = "^[0-9]{1,20}$", max_n = 2000L) )),

    route("POST /api/legacy/status", "api_legacy_status", "session", "fast", account = TRUE, args = list(
      tree = arg_bool(default = FALSE) )),

    route("POST /api/legacy/cancel", "api_legacy_cancel", "session", "fast", account = TRUE),


    #__________________________________________________________________________
    # Metadata and taxonomy of the open project

    route("POST /api/metadata/table", "api_metadata_dt", "viewer", "compute", usage = "table", supersede = TRUE, args = dt_args),

    route("POST /api/metadata/thead", "api_metadata_thead", "viewer", "compute"),

    route("POST /api/metadata/change_class", "api_metadata_change_class", "viewer", "compute", usage = "manage", args = list(
      col_num = arg_int(min = 2L) )),

    route("POST /api/metadata/level_order", "api_metadata_level_order", "viewer", "compute", usage = "manage", args = list(
      field  = arg_string(min = 1L, max = 200L, trim = FALSE),
      levels = arg_strings(pattern = "^(?s).{0,500}$", max_n = 1000L) )),

    route("POST /api/metadata/colors", "api_metadata_colors", "viewer", "compute", usage = "manage", args = list(
      field  = arg_string(min = 1L, max = 200L, trim = FALSE),
      colors = arg_colors(optional = TRUE),
      reset  = arg_bool(default = FALSE),
      gradient = arg_string(max = 40L, pattern = "^[a-z0-9_]*$", optional = TRUE),
      symbols  = arg_symbols(optional = TRUE) )),

    route("POST /api/taxonomy/table", "api_taxonomy_dt", "viewer", "compute", usage = "table", supersede = TRUE, args = dt_args),

    route("POST /api/taxonomy/thead", "api_taxonomy_thead", "viewer", "compute"),


    #__________________________________________________________________________
    # Analysis pages (`R/pages.R`). The page registry and mieco's own
    # descriptions say what each page runs and what its arguments may be
    # (`R/schema.R`); a run's `request` is checked against them here, before
    # any worker is used.

    route("POST /api/schema", "api_schema", "public", "fast"),

    route("POST /api/page/schema", "api_page_schema", "viewer", "compute", args = list(
      page = arg_choice(built_pages()) )),

    # As the user changes the controls: which are in force and required,
    # which choices mieco rules out, and what the settings still need, for
    # the same request a run takes. In the main process, from the summary.
    route("POST /api/page/resolve", "api_page_resolve", "viewer", "compute", args = list(
      page    = arg_choice(built_pages()),
      request = arg_page_resolve("page") )),

    route("POST /api/page/run", "api_page_run", "viewer", "compute", usage = "plot", usage_fn = "page", supersede = TRUE, args = list(
      page          = arg_choice(built_pages()),
      request       = arg_page_request("page"),
      image         = arg_image(default = check_image(list())),
      workflow      = arg_string(min = 1L, max = 64L, pattern = "^[A-Za-z0-9_.-]+$", optional = TRUE),
      workflow_step = arg_int(min = 0L, max = 1000L, optional = TRUE) )),

    # Downloads from a page, made by a worker from the same request
    # (`R/page-downloads.R`).
    route("POST /api/page/download", "api_page_download", "viewer", "compute", usage = "download", usage_fn = "page", args = list(
      page    = arg_choice(built_pages()),
      request = arg_page_request("page"),
      image   = arg_image(default = check_image(list())),
      what    = arg_choice(download_kinds),
      table   = arg_int(min = 1L, max = 1000L, optional = TRUE) )),

    # The visit log and the Report of the open project's working copy
    # (`R/report.R`, `R/report-items.R`). Whoever can see the project can
    # read them and keep results in their own copy; Save copies them to the
    # project.
    route("POST /api/visits", "api_visits", "viewer", "fast"),
    route("POST /api/report/keep", "api_report_keep", "viewer", "fast", args = list(
      page          = arg_choice(built_pages()),
      request       = arg_page_request("page"),
      image         = arg_image(default = check_image(list())),
      visit_id      = arg_int(min = 1L, optional = TRUE),
      workflow      = arg_string(min = 1L, max = 64L, pattern = "^[A-Za-z0-9_.-]+$", optional = TRUE),
      workflow_step = arg_int(min = 0L, max = 1000L, optional = TRUE) )),
    route("POST /api/report/list", "api_report_list", "viewer", "fast"),
    route("POST /api/report/update", "api_report_update", "viewer", "fast", args = list(
      item_id = arg_int(min = 1L),
      caption = arg_string(max = 300L, optional = TRUE),
      note    = arg_string(max = 5000L, optional = TRUE) )),
    route("POST /api/report/remove", "api_report_remove", "viewer", "fast", args = list(
      item_id = arg_int(min = 1L) )),
    route("POST /api/report/order", "api_report_order", "viewer", "fast", args = list(
      item_ids = arg_json() )),
    route("POST /api/report/view", "api_report_view", "viewer", "compute", supersede = TRUE, args = list(
      tried = arg_bool(default = TRUE) )),
    route("POST /api/report/download", "api_report_download", "viewer", "compute", usage = "download", args = list(
      format = arg_choice(c("html", "zip", "docx")),
      tried  = arg_bool(default = TRUE) )),

    # Where the session's run stands while the browser waits for it: its
    # place in the queue, or that it is running.
    route("POST /api/page/status", "api_page_status", "session", "fast"),


    #__________________________________________________________________________
    # Guided Analysis (`R/workflows.R`): the shipped workflows, each checked
    # against the page registry when it is loaded. The list says what the
    # open project lacks for each; a workflow's questions confirm the roles
    # and ask about intent; starting it stores the answers (and the roles
    # they set, in the working copy); its steps are the Explore pages with
    # their settings worked out for the project. Where the user stands is
    # kept with the working copy, like the visit log. The settings of a
    # step come as the JSON text the page keeps, so that it is stored as it
    # was sent.

    route("POST /api/workflow/list", "api_workflow_list", "viewer", "compute"),

    route("POST /api/workflow/questions", "api_workflow_questions", "viewer", "compute", args = list(
      workflow = arg_choice(names(workflows())) )),

    route("POST /api/workflow/start", "api_workflow_start", "viewer", "compute", usage = "manage", args = list(
      workflow = arg_choice(names(workflows())),
      answers  = arg_json(optional = TRUE) )),

    route("POST /api/workflow/steps", "api_workflow_steps", "viewer", "compute", args = list(
      workflow = arg_choice(names(workflows())) )),

    route("POST /api/workflow/progress", "api_workflow_progress", "viewer", "fast", args = list(
      workflow = arg_choice(names(workflows())),
      step     = arg_int(min = 1L, max = 1000L),
      settings = arg_string(max = workflow_settings_max, trim = FALSE, optional = TRUE),
      of       = arg_int(min = 1L, max = 1000L, optional = TRUE),
      reset    = arg_bool(default = FALSE),
      finished = arg_bool(default = FALSE) )),

    route("POST /api/workflow/forget", "api_workflow_forget", "viewer", "fast", args = list(
      workflow = arg_choice(names(workflows())) )),


    #__________________________________________________________________________
    # The Model Context Protocol endpoint, through which AI apps use atima
    # as a set of tools (`R/mcp.R`). It takes JSON-RPC messages, so its
    # handler gets the request as it came. The route is `public` because
    # there is no cookie or tab session; who the caller is, and what each
    # tool needs, is decided per tool call (`tool_call()` in
    # `R/mcp-tools.R`). On a server with accounts the caller is the user of
    # the bearer token the request carries (`R/oauth.R`).

    route("POST /mcp", "mcp_post", "public", "compute", raw = TRUE, args = list(
      body    = arg_body(),
      headers = arg_headers() )),

    route("GET /mcp", "mcp_get", "public", "fast"),

    # An app ends its session (`R/mcp-session.R`).
    route("DELETE /mcp", "mcp_delete", "public", "fast", raw = TRUE, args = list(
      body    = arg_body(),
      headers = arg_headers() )),


    #__________________________________________________________________________
    # Signing in for AI apps (`R/oauth.R`): on a server with accounts, atima
    # is the OAuth authorization server that issues the tokens `/mcp` asks
    # for. The first three are documents apps read to find their way. The
    # two `/oauth` pages are for a person's browser; who that person is
    # comes from the auth cookie, which the handlers check themselves,
    # since a browser on these pages has no tab session. The token and
    # revocation endpoints are called by the apps and take no cookie:
    # what proves the caller is the code, PKCE verifier or token it sends.

    route("GET /.well-known/oauth-protected-resource", "oauth_protected_resource", "public", "fast", modes = "accounts"),

    route("GET /.well-known/oauth-protected-resource/mcp", "oauth_protected_resource", "public", "fast", modes = "accounts"),

    route("GET /.well-known/oauth-authorization-server", "oauth_server_metadata", "public", "fast", modes = "accounts"),

    route("GET /oauth/authorize", "oauth_authorize", "public", "fast", modes = "accounts", html = TRUE, strict = FALSE, args = list(
      response_type         = arg_string(max = 40L,   optional = TRUE),
      client_id             = arg_string(max = 300L,  optional = TRUE),
      redirect_uri          = arg_string(max = 500L,  optional = TRUE),
      code_challenge        = arg_string(max = 200L,  optional = TRUE),
      code_challenge_method = arg_string(max = 20L,   optional = TRUE),
      state                 = arg_string(max = 1000L, optional = TRUE, trim = FALSE),
      scope                 = arg_string(max = 200L,  optional = TRUE),
      resource              = arg_string(max = 500L,  optional = TRUE),
      request               = arg_string(max = 43L,   optional = TRUE, pattern = "^[A-Za-z0-9]{43}$") )),

    route("POST /oauth/approve", "oauth_approve", "public", "fast", modes = "accounts", html = TRUE, args = list(
      request  = arg_string(max = 43L, pattern = "^[A-Za-z0-9]{43}$"),
      csrf     = arg_secret(min = 43L, max = 43L),
      decision = arg_choice(c("connect", "cancel")),
      access   = arg_choice(c("read", "write"), default = "read") )),

    route("POST /oauth/token", "oauth_token", "public", "fast", modes = "accounts", strict = FALSE, args = list(
      grant_type    = arg_string(max = 40L,  optional = TRUE),
      client_id     = arg_string(max = 300L, optional = TRUE),
      code          = arg_secret(max = 200L, optional = TRUE),
      redirect_uri  = arg_string(max = 500L, optional = TRUE),
      code_verifier = arg_secret(max = 200L, optional = TRUE),
      refresh_token = arg_secret(max = 200L, optional = TRUE),
      resource      = arg_string(max = 500L, optional = TRUE),
      scope         = arg_string(max = 200L, optional = TRUE) )),

    route("POST /oauth/revoke", "oauth_revoke", "public", "fast", modes = "accounts", strict = FALSE, args = list(
      token           = arg_secret(max = 200L, optional = TRUE),
      token_type_hint = arg_string(max = 40L,  optional = TRUE) )),


    #__________________________________________________________________________
    # What AI apps have been let in, and what they did (`R/apps.R`). The
    # record of changes exists on a server without accounts too; the list
    # of connected apps is empty there, since nothing needs approving. The
    # `app_grant` rule checks that a connection named is the caller's own.

    route("POST /api/apps/list", "api_apps_list", "session", "fast", account = TRUE),

    route("POST /api/apps/disconnect", "api_apps_disconnect", "session", "fast", account = TRUE, modes = "accounts", rule = "app_grant", args = list(
      grant_id = arg_int(min = 1L, optional = TRUE) )),


    #__________________________________________________________________________
    # What use of the server has been recorded (`R/usage.R`), for its
    # administrators: the numbers behind the "Usage" page, for a range of
    # days. Only a server with accounts records its use, so the route does
    # not exist on a local install.

    route("POST /api/usage/data", "api_usage_data", "admin", "fast", modes = "accounts", args = list(
      from = arg_string(pattern = "^[0-9]{4}-[0-9]{2}-[0-9]{2}$", optional = TRUE),
      to   = arg_string(pattern = "^[0-9]{4}-[0-9]{2}-[0-9]{2}$", optional = TRUE) )),


    #__________________________________________________________________________
    # The record of ATIMA's own errors (`R/errors-record.R`): an error in
    # the browser's own code, sent by the page, and the list of those kept,
    # for the administrators' "Errors" page. Only a shared server keeps it.

    route("POST /api/error", "api_error_report", "session", "fast", modes = "accounts", args = list(
      message  = arg_string(max = 2000L),
      stack    = arg_string(max = 10000L, trim = FALSE, optional = TRUE),
      page     = arg_string(max = 200L, optional = TRUE),
      settings = arg_string(max = 10000L, optional = TRUE) )),

    route("POST /api/errors/list", "api_errors_list", "admin", "fast", modes = "accounts", args = list(
      search = arg_string(max = 200L, optional = TRUE),
      before = arg_string(pattern = "^[A-Za-z0-9]{1,20}$", optional = TRUE) )),


    #__________________________________________________________________________
    # A file sent for a tool call (`R/mcp-upload.R`). An AI app that is
    # allowed to change data asks for a ticket with the `upload_file` tool
    # and is given a command that sends the file here. The ticket is the
    # permission: it works once, for a quarter of an hour, for the person
    # and the purpose it was made for (the `upload_ticket` rule).

    route("POST /api/upload", "api_upload_ticket", "public", "compute", usage = "upload", rule = "upload_ticket", args = list(
      ticket = arg_secret(min = 20L, max = 100L),
      file   = arg_file() )),


    #__________________________________________________________________________
    # BIOM file downloads, fetched by R scripts that have no cookie. The key
    # in the URL is the permission: a project's public or private key, or
    # the session key of an unsaved draft. The rules check that the key
    # exists.

    route("GET /unsaved/:session_key/:file", "download_draft_biom", "public", "compute", usage = "download", rule = "draft_key", args = list(
      session_key = arg_string(min = 1L, max = 40L, pattern = "^[A-Za-z0-9]+$"),
      file        = arg_string(pattern = biom_file_pattern) )),

    route("GET /:access_key/:file", "download_project_biom", "public", "compute", usage = "download", rule = "project_key", args = list(
      access_key = arg_string(min = 4L, max = 40L, pattern = access_key_pattern),
      file       = arg_string(pattern = biom_file_pattern) )),


    #__________________________________________________________________________
    # The single-page app: "/" and "/<project key>" both load index.html.
    # Links to a page pick up parameters on their way round the web
    # ("?utm_source=..."), so these two routes ignore what they do not know.

    route("GET /", "serve_index", "public", "fast", usage = "page", html = TRUE, strict = FALSE, args = list(
      access_key = arg_string(max = 100L, optional = TRUE) )),

    route("GET /:access_key", "serve_index", "public", "fast", usage = "page", html = TRUE, strict = FALSE, args = list(
      access_key = arg_string(max = 100L) ))
  )
}


# A project key in a URL, public or private: letters, digits and inner
# hyphens. (What a new public key may look like is `public_key_pattern`.)
access_key_pattern <- "^[A-Za-z0-9](?:[A-Za-z0-9\\-]*[A-Za-z0-9])?$"

# Names a BIOM download may have: full.<format>[.<compression>]
biom_file_pattern <- "^full\\.(tab|json|hdf5)(\\.gz|\\.bz2)?$"
