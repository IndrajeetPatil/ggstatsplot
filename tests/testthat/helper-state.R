testthat::set_state_inspector(function() {
  env <- Sys.getenv()
  list(
    attached = search(),
    connections = nrow(showConnections()),
    cwd = getwd(),
    # processx / rstan sets PROCESSX_NOTIFY_OLD_SIGCHLD for SIGCHLD interop
    envvars = env[names(env) != "PROCESSX_NOTIFY_OLD_SIGCHLD"],
    libpaths = .libPaths(),
    locale = Sys.getlocale(),
    options = .Options,
    packages = .packages(all.available = TRUE),
    NULL
  )
})
