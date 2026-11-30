# The desktop shell owns its R server, as in FAfA. Never launch Edge/Chrome.
launch_desktop <- function() {
  source_mode <- file.exists('R/app.R') && file.exists('inst/desktop/main.js')
  root <- if(source_mode) normalizePath('.',winslash='/',mustWork=TRUE) else system.file(package='CAfA')
  shell_root <- if(source_mode) file.path(root,'inst','desktop') else file.path(root,'desktop')
  executable <- getOption('CAfA.electron_path',Sys.getenv('CAFA_ELECTRON',unset=''))
  if(!nzchar(executable)) executable <- file.path(shell_root,'node_modules','electron','dist',if(.Platform$OS.type=='windows') 'electron.exe' else 'electron')
  if(!file.exists(executable)) stop('Electron desktop runtime is missing. Run scripts/setup-desktop.ps1 once, or use run_app(desktop=FALSE) for the RStudio/browser interface.')
  rscript <- file.path(R.home('bin'),if(.Platform$OS.type=='windows') 'Rscript.exe' else 'Rscript')
  native <- file.path(R.home('bin'),'x64','Rscript.exe')
  if(file.exists(native)) rscript <- native
  library_path <- if(source_mode && dir.exists('.library')) normalizePath('.library',winslash='/') else .libPaths()[1]
  args <- vapply(c(shell_root,paste0('--source=',root),paste0('--rscript=',rscript),paste0('--library=',library_path)),shQuote,character(1))
  status <- system2(executable,args=args,wait=FALSE,stdout=FALSE,stderr=FALSE)
  if(!status %in% c(0L,0)) stop('Could not open CAfA Desktop.')
  invisible(NULL)
}
