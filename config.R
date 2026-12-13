# TraitExplorer configuration.
#
# TraitExplorer reads the public data repository from GitHub: owner, repository
# name and branch are set below and can be overridden with TRAIT_DATA_OWNER,
# TRAIT_DATA_REPO_NAME and TRAIT_DATA_BRANCH (an old value of
# TRAIT_DATA_REPO_NAME in ~/.Renviron wins over the default below).

GITHUB_OWNER  <- Sys.getenv("TRAIT_DATA_OWNER",     unset = "AleAliSousa")
GITHUB_REPO   <- Sys.getenv("TRAIT_DATA_REPO_NAME", unset = "Evo-Trait-Data")
GITHUB_BRANCH <- Sys.getenv("TRAIT_DATA_BRANCH",    unset = "main")

# Where downloaded files are cached (mirrors the repo's folder layout). Never
# the user's local Evo-Trait-Data checkout -- this is a disposable cache
# the app manages itself. Override with TRAITEXPLORER_CACHE_DIR if you want
# it somewhere other than TraitExplorer/.gh_cache. data_layer.R keeps one
# sub-folder per owner/repository/branch inside it, so a cache never serves
# another repository's files.
# CACHE_DIR <- Sys.getenv("TRAITEXPLORER_CACHE_DIR", unset = file.path(app_dir, ".gh_cache"))
