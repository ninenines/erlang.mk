# Copyright (c) Loïc Hoguin <essen@ninenines.eu>
# This file is part of erlang.mk and subject to the terms of the ISC License.

.PHONY: distclean-deps clean-tmp-deps.log

# Configuration.

ifdef OTP_DEPS
$(warning The variable OTP_DEPS is deprecated in favor of LOCAL_DEPS.)
endif

IGNORE_DEPS ?=
export IGNORE_DEPS

ALLOW_INSECURE_DEP_ORIGINS ?= 0
export ALLOW_INSECURE_DEP_ORIGINS

APPS_DIR ?= $(CURDIR)/apps
export APPS_DIR

DEPS_DIR ?= $(CURDIR)/deps
export DEPS_DIR

REBAR_DEPS_DIR = $(DEPS_DIR)
export REBAR_DEPS_DIR

# When testing Erlang.mk and updating these, make sure
# to delete test/test_rebar_git before running tests again.
REBAR3_GIT ?= https://github.com/erlang/rebar3
REBAR3_COMMIT ?= 183065cc3f7ec5a9d9d4936f7e1df6246178df40 # 3.28.0

CACHE_DEPS ?= 0

CACHE_DIR ?= $(if $(XDG_CACHE_HOME),$(XDG_CACHE_HOME),$(HOME)/.cache)/erlang.mk
export CACHE_DIR

HEX_CONFIG ?=

define hex_config.erl
	begin
		Config0 = hex_core:default_config(),
		Config0$(HEX_CONFIG)
	end
endef

# The Hex registry is verified with the key lists of the repository.
# They are fetched once per make invocation, at the first registry access,
# and checked against the previous copy to refuse a rollback.

HEX_KEYS_DIR ?=

ifndef ERLANG_MK_HEX_RUN
ERLANG_MK_HEX_RUN := $(shell echo $$$$.`date +%s`)
export ERLANG_MK_HEX_RUN
endif

define hex_registry_config.erl
	(fun() ->
		HexConfig0 = $(hex_config.erl),
		HexKeysDir = "$(call core_native_path,$(if $(HEX_KEYS_DIR),$(HEX_KEYS_DIR),$(ERLANG_MK_TMP)/hex/keys))",
		HexReadKeys = fun() ->
			case {file:read_file(filename:join(HexKeysDir, "intermediate")),
					file:read_file(filename:join(HexKeysDir, "signing"))} of
				{{ok, HexI}, {ok, HexS}} -> #{intermediate => HexI, signing => HexS};
				_ -> undefined
			end
		end,
		HexRun = list_to_binary(os:getenv("ERLANG_MK_HEX_RUN", "")),
		HexRunFile = filename:join(HexKeysDir, "run"),
		HexStored = HexReadKeys(),
		HexVerify = maps:get(repo_verify, HexConfig0, true) =:= true
			andalso is_list(maps:get(repo_root_keys, HexConfig0, undefined)),
		HexFetched = HexRun =/= <<>> andalso HexStored =/= undefined
			andalso file:read_file(HexRunFile) =:= {ok, HexRun},
		if
			not HexVerify ->
				{ok, HexConfig0};
			"$(HEX_KEYS_DIR)" =/= "", HexStored =:= undefined ->
				{error, {hex_keys_dir, HexKeysDir}};
			"$(HEX_KEYS_DIR)" =/= ""; HexFetched ->
				{ok, HexConfig0#{repo_key_lists => HexStored}};
			true ->
				try hex_repo:update_key_lists(HexConfig0#{repo_key_lists => HexStored}) of
					{ok, HexKeyLists, HexInfo} ->
						ok = filelib:ensure_dir(HexRunFile),
						HexWrite = fun(HexName, HexBin) ->
							HexTmp = filename:join(HexKeysDir, HexName ++ ".tmp." ++ os:getpid()),
							ok = file:write_file(HexTmp, HexBin),
							ok = file:rename(HexTmp, filename:join(HexKeysDir, HexName))
						end,
						HexWrite("intermediate", maps:get(intermediate, HexKeyLists)),
						HexWrite("signing", maps:get(signing, HexKeyLists)),
						HexWrite("run", HexRun),
						case HexInfo of
							#{root_keys_retiring := true} ->
								io:format(standard_error,
									"Warning: the Hex root keys of hex_core are being retired. "
									"Update Erlang.mk.~n", []);
							_ ->
								ok
						end,
						{ok, HexConfig0#{repo_key_lists => HexKeyLists}};
					{error, HexReason} ->
						{error, HexReason}
				catch error:{bad_root_key, _} ->
					{error, bad_root_key}
				end
		end
	end)()
endef

# Returns {ok, Releases}, {status, Status, Errors}, {verify, Reason} or {error, Reason}.
define hex_get_package.erl
	fun(HexPkg) ->
		{ok, _} = application:ensure_all_started(ssl),
		{ok, _} = application:ensure_all_started(inets),
		case $(hex_registry_config.erl) of
			{ok, HexConfig} ->
				try hex_repo:get_package(HexConfig, HexPkg) of
					{ok, {200, _, #{releases := HexReleases}}} ->
						{ok, HexReleases};
					{ok, {HexStatus, _, HexErrors}} ->
						{status, HexStatus, HexErrors};
					{error, HexReason} when HexReason =:= untrusted_signature;
							HexReason =:= untrusted_freshness;
							element(1, HexReason) =:= freshness_expired ->
						{verify, HexReason};
					{error, HexReason} ->
						{error, HexReason}
				catch error:{bad_root_key, _} ->
					{verify, bad_root_key}
				end;
			{error, HexReason} ->
				{verify, HexReason}
		end
	end
endef

define hex_verify_error.erl
	fun(HexSeverity, HexPkg, HexReason) ->
		io:format(standard_error,
			"~s: could not verify the Hex registry for ~s: ~0p.~n"
			"Set HEX_CONFIG = #{repo_verify => false} to skip the verification at your own risk.~n",
			[HexSeverity, HexPkg, HexReason])
	end
endef

# External "early" plugins (see core/plugins.mk for regular plugins).
# They both use the core_dep_plugin macro.

define core_dep_plugin
ifeq ($2,$(PROJECT))
-include $$(patsubst $(PROJECT)/%,%,$1)
else
-include $(DEPS_DIR)/$1

$(DEPS_DIR)/$1: $(DEPS_DIR)/$2 ;
endif
endef

DEP_EARLY_PLUGINS ?=

$(foreach p,$(DEP_EARLY_PLUGINS),\
	$(eval $(if $(findstring /,$p),\
		$(call core_dep_plugin,$p,$(firstword $(subst /, ,$p))),\
		$(call core_dep_plugin,$p/early-plugins.mk,$p))))

# Query functions.

query_fetch_method = $(if $(dep_$(1)),$(call _qfm_dep,$(word 1,$(dep_$(1)))),$(call _qfm_pkg,$1))
_qfm_dep = $(if $(dep_fetch_$(1)),$1,fail)
_qfm_pkg = $(if $(pkg_$(1)_fetch),$(pkg_$(1)_fetch),fail)

query_name = $(if $(dep_$(1)),$1,$(if $(pkg_$(1)_name),$(pkg_$(1)_name),$1))

query_repo = $(call _qr,$1,$(call query_fetch_method,$1))
_qr = $(if $(query_repo_$(2)),$(call query_repo_$(2),$1),$(call query_repo_git,$1))

query_repo_default = $(if $(dep_$(1)),$(word 2,$(dep_$(1))),$(pkg_$(1)_repo))
query_repo_git = $(patsubst git://github.com/%,https://github.com/%,$(patsubst http://github.com/%,https://github.com/%,$(call query_repo_default,$1)))
query_repo_git-subfolder = $(call query_repo_git,$1)
query_repo_git-submodule = -
query_repo_cp = $(call query_repo_default,$1)
query_repo_ln = $(call query_repo_default,$1)
query_repo_hex = https://hex.pm/packages/$(if $(word 3,$(dep_$(1))),$(word 3,$(dep_$(1))),$1)
query_repo_fail = -

query_version = $(call _qv,$1,$(call query_fetch_method,$1))
_qv = $(if $(query_version_$(2)),$(call query_version_$(2),$1),$(call query_version_default,$1))

query_version_default = $(if $(dep_$(1)_commit),$(dep_$(1)_commit),$(if $(dep_$(1)),$(word 3,$(dep_$(1))),$(pkg_$(1)_commit)))
query_version_git = $(call query_version_default,$1)
query_version_git-subfolder = $(call query_version_default,$1)
query_version_git-submodule = -
query_version_cp = -
query_version_ln = -
query_version_hex = $(if $(dep_$(1)_commit),$(dep_$(1)_commit),$(if $(dep_$(1)),$(word 2,$(dep_$(1))),$(pkg_$(1)_commit)))
query_version_fail = -

query_extra = $(call _qe,$1,$(call query_fetch_method,$1))
_qe = $(if $(query_extra_$(2)),$(call query_extra_$(2),$1),-)

query_extra_git = -
query_extra_git-subfolder = $(if $(dep_$(1)),subfolder=$(word 4,$(dep_$(1))),-)
query_extra_git-submodule = -
query_extra_cp = -
query_extra_ln = -
query_extra_hex = $(if $(dep_$(1)),package-name=$(word 3,$(dep_$(1))),-)
query_extra_fail = -

query_absolute_path = $(addprefix $(DEPS_DIR)/,$(call query_name,$1))

# Deprecated legacy query function. Used by RabbitMQ and its third party plugins.
# Can be removed once RabbitMQ has been updated and enough time has passed.
dep_name = $(call query_name,$(1))

# Application directories.

LOCAL_DEPS_DIRS = $(foreach a,$(LOCAL_DEPS),$(if $(wildcard $(APPS_DIR)/$a),$(APPS_DIR)/$a))
# Elixir is handled specially as it must be built before all other deps
# when Mix autopatching is necessary.
ALL_DEPS_DIRS = $(addprefix $(DEPS_DIR)/,$(foreach dep,$(filter-out $(IGNORE_DEPS),$(BUILD_DEPS) $(DEPS)),$(call query_name,$(dep))))

# When we are calling an app directly we don't want to include it here
# otherwise it'll be treated both as an apps and a top-level project.
ALL_APPS_DIRS = $(if $(wildcard $(APPS_DIR)/),$(filter-out $(APPS_DIR),$(shell find $(APPS_DIR) -maxdepth 1 -type d)))
ifdef ROOT_DIR
ifndef IS_APP
ALL_APPS_DIRS := $(filter-out $(APPS_DIR)/$(notdir $(CURDIR)),$(ALL_APPS_DIRS))
endif
endif

ifeq ($(PLATFORM),msys2)
ERL_LIBS_SEP = ;
else
ERL_LIBS_SEP = :
endif

APPS_DIR_N := $(call core_native_path,$(APPS_DIR))
DEPS_DIR_N := $(call core_native_path,$(DEPS_DIR))

ifeq ($(filter $(APPS_DIR_N) $(DEPS_DIR_N),$(subst $(ERL_LIBS_SEP), ,$(ERL_LIBS))),)
ifeq ($(ERL_LIBS),)
	ERL_LIBS = $(APPS_DIR_N)$(ERL_LIBS_SEP)$(DEPS_DIR_N)
else
	ERL_LIBS := $(ERL_LIBS)$(ERL_LIBS_SEP)$(APPS_DIR_N)$(ERL_LIBS_SEP)$(DEPS_DIR_N)
endif
endif
export ERL_LIBS

export NO_AUTOPATCH

# Elixir.

# Elixir is automatically enabled in all cases except when
# an Erlang project uses an Elixir dependency. In that case
# $(ELIXIR) must be set explicitly.
ELIXIR ?= $(if $(filter elixir,$(BUILD_DEPS) $(DEPS)),dep,$(if $(EX_FILES),system,disable))
export ELIXIR

# Verbosity.

dep_verbose_0 = @echo " DEP    $1 ($(call query_version,$1))";
dep_verbose_2 = set -x;
dep_verbose = $(dep_verbose_$(V))

# Core targets.

ALL_APPS_DIRS_TO_BUILD = $(if $(LOCAL_DEPS_DIRS)$(IS_APP),$(LOCAL_DEPS_DIRS),$(ALL_APPS_DIRS))

apps:: $(ALL_APPS_DIRS) clean-tmp-deps.log | $(ERLANG_MK_TMP)
# Create ebin directory for all apps to make sure Erlang recognizes them
# as proper OTP applications when using -include_lib. This is a temporary
# fix, a proper fix would be to compile apps/* in the right order.
ifndef IS_APP
ifneq ($(ALL_APPS_DIRS),)
	$(verbose) set -e; for dep in $(ALL_APPS_DIRS) ; do \
		mkdir -p $$dep/ebin; \
	done
endif
endif
# At the toplevel: if LOCAL_DEPS is defined with at least one local app, only
# compile that list of apps. Otherwise, compile everything.
# Within an app: compile all LOCAL_DEPS that are (uncompiled) local apps.
ifneq ($(ALL_APPS_DIRS_TO_BUILD),)
	$(verbose) set -e; for dep in $(ALL_APPS_DIRS_TO_BUILD); do \
		if grep -qs ^$$dep$$ $(ERLANG_MK_TMP)/apps.log; then \
			:; \
		else \
			echo $$dep >> $(ERLANG_MK_TMP)/apps.log; \
			$(MAKE) -C $$dep $(if $(IS_TEST),test-build-app) IS_APP=1; \
		fi \
	done
endif

clean-tmp-deps.log:
ifeq ($(IS_APP)$(IS_DEP),)
	$(verbose) rm -f $(ERLANG_MK_TMP)/apps.log $(ERLANG_MK_TMP)/deps.log
endif

# Erlang.mk does not rebuild dependencies after they were compiled
# once. If a developer is working on the top-level project and some
# dependencies at the same time, he may want to change this behavior.
# There are two solutions:
#     1. Set `FULL=1` so that all dependencies are visited and
#        recursively recompiled if necessary.
#     2. Set `FORCE_REBUILD=` to the specific list of dependencies that
#        should be recompiled (instead of the whole set).

FORCE_REBUILD ?=

ifeq ($(origin FULL),undefined)
ifneq ($(strip $(force_rebuild_dep)$(FORCE_REBUILD)),)
define force_rebuild_dep
echo "$(FORCE_REBUILD)" | grep -qw "$$(basename "$1")"
endef
endif
endif

$(ERLANG_MK_TMP)/dep_built:
	$(verbose) mkdir -p $(ERLANG_MK_TMP)/dep_built

ifneq ($(SKIP_DEPS),)
deps::
else
ALL_DEPS_DIRS_TO_BUILD = $(if $(filter-out $(DEPS_DIR)/elixir,$(ALL_DEPS_DIRS)),$(filter-out $(DEPS_DIR)/elixir,$(ALL_DEPS_DIRS)),$(ALL_DEPS_DIRS))

deps:: $(ALL_DEPS_DIRS_TO_BUILD) apps clean-tmp-deps.log | $(ERLANG_MK_TMP)/dep_built
ifneq ($(ALL_DEPS_DIRS_TO_BUILD),)
	$(verbose) set -e; for dep in $(ALL_DEPS_DIRS_TO_BUILD); do \
		if grep -qs ^$$dep$$ $(ERLANG_MK_TMP)/deps.log; then \
			:; \
		else \
			echo $$dep >> $(ERLANG_MK_TMP)/deps.log; \
			if [ -z "$(strip $(FULL))" ] $(if $(force_rebuild_dep),&& ! ($(call force_rebuild_dep,$$dep)),) && [ ! -L $$dep ] && [ -f $(ERLANG_MK_TMP)/dep_built/`basename $$dep` ]; then \
				:; \
			elif [ "$$dep" = "$(DEPS_DIR)/hut" -a "$(HUT_PATCH)" ]; then \
				$(MAKE) -C $$dep app IS_DEP=1; \
				if [ ! -L $$dep ] && [ -d $$dep/ebin ]; then touch $(ERLANG_MK_TMP)/dep_built/`basename $$dep`; fi; \
			elif [ -f $$dep/GNUmakefile ] || [ -f $$dep/makefile ] || [ -f $$dep/Makefile ]; then \
				$(MAKE) -C $$dep IS_DEP=1; \
				if [ ! -L $$dep ] && [ -d $$dep/ebin ]; then touch $(ERLANG_MK_TMP)/dep_built/`basename $$dep`; fi; \
			else \
				echo "Error: No Makefile to build dependency $$dep." >&2; \
				exit 2; \
			fi \
		fi \
	done
endif
endif

# Deps related targets.

autopatch_verbose_0 = @echo " PATCH " $(subst autopatch-,,$@) "(method: $(AUTOPATCH_METHOD))";
autopatch_verbose_2 = set -x;
autopatch_verbose = $(autopatch_verbose_$(V))

define dep_autopatch_detect
	if [ -f $(DEPS_DIR)/$1/erlang.mk ]; then \
		echo erlang.mk; \
	elif [ -f $(DEPS_DIR)/$1/mix.exs -a -d $(DEPS_DIR)/$1/lib ]; then \
		if [ "$(ELIXIR)" != "disable" ]; then \
			echo mix; \
		elif [ -f $(DEPS_DIR)/$1/rebar.lock -o -f $(DEPS_DIR)/$1/rebar.config ]; then \
			echo rebar3; \
		elif [ -f $(DEPS_DIR)/$1/Makefile ]; then \
			echo noop; \
		else \
			exit 99; \
		fi \
	elif [ -f $(DEPS_DIR)/$1/Makefile ]; then \
		if [ -f $(DEPS_DIR)/$1/rebar.lock ]; then \
			echo rebar3; \
		elif [ 0 != \`grep -c "include ../\w*\.mk" $(DEPS_DIR)/$1/Makefile\` ]; then \
			echo rebar3; \
		elif [ 0 != \`grep -ci "^[^#].*rebar" $(DEPS_DIR)/$1/Makefile\` ]; then \
			echo rebar3; \
		elif [ -n "\`find $(DEPS_DIR)/$1/ -type f -name \*.mk -not -name erlang.mk -exec grep -i "^[^#].*rebar" '{}' \;\`" ]; then \
			echo rebar3; \
		else \
			echo noop; \
		fi \
	elif [ ! -d $(DEPS_DIR)/$1/src/ ]; then \
		echo noop; \
	else \
		echo rebar3; \
	fi
endef

define dep_autopatch_for_erlang.mk
	rm -rf $(DEPS_DIR)/$1/ebin; \
	$(call erlang,$(call dep_autopatch_appsrc.erl,$1)); \
	$(call dep_autopatch_erlang_mk,$1)
endef

define dep_autopatch_for_rebar3
	! test -f $(DEPS_DIR)/$1/ebin/$1.app || \
	mv -n $(DEPS_DIR)/$1/ebin/$1.app $(DEPS_DIR)/$1/src/$1.app.src; \
	rm -f $(DEPS_DIR)/$1/ebin/$1.app; \
	if [ -f $(DEPS_DIR)/$1/src/$1.app.src.script ]; then \
		$(call erlang,$(call dep_autopatch_appsrc_script.erl,$1)); \
	fi; \
	$(call erlang,$(call dep_autopatch_appsrc.erl,$1)); \
	if [ -f $(DEPS_DIR)/$1/rebar -o -f $(DEPS_DIR)/$1/rebar.config -o -f $(DEPS_DIR)/$1/rebar.config.script -o -f $(DEPS_DIR)/$1/rebar.lock ]; then \
		$(call dep_autopatch_fetch_rebar); \
		$(if $(filter-out hex_core,$1),$(MAKE) --no-print-directory $(ERLANG_MK_TMP)/dep_built/hex_core;) \
		$(call dep_autopatch_rebar,$1); \
	else \
		$(call dep_autopatch_gen,$1); \
	fi
endef

define dep_autopatch_for_mix
	$(call dep_autopatch_mix,$1)
endef

define dep_autopatch_for_noop
	test -f $(DEPS_DIR)/$1/Makefile || printf "noop:\n" > $(DEPS_DIR)/$1/Makefile
endef

define maybe_flock
	if command -v flock >/dev/null; then \
		flock $1 sh -c "$2"; \
	elif command -v lockf >/dev/null; then \
		lockf -k $1 sh -c "$2"; \
	else \
		$2; \
	fi
endef

# Replace "include erlang.mk" with a line that will load the parent Erlang.mk
# if given. Do it for all 3 possible Makefile file names.
ifeq ($(NO_AUTOPATCH_ERLANG_MK),)
define dep_autopatch_erlang_mk
	for f in Makefile makefile GNUmakefile; do \
		if [ -f $(DEPS_DIR)/$1/$$f ]; then \
			sed -i.bak s/'include *erlang.mk'/'include $$(if $$(ERLANG_MK_FILENAME),$$(ERLANG_MK_FILENAME),erlang.mk)'/ $(DEPS_DIR)/$1/$$f; \
		fi \
	done
endef
else
define dep_autopatch_erlang_mk
	:
endef
endif

define dep_autopatch_gen
	printf "%s\n" \
		"ERLC_OPTS = +debug_info" \
		"include ../../erlang.mk" > $(DEPS_DIR)/$1/Makefile
endef

# We use flock/lockf when available to avoid concurrency issues.
define dep_autopatch_fetch_rebar
	$(call maybe_flock,$(ERLANG_MK_TMP)/rebar.lock,$(call dep_autopatch_fetch_rebar2))
endef

define dep_autopatch_fetch_rebar2
	if [ ! -x $(ERLANG_MK_TMP)/rebar3/rebar3 ]; then \
		rm -rf $(ERLANG_MK_TMP)/rebar3 && \
		git clone -q -n -- $(REBAR3_GIT) $(ERLANG_MK_TMP)/rebar3 && \
		cd $(ERLANG_MK_TMP)/rebar3 && \
		git checkout -q $(REBAR3_COMMIT) && \
		./bootstrap && \
		{ test -x rebar3 || cp -f _build/prod/bin/rebar3 rebar3; } && \
		cd - || { rm -rf $(ERLANG_MK_TMP)/rebar3; exit 1; }; \
	fi
endef

define dep_autopatch_rebar
	if [ -f $(DEPS_DIR)/$1/Makefile ]; then \
		mv $(DEPS_DIR)/$1/Makefile $(DEPS_DIR)/$1/Makefile.orig.mk; \
	fi; \
	$(call erlang,$(call dep_autopatch_rebar.erl,$1)); \
	rm -f $(DEPS_DIR)/$1/ebin/$1.app
endef

define dep_autopatch_rebar.erl
	application:load(rebar),
	application:set_env(rebar, log_level, debug),
	{module, rebar3} = c:l(rebar3),
	Conf1 = case file:consult("$(call core_native_path,$(DEPS_DIR)/$1/rebar.config)") of
		{ok, Conf0} -> Conf0;
		_ -> []
	end,
	{Conf, OsEnv} = fun() ->
		case filelib:is_file("$(call core_native_path,$(DEPS_DIR)/$1/rebar.config.script)") of
			false -> {Conf1, []};
			true ->
				Bindings0 = erl_eval:new_bindings(),
				Bindings1 = erl_eval:add_binding('CONFIG', Conf1, Bindings0),
				Bindings = erl_eval:add_binding('SCRIPT', "$(call core_native_path,$(DEPS_DIR)/$1/rebar.config.script)", Bindings1),
				Before = os:getenv(),
				{ok, Conf2} = file:script("$(call core_native_path,$(DEPS_DIR)/$1/rebar.config.script)", Bindings),
				{Conf2, lists:foldl(fun(E, Acc) -> lists:delete(E, Acc) end, os:getenv(), Before)}
		end
	end(),
	Write = fun (Text) ->
		file:write_file("$(call core_native_path,$(DEPS_DIR)/$1/Makefile)", Text, [append])
	end,
	Escape = fun (Text) ->
		re:replace(Text, "\\\\$$", "\$$$$", [global, {return, list}])
	end,
	Write("IGNORE_DEPS += edown eper eunit_formatters meck node_package "
		"rebar_lock_deps_plugin rebar_vsn_plugin reltool_util\n"),
	Write("C_SRC_DIR = /path/do/not/exist\n"),
	Write("C_SRC_TYPE = rebar\n"),
	Write("DRV_CFLAGS = -fPIC\nexport DRV_CFLAGS\n"),
	Write(["ERLANG_ARCH = ", rebar_utils:wordsize(), "\nexport ERLANG_ARCH\n"]),
	ToList = fun
		(V) when is_atom(V) -> atom_to_list(V);
		(V) when is_list(V) -> "'\\"" ++ V ++ "\\"'"
	end,
	fun() ->
		Write("ERLC_OPTS = +debug_info\n"),
		case lists:keyfind(erl_opts, 1, Conf) of
			false -> ok;
			{_, ErlOpts} ->
				lists:foreach(fun
					({d, D}) ->
						Write("ERLC_OPTS += -D" ++ ToList(D) ++ "=1\n");
					({d, DKey, DVal}) ->
						Write("ERLC_OPTS += -D" ++ ToList(DKey) ++ "=" ++ ToList(DVal) ++ "\n");
					({i, I}) ->
						Write(["ERLC_OPTS += -I ", I, "\n"]);
					({platform_define, Regex, D}) ->
						case rebar_utils:is_arch(Regex) of
							true -> Write("ERLC_OPTS += -D" ++ ToList(D) ++ "=1\n");
							false -> ok
						end;
					({parse_transform, PT}) ->
						Write("ERLC_OPTS += +'{parse_transform, " ++ ToList(PT) ++ "}'\n");
					(_) -> ok
				end, ErlOpts)
		end,
		Write("\n")
	end(),
	GetHexVsn2 = fun(N, NP) ->
		case file:consult("$(call core_native_path,$(DEPS_DIR)/$1/rebar.lock)") of
			{ok, Lock} ->
				LockPkgs = case lists:keyfind("1.2.0", 1, Lock) of
					{_, LP} ->
						LP;
					_ ->
						case lists:keyfind("1.1.0", 1, Lock) of
							{_, LP} ->
								LP;
							_ ->
								false
						end
				end,
				if
					is_list(LockPkgs) ->
						case lists:keyfind(atom_to_binary(N), 1, LockPkgs) of
							{_, {pkg, _, Vsn}, _} ->
								{N, {hex, NP, binary_to_list(Vsn)}};
							_ ->
								false
						end;
					true ->
						false
				end;
			_ ->
				false
		end
	end,
	ResolveHexVsn = fun(Name, Req) ->
		Pkg = atom_to_binary(Name),
		ReqBin = list_to_binary(Req),
		maybe
			{ok, Releases} ?= ($(hex_get_package.erl))(Pkg),
			{ok, Match} ?= rebar_semver:parse_constraint(ReqBin),
			AllowPre = rebar_semver:is_prerelease_or_build(ReqBin),
			Best = lists:foldl(fun(Release, Acc) ->
				maybe
					true ?= maps:get(retired, Release, false) =:= false,
					VsnBin = maps:get(version, Release),
					true ?= AllowPre orelse
						not rebar_semver:is_prerelease_or_build(VsnBin),
					{ok, Parsed} ?= rebar_semver:parse_version(VsnBin),
					true ?= rebar_semver:match(Parsed, Match),
					true ?= case Acc of
						none -> true;
						{_, BestParsed} ->
							rebar_semver:cmp(Parsed, BestParsed) =:= gt
					end,
					{VsnBin, Parsed}
				else
					_ -> Acc
				end
			end, none, Releases),
			{VsnBin, _} ?= Best,
			binary_to_list(VsnBin)
		else
			{error, {invalid_vsn, _}} ->
				io:format(standard_error,
					"Invalid Hex requirement for ~p: ~p~n", [Name, Req]),
				halt(92);
			none ->
				io:format(standard_error,
					"No Hex release of ~p matches ~p~n", [Name, Req]),
				halt(93);
			{verify, Reason} ->
				($(hex_verify_error.erl))("Error", Pkg, Reason),
				halt(94);
			Other ->
				io:format(standard_error,
					"Failed to get Hex package ~p: ~p~n", [Name, Other]),
				halt(94)
		end
	end,
	GetHexVsn3 = fun(N, NP, S) ->
		Req = string:trim(S),
		case rebar_semver:parse_version(list_to_binary(Req)) of
			{ok, _} ->
				{N, {hex, NP, Req}};
			{error, _} ->
				case GetHexVsn2(N, NP) of
					false ->
						{N, {hex, NP, ResolveHexVsn(NP, Req)}};
					NameSource ->
						NameSource
				end
		end
	end,
	ConvertCommit = fun
		({branch, C}) -> C;
		({ref, C}) -> C;
		({tag, C}) -> C;
		(C) -> C
	end,
	fun() ->
		File = case lists:keyfind(deps, 1, Conf) of
			false -> [];
			{_, Deps} ->
				[begin case case Dep of
							N when is_atom(N) -> GetHexVsn2(N, N);
							{N, S} when is_atom(N), is_list(S) -> GetHexVsn3(N, N, S);
							{N, {pkg, NP}} when is_atom(N) -> GetHexVsn2(N, NP);
							{N, S, {pkg, NP}} -> GetHexVsn3(N, NP, S);
							{N, S} when is_tuple(S) -> {N, S};
							{N, _, S} -> {N, S};
							{N, _, S, _} -> {N, S};
							_ -> false
						end of
					false -> ok;
					{Name, {git_subdir, Repo, Commit, SubDir}} ->
						Write(io_lib:format("DEPS += ~s\ndep_~s = git-subfolder ~s ~s ~s~n", [Name, Name, Repo, ConvertCommit(Commit), SubDir]));
					{Name, Source} ->
						{Method, Repo, Commit} = case Source of
							{hex, NPV, V} -> {hex, V, NPV};
							{git, R} -> {git, R, master};
							{M, R, C} -> {M, R, C}
						end,
						Write(io_lib:format("DEPS += ~s\ndep_~s = ~s ~s ~s~n", [Name, Name, Method, Repo, ConvertCommit(Commit)]))
				end end || Dep <- Deps]
		end
	end(),
	fun() ->
		case lists:keyfind(erl_first_files, 1, Conf) of
			false -> ok;
			{_, Files0} ->
				FixSlashes = fun(P) ->
					[if C =:= 92 -> $$/; true -> C end || C <- P]
				end,
				SrcDir = FixSlashes("$(call core_native_path,$(DEPS_DIR)/$1/src/)"),
				Files = [begin
					case filelib:wildcard(SrcDir ++ "**/" ++ filename:rootname(F) ++ ".*rl") of
						[Found|_] -> FixSlashes(Found);
						[] -> SrcDir ++ F
					end
				end || "src/" ++ F <- Files0],
				RelName = fun(Full) ->
					Rel = case lists:prefix(SrcDir, Full)
							orelse lists:prefix(string:to_lower(SrcDir), string:to_lower(Full)) of
						true -> lists:nthtail(length(SrcDir), Full);
						false -> filename:basename(Full)
					end,
					case lists:reverse(Rel) of
						"lre." ++ Elif -> lists:reverse(Elif);
						"lrx." ++ Elif -> lists:reverse(Elif);
						"lry." ++ Elif -> lists:reverse(Elif);
						Elif -> lists:reverse(Elif)
					end
				end,
				Names = [[" ", RelName(Full)] || Full <- Files],
				Write(io_lib:format("COMPILE_FIRST +=~s\n", [Names]))
		end
	end(),
	Write("\n\nrebar_dep: preprocess pre-deps deps pre-app app post-app\n"),
	Write("\npreprocess::\n"),
	Write("\npre-deps::\n"),
	Write("\npre-app::\n"),
	Write("\npost-app::\n"),
	PatchHook = fun(Cmd) ->
		Cmd2 = re:replace(Cmd, "^([g]?make)(.*)( -C.*)", "\\\\1\\\\3\\\\2", [{return, list}]),
		case Cmd2 of
			"make -C" ++ Cmd1 -> "$$\(MAKE) -C" ++ Escape(Cmd1);
			"gmake -C" ++ Cmd1 -> "$$\(MAKE) -C" ++ Escape(Cmd1);
			"make " ++ Cmd1 -> "$$\(MAKE) -f Makefile.orig.mk " ++ Escape(Cmd1);
			"gmake " ++ Cmd1 -> "$$\(MAKE) -f Makefile.orig.mk " ++ Escape(Cmd1);
			_ -> Escape(Cmd)
		end
	end,
	fun() ->
		case lists:keyfind(pre_hooks, 1, Conf) of
			false -> ok;
			{_, Hooks} ->
				[case H of
					{'get-deps', Cmd} ->
						Write("\npre-deps::\n\t" ++ PatchHook(Cmd) ++ "\n");
					{compile, Cmd} ->
						Write("\npre-app::\n\tCC=$$\(CC) " ++ PatchHook(Cmd) ++ "\n");
					{{pc, compile}, Cmd} ->
						Write("\npre-app::\n\tCC=$$\(CC) " ++ PatchHook(Cmd) ++ "\n");
					{Regex, compile, Cmd} ->
						case rebar_utils:is_arch(Regex) of
							true -> Write("\npre-app::\n\tCC=$$\(CC) " ++ PatchHook(Cmd) ++ "\n");
							false -> ok
						end;
					_ -> ok
				end || H <- Hooks]
		end
	end(),
	fun() ->
		case lists:keyfind(post_hooks, 1, Conf) of
			false -> ok;
			{_, Hooks} ->
				[case H of
					{compile, Cmd} ->
						Write("\npost-app::\n\tCC=$$\(CC) " ++ PatchHook(Cmd) ++ "\n");
					{{pc, compile}, Cmd} ->
						Write("\npost-app::\n\tCC=$$\(CC) " ++ PatchHook(Cmd) ++ "\n");
					{Regex, compile, Cmd} ->
						case rebar_utils:is_arch(Regex) of
							true -> Write("\npost-app::\n\tCC=$$\(CC) " ++ PatchHook(Cmd) ++ "\n");
							false -> ok
						end;
					_ -> ok
				end || H <- Hooks]
		end
	end(),
	ShellToMk = fun(V0) ->
		V1 = re:replace(V0, "[$$][(]", "$$\(shell ", [global]),
		V = re:replace(V1, "([$$])(?![(])(\\\\w*)", "\\\\1(\\\\2)", [global]),
		re:replace(V, "-Werror\\\\b", "", [{return, list}, global])
	end,
	PortSpecs = fun() ->
		case lists:keyfind(port_specs, 1, Conf) of
			false ->
				case filelib:is_dir("$(call core_native_path,$(DEPS_DIR)/$1/c_src)") of
					false -> [];
					true ->
						[{"priv/" ++ proplists:get_value(so_name, Conf, "$(1)_drv.so"),
							proplists:get_value(port_sources, Conf, ["c_src/*.c"]), []}]
				end;
			{_, Specs} ->
				lists:flatten([case S of
					{Output, Input} -> {ShellToMk(Output), Input, []};
					{Regex, Output, Input} ->
						case rebar_utils:is_arch(Regex) of
							true -> {ShellToMk(Output), Input, []};
							false -> []
						end;
					{Regex, Output, Input, [{env, Env}]} ->
						case rebar_utils:is_arch(Regex) of
							true -> {ShellToMk(Output), Input, Env};
							false -> []
						end
				end || S <- Specs])
		end
	end(),
	PortSpecWrite = fun (Text) ->
		file:write_file("$(call core_native_path,$(DEPS_DIR)/$1/c_src/Makefile.erlang.mk)", Text, [append])
	end,
	case PortSpecs of
		[] -> ok;
		_ ->
			Write("\npre-app::\n\t@$$\(MAKE) --no-print-directory -f c_src/Makefile.erlang.mk\n"),
			PortSpecWrite(io_lib:format("ERL_CFLAGS ?= -finline-functions -Wall -fPIC -I \\"~s/erts-~s/include\\" -I \\"~s\\"\n",
				[code:root_dir(), erlang:system_info(version), filename:join(code:lib_dir(erl_interface), "include")])),
			PortSpecWrite(io_lib:format("ERL_LDFLAGS ?= -L \\"~s\\" -lei\n",
				[filename:join(code:lib_dir(erl_interface), "lib")])),
			[PortSpecWrite(["\n", E, "\n"]) || E <- OsEnv],
			FilterEnv = fun(Env) ->
				lists:flatten([case E of
					{_, _} -> E;
					{Regex, K, V} ->
						case rebar_utils:is_arch(Regex) of
							true -> {K, V};
							false -> []
						end
				end || E <- Env])
			end,
			MergeEnv = fun(Env) ->
				lists:foldl(fun ({K, V}, Acc) ->
					case lists:keyfind(K, 1, Acc) of
						false -> [{K, rebar_utils:expand_env_variable(V, K, "")}|Acc];
						{_, V0} -> [{K, rebar_utils:expand_env_variable(V, K, V0)}|Acc]
					end
				end, [], Env)
			end,
			PortEnv = case lists:keyfind(port_env, 1, Conf) of
				false -> [];
				{_, PortEnv0} -> FilterEnv(PortEnv0)
			end,
			PortSpec = fun ({Output, Input0, Env}) ->
				filelib:ensure_dir("$(call core_native_path,$(DEPS_DIR)/$1/)" ++ Output),
				Input = [[" ", I] || I <- Input0],
				PortSpecWrite([
					[["\n", K, " = ", ShellToMk(V)] || {K, V} <- lists:reverse(MergeEnv(PortEnv))],
					case $(PLATFORM) of
						darwin -> "\n\nLDFLAGS += -flat_namespace -undefined suppress";
						_ -> ""
					end,
					"\n\nall:: ", Output, "\n\t@:\n\n",
					"%.o: %.c\n\t$$\(CC) -c -o $$\@ $$\< $$\(CFLAGS) $$\(ERL_CFLAGS) $$\(DRV_CFLAGS) $$\(EXE_CFLAGS)\n\n",
					"%.o: %.C\n\t$$\(CXX) -c -o $$\@ $$\< $$\(CXXFLAGS) $$\(ERL_CFLAGS) $$\(DRV_CFLAGS) $$\(EXE_CFLAGS)\n\n",
					"%.o: %.cc\n\t$$\(CXX) -c -o $$\@ $$\< $$\(CXXFLAGS) $$\(ERL_CFLAGS) $$\(DRV_CFLAGS) $$\(EXE_CFLAGS)\n\n",
					"%.o: %.cpp\n\t$$\(CXX) -c -o $$\@ $$\< $$\(CXXFLAGS) $$\(ERL_CFLAGS) $$\(DRV_CFLAGS) $$\(EXE_CFLAGS)\n\n",
					[[Output, ": ", K, " += ", ShellToMk(V), "\n"] || {K, V} <- lists:reverse(MergeEnv(FilterEnv(Env)))],
					Output, ": $$\(foreach ext,.c .C .cc .cpp,",
						"$$\(patsubst %$$\(ext),%.o,$$\(filter %$$\(ext),$$\(wildcard", Input, "))))\n",
					"\t$$\(CC) -o $$\@ $$\? $$\(LDFLAGS) $$\(ERL_LDFLAGS) $$\(DRV_LDFLAGS) $$\(LDLIBS) $$\(EXE_LDFLAGS)",
					case {filename:extension(Output), $(PLATFORM)} of
					    {[], _} -> "\n";
					    {".so", darwin} -> " -shared\n";
					    {".dylib", darwin} -> " -shared\n";
					    {_, darwin} -> "\n";
					    _ -> " -shared\n"
					end])
			end,
			[PortSpec(S) || S <- PortSpecs]
	end,
	fun() ->
		case lists:keyfind(plugins, 1, Conf) of
			false -> ok;
			{_, Plugins0} ->
				Plugins = [P || P <- Plugins0, is_tuple(P)],
				case lists:keyfind('lfe-compile', 1, Plugins) of
					false -> ok;
					_ -> Write("\nBUILD_DEPS = lfe lfe.mk\ndep_lfe.mk = git https://github.com/ninenines/lfe.mk master\nDEP_PLUGINS = lfe.mk\n")
				end
		end
	end(),
	Write("\ninclude $$\(if $$\(ERLANG_MK_FILENAME),$$\(ERLANG_MK_FILENAME),erlang.mk)"),
	RunPlugin = fun(Plugin, Step) ->
		case erlang:function_exported(Plugin, Step, 2) of
			false -> ok;
			true ->
				c:cd("$(call core_native_path,$(DEPS_DIR)/$1/)"),
				Ret = Plugin:Step({config, "", Conf, dict:new(), dict:new(), dict:new(),
					dict:store(base_dir, "", dict:new())}, undefined),
				io:format("rebar plugin ~p step ~p ret ~p~n", [Plugin, Step, Ret])
		end
	end,
	fun() ->
		case lists:keyfind(plugins, 1, Conf) of
			false -> ok;
			{_, Plugins0} ->
				Plugins = [P || P <- Plugins0, is_atom(P)],
				[begin
					case lists:keyfind(deps, 1, Conf) of
						false -> ok;
						{_, Deps} ->
							case lists:keyfind(P, 1, Deps) of
								false -> ok;
								_ ->
									Path = "$(call core_native_path,$(DEPS_DIR)/)" ++ atom_to_list(P),
									io:format("~s", [os:cmd("$(MAKE) -C $(call core_native_path,$(DEPS_DIR)/$1) " ++ Path)]),
									io:format("~s", [os:cmd("$(MAKE) -C " ++ Path ++ " IS_DEP=1")]),
									code:add_patha(Path ++ "/ebin")
							end
					end
				end || P <- Plugins],
				[case code:load_file(P) of
					{module, P} -> ok;
					_ ->
						case lists:keyfind(plugin_dir, 1, Conf) of
							false -> ok;
							{_, PluginsDir} ->
								ErlFile = "$(call core_native_path,$(DEPS_DIR)/$1/)" ++ PluginsDir ++ "/" ++ atom_to_list(P) ++ ".erl",
								{ok, P, Bin} = compile:file(ErlFile, [binary]),
								{module, P} = code:load_binary(P, ErlFile, Bin)
						end
				end || P <- Plugins],
				[RunPlugin(P, preprocess) || P <- Plugins],
				[RunPlugin(P, pre_compile) || P <- Plugins],
				[RunPlugin(P, compile) || P <- Plugins]
		end
	end(),
	halt()
endef

define dep_autopatch_appsrc_script.erl
	AppSrc = "$(call core_native_path,$(DEPS_DIR)/$1/src/$1.app.src)",
	AppSrcScript = AppSrc ++ ".script",
	Conf1 = case file:consult(AppSrc) of
		{ok, Conf0} -> Conf0;
		{error, enoent} -> []
	end,
	Bindings0 = erl_eval:new_bindings(),
	Bindings1 = erl_eval:add_binding('CONFIG', Conf1, Bindings0),
	Bindings = erl_eval:add_binding('SCRIPT', AppSrcScript, Bindings1),
	Conf = case file:script(AppSrcScript, Bindings) of
		{ok, [C]} -> C;
		{ok, C} -> C
	end,
	ok = file:write_file(AppSrc, io_lib:format("~p.~n", [Conf])),
	halt()
endef

define dep_autopatch_appsrc.erl
	AppSrcOut = "$(call core_native_path,$(DEPS_DIR)/$1/src/$1.app.src)",
	AppSrcIn = case filelib:is_regular(AppSrcOut) of false -> "$(call core_native_path,$(DEPS_DIR)/$1/ebin/$1.app)"; true -> AppSrcOut end,
	case filelib:is_regular(AppSrcIn) of
		false -> ok;
		true ->
			{ok, [{application, $1, L0}]} = file:consult(AppSrcIn),
			L1 = lists:keystore(modules, 1, L0, {modules, []}),
			GitDescribe = fun() -> lists:droplast(os:cmd("git -C $(DEPS_DIR)/$1 describe --dirty --tags --always")) end,
			L2 = case lists:keyfind(vsn, 1, L1) of
				{_, Vsn} when Vsn =:= git; Vsn =:= semver ->
					lists:keyreplace(vsn, 1, L1, {vsn, GitDescribe()});
				{_, {Vcs, _}} when Vcs =:= git; Vcs =:= semver ->
					lists:keyreplace(vsn, 1, L1, {vsn, GitDescribe()});
				{_, {cmd, _}} -> lists:keyreplace(vsn, 1, L1, {vsn, "cmd"});
				{_, {file, _}} -> lists:keyreplace(vsn, 1, L1, {vsn, "file"});
				_ -> L1
			end,
			L3 = case lists:keyfind(registered, 1, L2) of false -> [{registered, []}|L2]; _ -> L2 end,
			ok = file:write_file(AppSrcOut, io_lib:format("~p.~n", [{application, $1, L3}])),
			case AppSrcOut of AppSrcIn -> ok; _ -> ok = file:delete(AppSrcIn) end
	end,
	halt()
endef

define dep_lock_git
	rev=`git rev-parse HEAD` && \
	printf '%s\n' \
		'ifdef ERLANG_MK_LOCK' \
		"dep_$(call query_name,$1) := git $(call query_repo_git,$1) $$$$rev" \
		'dep_$(call query_name,$1)_commit := '"$$$$rev" \
		'endif' >> "$(ERLANG_MK_LOCK_FILE)"
endef

define dep_lock_git-subfolder
	rev=`git rev-parse HEAD` && \
	printf '%s\n' \
		'ifdef ERLANG_MK_LOCK' \
		"dep_$(call query_name,$1) := git-subfolder $(call query_repo_git-subfolder,$1) $$$$rev $(word 4,$(dep_$1))" \
		'dep_$(call query_name,$1)_commit := '"$$$$rev" \
		'endif' >> "$(ERLANG_MK_LOCK_FILE)"
endef

# A remote helper is <transport>::<address>. The bytes before the first ::
# are an URL when they contain a slash, and scp-style IPv6 when they are git@[.
define dep_check_origin
	if [ "$(ALLOW_INSECURE_DEP_ORIGINS)" != 1 ]; then \
		origin="$(call query_repo_git,$1)"; \
		case "$$$$origin" in \
			[gG][iI][tT]://*|[hH][tT][tT][pP]://*|[fF][tT][pP]://*) \
				echo "Error: refusing insecure origin for $(call query_name,$1) ($$$$origin). Set ALLOW_INSECURE_DEP_ORIGINS=1 to allow it." >&2; \
				exit 80;; \
			*::*) \
				case "$$$${origin%%::*}" in \
					*/*|git@[[]*) ;; \
					*) \
						echo "Error: refusing insecure origin for $(call query_name,$1) ($$$$origin). Set ALLOW_INSECURE_DEP_ORIGINS=1 to allow it." >&2; \
						exit 80;; \
				esac;; \
		esac; \
	fi
endef

ifeq ($(CACHE_DEPS),1)

define dep_cache_fetch_git
	mkdir -p $(CACHE_DIR)/git; \
	if test -d "$(join $(CACHE_DIR)/git/,$(call query_name,$1))"; then \
		cd $(join $(CACHE_DIR)/git/,$(call query_name,$1)); \
		if ! git checkout -q $(call query_version,$1); then \
			git remote set-url origin $(call query_repo_git,$1) && \
			git pull --all && \
			git cat-file -e $(call query_version_git,$1) 2>/dev/null; \
		fi; \
	else \
		git clone -q -n -- $(call query_repo_git,$1) $(join $(CACHE_DIR)/git/,$(call query_name,$1)); \
	fi; \
	git clone -q --single-branch -- $(join $(CACHE_DIR)/git/,$(call query_name,$1)) $2 \
		&& cd $2 && git checkout -q $(call query_version_git,$1) \
		|| { rm -rf $2; exit 1; }
endef

define dep_fetch_git
	$(call dep_check_origin,$1) && { \
		$(call dep_cache_fetch_git,$1,$(DEPS_DIR)/$(call query_name,$1)) && \
		$(call dep_lock_git,$1); \
	}
endef

define dep_fetch_git-subfolder
	$(call dep_check_origin,$1) && { \
		mkdir -p $(ERLANG_MK_TMP)/git-subfolder && \
		$(call dep_cache_fetch_git,$1,$(ERLANG_MK_TMP)/git-subfolder/$(call query_name,$1)) && \
		ln -s $(ERLANG_MK_TMP)/git-subfolder/$(call query_name,$1)/$(word 4,$(dep_$1)) \
			$(DEPS_DIR)/$(call query_name,$1) && \
		$(call dep_lock_git-subfolder,$1); \
	}
endef

else

define dep_fetch_git
	$(call dep_check_origin,$1) && { \
		git clone -q -n -- $(call query_repo_git,$1) $(DEPS_DIR)/$(call query_name,$1) \
			&& cd $(DEPS_DIR)/$(call query_name,$1) && git checkout -q $(call query_version_git,$1) && \
			$(call dep_lock_git,$1) \
			|| { rm -rf $(DEPS_DIR)/$(call query_name,$1); exit 1; }; \
	}
endef

define dep_fetch_git-subfolder
	$(call dep_check_origin,$1) && { \
		mkdir -p $(ERLANG_MK_TMP)/git-subfolder && \
		git clone -q -n -- $(call query_repo_git-subfolder,$1) \
			$(ERLANG_MK_TMP)/git-subfolder/$(call query_name,$1) && \
		cd $(ERLANG_MK_TMP)/git-subfolder/$(call query_name,$1) && \
		git checkout -q $(call query_version_git-subfolder,$1) && \
		ln -s $(ERLANG_MK_TMP)/git-subfolder/$(call query_name,$1)/$(word 4,$(dep_$1)) \
			$(DEPS_DIR)/$(call query_name,$1) && \
		$(call dep_lock_git-subfolder,$1) \
		|| { rm -rf $(ERLANG_MK_TMP)/git-subfolder/$(call query_name,$1) \
			$(DEPS_DIR)/$(call query_name,$1); exit 1; }; \
	}
endef

endif

define dep_fetch_git-submodule
	git submodule update --init -- $(DEPS_DIR)/$1;
endef

define dep_fetch_cp
	cp -R $(call query_repo_cp,$1) $(DEPS_DIR)/$(call query_name,$1);
endef

define dep_fetch_ln
	ln -s $(call query_repo_ln,$1) $(DEPS_DIR)/$(call query_name,$1);
endef

NATIVE_ERLANG_MK_TMP = $(eval NATIVE_ERLANG_MK_TMP := $$(call core_native_path,$(ERLANG_MK_TMP)))$(NATIVE_ERLANG_MK_TMP)
NATIVE_CACHE_DIR = $(eval NATIVE_CACHE_DIR := $$(call core_native_path,$(CACHE_DIR)))$(NATIVE_CACHE_DIR)

define hex_get_tarball.erl
	{ok, _} = application:ensure_all_started(ssl),
	{ok, _} = application:ensure_all_started(inets),
	Config = $(hex_config.erl),
	case hex_repo:get_tarball(Config, <<"$1">>, <<"$(strip $2)">>) of
		{ok, {200, _, Tarball}} ->
			ok = file:write_file("$3", Tarball),
			halt(0);
		{ok, {Status, _, Errors}} ->
			io:format("Error ~b: ~0p~n", [Status, Errors]),
			halt(79);
		Error ->
			io:format(standard_error, "Error: ~0p~n", [Error]),
			halt(79)
	end
endef

define hex_check_tarball.erl
	case file:read_file("$4") of
		{ok, Bin} ->
			Sum = binary:encode_hex(crypto:hash(sha256, Bin), lowercase),
			Pkg = case "$3" of
				"" -> <<"$1">>;
				_ -> <<"$3">>
			end,
			IsPre = fun(V) ->
				case string:split(V, <<"-">>) of
					[_, _] -> true;
					_ -> false
				end
			end,
			Parts = fun(V) ->
				[Core | _] = string:split(V, <<"-">>),
				[binary_to_integer(N) || N <- string:split(Core, <<".">>, all)]
			end,
			Norm = fun(Ps) ->
				lists:reverse(lists:dropwhile(fun(N) -> N =:= 0 end, lists:reverse(Ps)))
			end,
			WarnNewer = fun(Releases, Using) ->
				Stable = [maps:get(version, R) || R <- Releases,
					not maps:is_key(retired, R), not IsPre(maps:get(version, R))],
				case Stable of
					[] -> ok;
					_ ->
						Latest = lists:foldl(fun(V, Best) ->
							case Norm(Parts(V)) > Norm(Parts(Best)) of
								true -> V;
								false -> Best
							end
						end, hd(Stable), tl(Stable)),
						Newer = Norm(Parts(Latest)) > Norm(Parts(Using))
							orelse (Norm(Parts(Latest)) =:= Norm(Parts(Using)) andalso IsPre(Using)),
						case Newer of
							true ->
								io:format(standard_error,
									"Warning: newer version ~s of ~s is available (using ~s).~n",
									[Latest, Pkg, Using]);
							false ->
								ok
						end
				end
			end,
			case <<"$5">> of
				<<>> ->
					LockSum = case ($(hex_get_package.erl))(Pkg) of
						{ok, Releases} ->
							case [R || R <- Releases, maps:get(version, R) =:= <<"$(strip $2)">>] of
								[Release] ->
									case maps:get(outer_checksum, Release, <<>>) of
										<<>> ->
											io:format(standard_error,
												"Warning: no outer checksum for ~s ~s.~n",
												[Pkg, <<"$(strip $2)">>]),
											WarnNewer(Releases, <<"$(strip $2)">>),
											Sum;
										Outer ->
											case binary:encode_hex(Outer, lowercase) of
												Sum ->
													WarnNewer(Releases, <<"$(strip $2)">>),
													Sum;
												_ ->
													io:format(standard_error,
														"Error: checksum mismatch for ~s.~n",
														["$1"]),
													halt(101)
											end
									end;
								_ ->
									io:format(standard_error,
										"Error: no Hex release ~s ~s.~n",
										[Pkg, <<"$(strip $2)">>]),
									halt(103)
							end;
						{status, Status, Errors} ->
							io:format(standard_error, "Error ~b: ~0p~n", [Status, Errors]),
							halt(103);
						{verify, Reason} ->
							($(hex_verify_error.erl))("Error", Pkg, Reason),
							halt(103);
						Error ->
							io:format(standard_error, "Error: ~0p~n", [Error]),
							halt(103)
					end,
					DepLine = case "$3" of
						"" -> io_lib:format("dep_~s := hex ~s", ["$1", "$2"]);
						_ -> io_lib:format("dep_~s := hex ~s ~s", ["$1", "$2", "$3"])
					end,
					Block = iolist_to_binary([
						"ifdef ERLANG_MK_LOCK\n", DepLine, "\n",
						io_lib:format("dep_~s_commit := ~s\n", ["$1", "$2"]),
						io_lib:format("dep_~s_checksum := ~s\n", ["$1", LockSum]),
						"endif\n"
					]),
					ok = file:write_file("$6", Block, [append]),
					halt(0);
				Sum ->
					try
						true = "$7" =/= "cached",
						case ($(hex_get_package.erl))(Pkg) of
							{ok, Releases} ->
								WarnNewer(Releases, <<"$(strip $2)">>);
							{verify, Reason} ->
								($(hex_verify_error.erl))("Warning", Pkg, Reason);
							_ ->
								ok
						end
					catch _:_ ->
						ok
					end,
					halt(0);
				_ ->
					io:format(standard_error, "Error: checksum mismatch for ~s.~n", ["$1"]),
					halt(101)
			end;
		_ ->
			halt(102)
	end
endef

define hex_unpack_tarball.erl
	case hex_tarball:unpack({file, "$1"}, "$2") of
		{ok, _} ->
			halt(0);
		{error, Reason} ->
			io:format(standard_error, "Error: ~s~n", [hex_tarball:format_error(Reason)]),
			halt(1)
	end
endef

ifeq ($(CACHE_DEPS),1)

# Hex only has a package version. No need to look in the Erlang.mk packages.
define dep_fetch_hex
	mkdir -p $(CACHE_DIR)/hex; \
	$(eval hex_pkg_name := $(if $(word 3,$(dep_$1)),$(word 3,$(dep_$1)),$1)) \
	$(eval hex_tar_name := $(hex_pkg_name)-$(strip $(call query_version_hex,$1)).tar) \
	$(if $(wildcard $(CACHE_DIR)/hex/$(hex_tar_name)),,\
		$(call erlang,$(call hex_get_tarball.erl,$(hex_pkg_name),$(call query_version_hex,$1),$(NATIVE_CACHE_DIR)/hex/$(hex_tar_name))) &&) \
	$(call erlang,$(call hex_check_tarball.erl,$1,$(call query_version_hex,$1),$(word 3,$(dep_$1)),$(NATIVE_CACHE_DIR)/hex/$(hex_tar_name),$(dep_$1_checksum),$(call core_native_path,$(ERLANG_MK_LOCK_FILE)),$(if $(wildcard $(CACHE_DIR)/hex/$(hex_tar_name)),cached))) && \
	{ mkdir -p $(DEPS_DIR)/$1 && \
		$(call erlang,$(call hex_unpack_tarball.erl,$(NATIVE_CACHE_DIR)/hex/$(hex_tar_name),$(call core_native_path,$(DEPS_DIR)/$1))) && \
		find $(DEPS_DIR)/$1 \( -type f -o -type d \) -exec chmod go-w {} + \
		|| { rm -rf $(DEPS_DIR)/$1; exit 1; }; }
endef

else

# Hex only has a package version. No need to look in the Erlang.mk packages.
define dep_fetch_hex
	mkdir -p $(ERLANG_MK_TMP)/hex; \
	$(eval hex_pkg_name := $(if $(word 3,$(dep_$1)),$(word 3,$(dep_$1)),$1)) \
	$(call erlang,$(call hex_get_tarball.erl,$(hex_pkg_name),$(call query_version_hex,$1),$(NATIVE_ERLANG_MK_TMP)/hex/$1.tar)) && \
	$(call erlang,$(call hex_check_tarball.erl,$1,$(call query_version_hex,$1),$(word 3,$(dep_$1)),$(NATIVE_ERLANG_MK_TMP)/hex/$1.tar,$(dep_$1_checksum),$(call core_native_path,$(ERLANG_MK_LOCK_FILE)))) && \
	{ mkdir -p $(DEPS_DIR)/$1 && \
		$(call erlang,$(call hex_unpack_tarball.erl,$(NATIVE_ERLANG_MK_TMP)/hex/$1.tar,$(call core_native_path,$(DEPS_DIR)/$1))) && \
		find $(DEPS_DIR)/$1 \( -type f -o -type d \) -exec chmod go-w {} + \
		|| { rm -rf $(DEPS_DIR)/$1; exit 1; }; }
endef

endif

define dep_fetch_fail
	echo "Error: Unknown or invalid dependency: $1." >&2; \
	exit 78;
endef

define dep_target
$(DEPS_DIR)/$(call query_name,$1): $(if $(filter elixir,$(BUILD_DEPS) $(DEPS)),$(if $(filter-out elixir,$1),$(ERLANG_MK_TMP)/dep_built/elixir)) $(if $(filter hex,$(call query_fetch_method,$1)),$(if $(wildcard $(DEPS_DIR)/$(call query_name,$1)),,$(ERLANG_MK_TMP)/dep_built/hex_core)) | $(ERLANG_MK_TMP)
	$(eval DEP_NAME := $(call query_name,$1))
	$(eval DEP_STR := $(if $(filter $1,$(DEP_NAME)),$1,"$1 ($(DEP_NAME))"))
	$(verbose) rm -f $(ERLANG_MK_TMP)/dep_built/$(DEP_NAME)
	$(verbose) if test -d $(APPS_DIR)/$(DEP_NAME); then \
		echo "Error: Dependency" $(DEP_STR) "conflicts with application found in $(APPS_DIR)/$(DEP_NAME)." >&2; \
		exit 17; \
	fi
	$(verbose) mkdir -p $(DEPS_DIR)
	$(dep_verbose) $(call dep_fetch_$(strip $(call query_fetch_method,$1)),$1)
	$(verbose) if [ -f $(DEPS_DIR)/$1/configure.ac -o -f $(DEPS_DIR)/$1/configure.in ] \
			&& [ ! -f $(DEPS_DIR)/$1/configure ]; then \
		echo " AUTO  " $(DEP_STR); \
		cd $(DEPS_DIR)/$1 && autoreconf -Wall -vif -I m4; \
	fi
	- $(verbose) if [ -f $(DEPS_DIR)/$(DEP_NAME)/configure ]; then \
		echo " CONF  " $(DEP_STR); \
		cd $(DEPS_DIR)/$(DEP_NAME) && ./configure; \
	fi
ifeq ($(filter $1,$(NO_AUTOPATCH)),)
	$(verbose) AUTOPATCH_METHOD=`$(call dep_autopatch_detect,$1)`; \
	if [ $$$$? -eq 99 ]; then \
		echo "Elixir is currently disabled. Please set 'ELIXIR = system' in the Makefile to enable"; \
		exit 99; \
	fi; \
	$$(MAKE) --no-print-directory autopatch-$(DEP_NAME) AUTOPATCH_METHOD=$$$$AUTOPATCH_METHOD
endif

.PHONY: autopatch-$(call query_name,$1)

ifeq ($1,elixir)
autopatch-elixir::
	$$(verbose) mkdir -p $(DEPS_DIR)/elixir/lib/elixir/ebin
	$$(verbose) ln -s lib/elixir/ebin $(DEPS_DIR)/elixir/
else
autopatch-$(call query_name,$1)::
	$$(autopatch_verbose) $$(call dep_autopatch_for_$(AUTOPATCH_METHOD),$(call query_name,$1))
endif
endef

ifeq ($(origin ERLANG_MK_LOCK_FILE),undefined)
ERLANG_MK_LOCK_FILE := $(CURDIR)/lock.mk
endif
export ERLANG_MK_LOCK_FILE

-include $(ERLANG_MK_LOCK_FILE)

ifeq ($(IS_APP)$(IS_DEP),)

.PHONY: lock unlock

lock: fetch-deps
	$(verbose) if [ ! -f "$(ERLANG_MK_LOCK_FILE)" ]; then \
		echo "Error: lock.mk was not found. Fetch dependencies before locking." >&2; \
		exit 97; \
	fi
	$(verbose) grep -qx 'ERLANG_MK_LOCK := 1' "$(ERLANG_MK_LOCK_FILE)" || { \
		printf '%s\n\n' 'ERLANG_MK_LOCK := 1' | cat - "$(ERLANG_MK_LOCK_FILE)" > "$(ERLANG_MK_LOCK_FILE).tmp" && mv "$(ERLANG_MK_LOCK_FILE).tmp" "$(ERLANG_MK_LOCK_FILE)"; \
	}

unlock:
	$(verbose) if [ -f "$(ERLANG_MK_LOCK_FILE)" ]; then \
		grep -vx 'ERLANG_MK_LOCK := 1' "$(ERLANG_MK_LOCK_FILE)" | sed '1{/^$$/d;}' > "$(ERLANG_MK_LOCK_FILE).tmp" && mv "$(ERLANG_MK_LOCK_FILE).tmp" "$(ERLANG_MK_LOCK_FILE)"; \
	fi
endif

# We automatically depend on hex_core when the project isn't already.
$(if $(filter hex_core,$(DEPS) $(BUILD_DEPS) $(DOC_DEPS) $(REL_DEPS) $(TEST_DEPS)),,\
	$(eval $(call dep_target,hex_core)))

$(ERLANG_MK_TMP)/dep_built/hex_core: | $(ERLANG_MK_TMP)
	$(verbose) $(call maybe_flock,$(ERLANG_MK_TMP)/hex_core.lock,\
		if [ ! -e $(ERLANG_MK_TMP)/dep_built/hex_core ]; then \
			$(MAKE) $(DEPS_DIR)/hex_core; \
			$(MAKE) -C $(DEPS_DIR)/hex_core IS_DEP=1 DEPS= BUILD_DEPS= ALL_APPS_DIRS=; \
			mkdir -p $(ERLANG_MK_TMP)/dep_built; \
			touch $(ERLANG_MK_TMP)/dep_built/hex_core; \
		fi)

$(ERLANG_MK_TMP)/dep_built/elixir: | $(ERLANG_MK_TMP)
	$(verbose) $(call maybe_flock,$(ERLANG_MK_TMP)/elixir.lock,\
		if [ ! -e $(ERLANG_MK_TMP)/dep_built/elixir ]; then \
			$(MAKE) $(DEPS_DIR)/elixir; \
			$(MAKE) -C $(DEPS_DIR)/elixir; \
			mkdir -p $(ERLANG_MK_TMP)/dep_built; \
			touch $(ERLANG_MK_TMP)/dep_built/elixir; \
		fi)

$(foreach dep,$(BUILD_DEPS) $(DEPS),$(eval $(call dep_target,$(dep))))

ifndef IS_APP
clean:: clean-apps

clean-apps:
	$(verbose) set -e; for dep in $(ALL_APPS_DIRS) ; do \
		$(MAKE) -C $$dep clean IS_APP=1; \
	done

distclean:: distclean-apps

distclean-apps:
	$(verbose) set -e; for dep in $(ALL_APPS_DIRS) ; do \
		$(MAKE) -C $$dep distclean IS_APP=1; \
	done
endif

ifndef SKIP_DEPS
distclean:: distclean-deps

distclean-deps:
	$(gen_verbose) rm -rf $(DEPS_DIR)
endif

ifeq ($(CACHE_DEPS),1)
cacheclean:: cacheclean-git cacheclean-hex

cacheclean-git:
	$(gen_verbose) rm -rf $(CACHE_DIR)/git

cacheclean-hex:
	$(gen_verbose) rm -rf $(CACHE_DIR)/hex
endif

# Forward-declare variables used in core/deps-tools.mk. This is required
# in case plugins use them.

ERLANG_MK_RECURSIVE_DEPS_LIST = $(ERLANG_MK_TMP)/recursive-deps-list.log
ERLANG_MK_RECURSIVE_DOC_DEPS_LIST = $(ERLANG_MK_TMP)/recursive-doc-deps-list.log
ERLANG_MK_RECURSIVE_REL_DEPS_LIST = $(ERLANG_MK_TMP)/recursive-rel-deps-list.log
ERLANG_MK_RECURSIVE_TEST_DEPS_LIST = $(ERLANG_MK_TMP)/recursive-test-deps-list.log
ERLANG_MK_RECURSIVE_SHELL_DEPS_LIST = $(ERLANG_MK_TMP)/recursive-shell-deps-list.log

ERLANG_MK_QUERY_DEPS_FILE = $(ERLANG_MK_TMP)/query-deps.log
ERLANG_MK_QUERY_DOC_DEPS_FILE = $(ERLANG_MK_TMP)/query-doc-deps.log
ERLANG_MK_QUERY_REL_DEPS_FILE = $(ERLANG_MK_TMP)/query-rel-deps.log
ERLANG_MK_QUERY_TEST_DEPS_FILE = $(ERLANG_MK_TMP)/query-test-deps.log
ERLANG_MK_QUERY_SHELL_DEPS_FILE = $(ERLANG_MK_TMP)/query-shell-deps.log
