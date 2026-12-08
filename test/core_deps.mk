# Core: Packages and dependencies.

core_deps_TARGETS = $(call list_targets,core-deps)

.PHONY: core-deps $(core_deps_TARGETS)

core-deps: $(core_deps_TARGETS)

core-deps-build-c-lz4: init

	$i "Bootstrap a new OTP library named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Add lz4 to the list of build dependencies"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "BUILD_DEPS = lz4_src\ndep_lz4_src = git https://github.com/lz4/lz4 v1.8.2\n"}' $(APP)/Makefile

	$i "Build the application"
	$t $(MAKE) -C $(APP) $v

	$i "Check that all dependencies were fetched"
	$t test -d $(APP)/deps/lz4_src

	$i "Check that lz4 was compiled"
	$t test -f $(APP)/deps/lz4_src/lib/liblz4.a

	$i "Check that the application was compiled correctly"
	$t $(ERL) -pa $(APP)/ebin/ -eval " \
		[ok = application:load(App) || App <- [$(APP)]], \
		{ok, Deps} = application:get_key($(APP), applications), \
		false = lists:member(lz4, Deps), \
		halt()"

core-deps-build-erl: init

	$i "Bootstrap a new OTP library named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Add cowlib to the list of build dependencies"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "BUILD_DEPS = cowlib\n"}' $(APP)/Makefile

	$i "Build the application"
	$t $(MAKE) -C $(APP) $v

	$i "Check that all dependencies were fetched"
	$t test -d $(APP)/deps/cowlib

	$i "Check that the application was compiled correctly"
	$t $(ERL) -pa $(APP)/ebin/ $(APP)/deps/*/ebin/ -eval " \
		[ok = application:load(App) || App <- [$(APP), cowlib]], \
		{ok, Deps} = application:get_key($(APP), applications), \
		false = lists:member(cowlib, Deps), \
		halt()"

core-deps-build-js: init

	$i "Bootstrap a new OTP library named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Add jquery to the list of build dependencies"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "BUILD_DEPS = jquery\ndep_jquery = git https://github.com/jquery/jquery main\n"}' $(APP)/Makefile

	$i "Build the application"
	$t $(MAKE) -C $(APP) $v

	$i "Check that all dependencies were fetched"
	$t test -d $(APP)/deps/jquery

	$i "Check that the application was compiled correctly"
	$t $(ERL) -pa $(APP)/ebin/ -eval " \
		[ok = application:load(App) || App <- [$(APP)]], \
		{ok, Deps} = application:get_key($(APP), applications), \
		false = lists:member(jquery, Deps), \
		halt()"

core-deps-cache-git: init

	$i "Bootstrap a new OTP library named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Add Cowlib to the list of dependencies"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = cowlib\n"}' $(APP)/Makefile

	$i "Add CACHE_DEPS = 1 to the Makefile"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "CACHE_DEPS = 1\n"}' $(APP)/Makefile

	$i "Check that the cache doesn't exist yet"
	$t test ! -d $(CACHE_DIR)

	$i "Build the dependencies"
	$t $(MAKE) -C $(APP) deps $v

	$i "Check that the cache has been created"
	$t test -d $(CACHE_DIR)

	$i "Check that Cowlib was cloned in the cache"
	$t test -d $(CACHE_DIR)/git/cowlib

	$i "Distclean the application"
	$t $(MAKE) -C $(APP) distclean $v

	$i "Check that Cowlib is still in the cache"
	$t test -d $(CACHE_DIR)/git/cowlib

	$i "Break the Cowlib git link so we're forced to use the cache"
	$t echo 'dep_cowlib = git bad_url master' >> $(APP)/Makefile

	$i "Build the dependencies"
	$t $(MAKE) -C $(APP) deps $v

core-deps-cache-git-reuse: init

	$i "Bootstrap a new OTP library named $(APP)_1"
	$t mkdir $(APP)_1/
	$t cp ../erlang.mk $(APP)_1/
	$t $(MAKE) -C $(APP)_1 -f erlang.mk bootstrap-lib $v

	$i "Add Cowlib 1.0.0 to the list of dependencies"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = cowlib\ndep_cowlib = git \$$(pkg_cowlib_repo) 1.0.0\n"}' $(APP)_1/Makefile

	$i "Add CACHE_DEPS = 1 to the Makefile"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "CACHE_DEPS = 1\n"}' $(APP)_1/Makefile

	$i "Bootstrap a new OTP library named $(APP)_2"
	$t mkdir $(APP)_2/
	$t cp ../erlang.mk $(APP)_2/
	$t $(MAKE) -C $(APP)_2 -f erlang.mk bootstrap-lib $v

	$i "Add Cowlib 2.15.0 to the list of dependencies"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = cowlib\ndep_cowlib = git \$$(pkg_cowlib_repo) 2.15.0\n"}' $(APP)_2/Makefile

	$i "Add CACHE_DEPS = 1 to the Makefile"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "CACHE_DEPS = 1\n"}' $(APP)_2/Makefile

	$i "Build the dependencies in $(APP)_1"
	$t $(MAKE) -C $(APP)_1 deps $v

	$i "Check that the cache has been created"
	$t test -d $(CACHE_DIR)

	$i "Check that Cowlib was cloned in the cache"
	$t test -d $(CACHE_DIR)/git/cowlib

	$i "Build the dependencies in $(APP)_2"
	$t $(MAKE) -C $(APP)_2 deps $v

	$i "Check that $(APP)_1 cloned Cowlib 1.0.0"
	$t test "$$(cat $(APP)_1/deps/cowlib/.git/HEAD)" = "d544a494af4dbc810fc9c15eaf5cc050cced1501"

	$i "Check that $(APP)_2 cloned Cowlib 2.15.0"
	$t test "$$(cat $(APP)_2/deps/cowlib/.git/HEAD)" = "f8d0ad7f19b5dddd33cbfb089ebd2e2be2a81a5d"

core-deps-cache-hex: init

	$i "Bootstrap a new OTP library named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Add Cowlib to the list of dependencies using Hex"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = cowlib\ndep_cowlib = hex 2.12.1\n"}' $(APP)/Makefile

	$i "Add CACHE_DEPS = 1 to the Makefile"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "CACHE_DEPS = 1\n"}' $(APP)/Makefile

	$i "Check that the cache doesn't exist yet"
	$t test ! -d $(CACHE_DIR)

	$i "Build the dependencies"
	$t $(MAKE) -C $(APP) deps $v

	$i "Check that the cache has been created"
	$t test -d $(CACHE_DIR)

	$i "Check that Cowlib was cloned in the cache"
	$t test -f $(CACHE_DIR)/hex/cowlib-2.12.1.tar

	$i "Distclean the application"
	$t $(MAKE) -C $(APP) distclean $v

	$i "Check that Cowlib is still in the cache"
	$t test -f $(CACHE_DIR)/hex/cowlib-2.12.1.tar

	$i "Build the dependencies"
	$t $(MAKE) -C $(APP) deps $v

core-deps-dep-built: init

	$i "Bootstrap a new OTP library named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Add cowlib to the list of dependencies"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = cowlib\n"}' $(APP)/Makefile

	$i "Build the application"
	$t $(MAKE) -C $(APP) $v

	$i "Touch one cowlib file to mark it for recompilation"
	$t $(SLEEP)
	$t touch $(APP)/deps/cowlib/src/cow_http.erl

	$i "Check that cowlib is not rebuilt"
	$t touch $(APP)/EXPECT
	$t $(SLEEP)
	$t $(MAKE) -C $(APP) $v
	$t find $(APP)/deps/cowlib -type f -newer $(APP)/EXPECT | sort | diff $(APP)/EXPECT -
	$t rm $(APP)/EXPECT

	$i "Delete the dep_built file"
	$t rm $(APP)/.erlang.mk/dep_built/cowlib

	$i "Check that cowlib was rebuilt"
	$t printf "%s\n" \
		$(APP)/deps/cowlib/cowlib.d \
		$(APP)/deps/cowlib/ebin/cowlib.app \
		$(APP)/deps/cowlib/ebin/cow_http.beam | sort > $(APP)/EXPECT
	$t $(SLEEP)
	$t $(MAKE) -C $(APP) $v
# Files in .git might end up modified due to the id generation in the .app file.
	$t find $(APP)/deps/cowlib -type f -newer $(APP)/EXPECT | grep -v ".git" | sort | diff $(APP)/EXPECT -
	$t rm $(APP)/EXPECT

core-deps-dep-built-full: init

	$i "Bootstrap a new OTP library named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Add cowlib to the list of dependencies"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = cowlib\n"}' $(APP)/Makefile

	$i "Build the application"
	$t $(MAKE) -C $(APP) $v

	$i "Touch one cowlib file to mark it for recompilation"
	$t $(SLEEP)
	$t touch $(APP)/deps/cowlib/src/cow_http.erl

	$i "Check that cowlib is rebuilt with FULL=1"
	$t printf "%s\n" \
		$(APP)/deps/cowlib/cowlib.d \
		$(APP)/deps/cowlib/ebin/cowlib.app \
		$(APP)/deps/cowlib/ebin/cow_http.beam | sort > $(APP)/EXPECT
	$t $(SLEEP)
	$t $(MAKE) -C $(APP) FULL=1 $v
# Files in .git might end up modified due to the id generation in the .app file.
	$t find $(APP)/deps/cowlib -type f -newer $(APP)/EXPECT | grep -v ".git" | sort | diff $(APP)/EXPECT -
	$t rm $(APP)/EXPECT

core-deps-dep-built-force-full: init

	$i "Bootstrap a new OTP library named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Add cowlib to the list of dependencies"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = cowlib\n"}' $(APP)/Makefile

	$i "Build the application"
	$t $(MAKE) -C $(APP) $v

	$i "Touch one cowlib file to mark it for recompilation"
	$t $(SLEEP)
	$t touch $(APP)/deps/cowlib/src/cow_http.erl

	$i "Check that cowlib is not rebuilt if \`force_rebuild_dep\` returns false"
	$t touch $(APP)/EXPECT
	$t $(SLEEP)
	$t $(MAKE) -C $(APP) force_rebuild_dep='test $$(1) != $(CURDIR)/$(APP)/deps/cowlib' $v
	$t find $(APP)/deps/cowlib -type f -newer $(APP)/EXPECT | sort | diff $(APP)/EXPECT -
	$t rm $(APP)/EXPECT

	$i "Check that cowlib is rebuilt if \`force_rebuild_dep\` returns true"
	$t printf "%s\n" \
		$(APP)/deps/cowlib/cowlib.d \
		$(APP)/deps/cowlib/ebin/cowlib.app \
		$(APP)/deps/cowlib/ebin/cow_http.beam | sort > $(APP)/EXPECT
	$t $(SLEEP)
	$t $(MAKE) -C $(APP) force_rebuild_dep='test $$(1) = $(CURDIR)/$(APP)/deps/cowlib' $v
# Files in .git might end up modified due to the id generation in the .app file.
	$t find $(APP)/deps/cowlib -type f -newer $(APP)/EXPECT | grep -v ".git" | sort | diff $(APP)/EXPECT -
	$t rm $(APP)/EXPECT

	$i "Touch one cowlib file to mark it for recompilation"
	$t $(SLEEP)
	$t touch $(APP)/deps/cowlib/src/cow_http.erl

	$i "Check that cowlib is not rebuilt if \`FORCE_REBUILD\` is empty"
	$t touch $(APP)/EXPECT
	$t $(SLEEP)
	$t $(MAKE) -C $(APP) FORCE_REBUILD= $v
	$t find $(APP)/deps/cowlib -type f -newer $(APP)/EXPECT | sort | diff $(APP)/EXPECT -
	$t rm $(APP)/EXPECT

	$i "Check that cowlib is not rebuilt if \`FORCE_REBUILD\` does not mention cowlib"
	$t touch $(APP)/EXPECT
	$t $(SLEEP)
	$t $(MAKE) -C $(APP) FORCE_REBUILD='other_dep' $v
	$t find $(APP)/deps/cowlib -type f -newer $(APP)/EXPECT | sort | diff $(APP)/EXPECT -
	$t rm $(APP)/EXPECT

	$i "Check that cowlib is rebuilt if \`FORCE_REBUILD\` contains cowlib"
	$t printf "%s\n" \
		$(APP)/deps/cowlib/cowlib.d \
		$(APP)/deps/cowlib/ebin/cowlib.app \
		$(APP)/deps/cowlib/ebin/cow_http.beam | sort > $(APP)/EXPECT
	$t $(SLEEP)
	$t $(MAKE) -C $(APP) FORCE_REBUILD='other_dep cowlib' $v
# Files in .git might end up modified due to the id generation in the .app file.
	$t find $(APP)/deps/cowlib -type f -newer $(APP)/EXPECT | grep -v ".git" | sort | diff $(APP)/EXPECT -
	$t rm $(APP)/EXPECT

core-deps-dep-built-ln: init

	$i "Bootstrap a new OTP library named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Add cowlib to the list of dependencies"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = cowlib\n"}' $(APP)/Makefile

	$i "Clone cowlib manually inside $(APP)"
	$t git clone -q https://github.com/ninenines/cowlib $(APP)/cowlib

	$i "Link to cowlib instead of fetching the dependency"
	$t mkdir -p $(APP)/deps
	$t MSYS="$${MSYS:+$$MSYS }winsymlinks:nativestrict" ln -s ../cowlib $(APP)/deps/cowlib

	$i "Build the application"
	$t $(MAKE) -C $(APP) $v

	$i "Touch one cowlib file to mark it for recompilation"
	$t $(SLEEP)
	$t touch $(APP)/deps/cowlib/src/cow_http.erl

	$i "Check that cowlib is rebuilt"
	$t printf "%s\n" \
		$(APP)/cowlib/cowlib.d \
		$(APP)/cowlib/ebin/cowlib.app \
		$(APP)/cowlib/ebin/cow_http.beam | sort > $(APP)/EXPECT
	$t $(SLEEP)
	$t $(MAKE) -C $(APP) $v
# Files in .git might end up modified due to the id generation in the .app file.
	$t find $(APP)/cowlib -type f -newer $(APP)/EXPECT | grep -v ".git" | sort | diff $(APP)/EXPECT -
	$t rm $(APP)/EXPECT

	$i "Confirm that symlinked deps don't create dep_built"
	$t test ! -e $(APP)/.erlang.mk/dep_built/cowlib

core-deps-dep-built-rm: init

	$i "Bootstrap a new OTP library named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Add cowlib to the list of dependencies"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = cowlib\n"}' $(APP)/Makefile

	$i "Build the application"
	$t $(MAKE) -C $(APP) $v

	$i "Check that cowlib was built and the dep_built stamp exists"
	$t test -f $(APP)/deps/cowlib/ebin/cowlib.app
	$t test -f $(APP)/deps/cowlib/ebin/cow_http.beam
	$t test -f $(APP)/.erlang.mk/dep_built/cowlib

	$i "Remove only the cowlib directory"
	$t rm -rf $(APP)/deps/cowlib

	$i "Check that the dep_built stamp is still there"
	$t test -f $(APP)/.erlang.mk/dep_built/cowlib

	$i "Build the application again"
	$t $(MAKE) -C $(APP) $v

	$i "Check that cowlib was built again"
	$t test -f $(APP)/deps/cowlib/ebin/cowlib.app
	$t test -f $(APP)/deps/cowlib/ebin/cow_http.beam
	$t test -f $(APP)/.erlang.mk/dep_built/cowlib

core-deps-dep-commit: init

	$i "Bootstrap a new OTP library named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Add Cowboy 2.12.0 to the list of dependencies"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = cowboy\ndep_cowboy_commit = 2.12.0\n"}' $(APP)/Makefile

ifdef LEGACY
	$i "Add Cowboy to the applications key in the .app.src file"
	$t perl -ni.bak -e 'print;if ($$.==7) {print "\t\tcowboy,\n"}' $(APP)/src/$(APP).app.src
endif

	$i "Build the application"
	$t $(MAKE) -C $(APP) $v

	$i "Check that all dependencies were fetched"
	$t test -d $(APP)/deps/cowboy
	$t test -d $(APP)/deps/cowlib
	$t test -d $(APP)/deps/ranch

	$i "Check that the application was compiled correctly"
	$t $(ERL) -pa $(APP)/ebin/ $(APP)/deps/*/ebin/ -eval " \
		[ok = application:load(App) || App <- [$(APP), cowboy, cowlib, ranch]], \
		{ok, Deps} = application:get_key($(APP), applications), \
		true = lists:member(cowboy, Deps), \
		{ok, \"2.12.0\"} = application:get_key(cowboy, vsn), \
		halt()"

core-deps-dir: init

	$i "Bootstrap a new OTP library named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Add Cowboy to the list of dependencies with a custom DEPS_DIR"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = cowboy\nDEPS_DIR ?= \$$(CURDIR)/deep/libs\n"}' $(APP)/Makefile

ifdef LEGACY
	$i "Add Cowboy to the applications key in the .app.src file"
	$t perl -ni.bak -e 'print;if ($$.==7) {print "\t\tcowboy,\n"}' $(APP)/src/$(APP).app.src
endif

	$i "Build the application"
	$t $(MAKE) -C $(APP) $v

	$i "Check that all dependencies were fetched in the custom DEPS_DIR"
	$t test -d $(APP)/deep/libs/cowboy
	$t test -d $(APP)/deep/libs/cowlib
	$t test -d $(APP)/deep/libs/ranch

	$i "Check that the application was compiled correctly"
	$t $(ERL) -pa $(APP)/ebin/ $(APP)/deep/libs/*/ebin/ -eval " \
		[ok = application:load(App) || App <- [$(APP), cowboy, cowlib, ranch]], \
		{ok, Deps} = application:get_key($(APP), applications), \
		true = lists:member(cowboy, Deps), \
		halt()"

core-deps-doc: init

	$i "Bootstrap a new OTP library named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Generate .erl files"
	$t echo "-module(boy)." > $(APP)/src/boy.erl
	$t echo "-module(girl)." > $(APP)/src/girl.erl

	$i "Add Edown as a documentation building dependency"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DOC_DEPS = edown\ndep_edown = git https://github.com/uwiger/edown master\nEDOC_OPTS = {doclet, edown_doclet}\n"}' $(APP)/Makefile

	$i "Build the application"
	$t $(MAKE) -C $(APP) $v

	$i "Check that no dependencies were fetched"
	$t test ! -e $(APP)/deps

	$i "Check that the application was compiled correctly"
	$t $(ERL) -pa $(APP)/ebin/ -eval " \
		[ok = application:load(App) || App <- [$(APP)]], \
		{ok, Deps} = application:get_key($(APP), applications), \
		false = lists:member(edown, Deps), \
		halt()"

	$i "Build the application documentation"
	$t $(MAKE) -C $(APP) edoc $v

	$i "Check that documentation dependencies were fetched"
	$t test -d $(APP)/deps/edown

	$i "Check the Edown generated Markdown documentation"
	$t test -f $(APP)/doc/boy.md
	$t test -f $(APP)/doc/girl.md

core-deps-fetch-cp: init

	$i "Bootstrap a new OTP library named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Bootstrap a new OTP library named my_dep inside $(APP)"
	$t mkdir $(APP)/my_dep
	$t cp ../erlang.mk $(APP)/my_dep/
	$t $(MAKE) -C $(APP)/my_dep/ -f erlang.mk bootstrap-lib $v

	$i "Add my_dep to the list of dependencies"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = my_dep\ndep_my_dep = cp $(CURDIR)/$(APP)/my_dep/\n"}' $(APP)/Makefile

ifdef LEGACY
	$i "Add my_dep to the applications key in the .app.src file"
	$t perl -ni.bak -e 'print;if ($$.==7) {print "\t\tmy_dep,\n"}' $(APP)/src/$(APP).app.src
endif

	$i "Build the application"
	$t $(MAKE) -C $(APP) $v

	$i "Check that all dependencies were fetched"
	$t test -d $(APP)/deps/my_dep

	$i "Check that the application was compiled correctly"
	$t $(ERL) -pa $(APP)/ebin/ $(APP)/deps/*/ebin/ -eval " \
		[ok = application:load(App) || App <- [$(APP), my_dep]], \
		{ok, Deps} = application:get_key($(APP), applications), \
		true = lists:member(my_dep, Deps), \
		halt()"

core-deps-fetch-custom: init

	$i "Bootstrap a new OTP library named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Add dependency boop using custom fetch method beep to the list of dependencies"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = boop\ndep_boop = beep boop\ndep_fetch_beep = mkdir -p \$$(DEPS_DIR)/\$$1/ebin/\n"}' $(APP)/Makefile

ifdef LEGACY
	$i "Add boop to the applications key in the .app.src file"
	$t perl -ni.bak -e 'print;if ($$.==7) {print "\t\tboop,\n"}' $(APP)/src/$(APP).app.src
endif

	$i "Build the application"
	$t $(MAKE) -C $(APP) $v

	$i "Check that all dependencies were fetched"
	$t test -d $(APP)/deps/boop

	$i "Check that the application was compiled correctly"
	$t $(ERL) -pa $(APP)/ebin/ $(APP)/deps/*/ebin/ -eval " \
		ok = application:load($(APP)), \
		{ok, Deps} = application:get_key($(APP), applications), \
		true = lists:member(boop, Deps), \
		halt()"

core-deps-fetch-fail-bad: init

	$i "Bootstrap a new OTP library named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Add Cowlib as a dependency using a non-existing fetch method named oops"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = cowlib\ndep_cowlib = oops https://github.com/ninenines/cowlib 1.0.0\n"}' $(APP)/Makefile

	$i "Check that building the application fails"
	$t ! $(MAKE) -C $(APP) $v

core-deps-fetch-fail-unknown: init

	$i "Bootstrap a new OTP library named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Add an unknown application as a dependency"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = unknown\n"}' $(APP)/Makefile

	$i "Check that building the application fails"
	$t ! $(MAKE) -C $(APP) $v

core-deps-fetch-git: init

	$i "Bootstrap a new OTP library named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Add Cowboy 2.12.0 to the list of dependencies"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = cowboy\ndep_cowboy_commit = 2.12.0\n"}' $(APP)/Makefile

ifdef LEGACY
	$i "Add Cowboy to the applications key in the .app.src file"
	$t perl -ni.bak -e 'print;if ($$.==7) {print "\t\tcowboy,\n"}' $(APP)/src/$(APP).app.src
endif

	$i "Build the application"
	$t $(MAKE) -C $(APP) $v

	$i "Check that all dependencies were fetched"
	$t test -d $(APP)/deps/cowboy
	$t test -d $(APP)/deps/cowlib
	$t test -d $(APP)/deps/ranch

	$i "Check that the application was compiled correctly"
	$t $(ERL) -pa $(APP)/ebin/ $(APP)/deps/*/ebin/ -eval " \
		[ok = application:load(App) || App <- [$(APP), cowboy, cowlib, ranch]], \
		{ok, Deps} = application:get_key($(APP), applications), \
		true = lists:member(cowboy, Deps), \
		{ok, \"2.12.0\"} = application:get_key(cowboy, vsn), \
		halt()"

core-deps-fetch-git-clone-failure: init

	$i "Bootstrap a new OTP library named my_dep"
	$t mkdir -p $(APP)/my_dep/
	$t cp ../erlang.mk $(APP)/my_dep/
	$t $(MAKE) -C $(APP)/my_dep/ -f erlang.mk bootstrap-lib $v

	$i "Create a Git repository for my_dep"
	$t echo '-module(my_dep).' > $(APP)/my_dep/src/my_dep.erl
	$t git -C $(APP)/my_dep init -q -b master
	$t git -C $(APP)/my_dep config user.email "testsuite@erlang.mk"
	$t git -C $(APP)/my_dep config user.name "test suite"
	$t git -C $(APP)/my_dep add .
	$t git -C $(APP)/my_dep commit -q --no-gpg-sign -m "Initial commit"

	$i "Bootstrap a new OTP library named $(APP)"
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Add my_dep as a dependency"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = my_dep\ndep_my_dep = git file://$(abspath $(APP)/my_dep) master\n"}' $(APP)/Makefile

	$i "Fail git clone after it creates the dependency directory"
	$t mkdir -p $(APP)/bin
	$t real_git=`command -v git`; \
		printf '%s\n' '#!/bin/sh' \
			'if [ "$$1" = clone ]; then' \
			'  echo clone >> $(abspath $(APP)/clone.log)' \
			"  $$real_git \"\$$@\"" \
			'  exit 1' \
			'fi' \
			"exec $$real_git \"\$$@\"" > $(APP)/bin/git
	$t chmod +x $(APP)/bin/git

	$i "Fetch the dependency"
	$t ! PATH="$(abspath $(APP)/bin):$$PATH" $(MAKE) -C $(APP) deps $v

	$i "Check that the failed clone was attempted and removed"
	$t grep -qx clone $(APP)/clone.log
	$t test ! -e $(APP)/deps/my_dep

core-deps-fetch-git-insecure-allowed: init

	$i "Bootstrap a new OTP library named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Allow insecure origins and add a cleartext Git dependency"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "ALLOW_INSECURE_DEP_ORIGINS = 1\nDEPS = my_dep\ndep_my_dep = git git://example.com/my_dep.git master\n"}' $(APP)/Makefile

	$i "Install a git wrapper that records cleartext fetches and fails them"
	$t mkdir -p $(APP)/bin
	$t real_git=`command -v git`; \
		printf '%s\n' '#!/bin/sh' \
			'printf "%s\n" "$$*" >> $(abspath $(APP)/git.log)' \
			'case "$$*" in' \
			'  *[gG][iI][tT]://*|*[hH][tT][tT][pP]://*) exit 1;;' \
			'esac' \
			"exec $$real_git \"\$$@\"" > $(APP)/bin/git
	$t chmod +x $(APP)/bin/git

	$i "Fetch the dependency"
	$t ! PATH="$(abspath $(APP)/bin):$$PATH" $(MAKE) -C $(APP) --no-print-directory deps V=0 >$(APP)/fetch.log 2>&1

	$i "Check that the cleartext origin reached git and was not refused"
	$t grep -q 'git://example.com/my_dep.git' $(APP)/git.log
	$t ! grep -q 'refusing insecure origin' $(APP)/fetch.log
	$t test ! -e $(APP)/deps/my_dep
	$t test ! -e $(APP)/lock.mk

core-deps-fetch-git-insecure-ftp: init

	$i "Bootstrap a new OTP library named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Add a dependency with an ftp:// origin"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = my_dep\ndep_my_dep = git ftp://example.com/my_dep.git master\n"}' $(APP)/Makefile

	$i "Install a git wrapper that records cleartext fetches and fails them"
	$t mkdir -p $(APP)/bin
	$t real_git=`command -v git`; \
		printf '%s\n' '#!/bin/sh' \
			'printf "%s\n" "$$*" >> $(abspath $(APP)/git.log)' \
			'case "$$*" in' \
			'  *[fF][tT][pP]://*) exit 1;;' \
			'esac' \
			"exec $$real_git \"\$$@\"" > $(APP)/bin/git
	$t chmod +x $(APP)/bin/git

	$i "Fetch the dependency"
	$t ! PATH="$(abspath $(APP)/bin):$$PATH" $(MAKE) -C $(APP) --no-print-directory deps V=0 >$(APP)/fetch.log 2>&1

	$i "Check that the ftp:// origin was refused before git ran"
	$t grep -q 'Error: refusing insecure origin for my_dep (ftp://example.com/my_dep.git). Set ALLOW_INSECURE_DEP_ORIGINS=1 to allow it.' $(APP)/fetch.log
	$t grep -q 'Error 80' $(APP)/fetch.log
	$t test ! -e $(APP)/git.log
	$t test ! -e $(APP)/deps/my_dep
	$t test ! -e $(APP)/lock.mk

core-deps-fetch-git-insecure-ftps: init

	$i "Bootstrap a new OTP library named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Add a dependency with an ftps:// origin"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = my_dep\ndep_my_dep = git ftps://example.com/my_dep.git master\n"}' $(APP)/Makefile

	$i "Install a git wrapper that records the fetch and fails it"
	$t mkdir -p $(APP)/bin
	$t real_git=`command -v git`; \
		printf '%s\n' '#!/bin/sh' \
			'printf "%s\n" "$$*" >> $(abspath $(APP)/git.log)' \
			'case "$$*" in' \
			'  *[fF][tT][pP][sS]://*) exit 1;;' \
			'esac' \
			"exec $$real_git \"\$$@\"" > $(APP)/bin/git
	$t chmod +x $(APP)/bin/git

	$i "Fetch the dependency"
	$t ! PATH="$(abspath $(APP)/bin):$$PATH" $(MAKE) -C $(APP) --no-print-directory deps V=0 >$(APP)/fetch.log 2>&1

	$i "Check that the ftps:// origin reached git and was not refused"
	$t grep -q 'ftps://example.com/my_dep.git' $(APP)/git.log
	$t ! grep -q 'refusing insecure origin' $(APP)/fetch.log
	$t test ! -e $(APP)/deps/my_dep
	$t test ! -e $(APP)/lock.mk

core-deps-fetch-git-insecure-github-git: init

	$i "Bootstrap a new OTP library named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Add Cowlib using a git://github.com origin"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = cowlib\ndep_cowlib = git git://github.com/ninenines/cowlib 2.15.0\n"}' $(APP)/Makefile

ifdef LEGACY
	$i "Add Cowlib to the applications key in the .app.src file"
	$t perl -ni.bak -e 'print;if ($$.==7) {print "\t\tcowlib,\n"}' $(APP)/src/$(APP).app.src
endif

	$i "Build the application"
	$t $(MAKE) -C $(APP) $v

	$i "Check that the origin was rewritten to https and recorded"
	$t origin=`git -C $(APP)/deps/cowlib remote get-url origin` && \
		if [ -d "$$origin" ]; then origin=`git -C "$$origin" remote get-url origin`; fi && \
		test "$$origin" = https://github.com/ninenines/cowlib
	$t grep -q 'dep_cowlib := git https://github.com/ninenines/cowlib ' $(APP)/lock.mk
	$t ! grep -q 'git://' $(APP)/lock.mk
	$t ! grep -q 'http://' $(APP)/lock.mk

core-deps-fetch-git-insecure-github-http: init

	$i "Bootstrap a new OTP library named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Add Cowlib using an http://github.com origin"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = cowlib\ndep_cowlib = git http://github.com/ninenines/cowlib 2.15.0\n"}' $(APP)/Makefile

ifdef LEGACY
	$i "Add Cowlib to the applications key in the .app.src file"
	$t perl -ni.bak -e 'print;if ($$.==7) {print "\t\tcowlib,\n"}' $(APP)/src/$(APP).app.src
endif

	$i "Build the application"
	$t $(MAKE) -C $(APP) $v

	$i "Check that the origin was rewritten to https and recorded"
	$t origin=`git -C $(APP)/deps/cowlib remote get-url origin` && \
		if [ -d "$$origin" ]; then origin=`git -C "$$origin" remote get-url origin`; fi && \
		test "$$origin" = https://github.com/ninenines/cowlib
	$t grep -q 'dep_cowlib := git https://github.com/ninenines/cowlib ' $(APP)/lock.mk
	$t ! grep -q 'git://' $(APP)/lock.mk
	$t ! grep -q 'http://' $(APP)/lock.mk

core-deps-fetch-git-insecure-http: init

	$i "Bootstrap a new OTP library named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Add a dependency with an http:// origin"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = my_dep\ndep_my_dep = git http://example.com/my_dep.git master\n"}' $(APP)/Makefile

	$i "Install a git wrapper that records cleartext fetches and fails them"
	$t mkdir -p $(APP)/bin
	$t real_git=`command -v git`; \
		printf '%s\n' '#!/bin/sh' \
			'printf "%s\n" "$$*" >> $(abspath $(APP)/git.log)' \
			'case "$$*" in' \
			'  *[gG][iI][tT]://*|*[hH][tT][tT][pP]://*) exit 1;;' \
			'esac' \
			"exec $$real_git \"\$$@\"" > $(APP)/bin/git
	$t chmod +x $(APP)/bin/git

	$i "Fetch the dependency"
	$t ! PATH="$(abspath $(APP)/bin):$$PATH" $(MAKE) -C $(APP) --no-print-directory deps V=0 >$(APP)/fetch.log 2>&1

	$i "Check that the http:// origin was refused before git ran"
	$t grep -q 'Error: refusing insecure origin for my_dep (http://example.com/my_dep.git). Set ALLOW_INSECURE_DEP_ORIGINS=1 to allow it.' $(APP)/fetch.log
	$t grep -q 'Error 80' $(APP)/fetch.log
	$t test ! -e $(APP)/git.log
	$t test ! -e $(APP)/deps/my_dep
	$t test ! -e $(APP)/lock.mk

core-deps-fetch-git-insecure-http-ipv6: init

	$i "Bootstrap a new OTP library named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Add a dependency with an http:// origin and a compressed IPv6 address"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = my_dep\ndep_my_dep = git http://[::1]/my_dep.git master\n"}' $(APP)/Makefile

	$i "Install a git wrapper that records cleartext fetches and fails them"
	$t mkdir -p $(APP)/bin
	$t real_git=`command -v git`; \
		printf '%s\n' '#!/bin/sh' \
			'printf "%s\n" "$$*" >> $(abspath $(APP)/git.log)' \
			'case "$$*" in' \
			'  *[hH][tT][tT][pP]://*) exit 1;;' \
			'esac' \
			"exec $$real_git \"\$$@\"" > $(APP)/bin/git
	$t chmod +x $(APP)/bin/git

	$i "Fetch the dependency"
	$t ! PATH="$(abspath $(APP)/bin):$$PATH" $(MAKE) -C $(APP) --no-print-directory deps V=0 >$(APP)/fetch.log 2>&1

	$i "Check that the http:// IPv6 origin was refused before git ran"
	$t grep -F -q 'Error: refusing insecure origin for my_dep (http://[::1]/my_dep.git). Set ALLOW_INSECURE_DEP_ORIGINS=1 to allow it.' $(APP)/fetch.log
	$t grep -q 'Error 80' $(APP)/fetch.log
	$t test ! -e $(APP)/git.log
	$t test ! -e $(APP)/deps/my_dep
	$t test ! -e $(APP)/lock.mk

core-deps-fetch-git-insecure-lookalike: init

	$i "Bootstrap a new OTP library named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Add a dependency whose host only starts with github.com"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = my_dep\ndep_my_dep = git http://github.com.evil/ninenines/cowlib master\n"}' $(APP)/Makefile

	$i "Install a git wrapper that records cleartext fetches and fails them"
	$t mkdir -p $(APP)/bin
	$t real_git=`command -v git`; \
		printf '%s\n' '#!/bin/sh' \
			'printf "%s\n" "$$*" >> $(abspath $(APP)/git.log)' \
			'case "$$*" in' \
			'  *[gG][iI][tT]://*|*[hH][tT][tT][pP]://*) exit 1;;' \
			'esac' \
			"exec $$real_git \"\$$@\"" > $(APP)/bin/git
	$t chmod +x $(APP)/bin/git

	$i "Fetch the dependency"
	$t ! PATH="$(abspath $(APP)/bin):$$PATH" $(MAKE) -C $(APP) --no-print-directory deps V=0 >$(APP)/fetch.log 2>&1

	$i "Check that the lookalike host was refused and not rewritten"
	$t grep -q 'Error: refusing insecure origin for my_dep (http://github.com.evil/ninenines/cowlib). Set ALLOW_INSECURE_DEP_ORIGINS=1 to allow it.' $(APP)/fetch.log
	$t grep -q 'Error 80' $(APP)/fetch.log
	$t test ! -e $(APP)/git.log
	$t test ! -e $(APP)/deps/my_dep
	$t test ! -e $(APP)/lock.mk

core-deps-fetch-git-insecure-refused: init

	$i "Bootstrap a new OTP library named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Add a dependency with a git:// origin"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = my_dep\ndep_my_dep = git git://example.com/my_dep.git master\n"}' $(APP)/Makefile

	$i "Install a git wrapper that records cleartext fetches and fails them"
	$t mkdir -p $(APP)/bin
	$t real_git=`command -v git`; \
		printf '%s\n' '#!/bin/sh' \
			'printf "%s\n" "$$*" >> $(abspath $(APP)/git.log)' \
			'case "$$*" in' \
			'  *[gG][iI][tT]://*|*[hH][tT][tT][pP]://*) exit 1;;' \
			'esac' \
			"exec $$real_git \"\$$@\"" > $(APP)/bin/git
	$t chmod +x $(APP)/bin/git

	$i "Fetch the dependency"
	$t ! PATH="$(abspath $(APP)/bin):$$PATH" $(MAKE) -C $(APP) --no-print-directory deps V=0 >$(APP)/fetch.log 2>&1

	$i "Check that the git:// origin was refused before git ran"
	$t grep -q 'Error: refusing insecure origin for my_dep (git://example.com/my_dep.git). Set ALLOW_INSECURE_DEP_ORIGINS=1 to allow it.' $(APP)/fetch.log
	$t grep -q 'Error 80' $(APP)/fetch.log
	$t test ! -e $(APP)/git.log
	$t test ! -e $(APP)/deps/my_dep
	$t test ! -e $(APP)/lock.mk

core-deps-fetch-git-insecure-subfolder: init

	$i "Bootstrap a new OTP library named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Add a git-subfolder dependency with a git:// origin"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = my_dep\ndep_my_dep = git-subfolder git://example.com/repo.git master my_dep\n"}' $(APP)/Makefile

	$i "Install a git wrapper that records cleartext fetches and fails them"
	$t mkdir -p $(APP)/bin
	$t real_git=`command -v git`; \
		printf '%s\n' '#!/bin/sh' \
			'printf "%s\n" "$$*" >> $(abspath $(APP)/git.log)' \
			'case "$$*" in' \
			'  *[gG][iI][tT]://*|*[hH][tT][tT][pP]://*) exit 1;;' \
			'esac' \
			"exec $$real_git \"\$$@\"" > $(APP)/bin/git
	$t chmod +x $(APP)/bin/git

	$i "Fetch the dependency"
	$t ! PATH="$(abspath $(APP)/bin):$$PATH" $(MAKE) -C $(APP) --no-print-directory deps V=0 >$(APP)/fetch.log 2>&1

	$i "Check that the git-subfolder origin was refused before git ran"
	$t grep -q 'Error: refusing insecure origin for my_dep (git://example.com/repo.git). Set ALLOW_INSECURE_DEP_ORIGINS=1 to allow it.' $(APP)/fetch.log
	$t grep -q 'Error 80' $(APP)/fetch.log
	$t test ! -e $(APP)/git.log
	$t test ! -e $(APP)/deps/my_dep
	$t test ! -e $(APP)/.erlang.mk/git-subfolder/my_dep
	$t test ! -e $(APP)/lock.mk

core-deps-fetch-git-insecure-transitive: init

	$i "Bootstrap a new OTP library named my_dep"
	$t mkdir -p $(APP)/my_dep/
	$t cp ../erlang.mk $(APP)/my_dep/
	$t $(MAKE) -C $(APP)/my_dep/ -f erlang.mk bootstrap-lib $v

	$i "Make my_dep depend on a cleartext Git origin"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = other\ndep_other = git git://example.com/other.git master\n"}' $(APP)/my_dep/Makefile
	$t echo '-module(my_dep).' > $(APP)/my_dep/src/my_dep.erl
	$t git -C $(APP)/my_dep init -q -b master
	$t git -C $(APP)/my_dep config user.email "testsuite@erlang.mk"
	$t git -C $(APP)/my_dep config user.name "test suite"
	$t git -C $(APP)/my_dep add .
	$t git -C $(APP)/my_dep commit -q --no-gpg-sign -m "Initial commit"

	$i "Bootstrap a new OTP library named $(APP)"
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Add my_dep as a dependency"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = my_dep\ndep_my_dep = git file://$(abspath $(APP)/my_dep) master\n"}' $(APP)/Makefile

	$i "Install a git wrapper that records cleartext fetches and fails them"
	$t mkdir -p $(APP)/bin
	$t real_git=`command -v git`; \
		printf '%s\n' '#!/bin/sh' \
			'printf "%s\n" "$$*" >> $(abspath $(APP)/git.log)' \
			'case "$$*" in' \
			'  *[gG][iI][tT]://*|*[hH][tT][tT][pP]://*) exit 1;;' \
			'esac' \
			"exec $$real_git \"\$$@\"" > $(APP)/bin/git
	$t chmod +x $(APP)/bin/git

	$i "Fetch the dependency"
	$t ! PATH="$(abspath $(APP)/bin):$$PATH" $(MAKE) -C $(APP) --no-print-directory deps V=0 >$(APP)/fetch.log 2>&1

	$i "Check that the dependency's cleartext origin was refused"
	$t grep -q 'Error: refusing insecure origin for other (git://example.com/other.git). Set ALLOW_INSECURE_DEP_ORIGINS=1 to allow it.' $(APP)/fetch.log
	$t ! grep -q 'git://example.com/other.git' $(APP)/git.log
	$t test ! -e $(APP)/deps/my_dep/deps/other

core-deps-fetch-git-insecure-transitive-allowed: init

	$i "Bootstrap a new OTP library named my_dep"
	$t mkdir -p $(APP)/my_dep/
	$t cp ../erlang.mk $(APP)/my_dep/
	$t $(MAKE) -C $(APP)/my_dep/ -f erlang.mk bootstrap-lib $v

	$i "Make my_dep depend on a cleartext Git origin"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = other\ndep_other = git git://example.com/other.git master\n"}' $(APP)/my_dep/Makefile
	$t echo '-module(my_dep).' > $(APP)/my_dep/src/my_dep.erl
	$t git -C $(APP)/my_dep init -q -b master
	$t git -C $(APP)/my_dep config user.email "testsuite@erlang.mk"
	$t git -C $(APP)/my_dep config user.name "test suite"
	$t git -C $(APP)/my_dep add .
	$t git -C $(APP)/my_dep commit -q --no-gpg-sign -m "Initial commit"

	$i "Bootstrap a new OTP library named $(APP)"
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Allow insecure origins and add my_dep as a dependency"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "ALLOW_INSECURE_DEP_ORIGINS = 1\nDEPS = my_dep\ndep_my_dep = git file://$(abspath $(APP)/my_dep) master\n"}' $(APP)/Makefile

	$i "Install a git wrapper that records cleartext fetches and fails them"
	$t mkdir -p $(APP)/bin
	$t real_git=`command -v git`; \
		printf '%s\n' '#!/bin/sh' \
			'printf "%s\n" "$$*" >> $(abspath $(APP)/git.log)' \
			'case "$$*" in' \
			'  *[gG][iI][tT]://*|*[hH][tT][tT][pP]://*) exit 1;;' \
			'esac' \
			"exec $$real_git \"\$$@\"" > $(APP)/bin/git
	$t chmod +x $(APP)/bin/git

	$i "Fetch the dependency"
	$t ! PATH="$(abspath $(APP)/bin):$$PATH" $(MAKE) -C $(APP) --no-print-directory deps V=0 >$(APP)/fetch.log 2>&1

	$i "Check that the dependency inherited the allow flag"
	$t grep -q 'git://example.com/other.git' $(APP)/git.log
	$t ! grep -q 'refusing insecure origin' $(APP)/fetch.log

core-deps-fetch-git-insecure-transport: init

	$i "Bootstrap a new OTP library named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Add a dependency with a remote-helper origin"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = my_dep\ndep_my_dep = git ext_helper::https://example.com/my_dep.git master\n"}' $(APP)/Makefile

	$i "Install a git wrapper that records helper fetches and fails them"
	$t mkdir -p $(APP)/bin
	$t real_git=`command -v git`; \
		printf '%s\n' '#!/bin/sh' \
			'printf "%s\n" "$$*" >> $(abspath $(APP)/git.log)' \
			'case "$$*" in' \
			'  *::*) exit 1;;' \
			'esac' \
			"exec $$real_git \"\$$@\"" > $(APP)/bin/git
	$t chmod +x $(APP)/bin/git

	$i "Fetch the dependency"
	$t ! PATH="$(abspath $(APP)/bin):$$PATH" $(MAKE) -C $(APP) --no-print-directory deps V=0 >$(APP)/fetch.log 2>&1

	$i "Check that the remote-helper origin was refused before git ran"
	$t grep -q 'Error: refusing insecure origin for my_dep (ext_helper::https://example.com/my_dep.git). Set ALLOW_INSECURE_DEP_ORIGINS=1 to allow it.' $(APP)/fetch.log
	$t grep -q 'Error 80' $(APP)/fetch.log
	$t test ! -e $(APP)/git.log
	$t test ! -e $(APP)/deps/my_dep
	$t test ! -e $(APP)/lock.mk

core-deps-fetch-git-insecure-transport-helper: init

	$i "Bootstrap a new OTP library named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Add a remote helper whose address contains an IPv6 literal"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = my_dep\ndep_my_dep = git ext_helper::https://[::1]/my_dep.git master\n"}' $(APP)/Makefile

	$i "Install a git wrapper that records helper fetches and fails them"
	$t mkdir -p $(APP)/bin
	$t real_git=`command -v git`; \
		printf '%s\n' '#!/bin/sh' \
			'printf "%s\n" "$$*" >> $(abspath $(APP)/git.log)' \
			'case "$$*" in' \
			'  *::*) exit 1;;' \
			'esac' \
			"exec $$real_git \"\$$@\"" > $(APP)/bin/git
	$t chmod +x $(APP)/bin/git

	$i "Fetch the dependency"
	$t ! PATH="$(abspath $(APP)/bin):$$PATH" $(MAKE) -C $(APP) --no-print-directory deps V=0 >$(APP)/fetch.log 2>&1

	$i "Check that the remote helper was refused before git ran"
	$t grep -F -q 'Error: refusing insecure origin for my_dep (ext_helper::https://[::1]/my_dep.git). Set ALLOW_INSECURE_DEP_ORIGINS=1 to allow it.' $(APP)/fetch.log
	$t grep -q 'Error 80' $(APP)/fetch.log
	$t test ! -e $(APP)/git.log
	$t test ! -e $(APP)/deps/my_dep
	$t test ! -e $(APP)/lock.mk

core-deps-fetch-git-insecure-transport-ipv6: init

	$i "Bootstrap a new OTP library named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Add a dependency with a compressed IPv6 origin"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = my_dep\ndep_my_dep = git https://[::1]/my_dep.git master\n"}' $(APP)/Makefile

	$i "Install a git wrapper that records the fetch and fails it"
	$t mkdir -p $(APP)/bin
	$t real_git=`command -v git`; \
		printf '%s\n' '#!/bin/sh' \
			'printf "%s\n" "$$*" >> $(abspath $(APP)/git.log)' \
			'case "$$*" in' \
			'  *::*) exit 1;;' \
			'esac' \
			"exec $$real_git \"\$$@\"" > $(APP)/bin/git
	$t chmod +x $(APP)/bin/git

	$i "Fetch the dependency"
	$t ! PATH="$(abspath $(APP)/bin):$$PATH" $(MAKE) -C $(APP) --no-print-directory deps V=0 >$(APP)/fetch.log 2>&1

	$i "Check that the IPv6 origin reached git and was not refused"
	$t grep -F -q 'https://[::1]/my_dep.git' $(APP)/git.log
	$t ! grep -q 'refusing insecure origin' $(APP)/fetch.log
	$t test ! -e $(APP)/deps/my_dep
	$t test ! -e $(APP)/lock.mk

core-deps-fetch-git-insecure-transport-ipv6-full: init

	$i "Bootstrap a new OTP library named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Add a dependency with a compressed IPv6 address that does not start with ::"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = my_dep\ndep_my_dep = git https://[2001:db8::1]/my_dep.git master\n"}' $(APP)/Makefile

	$i "Install a git wrapper that records the fetch and fails it"
	$t mkdir -p $(APP)/bin
	$t real_git=`command -v git`; \
		printf '%s\n' '#!/bin/sh' \
			'printf "%s\n" "$$*" >> $(abspath $(APP)/git.log)' \
			'case "$$*" in' \
			'  *::*) exit 1;;' \
			'esac' \
			"exec $$real_git \"\$$@\"" > $(APP)/bin/git
	$t chmod +x $(APP)/bin/git

	$i "Fetch the dependency"
	$t ! PATH="$(abspath $(APP)/bin):$$PATH" $(MAKE) -C $(APP) --no-print-directory deps V=0 >$(APP)/fetch.log 2>&1

	$i "Check that the IPv6 origin reached git and was not refused"
	$t grep -F -q 'https://[2001:db8::1]/my_dep.git' $(APP)/git.log
	$t ! grep -q 'refusing insecure origin' $(APP)/fetch.log
	$t test ! -e $(APP)/deps/my_dep
	$t test ! -e $(APP)/lock.mk

core-deps-fetch-git-insecure-transport-scp: init

	$i "Bootstrap a new OTP library named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Add a dependency with an scp-style compressed IPv6 origin"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = my_dep\ndep_my_dep = git git@[::1]:my_dep.git master\n"}' $(APP)/Makefile

	$i "Install a git wrapper that records the fetch and fails it"
	$t mkdir -p $(APP)/bin
	$t real_git=`command -v git`; \
		printf '%s\n' '#!/bin/sh' \
			'printf "%s\n" "$$*" >> $(abspath $(APP)/git.log)' \
			'case "$$*" in' \
			'  *::*) exit 1;;' \
			'esac' \
			"exec $$real_git \"\$$@\"" > $(APP)/bin/git
	$t chmod +x $(APP)/bin/git

	$i "Fetch the dependency"
	$t ! PATH="$(abspath $(APP)/bin):$$PATH" $(MAKE) -C $(APP) --no-print-directory deps V=0 >$(APP)/fetch.log 2>&1

	$i "Check that the scp-style IPv6 origin reached git and was not refused"
	$t grep -F -q 'git@[::1]:my_dep.git' $(APP)/git.log
	$t ! grep -q 'refusing insecure origin' $(APP)/fetch.log
	$t test ! -e $(APP)/deps/my_dep
	$t test ! -e $(APP)/lock.mk

core-deps-fetch-git-insecure-transport-scp-full: init

	$i "Bootstrap a new OTP library named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Add a dependency with an scp-style IPv6 origin that does not start with ::"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = my_dep\ndep_my_dep = git git@[2001:db8::1]:my_dep.git master\n"}' $(APP)/Makefile

	$i "Install a git wrapper that records the fetch and fails it"
	$t mkdir -p $(APP)/bin
	$t real_git=`command -v git`; \
		printf '%s\n' '#!/bin/sh' \
			'printf "%s\n" "$$*" >> $(abspath $(APP)/git.log)' \
			'case "$$*" in' \
			'  *::*) exit 1;;' \
			'esac' \
			"exec $$real_git \"\$$@\"" > $(APP)/bin/git
	$t chmod +x $(APP)/bin/git

	$i "Fetch the dependency"
	$t ! PATH="$(abspath $(APP)/bin):$$PATH" $(MAKE) -C $(APP) --no-print-directory deps V=0 >$(APP)/fetch.log 2>&1

	$i "Check that the scp-style IPv6 origin reached git and was not refused"
	$t grep -F -q 'git@[2001:db8::1]:my_dep.git' $(APP)/git.log
	$t ! grep -q 'refusing insecure origin' $(APP)/fetch.log
	$t test ! -e $(APP)/deps/my_dep
	$t test ! -e $(APP)/lock.mk

core-deps-fetch-git-insecure-uppercase: init

	$i "Bootstrap a new OTP library named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Add a dependency with an uppercase HTTP:// origin"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = my_dep\ndep_my_dep = git HTTP://example.com/my_dep.git master\n"}' $(APP)/Makefile

	$i "Install a git wrapper that records cleartext fetches and fails them"
	$t mkdir -p $(APP)/bin
	$t real_git=`command -v git`; \
		printf '%s\n' '#!/bin/sh' \
			'printf "%s\n" "$$*" >> $(abspath $(APP)/git.log)' \
			'case "$$*" in' \
			'  *[gG][iI][tT]://*|*[hH][tT][tT][pP]://*) exit 1;;' \
			'esac' \
			"exec $$real_git \"\$$@\"" > $(APP)/bin/git
	$t chmod +x $(APP)/bin/git

	$i "Fetch the dependency"
	$t ! PATH="$(abspath $(APP)/bin):$$PATH" $(MAKE) -C $(APP) --no-print-directory deps V=0 >$(APP)/fetch.log 2>&1

	$i "Check that the uppercase origin was refused before git ran"
	$t grep -q 'Error: refusing insecure origin for my_dep (HTTP://example.com/my_dep.git). Set ALLOW_INSECURE_DEP_ORIGINS=1 to allow it.' $(APP)/fetch.log
	$t grep -q 'Error 80' $(APP)/fetch.log
	$t test ! -e $(APP)/git.log
	$t test ! -e $(APP)/deps/my_dep
	$t test ! -e $(APP)/lock.mk

core-deps-fetch-git-insecure-value: init

	$i "Bootstrap a new OTP library named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Set the allow flag to a value other than 1 and add a cleartext Git dependency"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "ALLOW_INSECURE_DEP_ORIGINS = yes\nDEPS = my_dep\ndep_my_dep = git git://example.com/my_dep.git master\n"}' $(APP)/Makefile

	$i "Install a git wrapper that records cleartext fetches and fails them"
	$t mkdir -p $(APP)/bin
	$t real_git=`command -v git`; \
		printf '%s\n' '#!/bin/sh' \
			'printf "%s\n" "$$*" >> $(abspath $(APP)/git.log)' \
			'case "$$*" in' \
			'  *[gG][iI][tT]://*|*[hH][tT][tT][pP]://*) exit 1;;' \
			'esac' \
			"exec $$real_git \"\$$@\"" > $(APP)/bin/git
	$t chmod +x $(APP)/bin/git

	$i "Fetch the dependency"
	$t ! PATH="$(abspath $(APP)/bin):$$PATH" $(MAKE) -C $(APP) --no-print-directory deps V=0 >$(APP)/fetch.log 2>&1

	$i "Check that only the value 1 allows a cleartext origin"
	$t grep -q 'Error: refusing insecure origin for my_dep (git://example.com/my_dep.git). Set ALLOW_INSECURE_DEP_ORIGINS=1 to allow it.' $(APP)/fetch.log
	$t grep -q 'Error 80' $(APP)/fetch.log
	$t test ! -e $(APP)/git.log
	$t test ! -e $(APP)/deps/my_dep
	$t test ! -e $(APP)/lock.mk

core-deps-fetch-git-subfolder: init

	$i "Bootstrap a new OTP library named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Bootstrap a new OTP library named my_dep as a subfolder inside $(APP)"
	$t mkdir -p $(APP)/git_repo/my_dep
	$t cp ../erlang.mk $(APP)/git_repo/my_dep/
	$t $(MAKE) -C $(APP)/git_repo/my_dep/ -f erlang.mk bootstrap-lib $v
# Create an empty file so src/ gets committed.
	$t touch $(APP)/git_repo/my_dep/src/README
	$t cd $(APP)/git_repo && \
		git init -q -b master && \
		git config user.email "testsuite@erlang.mk" && \
		git config user.name "test suite" && \
		git add . && \
		git commit -q --no-gpg-sign -m "Tests"

	$i "Add my_dep to the list of dependencies"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = my_dep\ndep_my_dep = git-subfolder file://$(abspath $(APP)/git_repo) master my_dep\n"}' $(APP)/Makefile

ifdef LEGACY
	$i "Add my_dep to the applications key in the .app.src file"
	$t perl -ni.bak -e 'print;if ($$.==7) {print "\t\tmy_dep,\n"}' $(APP)/src/$(APP).app.src
endif

	$i "Build the application"
	$t $(MAKE) -C $(APP) $v

	$i "Check that the dependency was fetched"
	$t test -d $(APP)/deps/my_dep

	$i "Check that the application was compiled correctly"
	$t $(ERL) -pa $(APP)/ebin/ $(APP)/deps/*/ebin/ -eval " \
		[ok = application:load(App) || App <- [$(APP), my_dep]], \
		{ok, Deps} = application:get_key($(APP), applications), \
		true = lists:member(my_dep, Deps), \
		halt()"

core-deps-fetch-git-subfolder-clone-failure: init

	$i "Bootstrap a new OTP library named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Bootstrap a new OTP library named my_dep as a subfolder inside $(APP)"
	$t mkdir -p $(APP)/git_repo/my_dep
	$t cp ../erlang.mk $(APP)/git_repo/my_dep/
	$t $(MAKE) -C $(APP)/git_repo/my_dep/ -f erlang.mk bootstrap-lib $v
	$t touch $(APP)/git_repo/my_dep/src/README
	$t cd $(APP)/git_repo && \
		git init -q -b master && \
		git config user.email "testsuite@erlang.mk" && \
		git config user.name "test suite" && \
		git add . && \
		git commit -q --no-gpg-sign -m "Tests"

	$i "Add my_dep to the list of dependencies"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = my_dep\ndep_my_dep = git-subfolder file://$(abspath $(APP)/git_repo) master my_dep\n"}' $(APP)/Makefile

	$i "Fail git clone after it creates the dependency directory"
	$t mkdir -p $(APP)/bin
	$t real_git=`command -v git`; \
		printf '%s\n' '#!/bin/sh' \
			'if [ "$$1" = clone ]; then' \
			'  echo clone >> $(abspath $(APP)/clone.log)' \
			"  $$real_git \"\$$@\"" \
			'  exit 1' \
			'fi' \
			"exec $$real_git \"\$$@\"" > $(APP)/bin/git
	$t chmod +x $(APP)/bin/git

	$i "Fetch the dependency"
	$t ! PATH="$(abspath $(APP)/bin):$$PATH" $(MAKE) -C $(APP) deps $v

	$i "Check that the failed clone was attempted and removed"
	$t grep -qx clone $(APP)/clone.log
	$t test ! -e $(APP)/.erlang.mk/git-subfolder/my_dep
	$t test ! -e $(APP)/deps/my_dep

core-deps-fetch-git-submodule: init

	$i "Bootstrap a new OTP library named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Bootstrap a new OTP library named my_dep inside $(APP)"
	$t mkdir $(APP)/my_dep
	$t cp ../erlang.mk $(APP)/my_dep/
	$t $(MAKE) -C $(APP)/my_dep/ -f erlang.mk bootstrap-lib $v
# Create an empty file so src/ gets committed.
	$t touch $(APP)/my_dep/src/README
	$t cd $(APP)/my_dep && \
		git init -q -b master && \
		git config user.email "testsuite@erlang.mk" && \
		git config user.name "test suite" && \
		git add . && \
		git commit -q --no-gpg-sign -m "Tests"

	$i "Add the submodule to my_dep"
	$t mkdir $(APP)/deps
	$t cd $(APP) && \
		git init -q -b master && \
		git -c protocol.file.allow=always submodule -q add file://$(abspath $(APP)/my_dep) deps/my_dep && \
		git config user.email "testsuite@erlang.mk" && \
		git config user.name "test suite" && \
		git add . && \
		git commit -q --no-gpg-sign -m "Tests"

	$i "Distclean the application"
	$t $(MAKE) -C $(APP) distclean $v

	$i "Add my_dep to the list of dependencies"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = my_dep\ndep_my_dep = git-submodule\n"}' $(APP)/Makefile

ifdef LEGACY
	$i "Add my_dep to the applications key in the .app.src file"
	$t perl -ni.bak -e 'print;if ($$.==7) {print "\t\tmy_dep,\n"}' $(APP)/src/$(APP).app.src
endif

	$i "Build the application"
	$t $(MAKE) -C $(APP) $v

	$i "Check that all dependencies were fetched"
	$t test -d $(APP)/deps/my_dep

	$i "Check that the application was compiled correctly"
	$t $(ERL) -pa $(APP)/ebin/ $(APP)/deps/*/ebin/ -eval " \
		[ok = application:load(App) || App <- [$(APP), my_dep]], \
		{ok, Deps} = application:get_key($(APP), applications), \
		true = lists:member(my_dep, Deps), \
		halt()"

core-deps-fetch-hex: init

	$i "Bootstrap a new OTP library named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Add Cowboy 2.12.0 and SystemD 0.6.0 to the list of dependencies"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = cowboy systemd\ndep_cowboy = hex 2.12.0\ndep_systemd = hex 0.6.0\n"}' $(APP)/Makefile

ifdef LEGACY
	$i "Add Cowboy and SystemD to the applications key in the .app.src file"
	$t perl -ni.bak -e 'print;if ($$.==7) {print "\t\tcowboy,\n\t\tsystemd,\n"}' $(APP)/src/$(APP).app.src
endif

	$i "Build the application"
	$t $(MAKE) -C $(APP) $v

	$i "Check that all dependencies were fetched"
	$t test -d $(APP)/deps/cowboy
	$t test -d $(APP)/deps/cowlib
	$t test -d $(APP)/deps/ranch
	$t test -d $(APP)/deps/systemd
	$t test -d $(APP)/deps/enough

	$i "Check that the application was compiled correctly"
	$t $(ERL) -pa $(APP)/ebin/ $(APP)/deps/*/ebin/ -eval " \
		[ok = application:load(App) || App <- [$(APP), cowboy, cowlib, ranch, systemd, enough]], \
		{ok, Deps} = application:get_key($(APP), applications), \
		true = lists:member(cowboy, Deps), \
		true = lists:member(systemd, Deps), \
		{ok, \"2.12.0\"} = application:get_key(cowboy, vsn), \
		{ok, \"0.6.0\"} = application:get_key(systemd, vsn), \
		halt()"

core-deps-fetch-hex-umask: init

	$i "Bootstrap a new OTP library named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Add ssl_verify_fun 1.1.7 to the list of dependencies"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = ssl_verify_fun\ndep_ssl_verify_fun = hex 1.1.7\nNO_AUTOPATCH = ssl_verify_fun\n"}' $(APP)/Makefile

	$i "Fetch dependencies with umask 022"
	$t umask 022 && $(MAKE) -C $(APP) fetch-deps $v

	$i "Check that the archive did not leave group or other write bits"
	$t test -f $(APP)/deps/ssl_verify_fun/src/ssl_verify_hostname.erl
	$t writable=`find $(APP)/deps/ssl_verify_fun \( -type f -o -type d \) \( -perm -g+w -o -perm -o+w \) -print` && test -z "$$writable"

core-deps-fetch-ln: init

	$i "Bootstrap a new OTP library named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Bootstrap a new OTP library named my_dep inside $(APP)"
	$t mkdir $(APP)/my_dep
	$t cp ../erlang.mk $(APP)/my_dep/
	$t $(MAKE) -C $(APP)/my_dep/ -f erlang.mk bootstrap-lib $v

	$i "Add my_dep to the list of dependencies"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = my_dep\ndep_my_dep = ln $(CURDIR)/$(APP)/my_dep/\n"}' $(APP)/Makefile

ifdef LEGACY
	$i "Add my_dep to the applications key in the .app.src file"
	$t perl -ni.bak -e 'print;if ($$.==7) {print "\t\tmy_dep,\n"}' $(APP)/src/$(APP).app.src
endif

	$i "Build the application"
	$t $(MAKE) -C $(APP) $v

	$i "Check that all dependencies were fetched"
	$t test -d $(APP)/deps/my_dep

	$i "Check that the application was compiled correctly"
	$t $(ERL) -pa $(APP)/ebin/ $(APP)/deps/*/ebin/ -eval " \
		[ok = application:load(App) || App <- [$(APP), my_dep]], \
		{ok, Deps} = application:get_key($(APP), applications), \
		true = lists:member(my_dep, Deps), \
		halt()"

core-deps-ignore: init

	$i "Bootstrap a new OTP library named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Add Cowboy to dependencies, Ranch to the ignore list and to test dependencies"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = cowboy\nIGNORE_DEPS = ranch\nTEST_DEPS = ranch\n"}' $(APP)/Makefile

ifdef LEGACY
	$i "Add Cowboy to the applications key in the .app.src file"
	$t perl -ni.bak -e 'print;if ($$.==7) {print "\t\tcowboy,\n"}' $(APP)/src/$(APP).app.src
endif

	$i "Build the application"
	$t $(MAKE) -C $(APP) $v

	$i "Check that the correct dependencies were fetched"
	$t test -d $(APP)/deps/cowboy
	$t test -d $(APP)/deps/cowlib
	$t test ! -e $(APP)/deps/ranch

	$i "Build the test dependencies"
	$t $(MAKE) -C $(APP) test-deps $v

	$i "Check that the correct dependencies were fetched"
	$t test -d $(APP)/deps/ranch

define add_dep_and_subdep
	$i "Bootstrap a new OTP library named $(APP)_$(1)subdep"
	$t mkdir $(APP)_$(1)subdep/
	$t cp ../erlang.mk $(APP)_$(1)subdep/
	$t $2 -C $(APP)_$(1)subdep --no-print-directory -f erlang.mk bootstrap-lib $$v

	$i "Create a Git repository for $(APP)_$(1)subdep"
	$t (cd $(APP)_$(1)subdep && \
		git init -q -b master && \
		git config user.name "Testsuite" && \
		git config user.email "testsuite@erlang.mk" && \
		git add . && \
		git commit -q --no-gpg-sign -m "Initial commit")

	$i "Bootstrap a new OTP library named $(APP)_$(1)dep"
	$t mkdir $(APP)_$(1)dep/
	$t cp ../erlang.mk $(APP)_$(1)dep/
	$t $2 -C $(APP)_$(1)dep --no-print-directory -f erlang.mk bootstrap-lib $$v

	$i "Add $(APP)_$(1)subdep as a dependency"
	$t perl -ni.bak -e \
		'print;if ($$.==1) {print "DEPS = $(1)subdep\ndep_$(1)subdep = git file://$(abspath $(APP)_$(1)subdep) master\n"}' \
		$(APP)_$(1)dep/Makefile
	$t rm $(APP)_$(1)dep/Makefile.bak

	$i "Create a Git repository for $(APP)_$(1)dep"
	$t (cd $(APP)_$(1)dep && \
		git init -q -b master && \
		git config user.name "Testsuite" && \
		git config user.email "testsuite@erlang.mk" && \
		git add . && \
		git commit -q --no-gpg-sign -m "Initial commit")
endef

core-deps-list-deps: init

# We pass $(MAKE) directly so that GNU Make can pass its context forward.
# If we didn't then $(MAKE) would be expanded in the call without context.
	$(call add_dep_and_subdep,,$(MAKE))
	$(call add_dep_and_subdep,doc,$(MAKE))
	$(call add_dep_and_subdep,rel,$(MAKE))
	$(call add_dep_and_subdep,test,$(MAKE))
	$(call add_dep_and_subdep,shell,$(MAKE))

	$i "Bootstrap a new OTP library named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Add $(APP)-dep and $(APP)-testdep as a dependency"
	$t sed -i.bak '2i\
DEPS = dep\
DOC_DEPS = docdep\
REL_DEPS = reldep\
TEST_DEPS = testdep\
SHELL_DEPS = shelldep\
dep_dep = git file://$(abspath $(APP)_dep) master\
dep_docdep = git file://$(abspath $(APP)_docdep) master\
dep_reldep = git file://$(abspath $(APP)_reldep) master\
dep_testdep = git file://$(abspath $(APP)_testdep) master\
dep_shelldep = git file://$(abspath $(APP)_shelldep) master\
' $(APP)/Makefile
	$t rm $(APP)/Makefile.bak

	$i "Create a Git repository for $(APP)"
	$t (cd $(APP) && \
		git init -q -b master && \
		git config user.name "Testsuite" && \
		git config user.email "testsuite@erlang.mk" && \
		git add . && \
		git commit -q --no-gpg-sign -m "Initial commit")

	$i "List application dependencies"
	$t $(MAKE) -C $(APP) --no-print-directory list-deps $v
	$t test -d $(APP)/deps/subdep
	$t printf "%s\n%s\n" $(abspath $(APP)/deps/dep $(APP)/deps/subdep) > $(APP)/expected-deps.txt
	$t cmp $(APP)/expected-deps.txt $(APP)/.erlang.mk/recursive-deps-list.log
	$t $(MAKE) -C $(APP) --no-print-directory distclean $v

	$i "List application doc dependencies"
	$t $(MAKE) -C $(APP) --no-print-directory list-doc-deps $v
	$t test -d $(APP)/deps/subdep
	$t test -d $(APP)/deps/docsubdep
	$t printf "%s\n%s\n%s\n%s\n" \
		$(abspath $(APP)/deps/dep $(APP)/deps/subdep $(APP)/deps/docdep $(APP)/deps/docsubdep) \
		| sort > $(APP)/expected-doc-deps.txt
	$t cmp $(APP)/expected-doc-deps.txt $(APP)/.erlang.mk/recursive-doc-deps-list.log
	$t $(MAKE) -C $(APP) --no-print-directory distclean $v

	$i "List application rel dependencies"
	$t $(MAKE) -C $(APP) --no-print-directory list-rel-deps $v
	$t test -d $(APP)/deps/subdep
	$t test -d $(APP)/deps/relsubdep
	$t printf "%s\n%s\n%s\n%s\n" \
		$(abspath $(APP)/deps/dep $(APP)/deps/subdep $(APP)/deps/reldep $(APP)/deps/relsubdep) \
		| sort > $(APP)/expected-rel-deps.txt
	$t cmp $(APP)/expected-rel-deps.txt $(APP)/.erlang.mk/recursive-rel-deps-list.log
	$t $(MAKE) -C $(APP) --no-print-directory distclean $v

	$i "List application test dependencies"
	$t $(MAKE) -C $(APP) --no-print-directory list-test-deps $v
	$t test -d $(APP)/deps/subdep
	$t test -d $(APP)/deps/testsubdep
	$t printf "%s\n%s\n%s\n%s\n" \
		$(abspath $(APP)/deps/dep $(APP)/deps/subdep $(APP)/deps/testdep $(APP)/deps/testsubdep) \
		| sort > $(APP)/expected-test-deps.txt
	$t cmp $(APP)/expected-test-deps.txt $(APP)/.erlang.mk/recursive-test-deps-list.log
	$t $(MAKE) -C $(APP) --no-print-directory distclean $v

	$i "List application shell dependencies"
	$t $(MAKE) -C $(APP) --no-print-directory list-shell-deps $v
	$t test -d $(APP)/deps/subdep
	$t test -d $(APP)/deps/shellsubdep
	$t printf "%s\n%s\n%s\n%s\n" \
		$(abspath $(APP)/deps/dep $(APP)/deps/subdep $(APP)/deps/shelldep $(APP)/deps/shellsubdep) \
		| sort > $(APP)/expected-shell-deps.txt
	$t cmp $(APP)/expected-shell-deps.txt $(APP)/.erlang.mk/recursive-shell-deps-list.log
	$t $(MAKE) -C $(APP) --no-print-directory distclean $v

	$i "List application all dependencies (all kinds)"
	$t $(MAKE) -C $(APP) --no-print-directory list-deps DEP_TYPES='doc rel test shell' $v
	$t test -d $(APP)/deps/subdep
	$t test -d $(APP)/deps/docsubdep
	$t test -d $(APP)/deps/relsubdep
	$t test -d $(APP)/deps/testsubdep
	$t test -d $(APP)/deps/shellsubdep
	$t printf "%s\n%s\n%s\n%s\n%s\n%s\n%s\n%s\n%s\n%s\n" \
		$(abspath \
			$(APP)/deps/dep $(APP)/deps/subdep \
			$(APP)/deps/docdep $(APP)/deps/docsubdep \
			$(APP)/deps/reldep $(APP)/deps/relsubdep \
			$(APP)/deps/testdep $(APP)/deps/testsubdep \
			$(APP)/deps/shelldep $(APP)/deps/shellsubdep) \
		| sort > $(APP)/expected-all-deps.txt
	$t cmp $(APP)/expected-all-deps.txt $(APP)/.erlang.mk/recursive-deps-list.log
	$t $(MAKE) -C $(APP) --no-print-directory distclean $v

core-deps-list-deps-with-apps: init

# We pass $(MAKE) directly so that GNU Make can pass its context forward.
# If we didn't then $(MAKE) would be expanded in the call without context.
	$(call add_dep_and_subdep,,$(MAKE))

	$i "Bootstrap a new OTP library named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Bootstrap another APP named $(APP)_app in $(APP) repository"
	$t $(MAKE) -C $(APP) --no-print-directory new-lib in=my_app $v

	$i "Bootstrap another APP named $(APP)_dep_app in $(APP)_dep repository"
	$t $(MAKE) -C $(APP)_dep --no-print-directory new-lib in=my_dep_app $v
	$t sed -i.bak '2i\
APPS_DIR := $$(CURDIR)/apps\
LOCAL_DEPS = my_dep_app ssl\
' $(APP)_dep/Makefile
	$t echo 'unexport APPS_DIR' >> $(APP)_dep/Makefile
	$t rm $(APP)_dep/Makefile.bak
	$t cd $(APP)_dep && git add .
	$t cd $(APP)_dep && git commit -q --no-gpg-sign -m "Add application"

	$i "Add $(APP)-dep as a dependency"
	$t sed -i.bak '2i\
DEPS = dep\
dep_dep = git file://$(abspath $(APP)_dep) master\
' $(APP)/Makefile
	$t rm $(APP)/Makefile.bak

	$i "Create a Git repository for $(APP)"
	$t (cd $(APP) && \
		git init -q -b master && \
		git config user.name "Testsuite" && \
		git config user.email "testsuite@erlang.mk" && \
		git add . && \
		git commit -q --no-gpg-sign -m "Initial commit")

	$i "List application dependencies ($(APP)_app is missing)"
	$t $(MAKE) -C $(APP) --no-print-directory list-deps $v
	$t test -d $(APP)/deps/subdep
	$t printf "%s\n%s\n%s\n" $(abspath $(APP)/deps/dep $(APP)/deps/dep/apps/my_dep_app $(APP)/deps/subdep) > $(APP)/expected-deps.txt
	$t cmp $(APP)/expected-deps.txt $(APP)/.erlang.mk/recursive-deps-list.log
	$t $(MAKE) -C $(APP) --no-print-directory distclean $v

	$i "Add $(APP)_app as a dependency"
	$t sed -i.bak '3i\
LOCAL_DEPS = my_app\
' $(APP)/Makefile
	$t rm $(APP)/Makefile.bak

	$i "List application dependencies ($(APP)_app is listed)"
	$t $(MAKE) -C $(APP) --no-print-directory list-deps $v
	$t test -d $(APP)/deps/subdep
	$t printf "%s\n%s\n%s\n%s\n" $(abspath $(APP)/apps/my_app $(APP)/deps/dep $(APP)/deps/dep/apps/my_dep_app $(APP)/deps/subdep) > $(APP)/expected-deps.txt
	$t cmp $(APP)/expected-deps.txt $(APP)/.erlang.mk/recursive-deps-list.log
	$t $(MAKE) -C $(APP) --no-print-directory distclean $v

core-deps-list-deps-with-specified-full-var: init

# We pass $(MAKE) directly so that GNU Make can pass its context forward.
# If we didn't then $(MAKE) would be expanded in the call without context.
	$(call add_dep_and_subdep,,$(MAKE))

	$i "Bootstrap a new OTP library named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Add $(APP)-dep as a dependency"
	$t sed -i.bak '2i\
DEPS = dep\
dep_dep = git file://$(abspath $(APP)_dep) master\
' $(APP)/Makefile
	$t rm $(APP)/Makefile.bak

	$i "Create a Git repository for $(APP)"
	$t (cd $(APP) && \
		git init -q -b master && \
		git config user.name "Testsuite" && \
		git config user.email "testsuite@erlang.mk" && \
		git add . && \
		git commit -q --no-gpg-sign -m "Initial commit")

	$i "Build application"
	$t $(MAKE) -C $(APP) --no-print-directory $v
	$t test -d $(APP)/deps/subdep

	$i "List application dependencies without FULL"
	$t $(MAKE) -C $(APP) --no-print-directory list-deps $v
	$t printf "%s\n%s\n" $(abspath $(APP)/deps/dep $(APP)/deps/subdep) > $(APP)/expected-deps.txt
	$t cmp $(APP)/expected-deps.txt $(APP)/.erlang.mk/recursive-deps-list.log

	$i "List application dependencies with empty FULL"
	$t $(MAKE) -C $(APP) --no-print-directory list-deps FULL= $v
	$t printf "%s\n%s\n" $(abspath $(APP)/deps/dep $(APP)/deps/subdep) > $(APP)/expected-deps.txt
	$t cmp $(APP)/expected-deps.txt $(APP)/.erlang.mk/recursive-deps-list.log

	$i "List application dependencies with FULL=1"
	$t $(MAKE) -C $(APP) --no-print-directory list-deps FULL=1 $v
	$t printf "%s\n%s\n" $(abspath $(APP)/deps/dep $(APP)/deps/subdep) > $(APP)/expected-deps.txt
	$t cmp $(APP)/expected-deps.txt $(APP)/.erlang.mk/recursive-deps-list.log

	$t $(MAKE) -C $(APP) --no-print-directory distclean $v

core-deps-makefile-change: init

	$i "Bootstrap a new OTP application named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap $v

	$i "Build the application"
	$t $(MAKE) -C $(APP) $v

	$i "Add Cowlib to the list of dependencies"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = cowlib\n"}' $(APP)/Makefile

ifdef LEGACY
	$i "Add Cowlib to the applications key in the .app.src file"
	$t perl -ni.bak -e 'print;if ($$.==7) {print "\t\tcowlib,\n"}' $(APP)/src/$(APP).app.src
endif

	$i "Build the application again"
	$t $(MAKE) -C $(APP) $v

	$i "Check that Cowlib was included in the .app file"
	$t $(ERL) -pa $(APP)/ebin/ -eval " \
		ok = application:load($(APP)), \
		{ok, Apps} = application:get_key($(APP), applications), \
		true = lists:member(cowlib, Apps), \
		halt()."

core-deps-dep-makefile-change: init

	$i "Bootstrap a new OTP application named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap $v

	$i "Bootstrap a new OTP library named my_dep inside $(APP)"
	$t mkdir $(APP)/my_dep
	$t cp ../erlang.mk $(APP)/my_dep/
	$t $(MAKE) -C $(APP)/my_dep/ -f erlang.mk bootstrap-lib $v

	$i "Add my_dep to the list of dependencies"
# We use FORCE_REBUILD to ensure it gets rebuilt even on Windows.
	$t perl -ni.bak -e "print;if ($$.==1) {print \"DEPS = my_dep\ndep_my_dep = ln $(CURDIR)/$(APP)/my_dep/\nFORCE_REBUILD = my_dep\n\"}" $(APP)/Makefile

ifdef LEGACY
	$i "Add my_dep to the applications key in the .app.src file"
	$t perl -ni.bak -e 'print;if ($$.==7) {print "\t\tmy_dep,\n"}' $(APP)/src/$(APP).app.src
endif

	$i "Build the application"
	$t $(MAKE) -C $(APP) NO_AUTOPATCH=my_dep $v

	$i "Add Cowlib to the list of dependencies in my_dep"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = cowlib\ndep_cowlib_commit = master\n"}' $(APP)/deps/my_dep/Makefile

ifdef LEGACY
	$i "Add Cowlib to the applications key in my_dep's .app.src file"
	$t perl -ni.bak -e 'print;if ($$.==7) {print "\t\tcowlib,\n"}' $(APP)/deps/my_dep/src/my_dep.app.src
endif

	$i "Build the application again"
	$t $(MAKE) -C $(APP) $v

	$i "Check that Cowlib was included in my_dep's .app file"
	$t $(ERL) -pa $(APP)/deps/my_dep/ebin/ -eval " \
		ok = application:load(my_dep), \
		{ok, Apps} = application:get_key(my_dep, applications), \
		true = lists:member(cowlib, Apps), \
		halt()."

core-deps-mv: init

	$i "Bootstrap a new OTP library named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Add Cowlib to the list of dependencies"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = cowlib\n"}' $(APP)/Makefile

	$i "Build the application"
	$t $(MAKE) -C $(APP) $v

	$i "Check that all dependencies were fetched"
	$t test -d $(APP)/deps/cowlib

	$i "Move the application elsewhere"
	$t mv $(APP) $(APP)-moved

	$i "Build the application"
	$t $(MAKE) -C $(APP)-moved $v

core-deps-mv-rebar: init

	$i "Bootstrap a new OTP library named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Add Lager to the list of dependencies"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = lager\ndep_lager = git https://github.com/erlang-lager/lager master\n"}' $(APP)/Makefile

	$i "Build the application"
	$t $(MAKE) -C $(APP) $v

	$i "Check that all dependencies were fetched"
	$t test -d $(APP)/deps/goldrush
	$t test -d $(APP)/deps/lager

	$i "Move the application elsewhere"
	$t mv $(APP) $(APP)-moved

	$i "Build the application"
	$t $(MAKE) -C $(APP)-moved $v

ifndef LEGACY
core-deps-optional: init

	$i "Bootstrap a new OTP application named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap $v

	$i "Add quicer to the list of optional dependencies"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "OPTIONAL_DEPS = quicer\n"}' $(APP)/Makefile

	$i "Build the application"
	$t $(MAKE) -C $(APP) $v

	$i "Check that no dependencies were fetched"
	$t test ! -e $(APP)/deps

	$i "Check that the application was compiled correctly"
	$t $(ERL) -pa $(APP)/ebin/ -eval " \
		ok = application:start($(APP)), \
		{ok, Deps} = application:get_key($(APP), applications), \
		true = lists:member(quicer, Deps), \
		{ok, [quicer]} = application:get_key($(APP), optional_applications), \
		halt()"
endif

# A lower-level dependency of the first dependency always
# wins over a lower-level dependency of the second dependency.
core-deps-order-first: init

	$i "Bootstrap a new OTP library named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Add Cowboy package and my_dep to the list of dependencies"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = my_dep cowboy\ndep_my_dep = cp $(CURDIR)/$(APP)/my_dep/\n"}' $(APP)/Makefile

	$i "Bootstrap a new OTP library named my_dep inside $(APP)"
	$t mkdir $(APP)/my_dep
	$t cp ../erlang.mk $(APP)/my_dep/
	$t $(MAKE) -C $(APP)/my_dep/ -f erlang.mk bootstrap-lib $v

	$i "Add Cowlib commit 58b42bc to the list of dependencies for my_dep"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = cowlib\ndep_cowlib = git https://github.com/ninenines/cowlib 58b42bc4de8a6b0d3c00dd4284b6c300fcb31dd2\n"}' $(APP)/my_dep/Makefile

ifdef LEGACY
	$i "Add Cowboy and my_dep to the applications key in the .app.src file"
	$t perl -ni.bak -e 'print;if ($$.==7) {print "\t\tcowboy,\n\t\tmy_dep,\n"}' $(APP)/src/$(APP).app.src
endif

	$i "Build the application"
	$t $(MAKE) -C $(APP) $v

	$i "Check that all dependencies were fetched"
	$t test -d $(APP)/deps/cowboy
	$t test -d $(APP)/deps/cowlib
	$t test -d $(APP)/deps/my_dep
	$t test -d $(APP)/deps/ranch

	$i "Check that the application was compiled correctly"
	$t $(ERL) -pa $(APP)/ebin/ $(APP)/deps/*/ebin/ -eval " \
		[ok = application:load(App) || App <- [$(APP), cowboy, cowlib, my_dep, ranch]], \
		{ok, Deps} = application:get_key($(APP), applications), \
		true = lists:member(cowboy, Deps), \
		{ok, \"2.22.0\"} = application:get_key(cowlib, vsn), \
		halt()"

# A higher-level dependency always wins.
core-deps-order-top: init

	$i "Bootstrap a new OTP library named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Add Cowboy package and Cowlib commit 58b42bc to the list of dependencies"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = cowboy cowlib\ndep_cowlib = git https://github.com/ninenines/cowlib 58b42bc4de8a6b0d3c00dd4284b6c300fcb31dd2\n"}' $(APP)/Makefile

ifdef LEGACY
	$i "Add Cowboy to the applications key in the .app.src file"
	$t perl -ni.bak -e 'print;if ($$.==7) {print "\t\tcowboy,\n"}' $(APP)/src/$(APP).app.src
endif

	$i "Build the application"
	$t $(MAKE) -C $(APP) $v

	$i "Check that all dependencies were fetched"
	$t test -d $(APP)/deps/cowboy
	$t test -d $(APP)/deps/cowlib
	$t test -d $(APP)/deps/ranch

	$i "Check that the application was compiled correctly"
	$t $(ERL) -pa $(APP)/ebin/ $(APP)/deps/*/ebin/ -eval " \
		[ok = application:load(App) || App <- [$(APP), cowboy, cowlib, ranch]], \
		{ok, Deps} = application:get_key($(APP), applications), \
		true = lists:member(cowboy, Deps), \
		{ok, \"2.22.0\"} = application:get_key(cowlib, vsn), \
		halt()"

ifndef LEGACY
core-deps-otp: init

	$i "Bootstrap a new OTP library named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Add Crypto to the list of OTP dependencies"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "LOCAL_DEPS = crypto\n"}' $(APP)/Makefile

	$i "Build the application"
	$t $(MAKE) -C $(APP) $v

	$i "Check that no dependencies were fetched"
	$t test ! -e $(APP)/deps

	$i "Check that the application was compiled correctly"
	$t $(ERL) -pa $(APP)/ebin/ -eval " \
		[ok = application:load(App) || App <- [$(APP), crypto]], \
		{ok, Deps} = application:get_key($(APP), applications), \
		true = lists:member(crypto, Deps), \
		halt()"
endif

core-deps-pkg: init

	$i "Bootstrap a new OTP library named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Add Cowboy to the list of dependencies"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = cowboy\n"}' $(APP)/Makefile

ifdef LEGACY
	$i "Add Cowboy to the applications key in the .app.src file"
	$t perl -ni.bak -e 'print;if ($$.==7) {print "\t\tcowboy,\n"}' $(APP)/src/$(APP).app.src
endif

	$i "Build the application"
	$t $(MAKE) -C $(APP) $v

	$i "Check that all dependencies were fetched"
	$t test -d $(APP)/deps/cowboy
	$t test -d $(APP)/deps/cowlib
	$t test -d $(APP)/deps/ranch

	$i "Check that the application was compiled correctly"
	$t $(ERL) -pa $(APP)/ebin/ $(APP)/deps/*/ebin/ -eval " \
		[ok = application:load(App) || App <- [$(APP), cowboy, cowlib, ranch]], \
		{ok, Deps} = application:get_key($(APP), applications), \
		true = lists:member(cowboy, Deps), \
		halt()"

core-deps-rel: init

	$i "Bootstrap a new release-enabled OTP library named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib bootstrap-rel $v

	$i "Add Recon to the list of release dependencies"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "REL_DEPS = recon\ndep_recon = git https://github.com/ferd/recon master\n"}' $(APP)/Makefile

	$i "Add Recon to the relx.config file"
	$t $(ERL) -eval " \
		{ok, Conf0} = file:consult(\"$(APP)/relx.config\"), \
		Conf = lists:keyreplace(release, 1, Conf0, {release, {$(APP)_release, \"1\"}, [$(APP), recon]}), \
		ok = file:write_file(\"$(APP)/relx.config\", \
			lists:map(fun(Term) -> io_lib:format(\"~p.~n\", [Term]) end, Conf)), \
		halt()"

	$i "Build the application and its dependencies"
	$t $(MAKE) -C $(APP) deps app $v

	$i "Check that Recon was not fetched"
	$t test ! -e $(APP)/deps/recon

	$i "Check that the application was compiled correctly"
	$t $(ERL) -pa $(APP)/ebin/ -eval " \
		[ok = application:load(App) || App <- [$(APP)]], \
		{ok, Deps} = application:get_key($(APP), applications), \
		false = lists:member(recon, Deps), \
		halt()"

	$i "Build the release"
	$t $(MAKE) -C $(APP) $v

	$i "Check that Recon was fetched"
	$t test -d $(APP)/deps/recon

	$i "Check that the application was compiled correctly"
	$t $(ERL) -pa $(APP)/ebin/ $(APP)/deps/*/ebin/ -eval " \
		[ok = application:load(App) || App <- [$(APP), recon]], \
		{ok, Deps} = application:get_key($(APP), applications), \
		false = lists:member(recon, Deps), \
		halt()"

	$i "Start the release and check that Recon is loaded"
ifeq ($(PLATFORM),msys2)
	$t $(APP)/_rel/$(APP)_release/bin/$(APP)_release.cmd install $v
	$t $(APP)/_rel/$(APP)_release/bin/$(APP)_release.cmd start $v
# On Windows the script does not have the rpc command. Just ping.
	$t $(call wait_for_success,$(APP)/_rel/$(APP)_release/bin/$(APP)_release.cmd ping)
	$t $(APP)/_rel/$(APP)_release/bin/$(APP)_release.cmd stop $v
	$t sleep 1
	$t $(APP)/_rel/$(APP)_release/bin/$(APP)_release.cmd uninstall $v
# Confirm recon is in the release by its presence in libs.
	$t test -d $(APP)/_rel/$(APP)_release/lib/recon-*
else
	$t $(APP)/_rel/$(APP)_release/bin/$(APP)_release daemon $v
	$t apps="Node is not running!"; \
		while test "$$apps" = "Node is not running!"; do \
			apps=$$($(APP)/_rel/$(APP)_release/bin/$(APP)_release \
			rpc application loaded_applications); \
		done; \
		echo "$$apps" | grep -q recon
	$t $(APP)/_rel/$(APP)_release/bin/$(APP)_release stop $v
endif

core-deps-rebar-vsn: init

	$i "Bootstrap a new OTP library named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Create a rebar application my_dep with {vsn, semver}"
	$t mkdir -p $(APP)/git_repo/src
	$t printf "%s\n" \
		"{application, my_dep, [" \
		"	{description, \"\"}," \
		"	{vsn, semver}," \
		"	{modules, []}," \
		"	{registered, []}," \
		"	{applications, [kernel, stdlib]}" \
		"]}." > $(APP)/git_repo/src/my_dep.app.src
	$t cd $(APP)/git_repo && \
		git init -q -b master && \
		git config user.email "testsuite@erlang.mk" && \
		git config user.name "test suite" && \
		git add . && \
		git commit -q --no-gpg-sign -m "Tests" && \
		git tag v1.2.3

	$i "Create a rebar application my_dep2 with {vsn, {semver, git}}"
	$t mkdir -p $(APP)/git_repo2/src
	$t printf "%s\n" \
		"{application, my_dep2, [" \
		"	{description, \"\"}," \
		"	{vsn, {semver, git}}," \
		"	{modules, []}," \
		"	{registered, []}," \
		"	{applications, [kernel, stdlib]}" \
		"]}." > $(APP)/git_repo2/src/my_dep2.app.src
	$t cd $(APP)/git_repo2 && \
		git init -q -b master && \
		git config user.email "testsuite@erlang.mk" && \
		git config user.name "test suite" && \
		git add . && \
		git commit -q --no-gpg-sign -m "Tests" && \
		git tag v2.0.0

	$i "Create a rebar application my_dep3 with {vsn, {git, short}}"
	$t mkdir -p $(APP)/git_repo3/src
	$t printf "%s\n" \
		"{application, my_dep3, [" \
		"	{description, \"\"}," \
		"	{vsn, {git, short}}," \
		"	{modules, []}," \
		"	{registered, []}," \
		"	{applications, [kernel, stdlib]}" \
		"]}." > $(APP)/git_repo3/src/my_dep3.app.src
	$t cd $(APP)/git_repo3 && \
		git init -q -b master && \
		git config user.email "testsuite@erlang.mk" && \
		git config user.name "test suite" && \
		git add . && \
		git commit -q --no-gpg-sign -m "Tests" && \
		git tag v3.0.0

	$i "Create a rebar application my_dep4 with {vsn, {file, \"VERSION\"}}"
	$t mkdir -p $(APP)/git_repo4/src
	$t printf "%s\n" "9.9.9" > $(APP)/git_repo4/VERSION
	$t printf "%s\n" \
		"{application, my_dep4, [" \
		"	{description, \"\"}," \
		"	{vsn, {file, \"VERSION\"}}," \
		"	{modules, []}," \
		"	{registered, []}," \
		"	{applications, [kernel, stdlib]}" \
		"]}." > $(APP)/git_repo4/src/my_dep4.app.src
	$t cd $(APP)/git_repo4 && \
		git init -q -b master && \
		git config user.email "testsuite@erlang.mk" && \
		git config user.name "test suite" && \
		git add . && \
		git commit -q --no-gpg-sign -m "Tests" && \
		git tag v4.0.0

	$i "Add the applications to the list of dependencies"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = my_dep my_dep2 my_dep3 my_dep4\ndep_my_dep = git file://$(abspath $(APP)/git_repo) v1.2.3\ndep_my_dep2 = git file://$(abspath $(APP)/git_repo2) v2.0.0\ndep_my_dep3 = git file://$(abspath $(APP)/git_repo3) v3.0.0\ndep_my_dep4 = git file://$(abspath $(APP)/git_repo4) v4.0.0\n"}' $(APP)/Makefile

	$i "Build the application"
	$t $(MAKE) -C $(APP) $v

	$i "Check that vsn forms were rewritten"
	$t $(ERL) -pa $(APP)/deps/my_dep/ebin/ $(APP)/deps/my_dep2/ebin/ $(APP)/deps/my_dep3/ebin/ $(APP)/deps/my_dep4/ebin/ -eval " \
		ok = application:load(my_dep), \
		ok = application:load(my_dep2), \
		ok = application:load(my_dep3), \
		ok = application:load(my_dep4), \
		{ok, \"v1.2.3\"} = application:get_key(my_dep, vsn), \
		{ok, \"v2.0.0\"} = application:get_key(my_dep2, vsn), \
		{ok, \"v3.0.0\"} = application:get_key(my_dep3, vsn), \
		{ok, \"file\"} = application:get_key(my_dep4, vsn), \
		halt()"

core-deps-search: init

	$i "Bootstrap a new OTP library named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Run 'make search' and check that it prints packages"
	$t test -n "`$(MAKE) -C $(APP) search`"

	$i "Run 'make search q=cowboy' and check that it prints packages"
	$t test -n "`$(MAKE) -C $(APP) search q=cowboy`"

core-deps-shell: init

	$i "Bootstrap a new OTP library named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Bootstrap a new OTP application named my_dep inside $(APP)"
	$t mkdir $(APP)/my_dep
	$t cp ../erlang.mk $(APP)/my_dep/
	$t $(MAKE) -C $(APP)/my_dep/ -f erlang.mk bootstrap $v

	$i "Add my_dep to the list of dependencies"
# We use FORCE_REBUILD to ensure it gets rebuilt even on Windows.
	$t perl -ni.bak -e "print;if ($$.==1) {print \"SHELL_DEPS = my_dep\ndep_my_dep = ln $(CURDIR)/$(APP)/my_dep/\nFORCE_REBUILD = my_dep\n\"}" $(APP)/Makefile

	$i "Build the application and its dependencies"
	$t $(MAKE) -C $(APP) deps app $v

	$i "Check that no dependencies were fetched"
	$t test ! -e $(APP)/deps

	$i "Check that the application was compiled correctly"
	$t $(ERL) -pa $(APP)/ebin/ -eval " \
		[ok = application:load(App) || App <- [$(APP)]], \
		{ok, Deps} = application:get_key($(APP), applications), \
		false = lists:member(my_dep, Deps), \
		halt()"

	$i "Run the shell"
	$t $(MAKE) -C $(APP) shell SHELL_OPTS="-eval \" \
		ok = application:load($(APP)), \
		ok = application:load(my_dep), \
		halt()\"" $v

	$i "Check that all dependencies were fetched"
	$t test -d $(APP)/deps/my_dep

	$i "Check that the application was compiled correctly"
	$t $(ERL) -pa $(APP)/ebin/ $(APP)/deps/*/ebin/ -eval " \
		[ok = application:load(App) || App <- [$(APP), my_dep]], \
		{ok, Deps} = application:get_key($(APP), applications), \
		false = lists:member(my_dep, Deps), \
		halt()"

core-deps-skip: init

	$i "Bootstrap a new OTP library named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Add Cowboy to the list of dependencies"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = cowboy\n"}' $(APP)/Makefile

ifdef LEGACY
	$i "Add Cowboy to the applications key in the .app.src file"
	$t perl -ni.bak -e 'print;if ($$.==7) {print "\t\tcowboy,\n"}' $(APP)/src/$(APP).app.src
endif

	$i "Build the application with SKIP_DEPS=1"
	$t $(MAKE) -C $(APP) SKIP_DEPS=1 $v

	$i "Check that no dependencies were fetched"
	$t test ! -e $(APP)/deps

	$i "Build the application"
	$t $(MAKE) -C $(APP) $v

	$i "Check that all dependencies were fetched"
	$t test -d $(APP)/deps/cowlib
	$t test -d $(APP)/deps/cowboy
	$t test -d $(APP)/deps/ranch

	$i "Distclean with SKIP_DEPS=1"
	$t $(MAKE) -C $(APP) distclean SKIP_DEPS=1 $v

	$i "Check that no dependencies were removed"
	$t test -d $(APP)/deps/cowlib
	$t test -d $(APP)/deps/cowboy
	$t test -d $(APP)/deps/ranch

core-deps-test: init

	$i "Bootstrap a new OTP library named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Generate .erl files"
	$t echo "-module(boy)." > $(APP)/src/boy.erl
	$t echo "-module(girl)." > $(APP)/src/girl.erl

	$i "Add triq to the list of test dependencies"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "TEST_DEPS = triq\n"}' $(APP)/Makefile

	$i "Build the application and its dependencies"
	$t $(MAKE) -C $(APP) deps app $v

	$i "Check that no dependencies were fetched"
	$t test ! -e $(APP)/deps

	$i "Check that the application was compiled correctly"
	$t $(ERL) -pa $(APP)/ebin/ -eval " \
		[ok = application:load(App) || App <- [$(APP)]], \
		{ok, Deps} = application:get_key($(APP), applications), \
		false = lists:member(triq, Deps), \
		halt()"

	$i "Run tests"
	$t $(MAKE) -C $(APP) tests $v

	$i "Check that all dependencies were fetched"
	$t test -d $(APP)/deps/triq

	$i "Check that the application was compiled correctly"
	$t $(ERL) -pa $(APP)/ebin/ $(APP)/deps/*/ebin/ -eval " \
		[ok = application:load(App) || App <- [$(APP), triq]], \
		{ok, Deps} = application:get_key($(APP), applications), \
		false = lists:member(triq, Deps), \
		halt()"

core-deps-test-deps-empty: init

	$i "Bootstrap a new OTP library named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Build test dependencies when TEST_DEPS is empty"
	$t $(MAKE) -C $(APP) test-deps $v

	$i "Check that the application was not built"
	$t test ! -e $(APP)/ebin

core-deps-test-deps-parallel: init

	$i "Bootstrap a new OTP library named sub"
	$t mkdir -p $(APP)/sub/
	$t cp ../erlang.mk $(APP)/sub/
	$t $(MAKE) -C $(APP)/sub/ -f erlang.mk bootstrap-lib $v

	$i "Create a Git repository for sub"
	$t echo '-module(sub).' > $(APP)/sub/src/sub.erl
	$t git -C $(APP)/sub init -q -b master
	$t git -C $(APP)/sub config user.email "testsuite@erlang.mk"
	$t git -C $(APP)/sub config user.name "test suite"
	$t git -C $(APP)/sub add .
	$t git -C $(APP)/sub commit -q --no-gpg-sign -m "Initial commit"

	$i "Bootstrap a new OTP library named dep"
	$t mkdir -p $(APP)/dep/
	$t cp ../erlang.mk $(APP)/dep/
	$t $(MAKE) -C $(APP)/dep/ -f erlang.mk bootstrap-lib $v

	$i "Add sub as a dependency of dep"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = sub\ndep_sub = git file://$(abspath $(APP)/sub) master\n"}' $(APP)/dep/Makefile

	$i "Create a Git repository for dep"
	$t echo '-module(dep).' > $(APP)/dep/src/dep.erl
	$t rm $(APP)/dep/Makefile.bak
	$t git -C $(APP)/dep init -q -b master
	$t git -C $(APP)/dep config user.email "testsuite@erlang.mk"
	$t git -C $(APP)/dep config user.name "test suite"
	$t git -C $(APP)/dep add .
	$t git -C $(APP)/dep commit -q --no-gpg-sign -m "Initial commit"

	$i "Bootstrap a new OTP library named $(APP)"
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Add dep as a dependency and sub as a test dependency"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = dep\nTEST_DEPS = sub\ndep_dep = git file://$(abspath $(APP)/dep) master\ndep_sub = git file://$(abspath $(APP)/sub) master\n"}' $(APP)/Makefile

	$i "Stall git checkout of the shared dependency"
	$t mkdir -p $(APP)/bin
	$t real_git=`command -v git`; \
		printf '%s\n' '#!/bin/sh' \
			'case $$PWD in */sub) [ "$$1" = checkout ] && sleep 5 ;; esac' \
			"exec $$real_git \"\$$@\"" > $(APP)/bin/git
	$t chmod +x $(APP)/bin/git

	$i "Build test dependencies in parallel"
	$t PATH="$(abspath $(APP)/bin):$$PATH" $(MAKE) -C $(APP) -j4 test-deps $v

	$i "Check that both dependencies were built"
	$t test -f $(APP)/deps/dep/ebin/dep.beam
	$t test -f $(APP)/deps/sub/ebin/sub.beam

core-deps-test-deps-uptodate: init

	$i "Bootstrap a new OTP library named my_dep"
	$t mkdir -p $(APP)/my_dep/
	$t cp ../erlang.mk $(APP)/my_dep/
	$t $(MAKE) -C $(APP)/my_dep/ -f erlang.mk bootstrap-lib $v

	$i "Create a Git repository for my_dep"
	$t echo '-module(my_dep).' > $(APP)/my_dep/src/my_dep.erl
	$t git -C $(APP)/my_dep init -q -b master
	$t git -C $(APP)/my_dep config user.email "testsuite@erlang.mk"
	$t git -C $(APP)/my_dep config user.name "test suite"
	$t git -C $(APP)/my_dep add .
	$t git -C $(APP)/my_dep commit -q --no-gpg-sign -m "Initial commit"

	$i "Bootstrap a new OTP library named $(APP)"
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Add my_dep as a test dependency"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "TEST_DEPS = my_dep\ndep_my_dep = git file://$(abspath $(APP)/my_dep) master\n"}' $(APP)/Makefile

	$i "Fetch the test dependency"
	$t $(MAKE) -C $(APP) test-deps $v

	$i "Check that the test dependency was built"
	$t test -f $(APP)/deps/my_dep/ebin/my_dep.beam

	$i "Fetch test dependencies again"
	$t $(MAKE) -C $(APP) test-deps V=0 >$(APP)/uptodate.log 2>&1

	$i "Check that an existing test dependency is not reported as up to date"
	$t ! grep -q 'is up to date' $(APP)/uptodate.log

# Registry verification with the key lists of a local Hex repository.
# The repository serves the packages hexkeys_a and hexkeys_b, versions
# 1.0.0 and 1.1.0. Variants of the key lists are in hexrepo/lists/.

define hex_keys_repo
	$i "Bootstrap a new OTP library named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Build hex_core"
	$t $(MAKE) -C $(APP) $(CURDIR)/$(APP)/.erlang.mk/dep_built/hex_core $v

	$i "Start a local Hex repository serving the v1 key lists"
	$t erlc -o $(APP)/ hex_repo_server.erl
	$t $(ERL) -pa $(APP)/deps/hex_core/ebin/ $(APP)/ -eval 'ok = hex_repo_server:gen("$(APP)/hexrepo"), halt()'
	$t cp $(APP)/hexrepo/lists/v1/* $(APP)/hexrepo/www/keys/
	$t $(ERL) -pa $(APP)/ -eval 'hex_repo_server:start("$(APP)/hexrepo")' >$(APP)/hexrepo.log 2>&1 &
	$t $(call wait_for_success,test -f $(APP)/hexrepo/port)

	$i "Use the local Hex repository and its root keys"
	$t cat $(APP)/hexrepo/hex_config.mk $(APP)/Makefile > $(APP)/Makefile.new
	$t mv $(APP)/Makefile.new $(APP)/Makefile
endef

define hex_keys_repo_stop
	$i "Stop the local Hex repository"
	$t curl -sf -o /dev/null http://127.0.0.1:`cat $(APP)/hexrepo/port`/stop || true
endef

hex_keys_count = `grep -c '^/keys/$1$$' $(APP)/hexrepo/requests.log`

core-deps-hex-keys: init

	$(hex_keys_repo)

	$i "Add hexkeys_a and a local dependency requiring hexkeys_b ~> 1.0 through rebar.config"
	$t mkdir -p $(APP)/my_dep/src
	$t printf '%s\n' '{application, my_dep, [{vsn, "0.1.0"}, {modules, []}, {applications, [kernel, stdlib]}]}.' > $(APP)/my_dep/src/my_dep.app.src
	$t printf '%s\n' '{deps, [{hexkeys_b, "~> 1.0"}]}.' > $(APP)/my_dep/rebar.config
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = my_dep hexkeys_a hexkeys_b\ndep_my_dep = cp $(CURDIR)/$(APP)/my_dep/\ndep_hexkeys_a = hex 1.0.0\ndep_hexkeys_b = hex 1.1.0\n"}' $(APP)/Makefile

	$i "Fetch the dependencies"
	$t $(MAKE) -C $(APP) fetch-deps $v

	$i "Check that the dependencies were fetched and the requirement resolved"
	$t test -d $(APP)/deps/hexkeys_a
	$t test -d $(APP)/deps/hexkeys_b
	$t grep -qx 'dep_hexkeys_b = hex 1.1.0 hexkeys_b' $(APP)/deps/my_dep/Makefile

	$i "Check that the key lists were fetched once and stored"
	$t test $(call hex_keys_count,intermediate) -eq 1
	$t test $(call hex_keys_count,signing) -eq 1
	$t cmp $(APP)/hexrepo/lists/v1/intermediate $(APP)/.erlang.mk/hex/keys/intermediate
	$t cmp $(APP)/hexrepo/lists/v1/signing $(APP)/.erlang.mk/hex/keys/signing
	$t test ! -e $(APP)/.erlang.mk/hex/keys/intermediate.tmp.*

	$i "Serve the v2 key lists and fetch hexkeys_a again"
	$t cp $(APP)/hexrepo/lists/v2/* $(APP)/hexrepo/www/keys/
	$t rm -rf $(APP)/deps/hexkeys_a $(APP)/lock.mk
	$t $(MAKE) -C $(APP) fetch-deps $v

	$i "Check that the key lists were fetched again and updated"
	$t test -d $(APP)/deps/hexkeys_a
	$t test $(call hex_keys_count,signing) -eq 2
	$t cmp $(APP)/hexrepo/lists/v2/intermediate $(APP)/.erlang.mk/hex/keys/intermediate
	$t cmp $(APP)/hexrepo/lists/v2/signing $(APP)/.erlang.mk/hex/keys/signing

	$(hex_keys_repo_stop)

core-deps-hex-keys-bad-root-key: init

	$(hex_keys_repo)

	$i "Add hexkeys_a to the list of dependencies"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = hexkeys_a\ndep_hexkeys_a = hex 1.0.0\n"}' $(APP)/Makefile

	$i "Check that an invalid root key is reported"
	$t ! $(MAKE) -C $(APP) --no-print-directory fetch-deps 'HEX_TEST_ROOT_KEYS=[<<"bad">>]' V=0 >$(APP)/fetch.log 2>&1
	$t grep -q 'Error: could not verify the Hex registry for hexkeys_a: bad_root_key.' $(APP)/fetch.log
	$t grep -q 'Set HEX_CONFIG = #{repo_verify => false} to skip the verification at your own risk.' $(APP)/fetch.log
	$t test ! -e $(APP)/deps/hexkeys_a

	$(hex_keys_repo_stop)

core-deps-hex-keys-conflict: init

	$(hex_keys_repo)

	$i "Fetch hexkeys_a with the v2 key lists"
	$t cp $(APP)/hexrepo/lists/v2/* $(APP)/hexrepo/www/keys/
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = hexkeys_a\ndep_hexkeys_a = hex 1.0.0\n"}' $(APP)/Makefile
	$t $(MAKE) -C $(APP) fetch-deps $v

	$i "Serve different v2 key lists"
	$t cp $(APP)/hexrepo/lists/v2-conflict/* $(APP)/hexrepo/www/keys/
	$t rm -rf $(APP)/deps/hexkeys_a $(APP)/lock.mk

	$i "Check that the conflict is reported and the stored key lists kept"
	$t ! $(MAKE) -C $(APP) --no-print-directory fetch-deps V=0 >$(APP)/fetch.log 2>&1
	$t grep -q 'Error: could not verify the Hex registry for hexkeys_a: key_list_conflict.' $(APP)/fetch.log
	$t test ! -e $(APP)/deps/hexkeys_a
	$t ! grep -q hexkeys_a $(APP)/lock.mk
	$t cmp $(APP)/hexrepo/lists/v2/intermediate $(APP)/.erlang.mk/hex/keys/intermediate
	$t cmp $(APP)/hexrepo/lists/v2/signing $(APP)/.erlang.mk/hex/keys/signing

	$(hex_keys_repo_stop)

core-deps-hex-keys-dir: init

	$(hex_keys_repo)

	$i "Put the v1 key lists in a directory and stop serving them"
	$t mkdir $(APP)/keys/ $(APP)/empty/
	$t cp $(APP)/hexrepo/lists/v1/* $(APP)/keys/
	$t rm $(APP)/hexrepo/www/keys/*

	$i "Fetch hexkeys_a with HEX_KEYS_DIR"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = hexkeys_a\ndep_hexkeys_a = hex 1.0.0\n"}' $(APP)/Makefile
	$t $(MAKE) -C $(APP) fetch-deps HEX_KEYS_DIR=$(CURDIR)/$(APP)/keys $v

	$i "Check that the key lists were used as-is"
	$t test -d $(APP)/deps/hexkeys_a
	$t ! grep -q '^/keys/' $(APP)/hexrepo/requests.log
	$t test ! -e $(APP)/.erlang.mk/hex/keys
	$t test ! -e $(APP)/keys/run

	$i "Check that an empty HEX_KEYS_DIR is reported"
	$t rm -rf $(APP)/deps/hexkeys_a $(APP)/lock.mk
	$t ! $(MAKE) -C $(APP) --no-print-directory fetch-deps HEX_KEYS_DIR=$(CURDIR)/$(APP)/empty V=0 >$(APP)/fetch.log 2>&1
	$t grep -q 'Error: could not verify the Hex registry for hexkeys_a: {hex_keys_dir,' $(APP)/fetch.log
	$t test ! -e $(APP)/deps/hexkeys_a

	$(hex_keys_repo_stop)

core-deps-hex-keys-expired: init

	$(hex_keys_repo)

	$i "Serve expired key lists"
	$t cp $(APP)/hexrepo/lists/expired/* $(APP)/hexrepo/www/keys/

	$i "Check that the expired key lists are reported"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = hexkeys_a\ndep_hexkeys_a = hex 1.0.0\n"}' $(APP)/Makefile
	$t ! $(MAKE) -C $(APP) --no-print-directory fetch-deps V=0 >$(APP)/fetch.log 2>&1
	$t grep -q 'Error: could not verify the Hex registry for hexkeys_a: {key_list_expired,' $(APP)/fetch.log
	$t test ! -e $(APP)/deps/hexkeys_a
	$t test ! -e $(APP)/.erlang.mk/hex/keys/intermediate

	$(hex_keys_repo_stop)

core-deps-hex-keys-freshness: init

	$(hex_keys_repo)

	$i "Serve hexkeys_a without its freshness header"
	$t rm $(APP)/hexrepo/www/packages/hexkeys_a.headers

	$i "Check that the missing freshness is reported"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = hexkeys_a\ndep_hexkeys_a = hex 1.0.0\n"}' $(APP)/Makefile
	$t ! $(MAKE) -C $(APP) --no-print-directory fetch-deps V=0 >$(APP)/fetch.log 2>&1
	$t grep -q 'Error: could not verify the Hex registry for hexkeys_a: untrusted_freshness.' $(APP)/fetch.log
	$t test ! -e $(APP)/deps/hexkeys_a
	$t ! grep -q hexkeys_a $(APP)/lock.mk

	$(hex_keys_repo_stop)

core-deps-hex-keys-hexpm: init

	$i "Bootstrap a new OTP library named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Add Cowlib 2.12.1 and a local dependency requiring jsx >= 3.0.0 through rebar.config"
	$t mkdir -p $(APP)/my_dep/src
	$t printf '%s\n' '{application, my_dep, [{vsn, "0.1.0"}, {modules, []}, {applications, [kernel, stdlib]}]}.' > $(APP)/my_dep/src/my_dep.app.src
	$t printf '%s\n' '{deps, [{jsx, ">= 3.0.0"}]}.' > $(APP)/my_dep/rebar.config
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = cowlib my_dep\ndep_cowlib = hex 2.12.1\ndep_my_dep = cp $(CURDIR)/$(APP)/my_dep/\n"}' $(APP)/Makefile

	$i "Fetch the dependencies from Hex.pm"
	$t $(MAKE) -C $(APP) fetch-deps $v

	$i "Check that the dependencies were fetched with the Hex.pm key lists"
	$t test -d $(APP)/deps/cowlib
	$t test -d $(APP)/deps/jsx
	$t grep -q '^dep_jsx = hex 3\.' $(APP)/deps/my_dep/Makefile
	$t test -s $(APP)/.erlang.mk/hex/keys/intermediate
	$t test -s $(APP)/.erlang.mk/hex/keys/signing

core-deps-hex-keys-locked: init

	$(hex_keys_repo)

	$i "Fetch hexkeys_a and lock it"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = hexkeys_a\ndep_hexkeys_a = hex 1.0.0\n"}' $(APP)/Makefile
	$t $(MAKE) -C $(APP) lock $v

	$i "Stop serving the key lists"
	$t rm $(APP)/hexrepo/www/keys/*
	$t rm -rf $(APP)/deps/hexkeys_a $(CACHE_DIR)/hex/hexkeys_a-1.0.0.tar $(APP)/.erlang.mk/hex/hexkeys_a.tar

	$i "Check that the locked fetch only warns"
	$t $(MAKE) -C $(APP) --no-print-directory fetch-deps V=0 >$(APP)/fetch.log 2>&1
	$t grep -q 'Warning: could not verify the Hex registry for hexkeys_a: key_list_unavailable.' $(APP)/fetch.log
	$t test -d $(APP)/deps/hexkeys_a

	$(hex_keys_repo_stop)

core-deps-hex-keys-no-verify: init

	$(hex_keys_repo)

	$i "Stop serving the key lists and the freshness headers"
	$t rm $(APP)/hexrepo/www/keys/* $(APP)/hexrepo/www/packages/*.headers

	$i "Fetch hexkeys_a without verification"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = hexkeys_a\ndep_hexkeys_a = hex 1.0.0\n"}' $(APP)/Makefile
	$t $(MAKE) -C $(APP) fetch-deps HEX_TEST_VERIFY=false $v

	$i "Check that the key lists were not requested"
	$t test -d $(APP)/deps/hexkeys_a
	$t ! grep -q '^/keys/' $(APP)/hexrepo/requests.log

	$(hex_keys_repo_stop)

core-deps-hex-keys-rollback: init

	$(hex_keys_repo)

	$i "Fetch hexkeys_a with the v2 key lists"
	$t cp $(APP)/hexrepo/lists/v2/* $(APP)/hexrepo/www/keys/
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = hexkeys_a\ndep_hexkeys_a = hex 1.0.0\n"}' $(APP)/Makefile
	$t $(MAKE) -C $(APP) fetch-deps $v

	$i "Serve the v1 key lists"
	$t cp $(APP)/hexrepo/lists/v1/* $(APP)/hexrepo/www/keys/
	$t rm -rf $(APP)/deps/hexkeys_a $(APP)/lock.mk

	$i "Check that the rollback is reported and the stored key lists kept"
	$t ! $(MAKE) -C $(APP) --no-print-directory fetch-deps V=0 >$(APP)/fetch.log 2>&1
	$t grep -q 'Error: could not verify the Hex registry for hexkeys_a: key_list_rollback.' $(APP)/fetch.log
	$t test ! -e $(APP)/deps/hexkeys_a
	$t ! grep -q hexkeys_a $(APP)/lock.mk
	$t cmp $(APP)/hexrepo/lists/v2/intermediate $(APP)/.erlang.mk/hex/keys/intermediate
	$t cmp $(APP)/hexrepo/lists/v2/signing $(APP)/.erlang.mk/hex/keys/signing

	$(hex_keys_repo_stop)
