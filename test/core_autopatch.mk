# Core: Autopatch.

core_autopatch_TARGETS = $(call list_targets,core-autopatch)

.PHONY: core-autopatch $(core_autopatch_TARGETS)

core-autopatch: $(core_autopatch_TARGETS)

core-autopatch-erlang-mk-ebin-symlink: init

	$i "Bootstrap a new OTP library named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Create an Erlang.mk dependency whose ebin is a symlink"
	$t mkdir $(APP)/my_dep
	$t cp ../erlang.mk $(APP)/my_dep/
	$t $(MAKE) -C $(APP)/my_dep/ -f erlang.mk bootstrap-lib $v
	$t mkdir -p $(APP)/keep
	$t echo keep > $(APP)/keep/file
	$t ln -s $(abspath $(APP)/keep) $(APP)/my_dep/ebin
	$t cd $(APP)/my_dep && \
		git init -q -b master && \
		git config user.email "testsuite@erlang.mk" && \
		git config user.name "test suite" && \
		git add . && \
		git commit -q --no-gpg-sign -m "Tests"

	$i "Add my_dep to the list of dependencies"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = my_dep\ndep_my_dep = git file://$(abspath $(APP)/my_dep) master\n"}' $(APP)/Makefile

	$i "Build the application"
	$t $(MAKE) -C $(APP) $v

	$i "Check that autopatch removed the link and kept its target"
	$t test -f $(APP)/keep/file

core-autopatch-extended: init

	$i "Bootstrap a new OTP library named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Add Ranch to the list of dependencies"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = ranch\n"}' $(APP)/Makefile

	$i "Extend autopatch-ranch to create an additional module"
	$t echo "autopatch-ranch:: ; rm -f \$$(DEPS_DIR)/ranch/src/ranch_protocol.erl" >> $(APP)/Makefile

	$i "Build the application"
	$t $(MAKE) -C $(APP) $v

	$i "Check that the module was removed"
	$t ! test -e $(APP)/deps/ranch/src/ranch_protocol.erl
	$t ! test -e $(APP)/deps/ranch/ebin/ranch_protocol.beam

core-autopatch-extended-erlc-opts: init

	$i "Bootstrap a new OTP library named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Add couchbeam to the list of dependencies"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = couchbeam\ndep_couchbeam = git https://github.com/benoitc/couchbeam 1.7.0\n"}' $(APP)/Makefile

	$i "Extend autopatch-couchbeam to add options to its ERLC_OPTS"
	$t echo "autopatch-couchbeam:: ; echo >> \$$(DEPS_DIR)/couchbeam/Makefile; echo 'ERLC_OPTS += -DWITH_JIFFY' >> \$$(DEPS_DIR)/couchbeam/Makefile" >> $(APP)/Makefile

	$i "Build the application"
	$t $(MAKE) -C $(APP) $v

	$i "Check that couchbeam_ejson was compiled with the added option"
	$t $(ERL) -pa $(APP)/deps/couchbeam/ebin -eval 'c:m(couchbeam_ejson), halt()' | grep -c "WITH_JIFFY" | grep -q 1

core-autopatch-no-autopatch: init

	$i "Bootstrap a new OTP library named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Add Cowboy to the list of dependencies and Cowlib to the NO_AUTOPATCH list"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = cowboy\nNO_AUTOPATCH = cowlib\n"}' $(APP)/Makefile

	$i "Build the application"
	$t $(MAKE) -C $(APP) $v

	$i "Check that all dependencies were fetched"
	$t test -d $(APP)/deps/cowboy
	$t test -d $(APP)/deps/cowlib
	$t test -d $(APP)/deps/ranch

	$i "Check that Cowlib was not autopatched"
	$t grep -q Hoguin $(APP)/deps/cowlib/erlang.mk

core-autopatch-no-autopatch-erlang-mk: init

	$i "Bootstrap a new OTP library named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Add Cowlib to the list of dependencies and set NO_AUTOPATCH_ERLANG_MK=1"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = cowlib\nNO_AUTOPATCH_ERLANG_MK = 1\n"}' $(APP)/Makefile

	$i "Build the application"
	$t $(MAKE) -C $(APP) $v

	$i "Check that all dependencies were fetched"
	$t test -d $(APP)/deps/cowlib

	$i "Check that Erlang.mk was not autopatched"
	$t grep -q Hoguin $(APP)/deps/cowlib/erlang.mk

core-autopatch-no-autopatch-rebar: init

	$i "Bootstrap a new OTP library named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Add poolboy to the list of dependencies and to the NO_AUTOPATCH list"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = poolboy\ndep_poolboy = git https://github.com/devinus/poolboy 1.5.2\nNO_AUTOPATCH = poolboy\n"}' $(APP)/Makefile

	$i "Fetch the dependency without building it"
	$t $(MAKE) -C $(APP) $(CURDIR)/$(APP)/deps/poolboy $v

	$i "Check that poolboy was fetched"
	$t test -d $(APP)/deps/poolboy
	$t test -f $(APP)/deps/poolboy/rebar.config

	$i "Check that poolboy was not autopatched"
	$t if test -f $(APP)/deps/poolboy/Makefile && grep -q erlang.mk $(APP)/deps/poolboy/Makefile; then false; fi

core-autopatch-port_env: init

	$i "Bootstrap a new OTP library named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Bootstrap a new NIF named my_dep inside $(APP) that uses rebar"
	$t mkdir $(APP)/my_dep
	$t cp ../erlang.mk $(APP)/my_dep/
	$t $(MAKE) -C $(APP)/my_dep/ -f erlang.mk bootstrap-lib $v
	$t $(MAKE) -C $(APP)/my_dep/ new-nif n=my_dep $v
	$t rm $(APP)/my_dep/erlang.mk $(APP)/my_dep/Makefile

	$i "Add a rebar.config file with port_env to my_dep"
	$t echo "{port_env, [" >> $(APP)/my_dep/rebar.config
	$t echo "{\"CFLAGS\", \"\$$CFLAGS \$$(pkg-config --cflags domain-classifier 2>/dev/null)\"}," >> $(APP)/my_dep/rebar.config
	$t echo "{\"LDFLAGS\", \"\$$LDFLAGS \$$(pkg-config --libs domain-classifier 2>/dev/null)\"}" >> $(APP)/my_dep/rebar.config
	$t echo "]}." >> $(APP)/my_dep/rebar.config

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

	$i "Confirm that the port_env configuration was expanded properly"
	$t grep -q "shell pkg-config" $(APP)/deps/my_dep/c_src/Makefile.erlang.mk

core-autopatch-rebar: init

	$i "Bootstrap a new OTP library named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Add erlsha2 to the list of dependencies"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = erlsha2\ndep_erlsha2 = git https://github.com/vinoski/erlsha2 master\n"}' $(APP)/Makefile

	$i "Build the application"
	$t $(MAKE) -C $(APP) $v

	$i "Check that erlsha2 was fetched and built"
	$t test -d $(APP)/deps/erlsha2
	$t test -f $(APP)/deps/erlsha2/ebin/erlsha2.beam
ifneq ($(PLATFORM),msys2)
	$t test -f $(APP)/deps/erlsha2/priv/erlsha2_nif.so
endif

core-autopatch-rebar-apps: init

	$i "Bootstrap a new OTP library named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Create a new library my_app"
	$t $(MAKE) -C $(APP) new-lib in=my_app $v

	$i "Add Cowlib to the list of dependencies for my_app and record when DEPS is overridden"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = cowlib\ndep_cowlib_commit = 2.13.0\nifneq (\$$(origin DEPS),file)\n\$$(shell touch ../../deps-overridden)\nendif\n"}' $(APP)/apps/my_app/Makefile

	$i "Bootstrap application my_dep inside $(APP) that uses rebar"
	$t mkdir $(APP)/my_dep
	$t cp ../erlang.mk $(APP)/my_dep/
	$t $(MAKE) -C $(APP)/my_dep/ -f erlang.mk bootstrap-lib LEGACY=1 $v
	$t rm $(APP)/my_dep/erlang.mk $(APP)/my_dep/Makefile
	$t echo '{deps, []}.' > $(APP)/my_dep/rebar.config

	$i "Add my_dep to the list of dependencies"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = my_dep\ndep_my_dep = cp $(CURDIR)/$(APP)/my_dep/\n"}' $(APP)/Makefile

	$i "Build the application"
	$t $(MAKE) -C $(APP) $v

	$i "Check that my_app was always built with its own dependencies"
	$t test -f $(APP)/deps/cowlib/ebin/cowlib.app
	$t test -f $(APP)/apps/my_app/ebin/my_app.app
	$t test ! -e $(APP)/deps-overridden

core-autopatch-rebar-erl-first-files: init

	$i "Bootstrap a new OTP library named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Bootstrap a rebar application my_dep whose parse_transform must compile after a helper"
	$t mkdir $(APP)/my_dep
	$t cp ../erlang.mk $(APP)/my_dep/
	$t $(MAKE) -C $(APP)/my_dep/ -f erlang.mk bootstrap-lib LEGACY=1 $v
	$t rm $(APP)/my_dep/erlang.mk $(APP)/my_dep/Makefile

	$i "Add a rebar.config with erl_first_files; a_user sorts before helper so COMPILE_FIRST is required"
	$t echo '{erl_first_files, ["src/helper.erl", "src/pt.erl"]}.' > $(APP)/my_dep/rebar.config
	$t printf "%s\n" \
		"-module(helper)." \
		"-export([ok/0])." \
		"ok() -> ok." > $(APP)/my_dep/src/helper.erl
	$t printf "%s\n" \
		"-module(pt)." \
		"-export([parse_transform/2])." \
		"parse_transform(Forms, _) -> ok = helper:ok(), Forms." > $(APP)/my_dep/src/pt.erl
	$t printf "%s\n" \
		"-module(a_user)." \
		"-compile({parse_transform, pt})." \
		"-export([f/0])." \
		"f() -> ok." > $(APP)/my_dep/src/a_user.erl

	$i "Add my_dep to the list of dependencies"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = my_dep\ndep_my_dep = cp $(CURDIR)/$(APP)/my_dep/\n"}' $(APP)/Makefile

	$i "Build the application"
	$t $(MAKE) -C $(APP) $v

	$i "Check that erl_first_files were autopatched and the parse_transform compiled"
	$t grep -q "COMPILE_FIRST += helper pt" $(APP)/deps/my_dep/Makefile
	$t test -f $(APP)/deps/my_dep/ebin/a_user.beam
	$t test -f $(APP)/deps/my_dep/ebin/helper.beam
	$t test -f $(APP)/deps/my_dep/ebin/pt.beam

core-autopatch-rebar-git_subdir: init

	$i "Bootstrap a new OTP library named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Bootstrap application my_dep inside $(APP) that uses rebar"
	$t mkdir $(APP)/my_dep
	$t cp ../erlang.mk $(APP)/my_dep/
	$t $(MAKE) -C $(APP)/my_dep/ -f erlang.mk bootstrap LEGACY=1 $v
	$t rm $(APP)/my_dep/erlang.mk $(APP)/my_dep/Makefile

	$i "Add a rebar.config file with git_subdir to my_dep"
	$t echo '{deps, [{eqwalizer_support, {git_subdir, "https://github.com/whatsapp/eqwalizer.git", {branch, "main"}, "eqwalizer_support"}} ]}.' > $(APP)/my_dep/rebar.config

	$i "Add my_dep to the list of dependencies"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = my_dep\ndep_my_dep = cp $(CURDIR)/$(APP)/my_dep/\n"}' $(APP)/Makefile

	$i "Build the application"
	$t $(MAKE) -C $(APP) $v

	$i "Check that eqwalizer_support was fetched and built"
	$t test -d $(APP)/deps/eqwalizer_support
	$t test -f $(APP)/deps/eqwalizer_support/ebin/eqwalizer.beam
	$t test -f $(APP)/deps/eqwalizer_support/ebin/eqwalizer_specs.beam

core-autopatch-rebar-hex-req: init

	$i "Bootstrap a new OTP library named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Bootstrap application my_dep inside $(APP) that uses rebar"
	$t mkdir $(APP)/my_dep
	$t cp ../erlang.mk $(APP)/my_dep/
	$t $(MAKE) -C $(APP)/my_dep/ -f erlang.mk bootstrap-lib LEGACY=1 $v
	$t rm $(APP)/my_dep/erlang.mk $(APP)/my_dep/Makefile

	$i "Add a rebar.config with a pessimistic requirement and a minimum Hex version"
	$t printf '%s\n' \
		'{deps, [' \
		'{cowlib, "~> 2.13"},' \
		'{jsx, ">= 3.0.0"}' \
		']}.' > $(APP)/my_dep/rebar.config

	$i "Add my_dep to the list of dependencies"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = my_dep\ndep_my_dep = cp $(CURDIR)/$(APP)/my_dep/\n"}' $(APP)/Makefile

	$i "Build the application"
	$t $(MAKE) -C $(APP) $v

	$i "Check that cowlib is above 2.13.0 and jsx is at least 3.0.0"
	$t $(ERL) -eval " \
		Vsn = fun(Name) -> \
			Path = \"$(APP)/deps/\" ++ Name ++ \"/ebin/\" ++ Name ++ \".app\", \
			{ok, [{application, _, Props}]} = file:consult(Path), \
			{vsn, V} = lists:keyfind(vsn, 1, Props), \
			Parts = [list_to_integer(P) || P <- string:split(V, \".\", all)], \
			list_to_tuple(lists:sublist(Parts ++ [0, 0], 3)) \
		end, \
		true = Vsn(\"cowlib\") > {2, 13, 0}, \
		true = Vsn(\"jsx\") >= {3, 0, 0}, \
		halt()"

# This test is expected to fail when run in parallel and flock/lockf is not available.
core-autopatch-two-rebar: init

	$i "Bootstrap a new OTP library named $(APP)"
	$t mkdir $(APP)/
	$t cp ../erlang.mk $(APP)/
	$t $(MAKE) -C $(APP) -f erlang.mk bootstrap-lib $v

	$i "Add two Rebar projects to the list of dependencies"
	$t perl -ni.bak -e 'print;if ($$.==1) {print "DEPS = epgsql mochiweb\ndep_epgsql = git https://github.com/epgsql/epgsql devel\ndep_mochiweb = git https://github.com/mochi/mochiweb main\n"}' $(APP)/Makefile

	$i "Build the application"
	$t $(MAKE) -C $(APP) $v
