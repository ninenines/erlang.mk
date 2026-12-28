%% Copyright (c) Loïc Hoguin <essen@ninenines.eu>
%% This file is part of erlang.mk and subject to the terms of the ISC License.

%% A Hex repository signed with test root keys, for the
%% registry verification tests. gen/1 writes the files and
%% start/1 serves them over HTTP on a random local port.

-module(hex_repo_server).
-export([gen/1]).
-export([start/1]).

-define(DAY, 86400).

gen(Dir) ->
	Root1 = key(),
	Root2 = key(),
	Inter = key(),
	Signing = key(),
	Fresh = key(),
	Now = erlang:system_time(second),
	ok = filelib:ensure_dir(filename:join([Dir, "www", "keys", "x"])),
	ok = filelib:ensure_dir(filename:join([Dir, "www", "tarballs", "x"])),
	ok = file:write_file(filename:join(Dir, "root_keys.config"),
		io_lib:format("~p.~n", [[pem(Root1), pem(Root2)]])),
	Lists = fun(Name, Version, ExpiresAt) ->
		ListDir = filename:join([Dir, "lists", Name]),
		ok = filelib:ensure_dir(filename:join(ListDir, "x")),
		ok = file:write_file(filename:join(ListDir, "intermediate"),
			hex_registry:build_intermediate_keys(#{
				version => Version,
				expires_at => ExpiresAt,
				intermediate_keys => [active(Inter)],
				root_keys => [active(Root1), active(Root2)]
			}, [Root1, Root2])),
		ok = file:write_file(filename:join(ListDir, "signing"),
			hex_registry:build_signing_keys(#{
				version => Version,
				expires_at => ExpiresAt,
				signing_keys => [active(Signing)],
				freshness_keys => [active(Fresh)]
			}, [Inter]))
	end,
	Lists("v1", 1, Now + 30 * ?DAY),
	Lists("v2", 2, Now + 30 * ?DAY),
	Lists("v2-conflict", 2, Now + 29 * ?DAY),
	Lists("expired", 3, Now - ?DAY),
	[begin
		Releases = [begin
			{ok, #{tarball := Tarball, outer_checksum := Outer, inner_checksum := Inner}} =
				hex_tarball:create(#{
					<<"name">> => Name,
					<<"version">> => Vsn,
					<<"app">> => Name,
					<<"build_tools">> => [<<"rebar3">>]
				}, [
					{"src/" ++ binary_to_list(Name) ++ ".app.src", iolist_to_binary(io_lib:format(
						"{application, ~s, [{vsn, \"~s\"}, {modules, []},"
						" {applications, [kernel, stdlib]}]}.~n", [Name, Vsn]))},
					{"src/" ++ binary_to_list(Name) ++ ".erl", iolist_to_binary(io_lib:format(
						"-module(~s).~n-export([vsn/0]).~nvsn() -> <<\"~s\">>.~n", [Name, Vsn]))}
				]),
			ok = file:write_file(filename:join([Dir, "www", "tarballs",
				binary_to_list(<<Name/binary, "-", Vsn/binary, ".tar">>)]), Tarball),
			#{version => Vsn, inner_checksum => Inner, outer_checksum => Outer, dependencies => []}
		end || Vsn <- [<<"1.0.0">>, <<"1.1.0">>]],
		Package = #{name => Name, repository => <<"hexpm">>, releases => Releases},
		Payload = hex_registry:encode_package(Package),
		File = filename:join([Dir, "www", "packages", binary_to_list(Name)]),
		ok = filelib:ensure_dir(File),
		ok = file:write_file(File, hex_registry:build_package(Package, none, [Signing])),
		ok = file:write_file(File ++ ".headers", [<<"x-hex-freshness: ">>,
			hex_registry:build_freshness(crypto:hash(sha256, Payload), Now + ?DAY, [Fresh]),
			<<"\r\n">>])
	end || Name <- [<<"hexkeys_a">>, <<"hexkeys_b">>]],
	ok.

key() ->
	public_key:generate_key({namedCurve, secp256r1}).

pem(Key) ->
	public_key:pem_encode([{'SubjectPublicKeyInfo', hex_registry:public_key_der(Key), not_encrypted}]).

active(Key) ->
	Der = hex_registry:public_key_der(Key),
	{ok, Algorithm} = hex_registry:public_key_algorithm(Der),
	#{algorithm => Algorithm, public_key => Der, status => 'KEY_ACTIVE'}.

%% Serves Dir/www and appends each request path to Dir/requests.log.
%% Writes Dir/hex_config.mk, then the port to Dir/port.
%% Stops on /stop or after 10 minutes.
start(Dir) ->
	{ok, LSocket} = gen_tcp:listen(0, [binary, {ip, {127, 0, 0, 1}},
		{packet, http_bin}, {active, false}, {reuseaddr, true}]),
	{ok, Port} = inet:port(LSocket),
	{ok, [RootKeys]} = file:consult(filename:join(Dir, "root_keys.config")),
	ok = file:write_file(filename:join(Dir, "hex_config.mk"), io_lib:format(
		"HEX_TEST_ROOT_KEYS = ~w~n"
		"HEX_TEST_VERIFY = true~n"
		"define HEX_CONFIG~n"
		"#{repo_url => <<\"http://127.0.0.1:~b\">>,"
		" repo_root_keys => $(HEX_TEST_ROOT_KEYS),"
		" repo_min_key_list_version => 1,"
		" repo_verify => $(HEX_TEST_VERIFY)}~n"
		"endef~n", [RootKeys, Port])),
	ok = file:write_file(filename:join(Dir, "port"), integer_to_list(Port)),
	_ = timer:apply_after(600000, erlang, halt, []),
	accept(Dir, LSocket).

accept(Dir, LSocket) ->
	{ok, Socket} = gen_tcp:accept(LSocket),
	Pid = spawn(fun() -> receive go -> request(Dir, Socket) end end),
	ok = gen_tcp:controlling_process(Socket, Pid),
	Pid ! go,
	accept(Dir, LSocket).

request(Dir, Socket) ->
	{ok, {http_request, 'GET', {abs_path, Path0}, _}} = gen_tcp:recv(Socket, 0),
	ok = skip_headers(Socket),
	[Path|_] = binary:split(Path0, <<"?">>),
	ok = file:write_file(filename:join(Dir, "requests.log"), [Path, $\n], [append]),
	case Path of
		<<"/stop">> ->
			reply(Socket, 200, <<>>, <<>>),
			halt();
		_ ->
			File = filename:join([Dir, "www", binary_to_list(Path) -- "/"]),
			case file:read_file(File) of
				{ok, Body} ->
					Headers = case file:read_file(File ++ ".headers") of
						{ok, H} -> H;
						{error, _} -> <<>>
					end,
					reply(Socket, 200, Headers, Body);
				{error, _} ->
					reply(Socket, 404, <<>>, <<>>)
			end
	end.

skip_headers(Socket) ->
	case gen_tcp:recv(Socket, 0) of
		{ok, http_eoh} -> ok;
		{ok, _} -> skip_headers(Socket)
	end.

reply(Socket, Status, Headers, Body) ->
	ok = inet:setopts(Socket, [{packet, raw}]),
	ok = gen_tcp:send(Socket, [
		<<"HTTP/1.1 ">>, integer_to_binary(Status), <<" Status\r\n">>,
		<<"content-length: ">>, integer_to_binary(byte_size(Body)), <<"\r\n">>,
		<<"connection: close\r\n">>,
		Headers,
		<<"\r\n">>,
		Body
	]),
	gen_tcp:close(Socket).
