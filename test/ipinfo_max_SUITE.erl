-module(ipinfo_max_SUITE).

-include_lib("eunit/include/eunit.hrl").
-include_lib("common_test/include/ct.hrl").

-export([
    all/0,
    groups/0,
    init_per_suite/1,
    end_per_suite/1,
    init_per_group/2,
    end_per_group/2,
    init_per_testcase/2,
    end_per_testcase/2
]).

-export([
    details_test/1,
    res_proxy_details_test/1,
    non_res_proxy_details_test/1,
    current_ip_details_test/1,
    error_details_test/1
]).

% Default bookish_spork port is 32002
-define(MOCK_BASE_URL, <<"http://127.0.0.1:32002/lookup">>).

all() ->
    [details_test, {group, mocked}].

groups() ->
    [{mocked, [], [
        res_proxy_details_test,
        non_res_proxy_details_test,
        current_ip_details_test,
        error_details_test
    ]}].

init_per_suite(Config) ->
    {ok, _} = application:ensure_all_started(ipinfo),
    Token = case os:getenv("IPINFO_TOKEN") of
        false -> nil;
        TokenStr -> list_to_binary(TokenStr)
    end,
    [{token, Token} | Config].

end_per_suite(_Config) ->
    ok = application:stop(ipinfo).

init_per_group(mocked, Config) ->
    {ok, _} = application:ensure_all_started(bookish_spork),
    Config.

end_per_group(mocked, _Config) ->
    ok = application:stop(bookish_spork).

init_per_testcase(details_test, Config) ->
    Config;
init_per_testcase(_TestCase, Config) ->
    {ok, _} = bookish_spork:start_server(),
    Config.

end_per_testcase(details_test, _Config) ->
    ok;
end_per_testcase(_TestCase, _Config) ->
    ok = bookish_spork:stop_server().

details_test(Config) ->
    Token = proplists:get_value(token, Config),
    {ok, IpInfoMax} = ipinfo_max:create(Token),
    {ok, Details} = ipinfo_max:details(IpInfoMax, <<"8.8.8.8">>),

    % Verify required fields
    ?assertEqual(<<"8.8.8.8">>, maps:get(ip, Details)),
    ?assertNotEqual(nil, maps:get(hostname, Details)),

    % Check geo object
    #{geo := Geo} = Details,
    ?assertNotEqual(nil, maps:get(city, Geo)),
    ?assertNotEqual(nil, maps:get(region, Geo)),
    ?assertNotEqual(nil, maps:get(region_code, Geo)),
    ?assertNotEqual(nil, maps:get(country, Geo)),
    ?assertNotEqual(nil, maps:get(country_code, Geo)),
    ?assertNotEqual(nil, maps:get(continent, Geo)),
    ?assertNotEqual(nil, maps:get(continent_code, Geo)),
    ?assertNotEqual(nil, maps:get(latitude, Geo)),
    ?assertNotEqual(nil, maps:get(longitude, Geo)),
    ?assertNotEqual(nil, maps:get(timezone, Geo)),
    ?assertNotEqual(nil, maps:get(postal_code, Geo)),
    ?assertNotEqual(nil, maps:get(dma_code, Geo)),
    ?assertNotEqual(nil, maps:get(geoname_id, Geo)),
    ?assertNotEqual(nil, maps:get(radius, Geo)),
    ?assertNotEqual(nil, maps:get(country_name, Geo)),
    ?assertNotEqual(nil, maps:get(is_eu, Geo)),
    ?assertNotEqual(nil, maps:get(country_flag, Geo)),
    ?assertNotEqual(nil, maps:get(country_currency, Geo)),
    ?assertNotEqual(nil, maps:get(country_flag_url, Geo)),

    % Check as object
    As = maps:get(as, Details),
    ?assertNotEqual(nil, maps:get(asn, As)),
    ?assertNotEqual(nil, maps:get(name, As)),
    ?assertNotEqual(nil, maps:get(domain, As)),
    ?assertNotEqual(nil, maps:get(type, As)),
    ?assertNotEqual(nil, maps:get(last_changed, As)),

    % Check mobile and anonymous objects
    ?assertNotEqual(nil, maps:get(mobile, Details)),
    Anonymous = maps:get(anonymous, Details),
    ?assertNotEqual(nil, maps:get(is_proxy, Anonymous)),
    ?assertNotEqual(nil, maps:get(is_relay, Anonymous)),
    ?assertNotEqual(nil, maps:get(is_tor, Anonymous)),
    ?assertNotEqual(nil, maps:get(is_vpn, Anonymous)),

    % Max only: 8.8.8.8 is not a residential proxy, so is_res_proxy is
    % false and last_seen/percent_days_seen are absent
    ?assertEqual(false, maps:get(is_res_proxy, Anonymous)),
    ?assertNot(maps:is_key(last_seen, Anonymous)),
    ?assertNot(maps:is_key(percent_days_seen, Anonymous)),

    % Check network flags
    ?assertNotEqual(nil, maps:get(is_anonymous, Details)),
    ?assertNotEqual(nil, maps:get(is_anycast, Details)),
    ?assertNotEqual(nil, maps:get(is_hosting, Details)),
    ?assertNotEqual(nil, maps:get(is_mobile, Details)),
    ?assertNotEqual(nil, maps:get(is_satellite, Details)).

res_proxy_details_test(_Config) ->
    % Residential proxy example response from https://ipinfo.io/developers/max-api
    MockBody = jsx:encode(#{
        <<"ip">> => <<"102.214.45.113">>,
        <<"geo">> => #{
            <<"city">> => <<"Zanzibar">>,
            <<"region">> => <<"Zanzibar Urban/West">>,
            <<"region_code">> => <<"15">>,
            <<"country">> => <<"Tanzania">>,
            <<"country_code">> => <<"TZ">>,
            <<"continent">> => <<"Africa">>,
            <<"continent_code">> => <<"AF">>,
            <<"latitude">> => -6.16394,
            <<"longitude">> => 39.19793,
            <<"timezone">> => <<"Africa/Dar_es_Salaam">>,
            <<"geoname_id">> => <<"148730">>,
            <<"radius">> => 20
        },
        <<"as">> => #{
            <<"asn">> => <<"AS328676">>,
            <<"name">> => <<"Zanzibar Information Communication Technology "
                            "Infrastructure Agency (ZICTIA)">>,
            <<"domain">> => <<"zictia.go.tz">>,
            <<"type">> => <<"government">>,
            <<"last_changed">> => <<"2022-12-01">>
        },
        <<"mobile">> => #{},
        <<"anonymous">> => #{
            <<"name">> => <<"ProxyScrape">>,
            <<"last_seen">> => <<"2026-08-21">>,
            <<"percent_days_seen">> => 100,
            <<"is_proxy">> => false,
            <<"is_relay">> => false,
            <<"is_tor">> => false,
            <<"is_vpn">> => false,
            <<"is_res_proxy">> => true
        },
        <<"is_anonymous">> => true,
        <<"is_anycast">> => false,
        <<"is_hosting">> => false,
        <<"is_mobile">> => false,
        <<"is_satellite">> => false
    }),
    bookish_spork:stub_request([200, #{}, MockBody]),

    {ok, IpInfoMax} = ipinfo_max:create(<<"test_token">>,
        [{base_url, ?MOCK_BASE_URL}]),
    {ok, Details} = ipinfo_max:details(IpInfoMax, <<"102.214.45.113">>),

    % Same endpoint and auth as Plus
    {ok, Request} = bookish_spork:capture_request(),
    ?assertEqual(<<"/lookup/102.214.45.113">>, bookish_spork_request:uri(Request)),
    ?assertEqual(<<"Bearer test_token">>,
        bookish_spork_request:header(Request, "Authorization")),

    ?assertEqual(<<"102.214.45.113">>, maps:get(ip, Details)),
    ?assertEqual(true, maps:get(is_anonymous, Details)),

    % Max fields reach the caller
    #{anonymous := Anonymous} = Details,
    ?assertEqual(true, maps:get(is_res_proxy, Anonymous)),
    ?assertEqual(<<"2026-08-21">>, maps:get(last_seen, Anonymous)),
    ?assertEqual(100, maps:get(percent_days_seen, Anonymous)),
    ?assertEqual(<<"ProxyScrape">>, maps:get(name, Anonymous)),
    ?assertEqual(false, maps:get(is_proxy, Anonymous)),
    ?assertEqual(false, maps:get(is_relay, Anonymous)),
    ?assertEqual(false, maps:get(is_tor, Anonymous)),
    ?assertEqual(false, maps:get(is_vpn, Anonymous)),

    % Geo is enriched as in Plus
    #{geo := Geo} = Details,
    ?assertEqual(<<"Tanzania">>, maps:get(country_name, Geo)),
    ?assertEqual(false, maps:get(is_eu, Geo)),
    ?assertEqual(<<"https://cdn.ipinfo.io/static/images/countries-flags/TZ.svg">>,
        maps:get(country_flag_url, Geo)),
    ?assertEqual(#{<<"code">> => <<"TZS">>, <<"symbol">> => <<"TSh">>},
        maps:get(country_currency, Geo)),
    ?assertEqual(#{<<"code">> => <<"AF">>, <<"name">> => <<"Africa">>},
        maps:get(continent, Geo)),

    % Second lookup is served from the cache, without another request
    ?assertEqual({ok, Details},
        ipinfo_max:details(IpInfoMax, <<"102.214.45.113">>)),
    ?assertEqual({error, no_request}, bookish_spork:capture_request()).

non_res_proxy_details_test(_Config) ->
    % Non residential proxy example response from https://ipinfo.io/developers/max-api
    MockBody = jsx:encode(#{
        <<"ip">> => <<"1.0.126.158">>,
        <<"hostname">> => <<"158.126.0.1.megaegg.ne.jp">>,
        <<"geo">> => #{
            <<"city">> => <<"Matsue">>,
            <<"region">> => <<"Shimane">>,
            <<"region_code">> => <<"32">>,
            <<"country">> => <<"Japan">>,
            <<"country_code">> => <<"JP">>,
            <<"continent">> => <<"Asia">>,
            <<"continent_code">> => <<"AS">>,
            <<"latitude">> => 35.48333,
            <<"longitude">> => 133.05,
            <<"timezone">> => <<"Asia/Tokyo">>,
            <<"postal_code">> => <<"690-0801">>,
            <<"geoname_id">> => <<"1857550">>,
            <<"radius">> => 50,
            <<"last_changed">> => <<"2026-08-09">>
        },
        <<"as">> => #{
            <<"asn">> => <<"AS18144">>,
            <<"name">> => <<"Enecom,Inc.">>,
            <<"domain">> => <<"enecom.co.jp">>,
            <<"type">> => <<"business">>,
            <<"last_changed">> => <<"2021-05-01">>
        },
        <<"mobile">> => #{},
        <<"anonymous">> => #{
            <<"is_proxy">> => false,
            <<"is_relay">> => false,
            <<"is_tor">> => false,
            <<"is_vpn">> => false,
            <<"is_res_proxy">> => false
        },
        <<"is_anonymous">> => false,
        <<"is_anycast">> => false,
        <<"is_hosting">> => false,
        <<"is_mobile">> => false,
        <<"is_satellite">> => false
    }),
    bookish_spork:stub_request([200, #{}, MockBody]),

    {ok, IpInfoMax} = ipinfo_max:create(<<"test_token">>,
        [{base_url, ?MOCK_BASE_URL}]),
    {ok, Details} = ipinfo_max:details(IpInfoMax, <<"1.0.126.158">>),

    ?assertEqual(<<"1.0.126.158">>, maps:get(ip, Details)),
    ?assertEqual(false, maps:get(is_anonymous, Details)),

    % is_res_proxy is false, last_seen and percent_days_seen are absent
    #{anonymous := Anonymous} = Details,
    ?assertEqual(false, maps:get(is_res_proxy, Anonymous)),
    ?assertNot(maps:is_key(last_seen, Anonymous)),
    ?assertNot(maps:is_key(<<"last_seen">>, Anonymous)),
    ?assertNot(maps:is_key(percent_days_seen, Anonymous)),
    ?assertNot(maps:is_key(<<"percent_days_seen">>, Anonymous)),

    % Geo is enriched as in Plus
    #{geo := Geo} = Details,
    ?assertEqual(<<"Japan">>, maps:get(country_name, Geo)),
    ?assertEqual(false, maps:get(is_eu, Geo)),
    ?assertEqual(<<"https://cdn.ipinfo.io/static/images/countries-flags/JP.svg">>,
        maps:get(country_flag_url, Geo)).

current_ip_details_test(_Config) ->
    MockBody = jsx:encode(#{
        <<"ip">> => <<"1.0.126.158">>,
        <<"anonymous">> => #{
            <<"is_proxy">> => false,
            <<"is_relay">> => false,
            <<"is_tor">> => false,
            <<"is_vpn">> => false,
            <<"is_res_proxy">> => false
        }
    }),
    bookish_spork:stub_request([200, #{}, MockBody]),

    {ok, IpInfoMax} = ipinfo_max:create(<<"test_token">>,
        [{base_url, ?MOCK_BASE_URL}]),
    {ok, Details} = ipinfo_max:details(IpInfoMax),

    {ok, Request} = bookish_spork:capture_request(),
    ?assertEqual(<<"/lookup/me">>, bookish_spork_request:uri(Request)),
    ?assertEqual(<<"1.0.126.158">>, maps:get(ip, Details)).

error_details_test(_Config) ->
    {ok, IpInfoMax} = ipinfo_max:create(<<"test_token">>,
        [{base_url, ?MOCK_BASE_URL}]),

    bookish_spork:stub_request([429, #{}, <<>>]),
    ?assertEqual({error, rate_limit_error},
        ipinfo_max:details(IpInfoMax, <<"8.8.8.8">>)),

    bookish_spork:stub_request([403, #{}, <<>>]),
    ?assertEqual({error, unexpected_status},
        ipinfo_max:details(IpInfoMax, <<"8.8.8.8">>)).
