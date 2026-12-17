-module(mod_exchange_rates_tests).

-include_lib("eunit/include/eunit.hrl").

-define(ECB, <<"<?xml version='1.0'?><gesmes:Envelope><Cube><Cube>"
               "<Cube currency='USD' rate='1.25'/>"
               "<Cube currency='AED' rate='4.50'/>"
               "</Cube></Cube></gesmes:Envelope>">>).

-define(EXTRA, <<"["
    "{\"base\":\"USD\",\"quote\":\"CLP\",\"rate\":950},"
    "{\"base\":\"USD\",\"quote\":\"DOP\",\"rate\":61.5},"
    "{\"base\":\"USD\",\"quote\":\"AED\",\"rate\":3.6725},"
    "{\"base\":\"USD\",\"quote\":\"GBP\",\"rate\":0.8}"
    "]">>).

-define(QUOTES, "AED,ALL,BHD,BSD,CLP,COP,DOP,DZD,GEL,LKR,MAD,NGN,OMR,PYG,SAR,TTD,XOF").

supplemental_rates_test() ->
    Codes = binary:split(<<?QUOTES>>, <<",">>, [global]),
    JSON = z_json:encode([
        #{<<"base">> => <<"USD">>, <<"quote">> => Code, <<"rate">> => 2}
        || Code <- Codes
    ]),
    Expected = maps:from_keys(Codes, 2.0),
    ?assertEqual(Expected#{<<"USD">> => 1.0}, fetch({error, timeout}, JSON)).

ecb_precedence_test() ->
    ?assertEqual(#{
        <<"USD">> => 1.0, <<"EUR">> => 0.8, <<"AED">> => 3.6,
        <<"CLP">> => 950.0, <<"DOP">> => 61.5
    }, fetch(?ECB, ?EXTRA)).

ecb_unavailable_test() ->
    ?assertEqual(#{
        <<"USD">> => 1.0, <<"AED">> => 3.6725,
        <<"CLP">> => 950.0, <<"DOP">> => 61.5
    }, fetch({error, timeout}, ?EXTRA)).

invalid_json_test() ->
    ?assertEqual(#{<<"USD">> => 1.0, <<"EUR">> => 0.8, <<"AED">> => 3.6},
        fetch(?ECB, <<"invalid">>)).

invalid_rates_test() ->
    JSON = <<"["
        "{\"base\":\"EUR\",\"quote\":\"CLP\",\"rate\":950},"
        "{\"base\":\"USD\",\"quote\":\"DOP\",\"rate\":0},"
        "{\"base\":\"USD\",\"quote\":\"AED\",\"rate\":3.6725}"
        "]">>,
    ?assertEqual(#{<<"USD">> => 1.0, <<"AED">> => 3.6725},
        fetch(<<"<gesmes:Envelope/>">>, JSON)).

fetch(ECB, Extra) ->
    meck:new(z_url_fetch, [passthrough]),
    try
        meck:expect(z_url_fetch, fetch, fun
            ("https://www.ecb.europa.eu/" ++ _ = Url, _) -> response(Url, ECB);
            ("https://api.frankfurter.dev/v2/rates?base=USD&quotes=" ?QUOTES = Url, _) ->
                response(Url, Extra)
        end),
        Rates = mod_exchange_rates:fetch(),
        ?assert(meck:validate(z_url_fetch)),
        Rates
    after
        meck:unload(z_url_fetch)
    end.

response(_, {error, _} = Error) -> Error;
response(Url, Body) -> {ok, {Url, [], byte_size(Body), Body}}.
