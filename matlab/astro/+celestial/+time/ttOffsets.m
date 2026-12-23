function [TTmUT1, TTmUTC] = ttOffsets(JD)
    % TT-UT1 and TT-UTC for any date, fast enough for repeated calls
    %   The values of celestial.time.tt_utc are read once per day on a grid of
    %   dates and kept in memory (tt_utc reads the IERS files on each call).
    %   Before 1961 TT-UT1 is taken from celestial.time.delta_t.
    %   After the last date of the IERS files the last value is used.
    %   If the IERS files can not be read, a warning is issued and constant
    %   values, good to about 0.6 s for 2017-2026, are used.
    % Input  : - Array of JD (the difference between UTC, UT1, TT and TDB is
    %            not important here).
    % Output : - TT-UT1 [s], same size as the input.
    %          - TT-UTC [s], same size as the input. NaN before 1992.
    % Author : A.M. Krassilchtchikov (Dec 2026)
    % Example: [TTmUT1, TTmUTC] = celestial.time.ttOffsets([2451545; 2461000])

    arguments
        JD
    end
    persistent Grid

    JD_1961 = 2437300.5;   % UT1-TAI is used from this date
    TTmTAI  = 32.184;

    Now = celestial.time.julday;
    if isempty(Grid) || abs(Now - Grid.Loaded)>1
        Grid = struct('Loaded',Now, 'JD',(JD_1961:1:Now+30).', 'TTmUT1',[], 'TTmUTC',[]);
        try
            [UTC, UT1]  = celestial.time.tt_utc(Grid.JD);
            % TAI-UTC is an integer number of seconds
            Grid.TTmUTC = fillmissing(round(UTC(:) - TTmTAI) + TTmTAI, 'previous');
            Grid.TTmUT1 = fillmissing(UT1(:), 'previous');
        catch ME
            warning('celestial:time:ttOffsets', 'IERS files can not be read, using constant TT-UTC: %s', ME.message);
            Grid.JD     = [2457754.5; Now+30];       % since 1 Jan 2017
            Grid.TTmUTC = [69.184; 69.184];
            Grid.TTmUT1 = [69.2; 69.2];
        end
    end

    JDin   = min(JD, Grid.JD(end));
    TTmUTC = interp1(Grid.JD, Grid.TTmUTC, JDin, 'previous', NaN);
    TTmUT1 = interp1(Grid.JD, Grid.TTmUT1, JDin, 'linear', NaN);
    Early  = JD<JD_1961;
    if any(Early, 'all')
        TTmUT1(Early) = celestial.time.delta_t(JD(Early));
    end
    TTmUTC = reshape(TTmUTC, size(JD));
    TTmUT1 = reshape(TTmUT1, size(JD));

end
