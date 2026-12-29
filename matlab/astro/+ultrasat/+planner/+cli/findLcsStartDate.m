%==========================================================================
% Project     : ULTRASAT Planner
% File        : +planner/+cli/findLcsStartDate.m
% Author      : Chen Tishler <chen@tishler.dev>
% Created     : 2026-12-29
% Updated     : 2026-12-29
% Description : First start date, not before the requested one, on which the
%               LCS build of a plan works
%==========================================================================

function Date = findLcsStartDate(Planner, TargetList, MaxDays)
    % Try the requested start date, then each following day. Never an earlier one.
    % Input  : Planner    - LCS uplanner with StartTime, EndTime and UniqTarg
    %          TargetList - UniqTarg indices, empty = all
    %          MaxDays    - days to search after the requested date
    % Output : Date       - start day to give Planner.StartTime, NaT if none
    % Note   : LcsHelper_v4_findPlans is not used here. It reads the grid CSV,
    %          whose A_U differs from UniqTarg, so it can accept a date on
    %          which the build of this plan is empty.
    % Example: Date = ultrasat.planner.cli.findLcsStartDate(Planner, [], 60)

    if isempty(TargetList)
        TargetList = 1:height(Planner.UniqTarg);
    end
    Requested = dateshift(Planner.StartTime, 'start', 'day');
    Duration = Planner.EndTime - Planner.StartTime;

    for Offset = 0:MaxDays
        Date = Requested + days(Offset);

        % Same inputs as uplanner.buildLCS1, which schedules from the next day
        try
            Lcs = ultrasat.planner.LcsHelper_v4('AllSkyTable', Planner.UniqTarg(TargetList, :), ...
                'StartDate', Date + days(1), 'EndDate', Date + Planner.DailyWindowStartTime + Duration, ...
                'DailyWindowStartTime', Planner.DailyWindowStartTime, ...
                'prep_before_schedule', true, 'build_the_schedule', true);
            if Lcs.Variant_used > 0 && any(~isnan(Lcs.Daily_schedule(:)))
                return;
            end
        catch ME
            % A date without enough visible fields throws, try the next one
            fprintf('findLcsStartDate: %s: %s\n', char(Date, 'yyyy-MM-dd'), ME.message);
        end
    end
    Date = NaT;
end
