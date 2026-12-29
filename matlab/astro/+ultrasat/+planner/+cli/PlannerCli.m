%==========================================================================
% Project     : ULTRASAT Planner
% File        : +planner/+cli/PlannerCli.m
% Author      : Chen Tishler <chen@tishler.dev>
% Created     : 2026-12-29
% Updated     : 2026-12-29
% Description : Command-line session for HCS and LCS plans, without the GUI.
%               See README.md in this folder.
%==========================================================================

classdef PlannerCli < ultrasat.api.core.Loggable
    % Command-line session of the ULTRASAT Observation Planner.
    %
    % Example:
    %   p = ultrasat.planner.cli.PlannerCli('UserName', 'chen');
    %   p.newPlan('HCS');
    %   p.build('Target', 'HCS_S1');
    %   p.saveToFile('hcs.mat');
    %   p.login();                  % credentials from environment variables
    %   p.savePlan();
    %   p.submit('AllowUnvalidated', true);

    properties (SetAccess = private)
        PlanData                % ultrasat.api.models.PlanData of the current plan
        Planner                 % ultrasat.planner.uplanner of the current plan
        UserName = ''           % Planner name; the login name after login()
        Namespace = ''          % Server namespace, empty until login()
        BaseDataDir             % uplanner base data directory
    end

    properties (Access = private)
        Mclient                 % UplannerClient, empty until login()
        UserClient              % UserManagerClient
    end


    methods
        function obj = PlannerCli(Args)
            % Create a session. No login is needed for local work: 'UserName' defaults to
            % ULTRASAT_PLANNER_USER, else to the operating system user.
            arguments
                Args.UserName = getenv('ULTRASAT_PLANNER_USER')
            end

            obj.LogPrefix = 'PlannerCli';
            obj.UserName = char(Args.UserName);
            if isempty(obj.UserName)
                obj.UserName = getenv('USERNAME');          % Windows
            end
            if isempty(obj.UserName)
                obj.UserName = getenv('USER');              % Linux, macOS
            end
            if isempty(obj.UserName)
                obj.UserName = 'offline';
            end

            % Same data folder rule as MainModule
            obj.BaseDataDir = '~/matlab/data/ULTRASAT/';
            if ispc
                obj.BaseDataDir = fullfile(getenv('ASTROPACK_DATA_PATH'), 'ULTRASAT');
            end
        end

        % =================================================================
        %                           Plan creation
        % =================================================================

        function newPlan(obj, Type, Args)
            % Create a new HCS or LCS plan and load its default unique targets
            arguments
                obj
                Type {mustBeTextScalar}
                Args.Title = ''
                Args.StartTime = '2029-02-01 00:00:00'      % NewPlan.mlapp default
                Args.EndTime = []                           % default depends on Type
            end

            Type = upper(char(Type));
            StartTime = datetime(Args.StartTime);
            EndTime = Args.EndTime;
            switch Type
                case 'HCS'
                    TargetFile = 'HCS_fields.csv';
                    if isempty(EndTime), EndTime = StartTime + days(1); end
                case 'LCS'
                    TargetFile = 'LCS_fields.csv';
                    if isempty(EndTime), EndTime = '2030-03-28 00:00:00'; end
                otherwise
                    error('PlannerCli:UnsupportedType', 'Only HCS and LCS are supported, got "%s"', Type);
            end

            Planner = ultrasat.planner.uplanner('AstPlanner', obj.UserName, 'Type', Type, ...
                'StartTime', StartTime, 'EndTime', datetime(EndTime), ...
                'BaseDataDir', obj.BaseDataDir);
            Planner.Title = char(Args.Title);
            if isempty(Planner.Title)
                Planner.Title = sprintf('%s_%s', Type, char(datetime('now', 'Format', 'yyyyMMdd_HHmmss')));
            end

            obj.loadDefaultTargets(Planner, TargetFile);

            obj.PlanData = ultrasat.api.models.PlanData();
            obj.PlanData.planner = Planner;
            obj.Planner = Planner;
            obj.attachClient();
            obj.syncPlanData();
            obj.msglog('%s', sprintf('newPlan: %s "%s", %d targets', Type, Planner.Title, height(Planner.UniqTarg)));
        end


        function Result = listTargets(obj)
            % Return the unique targets of the current plan
            obj.requirePlan();
            Result = obj.Planner.UniqTarg(:, {'Name', 'RA', 'Dec'});
        end


        function build(obj, Args)
            % Build the current plan. Previous plan is restored on failure.
            arguments
                obj
                Args.Target = 1             % HCS: target name or index
                Args.TargetList = []        % LCS: indices, empty = all targets
            end

            obj.requirePlan();
            obj.requireEditable();

            Planner = obj.Planner;
            SavedPlan = Planner.Plan;
            SavedStart = Planner.StartTime;
            SavedEnd = Planner.EndTime;

            try
                switch Planner.Type
                    case 'HCS'
                        Index = obj.targetIndex(Args.Target);
                        Planner.buildHCS('HCS_UniqTarg', Index);
                    case 'LCS'
                        obj.selectLcsStartDate();
                        Planner.Plan = SavedPlan([], :);
                        Planner.buildLCS1('TargetList', Args.TargetList);
                    otherwise
                        error('PlannerCli:UnsupportedType', 'Cannot build plan of type "%s"', Planner.Type);
                end
                if height(Planner.Plan) == 0
                    error('PlannerCli:BuildFailed', 'Build produced an empty plan');
                end
            catch ME
                Planner.Plan = SavedPlan;
                Planner.StartTime = SavedStart;
                Planner.EndTime = SavedEnd;
                rethrow(ME);
            end

            obj.PlanData.setStatus('BuildStatus', 'OK');
            obj.PlanData.addHistory(sprintf('Build%s Ok', Planner.Type));
            obj.syncPlanData();
            obj.msglog('%s', sprintf('build: %d plan rows, %s - %s', height(Planner.Plan), ...
                char(Planner.StartTime), char(Planner.EndTime)));
        end

        % =================================================================
        %                             Local file
        % =================================================================

        function saveToFile(obj, FileName)
            % Save the plan as variable 'PlanData', the format the GUI loads
            arguments
                obj
                FileName {mustBeTextScalar}
            end

            obj.requirePlan();
            obj.syncPlanData();

            % Do not write the API clients (and their API key) into the file,
            % the loader attaches new ones
            Mclient = obj.Planner.Mclient;
            obj.Planner.Mclient = [];
            Restore = onCleanup(@() obj.attachClient(Mclient));

            PlanData = obj.PlanData; %#ok<PROPLC>
            save(char(FileName), 'PlanData');
            obj.msglog('%s', sprintf('saveToFile: %s', char(FileName)));
        end


        function loadFromFile(obj, FileName)
            % Load a plan saved by saveToFile() or by the GUI
            arguments
                obj
                FileName {mustBeTextScalar}
            end

            FileName = char(FileName);
            if ~isfile(FileName)
                error('PlannerCli:FileNotFound', 'File not found: %s', FileName);
            end

            Data = load(FileName);
            if ~isfield(Data, 'PlanData') || isempty(Data.PlanData.planner)
                error('PlannerCli:BadFile', 'No PlanData with a planner in %s', FileName);
            end

            Planner = Data.PlanData.planner;
            if isempty(Planner.Vis)
                Planner.restoreAfterLoad('BaseDataDir', obj.BaseDataDir);
            else
                Planner.BaseDataDir = obj.BaseDataDir;
            end

            obj.PlanData = Data.PlanData;
            obj.Planner = Planner;
            obj.attachClient();
            obj.useLoginName();
            obj.msglog('%s', sprintf('loadFromFile: %s', FileName));
        end

        function exportPlan(obj, FileName, Args)
            % Write the built plan as a JSON file that MCS imports (no login needed)
            arguments
                obj
                FileName {mustBeTextScalar}
                Args.IncludeMatlabMat (1,1) logical = true      % planner object, to reopen in MATLAB
            end

            obj.requirePlan();
            if height(obj.Planner.Plan) == 0
                error('PlannerCli:NotBuilt', 'The plan is empty, call build() first');
            end
            obj.syncPlanData();
            ultrasat.planner.cli.writePlanExport(obj.PlanData, obj.Planner, FileName, Args.IncludeMatlabMat);
            obj.msglog('%s', sprintf('exportPlan: %s', char(FileName)));
        end

        % =================================================================
        %                               Server
        % =================================================================

        function login(obj, UserName, Password, Namespace)
            % Login to the server. Missing values come from environment variables:
            % ULTRASAT_PLANNER_USER, ULTRASAT_PLANNER_PASSWORD, ULTRASAT_PLANNER_NAMESPACE
            if nargin < 2 || isempty(UserName), UserName = getenv('ULTRASAT_PLANNER_USER'); end
            if nargin < 3 || isempty(Password), Password = getenv('ULTRASAT_PLANNER_PASSWORD'); end
            if nargin < 4 || isempty(Namespace), Namespace = getenv('ULTRASAT_PLANNER_NAMESPACE'); end

            if isempty(UserName) || isempty(Password) || isempty(Namespace)
                error('PlannerCli:MissingCredentials', ...
                    'User name, password and namespace are required (arguments or ULTRASAT_PLANNER_* variables)');
            end

            % Accept 'sim01' or 'sim01:Simulator #1'
            Namespace = strtrim(extractBefore([char(Namespace) ':'], ':'));

            factory = ultrasat.api.clients.ClientFactory();
            obj.UserClient = ultrasat.api.clients.UserManagerClient(factory.getServiceBaseUrl('user_manager'));
            Response = obj.UserClient.login(char(UserName), char(Password), Namespace);
            if ~isfield(Response, 'ok') || ~Response.ok
                error('PlannerCli:LoginFailed', 'Login failed: %s', obj.responseText(Response));
            end

            PlansClient = ultrasat.api.clients.PlansManagerClient(factory.getServiceBaseUrl('plans_manager'));
            ScheduleClient = ultrasat.api.clients.ScheduleManagerClient(factory.getServiceBaseUrl('schedule_manager'));
            ValidatorClient = ultrasat.api.clients.ValidatorManagerClient(factory.getServiceBaseUrl('validator_manager'));
            PlansClient.Namespace = Namespace;
            ScheduleClient.Namespace = Namespace;
            ultrasat.api.utils.PathUtils.NamespaceId(Namespace);

            obj.UserName = char(UserName);
            obj.Namespace = Namespace;
            obj.Mclient = ultrasat.api.clients.UplannerClient(PlansClient, ScheduleClient, ValidatorClient);
            obj.attachClient();
            obj.useLoginName();
            obj.msglog('%s', sprintf('login: %s, namespace %s', obj.UserName, obj.Namespace));
        end


        function logout(obj)
            % Logout and drop the server clients
            if isempty(obj.Mclient)
                return;
            end
            obj.UserClient.logout(obj.UserName);
            obj.Mclient = [];
            obj.Namespace = '';
            if ~isempty(obj.Planner)
                obj.Planner.Mclient = [];
            end
        end


        function Pk = savePlan(obj)
            % Save the plan and the planner object to the database, return its pk
            obj.requireLogin();
            obj.requirePlan();

            obj.PlanData.updated_time = ultrasat.api.utils.DateTimeUtils.nowUtc();
            obj.syncPlanData();

            PlansClient = obj.Mclient.PlansClient;
            Response = PlansClient.savePlan(obj.PlanData.toStruct());
            if ~Response.ok || isempty(Response.data)
                error('PlannerCli:SaveFailed', 'save-plan failed: %s', obj.responseText(Response));
            end

            % The server returns the pk (new on insert, same on update)
            Pk = Response.data;
            obj.PlanData.pk = Pk;
            obj.Planner.Pk = Pk;

            PlannerCopy = obj.Planner.clone();
            PlannerCopy.prepareForSave();
            Base64 = ultrasat.api.utils.MatBase64Utils.matToBase64(PlannerCopy, 'planner');
            Response = PlansClient.saveMatlabMat(Pk, Base64);
            if ~Response.ok
                error('PlannerCli:SaveFailed', 'Plan pk=%d saved, but save-matlab-mat failed: %s', ...
                    Pk, obj.responseText(Response));
            end
            obj.msglog('%s', sprintf('savePlan: pk=%d', Pk));
        end


        function submit(obj, Args)
            % Save and submit the plan. A submitted plan cannot be modified.
            arguments
                obj
                Args.AllowUnvalidated (1,1) logical = false
            end

            obj.requireLogin();
            obj.requirePlan();
            obj.requireEditable();
            if height(obj.Planner.Plan) == 0
                error('PlannerCli:NotBuilt', 'The plan is empty, call build() first');
            end
            if ~obj.Planner.Validated && ~Args.AllowUnvalidated
                error('PlannerCli:NotValidated', ...
                    'The plan is not validated. Use submit(''AllowUnvalidated'', true) to submit anyway');
            end

            obj.PlanData.addHistory('submit');
            obj.savePlan();
            obj.attachClient();
            obj.Planner.submit();
            obj.PlanData.setStatus('SubmitStatus', 'OK');
            obj.msglog('%s', sprintf('submit: pk=%d submitted', obj.Planner.Pk));
        end

    end

    % =====================================================================
    %                           PRIVATE METHODS
    % =====================================================================

    methods (Access = private)

        function loadDefaultTargets(obj, Planner, BaseName)
            % Load unique targets from BaseDataDir or +planner/data (as the New Plan helper)
            FileName = fullfile(obj.BaseDataDir, BaseName);
            if ~isfile(FileName)
                CliDir = fileparts(mfilename('fullpath'));
                FileName = fullfile(CliDir, '..', 'data', BaseName);
            end

            Grid = readtable(FileName);
            if strcmp(Planner.Type, 'HCS')
                Names = Grid.Name;
            else
                Names = num2cell(Grid.Field);
            end
            Planner.addUniqTargets(Grid.RA, Grid.Dec, 'Name', Names);
        end


        function Index = targetIndex(obj, Target)
            % Resolve a target name or index in UniqTarg
            if isnumeric(Target)
                Index = Target;
                if ~isscalar(Index) || ~ismember(Index, 1:height(obj.Planner.UniqTarg))
                    error('PlannerCli:UnknownTarget', 'Target index must be 1..%d', height(obj.Planner.UniqTarg));
                end
                return;
            end

            Index = find(string(obj.Planner.UniqTarg.Name) == string(Target), 1);
            if isempty(Index)
                error('PlannerCli:UnknownTarget', 'Unknown target "%s", see listTargets()', char(Target));
            end
        end


        function selectLcsStartDate(obj)
            % Keep the start date if LCS is feasible, else move to the nearest feasible date.
            % uplanner.buildLCS1 schedules from the day AFTER StartTime, so that day is checked.
            Planner = obj.Planner;
            Requested = dateshift(Planner.StartTime, 'start', 'day');
            ScheduleDate = Requested + days(1);

            Plans = ultrasat.planner.LcsHelper_v4_findPlans(ScheduleDate, 1, 'MaxRadius', 0, 'Verbose', false);
            if height(Plans) > 0 && any(Plans.status == "FEASIBLE" & Plans.offset_days == 0)
                return;
            end

            obj.msglog('LCS is not feasible on the requested date, searching nearby dates...');
            Plans = ultrasat.planner.LcsHelper_v4_findPlans(ScheduleDate, 1, 'Verbose', false);
            Plans = Plans(Plans.status == "FEASIBLE", :);
            if height(Plans) == 0
                error('PlannerCli:NoLcsDate', 'No feasible LCS start date near %s', char(Requested));
            end

            % Nearest date, the later one on a tie
            Plans = sortrows(Plans, 'offset_days', 'descend');
            [~, Row] = min(abs(Plans.offset_days));

            Duration = Planner.EndTime - Planner.StartTime;
            NewDate = datetime(Plans.plan_start_date(Row)) - days(1);
            Planner.StartTime = NewDate + Planner.DailyWindowStartTime;
            Planner.EndTime = Planner.StartTime + Duration;
            obj.msglog('%s', sprintf('LCS start date changed from %s to %s', ...
                char(Requested, 'yyyy-MM-dd'), char(NewDate, 'yyyy-MM-dd')));
        end


        function syncPlanData(obj)
            % Copy planner fields (and targets, when built) into PlanData
            if height(obj.Planner.Plan) > 0
                ultrasat.api.utils.PlanDataUtils.syncFromPlanner(obj.PlanData, obj.Planner);
            else
                obj.PlanData.plan_type = obj.Planner.Type;
                obj.PlanData.ast_planner = obj.Planner.AstPlanner;
                obj.PlanData.title = obj.Planner.Title;
                obj.PlanData.start_time = obj.Planner.StartTime;
                obj.PlanData.end_time = obj.Planner.EndTime;
                obj.PlanData.status = obj.Planner.Status;
            end
        end


        function attachClient(obj, Mclient)
            % Set Planner.Mclient (the session client by default) and its PlanData
            if isempty(obj.Planner)
                return;
            end
            if nargin < 2
                Mclient = obj.Mclient;
            end
            if ~isempty(Mclient)
                Mclient.PlanData = obj.PlanData;
            end
            obj.Planner.Mclient = Mclient;
        end


        function useLoginName(obj)
            % After login, the plan belongs to the logged-in user (as the GUI offers on load)
            if isempty(obj.Mclient) || isempty(obj.Planner) || strcmp(obj.Planner.AstPlanner, obj.UserName)
                return;
            end
            obj.msglog('%s', sprintf('AstPlanner changed from "%s" to "%s"', obj.Planner.AstPlanner, obj.UserName));
            obj.Planner.AstPlanner = obj.UserName;
            obj.PlanData.ast_planner = obj.UserName;
        end


        function requirePlan(obj)
            if isempty(obj.Planner)
                error('PlannerCli:NoPlan', 'No current plan, call newPlan() or loadFromFile()');
            end
        end


        function requireEditable(obj)
            if ~obj.Planner.isEditable()
                error('PlannerCli:ReadOnly', 'The plan is read-only (status "%s")', obj.Planner.Status);
            end
        end


        function requireLogin(obj)
            if isempty(obj.Mclient)
                error('PlannerCli:NotLoggedIn', 'Call login() first');
            end
        end


        function Text = responseText(~, Response)
            % Message of an API response, if any
            Text = 'no message';
            if isstruct(Response) && isfield(Response, 'message') && ~isempty(Response.message)
                Text = char(string(Response.message));
            end
        end

    end

end
