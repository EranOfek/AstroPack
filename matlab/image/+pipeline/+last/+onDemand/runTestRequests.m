function Result = runTestRequests(Args)
    % Run on-demand test requests through forcedPhotOnDemand / coaddOnDemand and report each outcome
    %   Reads each request file (request.json format), sends it to
    %   pipeline.last.phot.forcedPhotOnDemand (action 'forced_photometry')
    %   or pipeline.last.coadd.coaddOnDemand (any other action), and
    %   reports the outcome: done or the error, the run time, and the
    %   status and counts of the job summary. The output_dir of each
    %   request is replaced by <OutputRoot>/<request file name>.
    %   The expected outcomes are in test_requests/README.md.
    %   Needs the LAST database and the image archive.
    % Input  : * ...,key,val,...
    %            'Folder' - Folder of the request files (*.json).
    %                   Default is the test_requests folder of this package.
    %            'Names' - Names of the requests to run (file names
    %                   without .json). Default is all the files, in
    %                   name order.
    %            'OutputRoot' - Root folder of the outputs.
    %                   Default is fullfile(tempdir, 'ondemand_tests').
    %            'DB' - A client of the LAST database, passed to the jobs.
    %                   Default is [] (each job opens its own).
    % Output : - A table with a line per request:
    %            name - The request file name without .json.
    %            action - The action of the request.
    %            outcome - "done" or "ERROR <identifier>: <message>".
    %            wall_s, cpu_s - Run time and CPU time [s].
    %            status - Status of the job summary ("" if none).
    %            summary - The job summary as JSON text ("" if none).
    % Author : Dana Kovaleva (Dec 2026)
    % Example: R = pipeline.last.onDemand.runTestRequests('Names',["fp01_fast_25_images","err02_jd_and_image_ids"]);

    arguments
        Args.Folder string     = fullfile(fileparts(mfilename('fullpath')), 'test_requests');
        Args.Names string      = strings(0,1);
        Args.OutputRoot string = fullfile(tempdir, 'ondemand_tests');
        Args.DB                = [];
    end

    % the requests to run
    Names = Args.Names(:);
    if isempty(Names)
        Files = dir(fullfile(Args.Folder, '*.json'));
        Names = sort(erase(string({Files.name}).', ".json"));
    end

    % one line per request
    N = numel(Names);
    Result = table(Names, strings(N,1), strings(N,1), nan(N,1), nan(N,1), strings(N,1), strings(N,1), ...
        'VariableNames', {'name','action','outcome','wall_s','cpu_s','status','summary'});
    for I = 1:1:N
        % the request, with its output in the output root
        Req = jsondecode(fileread(fullfile(Args.Folder, Names(I) + ".json")));
        Req.output_dir = char(fullfile(Args.OutputRoot, Names(I)));
        Result.action(I) = string(Req.action);

        % the job, timed; an error is a result, not a stop
        T0 = tic;
        Cpu0 = cputime;
        try
            if strcmp(Req.action, 'forced_photometry')
                pipeline.last.phot.forcedPhotOnDemand(Req, 'DB',Args.DB);
            else
                pipeline.last.coadd.coaddOnDemand(Req, 'DB',Args.DB);
            end
            Result.outcome(I) = "done";
        catch ME
            Result.outcome(I) = "ERROR " + ME.identifier + ": " + ME.message;
        end
        Result.wall_s(I) = toc(T0);
        Result.cpu_s(I)  = cputime - Cpu0;

        % the summary the job wrote, if any (malformed requests write none)
        if isfield(Req, 'job_id')
            SumFile = fullfile(Req.output_dir, string(Req.job_id) + ".json");
            if isfile(SumFile)
                Result.summary(I) = string(fileread(SumFile));
                Result.status(I)  = string(jsondecode(Result.summary(I)).status);
            end
        end
        fprintf('%-34s %-15s %7.1f s  %s\n', Names(I), Result.status(I), Result.wall_s(I), Result.outcome(I));
    end
end
