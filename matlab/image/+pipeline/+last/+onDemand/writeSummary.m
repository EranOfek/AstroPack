function File = writeSummary(Summary, OutputDir, JobId)
    % Write the summary of an on-demand job to <JobId>.json
    %   The summary tells the caller what was done: counts, failures,
    %   warnings and the files written. NaN and Inf are written as null.
    %   The directory is created if it does not exist; an existing file is
    %   replaced.
    % Input  : - A structure (see jsonencode for the allowed contents).
    %          - The output directory.
    %          - The job ID: the file name without the extension.
    % Output : - The full name of the file written (string).
    % Author : Dana Kovaleva (Dec 2026)
    % Example: F = pipeline.last.onDemand.writeSummary(struct('status','ok'), tempdir, "123e4567-e89b-12d3-a456-426614174000");

    arguments
        Summary struct
        OutputDir string
        JobId string
    end

    % the directory of the job
    if ~isfolder(OutputDir)
        mkdir(OutputDir);
    end
    File = fullfile(OutputDir, JobId + ".json");

    % the JSON text, written as UTF-8
    Fid = fopen(File, 'w', 'n', 'UTF-8');
    if Fid<0
        error('pipeline:last:onDemand:writeSummary:open', 'Can not write %s', File);
    end
    Cleanup = onCleanup(@() fclose(Fid));
    fwrite(Fid, jsonencode(Summary), 'char');
end
