function File = writeTable(T, OutputDir, Name, Format)
    % Write a table of an on-demand job to a Parquet or CSV file named by the job
    %   The directory is created if it does not exist; an existing file
    %   of the same name is replaced.
    % Input  : - A MATLAB table.
    %          - The output directory.
    %          - The file name without the extension, e.g. the job ID,
    %            or '<job ID>_Cat'.
    %          - The format: 'parquet' | 'csv'.
    % Output : - The full name of the file written (string).
    % Author : Dana Kovaleva (Dec 2026)
    % Example: F = pipeline.last.onDemand.writeTable(table((1:3).'), tempdir, "123e4567-e89b-12d3-a456-426614174000", "parquet");

    arguments
        T table
        OutputDir string
        Name string
        Format string {mustBeMember(Format, ["parquet","csv"])}
    end

    % the directory of the job
    if ~isfolder(OutputDir)
        mkdir(OutputDir);
    end
    File = fullfile(OutputDir, Name + "." + Format);

    % write in the format
    switch Format
        case "parquet"
            parquetwrite(File, T);
        case "csv"
            writetable(T, File);
    end
end
