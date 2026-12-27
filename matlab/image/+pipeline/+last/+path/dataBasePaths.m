function BasePath = dataBasePaths()
    % Base paths of the LAST processed data, in the order in which they are searched
    %   The visit folders (ProjName/yyyy/mm/dd/proc/<subdir>) are spread
    %   over several disks. euclid's /bigdata is mounted at a different
    %   path on archimedes (/mnt/euclid) than on other computers (/euclid),
    %   so both are listed; paths that do not exist are skipped by
    %   pipeline.last.queryDB.table2path.
    % Input  : null
    % Output : - A string array of base paths.
    % Author : Dana Kovaleva (Dec 2026)
    % Example: BasePath = pipeline.last.path.dataBasePaths;

    BasePath = ["/bigdata3/projects/last/data", "/bigdata2/projects/last/data", "/bigdata/projects/last/data", ...
                "/mnt/euclid/last/data", "/euclid/last/data"];
end
