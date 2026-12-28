function Files = writeOnDemandCoadd(Coadd, Products, OutputDir, JobId, Format)
    % Write the image and catalog files of an on-demand coadd, named by the job ID
    %   Product 'image': <JobId>_Image.fits (with the header),
    %   <JobId>_Mask.fits and <JobId>_PSF.fits. Product 'catalog':
    %   <JobId>_Cat.<Format>, a table of the catalog columns. Other
    %   products are ignored here. The directory is created if it does not
    %   exist; existing files are replaced.
    % Input  : - An AstroImage of the coadd (one element).
    %          - The products to write: a string array with 'image'
    %            and/or 'catalog'.
    %          - The output directory.
    %          - The job ID.
    %          - The format of the catalog: 'parquet' | 'csv'.
    % Output : - The files written (column string array).
    % Author : Dana Kovaleva (Dec 2026)
    % Example: F = pipeline.last.coadd.writeOnDemandCoadd(Coadd, ["image","catalog"], "/tmp/od", JobId, "parquet");

    arguments
        Coadd(1,1) AstroImage
        Products string
        OutputDir string
        JobId string
        Format string
    end

    if ~isfolder(OutputDir)
        mkdir(OutputDir);
    end
    Files = strings(0,1);

    % the image, its mask and PSF in FITS; the header with the image and the PSF
    if ismember("image", Products)
        for Prod = ["Image","Mask","PSF"]
            File = fullfile(OutputDir, JobId + "_" + Prod + ".fits");
            Coadd.write1(char(File), char(Prod), 'WriteHeader',Prod~="Mask", 'OverWrite',true);
            Files(end+1,1) = File; %#ok<AGROW>
        end
    end

    % the catalog as a table
    if ismember("catalog", Products)
        Files(end+1,1) = pipeline.last.onDemand.writeTable(Coadd.CatData.toTable, OutputDir, JobId + "_Cat", Format);
    end
end
