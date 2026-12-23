% MatchedSources class - A container for matrices of matched sources
% Properties:
%   Data  - A structure, in which each field is a matrix of identical sizes
%           containing Nepoch X Nsrc measurments of some property.
%   SrcData - A structure, in which each field is a vector of properties
%           per source (e.g., mean mag).
%   JD     - A vector of times per epoch. If not set by user default is a
%            vector of 1..Nepoch.
%   Fields - A cell array of field names (Dependent)
%   Nsrc   - Number of sources in each matrix.
%   Nepoch - Number of epochs in each matrix.
%   DimEpoch - Dim of epoch (constant) = 1
%   DimSrc   - Dim of sources (constant) = 2
% Methods:
%   read (static) - Read a mat/hdf5 into MatchedSources
%   write1 - Write a MatchedSources into mat/hdf5 file.
%   addMatrix - Add matrix/struct/matched AstroTable into the MatchedSources Data.
%   getMatrix - Get matrix using field name.
%   summary   - Summary of a specific field matrix in MatchedSources.
%   plotRMS   - plot rms of mag vs. mag
%
% Examples:
%   % prepare list of files to upload
%   L = MatchedSources.rdirMatchedSourcesSearch('CropID',10);      
%   Upload all files to a MatchedSources object
%   MS = MatchedSources.readList(L);    
%   % Merge all MatchedSources elkement into a single element object
%   MSU=mergeByCoo(MS,MS(1));
%   % Add GAIA mag and colors
%   MSU.addExtMagColor;
%
%   % To see the rms vs mag prior to calibration
%   MSU.plotRMS
%
%   R = lcUtil.zp_meddiff(MSU,'MagField','MAG_PSF','MagErrField','MAGERR_PSF');
%   MSU.applyZP(R.FitZP);
%   MSU.plotRMS
%
%   MSG = MSU.copy;
%   [GoodObs, GoodStar] = MSU.selectGoodPhotCalibStars;
%   MSGs = MSG.selectBySrcIndex(GoodStar);
%
%   R=lsqRelPhot(MSG, 'Flag',GoodFlag);
%   %R=lsqRelPhot(MSG, 'Flag',GoodFlag, 'StarProp',{nanmedian(MSG.Data.X1)', nanmedian(MSG.Data.Y1)', MSG.SrcData.ExtColor(:)}, 'Method','cgs');
%   R=lsqRelPhot(MSG, 'Flag',GoodFlag, 'StarProp',{MSG.SrcData.ExtColor(:)}, 'Method','cgs');
%   MSG.applyZP(R.FitZP);
%   MSG.plotRMS
%
%
% #functions (autogen)
% addMatrix - Add matrix/struct/matched AstroTable into the MatchedSources Data Obj = addMatrix(Obj, Matrix, FieldName)
% deleteMatrix - remove matrix and field name from an MatchedSources object
% designMatrix - Generate a general purpose design matrix from an MatchedSources object Description: Construct a design matrix of the form: H = [FunCell{1}(Col1), FunCell{2}(Col2), ...] where the FunCell are user provided functionals, and Col are the MatchedSources matrix of a
% designMatrixCalib - Generate the design matrix for relative photometric calibration Reference: Ofek+2011
% get.Fields - getter for Fields
% get.JD - getter for JD (return 1..Nepoch) if doesnt exist
% get.Nepoch - getter for Nepoch
% get.Nsrc - getter for Nsrc
% getFieldNameDic - Get field name in MatchedSources Data properties that first appear in a dictionary (cell array).
% getLC_ind - get the LC [JD, Mag] of a source by its index (column number)
% getLonLat - Get data matrices containing the RA/Dec fields.
% getMatrix - Get matrix using field name
% notNanEpochs - Return a vector of logicals indicating epochs which do have any NaNs in their data.
% notNanSources - Return a vector of logicals indicating soueces which do have any NaNs in theor data.
% plotRMS - plot rms of a propery (field) vs. its mean.
% read - read mat file or HDF5 file containing MatchedSources
% statSummary - Calculate statistical summary properties of a data property in a MatchedSources object.
% summary - Summary of a specific field matrix in MatchedSources
% write - Write a MatchedSources object to HDF5 or mat file
% #/functions (autogen)
%

classdef MatchedSources < Component
    properties
        Data(1,1) struct  % each field [Nepoch, Nsrc]
        Units(1,1) struct % each field [Units]
        JD                % time per epoch
        SrcData(1,1) struct   % Data for sources (e.g., mean RA)
        FileName          % optional file name
        % Flux->magnitude convention of the MAG_* fields in Data:
        % 'lup' - convert.luptitude (asinh magnitude), 'mag' - convert.magnitude
        % (NaN for non-positive flux), '' - unknown/not stamped.
        % Written to (and restored from) the HDF5 root attribute 'MagType',
        % so a saved product records which convention its magnitudes use.
        MagType char {mustBeMember(MagType, {'','lup','mag'})} = ''
    end
    
    properties (Dependent)
        Fields cell
    end
    properties (Dependent)
        Nsrc(1,1)
        Nepoch(1,1)
    end
    
    properties (Constant)
        DimEpoch = 1;
        DimSrc   = 2;
        
        DefNamesX cell                   = {'X','X_IMAGE','XWIN_IMAGE','X1','X_PEAK','XPEAK'};
        DefNamesY cell                   = {'Y','Y_IMAGE','YWIN_IMAGE','Y1','Y_PEAK','YPEAK'};
        DefNamesRA cell                  = {'RA','ALPHA','ALPHAWIN_J2000','ALPHA_J2000','RA_J2000','RAJ2000','RightAsc'};
        DefNamesDec cell                 = {'Dec','DEC','DELTA','DELTAWIN_J2000','DELTA_J2000','DEC_J2000','DEJ2000','Declination'};
        DefNamesErrRA cell               = {'RAERR','RA_ERR','ALPHAERR','ALPHA_ERR'};
        DefNamesErrDec cell              = {'DecErr','DECERR','DEC_ERR','DELTAERR','DELTA_ERR'};
        DefNamesMag cell                 = {'Mag','PSF_MAG','MAG_PSF','Mag_BP','Mag_G','Mag_RP','MAG_CONV_2'};
    end
   
    methods % constructor
        
    end
    
    methods % setters/getters
        function Result = get.JD(Obj)
            % getter for JD (return 1..Nepoch) if doesnt exist
            if isempty(Obj.JD)
                Result = (1:1:Obj.Nepoch).';
            else
                Result = Obj.JD;
            end
            Obj.JD = Result;
            
        end
        
        function Result = get.Nsrc(Obj)
            % getter for Nsrc
            FN = fieldnames(Obj.Data);
            if isempty(FN)
                Result = [];
            else
                Result = size(Obj.Data.(FN{1}), Obj.DimSrc);
            end
        end
        
        function Result = get.Nepoch(Obj)
            % getter for Nepoch
            FN = fieldnames(Obj.Data);
            if isempty(FN)
                Result = [];
            else
                Result = size(Obj.Data.(FN{1}), Obj.DimEpoch);
            end
        end
        
        function Result = get.Fields(Obj)
            % getter for Fields
            Result = fieldnames(Obj.Data);
        end
    end
    
    methods (Static) % static read
        function Obj = read(FileNameList, Args)
            % read mat file or HDF5 file containing MatchedSources
            %   Each dataset in the hdf5 file will be read into a matrix
            %   with the same name in the Data property.
            % Input  : - A file name.
            %          * ...,key,val,...
            %            'Fields' - A field, or cell array of fields to
            %                   read from an HDF5 file. In the case of a
            %                   mat file, all fields are read.
            %            'FileType' - One of the following:
            %                   ['auto'] - will attempt to identify file type
            %                           by its extension.
            %                   'hdf5' - An HDF5 file, in which the
            %                           datasets are the field names.
            %                   'mat' - A mat file containing a structure
            %                           or an MatchedSources object.
            % Output : - A MatchedSources object.
            % Author : Eran Ofek (Jun 2021)
            % Example: MS = MatchedSources;
            %          MS.addMatrix({rand(100,200),rand(100,200)},{'FLUX','MAG'})
            %          MS.write1('try.hdf5')
            %          clear MS;
            %          MS = MatchedSources.read('try.hdf5');
            %          MS1 = MatchedSources.read('try.hdf5','Fields','FLUX');
            %          delete('try.hdf5');
            
            arguments
                FileNameList
                Args.Fields                  = [];  % read all fields
                Args.FileType char           = 'auto';  % 'hdf5' | 'mat' | 'auto'
            end
           
            if ischar(FileNameList)
                FileNameList = string(FileNameList);
            end

            Nf = numel(FileNameList);
            for If=1:1:Nf
                FileName = FileNameList{If};


                switch lower(Args.FileType)
                    case 'auto'
                        [~,~, Ext] = fileparts(FileName);
                        Args.FileType = Ext(2:end);
                end
                
                switch lower(Args.FileType)
                    case {'hdf5','h5','hd5'}
                        if isempty(Args.Fields)
                            % read all fields
                            Info  = h5info(FileName);
                            Ndata = numel(Info.Datasets);
                            for Idata=1:1:Ndata
                                DS   = sprintf('/%s',Info.Datasets(Idata).Name);
                                Data = h5read(FileName, DS);
                                Struct.(Info.Datasets(Idata).Name) = Data;
                            end
                            Struct.JD = h5read(FileName, '/JD');
                        else
                            if ischar(Args.Fields)
                                Args.Fields = {Args.Fields};
                            end
                            Ndata = numel(Args.Fields);
                            for Idata=1:1:Ndata
                                Data = h5read(FileName, sprintf('/%s',Args.Fields{Idata}));
                                Struct.(Args.Fields{Idata}) = Data;
                            end
                        end
                            
                    case {'mat'}
                        % read mat file
                        % assume contains a structure
                        Struct = io.files.load2(FileName);
                        if isa(Struct, 'MatchedSources')
                            Struct = Struct.Data;
                        end
                    otherwise
                        error('Unknown FileType');
                end
                Obj(If) = MatchedSources;
                % treat special fields
                if isfield(Struct, 'JD')
                    Obj(If).JD = Struct.JD;
                    Struct = rmfield(Struct, 'JD');
                end
                Obj(If).addMatrix(Struct);
                
                Obj(If).FileName = FileName;

                % restore the flux->magnitude convention stamp, if present
                switch lower(Args.FileType)
                    case {'hdf5','h5','hd5'}
                        try
                            Obj(If).MagType = h5readatt(FileName, '/', 'MagType');
                        catch
                            % no stamp (e.g. a product written before the
                            % attribute was introduced) - leave it empty
                        end
                end
            end
        end
        
        function Result = read_rdir(FileTemplate, Args)
            % OBSOLETE - Read all MatchedSources files in a dir tree into a MatchedSources object.
            %   By default will read all Level=MergedMat files, recursivley
            %   from a tree of directories, into a MatchedSources object.
            %   If OrderPart argument is provided than will attempt to
            %   order the files into a matrix in which rows are for
            %   different epochs, and columns for different property like
            %   CropID index.
            % Input  : - A file template name to attempt reading.
            %            Default is '*_sci_merged_MergedMat_*.hdf5'.
            %          * ...,key,val,...
            %            'readArgs' - A cell array of additional arguments
            %                   to pass to the MatchedSources.read static function.
            %            'OrderPart' - If provided, will try to order the
            %                   objects by (Epoch,CropID).
            %                   Default is [].
            %                   For more info about CropID see ImagePath
            %                   class.
            % Output : - A MatchedSources object.
            % Author : Eran Ofek (Jul 2022)
            % Example: mm=MatchedSources.read_rdir;
            
            arguments
                FileTemplate         = '*_sci_merged_MergedMat_*.hdf5';   
                
                Args.readArgs cell   = {};
                Args.OrderPart       = []; %'CropID';   % [] - do not order
            end
            
            List = io.files.rdir(FileTemplate);
            List = fullfile({List.folder},{List.name}).';
            %FN   = FileNames(List);
            %FN.FormatVersion = '%03d';
            %List = FN.genFile;
            
            Nlist = numel(List);   
   
            % read all files regardless of order
            if Nlist==0
                Result = [];
            else
                for Ilist=1:1:Nlist
                    %File          = fullfile(List(Ilist).folder, List(Ilist).name);
                    Result(Ilist) = MatchedSources.read(List{Ilist}, Args.readArgs{:});
                end

                if ~isempty(Args.OrderPart)
                    IP     = ImagePath.parseFileName({Result.FileName});
                    Part   = str2double({IP.(Args.OrderPart)});
                    Npart  = max(Part);
                    Nepoch = Nlist./Npart;
                    
                    ResultO = MatchedSources;
                    for Ipart=1:1:Npart
                        if any([Part==Ipart])
                            ResultO(1:Nepoch,Ipart) = Result([Part==Ipart].');
                            VecMeanJD = zeros(Nepoch,1);
                            for Iep=1:1:Nepoch
                                VecMeanJD(Iep) = mean(ResultO(Iep,Ipart).JD);
                            end
                            [~,SI] = sort(VecMeanJD);
                            ResultO(:,Ipart) = ResultO(SI,Ipart);
                        end
                    end
                    
                    Result = ResultO;
                    
                end
            end
            
            
            
            
%     Nsub = 24;
%     State = false(Nlist./Nsub, Nsub);
%     for Ilist=1:1:Nlist
%         FileName = fullfile(List(Ilist).folder, List(Ilist).name);
%         FileMergedMat = strrep(FileName, '_sci_merged_Cat_001.fits', '_sci_merged_MergedMat_001.hdf5');
%         IP=ImagePath.parseFileName(FileMergedMat);
%         CropID = str2double(IP.CropID);        
%         
%         FC = sum(State(:,CropID));
%         Counter = sum(State(:,CropID)) + 1;
%         
%         State(Counter, CropID) = true;
%         
%         
%         MS(Counter, CropID) = MatchedSources.read(FileMergedMat);
%         
            
        end
        
        function Result = rdirMatchedSourcesSearch(Args)
            % Recursive search for MergedMat files and return file names.
            %   The output is a structure array in which each element
            %   contains the file name per CropID.
            % Input  : * ...,key,val,...
            %            'FileTemplate' - File name template to search
            %                   Default is '*merged_MergedMat_1.hdf5'.
            %            'Path' - Path in which to start the recursive
            %                   search. Default is pwd.
            %            'MinJD' - Min JD. Default is -Inf.
            %            'MaxJD' - Max JD. Default is Inf.
            %            'CropID' - List of CropID files.
            %                   If empty, then will retrieve all.
            %            'Product' - Requested Product.
            %                   Default is 'MergedMat'.
            % Output : - A structure array with field
            %            .FullName containing
            %               a cell array of full file names (including path).
            %               The structure is an array in which each element
            %               corresponds to a different CropID.
            %            .Folder - A cell array of folders.
            %            .CropID - The CropID index is stored in the .CropID field.
            % Author : Eran Ofek (Nov 2023)
            % Example: Result = MatchedSources.rdirMatchedSourcesSearch()
            %          Result = MatchedSources.rdirMatchedSourcesSearch('CropID',[])


            arguments
                Args.FileTemplate       = '*merged_MergedMat_1.hdf5';
                Args.Path               = pwd;
                Args.MinJD              = -Inf;
                Args.MaxJD              = Inf;
                Args.CropID             = [];  % can be a vector, empty - will do for each CropID
                Args.Product            = 'MergedMat';
            end

            PWD = pwd;
            cd(Args.Path);
            List = io.files.rdir(Args.FileTemplate);
            FN   = FileNames.generateFromFileName({List.name},'FullPathFromFileName',true);
            JD   = FN.julday;
            % search by user specified criteria
            Flag = JD(:)>Args.MinJD & JD(:)<Args.MaxJD & strcmp(FN.Product(:), Args.Product);
            if isempty(Args.CropID)
                Args.CropID = sort(unique(FN.CropID));
            end
            Ncrop = numel(Args.CropID);
            Result = struct('FileName',cell(Ncrop,1), 'Folder',cell(Ncrop,1), 'CropID',cell(Ncrop,1));
            for Icrop=1:1:Ncrop
                FlagC = Flag & FN.CropID(:)==Args.CropID(Icrop);

                FNC   = FN.reorderEntries(FlagC, 'CreateNewObj',true);

                Result(Icrop).FileName = FNC.genFile;
                Result(Icrop).Folder   = {List(FlagC).folder}.';
                Result(Icrop).CropID   = Args.CropID(Icrop);
            end
            
            cd(PWD);
        end
    
        function Result = readList(List, Args)
            % Read a list of MatchedSources hdf5 files into a MatchedSources object.
            % Input  : - A structure with two fields:
            %            .FullName - conatining a cell array of files.
            %            .Folder - a cell array of folders.
            %            This structure is the output of MatchedSources.rdirMatchedSourcesSearch
            %          * ...,key,val,..
            %            'FieldFullName' - The input structure field
            %                   containing the file names. Default is
            %                   'FileName'.
            %            'FieldFolder' - The input structure field contains
            %                   the cell of folders. Default is 'Folder'.
            %            'Fields' - A field, or cell array of fields to
            %                   read from an HDF5 file. In the case of a
            %                   mat file, all fields are read.
            % Output : - A MatchedSources object populated with the files.
            % Author : Eran Ofek (Nov 2023)
            % Example: L = MatchedSources.rdirMatchedSourcesSearch('CropID',[10]);
            %          MS = MatchedSources.readList(L);

            arguments
                List
                Args.FieldFileName   = 'FileName';
                Args.FieldFolder     = 'Folder';
                Args.Fields          = [];
            end

            if iscell(List)
                ListSt(1).(Args.FieldFullName) = List;
            else
                ListSt = List;
            end

            Nst = numel(ListSt);
            for Ist=1:1:Nst
                Nfile = numel(ListSt(Ist).(Args.FieldFileName));
                File = fullfile(ListSt(Ist).(Args.FieldFolder), ListSt(Ist).(Args.FieldFileName));
                for Ifile=1:1:Nfile
                    Result(Ifile) = MatchedSources.read(File{Ifile}, 'Fields',Args.Fields);
                end
            end

        end
                
        function [MergedCat, MatchedS] = createFromDBqueryTable(T, Args)
            % sort the output table of a DB query by epochs and read it into a MatchedSources object 
            % Input  : - a source table (usually, the output of a DB query)
            %          * ...,key,val,... 
            %        'IDcolumn'    - the name of the image ID column
            %        'SearchRadius'- the search radius
            %        'RadUnits'    - the search radius units
            % Output - an array of AstroCatalog (one per field/column in the input Astrocatalog). 
            %          Each AstroCatalog contains the merged catalog with all the sources and their properties
            %        - a MatchedSources object 
            % Author : A.M. Krassilchtchikov (2025 Aug) 
            % Example: Start = celestial.time.date2jd([2025, 04, 18]);
            %          Stop  = celestial.time.date2jd([2025, 05, 01]);
            %          Q = db.search.querySourcesByField(["1678"],'Mount',3,'Camera',2,'Crop',13,'JDstart',Start,'JDstop',Stop,'MaxMag',19,'DB',D);
            %          T = D.query(Q);
            %          [MCat, MS] = MatchedSources.createFromDBqueryTable(T,'SearchRadius',3); 
            %          plot(MS.Data.JD(:,200),MS.Data.MAG_APER_3(:,200),"*")            
            arguments
                T
                Args.IDcolumn     = 'ID_VISIT_IM';
                Args.SearchRadius = 3;
                Args.RadiusUnits  = 'arcsec';                
                Args.MatchedColumns = {'JD','BJD','RA','Dec','FLAGS','MAG_APER_3','MAGERR_APER_3','MAG_PSF','MAGERR_PSF',...
                                        'X1','Y1','X2','Y2','XY','SN_1','SN_2','SN_3','SN_4',...
                                        'PSF_CHI2DOF','MAG_APER_2','MAGERR_APER_2','FLUX_APER_3','BACK_IM','VAR_IM','BACK_ANNULUS',...
                                        'STD_ANNULUS','ITER','MOUNTNUM','CAMNUM','CROPID'};
                Args.ColNamesStat  = {'RA',  'Dec', 'X1',  'Y1',  'MAG_PSF','MAGERR_PSF','MAG_APER_2', 'MAG_APER_3',...
                                        'SN_1','SN_2','SN_3','SN_4','BACK_IM','VAR_IM','BACK_ANNULUS','STD_ANNULUS', 'PSF_CHI2DOF'};  % must be a subset of MatchedColums
                Args.ColNamesAll   = {'MAG_PSF','MAG_APER_3'}; 
                Args.RelPhot       = false;
            end     
            % clean the ingestion_time column:
            if ismember('ingestion_time', T.Properties.VariableNames)
                T.ingestion_time = [];
            end                       
            % convert the column names to uppercase, except for Dec:
            T.Properties.VariableNames = upper(T.Properties.VariableNames);
            T.Properties.VariableNames{'DEC'} = 'Dec';                        
            % find the unique image ids
            uniqueID = unique(T.(Args.IDcolumn));
            AC = AstroCatalog([numel(uniqueID) 1]);
            Ncol = width(T);
            % convert each epoch into an AstroCatalog 
            for Epoch = 1:numel(uniqueID)    
                T1 = T(T.(Args.IDcolumn) == uniqueID(Epoch), :);
                % convert all the values to double in order to make a catalog (this will spoil the IDs, but we do not need them any more) 
                for Icol = 1:Ncol
                    T1.(T1.Properties.VariableNames{Icol}) = double(T1.(T1.Properties.VariableNames{Icol}));
                end
                AC(Epoch) = AstroCatalog(T1);                
                AC(Epoch).sortrows('Dec');
                AC(Epoch).JD = AC(Epoch).Table.JD(1); % need to be improved?                 
            end         
            
            [MergedCat, MatchedS] = imProc.match.mergeCatalogs(AC,'Radius',Args.SearchRadius,'RelPhot',Args.RelPhot,...
                                                           'MatchedColums',Args.MatchedColumns,...
                                                           'ColNamesStat', Args.ColNamesStat,...
                                                           'ColNamesAll',  Args.ColNamesAll);     
        end
    end
    
    methods % write
        function Result = cast(Obj, Type, Args)
            % Change the type of variables in the Data field.
            % Input  : - self.
            %          - Type. Default is 'single'.
            %          * ...,key,val,...
            %            'SkipFields' - Fields to skip (not to cast).
            %                   Default is ["RA", "Dec", "FLAGS"].
            %            'CreateNewObj' - A logical indicating if to create
            %                   a new copy of the object. Default is false.
            % Output : - An updated MatchedSources object.
            % Author : Eran Ofek (Dec 2024)
            % Example: MS.cast

            arguments
                Obj
                Type              = 'single';
                Args.SkipFields   = ["RA", "Dec", "FLAGS"];
                Args.CreateNewObj logical   = false;
            end

            if Args.CreateNewObj
                Result = Obj.copy;
            else
                Result = Obj;
            end

            Nobj = numel(Obj);
            for Iobj=1:1:Nobj
                % for all fields in Data
                Nfield = numel(Result.Fields);
                for Ifield=1:1:Nfield
                    if ~any(strcmp(Result.Fields{Ifield}, Args.SkipFields))
                        Result(Iobj).Data.(Result.Fields{Ifield}) = cast(Result(Iobj).Data.(Result.Fields{Ifield}), Type);
                    end
                end
            end

        end

        function Result = write1(Obj, FileName, Args)
            % Write a MatchedSources object to HDF5 or mat file
            % Input  : - A single element MatchedSources object.
            %          - FileName to write.
            %          * ...,key,val,...
            %            'FileType' - Options are:
            %                   ['hdf5'] - HDF5 file with dataset named like
            %                       the field names.
            %                   'mat' - Save the Data struct to a mat file.
            %                           Note: only the 'hdf5' branch stores the
            %                           MagType stamp (as a root attribute);
            %                           'mat' saves Obj.Data alone and drops it.
            %                   'matobj' - Save the entire MatchedSource object to
            %                       a mat file.
            %            'RealIfComplex' - A logical indicating if to take
            %                   the real value (of a complex value).
            %                   This is used only if FileType=hdf5.
            %                   Default is true.
            %            'Type' - Type to cast the Data fields before writing.
            %                   If empty, then skip. Default is 'single';
            %            'SkipFields' - Fields to skip (not to cast).
            %                   Default is ["RA", "Dec", "FLAGS"].
            % Output : - Return true if sucess.
            % Author : Eran Ofek (Jun 2021)
            % Example: MS = MatchedSources;
            %          MS.addMatrix({rand(100,200),rand(100,200)},{'FLUX','MAG'})
            %          MS.write1('try.hdf5')
            
            arguments
                Obj(1,1)
                FileName
                Args.FileType              = 'hdf5';
                Args.RealIfComplex logical = true;
                Args.Type                  = 'single';
                Args.SkipFields            = ["RA", "Dec", "FLAGS"];
            end
           
            if ~isempty(Args.Type)
                Obj.cast(Args.Type, 'SkipFields',Args.SkipFields);
            end


            switch lower(Args.FileType)
                case {'h5','hdf5','hd5'}
                    Ndata = numel(Obj.Fields);
                    for Idata=1:1:Ndata
                        Type = class(Obj.Data.(Obj.Fields{Idata}));
                        h5create(FileName, sprintf('/%s',Obj.Fields{Idata}), size(Obj.Data.(Obj.Fields{Idata})), 'DataType',Type);
                        if Args.RealIfComplex
                            h5write(FileName, sprintf('/%s',Obj.Fields{Idata}), real(Obj.Data.(Obj.Fields{Idata})));
                        else
                            h5write(FileName, sprintf('/%s',Obj.Fields{Idata}), Obj.Data.(Obj.Fields{Idata}));
                        end
                    end
                    % save also the JD
                    h5create(FileName, '/JD', size(Obj.JD));
                    h5write(FileName,  '/JD', Obj.JD);
                    % stamp the flux->magnitude convention as a root attribute
                    % (an attribute and not a dataset, so that read() - which
                    % loads every dataset into Data - is not affected)
                    if ~isempty(Obj.MagType)
                        h5writeatt(FileName, '/', 'MagType', Obj.MagType);
                    end
                case {'mat'}
                    % save the Data structure
                    Tmp = Obj.Data;
                    save(FileName, 'Tmp', '-v7.3');
                case {'matobj'}
                    % save the MatchedSources as object
                    save(FileName, 'Obj', '-v7.3');
                otherwise
                    error('Unknown FileType option');
            end
           
            Result = true;
        end
    end
    
    methods (Static)   % readAndAnalyze
        function Result=readAndAnalyze(Args)
            % Read MatchedSources files from a list an execute an analysis function.
            %   Can be used to run a user defined function on a large
            %   number of MatchedSources files.
            % Input  : - * ...,key,val,...
            %              'Fun' - Function handle to execute.
            %                   The function is executed on a single
            %                   MatchedSources object and return some data,
            %                   and a modified version of the
            %                   MatchedSources object.
            %                   Default is [].
            %              'FunArgs' - A cell array of arguments to pass to
            %                   the user function. Default is {}.
            %              'DirList' - A cell array or a strings array of
            %                   dir list containing visit names on which to
            %                   execute the function on each MatchedSources
            %                   object in the dir.
            %                   Alternatively, this can be a function
            %                   handle that generates a strings array.
            %                   Default is @pipeline.DemonLAST.findAllvisitDir
            %              'DirListArgs' - A cell array of arguments to
            %                   pass to the DirList function. Default is {}.
            %              'FilePat' - File pattern to search and load in
            %                   the visit dirs. 
            %                   Default is 'LAST*_sci_merged_MergedMat_*.hdf5'
            % Output : - A structure array, with element per MatchedSources
            %            file. The following fields are available:
            %            .Ivisit - Index of visit.   
            %            .Ifile - Index of file in visit.
            %            .FileName - File name.
            %            .Folder - Folder name.
            %            .JD - Mean JD.
            %            .Nepoch - Number of epochs in visit.
            %            .Nsrc - Number of sources in file.
            %            .Out - Output of the user defined function.
            % Author : Eran Ofek (Jun 2024)
            % Example:S=pipeline.DemonLAST.findAllVisitsDir;
            %         R=MatchedSources.readAndAnalyze('DirList',S(1:10));
            %         R=MatchedSources.readAndAnalyze('Fun',@lcUtil.searchVarCoherent);

            arguments
                Args.Fun              = [];
                Args.FunArgs cell     = {};
                Args.DirList          = @pipeline.DemonLAST.findAllVisitsDir;  % or cell of dirs
                Args.DirListArgs cell = {};
                Args.FilePat          = 'LAST*_sci_merged_MergedMat_*.hdf5';
            end

            if isa(Args.DirList, 'function_handle')
                DirList = Args.DirList(Args.DirListArgs{:});
            else
                DirList = Args.DirList;
            end

            PWD = pwd;
            Ndl = numel(DirList);
            Ind = 0;
            for Idl=1:1:Ndl
                cd(DirList{Idl});

                Files = dir(Args.FilePat);
                Nfiles = numel(Files);
                for Ifiles=1:1:Nfiles
                    MS = MatchedSources.read(Files(Ifiles).name);

                    Ind = Ind + 1;
                    Result(Ind).Ivisit   = Idl;
                    Result(Ind).Ifile    = Ifiles;
                    Result(Ind).FileName = Files(Ifiles).name;
                    Result(Ind).Folder   = Files(Ifiles).folder;
                    Result(Ind).JD       = mean(MS.JD,"all", "omitnan");
                    Result(Ind).Nepoch   = MS.Nepoch;
                    Result(Ind).Nsrc     = MS.Nsrc;

                    if ~isempty(Args.Fun)
                        [Result(Ind).Out, MS] = Args.Fun(MS, Args.FunArgs{:});

                        if isfield(Result(Ind).Out, 'FlagRunMean')

                            C2 = sqrt(Result(Ind).Out.CorrMagDec.^2 + Result(Ind).Out.CorrMagRA.^2);
                            %C2 = sqrt(Result(Ind).Out.CorrMagDec.^2 + Result(Ind).Out.CorrMagRA.^2 + Result(Ind).Out.CorrMagChi2.^2);
                            C2_Th = quantile(C2,0.98);

                            GoodCand = Result(Ind).Out.FlagRunMean & Result(Ind).Out.FlagCorrGood & C2<C2_Th;

                            if any(GoodCand)

                                II  = find(Result(Ind).Out.FlagRunMean);
                                RA  = Result(Ind).Out.MeanRA(II(1));
                                Dec = Result(Ind).Out.MeanDec(II(1));
                                MeanJD = Result(Ind).Out.MeanJD;
    
                                OrbEl= celestial.OrbitalEl.loadSolarSystem('merge');
                                IN = celestial.INPOP; IN.populateAll;
                                [MP] = searchMinorPlanetsNearPosition(OrbEl, MeanJD, RA, Dec, 10, 'TimeScale','UTC', 'CooUnits','deg', 'INPOP',IN);
    
                                RAD = 180./pi;
                                AC  = catsHTM.cone_search('GAIADR3',RA./RAD, Dec./RAD, 3, 'OutType','AstroCatalog');
                                WD  = catsHTM.cone_search('WDEDR3',RA./RAD, Dec./RAD, 3, 'OutType','AstroCatalog');
                                Mag = AC.Table.phot_bp_mean_mag;
                                Color = AC.Table.phot_bp_mean_mag- AC.Table.phot_rp_mean_mag;
                                Plx   = AC.Table.Plx;
                                Plx(Plx<0) = 0.01;
                                AbsMag = Mag - (5.*log10(1000./Plx) - 5);
                                WD.sizeCatalog
                                
                                fprintf('%15.5f  %10.5f %10.5f\n',[Result(Ind).JD, RA, Dec]);
                                [Mag, AbsMag, Color]
                                Result(Ind).FileName
    
                                %Result.LC = MS.
                                MS.plotLC(II(1));
                                drawnow;
    
                                Result(Ind).UserData.RA     = RA;
                                Result(Ind).UserData.Dec    = Dec;
                                Result(Ind).UserData.N_WD   = WD.sizeCatalog;
                                Result(Ind).UserData.Mag    = Mag;
                                Result(Ind).UserData.AbsMag = AbsMag;
                                Result(Ind).UserData.Color  = Color;
                                Result(Ind).UserData.LC     = [MS.JD, MS.Data.MAG_BEST(:,II(1))];
                                Result(Ind).UserData.MP     = MP;

                                'a'
                            end
                        end
                    end
                   
                end


            end

            cd(PWD);

        end

    end


    methods (Static)  % design matrix
        function H=designMatrixCalib(Nep, Nsrc, Args)
            % Generate the design matrix for relative photometric calibration
            % Reference: Ofek+2011
            % Input  : - Number of epochs.
            %          - Number of sources.
            %          * ...,key,val,...
            %            'UseSparse' - A logical indicating if to generate
            %                   a sparse design matrix. Default is false.
            %            'SrcProp' - A cell array of additional properties
            %                   to add to the design matrix.
            %                   Each cell element can be a row vector
            %                   (property per source; e.g., color), a
            %                   column vector (property per epoch; e.g.,
            %                   air mass), or a matrix of size Nep X Nsrc.
            %                   These properties will be added to the
            %                   design matrix according to the scheme
            %                   dictated by 'SrcPropCoefType'.
            %                   Default is {}.
            %            'SrcPropCoefType' - A vector of numbers, each
            %                   element corresponds to a cell element in
            %                   'SrcProp'. The numbres may be one of the
            %                   following:
            %                   1 - will add a single column to the design
            %                   matrix (i.e., a single coef.).
            %                   2 - will add a column per epoch.
            % Output : - The design matrix.
            % Author : Eran Ofek (Jul 2021)
            % Example: H=MatchedSources.designMatrixCalib(2,4)
            %          H=MatchedSources.designMatrixCalib(2,4,'UseSparse',true)
            %          H=MatchedSources.designMatrixCalib(2,4,'SrcProp',{3.*ones(1,4)})
            %          H=MatchedSources.designMatrixCalib(2,4,'SrcProp',{3.*ones(1,4)},'SrcPropCoefType',2)
            
            arguments
                Nep
                Nsrc
                Args.UseSparse(1,1) logical  = false;
                Args.SrcProp cell            = {};
                Args.SrcPropCoefType         = 1;  % 1 - single coef.
                
            end
            
            Nprop = numel(Args.SrcProp);
            % count additional required columns
            NextraCol = 0;
            FilledVal = 0;   % number of non zero values (for sparse mat)
            for Iprop=1:1:Nprop
                switch Args.SrcPropCoefType(Iprop)
                    case 1
                        % single coef
                        NextraCol = NextraCol + 1;
                    case 2
                        % coef per epoch
                        NextraCol = NextraCol + Nep;
                    otherwise
                        error('Unknown SrcPropCoefType option');
                end
                FilledVal = FilledVal + Nsrc.*Nep;
            end
            
            if Args.UseSparse
                Nnonzero = 2.*Nep.*Nsrc + FilledVal;
                sparse([],[],[],Nep.*Nsrc, Nsrc + Nep + NextraCol, Nnonzero);
            else
                H = zeros(Nep.*Nsrc, Nsrc + Nep + NextraCol);
            end
            DiagMat = diag(ones(Nep,1));
            OnesVec = ones(Nep,1);
            
            %LinesVec  = (1:Nsrc);        % column indices for the one-vec matrices
            LinesDiag = Nsrc + (1:Nep);  % column indices for the diag matrices
            for Isrc=1:1:Nsrc
                Rows = (1:Nep).' + (Isrc-1).*Nep;
                H(Rows, Isrc)      = OnesVec;
                H(Rows, LinesDiag) = DiagMat;
            end
            
            % adding optional blocks
            ColInd = Nsrc + Nep;
            for Iprop=1:1:Nprop
                % check what is the nature of the additional property
                % 1. A full matrix with number per source/epoch, and a
                % single free coef.
                % 2. A full matrix with number per source/epoch, and a
                % coef. per epoch.
                % 3. A full matrix with number per source/epoch, and a
                % coef. per source.
                % 4. A vector of peroerties per source, and a single common
                % coef.
                % 5. Like 4, but a coef. oer epoch.
               
                
                switch Args.SrcPropCoefType(Iprop)
                    case 1
                        % common property for all sources, at all epochs
                        % and a single free coef.
                        ColInd = ColInd + 1;
                        if size(Args.SrcProp{Iprop},1) == 1 && numel(Args.SrcProp{Iprop}) == Nsrc
                            % input is a row vector (parameter per source)
                            % Args.SrcProp{Iprop} is a vector of length Nsrc
                            Tmp = repmat(Args.SrcProp{Iprop}(:), 1, Nep).';
                            H(:,ColInd) = Tmp(:);
                        elseif size(Args.SrcProp{Iprop},2) == 1 && numel(Args.SrcProp{Iprop}) == Nep
                            % input is a column vector [parameter per
                            % epoch]
                            Tmp = repmat(Args.SrcProp{Iprop}, Nep, 1);
                            H(:,ColInd) = Tmp;
                        else
                            % assume Args.SrcProp{Iprop} is a matrix of size
                            % Nep x Nsrc
                            H(:,ColInd) = Args.SrcProp{Iprop}(:);
                        end
                    case 2
                        % common property for all sources, at all epochs
                        % but a free coef per epoch
                        
                        if size(Args.SrcProp{Iprop},1) == 1 && numel(Args.SrcProp{Iprop}) == Nsrc
                            % input is a row vector (parameter per source)
                            DiagMatProp = diag(ones(1,Nep));
                                                        
                            LinesDiag = ColInd + (1:Nep);  % column indices for the diag matrices
                            for Isrc=1:1:Nsrc
                                Rows = (1:Nep).' + (Isrc-1).*Nep;
                                H(Rows, LinesDiag) = DiagMatProp.*Args.SrcProp{Iprop}(Isrc);
                            end
                            ColInd = LinesDiag(end);
                            
                        else
                            error('SrcProp for prop %d must be a vector of length Nsrc',Iprop);
                        end
                        
                    otherwise
                        error('Unknown SrcPropCoefType option');
                end
                    
                        
            end
        end
        
    end
    
    methods  % functions / get/set Data
        function Obj = addMatrix(Obj, Matrix, FieldName, Units)
            % Add matrix/struct/matched AstroTable into the MatchedSources Data
            % Obj = addMatrix(Obj, Matrix, FieldName)
            % Input  : - A single element MatchedSources object.
            %          - One of the following inputs:
            %            1. A numeric matrix. In this case, FieldName must
            %            be a char array with field name in which to store
            %            the matrix.
            %            2. A cell array of matrices. In this case
            %            FieldName must be a cell array of field names, per
            %            matrix.
            %            3. A struct. In this case the struct will be
            %            copied to the Data field.
            %            4. A matched AstroTable/AstroCatalog object
            %            In this case, the columns will be selected from
            %            FieldName.
            %          - A field name (or a cell array of field names).
            %            If the field already exist, then replace the
            %            current content with the new content.
            %          - A cell array of units per field.
            %            If empty, will generate empty units.
            %            Default is {}.
            % Output : - A MatchedSources object.
            % Author : Eran Ofek (Jun 2021)
            % Example: MS = MatchedSources;
            %          MS.addMatrix(rand(100,200),'FLUX')
            %          MS.addMatrix({rand(100,200), rand(100,200), rand(100,200)},{'MAG','X','Y'})
            %          MS = MatchedSources;
            %          St.Flux=rand(100,200); MS.addMatrix(St);
            
            arguments
                Obj(1,1)
                Matrix
                FieldName   = [];
                Units       = {};
            end
            
            if ischar(FieldName)
                FieldName = {FieldName};
            end
                
            if ischar(Units)
                Units = {Units};
            end
            
            Nf = numel(FieldName);
            if numel(Units) ~= Nf
                [Units{1:1:Nf}] = deal('');
            end
                
            if isnumeric(Matrix)
                % matrix is numeric - add
                Obj.Data.(FieldName{1})  = Matrix;
                Obj.Units.(FieldName{1}) = Units{1};
            elseif isstruct(Matrix)
                % store the struct as is in Data
                FN = fieldnames(Matrix);
                for Ifn=1:1:numel(FN)
                    Obj.Data.(FN{Ifn}) = Matrix.(FN{Ifn});
                    if isempty(Units)
                        Obj.Units.(FN{Ifn}) = '';
                    else
                        Obj.Units.(FN{Ifn}) = Units{Ifn};
                    end
                end
            elseif iscell(Matrix)
                Ncell = numel(Matrix);
                for Icell=1:1:Ncell
                    Obj.Data.(FieldName{Icell}) = Matrix{Icell};
                    Obj.Units.(FieldName{Icell}) = Units{Icell};
                end
            elseif isa(Matrix, 'AstroTable')
                % Assume input is an array of matched AstroTables
                [Nrow, Ncol] = Matrix.sizeCatalog;
                if ~all(Nrow==Nrow(1))
                    error('For AstroTable/AstroCatalog input, all catalogs must have the same number of rows');
                end
                     
                [Res, Summary, N_Ep, Units] = imProc.match.matched2matrix(Matrix, FieldName, true);
              
                Obj.addMatrix(Res);
                for Ifn=1:1:Nf
                    if isfield(Units, FieldName{Ifn})
                        Obj.Units.(FieldName{Ifn}) = Units.(FieldName{Ifn});
                    end
                end
                
%
%                 Nepoch = numel(Matrix);
%                 Nfn = numel(FieldName);
%                 for Ifn=1:1:Nfn
%                     Obj.Data.(FieldName{Ifn}) = nan(Nepoch, Nrow(1));
%                     for Iepoch=1:1:Nepoch
%                         ColVal = getCol(Matrix(Iepoch), FieldName{Ifn});
%                         Obj.Data.(FieldName{Ifn})(Iepoch,:) = ColVal.';
%                     end
%                 end
                        
            else
                error('Unknown Matrix input option');
            end
            
        end
        
        function [Result, Matched] = unifiedCatalogsIntoMatched(Obj, AT, Args)
            % Unify and match AstroCatalog objects into a MatchedSources object.
            %   Given a vector of AstroCatalog objects use imProc.match.unifiedSourcesCatalog
            %   to generate a matched and unified catalogs that contains
            %   all the "individual" sources in all the images.
            %   Next, this matched AstroCatalog version is converted into a
            %   MatchedSources object.
            % Input  : - An (empty) MatchedSources object.
            %          - A vector of AstroCatalog or AstroImage objects of sources
            %            observed in a single field over multiple epochs.
            %          * ...,key,val,...
            %            'JD' - A vector of JD (one per AstroCatalog
            %                   element). If empty, then will set this to
            %                   1:Nepochs. Default is Nepochs.
            %            'CooType' - Matching CooType: 'pix' | ['sphere'].
            %            'Radius' - Matching radius. Default is 3.
            %            'RadiusUnits' - Matching radius units.
            %                   Default is 'arcsec'.
            %            'unifiedSourcesCatalogArgs' - A cell array of
            %                   additional arguments to pass to imProc.match.unifiedSourcesCatalog
            %            'MatchedColums' - A cell arry of columns to insert
            %                   into the the MatchedSources object.
            %                   Default is {'RA','Dec','X1','Y1','SN_1','SN_2','SN_3','SN_4','MAG_CONV_2','MAGERR_CONV_2','MAG_CONV_3','MAGERR_CONV_3','FLAGS'};
            %            'CreateNewObj' - A logical indicating if to
            %                   generate a new copy of the MatchedSources object.
            %                   Default is false.
            %            'AddIndInCat' - A logical indicating if to add
            %                   the Data field 'IndInCat' [Nepoch X Nsrc]
            %                   containing the row index of each source in
            %                   the catalog of each epoch (NaN if not
            %                   matched). Default is true.
            % Output : - A MatchedSources object.
            %          - The matched AstroCatalog.
            % Author : Eran Ofek (Nov 2021); IndInCat: A.M. Krassilchtchikov (Dec 2026)
            % Example: see usage in pipeline.generic.mergeCatalogs
            
            arguments
                Obj
                AT                                         % AstroCatalog | AstroImage
                Args.JD                              = []; % of empty put 1:N
                Args.CooType                         = 'sphere';
                Args.Radius                          = 3;
                Args.RadiusUnits                     = 'arcsec';
                Args.unifiedSourcesCatalogArgs cell  = {};
                Args.MatchedColums cell              = {'RA','Dec','X1','Y1','SN_1','SN_2','SN_3','SN_4','MAG_CONV_2','MAGERR_CONV_2','MAG_CONV_3','MAGERR_CONV_3','FLAGS'};
                
                Args.CreateNewObj logical            = false;
                Args.AddIndInCat logical             = true;
            end
           
            if Args.CreateNewObj
                Result = Obj.copy;
            else
                Result = Obj;
            end
            
            %[Nepochs, Nfields] = size(AT);
            Nepochs = numel(AT);
            
            if isempty(Args.JD)
                Args.JD = (1:1:Nepochs).';
            else
                Args.JD = Args.JD(:);
            end
            
            Ifields = 1;
            [~, ~, Matched(Ifields,:), IndInCat] = imProc.match.unifiedSourcesCatalog(AT, 'CooType',Args.CooType,...
                                                             'Radius',Args.Radius,...
                                                             'RadiusUnits',Args.RadiusUnits,...
                                                             Args.unifiedSourcesCatalogArgs{:});

            Result(Ifields).addMatrix(Matched(Ifields,:), Args.MatchedColums);
            if Args.AddIndInCat
                Result(Ifields).addMatrix(IndInCat.', 'IndInCat');
            end
            % populate JD
            Result(Ifields).JD = Args.JD;  
            
        end
        
        function varargout = getMatrix(Obj, FieldNames)
            % Get matrix using field name
            % Input  : - A single element MatchedSources object.
            %          - Field name, or a cell array of field names.
            % Output : - A mtrix of [Epoch X Source] for each requested
            %            field.
            % Author : Eran Ofek (Jun 2021)
            % Example: MS = MatchedSources; MS.Data.FLUX = rand(100,200);
            %          A = MS.getMatrix('FLUX');
            
            arguments
                Obj(1,1)
                FieldNames
            end
           
            if ischar(FieldNames)
                FieldNames = {FieldNames};
            end
            
            Nfn = numel(FieldNames);
            if nargout>Nfn
                error('Number of output arguments is larger than the number of requested fields');
            end
            varargout = cell(1, nargout);
            for Ifn=1:1:nargout
                varargout{Ifn} = Obj.Data.(FieldNames{Ifn});
            end
            
            
        end
        
        function Result = getUnits(Obj, FieldNames)
            % Return the units for a mtrix name.
            % Input  : - A single element MatchedSources object.
            %          - A char or a cell array of field names.
            % Output : - A char or cell array (according to input) units.
            % Author : Eran Ofek (Nov 2021)
            % Example: Result = getUnits(MS, 'FLUX')
            
            arguments
                Obj(1,1)
                FieldNames
            end
           
            if ischar(FieldNames)
                Result = Obj.Units.(FieldNames);
            elseif iscell(FieldNames)
                Nf = numel(FieldNames);
                Result = cell(1, Nf);
                for If=1:1:Nf
                    Result{If} = Obj.Units.(FieldNames{If});
                end
            else
                error('Unknown FieldNames type - must be a char or cell');
            end
            
        end
        
        function Obj = deleteMatrix(Obj, FieldName)
            % remove matrix and field name from an MatchedSources object
            % Input  : - A MatchedSources object
            %          - A field name, or a cell array of field names.
            % Output : - A MatchedSources object
            % Author : Eran Ofek (Jun 2021)
            % Example: MS.deleteMatrix('X2')
           
            if ischar(FieldName)
                FieldName = {FieldName};
            end
            
            for Ifn=1:1:numel(FieldName)
                Obj.Data = rmfield(Obj.Data, FieldName{Ifn});
                Obj.Units = rmfield(Obj.Units, FieldName{Ifn});
            end
            
        end
        
        function Result = summary(Obj, Field)
            % Summary of a specific field matrix in MatchedSources
            % Input  : - A single element MatchedSources object.
            %          - A char array of field name. If empty, use the
            %            first field. Default is ''.
            % Output : - A structure of summary information
            %            .Nepoch
            %            .Nsrc
            %            .NepochSrcAppear
            %            .NsrcInEpoch
            % Author : Eran Ofek (Jun 2021)
            % Example: MS=MatchedSources;
            %          MS.addMatrix(rand(100,200),'FLUX');
            %          MS.summary
            %          MS.summary('FLUX')
            
            arguments
                Obj(1,1)
                Field char          = '';
            end
            
            if isempty(Field)
                % select first field
                FN = fieldnames(Obj.Data);
                Field = FN{1};
            end
            
            Mat = Obj.Data.(Field);
            % summary
            Result.Nepoch = Obj.Nepoch;
            Result.Nsrc   = Obj.Nsrc;
            % Number of epoch in which each source appears
            Result.NepochSrcAppear = sum(~isnan(Mat), Obj.DimEpoch);
            % Number of sources apeear in each epoch
            Result.NsrcInEpoch     = sum(~isnan(Mat), Obj.DimSrc);
            
        end
        
        function [FieldName] = getFieldNameDic(Obj, Dic)
            % Get field name in MatchedSources Data properties that first
            % appear in a dictionary (cell array).
            % Input  : - A Matched Sources object.
            %          - A cell array of dictionary (i.e., alternative
            %            field names corresponding to a single field.
            % Output : - A string of field name.
            % Author : Eran Ofek (Sep 2021)
            % Example: Obj = MatchedSources;
            %          Obj.addMatrix(rand(30,40),'RA');
            %          Obj.addMatrix(rand(30,40),'Dec');
            %          [FieldName] = getFieldNameDic(Obj, MatchedSources.DefNamesDec)
            
            FN = fieldnames(Obj.Data);
            Flag = ismember(FN, Dic);
            FieldName = FN(Flag);
            if isempty(FieldName)
                FieldName = '';
            else
                FieldName = FieldName{1};
            end
        end
        
        function [FieldNames] = getFieldNameSearch(Obj, SubString)
            % Search for MatchedSources field names that contains a substring.
            % Input  : - A single element MatchedSources Object.
            %          - A sub string to search.
            % Output : - A cell array of all field names that contains the
            %            substring.
            % Author : Eran Ofek (Dec 2021)
            % Example: Obj = MatchedSources;
            %          Obj.addMatrix(rand(30,40),'RA');
            %          Obj.addMatrix(rand(30,40),'Dec');
            %          [FieldName] = getFieldNameSearch(Obj, 'De')
            
            arguments
                Obj(1,1)
                SubString
            end
            
            Flag = contains(Obj.Fields, SubString);
            FieldNames = Obj.Fields(Flag);
        end
        
        function [MatRA, MatDec, MatErrRA, MatErrDec] = getLonLat(Obj)
            % Get data matrices containing the RA/Dec fields.
            % Input  : - A MatchedSources object.
            % Output : - A matrix of RA (longitude).
            %          - A matrix of Dec (latitude).
            %          - A matrix of RA errors.
            %          - A matrix of Dec errors.
            % Author : Eran Ofek (Sep 2021)
            % Example: Obj = MatchedSources;
            %          Obj.addMatrix(rand(30,40),'RA');
            %          Obj.addMatrix(rand(30,40),'Dec');
            %          [MatRA, MatDec] = getLonLat(Obj)
           
            [FieldRA]     = getFieldNameDic(Obj, Obj.DefNamesRA);
            [FieldDec]    = getFieldNameDic(Obj, Obj.DefNamesDec);
            [FieldErrRA]  = getFieldNameDic(Obj, Obj.DefNamesErrRA);
            [FieldErrDec] = getFieldNameDic(Obj, Obj.DefNamesErrDec);
            
            if isempty(FieldRA)
                MatRA = [];
            else
                MatRA     = Obj.Data.(FieldRA);
            end
            if isempty(FieldDec)
                MatDec = [];
            else
                MatDec    = Obj.Data.(FieldDec);
            end
            if isempty(FieldErrRA)
                MatErrRA = [];
            else
                MatErrRA  = Obj.Data.(FieldErrRA);
            end
            if isempty(FieldErrDec)
                MatErrDec = [];
            else
                MatErrDec = Obj.Data.(FieldErrDec);
            end
            
        end
        
        function Obj = addSrcData(Obj, Field, Data, Args)
            % Populate/calculate the SrcData structure 
            %   The SrcData property contains a structure in which each
            %   field may contain a vector (element per source).
            %   This can be used to store some mean properties (e.g., mean
            %   magnitude).
            % Input  : - An MatchedSources object.
            %            If Data is empty, this may be a multi-element
            %            object.
            %          - A field name in the SrcData to populate, or a cell
            %            array of fields.
            %            Cell array if fields is valid only if Data is
            %            empty.
            %            If empty, use all fields in the Data property.
            %            Default is empty.
            %          - Data. If empty, then will look for the field name
            %            in the Data property, abd calculate the mean over
            %            all columns of the data property.
            %            If input is a matrix, then apply the MeanFun over
            %            columns. If a vector then pipulate the
            %            SrcData.(Field) with this vector.
            %          * ...,key,val,...
            %            'MeanFun' - Mean function to apply over columns.
            %                   Default is @tools.math.stat.nanmedian
            %            'MeanFunArgs' - A cell array of additional
            %                   arguments to pass to 'MeanFun' after the
            %                   Dim argument. Default is {}.
            % Output : - The MatchedSources object with the added SrcData.
            % Author : Eran Ofek (Dec 2021)
            % Example: MS = MatchedSources;
            %          MS.addMatrix(rand(100,200),'FLUX')
            %          MS.addMatrix({rand(100,200), rand(100,200), rand(100,200)},{'MAG','X','Y'})
            %          MS = MatchedSources;
            %          St.Flux=rand(100,200); MS.addMatrix(St);
            %          MS.addSrcData('FLUX')
            
            arguments
                Obj
                Field                           = [];      % char or cell
                Data                            = [];
                Args.MeanFun function_handle    = @tools.math.stat.nanmedian;
                Args.MeanFunArgs cell           = {};
            end
            
            Nobj = numel(Obj);
            
            if iscell(Field) && ~isempty(Data)
                error('Field may be a cell array only if Data is empty');
            end
            
            if isempty(Field)
                % use all firlds
                Field = Obj.Fields;
            end
            
            % convert Field to cell array
            if ischar(Field)
                Field = {Field};
            end
            Nfield = numel(Field);
            
            if isempty(Data)
                % get data from some mean of existing property
                for Iobj=1:1:Nobj
                    for Ifield=1:1:Nfield
                        Data = getMatrix(Obj(Iobj), Field{Ifield});
                        Obj(Iobj).SrcData.(Field{Ifield}) = Args.MeanFun(Data, 1, Args.MeanFunArgs{:});
                    end
                end
            else
                if numel(Obj)>1
                    error('When Data is not empty, the MatchedSources elenment must has a single element');
                end
                if size(Data,1)==1 
                    % already single epoch
                    Obj.SrcData.(Field{1}) = Data;
                elseif size(Data,2)==1
                    Obj.SrcData.(Field{1}) = Data.';
                else
                    Obj.SrcData.(Field{1}) = Args.MeanFun(Data, 1, Args.MeanFunArgs{:});
                end
            end
        end
        
        function Result = applySortInd(Obj, Ind, Dim, ApplySrcData, Args)
            % Reorder all sources accoring to vector of indices (e.g., sort)
            % Input  : - A single element MatchedSources object.
            %          - Vector of indices by which to order the data matrices.
            %          - Dimension along to order the data. Default is 2.
            %          - A logical indicating if to apply the reorder also
            %            to the SrcData fields.
            %            This is operational only if Dim=2.
            %            Default is true.   
            %          * ...,key,val,...
            %            'CreateNewObj' - A logical indicating if to create
            %                   a new copy of the object. Default is false.
            % Output : - The ordered MatchedSources object.
            % Author : Eran Ofek (Jul 2022)
           
            arguments
                Obj(1,1)
                Ind
                Dim                       = 2;
                ApplySrcData logical      = true;
                Args.CreateNewObj logical = false;
            end
            
            if Args.CreateNewObj
                Result = Obj.copy;
            else
                Result = Obj;
            end

            Fields = fieldnames(Obj.Data);
            Nfield = numel(Fields);
            for Ifield=1:1:Nfield
                if Dim==1
                    Result.Data.(Fields{Ifield}) = Obj.Data.(Fields{Ifield})(Ind,:);
                else
                    Result.Data.(Fields{Ifield}) = Obj.Data.(Fields{Ifield})(:,Ind);
                    
                    % apply also to SrcData
                    if ApplySrcData && isfield(Obj.SrcData, Fields{Ifield})
                        Result.SrcData.(Fields{Ifield}) = Obj.SrcData.(Fields{Ifield})(Ind);
                    end
                end
            end
        end
        
        function Obj = sortData(Obj, FieldName, Args)
            % Sort (source wise) all the Data and SrcData fields by some of the Data fields.
            %   This function also add a field (default is 'Dec') to the
            %   SrcData property.
            %   For example, you can use this to sort all the Data and
            %   SrcData fields by the mean declination of the sources.
            %   The sort is applied for each element in the MatchedSources
            %   object.
            % Input  : - A MatchedSources object.
            %          - Field name by which to sort.
            %            Default is 'Dec'.
            %          * ...,key,val,...
            %            'MeanFun' - Mean function to apply over columns
            %                   for the sorted data field.
            %                   Default is @median
            %            'MeanFunArgs' - A cell array of additional
            %                   arguments to pass to 'MeanFun' after the
            %                   Dim argument. Default is {'omitnan'}.
           
            arguments
                Obj
                FieldName             = 'Dec';
                Args.MeanFun          = @median;
                Args.MeanFunArgs cell = {'omitnan'};
            end            
            
            Nobj = numel(Obj);
            for Iobj=1:1:Nobj
                if iscell(FieldName)
                    [Field]  = getFieldNameDic(Obj(Iobj), FieldName);
                else
                    Field    = FieldName;
                end
                
                Obj(Iobj) = addSrcData(Obj(Iobj), Field, [], 'MeanFun',Args.MeanFun, 'MeanFunArgs',Args.MeanFunArgs);
                 
                [~,SortedInd] = sort(Obj(Iobj).SrcData.(Field));
            
                Obj(Iobj) = applySortInd(Obj(Iobj), SortedInd, 2, true);
            end
        end
        
        function Result = mergeByCoo(Obj, ObjRef, Args)
            % Merge MatchedSources objects by coordinates.
            %   Given an array of MatchedSources object and a reference
            %   MatchedSource object, search by coordinates, all the
            %   sources in the MatchedSource that are matched to a source
            %   in the reference. Create a new MatchedSources object with
            %   all the epochs (element of the MatchedSources array) for
            %   each source in the reference.
            % Input  : - A MatchedSources object.
            %          - A single element MatchedSources object with the
            %            refrence catalog. The number of sources in the
            %            output equal to the number of sources in this
            %            object.
            %          * ...,key,val,...
            %            'CooUnits' - The units of the RA/Dec coordinates
            %                   in all the MatchedSources objects.
            %                   Default is 'deg'.
            %            'SearchRadius' - Matching search radius.
            %                   Default is 3.
            %            'SearchRadiusUnits' - Searchradius units.
            %                   Default is 'arcsec'.
            %            'FieldRA' - Field name in the Data property that
            %                   contains the J2000.0 R.A.
            %                   Alternatively, a cell array dictionary of
            %                   names from which the first exiting name
            %                   will be selected.
            %                   Default is AstroCatalog.DefNamesRA.
            %            'FieldDec' - Like 'FieldRA' but for the J2000.0
            %                   Dec. Default is AstroCatalog.DefNamesDec.
            %            'MeanFun' - Mean function to apply over columns
            %                   for the sorted data field.
            %                   Default is @median
            %            'MeanFunArgs' - A cell array of additional
            %                   arguments to pass to 'MeanFun' after the
            %                   Dim argument. Default is {'omitnan'}.
            %            'AddIndInMS' - A logical indicating if to add the
            %                   Data field 'IndInMS' [Nepoch X Nsrc], whose
            %                   value on each epoch (row) is the index of the
            %                   input MatchedSources element from which this
            %                   epoch was taken. Together with 'IndInCat' it
            %                   identifies the original catalog row.
            %                   An existing 'IndInMS' field is replaced.
            %                   Default is true.
            % Output : - A MatchedSources object with a single element.
            %            This object contains the matched sources in all
            %            the MatchedSources object.
            %            The number of sources in the
            %            output equal to the number of sources in this
            %            object.
            %            The epochs are ordered in blocks, one per input
            %            element, in the order of the input elements.
            %            Data fields of the reference object which are
            %            missing in an input element are set to NaN for
            %            the epochs of that element.
            % Author : Eran Ofek (Jul 2022); IndInMS: A.M. Krassilchtchikov (Dec 2026)
            
            
            arguments
                Obj
                ObjRef(1,1) MatchedSources
                Args.CooUnits      = 'deg';
                Args.SearchRadius  = 3;
                Args.SearchRadiusUnits = 'arcsec';
                
                Args.FieldRA       = AstroCatalog.DefNamesRA;
                Args.FieldDec      = AstroCatalog.DefNamesDec;
                Args.MeanFun       = @median;
                Args.MeanFunArgs   = {'omitnan'};
                Args.AddIndInMS logical = true;
            end
            
            UnitsConv = convert.angular(Args.CooUnits, 'rad',1);
            
            SearchRadiusRad = convert.angular(Args.SearchRadiusUnits, 'rad', Args.SearchRadius);  % [rad]
            
            
            Nobj = numel(Obj);
            
            [FieldRA]  = getFieldNameDic(ObjRef, Args.FieldRA);
            [FieldDec] = getFieldNameDic(ObjRef, Args.FieldDec);
            
            % sort all by Declination + add SrcData
            ObjRef = sortData(ObjRef, 'Dec', 'MeanFun',Args.MeanFun, 'MeanFunArgs',Args.MeanFunArgs);
            Obj    = sortData(Obj, 'Dec', 'MeanFun',Args.MeanFun, 'MeanFunArgs',Args.MeanFunArgs);
            
            % populate the SrcData - estimate mean RA/Dec
            ObjRef = addSrcData(ObjRef, {FieldRA, FieldDec}, [], 'MeanFun',Args.MeanFun, 'MeanFunArgs',Args.MeanFunArgs);
            Obj    = addSrcData(Obj, {FieldRA, FieldDec}, [], 'MeanFun',Args.MeanFun, 'MeanFunArgs',Args.MeanFunArgs);
            
            Fields = fieldnames(ObjRef.Data);
            if Args.AddIndInMS
                Fields = [Fields(~strcmp(Fields, 'IndInMS')); {'IndInMS'}];
            end
            Nfield = numel(Fields);
                  
            Nsrc    = ObjRef.Nsrc;
            
            
            % reference image            
            RA  = ObjRef.SrcData.(FieldRA)  .* UnitsConv;
            Dec = ObjRef.SrcData.(FieldDec) .* UnitsConv;
            
            Result = MatchedSources;
            for Iobj=1:1:Nobj
                % for each MatchedSources element
                % match sources by coordinates
                
                % use negative SearchRad in order to return Dist and Ind1
                Ind = VO.search.search_sortedlat_multi([Obj(Iobj).SrcData.(FieldRA)(:), Obj(Iobj).SrcData.(FieldDec)(:)].*UnitsConv,...
                                                       RA, Dec, -SearchRadiusRad);
                % select from Obj(Iobj).Data objects with index: Ind.Ind
                % and put them in new matrix...
                FlagI    = [Ind.Ind1];
                FlagRef  = (1:1:Nsrc).';

                Nepoch   = Obj(Iobj).Nepoch;
                IndF     = ~isnan(FlagI);
                FlagI    = FlagI(IndF);
                
                Result.JD = [Result.JD(:); Obj(Iobj).JD(:)];
                for Ifield=1:1:Nfield
                    
                    % initialzie Result with NaNs
                    Mat   = nan(Nepoch, Nsrc);
                    % remove NaNs from FlagI

                    FlagRefI = FlagRef(IndF);
                    % Result = NaN; Result(Ind,:) = Obj(FlagInd, :) insert NaN to Result when appear in FlagInd
                    if Args.AddIndInMS && strcmp(Fields{Ifield}, 'IndInMS')
                        Mat(:,:) = Iobj;
                    elseif isfield(Obj(Iobj).Data, Fields{Ifield})
                        Mat(:,FlagRefI) = Obj(Iobj).Data.(Fields{Ifield})(:,FlagI);
                    end
                    if Iobj==1
                        Result.Data.(Fields{Ifield}) = Mat;
                    else
                        Result.Data.(Fields{Ifield}) = [Result.Data.(Fields{Ifield}); Mat];
                    end
                    
                end                
            
            end
            
        end
        
        function Result = selectBySrcIndex(Obj, Ind, Args)
            % Selected sources by index in MatchedSources object
            % Input  : - A MatchedSources object.
            %          - A vector of indices or logical flags corresponding
            %            to the sources to select.
            %          * ...,key,val,...
            %            'CreateNewObj' - A logical indicating if to create
            %                   a new object. Default is true.
            % Output : - A MatchedSources object with the seclected
            %            sources.
            % Author : Eran Ofek (Jan 2023)
            % Example: Result = selectBySrcIndex(Obj, [1 2 3]);
            
            arguments
                Obj
                Ind
                Args.CreateNewObj logical   = true;
            end
            
            if Args.CreateNewObj
                Result = Obj.copy;
            else
                Result = Obj;
            end
            
            FieldsD = fieldnames(Obj(1).Data);
            NfD     = numel(FieldsD);
            FieldsS = fieldnames(Obj(1).SrcData);
            NfS     = numel(FieldsS);
           
            
            Nobj = numel(Obj);
            for Iobj=1:1:Nobj
                for If=1:1:NfD
                    Result(Iobj).Data.(FieldsD{If}) = Obj(Iobj).Data.(FieldsD{If})(:,Ind);
                end
                for If=1:1:NfS
                    Result(Iobj).SrcData.(FieldsS{If}) = Obj(Iobj).SrcData.(FieldsS{If})(Ind);
                end
            end
                
        end
        
        function Result = selectByEpoch(Obj, EpochSelect, Args)
            % Selected entries in MatchedSources object by epoch index or ranges
            % Input  : - A MatchedSources object.
            %          - A vector of indices or logical flags corresponding
            %            to the sources to select.
            %            Alterantively, if this is a two column matrix,
            %            then will be treated as ranges [min max] JD of
            %            JD to select.
            %          * ...,key,val,...
            %            'CreateNewObj' - A logical indicating if to create
            %                   a new object. Default is true.
            % Output : - A MatchedSources object with the seclected
            %            epoch.
            % Author : Eran Ofek (Jan 2023)
            % Example: Result = selectByEpoch(Obj, [1 2 3]');
            
            arguments
                Obj
                EpochSelect                  % two columns for range
                Args.CreateNewObj logical   = true;
            end
            
             if Args.CreateNewObj
                Result = Obj.copy;
            else
                Result = Obj;
            end
            
            FieldsD = fieldnames(Obj(1).Data);
            NfD     = numel(FieldsD);
           
            
            Nobj = numel(Obj);
            for Iobj=1:1:Nobj
                if size(EpochSelect,2)==2
                    Ind = tools.array.find_ranges_flag(Obj(Iobj).JD, EpochSelect);
                else
                    Ind = EpochSelect;
                end
                
                Result(Iobj).JD = Obj(Iobj).JD(Ind);
                for If=1:1:NfD
                    Result(Iobj).Data.(FieldsD{If}) = Obj(Iobj).Data.(FieldsD{If})(Ind,:);
                end
              
            end
                
            
        end
       
        function Result = juldayFun(Obj, Fun)
            % Apply function to JD column pf each MatchedSources element.
            % Input  : - A MatchedSources object.
            %          - One of the following scalar returning functions:
            %            'mid' | 'median' | 'mean' | 'range' | 'std'
            %            Default is 'mid'.
            % Output : - A vector of results, one per MatchedSources
            %            element.
            % Author : Eran Ofek (Apr 2023)

            arguments
                Obj
                Fun    = 'mid';
            end

            Nobj = numel(Obj);
            Result = nan(size(Obj));

            for Iobj=1:1:Nobj
                if isempty(Obj(Iobj).JD)
                    Result(Iobj) = NaN;
                else
                    switch Fun
                        case 'mid'
                            Result(Iobj) = (min(Obj(Iobj).JD) + max(Obj(Iobj).JD)).*0.5;
                        case 'median'
                            Result(Iobj) = median(Obj(Iobj).JD);
                        case 'mean'
                            Result(Iobj) = mean(Obj(Iobj).JD);
                        case 'range'
                            Result(Iobj) = range(Obj(Iobj).JD);
                        case 'std'
                            Result(Iobj) = std(Obj(Iobj).JD);
                        otherwise
                            error('Unknown Fun option');
                    end
                end
            end
        end
    
    end

    methods % add aux. Data matrices
        function Obj=addAirMassPA(Obj, Args)
            % Add Airmass, Parallactic angle, Az, Alt to MatchedSources
            %   Based on RA, Dec, JD in MatchedSources objects add fields.
            % Input  : - A MatchedSources object.
            %          * ...,key,val,...
            %            'GeoCoo' - A mandatory Geodetic position for which
            %                   to calculate AM, PA, Az, Alt.
            %                   [Lon(deg), Lat(deg)].
            %            'FieldRA' - Col field of RA data in MatchedSources
            %                   object. Default is MatchedSources.DefNamesRA
            %            'FieldDec' - Col field of Dec data in MatchedSources
            %                   object. Default is MatchedSources.DefNamesDec
            %            'InUnits' - [RA,Dec] Coordinates input units.
            %                   Default is 'deg'.
            %            'OutUnits' - [Az, ALt, PA] coordinates output
            %                   units. Default is 'deg'.
            %            'AddAM' - Add AM. Default is true.
            %            'AddPA' - Add PA. Default is true.
            %            'AddAz' - Add Az. Default is false.
            %            'AddAlt' - Add Alt. Default is false.
            %            'FieldAM' - Added AM field name.
            %                   Default is 'AM'.
            %            'FieldPA' - Added PA field name.
            %                   Default is 'PA'.
            %            'FieldAz' - Added Az field name.
            %                   Default is 'Az'.
            %            'FieldAlt' - Added Alt field name.
            %                   Default is 'Alt'.
            % Output : - An updated MatchedSources object with the added
            %            data.
            % Author : Eran Ofek (May 2023)
            % Example: MS = MS.addAirMassPA('GeoCoo',[35.041,30.053]);

            arguments
                Obj
                Args.GeoCoo       = [];   % [deg deg km]
                Args.FieldRA      = MatchedSources.DefNamesRA;
                Args.FieldDec     = MatchedSources.DefNamesDec;
                Args.InUnits      = 'deg';
                Args.OutUnits     = 'deg';

                Args.AddAM logical   = true;
                Args.AddPA logical   = true;
                Args.AddAz logical   = false;
                Args.AddAlt logical  = false;
                
                Args.FieldAM         = 'AM';
                Args.FieldPA         = 'PA';
                Args.FieldAz         = 'Az';
                Args.FieldAlt        = 'Alt';

            end

            RAD = 180./pi;

            if isempty(Args.GeoCoo)
                error('Geodetic position must be provided');
            end

            Nobj = numel(Obj);
            for Iobj=1:1:Nobj
                [FieldRA]  = getFieldNameDic(Obj, Args.FieldRA);
                [FieldDec] = getFieldNameDic(Obj, Args.FieldDec);

                [Az, Alt, AM, PA] = celestial.coo.radec2azalt(Obj(Iobj).JD, Obj(Iobj).Data.(FieldRA), Obj(Iobj).Data.(FieldDec), 'GeoCoo',Args.GeoCoo, 'InUnits',Args.InUnits, 'OutUnits',Args.OutUnits);
            
                % add fields to Data:
                if Args.AddAM
                    Obj(Iobj) = addMatrix(Obj(Iobj), AM, Args.FieldAM, '');
                end
                if Args.AddPA
                    Obj(Iobj) = addMatrix(Obj(Iobj), PA, Args.FieldPA, '');
                end
                if Args.AddAz
                    Obj(Iobj) = addMatrix(Obj(Iobj), Az, Args.FieldAz, '');
                end
                if Args.AddAlt
                    Obj(Iobj) = addMatrix(Obj(Iobj), Alt, Args.FieldAlt, '');
                end


            end

        end
    
        function Obj=addExtMagColor(Obj, Args)
            % Add magnitude/color from external catalog into a MatchedSources object
            %   FFU: Non-efficient code.
            % Input  : - A MatchedSources object.
            %          * ...,key,val,...
            %            See code
            % Output : - The MatchedSources object with the external
            %            catalog magnitude and color added.
            % Author : Eran Ofek (May 2023)
            % Example: MS.addExtMagColor

            arguments
                Obj
                Args.Catalog       = 'GAIADR3';
                Args.ColMag        = 'phot_bp_mean_mag';
                Args.ColColor      = {'phot_bp_mean_mag','phot_rp_mean_mag'};  % single column or two columns
                Args.ColCoo        = {'RA','Dec'};
                Args.SearchRadius  = 2;
                Args.SearchUnits   = 'arcsec';

                Args.FieldRA      = MatchedSources.DefNamesRA;
                Args.FieldDec     = MatchedSources.DefNamesDec;
                Args.CooUnits     = 'deg';

                Args.Insert2Data logical = false;
                Args.FieldMag            = 'ExtMag';
                Args.FieldColor          = 'ExtColor';
                Args.FieldExtRA          = 'ExtRA';
                Args.FieldExtDec         = 'ExtDec';
                Args.ApplyPM logical     = true;
            end

            RAD = 180./pi;

            ConvertFactor = convert.angular(Args.CooUnits, 'rad');

            Nobj = numel(Obj);
            for Iobj=1:1:Nobj
                [FieldRA]  = getFieldNameDic(Obj, Args.FieldRA);
                [FieldDec] = getFieldNameDic(Obj, Args.FieldDec);

                RA  = median(Obj(Iobj).Data.(FieldRA), 1, 'omitnan');
                Dec = median(Obj(Iobj).Data.(FieldDec), 1, 'omitnan');

                Nra = numel(RA);
                MagVector   = nan(1, Nra);
                ColorVector = nan(1, Nra);
                RAVector    = nan(1, Nra);
                DecVector   = nan(1, Nra);
                for Ira=1:1:Nra
                    if ~isnan(RA(Ira)) && ~isnan(Dec(Ira))
                        [Cat] = catsHTM.cone_search(Args.Catalog, RA(Ira).*ConvertFactor, Dec(Ira).*ConvertFactor, Args.SearchRadius,...
                                        'RadiusUnits',Args.SearchUnits, 'OutType','astrocatalog');

                        EpochOut = convert.time(mean(Obj(Iobj).JD), 'JD','J');

                        if EpochOut<0
                            warning('It is possible that the JD doesnt contain actual JD');
                        end

                        if Cat.sizeCatalog>0 && Args.ApplyPM
                            Cat = imProc.cat.applyProperMotion(Cat, Cat.Catalog(1,3), EpochOut,'EpochInUnits','J','EpochOutUnits','J','ApplyPlx',true);
                        end

                        Mag   = Cat.getCol(Args.ColMag);
                        Color = Cat.getCol(Args.ColColor);
                        Coo   = Cat.getCol(Args.ColCoo);

                        switch numel(Mag)
                            case 0
                                Mag   = NaN;
                                Color = NaN;
                                Coo   = [NaN NaN];
                            case 1
                                % do nothing

                            otherwise
                                Mag   = NaN;
                                Color = NaN;
                                Coo   = [NaN NaN];
                        end
                        
                        if numel(Color)==2
                            Color = Color(1) - Color(2);
                        end

                        MagVector(Ira)   = Mag;
                        ColorVector(Ira) = Color;
                        RAVector(Ira)    = Coo(1);
                        DecVector(Ira)   = Coo(2);

                    end
                end

                if Args.Insert2Data
                    Obj(Iobj).Data.(Args.FieldMag)   = repmat(MagVector, Obj(Iobj).Nepoch, 1);
                    Obj(Iobj).Data.(Args.FieldColor) = repmat(ColorVector, Obj(Iobj).Nepoch, 1);
                end
                % insert to SrcData
                Obj(Iobj).SrcData.(Args.FieldMag)    = MagVector;
                Obj(Iobj).SrcData.(Args.FieldColor)  = ColorVector;

                Obj(Iobj).SrcData.(Args.FieldExtRA)  = RAVector.*RAD;
                Obj(Iobj).SrcData.(Args.FieldExtDec) = DecVector.*RAD;

            end

        end
            
        
    end
    



    methods % design matrix
        function [H, Y, ErrY] = designMatrix(Obj, ColNames, FunCell, ColNameY, FunY, ColNameErrY, FunErrY)
            % Generate a general purpose design matrix from an MatchedSources object
            % Description: Construct a design matrix of the form:
            %              H = [FunCell{1}(Col1), FunCell{2}(Col2), ...]
            %              where the FunCell are user provided functionals,
            %              and Col are the MatchedSources matrix of a
            %              specific column name after vectorization (i.e.,
            %              Matrix(:)).
            %              Also constrict a Y and ErrY vectors.
            % Input  : - A single element MatchedSources object.
            %          - A cell array of column names from which to
            %            construct the design matrix.
            %          - (FunCell) A cell array of functional to operate on each
            %            corresponding column name. Each element in the
            %            cell may be a function_handle, or an integer
            %            representing the power to apply to the column.
            %            If empty element, then the cooresponding column in
            %            the design matrix will contains one (i.e., solve
            %            for a constant).
            %          - Column name for the Y vector.
            %          - A function hanle, numeric, or empty (lie FunCell)
            %            to apply to the Y column name.
            %          - Column name for the ErrY vector.
            %          - A function hanle, numeric, or empty (lie FunCell)
            %            to apply to the ErrY column name.
            % Output : - Design matrix.
            %          - Y column.
            %          - ErrY column.
            % Author : Eran Ofek (Jun 2021)
            % Example: MS = MatchedSources;
            %          MS.addMatrix(rand(100,200),'FLUX')
            %          MS.addMatrix({rand(100,200), rand(100,200), rand(100,200)},{'MAG','X','Y'})
            %          St.X2=rand(100,200);
            %          MS.addMatrix(St);
            %          [H, Y] = MS.designMatrix({'FLUX','X','Y'},{@sin, 1, 2},'MAG',1);
            %          [H, Y] = MS.designMatrix({[],'X','Y'},{[], 1, 2},'MAG',1);
            %          [H, Y, ErrY] = MS.designMatrix({[],'X','Y'},{[], 1, 2},'MAG',1, 'MAG',2);
            
            arguments
                Obj(1,1)
                ColNames
                FunCell
                ColNameY char
                FunY             = @(x) ones(size(x));
                ColNameErrY char = [];
                FunErrY          = @(x) ones(size(x));
            end
            
            if ~iscell(FunCell)
                FunCell = {FunCell};
            end
            if ischar(ColNames)
                ColNames = {ColNames};
            end
            
            Nfun = numel(FunCell);
            if Nfun~=numel(ColNames)
                error('FunCell and ColNames must contain the same number of elements');
            end
            
            Npt = Obj.Nsrc.*Obj.Nepoch;
            % design matrix
            H   = nan(Npt, Nfun);
            for Ifun=1:1:Nfun
                if isa(FunCell{Ifun}, 'function_handle')
                    H(:,Ifun) = FunCell{Ifun}( Obj.Data.(ColNames{Ifun})(:) );
                else
                    % functional may be [] -> ones, or number -> power
                    if isempty(FunCell{Ifun})
                        % ones
                        H(:,Ifun) = ones(Npt,1);
                    else
                        % power
                        H(:,Ifun) = Obj.Data.(ColNames{Ifun})(:).^FunCell{Ifun};
                    end
                end
            end
            
            % Y column
            if nargout>1
                if isa(FunY, 'function_handle')
                    Y = FunY( Obj.Data.(ColNameY)(:) );
                else
                    % functional may be [] -> ones, or number -> power
                    if isempty(FunY)
                        % ones
                        Y = ones(Npt,1);
                    else
                        % power
                        Y = Obj.Data.(ColNameY)(:).^FunY;
                    end
                end
                
                % ErrY column
                if nargout>2
                    if isa(FunErrY, 'function_handle')
                        ErrY = FunY( Obj.Data.(ColNameErrY)(:) );
                    else
                        % functional may be [] -> ones, or number -> power
                        if isempty(FunErrY)
                            % ones
                            ErrY = ones(Npt,1);
                        else
                            % power
                            ErrY = Obj.Data.(ColNameErrY)(:).^FunErrY;
                        end
                    end
                end
                
            end
             
        end
                
        function Flag = notNanSources(Obj, ColNames)
            % Return a vector of logicals indicating soueces which do have any NaNs in theor data.
            % Input  : - A single element MatchesSources object.
            %          - A field name, a cell array of field names, or
            %            empty. If empty, will use all field names.
            %            For each field name, will flag sources which
            %            contains NaN's in their columns.
            %            Defailt is empty.
            % Output : - A row vector of logicals. True for sources that
            %            non of their values in their columns contains NaN.
            %            This is calculated over all requested fields, as
            %            an or operation (i.e., if one of the columns in
            %            one of the fields contains NaN, the star will be
            %            flagged).
            % Author : Eran Ofek (Jun 2021)
            % Example: MS = MatchedSources;
            %          MS.addMatrix(rand(100,200),'FLUX')
            %          MS.addMatrix({rand(100,200), rand(100,200), rand(100,200)},{'MAG','X','Y'})
            %          St.X2=rand(100,200);
            %          MS.addMatrix(St);
            %          MS.Data.FLUX(1,1)=NaN;
            %          Flag = notNanSources(MS, 'FLUX');
            %          Flag = notNanSources(MS, []); % use all fields
            
            arguments
                Obj(1,1)
                ColNames     = [];
            end
           
            if isempty(ColNames)
                ColNames = Obj.Fields;
            end
            
            if ischar(ColNames)
                ColNames = {ColNames};
            end
            Ncol = numel(ColNames);
            CountNanSrc = zeros(1, Obj.Nsrc);
            for Icol=1:1:Ncol
                CountNanSrc = CountNanSrc + sum(isnan(Obj.Data.(ColNames{Icol})), 1);
            end
            Flag = CountNanSrc==0;
            
        end
        
        function Flag = notNanEpochs(Obj, ColNames)
            % Return a vector of logicals indicating epochs which do not have any NaNs in their data.
            % Input  : - A single element MatchesSources object.
            %          - A field name, a cell array of field names, or
            %            empty. If empty, will use all field names.
            %            For each field name, will flag epochs which
            %            contains NaN's in their rows.
            %            Defailt is empty.
            % Output : - A column vector of logicals. True for epochs that
            %            non of their values in their rows contains NaN.
            %            This is calculated over all requested fields, as
            %            an or operation (i.e., if one of the rows in
            %            one of the fields contains NaN, the epoch will be
            %            flagged).
            % Author : Eran Ofek (Jun 2021)
            % Example: MS = MatchedSources;
            %          MS.addMatrix(rand(100,200),'FLUX')
            %          MS.addMatrix({rand(100,200), rand(100,200), rand(100,200)},{'MAG','X','Y'})
            %          St.X2=rand(100,200);
            %          MS.addMatrix(St);
            %          MS.Data.FLUX(1,1)=NaN;
            %          Flag = notNanEpochs(MS, 'FLUX');
            %          Flag = notNanEpochs(MS, []); % use all fields
            
            arguments
                Obj(1,1)
                ColNames     = [];
            end
           
            if isempty(ColNames)
                ColNames = Obj.Fields;
            end
            
            if ischar(ColNames)
                ColNames = {ColNames};
            end
            Ncol = numel(ColNames);
            CountNanEpoch = zeros(Obj.Nepoch, 1);
            for Icol=1:1:Ncol
                CountNanEpoch = CountNanEpoch + sum(isnan(Obj.Data.(ColNames{Icol})), 2);
            end
            Flag = CountNanEpoch==0;
            
        end
        
        function Result = countNotNanEpochs(Obj, Args)
            % Count the number of not NaN epochs per source
            % Input  : - A single element MatchedSources object.
            %          * ...,key,val,...
            %            'Field' - Field name on which to count.
            %                   Default is 'MAG_PSF'.
            % Output : - A vector of numbers of not NaN epochs per source.
            % Author : Eran Ofek (Feb 2024)
            
            arguments
                Obj(1,1)
                Args.Field    = 'MAG_PSF';
            end

            Result = sum(~isnan(Obj.Data.(Args.Field)), 1);
        end

    end
    
    methods  % statistics and functions
        function Result = combineFlags(Obj, Args)
            % Combine (bitwise or) the flags of each sourc over all epochs
            % Input  : - - A MatchedSources object.
            %          * ...,key,val,...
            %            'FlagsNameDic' - A cell array of dictionary field names for the
            %                   Flags property for which to combine using or operator for each source.
            %                   If empty, then do not calculate.
            %                   Default is 'FLAGS'.
            %            'FlagsType' -  Afunction handle for FLAGS type.
            %                   Default is @uint32.
            % Output : - A structure array with the column wise (sources)
            %            of bitwise-or combine of all flags.
            % Author : Eran Ofek (Sep 2021)
            % Example: MS = MatchedSources;
            %          MS.addMatrix(uint32(rand(100,200).*1000),'FLAGS')
            %          Result = combineFlags(MS)
            
            arguments
                Obj
                Args.FlagsNameDic                = 'FLAGS';
                Args.FlagsType                   = @uint32;
                Args.UseMex logical              = true;
            end

            [FlagsName] = getFieldNameDic(Obj(1), Args.FlagsNameDic);
            
            N = numel(Obj);
            for I=1:1:N
                % get Mag matrix
                
                DataFlags       = getMatrix(Obj(I), FlagsName);
                Result(I).FLAGS = tools.array.bitor_array(Args.FlagsType(DataFlags), 1, Args.UseMex);
            end

        end
        
        function [Result, Funs] = statSummary(Obj, Args)
            % Calculate statistical summary properties of a data property in a
            % MatchedSources object.
            % Input  : - A MatchedSources object.
            %          * ...,key,val,...
            %            'FieldNameDic' - A cell array of dictionary field names for the
            %                   data property for which to calculate statistics.
            %                   Default is 'AstroCatalog.DefNamesMag'.
            %            'Funs' - A structure array of functions to
            %                   calculate. If empty, use default.
            %                   Default is empty.
            %            'FundInd' - Indices or logical of functions in
            %                   'Funs' to use. Default is true (all true).
            % Output : - A structure array with the column wise (sources)
            %            basic statistcs properties for the sources in data
            %            properties. E.g., the mean, median, std, etc, for
            %            each source.
            %          - The sturcture array of functions.
            % Author : Eran Ofek (Sep 2021)
            % Example: MS = MatchedSources;
            %          MS.addMatrix(rand(100,200),'FLUX')
            %          MS.addMatrix({rand(100,200), rand(100,200), rand(100,200)},{'MAG','X','Y'})
            %          Result = statSummary(MS);

            arguments
                Obj
                Args.FieldNameDic                = AstroCatalog.DefNamesMag;
                Args.Funs                        = [];
                Args.FunInd                      = true;
            end

            
            if isempty(Args.Funs)
                % use default
                I = 0;
                I = I+1;
                Funs(I).Fun  = @mean;
                Funs(I).Name = 'Mean';
                Funs(I).Args = {1, 'omitnan'};
                I = I+1;
                Funs(I).Fun  = @median;
                Funs(I).Name = 'Median';
                Funs(I).Args = {1, 'omitnan'};
                I = I+1;
                Funs(I).Fun  = @std;
                Funs(I).Name = 'Std';
                Funs(I).Args = {[], 1, 'omitnan'};
                I = I+1;
                Funs(I).Fun  = @imUtil.background.rstd;
                Funs(I).Name = 'RStd';
                Funs(I).Args = {1};
                I = I+1;
                Funs(I).Fun  = @range;
                Funs(I).Name = 'Range';
                Funs(I).Args = {'omitnan'};
                I = I+1;
                Funs(I).Fun  = @min;
                Funs(I).Name = 'Min';
                Funs(I).Args = {[], 1, 'omitnan'};
                I = I+1;
                Funs(I).Fun  = @max;
                Funs(I).Name = 'Max';
                Funs(I).Args = {[], 1, 'omitnan'};
                I = I+1;
                Funs(I).Fun  = @(Data,Dim) sum(~isnan(Data),Dim);
                Funs(I).Name = 'Nobs';
                Funs(I).Args = {1};
            else
                Funs = Args.Funs;
            end
            
            if islogical(Args.FunInd)
                Args.FunInd = repmat(Args.FunInd,1,numel(Funs));
            end
            
            % select functions
            Funs = Funs(Args.FunInd);
            
               
            
            % get field name from dictionary
            [FieldName] = getFieldNameDic(Obj(1), Args.FieldNameDic);

            Nfun = numel(Funs);
            
            N = numel(Obj);
            for I=1:1:N
                % get Mag matrix
            
                Data = getMatrix(Obj(I), FieldName);
                
                % calc statistics
                for Ifun=1:1:Nfun
                    Result(I).(Funs(Ifun).Name) = Funs(Ifun).Fun(Data, Funs(Ifun).Args{:});
                end
                
%                 Result(I).Mean     = mean(Data, 1, 'omitnan');
%                 Result(I).Median   = median(Data, 1, 'omitnan');
%                 Result(I).Std      = std(Data, [], 1, 'omitnan');
%                 Result(I).RStd     = imUtil.background.rstd(Data, 1);
%                 Result(I).Range    = range(Data, 1);
%                 Result(I).Min      = min(Data, [], 1, 'omitnan');
%                 Result(I).Max      = max(Data, [], 1, 'omitnan');
%                 Result(I).Nobs     = sum(~isnan(Data), 1);
                
            end

        end
        
        function Result = binning(Obj, Ngroup, Args)
            % Bin MatchedSources Data, JD, SrcData entries.
            %   Note that the function assumes that the data is sorted by
            %   time.
            %   Note that error entries will be binned using the same
            %   MeanFun as all the other entries.
            % Input  : - A MatchedSources object.
            %          - Number of sucessive entries to bin.
            %            E.g., if 2, pairs of sucessive lines will be
            %            binned. Default is 2.
            %          * ...,key,val,...
            %            'TimeMeanFun' - A function handle to use in order
            %                   to bin the JD entries. Default is @mean.
            %            'MeanFun' - A function handle to use in order
            %                   to bin the Data and SrcData entries.
            %                   Default is @mean.
            %            'MeanFunArgs' - A cell array of additional
            %                   arguments to pass to the binning function,
            %                   after the data and dim arguments.
            %                   Default is {'omitnan'}.
            %            'CreateNewObj' - A logical indicating if the
            %                   output is a new MatchedSources object.
            %                   Default is true.
            % Output : - A matchedSources object with the binned data.
            % Author : Eran Ofek (Jul 2022)
            % Example: Result = binning(Obj, 2);
            
            arguments
                Obj
                Ngroup                             = 2;
                
                Args.TimeMeanFun function_handle   = @mean;
                Args.MeanFun function_handle       = @mean;
                Args.MeanFunArgs cell              = {'omitnan'};
                
                Args.CreateNewObj logical          = true;
            end
           
            if Args.CreateNewObj
                Result = Obj.copy;
            else
                Result = Obj;
            end
            
            Nobj = numel(Obj);
            for Iobj=1:1:Nobj
                % for each MatchedSources element
                Nepoch = Obj(Iobj).Nepoch;
                IndF = (1:Ngroup:Nepoch); % index of first in each bin
                Nbin = numel(IndF);
                IndF = [IndF, Nepoch];
                
                % JD property
                JD   = nan(Nbin,1);
                for Ibin=1:1:Nbin
                    Ind = (IndF(Ibin):1:IndF(Ibin+1)).';
                    JD(Ibin) = Args.TimeMeanFun(Obj(Iobj).JD(Ind), 1);
                end
                Result(Iobj).JD = JD;
                
                % Data property
                Fields = fieldnames(Obj(Iobj).Data);
                Nf     = numel(Fields);
                Mat = nan(Nbin, Obj(Iobj).Nsrc);
                for If=1:1:Nf
                    for Ibin=1:1:Nbin
                        Ind = (IndF(Ibin):1:IndF(Ibin+1)).';
                        Mat(Ibin,:) = Args.MeanFun(Obj(Iobj).Data.(Fields{If})(Ind,:), 1, Args.MeanFunArgs{:});
                    end
                    Result(Iobj).Data.(Fields{If}) = Mat;
                end
                
                % SrcData property
                %Fields       = fieldnames(Result(Iobj).SrcData);
                Result(Iobj) = addSrcData(Result(Iobj), [], [], 'MeanFun',Args.MeanFun, 'MeanFunArgs',Args.MeanFunArgs);
                
            end
            
        end
    end
    
    methods % combine/merge
        
        function [Result] = searchFlags(MS, Args)
            % Search specific flags in MatchedSources matrix.
            %   NOTE: expected to become obsolete with the new (v1) pipeline.
            %   On new-pipeline products (issue #1180) the 'Overlap' bit is
            %   raised in ALL the crops covering a pixel, so treating it as a
            %   bad flag rejects every copy of a seam source; on such products
            %   select the owned copy with the catalog 'primary' column instead.
            %   Return a matrix of logical indicating if the specific flags
            %   are present in each entry.
            % Input  : - A single element MatchedSources object.
            %          * ...,key,val,...
            %            'BitDic' - A BitDictionary object to use.
            %                   Default is BitDictionary.
            %            'PropFlags' - The name of the flags matrix in the Data
            %                   property. Default is 'FLAGS'.
            %            'FlagsList' - A cell array containing a list of
            %                   bit names to identify.
            %                   Default is {'NearEdge','Saturated','NaN','Negativge'}
            %            'Operator' - If multiple bit names are requested
            %                   then this is the operator to apply between
            %                   the bit names. Options are @or | @and.
            %                   Default is @or.
            %            'UseSrcData' - A logical indicating if to search
            %                   the flags on SrcData property (true), or the
            %                   Data property (false).
            %                   Default is false.
            % Output : - An array of logicals of size Nepoch X Nsrc.
            %            Each element in the array indicate if the
            %            requested bit names where found in this entry.
            % Author : Yhuda Stern (Sep 2023)
            % Example: FlagId = searchFlags(MS);

            arguments
               MS(1,1) MatchedSources
               Args.BitDic       = BitDictionary;
               Args.PropFlags    = 'FLAGS';
               Args.FlagsList    = {'NearEdge','Saturated','NaN','Negative'};
               Args.Operator     = @or; % @or | @and
               Args.UseSrcData logical = false;
            end

            if ~isfield(MS.SrcData, Args.PropFlags)
                MS.addSrcData;
            end

            BitClass = Args.BitDic.Class;
            if Args.UseSrcData
                Flags = BitClass(MS.SrcData.(Args.PropFlags));
            else
                Flags = BitClass(MS.Data.(Args.PropFlags));
            end

            Result = zeros(size(Flags));
            Nflag  = numel(Args.FlagsList);
            for Iflag = 1:1:Nflag
                FieldIndex = find(strcmp(Args.BitDic.Dic.BitName, Args.FlagsList{Iflag}));
                if ~isempty(FieldIndex)
                    Result = Args.Operator(Result, bitget(Flags,FieldIndex));
                else
                    error('Field "%s" not found in dictionary', Args.FlagsList{Iflag});
                end
            end
        end
   
        function Result = countFlags(MS, Args)
            % Count specific flags per source or per epoch.
            % Input  : - A single element MatchedSources object.
            %          * ...,key,val,...
            %            'Dim' - Dimension over which to count the flags.
            %                   Default is 1 (return count per source).
            %            'BitDic' - A BitDictionary object to use.
            %                   Default is BitDictionary.
            %            'PropFlags' - The name of the flags matrix in the Data
            %                   property. Default is 'FLAGS'.
            %            'FlagsList' - A cell array containing a list of
            %                   bit names to identify.
            %                   Default is {'NearEdge','Saturated','NaN','Negative'}
            %            'Operator' - If multiple bit names are requested
            %                   then this is the operator to apply between
            %                   the bit names. Options are @or | @and.
            %                   Default is @or.
            %            'NotFlag' - Apply @not operator before counting
            %                   the flags. Default is false.
            % Output : - A vector containing the numbre of entries (along
            %            the requested dimension) with the specific
            %            requested flags.
            % Author : Eran Ofek (Oct 2023)
            % Example: Res = countFlags(MS);

            arguments
               MS(1,1) MatchedSources
               Args.Dim             = 1;
               Args.BitDic          = BitDictionary;
               Args.PropFlags       = 'FLAGS';
               Args.FlagsList       = {'NearEdge','Saturated','NaN','Negative'};
               Args.Operator        = @or; % @or | @and
               Args.NotFlag logical = false;
            end
            
            FlagMatrix = searchFlags(MS, 'BitDic',Args.BitDic, 'PropFlags',Args.PropFlags, 'FlagsList',Args.FlagsList, 'Opertor',Args.Operator);
            if Args.NotFlag
                FlagMatrix = ~FlagMatrix;
            end
            Result = sum(FlagMatrix, Args.Dim);            
             
        end

        function [MatchedCat, Ind] = match2AstroCatalog(MS, AI, Args)
            % Match sources in MatchedSources object to sources in AstroCatalog
            %   Returns the nearest object in the AstroCatalog that are within the
            %   search radius from each of the sources in the MatchedSources object.
            % Input  : - self.
            %          - An AstroImage (or AstroDiff, or AstroZOGY) containing AstroCatalog, or an
            %            AstroCatalog object.
            %            The number of elements must be 1 or identical to
            %            that of the MatchedSources object.
            %            Each MatchedSources element will be matched
            %            against the corresponding (or the first) element
            %            in the AstroCatalog.
            %          * ...,key,val,...
            %            'SearchRadius' - Search radius for matching.
            %                       Default is 3.
            %            'SearchUnits' - Search radius units.
            %                       Default is 'arcsec'.
            %            See code for additional arguments.
            % Output : - An AstroCatalog object. Each element corresponds
            %            to element in the MatchedSources input.
            %            Each catalog contains entry for each one of the
            %            sources in the MatchedSources object, with the
            %            nearest source in the AStroCatalog.
            %          - A structure array with the following fields:
            %            .IndTable - A three column matrix with, one line
            %                   per line in MatchedSources
            %                   Columns are [Index of nearest source, within search radius, in
            %                    the AstroCatalog;
            %                   Distance; Total number of matches within radius].
            %            .RA - Median RA for sources in MatchedSources.
            %                   This is the RA that was searched in the
            %                   AstroCatalog.
            %            .Dec - Like .RA, but for Dec.
            % Example: 
            % cd /marvin/LAST.01.01.01/2024/09/01/proc/165437v0
            % MS=MatchedSources.read('LAST.01.01.01_20240901.165747.812_clear_Nagi1b_000_001_001_sci_merged_MergedMat_1.hdf5');
            % Cat=AstroCatalog('LAST.01.01.01_20240901.165427.767_clear_Nagi1b_000_001_001_sci_coadd_Cat_1.fits');
            % R=MS.match2AstroCatalog(Cat);

            arguments
                MS
                AI
                Args.SearchRadius  = 3;
                Args.SearchUnits   = 'arcsec';
                Args.ColRA   = 'RA';
                Args.ColDec  = 'Dec';
                Args.UnitsMS = 'deg';
                Args.UnitsAI = 'deg';
                Args.DistFun function_handle      = @celestial.coo.sphere_dist_fast; %@celestial.coo.sphere_dist_fast_threshDist; %@celestial.coo.sphere_dist_fast;
                Args.DistFunArgs cell        = {}; %{4.8481e-5}; %{};
            end

            FactorMS = convert.angular(Args.UnitsMS, 'rad');
            FactorAI = convert.angular(Args.UnitsAI, 'rad');
            SearchRadius = convert.angular(Args.SearchUnits, 'rad', Args.SearchRadius);

            Nms = numel(MS);
            Nai = numel(AI);
            for Ims=1:1:Nms
                Iai = min(Nai, Ims);

                if isa(AI, 'AstroCatalog')
                    Cat = AI(Iai);
                else
                    % assume an AstroImage
                    Cat = AI(Iai).CatData;
                end

                CatRA  = Cat.getCol(Args.ColRA);
                CatDec = Cat.getCol(Args.ColDec);
                [CatDec,Is] = sort(CatDec);
                CatRA       = CatRA(Is);
                CatRA       = CatRA.*FactorAI;
                CatDec      = CatDec.*FactorAI;
    
                RA  = median(MS(Ims).Data.(Args.ColRA), 1, 'omitnan').';
                Dec = median(MS(Ims).Data.(Args.ColDec), 1, 'omitnan').';
                RA  = RA.*FactorMS;
                Dec = Dec.*FactorMS;
    
    
                [Ind(Ims).IndTable, CatFlagNearest, CatFlagAll, IndInObj2] = VO.search.search_sortedlat_multiNearest([CatRA, CatDec],...
                                                        RA, Dec, SearchRadius, Args.DistFun, 'DistFunArgs',Args.DistFunArgs);
                Ind(Ims).RA  = RA;
                Ind(Ims).Dec = Dec;
                
                MatchedCat(Ims) = Cat.selectRows(Ind(Ims).IndTable(:,1), 'IgnoreNaN',false, 'CreateNewObj',true);
            end
        end
    
        
    end
    
    methods % conversions
        function Result=convert2AstroCatalog(Obj, Args)
            % Convert MatchedSources object into an AstroCatalog
            %   The AstroCatalog will include a JD column followed by the
            %   fields in the MatchedSources object.
            % Input  : - A MatchedSources object.
            %          * ...,key,val,...
            %            'SameEpochBlock' - A logical indicating if to
            %                   order the sources by epoch blocks (true),
            %                   or by source blocks (false).
            %                   Default is true.
            % Output : - An AstroCatalog object with the data sotored in
            %            the MatchedSources Data property.
            % Author : Eran Ofek (May 2023)
            % Example: MS = MatchedSources;
            %          MS.addMatrix([1 2 3; 4 5 6],'FLUX')
            %          MS.addMatrix({rand(2,3), rand(2,3), rand(2,3)},{'MAG','X','Y'})
            %          T = MS.convert2AstroCatalog;
            %          T = MS.convert2AstroCatalog('SameEpochBlock',false);
            
            arguments
                Obj(1,1)
                Args.SameEpochBlock logical    = true;
            end
            
            if isempty(Obj.Nepoch) || isempty(Obj.Nsrc)
                % empty MatchedSources
                Result = [];
            else
                Nfields = numel(Obj.Fields);
                Array   = zeros(Obj.Nsrc.*Obj.Nepoch, Nfields+1);
                JD      = Obj.JD;
                if isempty(JD)
                    JD = (1:1:Obj.Nepoch).';
                end
                JD = JD(:);
                for If=1:1:Nfields+1
                    if Args.SameEpochBlock
                        % write blocks of the same epoch followed by next
                        % epoch
                        if If==1
                            Vector = repmat(JD, [1 Obj.Nsrc]).';
                            Vector = Vector(:);
                        else
                            Vector = Obj.Data.(Obj.Fields{If-1}).';
                            Vector = Vector(:);
                        end
                    else
                        % write block of same sources in differnt epochs,
                        % followed by next source
                        if If==1
                            Vector = repmat(JD, [Obj.Nsrc, 1]);
                        else
                            Vector = Obj.Data.(Obj.Fields{If-1})(:);
                        end
                    end
                    
                    Array(:,If) = Vector;
                end
                Result = AstroCatalog({Array}, 'ColNames',[{'JD'}, Obj.Fields(:)']);
            end
            
        end
    end
    

    methods % detrending and photometry
        function [Obj,ApplyToMagField] = applyZP(Obj, ZP, Args)
            % Apply zero point and optional color term to MatchedSources matrices.
            %   This function can be used to apply a vector of ZP to
            %   instrumental magnitude matrices.
            %   Only simple ZP can be treated (i.e., no higher terms,
            %   detrending).
            % Input  : - A MatchedSources object.
            %          - A vector of ZP (ZP per epoch), or structure array
            %            (elelmnt per MatchedSources element)
            %            with a ZP vector in each element.
            %          * ...,key,val,...
            %            'FieldZP' - If the second input is a structure
            %                   array, then this is the field name
            %                   containing the ZP vector.
            %                   Default is 'FitZP'.
            %            'ApplyToMagField' - A char or cell array.
            %                   If char, then will first search for all
            %                   field names in the first element of the
            %                   MatchedSources object that contains this
            %                   substring. All the releveant GAIfields will be
            %                   put in a cell array. Will apply the ZP for
            %                   all fields in the cell array.
            %                   Default is 'MAG'.
            %            'Operator' - A function handke with operator for
            %                   the ZP. E.g., NewMatrix = operator(Matrix, ZP)
            %                   Default is @minus.
            %            'Color' - A vector of colors (one per source).
            %                   [No support for structure array].
            %                   Default is [].
            %            'ColorTerm' - Color terms that multiplys the color
            %                   vector. Default is [].
            %            'ColorOperator' - A function handle for the color
            %                   operator. Default is @minus.
            % Output : - The MatchedSources object, but with the magnitude
            %            fields applied with the ZP.
            %          - A cell array of field names to which the ZP was
            %            applied.
            % Author : Eran Ofek (Dec 2021)
            % Example: MS = MatchedSources;
            %          MS.addMatrix(rand(100,200),'FLUX')
            %          MS.addMatrix({rand(100,200), rand(100,200), rand(100,200)},{'MAG','X','Y'})
            %          MS.applyZP(ones(100,1))
            
            arguments
                Obj(1,1)
                ZP
                Args.FieldZP          = 'FitZP';
                Args.ApplyToMagField  = 'MAG_'; % if cell then exact search - for all Matched sources
                Args.Operator         = @minus;
                Args.Color            = [];    %will work only for single element MatchedSources
                Args.ColorTerm        = [];
                Args.ColorOperator    = @minus;
                
            end
            
            if ischar(Args.ApplyToMagField)
                % Args.ApplyToMagCol is a substring to search
                ApplyToMagField = getFieldNameSearch(Obj(1), Args.ApplyToMagField);
            else
                ApplyToMagField = Args.ApplyToMagField;
            end
            Nfield = numel(ApplyToMagField);
            
            Nobj = numel(Obj);
            for Iobj=1:1:Nobj
                if isstruct(ZP)
                    VecZP = ZP(Iobj).(Args.FieldZP);
                else
                    VecZP = ZP;
                end
             
                VecZP = VecZP(:); % must be a column vector - line per epoch
                for Ifield=1:1:Nfield
                    Obj(Iobj).Data.(ApplyToMagField{Ifield}) = Args.Operator(Obj(Iobj).Data.(ApplyToMagField{Ifield}), VecZP);
                    if ~isempty(Args.Color)
                        ColorVec = Args.Color(:).' .* Args.ColorTerm;  % a must be a row vector [per source]
                        Obj(Iobj).Data.(ApplyToMagField{Ifield}) = Args.ColorOperator(Obj(Iobj).Data.(ApplyToMagField{Ifield}), ColorVec);
                    end
                end
             
            end
        end

        function [GoodObs, GoodStar, Good] = selectGoodPhotCalibStars(Obj, Args)
            % Selects stars which are good for photometric calibration
            %   Given a single element MatchedSources object select stars
            %   which have good FLGAS, not NaN mag, good S/N, errors and chi^2.
            % Input  : - A single-element MatchedSources object.
            %          * ...,key,val,...
            %            'PropFlags' - The name of the flags matrix in the Data
            %                   property. Default is 'FLAGS'.
            %            'BitDic' - A BitDictionary object to use.
            %                   Default is BitDictionary.
            %            'BadFlags' - A cell array containing a list of
            %                   bit names to identify as bad.
            %                   Default is {'CR_DeltaHT','NearEdge','Saturated','NaN','Negative'}
            %            'PropSN' - S/N property name. Default is 'SN_2'.
            %            'MinSN' - Minimum S/N for good sources.
            %                   Default is 10.
            %            'MaxSN' - Maximum S/N for good sources.
            %                   Default is 1000.
            %            'PropMag' - Magnitude property name.
            %                   Default is 'MAG_PSF'.
            %            'MinMag' - Minimum mag. Default is -Inf.
            %            'MaxMag' - Maximum mag. Default is Inf.
            %            'PropMagErr' - Mag. error property name.
            %                   Default is 'MAGERR_PSF'.
            %            'MaxErr' - Maximum mag. error. Default is 0.05.
            %            'PropPsfChi2' - Chi2 property name.
            %                   Default is 'PSF_CHI2DOF'.
            %            'Chi2Quantile' - [Lower, Upper] range of quantile
            %                   in which to select sources by their chi^2.
            %                   Default is [0.05 0.95].
            %            'PropExtColor' - Property name in the SrcData
            %                   property, that contains the external color.
            %                   Note that this can be populated using the
            %                   MatchedSources/addExtMagColor method.
            %                   Default is 'ExtColor'.
            %            'ExtColorExist' - If true, then will only choose
            %                   stars for which the SrcData.ExtColor is not NaN.
            %                   (Only if the SrcData.ExtColor is
            %                   populated).
            %                   Default is true.
            % Output : - A matrix of size Nepoch X Nsrc with logicals
            %            indicating if the observation is good for phot. calib.
            %          - A vector of logical indicating if a star has only
            %            true (good) entries.
            %          - A structure with all the specific problem
            %            logicals.
            % Author : Eran Ofek (Nov 2023)
            % Example: GoodFlag = MSU.selectGoodPhotCalibStars;

            arguments
                Obj(1,1)

                Args.PropFlags        = 'FLAGS';
                Args.BitDic           = BitDictionary;
                Args.BadFlags cell    = {'CR_DeltaHT','NearEdge','Saturated','NaN','Negative'};
                Args.PropSN           = 'SN_2';
                Args.MinSN            = 10;
                Args.MaxSN            = 1000;
                Args.PropMag          = 'MAG_PSF'
                Args.MinMag           = -Inf;
                Args.MaxMag           = Inf;
                Args.PropMagErr       = 'MAGERR_PSF'
                Args.MaxErr           = 0.05;
                Args.PropPsfChi2      = 'PSF_CHI2DOF';
                Args.Chi2Quantile     = [0.05 0.95];  % will remove lower and upper 0.05
                Args.PropExtColor     = 'ExtColor';
                Args.ExtColorExist logical = true;
            end

            % sources with good flags
            Good.Flags = ~searchFlags(Obj, 'BitDic',Args.BitDic,...
                                       'PropFlags',Args.PropFlags,...
                                       'FlagsList',Args.BadFlags,...
                                       'Operator',@or);
            % sources with good S/N
            Good.SN    = Obj.Data.(Args.PropSN)>Args.MinSN & Obj.Data.(Args.PropSN)<Args.MaxSN;

            % sources with good errors
            Good.Err   = Obj.Data.(Args.PropMagErr)<Args.MaxErr;

            % sources with good mag and not NaN
            Good.Mag   = Obj.Data.(Args.PropMag)>Args.MinMag & Obj.Data.(Args.PropMag)<Args.MaxMag & ~isnan(Obj.Data.(Args.PropMag));

            % sources with good chi2
            RqngeQuantile = quantile(Obj.Data.(Args.PropPsfChi2), Args.Chi2Quantile, 'all');
            Good.Chi2     = Obj.Data.(Args.PropPsfChi2)>RqngeQuantile(1) & Obj.Data.(Args.PropPsfChi2)<RqngeQuantile(2);

            if Args.ExtColorExist
                if isfield(Obj.SrcData, Args.PropExtColor)
                    Good.Color = ~isnan(Obj.SrcData.(Args.PropExtColor));
                else
                    Good.Color = true;
                end
            else
                Good.Color = true;
            end

            % combine all flags
            GoodObs      = Good.Flags & Good.SN & Good.Err & Good.Mag & Good.Chi2 & Good.Color;
              
            % good stars
            GoodStar = all(GoodObs, 1);

        end

        function Result=setBadPhotToNan(Obj, Args)
            % set to NaN photometry with bad flags
            % Input  : - A MatchedSources object.
            %          * ...,key,val,...
            %            'BadFlags' - A cell array of flags that if
            %                   present, then photometry will be replaced with
            %                   NaN. Default is {'Overlap','NearEdge','CR_DeltaHT','Saturated','NaN','Negative'}
            %            'MagField' - Magnitude field to set to NaN.
            %                   Default is 'MAG_BEST'.
            %            'CreateNewObj' - A logical indicating if to create
            %                   a new object copy. Default is false.
            % Output : - A MatchedSources object, in which the mag.
            %            field in the Data property is modified.
            % Author : Eran Ofek (May 2024)
            % Example: MS.setBadPhotToNan;

            arguments
                Obj
                Args.BadFlags              = {'Overlap','NearEdge','CR_DeltaHT','Saturated','NaN','Negative'};
                Args.MagField              = 'MAG_BEST';
                Args.CreateNewObj logical  = false;
            end

            if Args.CreateNewObj
                Result = Obj.copy;
            else
                Result = Obj;
            end

            Nobj = numel(Result);
            for Iobj=1:1:Nobj
                [BadFlags] = searchFlags(Result(Iobj), 'FlagsList',Args.BadFlags);
                Result(Iobj).Data.(Args.MagField)(BadFlags) = NaN;
            end
        end

        
        function [Result]=lsqRelPhot(Obj, Args)
            % Perform relative photometry calibration using the linear least square method.
            %   This function solves the following linear problem:
            %   m_ij = z_i + M_j + alpha*C + ... (see Ofek et al. 2011).
            %   By default will perfporm two iterations, where in the second
            %   iteration, the errors will be taken from the magnitude vs. std
            %   diagram, and stars with bad measurments will be removed.
            % Input  : - A matrix of instrumental magnitude, in which the epochs
            %            are in the rows, and stars are in the columns.
            %            If empty, then run a simulation.
            %          * ...,key,val,...
            %            'MagErr' - A scalar, or a matrix of errors in the
            %                   instrumental magnitudes.
            %            'Flag' - A vector of flags for all stars, indicating if to
            %                   use them as reference star (true) or not (false).
            %                   The vector size must be Nepoch X Nsrc and it
            %                   contains the sources epoch by epoch (i.e., given a
            %                   Data matrix Nepoch N Nsources, it is Data(:)).
            %                   If empty, assume all true.
            %                   Default is [].
            %            'Method' - LSQ solver method: 'lscov'.
            %                   Default is 'lscov'.
            %            'Algo' - ALgorithm for the lscov function: 'chol'|'orth'.
            %                   Default is 'chol'.
            %            'Niter' - Number of iterations for error estimation and
            %                   bad source removal. Default is 2.
            %            'MaxStarStd' - In the second iteration, remove stars with
            %                   std larger than this value. Default is 0.1.
            %            'UseMagStdErr' - If true, then in the second iteration
            %                   will replace the MagErr with the errors (per star)
            %                   estimated from the mag vs. std plot.
            %                   Default is true.
            %            'CalibMag' - A vector of calibrated magnitude for all the
            %                   stars. You can use NaN for unknown/not used
            %                   magnitudes. If empty, then do not calibrate.
            %                   Default is [].
            %            'Sparse' - Use sparse matrices. Default is true.
            %            
            %            'ZP_PrefixName' - In the column names cell of the design matrix, this is the
            %                   prefix of the images zero point.
            %            'MeanMag_PrefixName' - In the column names cell of the design matrix, this is the
            %                   prefix of the stars mean magnitudes.
            %            'StarProp' - A cell array of vectors. Each vector
            %                   must be of the length equal to the number of stars.
            %                   Each vector in the cell array will generate a new
            %                   column in the design matrix with a property per
            %                   star (e.g., color of each star).
            %                   Default is {}.
            %            'StarPropNames' - A cell array of names for the StarProp
            %                   column names. If this is a string than will be the
            %                   string prefix, with added index. Default is 'SP'.
            %            'ImageProp' - Like StarProp but for the images.
            %                   E.g., airmass.
            %                   Default is {}.
            %            'ImagePropNames' - Like StarPropNames, but for the images.
            %                   Default is 'IP'.
            %            'ThresholdSigma' - Threshold in sigmas (std) for flagging good
            %                   data (used by imUtil.calib.resid_vs_mag).
            %                   Default is 3.
            %            'resid_vs_magArgs' - A cell array of arguments to pass to 
            %                   imUtil.calib.resid_vs_mag
            %                   Default is {}.
            % Output : - A structure array (element per MatchedSources element)
            %            with the following fields:
            %            .Par   - All fitted parameters.
            %            .ParErr - Error in all fitted parameters.
            %            .FitZP - Fitted ZP parameters
            %            .FitMag - Fitted mean mag parameters.
            %            .Resid - All residuals.
            %            .Flag - Logical flags indicating which stars where used in
            %                   the solution.
            %            .NusedMeas - Number of used measurments.
            %            .StdResid - Std of used residuals.
            %            .RStdResid - Robust std of used residuals..
            %            .Stdstar - Std of each star measurments used in the
            %                   solution over all epochs.
            %            .StdImage - Std of each image measurments used in the
            %                   solution over all stars.
            %            .AssymStd - Assymptoic rms in the mag vs. std plot,
            %                   estimated from the minimum of the plot.
            %                   (Return NaN if Niter=1).
            %            .MagAssymStd - Magnitude of the assymptotic rms.
            %                   (Return NaN if Niter=1).
            %            .ColNames - Column names of the solution.
            % Author : Eran Ofek (Jun 2023)
            % Example: R=lsqRelPhot(MS);
            
            arguments
                Obj 
                Args.MagProp               = 'MAG_PSF';
                Args.MagErrProp            = 'MAGERR_PSF';
                
                Args.MagErr                = 0.02;
                Args.Flag                  = [];
                Args.Method                = 'lscov';
                Args.Algo                  = 'chol';  % 'chol' | 'orth'
                Args.Niter                 = 2;
                Args.MaxStarStd            = 0.1;
                Args.UseMagStdErr logical  = true;
                Args.CalibMag              = [];

                Args.Sparse logical        = true;
                Args.ZP_PrefixName         = 'Z';
                Args.MeanMag_PrefixName    = 'M';
                Args.StarProp              = {};  % one vector of properties per star - e.g., color
                Args.StarPropNames         = 'SP';
                Args.ImageProp             = {};  % one vector of properties per image - e.g., airmass
                Args.ImagePropNames        = 'IP';

                Args.ThresholdSigma        = 3;
                Args.resid_vs_magArgs cell = {};
            end


            Nobj = numel(Obj);
            for Iobj=1:1:Nobj
                InstMag    = Obj(Iobj).Data.(Args.MagProp);
                InstMagErr = Obj(Iobj).Data.(Args.MagErrProp);
                
                Result(Iobj)  = imUtil.relPhot.lsqRelPhot(InstMag,...
                                                      'MagErr',InstMagErr,...
                                                      'Method',Args.Method,...
                                                      'Algo',Args.Algo,...
                                                      'Niter',Args.Niter,...
                                                      'MaxStarStd',Args.MaxStarStd,...
                                                      'UseMagStdErr',Args.UseMagStdErr,...
                                                      'CalibMag',Args.CalibMag,...
                                                      'Sparse',Args.Sparse,...
                                                      'ZP_PrefixName',Args.ZP_PrefixName,...
                                                      'MeanMag_PrefixName',Args.MeanMag_PrefixName,...
                                                      'StarProp',Args.StarProp,...
                                                      'StarPropNames',Args.StarPropNames,...
                                                      'ImageProp',Args.ImageProp,...
                                                      'ImagePropNames',Args.ImagePropNames,...
                                                      'ThresholdSigma',Args.ThresholdSigma,...
                                                      'resid_vs_magArgs',Args.resid_vs_magArgs);
                % TBD / apply ZP?
            end
        end
        
        function Result=sysrem(Obj, Args)
            % Apply sysrem (Tamuz et al.) to magnitude matrices in MatchedSources object.
            % Input  : - A MatchedSources object.
            %          * ...,key,val,...
            %            'MagFields' - A cell array of magnitude fields on
            %                   which to apply sysrem.
            %                   Default is {'MAG_APER_3','MAG_PSF'}.
            %            'MagErrFields' - A cell array of magnitude error fields on
            %                   which to apply sysrem. The fields should
            %                   corresponds to those in MagFields.
            %                   Default is {'MAGERR_APER_3','MAGERR_APER_3'}
            %            'addSrcDataArgs' - A cell array of additional
            %                   arguments to pass to MatchedSources/addSrcData
            %                   Default is {}.
            %            'sysremArgs' - A cell array of additional arguments
            %                   to pass to timeSeries.detrend.sysrem
            %                   Default is {}.
            %            'CreateNewObj' - A logical indicating if to create
            %                   a new copy of the input object.
            %                   Default is false.
            % Output : - A MatchedSources object in which the SrcData is
            %            repopulated, and the magnitude fields were replaced
            %            with the sysrem detrended values.
            % Author : Eran Ofek (Jul 2023)
            % Example: MS.sysrem

            arguments
                Obj
                Args.MagFields              = {'MAG_PSF','MAG_APER_3'};
                Args.MagErrFields           = {'MAGERR_PSF','MAGERR_APER_3'};
                Args.addSrcDataArgs cell    = {};
                Args.sysremArgs cell        = {};
                Args.CreateNewObj logical   = false;
            end

            % add the SrcData property
            Obj.addSrcData(Args.addSrcDataArgs{:});

            if Args.CreateNewObj
                Result = Obj.copy;
            else
                Result = Obj;
            end

            Nmag = numel(Args.MagFields);

            Nobj = numel(Obj);
            for Iobj=1:1:Nobj
                % for each element of the MatchedSources object
                for Imag=1:1:Nmag
                    % create Resid matrix
                    ResidMat = Obj(Iobj).Data.(Args.MagFields{Imag}) - Obj(Iobj).SrcData.(Args.MagFields{Imag});

                    [SysRemChi2,SysRemRes] = timeSeries.detrend.sysrem(ResidMat,...
                                                                       Obj(Iobj).Data.(Args.MagErrFields{Imag}),...
                                                                       Args.sysremArgs{:});
                   
                    Result(Iobj).Data.(Args.MagFields{Imag}) = Result(Iobj).SrcData.(Args.MagFields{Imag}) + SysRemRes(end).Resid;
                end

            end

        end

    end

    methods % light curves analysis
        function [PSD, Freq] = psd(Obj, Args)
            % Estimate the mean power spectral density of all the sources.
            % Input  : -A single element MatchedSources object.
            %          * ...,key,val,...
            %            'FieldName' - Field name for which to estimate
            %                   PSD. Default is 'MAG'.
            %            'IsEvenlySpaced' - Default is true.
            %            'SelectedSrcFlag' A vector of logicals indicating
            %                   which sources to use. If empty, use all.
            %                   Default is [].
            %            'SrcInvVar' - A vector of source inverse variance.
            %                   If empty, ones. If char then this is the
            %                   field name for the mag error.
            %                   Default is [].
            %            'RejectAboveErr' - If 'SrcInvVar' is field name,
            %                   than sources which median mag error is
            %                   larger than this will not be used.
            %                   Default is 0.05.
            %            'SaturateBelowErr' - If 'SrcInvVar' is field name,
            %                   than sources which median mag error is
            %                   smaller than this will be set to this
            %                   value. Default is 0.02.
            % Output : - A vector of power spectral density.
            %          - A vector of frequencies.
            % Author : Eran Ofek (Dec 2021)
            % Example: MS = MatchedSources;                                                       
            %          MS.addMatrix(rand(100,300),'FLUX');                                        
            %          MS.addMatrix({rand(100,300), rand(100,300), rand(100,200)},{'MAG','X','Y'});
            %          [PSD, Freq] = psd(MS)
            
            arguments
                Obj(1,1)
                Args.FieldName                 = 'MAG';
                Args.IsEvenlySpaced logical    = true;
                Args.SelectedSrcFlag           = [];
                Args.SrcInvVar                 = [];     % if FieldName than MAGERR
                Args.RejectAboveErr            = 0.05;
                Args.SaturateBelowErr          = 0.02;
            end
            
            [FieldName] = getFieldNameDic(Obj, Args.FieldName);
            Matrix = getMatrix(Obj, FieldName);
            [Nep, NsrcSel] = size(Matrix);
            
            % selected sources from matrix
            if isempty(Args.SelectedSrcFlag)
                Args.SelectedSrcFlag = true(NsrcSel,1);
            else
                Args.SelectedSrcFlag = Args.SelectedSrcFlag(:);
            end
            
            if isempty(Args.SrcInvVar)
                Args.SrcInvVar = ones(NsrcSel,1);
            end
            Args.SrcInvVar = Args.SrcInvVar(:).';
            
            if ischar(Args.SrcInvVar)
                % Args.SrcInvVar is a FieldName
                MagErr    = getMatrix(Obj, Args.SrcInvVar);
                MedMagErr = median(MagErr, 1, 'omitnan');
                Args.SelectedSrcFlag = Args.SelectedSrcFlag(:) & MedMagErr(:)<Args.RejectAboveErr;
            
                MedMagErr(MedMagErr<Args.SaturateBelowErr) = Args.SaturateBelowErr;
                
                Matrix = Matrix(:,Args.SelectedSrcFlag);
                MedMagErr = MedMagErr(Args.SelectedSrcFlag);
                Args.SrcInvVar = 1./(MedMagErr.^2);
            
            else
                Matrix = Matrix(:,Args.SelectedSrcFlag);
                Args.SrcInvVar = Args.SrcInvVar(Args.SelectedSrcFlag);
            end
            
            if Args.IsEvenlySpaced
                DT   = mean(diff(Obj.JD));
                Freq = ((1:1:Nep).'-1)./Nep;
                Freq = Freq./DT;
                
                PS   = abs(fft(Matrix, [], 1)).^2;

                % calculate the mean PS
                PSD = sum(PS.*Args.SrcInvVar, 2, 'omitnan') ./ sum(Args.SrcInvVar);
            else
                error('IsEvenlySpaced==false not supported yet');
            end
            
        end
        
        function [Obj,Result] = bestMag(Obj, Args)
            % Add a MAG_BEST matrix containing the best from several magnitudes.
            % Input  : - A MatchedSources object.
            %          * ...,key,val,...
            %            'Algo' - Algorithm:
            %                   'std' - divide stars by their median std.
            %                   'mag' - divide stars according to median
            %                           mag at which typical error dominates.
            %                   Default is 'mag'.
            %            'SelectFromMagCol' - A cell array of magnitude
            %                   fields in the Data property.
            %                   The code will select the magnitude with the
            %                   lowest std out of this list.
            %                   Default is {'MAG_PSF','MAG_APER_3'}
            %            'MagBestColName' - Field name for the best
            %                   magnitude. Default is 'MAG_BEST'.
            %            'StdFun' - Function handle to use for the std of
            %                   magnitude calculation.
            %                   Default is @tools.math.stat.rstd
            %            'StdFunArgs' - A cell array of additional
            %                   arguments to the StdFun.
            %                   Default is {1}.
            % Output : - A MatchedSources object with the best mag field
            %            added to the Data property.
            %          - A structure array:
            %            For Algo='mat', this is the Mag crossing point,
            %            and flag of faint sources.
            % Author : Eran Ofek (Feb 2024)
            % Example: MS.bestMag;

            arguments
                Obj
                Args.Algo             = 'mag';
                Args.SelectFromMagCol = {'MAG_PSF','MAG_APER_3'};
                Args.MagBestColName   = 'MAG_BEST';
                Args.StdFun           = @tools.math.stat.rstd;
                Args.StdFunArgs cell  = {1};
            end

            Nsel = numel(Args.SelectFromMagCol);
            Nobj = numel(Obj);

            for Iobj=1:1:Nobj
                switch Args.Algo
                    case 'std'
                        StdMat = zeros(Nsel, Obj(Iobj).Nsrc);
                        for Isel=1:1:Nsel
                            StdMat(Isel,:) = Args.StdFun(Obj(Iobj).Data.(Args.SelectFromMagCol{Isel}), Args.StdFunArgs{:});
                        end
        
                        [~,Result(Iobj).Imin] = min(StdMat,[],1);
        
                        Obj(Iobj).Data.(Args.MagBestColName) = Obj(Iobj).Data.(Args.SelectFromMagCol{1});
                        for Isrc=1:1:Obj(Iobj).Nsrc
                            if Result(Iobj).Imin(Isrc)>1
                                Obj(Iobj).Data.(Args.MagBestColName)(:,Isrc) = Obj(Iobj).Data.(Args.SelectFromMagCol{Result(Iobj).Imin(Isrc)})(:,Isrc);
                            end
                        end
                    case 'mag'
                        if numel(Args.SelectFromMagCol)==2
                            B1 = Obj(Iobj).calcRMS('FieldX',Args.SelectFromMagCol(1));
                            B2 = Obj(Iobj).calcRMS('FieldX',Args.SelectFromMagCol(2));
                            Z  = tools.find.find_local_zeros(B1.InterpB(:,1), B1.InterpB(:,2) - B2.InterpB(:,2));
                            if size(Z,1)>1
                                % more than on zero-crossing - chose
                                % faintest
                                [~,Iline] = max(Z(:,1));
                                Z = Z(Iline,:);
                            end
                            if size(Z,1)==0
                                if max(B1.InterpB(:,2) - B2.InterpB(:,2))<0
                                    Ifaint  = 1;
                                    Ibright = 2;
                                else
                                    Ifaint  = 2;
                                    Ibright = 1;
                                end
                                MagCross = B1.InterpB(1,1);
                            else
                                if Z(1,2)<0
                                    Ifaint  = 1;
                                    Ibright = 2;
                                else
                                    Ifaint  = 2;
                                    Ibright = 1;
                                end
                                MagCross = Z(1,1);
                            end
                            
                            MedianMag = median(Obj(Iobj).Data.(Args.SelectFromMagCol{1}), 1, 'omitnan');
                            Flag      = MedianMag<MagCross;
                            Obj(Iobj).Data.(Args.MagBestColName) = Obj(Iobj).Data.(Args.SelectFromMagCol{Ifaint});
                            Obj(Iobj).Data.(Args.MagBestColName)(:,Flag) = Obj(Iobj).Data.(Args.SelectFromMagCol{Ibright})(:,Flag);
                        else
                            error('When using Algo=mag, number of MAG columns must be 2');
                        end
                        %if Iobj==1
                        %    Result = zeros(Nobj,1);
                        %end
                        Result(Iobj).MagCross  = MagCross;
                        Result(Iobj).FlagFaint = Flag;

                    otherwise
                        error('Unknown Algo option');
                end

            end



        end

        function [Result] = rmsMag(Obj, Args)
            % Calculate rms of some parameter as a function of magnitude.
            %       The mean magnitude over epochs, of all sources is
            %       calculated.
            %       The std of some parameter over epochs, of all sources is 
            %       calculated.
            %       The std as a function of mean magnitude is estimated
            %       using binning of polynomial fit.
            % Input  : - A MatchedSources object.
            %          * ...,key,val,...
            %            'MagField' - A field name containing the 'mag'
            %                   like matrix. Default is 'MAG'.
            %            'ParField' - A firld name containing the parameter
            %                   matrix. Default is 'MAG'.
            %            'Method' - Method:
            %                   'binning' - Use binning.
            %                   'polyfit' - use polyfit.
            %            'BinSize' - Bin Size. Default is 0.5.
            %            'InterpMethod' - Default is 'linear'.
            %            'PolyDeg' - Polynomial degree. Default is 3.
            %            'MeanFun' - Function handle for calculating the
            %                   mean. Default is @median.
            %            'MeanFunArgs' - A cell array of additional arguments to pass to
            %                   the 'MeanFun'. Default is {1,'omitnan'}.
            %            'StdFun' - Function handle for calculating the
            %                   std. Default is @std.
            %            'StdFunArgs' - A cell array of additional arguments to pass to
            %                   the 'StdFun'. Default is {[],1,'omitnan'}.
            %            'Nsigma' - For the 'binning' method. This indicate
            %                   the number of sigma above mean of the std in
            %                   which to flag a source as variable. 
            %            'MinDetRmsVar' - Minimum number of data points to
            %                   declare variability. Default is 5.
            % Output : - A structure array (element per object element).
            %            .MeanMag - mean mag for all sources.
            %            .StdPar - par std for all sources.
            %            .InterpMeanStd - The interpolated binned/polyfitted
            %                   mean of the std for each source magnitude.
            %            .InterpPredStd - The predicted noise in
            %                   InterpMeanStd, calculated by dividing it by
            %                   sqrt(Nep).
            %            .InterpStdStd - (avalable for 'binning' option)
            %                   The interpolated binned/polyfitted
            %                   rstd of the std for each source magnitude.
            %            .NsigmaStd - Number of sigmas above/below mean.
            %            .FlagVar - (avalable for 'binning' option) A logical
            %                   flag indicating if a source is a possible
            %                   variable.
            %            .FlagPred - Flag indicating if the source is a
            %                   possible variable, based on the InterpPredStd.
            %            .Ndet - number of detections per source.
            %            .MinNpt - Minimum number of detections per source.
            %                   Default is 10.
            %            .MaxMeanRMS - Do not select variable stars where
            %                   the predicted rms is larger than this value.
            %                   Default is 0.2 mag.
            % Author : Eran Ofek (Jan 2022)
            % Example: MS = MatchedSources;
            %          MS.addMatrix(rand(100,200).*10,'MAG')
            %          [Result] = MS.rmsMag
            
            arguments
                Obj
                Args.MagField                  = 'MAG';
                Args.ParField                  = 'MAG';
                Args.Method                    = 'binning';
                Args.BinSize                   = 1;
                Args.InterpMethod              = 'linear';
                Args.PolyDeg                   = 3;
                Args.MeanFun function_handle   = @median;
                Args.MeanFunArgs cell          = {1, 'omitnan'}
                Args.StdFun function_handle    = @tools.math.stat.std_outlier1; %@std;
                Args.StdFunArgs cell           = {[],1}; %{[],1,'omitnan'};
                Args.NsigmaPred                = 7;
                Args.NsigmaStd                 = 5;
                
                Args.MinNinBin                 = 5;
                Args.MinDetRmsVar              = 5;

                Args.MinNpt                    = 10;
                Args.MaxMeanRMS                = 0.15;
            end
            
            Nobj = numel(Obj);
            for Iobj=1:1:Nobj
                [FieldNameMag] = getFieldNameDic(Obj(Iobj), Args.MagField);
                Mag = getMatrix(Obj(Iobj), FieldNameMag);
                [Nep, NsrcSel] = size(Mag);
                if strcmp(Args.MagField, Args.ParField)
                    Par = Mag;
                else
                    [FieldNamePar] = getFieldNameDic(Obj(Iobj), Args.MagField);
                    Par = getMatrix(Obj(Iobj), FieldNamePar);
                end

                Result(Iobj).MeanMag = Args.MeanFun(Mag, Args.MeanFunArgs{:});
                Result(Iobj).StdPar  = Args.StdFun(Par, Args.StdFunArgs{:});
                
                Result(Iobj).Ndet    = sum(~isnan(Mag),1);

                switch lower(Args.Method)
                    case 'binning'
                        FlagN0 = Result(Iobj).StdPar>1e-10 & Result(Iobj).Ndet>Args.MinNpt;
                        
                        B = timeSeries.bin.binning([Result(Iobj).MeanMag(FlagN0).', Result(Iobj).StdPar(FlagN0).'] ,Args.BinSize,[NaN NaN],...
                                                   {'MidBin',@numel, @median, @tools.math.stat.rstd});
                        % clear zero entries
                        Fmin = B(:,2)>Args.MinNinBin;
                        B    = B(Fmin,:);
                        B    = [[B(1,1)-10, B(1,2:end)]; B; [B(end,1)+2, 0, 1, NaN]];
                        
                        Result(Iobj).B = B;
                        %Result(Iobj).EstimatedStdPar = interp1(B(:,1), B(:,3), Result(Iobj).MeanMag, Args.InterpMethod, 'extrap');
                        Result(Iobj).InterpMeanStd  = interp1(B(:,1), B(:,3), Result(Iobj).MeanMag, Args.InterpMethod, 'extrap');
                        Result(Iobj).InterpPredStd = Result(Iobj).InterpMeanStd./sqrt(Nep);
                        
                        Result(Iobj).InterpStdStd = interp1(B(:,1), B(:,4), Result(Iobj).MeanMag, Args.InterpMethod, 'extrap');
                        Result(Iobj).NsigmaStd    = (Result(Iobj).StdPar(:) - Result(Iobj).InterpMeanStd(:))./Result(Iobj).InterpStdStd(:);
                        Result(Iobj).FlagVarStd   = Result(Iobj).StdPar(:)> (Result(Iobj).InterpMeanStd(:) + Args.NsigmaStd.*Result(Iobj).InterpStdStd(:)) & ...
                                                    Result(Iobj).Ndet(:)>Args.MinDetRmsVar & Result(Iobj).InterpMeanStd(:)<Args.MaxMeanRMS;
                        Result(Iobj).NsigmaPred   = (Result(Iobj).StdPar(:) - Result(Iobj).InterpMeanStd(:))./Result(Iobj).InterpPredStd(:);
                        Result(Iobj).FlagVarPred  = Result(Iobj).StdPar(:)> (Result(Iobj).InterpMeanStd(:) + Args.NsigmaPred.*Result(Iobj).InterpPredStd(:)) & ...
                                                    Result(Iobj).Ndet(:)>Args.MinDetRmsVar & Result(Iobj).InterpMeanStd(:)<Args.MaxMeanRMS;

                        
                        
                    case 'polyfit'
                        Par = polyfit(Result(Iobj).MeanMag(:), Result(Iobj).StdPar(:), Args.PolyDeg);
                        Result(Iobj).InterpMeanStd = polyval(Par, Result(Iobj).MeanMag);
                    otherwise
                        error('Unknown Method option');
                end                
            end
            
        end
        
        
        function [FreqVec, PS, FlagVar] = period(Obj, Freq, Args)
            % Periodogram for all sources in MatchedSources object.
            % Input  : - A single element MatchedSources object.
            %          - Frequncies in which to calculate periodogram.
            %            One of the following.
            %            1. Empty, matrix. In this case will estimate the
            %               needed min:step:max frequncies.
            %            2. One element vector containing the max freq.
            %            3. Two element vector containing the [step, max]
            %               frequencies.
            %            4. A 3 element vector containing [min, step, max]
            %               frequencies.
            %            5. A vector of frequencies.
            %          * ...,key,val,...
            %            'MagField' - Field name containing the flux or
            %                   magnitude on which to calculate the periodogram.
            %                   Default is 'MAG_APER_3'.
            %            'PowerSpecFun' - A function handle for calcualting
            %                   the power spectrum.
            %                   Default is @timeSeries.period.periodmulti_norm
            %            'getFreqArgs' - A cell array of arguments to pass
            %                   to timeSeries.period.getFreq
            %            'Ind' - A vector of indices or logical flags
            %                   indicating on which column to calculate the power
            %                   spectrum. If empty, then use all sources.
            %                   Default is [].
            %            'ThresholdPS' - Threshold for flagging the source
            %                   as variable.
            %                   Default is 12.
            % Output : - A vector of frequencies.
            %          - A matrix of power spectra (freq. vs. star index).
            %          - A vector of logicals indicating if the power
            %            spectrum, for each sources, peaks above the
            %            threshold.
            %            
            % Author : Eran Ofek (Jul 2023)
            % Example: [F, PS] = MS.period;

            arguments
                Obj(1,1)
                Freq      = [];
                Args.MagField     = 'MAG_APER_3';
                Args.PowerSpecFun = @timeSeries.period.periodmulti_norm;
                Args.getFreqArgs cell = {};
                Args.Ind              = [];
                Args.ThresholdPS      = 12;
            end

            T        = Obj.JD(:);
            T        = T - T(1);  % 

            FreqVec = timeSeries.period.getFreq(T, Freq, Args.getFreqArgs{:});

            if isempty(Args.Ind)
                [FreqVec,PS] = Args.PowerSpecFun(T, Obj.Data.(Args.MagField), FreqVec);
            else
                [FreqVec,PS] = Args.PowerSpecFun(T, Obj.Data.(Args.MagField)(:,Ind), FreqVec);
            end
            
            if nargout>2
                FlagVar = any(PS>Args.ThresholdPS, 1);
            end
        end
        
        function [Flag,FlagAll]=searchFlares(Obj, DataField, Args)
            % Search flares using timeSeries.stat.searchFlares
            % Input  : - A MatchedSources object.
            %          - A Field name on which to execute the search.
            %            Default is 'MAG_PSF'.
            %          * ...,key,val,...
            %            'MovMeanWin' - A vector containig list of the size of the
            %                   top-hat filter that will be implemented.
            %                   Default is [2 4 8].
            %            'MadType' - Type for tools.math.stat.std_mad
            %                   that is used to calculate the std of the time.
            %                   If empty, use tools.math.stat.rstd.
            %                   series. Default is [].
            %            'ScreenDeltaFun' - A logical indicating if to screen out
            %                   events that are more consistent with a delta function
            %                   flare. Default is true.
            %            'ThresholdZ' - Threshold for detection (sigma).
            %                   Default is 10.
            %            'MinNotNaN' - For the 2nd search method the number of
            %                   sucessive NaNs must be larger than this value.
            %                   Default is 1 (i.e., 2 not NaNs are required).
            %            'MaxNotNaN' - For the 2nd search method the number of
            %                   sucessive NaNs must be samller than this value.
            %                   Default is 11.
            %            'LimMag' - Lim mag for images. If empty, then not used.
            %            'MinMagRangeRel' - If LimMag is given then will calculate
            %                   the range of star variability range and check if it
            %                   is larger than this factor multiplied by the
            %                   LimMag-min(mag).
            %                   Default is 0.1.
            % Output : - A structure array (element per MatchedSources
            %            element), with a vector of logicals (one per
            %            source) indicating if a flare was found by one of
            %            the methods.
            %            The information is stired in the .Any field.
            %          - The second output from: timeSeries.stat.searchFlares
            % Author : Eran Ofek (Feb 2024)
            % Example: F=MS.searchFlares

            arguments
                Obj
                DataField  = 'MAG_PSF';
                
                Args.MovMeanWin        = [2 4 8];
                Args.MadType           = [];
                Args.ScreenDeltaFun logical  = true;
                Args.ThresholdZ        = 10;

                Args.MinNotNaN         = 1;
                Args.MaxNotNaN         = 11;

                Args.LimMag            = [];
                Args.MinMagRangeRel    = 0.1;
            end
            
            Nobj = numel(Obj);
            
            for Iobj=1:1:Nobj
                [Flag(Iobj).Any, FlagAll(Iobj), Flag(Iobj).Median, Flag(Iobj).Std] = timeSeries.stat.searchFlares(Obj(Iobj).Data.(DataField),...
                                                                                 'DimEpoch',1,...
                                                                                 'MovMeanWin',Args.MovMeanWin,...
                                                                                 'MadType',Args.MadType,...
                                                                                 'ScreenDeltaFun',Args.ScreenDeltaFun,...
                                                                                 'ThresholdZ',Args.ThresholdZ,...
                                                                                 'MinNotNaN',Args.MinNotNaN,...
                                                                                 'MaxNotNaN',Args.MaxNotNaN,...
                                                                                 'LimMag',Args.LimMag,...
                                                                                 'MinMagRangeRel',Args.MinMagRangeRel);
            end
            
        end
    
        function [RMFilt, Flag] = runMeanFilter(Obj, Args)
            % Apply a running mean top-hat filter to data and normalize results by std.
            %   Will also check that the significance of the filiter with the specified width 
            %   is larger than that of a filter with width=1.
            %   Using: timeSeries.filter.runMeanFilter
            % Input  : - An MatchedSources object.
            %            The time series are assumed to be equally spaced, but they
            %            may contains NaNs.
            %          * ...,key,val,... 
            %            'MagField' - Field in the Data property that
            %                   contains the Mag information.
            %                   Default is 'MAG_BEST'.
            %            'Dim' - Dimension of the time axis. Default is 1.
            %            'PolyFit' - A vector of polynomial orders to fit and
            %                   subtract from data prior to filtering.
            %                   If empty, then skip this step.
            %                   Default is [0 1].
            %            'MeanFun' - Fuction handle to calcute the mean of the time
            %                   series. This mean will be stubtracted from the ti
            %                   series prior to filtering.
            %                   Default is @median.
            %            'MeanFunArgs' - A cell array of additional arguments to
            %                   pass to the MeanFun. Default is {1, "omitnan"}.
            %            'MoveFun' - Moving average function (e.g., @movmedian).
            %                   Default is @movmean.
            %            'WinSize' - Moving avergae window size.
            %                   Default is 2.
            %            'EndPoint' - Endpoints parameter for the MoveFun.
            %                   Default is "fill".
            %            'StdFun' - Std function.
            %                   Default is @tools.math.stat.rstd.
            %            'Threshold' - Threshold for flares detection.
            %                   Default is 8.
            %
            % Output : - A structure array (element per MatchedSources element)
            %            with the following fields:
            %            .Z - Filter data divided by Std.
            %            .FlagCand - A vector (element per source; i.e., columns of
            %                   the input), indicating if the source have a flare
            %                   or dip above threshold.
            %                   A flare/dip is chosen if its above threshold and
            %                   the number of valid data points within the window
            %                   are equal to the window size, and the Z of the
            %                   flare/dip is higher by one compared to the Z1.
            %                   Z1 is the original data divided by the StD (i.e.,
            %                   unfiltered data).
            %            .NumberNotNaN - A vector (element per source) indicating
            %                   the number of not NaN entries per source.
            %          - A structure array (element per MatchedSources element)
            %            with the following fields:
            %            .RunMeanFilt - A vector of flags indicating if a
            %                   flare or eclipse where found using the running
            %                   mean filter.
            % Author : Eran Ofek (2024 May) 
            % Example: [R,F] = MS.runMeanFilter;

            arguments
                Obj
                Args.MagField          = 'MAG_BEST';
                Args.Dim               = 1;
                Args.PolyFit           = [0 1];
        
                Args.MeanFun           = @median;
                Args.MeanFunArgs       = {1, "omitnan"};
        
                Args.MoveFun           = @movmean; % @movmedian;
                Args.WinSize           = 2;
                Args.EndPoint          = "fill";
        
                Args.StdFun            = @tools.math.stat.rstd;
        
                Args.Threshold         = 8;
            end

            Nobj = numel(Obj);
            for Iobj=1:1:Nobj
                RMFilt(Iobj) = timeSeries.filter.runMeanFilter(Obj.Data.(Args.MagField));

                Flag(Iobj).RunMeanFilt = any(RMFilt(Iobj).FlagCand, 1);
            end
        end


        function [Result, FlagVar] = fitPolyHyp(Obj, Args)
            % Hypothesis testing between fitting polynomials of various degrees to
            %   a matrix of light curves in a MatchedSources object (with unknown errors).
            %   Like timeSeries.fit.fitPolyHyp, but for a MatchedSources class.
            % Input  : - A MatchedSources object.
            %          * ...,key,vals,...
            %            'MagFieldNames' - A cell array of dictionary field names
            %                   for the Magnitude matrix in the MatchedSources
            %                   object.
            %            'PolyDeg' - A cell array in wich each element contains all
            %                   the degrees of the polynomial to fit.
            %                   E.g., [0:1:2], is a full 2nd deg polynomial.
            %                   The first cell corresponds to the null hypothesis.
            %                   The Delta\chi2^2 is calculated relative to the null
            %                   hypothesis. In addition, the error normalization is
            %                   calculated such that the chi^2/dof of the null
            %                   hypothesis will be 1 (with uniform errors).
            %                   Default is {[0], [0:1:1], [0:1:2], [0:1:3], [0:1:4], [0:1:5]}.
            %            'SubtractMeanT' - A logical indicating if to subtract the
            %                   mean of the time vectors from all the times.
            %                   Default is true.
            %            'NormT' - A logical indicating if to normalize the times
            %                   to unity (i.e., max of abs of times will be 1.
            %                   Default is true.
            %            'CalcProb' - Add .Prob for the statistic selected by
            %                   HypMethod. Default is false.
            %            'HypMethod' - 'f' | 't' | 'chi2'. Default is 'f'.
            %                   See timeSeries.fit.fitPolyHyp. 'f' is the nested
            %                   F test and is the test to use when the noise
            %                   is unknown.
            %
            %            'ThresholdChi2' - A vector of thresholds that will be
            %                   used for variable candidate selection,
            %                   using the criteria:
            %                   Result(i).DeltaChi2>ThresholdChi2(i)
            %                   This cut stays on DeltaChi2 for every HypMethod.
            %                   Default is [Inf, 20, 25, 30, 35, 40].
            %
            % Output : - A structure array with parameters of the fit for each
            %            tested polynomial (number of elements is like the number
            %            of elements in PolyDeg).
            %            .PolyDeg - Polynomial degrees in the fit.
            %            .Npar - Number of free parameters in the fit.
            %            .Par - The best fitted parameter for each LC. [Npar X Nsrc]
            %            .Chi2 - chi^2 per source.
            %            .Ndof - Number of degrees of freedom.
            %            .ResidStd - Vector of std of residuals for each source.
            %            .DeltaChi2 - A vector of \Delta\chi^2 per source. Always the
            %                   chi-square difference, whatever HypMethod is.
            %            .DeltaNdof - The difference in degrees of freedom between
            %                   this hypothesis and the null hypothesis.
            %            .F - F statistic against the null.
            %            .T - t statistic of the highest-degree coefficient.
            %            .Stat - Statistic selected by HypMethod.
            %            .Prob - (CalcProb=true). Upper-tail probability of .Stat.
            %            .ProbChi2 - (CalcProb=true and HypMethod='chi2').
            %                   chi2cdf of DeltaChi2.
            %          - A vector of logicals indicating if the
            %                   source is a potential variable.
            % Author : Eran Ofek (Sep 2021)
            % Example: MS = MatchedSources;
            %          MS.addMatrix(rand(100,200),'FLUX')
            %          MS.addMatrix({rand(100,200), rand(100,200), rand(100,200)},{'MAG','X','Y'})
            %          Result = fitPolyHyp(MS);

            arguments
                Obj(1,1) MatchedSources

                Args.MagFieldNames               = AstroCatalog.DefNamesMag;
                Args.PolyDeg cell                = {[0], [0:1:1], [0:1:2], [0:1:3], [0:1:4], [0:1:5]};
                Args.SubtractMeanT(1,1) logical  = true;
                Args.NormT(1,1) logical          = true;
                Args.CalcProb(1,1) logical       = false;
                Args.HypMethod char              = 'f';
                
                Args.ThresholdChi2               = [Inf, 20, 25, 30, 35, 40];
            end

            % get field name from dictionary
            [FieldName] = getFieldNameDic(Obj, Args.MagFieldNames);

            % get Mag matrix
            Mag = getMatrix(Obj, FieldName);

            % poly hypothesis testing
            Result = timeSeries.fit.fitPolyHyp(Obj.JD, Mag, 'PolyDeg',Args.PolyDeg,...
                                                             'SubtractMeanT',Args.SubtractMeanT,...
                                                             'NormT',Args.NormT,...
                                                             'CalcProb',Args.CalcProb,...
                                                             'HypMethod',Args.HypMethod);

            if nargout>1
                Nr = numel(Result);
                FlagVar = false(1, numel(Result(1).DeltaChi2));
                for Ir=1:1:Nr
                    FlagVar = FlagVar | Result(Ir).DeltaChi2>Args.ThresholdChi2(Ir);
                end
            end
                    
            
        end

        function [Result] = corrFields(Obj, Isrc, Args)
            % Calculate the correlation between two Data fields of each source.
            %   The correlation can be calculated between all sources, or
            %   between two properties of the same source.
            % Input  : - A single element MatchedSources object.
            %          - An optional src column index. If empty, then will
            %            calculate correlations for all sources.
            %            If Isrc is given, then 'type' will be
            %            automatically switched to 'indiv'.
            %            Default is [].
            %          * ...,key,val,...
            %            'Type' - One of the following:
            %                   'all' - Calculate the corr. coef. between
            %                       all pairs of sources (returns a matrix
            %                       of correlations and P values).
            %                   'pairs' - For each source, calculate the corr. coef.
            %                       between the Field1 and Field2 of the
            %                       source.
            %                       (returns a vector
            %                       of correlations and P values).
            %                   'pairs_sim' - Same as 'pairs', but using the
            %                       tools.math.stat.corrsim.
            %                       In this case the PVal output contains
            %                       the false alarm rate and not the P
            %                       value.
            %                   'indiv' - Same as 'pairs_sim', but for a
            %                       single source which column index is
            %                       provided in the second input argument.
            %                       In this case the PVal output contains
            %                       the false alarm rate and not the P
            %                       value.
            %                   Default is 'pairs'.
            %            'Field1' - A cell array containing a list of fields in
            %                   the Data property. This is the first field
            %                   that will be correlated against the second
            %                   field. Default is {'MAG_PSF'}.
            %            'Field2' - Like 'Field1', but for the second
            %                   field. Default is {'RA'}.
            %            'CorrType' - 'Pearson'|'Kendall'|'Speartman'.
            %                   Default is Pearson'
            %            'CorrRows' - Ccorr argument 'rows'.
            %                   Default is 'pairwise'.
            %            'CorrTail' - corr argument 'tail'.
            %                   Default is 'both'.
            %            'Nsim' - If tools.math.stat.corrsim is used, then
            %                   this is the number of bootstrap simulations.
            %                   Default is 1000.
            %            'DiagonalNaN' - Logical indicating if to set the
            %                   diagonal to NaN. Default is false.
            %                   This should be used when 'type'='all' and Field1 and Field2
            %                   are the same.
            % Output : - A structure array with element per field for which
            %            the correlation was calculated.
            %            The number of elements is
            %            max(numel(Field1),numel(Field2)).
            %            With the following fields:
            %            .Corr - Matrix of size [Nsrc, Nsrc] with the
            %                   correlation
            %            .PVal - P value (for 'all'|'pairs'), or the
            %                   probability to get larger correlation then
            %                   the measured correlation (using bootstrap)
            %                   for ther 'pairs_sim'|'indiv' options.
            %            .Nnn - Number of not NaN values in the two columns
            %                   used for calculating the correlation.
            % Author : Eran Ofek (May 2024)
            % Example: R=MS.corrFields;
            %          R=MS.corrFields('type','all','Field1','MAG_PSF','Field2','MAG_PSF','DiagonalNaN',true);
            %          R=MS.corrFields('type','pairs_sim');
            %          R=MS.corrFields(1);


            arguments
                Obj(1,1)
                Isrc          = [];
                Args.Type     = 'pairs';
                Args.Field1   = {'MAG_PSF'};
                Args.Field2   = {'RA'};

                Args.CorrType = 'Pearson';
                Args.CorrRows = 'pairwise';
                Args.CorrTail = 'both';
                Args.Nsim     = 1000;

                Args.DiagonalNaN logical = false;
            end

            if ~isempty(Isrc)
                Args.Type = 'indiv';
            end

            if ischar(Args.Field1)
                Args.Field1 = {Args.Field1};
            end
            if ischar(Args.Field2)
                Args.Field2 = {Args.Field2};
            end

            Nf1 = numel(Args.Field1);
            Nf2 = numel(Args.Field2);
            Nf  = max(Nf1, Nf2);

            %Nobj = numel(Obj);
            Iobj = 1;

            for If=1:1:Nf
                If1  = min(If, Nf1);
                If2  = min(If, Nf2);
                
                Nsrc    = Obj(Iobj).Nsrc;

                switch lower(Args.Type)
                    case 'all'
                        [Result(If).Corr, Result(Iobj).PVal] = corr(Obj(Iobj).Data.(Args.Field1{If1}), Obj(Iobj).Data.(Args.Field2{If2}), 'type',Args.CorrType, 'rows',Args.CorrRows, 'tail',Args.CorrTail);
        
                        % count not NaN
                        Result(If).Nnn = sum(~isnan(Obj(Iobj).Data.(Args.Field1{If1})) & ~isnan(Obj(Iobj).Data.(Args.Field2{If2})), 1);
                    case 'pairs'

                        Result(If).Corr = nan(1, Nsrc);
                        Result(If).PVal = nan(1, Nsrc);
                        for Isrc=1:1:Nsrc
                            [Result(If).Corr(Isrc), Result(Iobj).PVal(Isrc)] = corr(Obj(Iobj).Data.(Args.Field1{If1})(:,Isrc), Obj(Iobj).Data.(Args.Field2{If2})(:,Isrc), 'type',Args.CorrType, 'rows',Args.CorrRows, 'tail',Args.CorrTail);
                        end

                        % count not NaN
                        Result(If).Nnn = sum(~isnan(Obj(Iobj).Data.(Args.Field1{If1})) & ~isnan(Obj(Iobj).Data.(Args.Field2{If2})), 1);

                    case 'pairs_sim'
                        Result(If).Corr = nan(1, Nsrc);
                        Result(If).PVal = nan(1, Nsrc);
                        for Isrc=1:1:Nsrc
                            [Result(If).Corr(Isrc), Result(Iobj).PVal(Isrc)] = tools.math.stat.corrsim(Obj(Iobj).Data.(Args.Field1{If1})(:,Isrc),...
                                                                                                       Obj(Iobj).Data.(Args.Field2{If2})(:,Isrc),...
                                                                                                       Args.Nsim,...
                                                                                                       'y',...
                                                                                                       'type',Args.CorrType);
                        end

                        % count not NaN
                        Result(If).Nnn = sum(~isnan(Obj(Iobj).Data.(Args.Field1{If1})) & ~isnan(Obj(Iobj).Data.(Args.Field2{If2})), 1);

                    case 'indiv'
                        [Result(If).Corr(Isrc), Result(Iobj).PVal(Isrc)] = tools.math.stat.corrsim(Obj(Iobj).Data.(Args.Field1{If1})(:,Isrc),...
                                                                                                       Obj(Iobj).Data.(Args.Field2{If2})(:,Isrc),...
                                                                                                       Args.Nsim,...
                                                                                                       'y',...
                                                                                                       'type',Args.CorrType);
                        

                        % count not NaN
                        Result(If).Nnn = sum(~isnan(Obj(Iobj).Data.(Args.Field1{If1})(:,Isrc)) & ~isnan(Obj(Iobj).Data.(Args.Field2{If2})(:,Isrc)), 1);

                    otherwise
                        error('Unknown Type option');
                end


                if Args.DiagonalNaN
                    Nsrc    = size(Result(If).Corr,1);
                    DiagNaN = diag(nan(Nsrc,1));
                    Result(If).Corr = Result(If).Corr + DiagNaN;
                    Result(If).PVal = Result(If).PVal + DiagNaN;

                end
            end
            

        end
       

    end
    
    methods % find sources
 
    end

    methods % Orphans
        function Result=searchOrphans(Obj, Args)
            % Search orphans in MatchedSources object
            %   Orphans are defined as sources with <=MinNdet good detections
            %   possibly consecutive.
            %   For such sources some mean properties are returned.
            % Input  : - A MatchedSources object.
            %          * ...,key,val,...
            %            See code.
            % Output : - A structure array, with element per MatchedSources
            %            element, and the following fields:
            %            .Ind - Vector of indices of orphan candidates.
            %            .Norphan - Number of orphans.
            %            .Ndet - Vector of number of detections.
            %            .JD - Vector of mean JD per orphan.
            %            .RA - Vector of mean RA per orphan.
            %            .Dec - Vector of mean Dec per orphan.
            %            .SN - Vector of mean SN per orphan.
            %            .Mag - Vector of mean Mag per orphan.
            %            .DistGAIA -
            %            .N_GAIA - 
            %            .Bp - 
            %            .Rp - 
            % 
            % Author : Eran Ofek (Mar 2024)
            % Example: RR=MS.searchOrphans
            
            
            arguments
                Obj
                Args.MinNdet        = 3;
                Args.ThreshDiffSN   = 0;
                Args.FieldSN        = 'SN_2';
                Args.FieldDeltaSN   = {'SN_1','SN_2'};
                Args.MinSN          = 8;
                Args.BadFlags       = {'CR_DeltaHT','NaN','NearEdge'};                
                Args.OnlyConsecutive logical  = true;
                
                Args.MeanFun        = @median;
                Args.MeanFunArgs    = {'omitnan'};
                Args.FieldRA        = 'RA';
                Args.FieldDec       = 'Dec';
                Args.FieldMag       = 'MAG_PSF';
                
                Args.MatchCatName   = 'GAIADR3';
                Args.matchcatsHTMArgs cell = {};
                Args.MagCols        = {'phot_bp_mean_mag','phot_rp_mean_mag'}

                Args.DetStreak logical        = true;
                Args.orphansOnStreakArgs cell = {};
                Args.StreakNonGAIA logical    = true;  % search streaks only for non-GAIA stars

            end
            RAD = 180./pi;
            
            % populate SrcData
            Obj.addSrcData('MeanFun',Args.MeanFun, 'MeanFunArgs',Args.MeanFunArgs);
            
            Nobj = numel(Obj);
            Result = struct('Ind',cell(Nobj,1), 'Norphan',cell(Nobj,1), 'Ndet',cell(Nobj,1),...
                            'JD',cell(Nobj,1), 'RA',cell(Nobj,1), 'Dec',cell(Nobj,1),...
                            'SN',cell(Nobj,1), 'Mag',cell(Nobj,1),...
                            'DistGAIA',cell(Nobj,1), 'N_GAIA',cell(Nobj,1), 'Bp',cell(Nobj,1), 'Rp',cell(Nobj,1),...
                            'StreakInd',cell(Nobj,1), 'StreakFit',cell(Nobj,1));

            for Iobj=1:1:Nobj
                % clean bad flags in Args.BadFlags
                Fbadf = searchFlags(Obj(Iobj), 'FlagsList',Args.BadFlags);
                
                % Remove delta functions based on SN_2-SN_1>Args.ThreshDiffSN
                DeltaSN  = Obj(Iobj).Data.(Args.FieldDeltaSN{2}) - Obj(Iobj).Data.(Args.FieldDeltaSN{1});
                Fdeltasn = DeltaSN>Args.ThreshDiffSN;
                
                % Select sources with SN>Args.MinSN
                SN       = Obj(Iobj).Data.(Args.FieldSN);
                Fsn      = SN>Args.MinSN;
                
                % Select sources with detections
                Fdet     = ~isnan(Obj(Iobj).Data.(Args.FieldSN));
                
                % Search for sources with <=Args.MinNdet detections
                Fcand    = ~Fbadf & Fdeltasn & Fsn & Fdet;
                Ndet     = sum(Fcand, 1);
                
                Fndet    = Ndet<=Args.MinNdet; 
                Indet    = find(Fndet);
                Ncand    = numel(Indet);
                                
                if Args.OnlyConsecutive
                    % flag indicating if detections of source are consecutive
                    Fcons    = false(1, Obj(Iobj).Nsrc);
                    MeanJD   = nan(1, Obj(Iobj).Nsrc);
                    for Icand=1:1:Ncand
                        % check that detections are consecutive
                        [ConsList] = tools.find.findListsOfConsecutiveTrue(Fcand(:,Indet(Icand)));
                        if numel(ConsList)==1
                            % all detections are consecutive
                            Fcons(Indet(Icand)) = true;
                            MeanJD(Indet(Icand)) = Args.MeanFun(Obj(Iobj).JD(ConsList{1}), Args.MeanFunArgs{:});
                        %else
                            % non consecutive detections
                        end
                    end
                else
                    % flag indicating if detections of source are consecutive
                    % Ignore consecutive, so setting to Fndet
                    Fcons    = Fndet;
                end
                
                % Return a list of orphans
                Result(Iobj).Ind     = find(Fcons);
                Result(Iobj).Norphan = numel(Result(Iobj).Ind);
                Result(Iobj).Ndet    = Ndet(Result(Iobj).Ind);
                
                % mean orphan JD
                Result(Iobj).JD      = MeanJD(Result(Iobj).Ind);
                
                
                if Result(Iobj).Norphan>0
                    % mean Orphan position
                    Result(Iobj).RA      = Obj(Iobj).SrcData.(Args.FieldRA)(Result(Iobj).Ind);
                    Result(Iobj).Dec     = Obj(Iobj).SrcData.(Args.FieldDec)(Result(Iobj).Ind);

                    % mean Orphan SN
                    Result(Iobj).SN      = Obj(Iobj).SrcData.(Args.FieldSN)(Result(Iobj).Ind);

                    % mean Orphan Mag
                    Result(Iobj).Mag     = Obj(Iobj).SrcData.(Args.FieldMag)(Result(Iobj).Ind);

                    % Orphan PM (if Ndet>1)
                    
                    % Match to GAIA
                    TmpAC = AstroCatalog({[Result(Iobj).RA(:), Result(Iobj).Dec(:)]./RAD}, 'ColNames',{'RA','Dec'}); %, 'ColUnits',{'deg','deg'});
                    [ResM, SelObj, ResInd, CatH] = imProc.match.match_catsHTM(TmpAC, Args.MatchCatName, Args.matchcatsHTMArgs{:});
                    Dist = ResM.getCol('Dist');
                    Nmatch = ResM.getCol('Nmatch');

                    CatH = CatH.selectRows(ResInd.Obj2_IndInObj1);
                    Mags = CatH.getCol(Args.MagCols);

                    Result(Iobj).DistGAIA = Dist(:).';
                    Result(Iobj).N_GAIA   = Nmatch(:).';
                    Result(Iobj).Bp       = Mags(:,1).';
                    Result(Iobj).Rp       = Mags(:,2).';
                    
                end
                
                if Args.DetStreak
                    % search for orpphans on sreaks
                    if Args.StreakNonGAIA
                        UseSrc    = Result.N_GAIA==0;
                    else
                        UseSrc    = [];
                    end
                    
                    ResStreak = imUtil.asteroids.orphansOnStreak(Result.JD, Result.RA, Result.Dec, Args.orphansOnStreakArgs{:}, 'UseSrc',UseSrc);
                    
                    Result(Iobj).StreakInd = ResStreak.StreakInd(:).';
                    Result(Iobj).StreakFit = ResStreak.ResFit;
                end
            end % for Iobj=1:1:Nobj
            
        end
        


    end

    
    methods % plot
        function Result=calcRMS(Obj, Args)
            % calculate rms of a property (field) vs. its mean.
            % Input  : - A MatchedSources object.
            %          * ...,key,val,...
            %            'FieldX' - A cell array of field names. Will chose
            %                   the first field name that appears in the
            %                   Data structure, and its content will be plotted.
            %                   Default is {'MAG_BEST','MAG','MAG_PSF','MAG_APER', 'MAG_APER_3', 'MAG_APER_2'}.
            %            'FieldY' - Like 'FieldX', but for Y-axis (rms).
            %                   If empty, will use rms of FieldX.
            %                   Default is {}.
            %            'UseFlag' - A vector of logicals of sources to
            %                   plot. If empty, plot all. Default is [].
            %            'RemoveFlags' - A cell array of flag names to remove
            %                   from the plot. If empty, show all. Default is {}.
            %            'FactorRMS' - Factor by which to multiply the
            %                   Y-axis. E.g., for units conversion.
            %                   Default is 1.
            %            'MeanFun' - Default is @tools.math.stat.median.
            %            'StdFun' - Default is @tools.math.stat.nanstd.
            %            'MaxMag' - Max mag to use in calculating rms.
            %            'MagInterpEdges' - Mag interpolation points.
            %                   If is empty then do not provide
            %                   iunterpolated mag std.
            %                   Default is (8:0.5:21.5).';
            %            ** Additional parameters available for adding a
            %            noise curve.
            % Output : - A structure array with the following fields:
            %            .MinRMS - Min RMS as calculated in the binned
            %                   plot.
            %            .MagMinRMS - Mag corresponding to min rms.
            % Author : Eran Ofek (Jun 2021)
            % Example: MS = MatchedSources;
            %          MS.addMatrix(rand(100,200),'MAG_PSF');
            %          R=MS.calcRMS

            arguments
                Obj
                Args.FieldX                   = {'MAG_BEST','MAG','MAG_PSF','MAG_APER','MAG_APER_3','MAG_APER_2'};
               
                Args.FieldY                   = {};
                Args.UseFlag                  = [];
                Args.RemoveFlags              = {};
                Args.FieldFlags               = 'FLAGS';
                Args.BitDict                  = BitDictionary;
                Args.FactorRMS                = 1;
                Args.PlotSymbol               = {'k.','MarkerFaceColor','k','MarkerSize',3};
                Args.PlotColor                = 'k';
                Args.BinSize                  = 1;
                Args.DivideErrBySqrtN(1,1) logical = true;
                
                Args.MeanFun function_handle  = @tools.math.stat.nanmedian;
                Args.StdFun function_handle   = @tools.math.stat.nanstd;
                
                Args.MaxMag                   = 18;
                Args.MagInterpEdges           = (8:0.5:21.5).';
                Args.MinNbin                  = 4;  % minimum number of bins required in order to calcaulate min rms.

                % add noise curve
                Args.AperArea                 = pi.*6.^2;
                Args.RN                       = 3.5;
                Args.Gain                     = 1;
                Args.FluxField                = 'FLUX_APER_3';
                Args.StdField                 = 'VAR_IM'; %'STD_ANNULUS';
                Args.IsStd logical            = false;
            end
        
            if ischar(Args.FieldX)
                Args.FieldX = {Args.FieldX};
            end
            
            
            Nobj = numel(Obj);
            [TmpNaN{1:Nobj}] = deal(NaN);
            Result = struct('MinRMS',TmpNaN.', 'MagMinRMS',TmpNaN.', 'B',cell(Nobj,1), 'InterpB',cell(Nobj,1));
            for Iobj=1:1:Nobj
                FN = fieldnames(Obj(Iobj).Data);
                if ~isempty(FN)
                    % search for the first FieldX that appears in FN
                    Ind = find(ismember(Args.FieldX, FN),1);
                    if ~isempty(Ind)
                        FieldX = Args.FieldX{Ind};
                        
                        if isempty(Args.FieldY)
                            FieldY = FieldX;
                        else
                            if ischar(Args.FieldY)
                                Args.FieldY = {Args.FieldY};
                            end
                            Ind = find(ismember(Args.FieldY, FN),1);
                            FieldY = Args.FieldY{Ind};
                        end
                        
                        Mat   = Obj(Iobj).Data.(FieldX);
                        % axis x - e.g., mean mag
                        AxisX = Args.MeanFun(Mat, Obj(Iobj).DimEpoch);
                        
                        if isempty(Args.FieldY)
                            AxisY = Args.StdFun(Mat, [], Obj(Iobj).DimEpoch);
                        else
                            MatY = Obj(Iobj).Data.(FieldY);
                            AxisY = Args.StdFun(MatY, [], Obj(Iobj).DimEpoch);
                        end
                        AxisY = AxisY.*Args.FactorRMS;
                        
                        if ~isempty(Args.RemoveFlags)
                            Obj(Iobj).addSrcData;
                            IndNN          = find(~isnan(Obj(Iobj).SrcData.(Args.FieldFlags)(:)));
                            BitFlag        = false(Obj(Iobj).Nsrc, 1);
                            BitFlag(IndNN) = ~imProc.cat.findBit(Obj(Iobj).SrcData.(Args.FieldFlags)(IndNN), Args.RemoveFlags, [], Args.BitDict);
                            
                            if isempty(Args.UseFlag)
                                Args.UseFlag = true(Obj(Iobj).Nsrc, 1);
                            end
                            Args.UseFlag   = Args.UseFlag(:) & BitFlag(:);
                        end
                        
                        if isempty(Args.UseFlag)
                            CleanAxisX = AxisX;
                            CleanAxisY = AxisY;
                        else
                            CleanAxisX = AxisX(Args.UseFlag);
                            CleanAxisY = AxisY(Args.UseFlag);
                        end
                        
                        if ~all(isnan(CleanAxisX)) || ~all(isnan(CleanAxisY))

                            if ~isempty(Args.BinSize)
                                B = timeSeries.bin.binning([CleanAxisX(:), CleanAxisY(:)], Args.BinSize, [NaN NaN], {'MidBin', @median, @std, @numel});
                                %if Args.DivideErrBySqrtN
                                %    plot.errorxy([B(:,1), B(:,2), B(:,3)./sqrt(B(:,4))],'Marker',Args.BinMarker,'MarkerEdgeColor',Args.BinColor,'MarkerFaceColor',Args.BinColor,'MarkerSize',Args.BinMarkerSize);
                                %else
                                %    plot.errorxy([B(:,1), B(:,2), B(:,3)],'Marker',Args.BinMarker,'MarkerEdgeColor',Args.BinColor,'MarkerFaceColor',Args.BinColor,'MarkerSize',Args.BinMarkerSize);
                                %end
                            end

                            B = B(B(:,1)<Args.MaxMag & B(:,2)>1e-4,:);

                            if size(B,1)>=Args.MinNbin
                                [Result(Iobj).MinRMS, Ib] = min(B(:,2));
                                Result(Iobj).MagMinRMS = B(Ib,1);
                                Result(Iobj).B = B;

                                if ~isempty(Args.MagInterpEdges)
                                    Result(Iobj).InterpB = [Args.MagInterpEdges(:), interp1(B(:,1),B(:,2), Args.MagInterpEdges(:), 'linear','extrap')];
                                end
                            end

                        else
                            Result(Iobj).MinRMS    = NaN;
                            Result(Iobj).MagMinRMS = NaN;
                            Result(Iobj).B         = NaN;
                            Result(Iobj).InterpB   = NaN;
                        end
                    end
                end
            end
            
        end

        function [H, AxisX, AxisY] = plotRMS(Obj, Args)
            % plot rms of a propery (field) vs. its mean.
            % Input  : - A single element MatchedSources object.
            %          * ...,key,val,...
            %            'FieldX' - A cell array of field names. Will chose
            %                   the first field name that appears in the
            %                   Data structure, and its content will be plotted.
            %                   Default is {'MAG_BEST','MAG','MAG_PSF','MAG_APER', 'MAG_APER_3', 'MAG_APER_2'}.
            %            'FieldY' - Like 'FieldX', but for Y-axis (rms).
            %                   If empty, will use rms of FieldX.
            %                   Default is {}.
            %            'UseFlag' - A vector of logicals of sources to
            %                   plot. If empty, plot all. Default is [].
            %            'RemoveFlags' - A cell array of flag names to remove
            %                   from the plot. If empty, show all. Default is {}.
            %            'FactorRMS' - Factor by which to multiply the
            %                   Y-axis. E.g., for units conversion.
            %                   Default is 1.
            %            'PlotSymbol' - A cell array of parameters to pass
            %                   to the plot function.
            %                   Default is
            %                   {'k.','MarkerFaceColor','k','MarkerSize',3}.
            %            'PlotColor' - Symbol color. Default is 'k'.
            %            'BinSize' - Bin size for plotting binned data
            %                   points. If empty, do not plot binned data.
            %                   Default is [].
            %            'DivideErrBySqrtN' - Divide binned plot errors by
            %                   sqrt(N). Default is true.
            %            'BinMarker' - Default is 'o'.
            %            'BinColor' - Default is 'k'.
            %            'BinMarkerSize' - Default is 6.
            %            'XScale' - Default is 'linear'.
            %            'YScale' - Default is 'log'.
            %            'MeanFun' - Default is @tools.math.stat.median.
            %            'StdFun' - Default is @tools.math.stat.nanstd.
            %            'Xlabel' - Default is 'Mean Mag'.
            %            'Ylabel' - Default is 'RMS'.
            %            'FontSize' - Default is 16.
            %            'Interpreter' - Default is 'latex'
            %            ** Additional parameters available for adding a
            %            noise curve.
            % Output : - Handle for data points plot.
            %          - X positions of plotted points.
            %          - Y positions of plotted points.
            % Author : Eran Ofek (Jun 2021)
            % Example: MS = MatchedSources;
            %          MS.addMatrix(rand(100,200),'MAG_PSF');
            %          MS.plotRMS
            %          MS.plotRMS('BinSize',0.1)
            %          MS.plotRMS('FieldX','MAG_BEST','PlotColor','r','PlotSymbol','o','RemoveFlags',{'Saturated','NearEdge'})
           
            arguments
                Obj(1,1)
                Args.FieldX                   = {'MAG_BEST','MAG','MAG_PSF','MAG_APER','MAG_APER_3','MAG_APER_2'};
                Args.FieldY                   = {};
                Args.UseFlag                  = [];
                Args.RemoveFlags              = {};
                Args.FieldFlags               = 'FLAGS';
                Args.BitDict                  = BitDictionary;
                Args.FactorRMS                = 1;
                Args.PlotSymbol               = {'k.','MarkerFaceColor','k','MarkerSize',3};
                Args.PlotColor                = 'k';
                Args.BinSize                  = [];
                Args.DivideErrBySqrtN(1,1) logical = true;
                Args.BinMarker                = 'o';
                Args.BinColor                 = 'k';
                Args.BinMarkerSize            = 6;
                Args.XScale                   = 'linear';
                Args.YScale                   = 'log';
                Args.MeanFun function_handle  = @tools.math.stat.nanmedian;
                Args.StdFun function_handle   = @tools.math.stat.nanstd;
                Args.Xlabel                   = 'Mean Mag';
                Args.Ylabel                   = 'RMS';
                Args.FontSize                 = 16;
                Args.Interpreter              = 'latex';
                
                % add noise curve
                Args.PlotNoiseCurve logical   = false;
                Args.SNField                  = []; %'SN_3'; % if given skip other fields
                Args.AperArea                 = pi.*6.^2;
                Args.RN                       = 3.5;
                Args.Gain                     = 1;
                Args.FluxField                = 'FLUX_APER_3';
                Args.StdField                 = 'VAR_IM'; %'STD_ANNULUS';
                Args.IsStd logical            = false;
            end
        
            if ischar(Args.FieldX)
                Args.FieldX = {Args.FieldX};
            end
            
            
            if ischar(Args.PlotSymbol)
                Args.PlotSymbol = {Args.PlotSymbol};
            end
            FN = fieldnames(Obj.Data);
            % search for the first FieldX that appears in FN
            Ind = find(ismember(Args.FieldX, FN),1);
            FieldX = Args.FieldX{Ind};
            
            if isempty(Args.FieldY)
                FieldY = FieldX;
            else
                if ischar(Args.FieldY)
                    Args.FieldY = {Args.FieldY};
                end
                Ind = find(ismember(Args.FieldY, FN),1);
                FieldY = Args.FieldY{Ind};
            end
            
            Mat   = Obj.Data.(FieldX);
            % axis x - e.g., mean mag
            AxisX = Args.MeanFun(Mat, Obj.DimEpoch);
            
            if isempty(Args.FieldY)
                AxisY = Args.StdFun(Mat, [], Obj.DimEpoch);
            else
                MatY = Obj.Data.(FieldY);
                AxisY = Args.StdFun(MatY, [], Obj.DimEpoch);
            end
            AxisY = AxisY.*Args.FactorRMS;
            
            if ~isempty(Args.RemoveFlags)
                Obj.addSrcData;
                IndNN          = find(~isnan(Obj.SrcData.(Args.FieldFlags)(:)));
                BitFlag        = false(Obj.Nsrc, 1);
                BitFlag(IndNN) = ~imProc.cat.findBit(Obj.SrcData.(Args.FieldFlags)(IndNN), Args.RemoveFlags, [], Args.BitDict);
                
                if isempty(Args.UseFlag)
                    Args.UseFlag = true(Obj.Nsrc, 1);
                end
                Args.UseFlag   = Args.UseFlag(:) & BitFlag(:);
            end
            
            if isempty(Args.UseFlag)
                H = plot(AxisX, AxisY, Args.PlotSymbol{:});
            else
                H = plot(AxisX(Args.UseFlag), AxisY(Args.UseFlag), Args.PlotSymbol{:});
            end
            H.Color = Args.PlotColor;
            
            if ~isempty(Args.BinSize)
                % add bins to plot
                hold on;
                
                B = timeSeries.bin.binning([AxisX(:), AxisY(:)], Args.BinSize, [NaN NaN], {'MidBin', @mean, @std, @numel});
                if Args.DivideErrBySqrtN
                    plot.errorxy([B(:,1), B(:,2), B(:,3)./sqrt(B(:,4))],'Marker',Args.BinMarker,'MarkerEdgeColor',Args.BinColor,'MarkerFaceColor',Args.BinColor,'MarkerSize',Args.BinMarkerSize);
                else
                    plot.errorxy([B(:,1), B(:,2), B(:,3)],'Marker',Args.BinMarker,'MarkerEdgeColor',Args.BinColor,'MarkerFaceColor',Args.BinColor,'MarkerSize',Args.BinMarkerSize);
                end
                
                hold off;
            end
            
            Hx = xlabel(Args.Xlabel);
            Hx.FontSize = Args.FontSize;
            Hx.Interpreter = Args.Interpreter;
            Hy = ylabel(Args.Ylabel);
            Hy.FontSize = Args.FontSize;
            Hy.Interpreter = Args.Interpreter;
            
            % plot noise curve
            if Args.PlotNoiseCurve
                Obj.addSrcData;
                SN = Obj.SrcData.(Args.FluxField)./sqrt(Obj.SrcData.(Args.FluxField).*Args.Gain + Args.AperArea.*Obj.SrcData.VAR_IM + Args.AperArea.*Args.RN.^2);
                SN = SN(:);
                MagVec = Obj.SrcData.MAG_APER_3(:);
                FlagNN = ~isnan(SN);
                B = timeSeries.bin.binning([MagVec(FlagNN),1.086./SN(FlagNN)+0.0008],0.5,[10 18]);
                hold on;
                semilogy(B(:,1),B(:,3),'r-')
                
                
                
%                 if ~isempty(Args.SNField)
%                     [SNField] = getFieldNameDic(Obj, Args.SNField);
%                     SN        = median(Obj.Data.(SNField),1,'omitnan');
%                 else
%                     % S/N is not provided - calc from other fields
%                    [FluxField] = getFieldNameDic(Obj, Args.FluxField);
%                    [StdField]  = getFieldNameDic(Obj, Args.StdField);
%                 
%                    Flux   = median(Obj.Data.(FluxField),1,'omitnan');
%                    Std    = median(Obj.Data.(StdField),1,'omitnan');
%                    if Args.IsStd
%                        Var = Std.^2;
%                    else
%                        Var = Std;
%                    end
%                    SN = Flux./sqrt(Args.AperArea.*Var.*Args.Gain + Flux.*Args.Gain + Args.AperArea.*Args.RN.^2);
%                 end
%                 
%                 FlagNN = ~isnan(AxisX) & ~isnan(SN);
%                 VecX   = AxisX(FlagNN);
%                 SN     = SN(FlagNN);
%                 
%                 B=timeSeries.bin.binning([VecX(:), 1.086./SN(:)],0.5,[NaN NaN],{'MidBin',@tools.math.stat.nanmedian,@numel});
%                 FlagNN = ~isnan(B(:,2));
%                 B = B(FlagNN,:);
%                 hold on;
%                 plot(B(:,1), B(:,2),'k-')
                
            end
            Hgca = gca;
            Hgca.XScale = Args.XScale;
            Hgca.YScale = Args.YScale;
            
        end
        
        function H = plotRMSint(Obj, Args)
            % plot rms vs. magnitude with interactive selection of stars
            %   Run plotRMS and allow the user to interactively select
            %   sources, plot their light curves and power spectrum.
            %   In the rms vs. mag plot the following colors are used:
            %       black - all
            %       red - NearEgge or Overlap flags.
            %       blue - NaN or Negative flags.
            %       yellow - Cosmic ray flags.
            %       green - Saturated flag.
            % Input  : - A single element MatchedSources object.
            %          * ...,key,val,...
            %            'FieldX' - A cell array of field names. Will chose
            %                   the first field name that appears in the
            %                   Data structure, and its content will be plotted.
            %                   Default is {'MAG','MAG_PSF','MAG_APER', 'MAG_APER_3', 'MAG_APER_2'}.
            %            'plotRMSArgs' - A cell array of additional
            %                   arguments to pass to plotRMS.
            %                   Default is {}.
            %            'MAG_LC' - Magnitude column to use while plotting
            %                   the light curve.
            %                   Default is {'MAG_PSF'}.
            %            'PropFlags' - Default is 'FLAGS'.
            %            'BitDic' - A BitDictionary object.
            %                   Default is BitDictionary.
            %            'UnitsLC' - Time units for LC. Default is 's'.
            % Output : null.
            % Author : Eran Ofek (Jan 2023)
            % Example: MS.plotRMSint

            arguments
                Obj(1,1)

                Args.FieldX                   = {'MAG','MAG_PSF','MAG_APER','MAG_APER_3','MAG_APER_2'};
                Args.plotRMSArgs cell         = {};
                
                Args.MAG_LC                   = {'MAG_PSF'};
                Args.PropFlags                = 'FLAGS';

                Args.BitDic                   = BitDictionary;
                Args.UnitsLC                  = 's';
            end


            Tmp = Obj.combineFlags('FlagsNameDic',Args.PropFlags);
            CombFlags = Tmp.(Args.PropFlags);

            FlagEdge = searchFlags(Obj, 'FlagsList',{'NearEdge','Overlap'}, 'UseSrcData',true);
            FlagSat  = searchFlags(Obj, 'FlagsList',{'Saturated'}, 'UseSrcData',true);
            FlagBad  = searchFlags(Obj, 'FlagsList',{'NaN','Negative'}, 'UseSrcData',true);
            FlagCR   = searchFlags(Obj, 'FlagsList',{'CR_DeltaHT','CR_Laplacian','CR_Streak'}, 'UseSrcData',true);

            [Hd, XP, YP] = Obj.plotRMS('FieldX',Args.FieldX, Args.plotRMSArgs{:});
            Ha = gca;
            Hf = gcf;
            title('rms vs. mag.')
            hold on;
            plot(XP(FlagEdge), YP(FlagEdge), 'r.','MarkerSize',3)
            plot(XP(FlagSat), YP(FlagSat), 'g.','MarkerSize',3)
            plot(XP(FlagBad), YP(FlagBad), 'b.','MarkerSize',3)
            plot(XP(FlagCR), YP(FlagCR), 'y.','MarkerSize',3)

            Hlc = [];
            Hps = [];
            Cont = true;
            while Cont

                fprintf('Select source in the rms vs. mag plot\n');
                figure(Hf);
                
                
                [Res,FigH,Data,Nearest] = plot.getInteractive(Ha, 'mouse', 'DistAxis','scale', 'DataInd','end');
                [JD, Mag] = getLC_ind(Obj, Nearest.Ind, Args.MAG_LC);
    
                if isempty(Hlc)
                    Hlc = figure;
                    title('Light Curve');
                    H = xlabel(sprintf('Time [%s]', Args.UnitsLC));
                    H.FontSize = 18;
                    H.Interpreter = 'latex';
                    H = ylabel('Magnitude');
                    H.FontSize = 18;
                    H.Interpreter = 'latex';
                else
                    figure(Hlc);
                    clc;
                end

                Time = convert.timeUnits('day', Args.UnitsLC, JD-min(JD));
                plot(Time, Mag, 'o')
                [Obj.Data.BACK_ANNULUS(:,Nearest.Ind), Obj.Data.FLAGS(:,Nearest.Ind)]
    
                Ans = input('Click: q-quit; p-ps; other-continue : ','s');
                switch lower(Ans)
                    case 'p'
                        PS = timeSeries.period.period([Time, Mag]);
                        if isempty(Hps)
                            Hps = figure;
                            title('Power Spectrum');
                            H = xlabel(sprintf('Frequency [1/%s]', Args.UnitsLC));
                            H.FontSize = 18;
                            H.Interpreter = 'latex';
                            H = ylabel('Power');
                            H.FontSize = 18;
                            H.Interpreter = 'latex';
                        else
                            figure(Hps);
                            clc;
                        end
                        plot(PS(:,1),PS(:,2));
                    case 'q'
                        Cont = false;
                    otherwise
                        % continue
                end
            end

            close(Hf);
            close(Hlc);
            close(Hps);
        end

        function Fig = plotLC(Obj, IndSrc, Args)
            % Plot LC of individual source in MatchedSources object.
            % Input  : - A single MatchedSources object.
            %          - Index of source (colum index) in the
            %            MatchedSources Data matrices.
            %          * ...,key,val,...
            %            'SubPlot' - A logical indicating if to use
            %                   subplot (true), or regular plot (false).
            %                   Default is false.
            %            'MagField' - Magnitude field name to display.
            %                   Default is 'MAG_BEST'.
            %            'UnitsTime' - Time units in MatachedSources JD.
            %                   Default is 'day'.
            %            'DispUnitsTime' - xlabel plot time units.
            %                   Default is 'min'.
            %            'SubT0' - Substrcat minimum time in time axis.
            %                   Default is true.
            %            'BD' - A BitDictionary object.
            %                   Default is BitDictionary.
            %            'FlagsField' - FLAGS field in the MatchedSources
            %                   Data struct. Default is 'FLAGS'.
            %            'DefaultSymbol' - Plot default symbols.
            %                   Default is {'ko','MarkerFaceColor','k','MarkerSize',4}
            %            'ListFlags' - Cell array of FLAGS names and their
            %                   corresponding plot symbols.
            %                   Default is {'Saturated',{'b^'}; ...
            %                               'NaN',{'r>'}; ...
            %                                'Negative',{'rv'}; ...
            %                                'CR_DeltaHT',{'b<'}}
            % Output : - Figure handle.
            % Author : Eran Ofek (May 2024)
            % Example: Cand(I).plotLC(Cand(I).IndSrc)
            

            arguments
                Obj(1,1)
                IndSrc

                Args.SubPlot logical       = false;
                Args.FigN                  = 1;

                Args.MagField              = 'MAG_BEST';
                Args.UnitsTime             = 'day';
                Args.DispUnitsTime         = 'min';
                Args.SubT0 logical         = true;

                Args.BD                    = BitDictionary;
                Args.FlagsField            = 'FLAGS';
                Args.DefaultSymbol         = {'ko','MarkerFaceColor','k','MarkerSize',4};
                Args.ListFlags             = {'Saturated',{'b^'}; ...
                                              'NaN',{'r>'}; ...
                                              'Negative',{'rv'}; ...
                                              'CR_DeltaHT',{'b<'}};
            end

            JD = Obj.JD;
            if Args.SubT0
                JD = JD - min(JD);
            end
            Time = convert.timeUnits(Args.UnitsTime, Args.DispUnitsTime, JD);

            if Args.SubPlot
                subplot(2,2, Args.FigN);
                Fig = Args.FigN;
                cla;
                box on;
            else
                %Fig=figure(Args.FigN);
                %cla;
                %box on;
            end

            Nflag = size(Args.ListFlags,1);
            FlagPlot = false(Obj.Nepoch, Nflag);
            for Iflag=1:1:Nflag
                VecFlag = Obj.Data.(Args.FlagsField)(:,IndSrc);
                VecFlag(isnan(VecFlag)) = 0;
                FlagPlot(:,Iflag) = Args.BD.findBit(VecFlag, Args.ListFlags(Iflag,1), 'Method','any');

                plot(Time(FlagPlot(:,Iflag)), Obj.Data.(Args.MagField)(FlagPlot(:,Iflag),IndSrc))
                hold on;

            end

            FlagG = all(~FlagPlot, 2);
            plot(Time(FlagG), Obj.Data.(Args.MagField)(FlagG,IndSrc), Args.DefaultSymbol{:});

            
            %plot(Time, Obj.MS.Data.(Args.MagField)(:,IndSrc))
            plot.invy;

            H = xlabel(sprintf('Time [%s]',Args.DispUnitsTime));
            H.FontSize = 18;
            H.Interpreter = 'latex';
            H = ylabel('Magnitude');
            H.FontSize = 18;
            H.Interpreter = 'latex';

            hold off;



        end


        % get LC by source index
        function [JD, LC, Ind] = getLC_nearest(Obj, RA, Dec, SearchRadius, Args)
            % Get LC and data of nearest source to some coordinates.
            % Input  : - self.
            %          - RA
            %          - Dec
            %          - Search Radius. Default is 3.
            %          * ...,key,val,...
            %            'Props' - Properties to put in output LC.
            %                   Default is ["RA","Dec","MAG_PSF","MAGERR_PSF"]
            %            'SearchRadiusUnits' - SearchRadius units.
            %                   Default is 'arcsec'.
            %            'InCooUnits' - Input RA/Dec units.
            %                   Default is 'deg'.
            %            'CooUnits' - Coordinates units in the Data matrix.
            %                   Default is 'deg'.
            %            'FieldRA' - Field name containing the R.A.
            %                   Default is 'RA'.
            %            'FieldDec' - Field name containing the Dec.
            %                   Default is 'Dec'.
            % Output : - Column vector of JD
            %          - LC with columns as indicated in 'Props'.
            %          - Ind stryucture (output of coneSearch).
            % Author : Eran Ofek (Jun 2025)
            % Example: MS.getLC_nearest(RA,Dec)

            arguments
                Obj(1,1)
                RA
                Dec
                SearchRadius   = 3;
                Args.Props                   = ["RA","Dec","MAG_PSF","MAGERR_PSF"];
                Args.SearchRadiusUnits       = 'arcsec';
                Args.InCooUnits              = 'deg';   % 'deg' | 'rad'
                Args.CooUnits                = 'deg';   % 'deg' | 'rad'
                Args.FieldRA                 = 'RA';
                Args.FieldDec                = 'Dec';
            end


            Ind=Obj.coneSearch(RA, Dec, SearchRadius, 'SearchRadiusUnits',Args.SearchRadiusUnits,...
                                                  'InCooUnits',Args.InCooUnits,...
                                                  'CooUnits',Args.CooUnits,...
                                                  'FieldRA',Args.FieldRA,...
                                                  'FieldDec',Args.FieldDec);


            JD = Obj.JD;
            if isempty(Ind.Ind)
                LC = [];
            else
                [~,I] = min(Ind.Dist);
                Isrc  = Ind.Ind(I);

                Nprop = numel(Args.Props);
                LC    = nan(numel(JD),Nprop);
                for Iprop=1:1:Nprop
                    LC(:,Iprop) = Obj.Data.(Args.Props{Iprop})(:,Isrc);
                end

            end


        end

        function [JD, Mag, Err] = getLC_ind(Obj, Ind, FieldMag, FieldMagErr)
            % get the LC [JD, Mag] of a source by its index (column number)
            % Input  : - A single-element MatchedSources object
            %          - The index/s of the source in the matched matrix
            %            (i.e., column number).
            %          - A dictionary cell array of field names to search
            %            in the MatchedSources.Data (return the first
            %            exitsing field).
            % Output : - JD vector.
            %          - Mag (or selected field) vector/array for the selected
            %            sources.
            %          - Mag error.
            % Author : Eran Ofek (Jul 2021)
            % Example: MS = MatchedSources;
            %          MS.addMatrix(rand(100,200),'FLUX')
            %          MS.addMatrix({rand(100,200), rand(100,200), rand(100,200)},{'MAG','X','Y'})
            %          [JD, Mag] = getLC_ind(MS, [2 3], {'FLUX'})
            
            arguments
                Obj(1,1) MatchedSources
                Ind
                FieldMag             = AstroCatalog.DefNamesMag;
                FieldMagErr          = {'MAGERR_PSF'};
            end
            
            Obj.bestMag;
            [~, NameMag] = tools.cell.strNameDict2ind(FieldMag, Obj.Fields);
            [~, NameErr] = tools.cell.strNameDict2ind(FieldMagErr, Obj.Fields);
            JD  = Obj.JD;
            Mag = Obj.Data.(NameMag)(:,Ind);
            Err = Obj.Data.(NameErr)(:,Ind);
        end
        
        % index from position
        function [Result] = coneSearch(Obj, RA, Dec, SearchRadius, Args)
            % search sources in MatchedSource object by RA/Dec
            % Input  : - A MatchedSources object.
            %          - R.A.
            %          - Dec.
            %          - Search radius. Default is 3.
            %          * ...,key,val,...
            %            'SearchRadiusUnits' - SearchRadius units.
            %                   Default is 'arcsec'.
            %            'InCooUnits' - Input RA/Dec units.
            %                   Default is 'deg'.
            %            'CooUnits' - Coordinates units in the Data matrix.
            %                   Default is 'deg'.
            %            'FieldRA' - Field name containing the R.A.
            %                   Default is 'RA'.
            %            'FieldDec' - Field name containing the Dec.
            %                   Default is 'Dec'.
            %            'MeanFun' - Mean function to apply over columns.
            %                   Default is @tools.math.stat.nanmedian
            %            'MeanFunArgs' - A cell array of additional
            %                   arguments to pass to 'MeanFun' after the
            %                   Dim argument. Default is {}.
            % Output : - A structure array (element per MatchedSource
            %            object element) with the following fields:
            %            .Ind - Indices of sources found withing search radius.
            %            .Flag - Flag of logicals of found sources.
            %            .Dist - Angular distance [rad] between found sources and
            %                   search position.
            %            .Nsrc - Number of sources found.
            % Author : Eran Ofek (Mar 2022)
            % Example: MS = MatchedSources;
            %          MS.addMatrix({rand(100,200), rand(100,200), rand(100,200)},{'MAG','RA','Dec'})
            %          [Result] = coneSearch(MS, 0.5,0.5,100);
            
            arguments
                Obj
                RA
                Dec
                SearchRadius                 = 3;
                Args.SearchRadiusUnits       = 'arcsec';
                Args.InCooUnits              = 'deg';   % 'deg' | 'rad'
                Args.CooUnits                = 'deg';   % 'deg' | 'rad'
                Args.FieldRA                 = 'RA';
                Args.FieldDec                = 'Dec';
                Args.MeanFun function_handle = @tools.math.stat.nanmedian;
                Args.MeanFunArgs cell        = {};
            end
            
            Obj = addSrcData(Obj, Args.FieldRA,  [], 'MeanFun',Args.MeanFun, 'MeanFunArgs',Args.MeanFunArgs);
            Obj = addSrcData(Obj, Args.FieldDec, [], 'MeanFun',Args.MeanFun, 'MeanFunArgs',Args.MeanFunArgs);
            
            RA  = convert.angular(Args.InCooUnits, 'rad', RA);
            Dec = convert.angular(Args.InCooUnits, 'rad', Dec);
            
            SearchRadius = convert.angular(Args.SearchRadiusUnits, 'rad', SearchRadius);

            Nobj   = numel(Obj);
            Result = struct('Flag',cell(size(Obj)), 'Ind',cell(size(Obj)), 'Dist',cell(size(Obj)));
            for Iobj=1:1:Nobj
                MeanRA  = convert.angular(Args.CooUnits, 'rad', Obj(Iobj).SrcData.(Args.FieldRA));
                MeanDec = convert.angular(Args.CooUnits, 'rad', Obj(Iobj).SrcData.(Args.FieldDec));
                
                Dist = celestial.coo.sphere_dist_fast(RA, Dec, MeanRA, MeanDec);
                Result(Iobj).Flag = Dist<SearchRadius;
                Result(Iobj).Ind  = find(Result(Iobj).Flag);
                Result(Iobj).Dist = Dist(Result(Iobj).Flag);
                Result(Iobj).Nsrc = sum(Result(Iobj).Flag);
            end

        end
        
        % plot LC by source index
        
        % plot LC by source position

        % search moving source
        function Result = epochCooSearch(Obj, Pos, Args)
            % Search for epoch-dependent coordinates in MatchedSources object.
            %   Given a table with coordinates, interpolate this table into
            %   the MatchedSources epochs, and in each epoch search for the
            %   nearest object.
            % Input  : - A single element MatchedSources object.
            %          - Either an Astrocatalog object with JD,RA,Dec
            %            columns or a matrix of [JD, RA, Dec].
            %          * ...,key,val,...
            %            'MaxDist' - Max dist for source selection.
            %                   will select the nearest source within this
            %                   distance. If doesn't exist, then return NaN
            %                   entry. Default is 10.
            %            'MaxDistUnits' - MaxDist units. Default is 'arcsec'.
            %            'Interp' - A logical indicating if to interpolate
            %                   the 2nd input argument (Pos) onto the times
            %                   of the MatchedSources epochs.
            %                   Default is true.
            %            'InterpCooArgs' - A cell array of additional
            %                   arguments to pass to AstroCatalog/interpCoo.
            %                   Default is {}.
            %            'ColJD' - JD column name in the Pos table.
            %                   Default is 'JD'.
            %            'ColRA' - RA column name in the Pos table and also
            %                   the MatchedSources object. Default is 'RA'.
            %            'ColDec' - Like ColRA, but for Dec.
            %                   Default is 'Dec'.
            %            'PosUnits' - If Pos is in a matrix format than
            %                   this is the units in the Pos table.
            %                   Default is 'rad'.
            %            'DataUnits' - Units of RA/Dec in the
            %                   MatchedSources object. Will be used only if
            %                   not provided in the MatchedSources Units
            %                   property.
            %                   Default is 'rad'.
            % Output : - A structure with the following fields:
            %            .Ind - Index of source in each epoch.
            %                   NaN if not found.
            %            .Dist - Dist [rad] of moving coordinates to
            %                   nearest soiurce. NaN if not found.
            %            .Ncand - Number of candidates matched within
            %                   search radius.
            % Author : Eran Ofek (Sep 2023)
            % Example: [Cat]=celestial.SolarSys.jpl_horizons('ObjectInd','9804','StartJD',celestial.time.julday([14 6 2018]),'StopJD',  celestial.time.julday([20 6 2018]));
            %          MS = MatchedSources;
            %          MS.Data.RA = rand(100,1000);
            %          MS.Data.Dec = rand(100,1000);
            %          MS.Data.RA(1,1)  = Cat.Catalog(1,2);
            %          MS.Data.Dec(1,1) = Cat.Catalog(1,3);
            %          MS.JD = Cat.Catalog(1,1)+(0:1:99).';
            %          R = MS.epochCooSearch(Cat);

            arguments
                Obj(1,1)
                Pos
                Args.MaxDist             = 10;
                Args.MaxDistUnits        = 'arcsec';
                Args.Interp logical      = true;
                Args.InterpCooArgs cell  = {};
                Args.ColJD               = 'JD';
                Args.ColRA               = 'RA';
                Args.ColDec              = 'Dec';
                Args.PosUnits            = 'rad'; % only for matrix input
                Args.DataUnits           = 'rad'; % only if 'Units' fireld doesn't exist
            end

            if isempty(Obj.JD)
                error('movingSearch function requires populated JD property')
            end

            if ~isa(Pos, 'AstroTable') && ~isa(Pos, 'AstroCatalog')
                % assume Pos contains [JD, RA, Dec]
                Pos = AstroCatalog({Pos}, 'ColNames',{'JD','RA','Dec'}, 'ColUnits',Args.ColUnits);
            end
            
            MaxDistRad = convert.angular(Args.MaxDistUnits, 'rad', Args.MaxDist); % [radian]
            
            if Args.Interp
                InterpPos = Pos.interpCoo(Obj.JD, Args.InterpCooArgs{:});
            else
                InterpPos = Pos;
            end

            [RA, Dec] = getLonLat(InterpPos, 'rad');
            
            try
                if isempty(Obj.Units.(Args.ColRA))
                    Units = Args.DataUnits;
                else
                    Units = Obj.Units.(Args.ColRA);
                end
            catch
                Units = Args.DataUnits;
            end
            ConvFactor = convert.angular(Units, 'rad');
            
            % search object in each epoch:
            % Ind = VO.search.search_sortedlat_multi(Cat,0.5,0.5,0.01)
            Result.Ind   = nan(Obj.Nepoch,1);
            Result.Dist  = nan(Obj.Nepoch,1);
            Result.Ncand = zeros(Obj.Nepoch,1);
            for Iep=1:1:Obj.Nepoch
                Dist = celestial.coo.sphere_dist_fast(RA(Iep), Dec(Iep), Obj.Data.(Args.ColRA)(Iep,:).*ConvFactor, Obj.Data.(Args.ColDec)(Iep,:).*ConvFactor);
                [MinDist, MinDistInd] = min(Dist);
                if MinDist<MaxDistRad
                    Result.Ind(Iep)    = MinDistInd;
                    Result.Dist(Iep)   = MinDist;
                    Result.Ncand(Iep)  = sum(Dist<MaxDistRad);
                end
            end
            
        end
    end
    
    methods (Static) % unitTest
        Result = unitTest()
            % unitTest for MatchedSources class
                    
    end
end
