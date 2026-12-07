function [MS1s, Flags] = genLC(RA, Dec, Args)
    % Generated relative photometric LCs for a field.
    %   Search the visits covering a position in the visit DB table, load
    %   their merged MergedMat files (one crop of one camera per visit),
    %   merge them by coordinates into one MatchedSources object, remove
    %   flagged points, calibrate each magnitude field by a zero point per
    %   epoch (lcUtil.zp_meddiff) and SysRem, and drop bad epochs.
    % Input  : - J2000 RA [deg], or Table of visit images, or a
    %            MatchedSources object.
    %          - J2000.0 Dec [deg].
    %          * ...,key,val,... 
    %            'FieldID' - Keep only visits of this field ID. [] for all.
    %                   Default is [].
    %            'CamNum' - Keep only visits of this camera. [] for all.
    %                   Default is 1.
    %            'CropID' - Keep only visits of this crop. [] for all.
    %                   Default is [].
    %            'TableName' - Visit table: "last.visit_images", or a v1
    %                   table of the last1 DB, e.g. "last1.image_visit".
    %                   Default is "last.visit_images".
    %            'RangeJD' - [JDmin JDmax] of the visits. Default is [] (all).
    %            'searchVisitsByCooArgs' - Cell array of additional arguments
    %                   to pipeline.last.queryDB.searchVisitsByCoo.
    %                   Default is {}.
    %            'BasePath' - Base path(s) of the archive, passed to
    %                   pipeline.last.queryDB.table2path. [] for its
    %                   defaults. Default is [].
    %            'Fields' - Data fields read from the MergedMat files
    %                   (must include 'JD'). [] reads all.
    %                   Default is {'JD','RA','Dec','MAG_APER_2','MAG_APER_3',
    %                   'MAG_PSF','MAGERR_PSF','FLAGS','X2','FLUX_APER_3'}.
    %            'MaxDist' - Keep only sources within this distance of the
    %                   searched position before merging (needs numeric
    %                   RA/Dec). Default is Inf (all sources).
    %            'MaxDistUnits' - Units of 'MaxDist'. Default is 'arcmin'.
    %            'MinRMS' - Use only MatchedSources elements (visits) whose
    %                   minimal RMS of MAG_APER_3 is below this. Default is 0.01.
    %            'MinNotNanFrac' - Keep sources measured in at least this
    %                   fraction of epochs. Default is 0.1.
    %            'UseMagMinRMS' - Keep only sources fainter than the
    %                   magnitude of minimal RMS. Default is false.
    %            'Nsysrem' - Number of SysRem passes (0 - none). SysRem is
    %                   applied to the quiet stars only; the other stars
    %                   (variables, the target) keep the zero-point
    %                   calibration. Default is 2.
    %            'SysremQuietRatio' - A star is quiet if the std of its
    %                   residuals is at most this times the typical RMS of
    %                   stars of its magnitude. Inf - all stars. Only the
    %                   stars quiet in all MagField are used by the cut of bad
    %                   epochs (mean chi^2 per epoch >= 3). Default is 3.
    %            'SysremExcludeRadius' - Stars within this radius [arcsec]
    %                   of the searched position are never quiet, i.e.
    %                   not detrended (0 - none). Default is 10.
    %            'SysremMinQuiet' - If fewer quiet stars remain, SysRem is
    %                   applied to all stars (with a warning). Default is 20.
    %            'MagField' - Magnitude fields to calibrate.
    %                   Default is {'MAG_APER_3','MAG_PSF'}.
    %            'GeoCoo' - Observatory [Lon Lat] [deg] for the air mass.
    %                   Default is [35.0407331 30.0529838].
    %            'AddExtColor' - Add the external (GAIA) magnitude and color.
    %                   Default is true.
    %            'AddAM' - Add the air mass and parallactic angle.
    %                   Default is true.
    %            'MaxDAper' - Flag BadDAper is set when the median of
    %                   MAG_APER_3-MAG_APER_2 is below this. Default is -0.2.
    %            'MinNeighFlux' - Flag BadNeighFlux is set when the
    %                   flux-weighted neighbour sum is above this.
    %                   Default is 0.001.
    %            'IsBadFlags' - FLAGS bits that set a point to NaN.
    %                   Default is {'Saturated', 'NearEdge'}.
    %            'DB' - A db.Db object. If empty, one is created.
    %                   Default is [].
    %            'SelectBestField' - Use only visits of the first standard
    %                   field (1..1784) when FieldID is empty. Default is false.
    % Output : - A MatchedSources object with the calibrated light curves
    %            of all selected sources; MAG_BEST is the best of 'MagField'.
    %          - Structure of per-source flags:
    %            .Quiet - [Nmagf x Nsrc] logical, quiet stars for MagField(I)
    %                   (see 'SysremQuietRatio').
    %            .SysremApplied - [Nmagf x Nsrc] logical, true where SysRem
    %                   was applied to the source for MagField(I).
    %            Computed only if this output is requested:
    %            .BadNeighFlux - Bright neighbour within a few arcsec.
    %            .BadDAper - Aperture magnitudes suggest an extended or
    %                   blended source.
    % Author : Eran Ofek (2025 May) 
    % Example:
    % MS1s = pipeline.last.queryDB.genLC(88.1157006,15.8858523,'FieldID','WD0549');
    % MS2s = pipeline.last.queryDB.genLC(274.654678,+30.923869,'FieldID','Nagi1b','CamNum',1)
    % MS3s = pipeline.last.queryDB.genLC(117.248162870746,31.4201026297819,'FieldID','1346','CamNum',3)
    % MS3s = pipeline.last.queryDB.genLC(64.2218833203206,    26.4047462995035,'FieldID','1254','CamNum',3)
    % MS3s = pipeline.last.queryDB.genLC(119.720893587354 ,   16.2792466747635,'FieldID','1097','CamNum',1)
    % MS3s = pipeline.last.queryDB.genLC(107.857988831646  ,  44.0678803271926,'FieldID','1489','CamNum',2)
    % MS3s = pipeline.last.queryDB.genLC(60.2176197876583  ,  34.0772710251479 ,'FieldID','MasterOT','CamNum',4)
    % MS3s = pipeline.last.queryDB.genLC(60.2176197876583  ,  34.0772710251479 ,'FieldID','MasterOT','CamNum',4)
    % MS3s = pipeline.last.queryDB.genLC(236.236624284269 ,   45.2560870113117  ,'FieldID','1513','CamNum',4)
    % % v1 DB (last1), DQ Her, June 2026, camera 1:
    % MS = pipeline.last.queryDB.genLC(271.876044,45.859052,'TableName',"last1.image_visit",'FieldID',"DQHer",'CamNum',1,'CropID',14,'RangeJD',[2461192.5 2461222.5],'MaxDist',20);
    %
    % RA=233.970883040643; Dec=-14.22005886708; FieldID='686'; CamNum=1; CropID=2;  % HP Lib
    % RA=212.952668267765; Dec=-18.584465563234; FieldID='213-18'; CamNum=2; CropID=5;  %
    % RA=67.4798599922836; Dec=34.7928892561292; FieldID='1335'; CamNum=4; CropID=22;   % cand - one eclipse
    % RA=64.2218415434159; Dec=26.404713118121; FieldID='1254'; CamNum=2; CropID=5; % new var % new -brighning /many / interesting
    % RA=182.925919255858; Dec=38.3066889437051; FieldID='1338.WDM4'; CamNum=2; CropID=14; % new / possible 22.545888 min period, but phase...
    % RA=178.083291666667; Dec=2.80400; 
    % RA=151.49625;        Dec=22.8256388888889; FieldID='151+23'; CamNum=1;  CropID=10;
    % RA=125.66475;      RA=  Dec=30.8158861111111; FieldID='1347';  CamNum=2; CropID=20;
    % MS = pipeline.last.queryDB.genLC(RA,Dec,'FieldID',FieldID,'CamNum',CamNum,'CropID',CropID); 
    % R=MS.coneSearch(RA,Dec);
    % JD = MS.JD;
    % LC=MS.Data.MAG_BEST(:,R.Ind);
    % IN = celestial.INPOP.init;
    % BJD = celestial.time.barycentricJD(JD,RA./RAD,Dec./RAD,'GeoPos',[35./RAD, 30./RAD, 415], 'INPOP',IN);
    % Freq = timeSeries.period.getFreq(BJD, 'MaxFreq',1440);
    % [PS]=timeSeries.period.period([BJD, LC], Freq);
    % MS.plotLC(R.Ind);
    % plot(PS(:,1), PS(:,2))
    % [MaxPS,MaxI] = max(PS(:,2));
    % F = timeSeries.fold.folding([JD,LC],1./Freq(MaxI));
    % plot(F(:,1), F(:,2),'o')
    % B=timeSeries.bin.binning(F,0.05,[0 1]);
    % hold on; plot(B(:,1),B(:,3),'o')

    arguments
        RA
        Dec                    = [];
        Args.FieldID           = []; %"WD0549";
        Args.CamNum            = 1;
        Args.CropID            = [];

        Args.MinRMS            = 0.01;
        Args.MinNotNanFrac     = 0.1; %0.95;
        Args.UseMagMinRMS      = false;
        Args.Nsysrem           = 2;

        Args.MagField          = {'MAG_APER_3','MAG_PSF'};
        Args.GeoCoo            = [35.0407331 30.0529838];
        Args.AddExtColor       = true;
        Args.AddAM             = true;
        
        Args.MaxDAper          = -0.2;
        Args.MinNeighFlux      = 0.001;

        Args.IsBadFlags        = {'Saturated', 'NearEdge'};

        Args.DB                = [];
        Args.SelectBestField   = false;

        Args.TableName         = "last.visit_images";
        Args.RangeJD           = [];
        Args.searchVisitsByCooArgs cell = {};
        Args.BasePath          = [];
        Args.Fields            = {'JD','RA','Dec','MAG_APER_2','MAG_APER_3','MAG_PSF','MAGERR_PSF','FLAGS','X2','FLUX_APER_3'};
        Args.MaxDist           = Inf;
        Args.MaxDistUnits      = 'arcmin';

        Args.SysremQuietRatio  = 3;
        Args.SysremExcludeRadius = 10;
        Args.SysremMinQuiet    = 20;
    end


    


    RAD = 180./pi;

    MagField = Args.MagField;

    if isa(RA, 'MatchedSources')
        MS = RA;

    else

        


        if istable(RA)
            TmpT = RA;
        else
            TmpT =pipeline.last.queryDB.searchVisitsByCoo(RA, Dec, 'QueryMethod','radec','DB',Args.DB,...
                                                          'TableName',Args.TableName, 'RangeJD',Args.RangeJD,...
                                                          Args.searchVisitsByCooArgs{:});

            [RA, Dec]=celestial.convert.cooResolve(RA, Dec);

            if Args.SelectBestField && isempty(Args.FieldID)

                TT = TmpT{1};

                AllFields = string(1:1:1784).';

                Ind = find(ismember(TT.fieldid, AllFields, 'rows'));
                FieldID = TT.fieldid(Ind(1));
                Flag = startsWith(TT.fieldid, FieldID);
                TT   = TT(Flag,:);
            end

        end


        if isempty(Args.FieldID)
            TT = TmpT{1};
        else
            Flag = TmpT{1}.fieldid == Args.FieldID;
            TT   = TmpT{1}(Flag,:);
        end
    
        if ~isempty(Args.CamNum)
            Flag = TT.camnum == Args.CamNum;
            TT   = TT(Flag,:);
        end

        if ~isempty(Args.CropID)
            Flag = TT.cropid == Args.CropID;
            TT   = TT(Flag,:);
        end
        

        MS=pipeline.last.queryDB.loadProducts(TT,'merged','MergedMat', 'Fields',Args.Fields,...
                                              'table2pathArgs',{'BasePath',Args.BasePath}); 
    end

    % keep only sources near the searched position
    if isfinite(Args.MaxDist)
        if ~isnumeric(RA) || ~isnumeric(Dec) || isempty(Dec)
            error('genLC:MaxDist', 'MaxDist needs a numeric RA/Dec position');
        end
        MaxDistRad = convert.angular(Args.MaxDistUnits, 'rad', Args.MaxDist);
        for Ims=1:1:numel(MS)
            FieldRA  = getFieldNameDic(MS(Ims), MatchedSources.DefNamesRA);
            FieldDec = getFieldNameDic(MS(Ims), MatchedSources.DefNamesDec);
            SrcRA    = median(MS(Ims).Data.(FieldRA),  1, 'omitnan');
            SrcDec   = median(MS(Ims).Data.(FieldDec), 1, 'omitnan');
            Dist     = celestial.coo.sphere_dist_fast(RA./RAD, Dec./RAD, SrcRA./RAD, SrcDec./RAD);
            MS(Ims)  = MS(Ims).selectBySrcIndex(Dist<=MaxDistRad, 'CreateNewObj',false);
        end
    end

    Rrms = MS.calcRMS('FieldX',{'MAG_APER_3'});
    %plot([Rrms.MagMinRMS],[Rrms.MinRMS], '.')
    Igood = find([Rrms.MinRMS]<Args.MinRMS);
    fprintf('Use %d MS out of %d MS\n', numel(Igood), numel(Rrms));

    MS = MS(Igood);

    Args.CleanMissingX2 = true;
    if Args.CleanMissingX2
        Nms = numel(MS);
        IsF=false(Nms,1);
        
        for I=1:1:numel(MS)
            IsF(I)=isfield(MS(I).Data,'X2');
        end
        MS = MS(IsF);
    end
    MS1 = MS.mergeByCoo(MS(1));

    % remove bad:
    IsBad = imProc.cat.findBit(uint32(MS1.Data.FLAGS), Args.IsBadFlags, [], 'Image');
    Nmagf    = numel(MagField);
    for Imagf=1:1:Nmagf
        MS1.Data.(MagField{Imagf})(IsBad) = NaN;
    end

    if Args.AddExtColor
        MS1.addExtMagColor;
    end
    if Args.AddAM
        MS1.addAirMassPA('GeoCoo',Args.GeoCoo);
    end

    %[~,MagCross]=MS1.bestMag;
    Rrms = MS1.calcRMS('FieldX',{'MAG_APER_3'});

    
    Nnn = sum(~isnan(MS1.Data.(MagField{1})), 1);
    [Nepoch, Nsrc] = size(MS1.Data.(MagField{1}));
    MedMag = median(MS1.Data.(MagField{1}), 1, 'omitnan');

    if Args.UseMagMinRMS
        MagMinRMS = Rrms.MagMinRMS;
    else
        MagMinRMS = -Inf;
    end
    FlagSrc = MedMag>MagMinRMS & (Nnn./Nepoch)>=Args.MinNotNanFrac;
    
    MS1s = MS1.selectBySrcIndex(FlagSrc, 'CreateNewObj',true);
    Flags.Quiet         = false(Nmagf, MS1s.Nsrc);
    Flags.SysremApplied = false(Nmagf, MS1s.Nsrc);
    
    for Imagf=1:1:Nmagf
        %MS1s.plotRMS('FieldX',MagField(Imagf));

        RRR=lcUtil.zp_meddiff(MS1s,'MagField',MagField{Imagf},'MagErrField','MAGERR_PSF');
        MS1s.applyZP(RRR, 'ApplyToMagField',MagField(Imagf));

        %hold on;
        %MS1s.plotRMS('FieldX',MagField(Imagf), 'PlotColor','b');

        Rrms    = MS1s.calcRMS('FieldX', MagField(Imagf));
        MedMag  = median(MS1s.Data.(MagField{Imagf}), 1, 'omitnan');
        RealErr = interp1(Rrms.B(:,1),Rrms.B(:,2), MedMag, 'linear','extrap');

        Resid{Imagf} = MS1s.Data.(MagField{Imagf}) - MedMag;

        % quiet stars (used by SysRem and the epoch cut): a large-amplitude
        % variable would otherwise become the SysRem trend and be removed,
        % or mark its own extreme epochs as bad
        Quiet = std(Resid{Imagf}, 0, 1, 'omitnan') <= Args.SysremQuietRatio.*RealErr;
        if Args.SysremExcludeRadius>0 && isnumeric(RA) && isnumeric(Dec) && ~isempty(Dec)
            FieldRA  = getFieldNameDic(MS1s, MatchedSources.DefNamesRA);
            FieldDec = getFieldNameDic(MS1s, MatchedSources.DefNamesDec);
            DistT    = celestial.coo.sphere_dist_fast(RA./RAD, Dec./RAD, ...
                           median(MS1s.Data.(FieldRA), 1, 'omitnan')./RAD, median(MS1s.Data.(FieldDec), 1, 'omitnan')./RAD);
            Quiet    = Quiet & DistT > convert.angular('arcsec', 'rad', Args.SysremExcludeRadius);
        end
        if sum(Quiet) < Args.SysremMinQuiet
            warning('genLC:FewQuiet', 'Only %d quiet stars for %s - using all stars', sum(Quiet), MagField{Imagf});
            Quiet = true(size(Quiet));
        end
        Flags.Quiet(Imagf,:) = Quiet;

        if Args.Nsysrem>0
            % SysRem on the quiet stars; the other stars keep the
            % zero-point calibration only (fitting a variable's own
            % coefficient to the trend adds noise)
            [~, Res]               = timeSeries.detrend.sysrem(Resid{Imagf}(:,Quiet), RealErr(Quiet), 'Niter',Args.Nsysrem);
            Resid{Imagf}(:,Quiet)  = Res(end).Resid;
            CalibMag{Imagf}        = Resid{Imagf} + MedMag;
            Flags.SysremApplied(Imagf,:) = Quiet;
    
            %semilogy(MedMag, std(MS1.Data.(MagField{Imagf})),'.');
            %hold on
            %semilogy(MedMag, std(CalibMag{Imagf}), 'r.'); %MedMag(ii), std(Res(2).Resid),'.')
    

            MS1s.Data.(MagField{Imagf}) = CalibMag{Imagf};
        end

        %MS1s = lcUtil.zp_fit2D(MS1s, 'FieldMag',MagField{Imagf});

    end
    MS1s.bestMag;
    
    MS1s.addSrcData;


    % epoch cut on the stars quiet in all MagField
    QuietAll  = all(Flags.Quiet, 1);
    if sum(QuietAll) < Args.SysremMinQuiet
        QuietAll = true(1, MS1s.Nsrc);
    end
    ResidZ    = MS1s.Data.MAG_BEST(:,QuietAll)-MS1s.SrcData.MAG_BEST(QuietAll);
    RStd      = tools.math.stat.rstd(ResidZ);
    Z         = ResidZ./RStd;
    EpochChi2 = sum(Z.^2,2,'omitnan')./size(ResidZ,2);
    Flag      = EpochChi2<3;
    MS1s      = MS1s.selectByEpoch(Flag);
    Rrms      = MS1s.calcRMS('FieldX','MAG_BEST');

    if nargout>1
        Nsrc = MS1s.Nsrc;
        Corr_AM_Mag = nan(Nsrc,1);
        Prob_AM_Mag = nan(Nsrc,1);
        for Isrc=1:1:Nsrc
            [Corr_AM_Mag(Isrc), Prob_AM_Mag(Isrc)]=tools.math.stat.corrsim(MS1s.Data.AM(:,Isrc), MS1s.Data.MAG_BEST(:,Isrc));
        end
    
    
    
        Dist   = celestial.coo.sphere_dist_fast(MS1s.SrcData.RA(:)./RAD, MS1s.SrcData.Dec(:)./RAD, MS1s.SrcData.RA(:).'./RAD, MS1s.SrcData.Dec(:).'./RAD).*RAD.*3600;
        Nsrc   = size(Dist,1);
        Dist   = Dist + diag(nan(1,Nsrc));
        FluxRatio = MS1s.SrcData.FLUX_APER_3(:)./MS1s.SrcData.FLUX_APER_3(:).';
        SDF = sum(exp(-(Dist./3).^2).*FluxRatio, 1, 'omitnan');
    
        Flags.BadNeighFlux = SDF>Args.MinNeighFlux;
        
        %MS1s.plotRMS
        %hold on;
        %plot(MS1s.SrcData.MAG_BEST(ii), std(MS1s.Data.MAG_BEST(:,ii)), 'ro')
    
        Flags.BadDAper = median(MS1s.Data.MAG_APER_3-MS1s.Data.MAG_APER_2, 1, 'omitnan')<Args.MaxDAper;

        


    end

end
