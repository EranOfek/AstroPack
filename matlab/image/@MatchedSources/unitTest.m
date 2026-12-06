function Result = unitTest()
	% unitTest for MatchedSources class
	
	% write
	%io.msgLog(LogLevel.Test, 'testing MatchedSources write');
	MS = MatchedSources;
	MS.addMatrix({rand(100,200),rand(100,200)},{'FLUX','MAG'});
	MS.write1('try.hdf5')
	delete('try.hdf5');
	
	% read
	%io.msgLog(LogLevel.Test, 'testing MatchedSources read');
	clear MS
	MS = MatchedSources;
	MS.addMatrix({rand(100,200),rand(100,200)},{'FLUX','MAG'});
	MS.write1('try.hdf5');
	clear MS;
	% read all Fields
	MS = MatchedSources.read('try.hdf5');
	% read some fields
	MS1 = MatchedSources.read('try.hdf5','Fields','FLUX');
	delete('try.hdf5');

	% addMatrix
	%io.msgLog(LogLevel.Test, 'testing MatchedSources addMatrix');
	MS = MatchedSources;
	MS.addMatrix(rand(100,200),'FLUX');
	MS.addMatrix({rand(100,200), rand(100,200), rand(100,200)},{'MAG','X','Y'})
	
	St.X2=rand(100,200);
	MS.addMatrix(St);
	
	% deleteMatrix
	%io.msgLog(LogLevel.Test, 'testing MatchedSources deleteMatrix');
	MS.deleteMatrix('X2')
				
	% getFieldNameDic
	Obj = MatchedSources;
	Obj.addMatrix(rand(30,40),'RA');
	Obj.addMatrix(rand(30,40),'Dec');
	[FieldName] = getFieldNameDic(Obj, MatchedSources.DefNamesDec);

	% getLonLat
	Obj = MatchedSources;
	Obj.addMatrix(rand(30,40),'RA');
	Obj.addMatrix(rand(30,40),'Dec');
	[MatRA, MatDec] = getLonLat(Obj);           
	
	% match sources for addMatrix:
	AC = AstroCatalog;
	AC.Catalog  = [1 0; 1 2; 1 1; 2 -1; 2 0; 2.01 0];
	AC.ColNames = {'RA','Dec'};
	AC.ColUnits = {'rad','rad'};
	AC2 = AstroCatalog;
	AC2.Catalog  = [1 2; 1 1; 2.001 0; 3 -1; 3 0];
	AC2.ColNames = {'RA','Dec'}; AC2.ColUnits = {'rad','rad'};
	[MC,UM,TUM] = imProc.match.matchOld(AC,AC2,'Radius',0.01,'RadiusUnits','rad');
	[MC,UM,TUM] = imProc.match.matchOld([AC;AC2; AC; AC2],AC2,'Radius',0.01,'RadiusUnits','rad');
	% run addMatrix with AstroCatalog input
	MS = MatchedSources;
	MS.addMatrix(MC,{'RA','Dec'});
	
	% summary
	%io.msgLog(LogLevel.Test, 'testing MatchedSources summary');
	MS=MatchedSources;                
	MS.addMatrix(rand(100,200),'FLUX');
	MS.summary
	MS.summary('FLUX')
	
	% design matrix
	%io.msgLog(LogLevel.Test, 'testing MatchedSources designMatrix');
	clear MS
	MS = MatchedSources;
	MS.addMatrix(rand(100,200),'FLUX');
	MS.addMatrix({rand(100,200), rand(100,200), rand(100,200)},{'MAG','X','Y'})
	St.X2=rand(100,200);
	MS.addMatrix(St);
	[H, Y] = MS.designMatrix({'FLUX','X','Y'},{@sin, 1, 2},'MAG',1);
	[H, Y] = MS.designMatrix({[],'X','Y'},{[], 1, 2},'MAG',1);
	[H, Y, ErrY] = MS.designMatrix({[],'X','Y'},{[], 1, 2},'MAG',1, 'MAG',2);

	% notNanSources
	%io.msgLog(LogLevel.Test, 'testing MatchedSources notNanSources');
	MS = MatchedSources;
	MS.addMatrix(rand(100,200),'FLUX');
	MS.addMatrix({rand(100,200), rand(100,200), rand(100,200)},{'MAG','X','Y'});
	St.X2=rand(100,200);
	MS.addMatrix(St);
	MS.Data.FLUX(1,1)=NaN;
	Flag = notNanSources(MS, 'FLUX');
	if Flag(1,1) || ~all(Flag(2:end))
		error('Problem with notNanSources');
	end
	Flag = notNanSources(MS, []); % use all fields
	%io.msgLog(LogLevel.Test, 'testing MatchedSources notNanEpochs');
	MS = MatchedSources;
	MS.addMatrix(rand(100,200),'FLUX');
	MS.addMatrix({rand(100,200), rand(100,200), rand(100,200)},{'MAG','X','Y'})
	St.X2=rand(100,200);
	MS.addMatrix(St);
	MS.Data.FLUX(1,1)=NaN;
	Flag = notNanEpochs(MS, 'FLUX');
	Flag = notNanEpochs(MS, []); % use all fields

	% getMatrix
	%io.msgLog(LogLevel.Test, 'testing MatchedSources getMatrix');
	MS = MatchedSources; 
	MS.Data.FLUX = rand(100,200);
	A = MS.getMatrix('FLUX');
	
	% plotRMS
	%io.msgLog(LogLevel.Test, 'testing MatchedSources plotRMS');
	MS = MatchedSources;
	MS.addMatrix(rand(100,200),'MAG_PSF');
	MS.plotRMS
	MS.plotRMS('BinSize',0.1)
	
	% MS = MatchedSources;
	% MS.addMatrix(rand(100,200),'FLUX');
	% MS.addMatrix({rand(100,200), rand(100,200), rand(100,200)},{'MAG','X','Y'});
	% [JD, Mag] = getLC_ind(MS, [2 3], {'FLUX'});
	
	
	% designMatrixCalib
	H=MatchedSources.designMatrixCalib(2,4);
	H=MatchedSources.designMatrixCalib(2,4,'UseSparse',true);
	H=MatchedSources.designMatrixCalib(2,4,'SrcProp',{3.*ones(1,4)});
	H=MatchedSources.designMatrixCalib(2,4,'SrcProp',{3.*ones(1,4)},'SrcPropCoefType',2);

    
    MS = MatchedSources;
    MS.addMatrix(rand(100,200),'FLUX');
    MS.addMatrix({rand(100,200), rand(100,200), rand(100,200)},{'MAG','X','Y'});
    MS.applyZP(ones(100,1));
    %if ~(all(MS.Data.MAG<0,'all') && all(MS.Data.MAG>-1,'all'))
    %    error('Problem with applyZP');
    %end
       
    % rmsMag
	MS = MatchedSources;
    MS.addMatrix(rand(100,200).*10,'MAG')
    [Result] = MS.rmsMag;

    % fitPolyHyp HypMethod forwarding, including lcUtil.fitPolyHyp
    Nepoch = 20;
    Nsrc   = 4;
    rng(7);
    Tjd = (1:Nepoch).';
    Tn  = Tjd - mean(Tjd);
    Tn  = Tn./max(abs(Tn));
    Mag = 0.02.*randn(Nepoch, Nsrc);
    Mag(:,2) = Mag(:,2) + Tn;
    MS = MatchedSources;
    MS.JD = Tjd;
    MS.addMatrix(Mag, 'MAG_PSF');
    PolyDeg = {[0], [0 1], [0 1 2]};
    for Method = {'chi2','t','f'}
        Rms = fitPolyHyp(MS, 'PolyDeg',PolyDeg, 'HypMethod',Method{1}, 'CalcProb',true);
        Rlc = lcUtil.fitPolyHyp(MS, 'MagFieldNames',{'MAG_PSF'}, 'PolyDeg',PolyDeg, 'HypMethod',Method{1}, 'CalcProb',true);
        Rts = timeSeries.fit.fitPolyHyp(Tjd, Mag, 'PolyDeg',PolyDeg, 'HypMethod',Method{1}, 'CalcProb',true);
        if ~strcmp(Rms(2).HypMethod, Method{1}) || ~strcmp(Rlc(2).HypMethod, Method{1})
            error('fitPolyHyp did not keep HypMethod %s', Method{1});
        end
        Scale = max(1, abs(Rts(2).Stat));
        if max(abs(Rms(2).Stat - Rts(2).Stat)./Scale)>1e-8 || max(abs(Rlc(2).Stat - Rts(2).Stat)./Scale)>1e-8
            error('fitPolyHyp HypMethod %s does not match timeSeries.fit.fitPolyHyp', Method{1});
        end
        if max(abs(Rms(2).Prob - Rts(2).Prob))>1e-8 || max(abs(Rlc(2).Prob - Rts(2).Prob))>1e-8
            error('fitPolyHyp probability for HypMethod %s does not match', Method{1});
        end
    end

    % IndInCat / IndInMS: row index of each source in its epoch catalog (issue #580)
    rng(580);
    Nsrc = 50;
    Nep  = 4;
    [GX,GY] = meshgrid(0:9, 0:4);
    RA0  = 150 + GX(:).*20/3600;   % [deg], sources 20" apart
    Dec0 =  30 + GY(:).*20/3600;
    AC   = AstroCatalog([Nep 1]);
    for Iep=1:Nep
        Det = find(rand(Nsrc,1) < 0.8);
        Det = Det(randperm(numel(Det)));   % detected sources, shuffled rows
        AC(Iep).Catalog  = [RA0(Det), Dec0(Det), Det];
        AC(Iep).ColNames = {'RA','Dec','ID'};
        AC(Iep).ColUnits = {'deg','deg',''};
        AC(Iep).JD       = Iep;
    end
    [~,~,MSu] = imProc.match.unify(AC, 'Col',{'RA','Dec','ID'});
    MSl = MatchedSources;
    MSl.unifiedCatalogsIntoMatched(AC, 'MatchedColums',{'RA','Dec','ID'});
    for MSt = [MSu, MSl]
        for Iep=1:Nep
            Ind = MSt.Data.IndInCat(Iep,:);
            Has = ~isnan(Ind);
            if ~isequal(Has, ~isnan(MSt.Data.ID(Iep,:))) || ~isequal(AC(Iep).Catalog(Ind(Has),3).', MSt.Data.ID(Iep,Has))
                error('IndInCat does not point to the matched catalog rows');
            end
        end
    end
    [~,~,MSoff] = imProc.match.unify(AC, 'Col',{'RA','Dec','ID'}, 'AddIndInCat',false);
    if isfield(MSoff.Data, 'IndInCat')
        error('AddIndInCat=false did not skip IndInCat');
    end
    % mergeByCoo: IndInMS per epoch; input without IndInCat (old file) gets NaN
    MSold = MSl.copy;
    MSold.Data = rmfield(MSold.Data, 'IndInCat');
    MSm = mergeByCoo([MSu, MSold], MSu);
    if ~isequal(MSm.Data.IndInMS, repelem([1;2], Nep).*ones(1, MSm.Nsrc)) || ...
            ~all(isnan(MSm.Data.IndInCat(Nep+1:end,:)), 'all') || all(isnan(MSm.Data.IndInCat(1:Nep,:)), 'all')
        error('mergeByCoo IndInMS/IndInCat problem');
    end

	%io.msgStyle(LogLevel.Test, '@passed', 'MatchedSources test passed');
	Result = true;
end
