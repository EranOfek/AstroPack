function Result = unitTest
    % unitTest for +imProc.match
    % Example: imProc.match.unitTest

    %% imProc.match.unify

    RAD = 180./pi;
    
    RA0  = 100;
    Dec0 = 50;
    N1 = 100;
    N11 = 10;
    Err = 0; %0.01./3600;
    MatchDist = 1.5./3600;
    RA1  = rand(N1,1)+RA0;
    Dec1 = rand(N1,1)+Dec0;
    
    RA2  = RA1 + randn(N1,1).*Err./cosd(Dec0);
    Dec2 = Dec1 + randn(N1,1).*Err;
    RA2  = [RA2; RA2+3.05];
    Dec2 = [Dec2; Dec2+3.02];
    Origin2    = [ones(N1,1).*1; ones(N1,1).*2]; 
    [Dec2, SI] = sort(Dec2);
    RA2        = RA2(SI);
    Origin2    = Origin2(SI);
    
    RA1  = [RA1; RA1(1:N11)+0.1];
    Dec1 = [Dec1; Dec1(1:N11)+0.1];
    Origin1 = [ones(N1,1).*1; ones(N11,1).*2];
    
    AC = AstroCatalog({[RA1, Dec1],[RA2, Dec2]}, 'ColNames',{'RA','Dec'});
    AC = AC.sortrows('Dec');

    Nsim = 1000;
    % tic;
    % for i=1:Nsim
    %     [MCoo, MInd]=imProc.match.unify(AC, 'WithInd2',true);
    % end
    % toc
    tic;
    for i=1:Nsim
        [MCoo, MInd]=imProc.match.unify(AC, 'MatchRadius',0.1);
    end
    toc

    if size(MCoo,1)~=(N1.*2 + N11)
        error('Problem with imProc.match.unify');
    end

    % unify with Refine (issue #591): the first detection of a source is
    % offset by 1.4" and the later ones alternate by +/-0.5" in Dec, so that
    % without Refine the source is split into two master sources (and some
    % detections are assigned to both); with Refine it is a single master
    % source with all the detections. A second source 5" away stays
    % separate. The sources cross RA=0 (+/-0.3") to test the RA wrap.
    ArcSec = 1./3600;
    Nep    = 10;
    ACr    = AstroCatalog([Nep 1]);
    for Iep=1:1:Nep
        if Iep==1
            Off = [0, 1.4];
        else
            Off = [0.3.*(-1).^Iep, 0.5.*(-1).^Iep];
        end
        Coo = [359.99999 + Off(1).*ArcSec, 10 + Off(2).*ArcSec; 359.99999 + Off(1).*ArcSec, 10 + (5 + Off(2)).*ArcSec];
        Coo(:,1) = mod(Coo(:,1), 360);
        ACr(Iep) = AstroCatalog({Coo}, 'ColNames',{'RA','Dec'}, 'ColUnits',{'deg','deg'});
    end
    [~, MInd0] = imProc.match.unify(ACr, 'MatchRadius',1.5, 'ColUse','', 'Refine',false);
    [MCooR, MIndR] = imProc.match.unify(ACr, 'MatchRadius',1.5, 'ColUse','', 'Refine',true);
    if size(MInd0,1)~=4 || size(MIndR,1)~=2 || ~all(sum(~isnan(MIndR),2)==Nep)
        error('Problem with imProc.match.unify Refine');
    end
    if any(abs(mod(MCooR(:,1) - 359.99999 + 180, 360) - 180) > 0.5.*ArcSec)
        error('Problem with imProc.match.unify Refine: RA wrap');
    end


    %% old tests
    
    DataSampleDir = tools.os.getTestDataDir;
    PWD = pwd;
    %cd(DataSampleDir);

    
    % coneSearch
    
    %AC=AstroCatalog({'asu.fit'},'HDU',2);
    AC=AstroCatalog;
    cone_radius_arcsec= 3600;
    ra = (-0.5:0.001:0.5)';
    dec = (-0.5:0.001:0.5)';
    
    AC.Catalog=(zeros([numel(ra),1]));
    
    AC.insertCol(ra,1,'RAJ2000',{'rad'});
    AC.insertCol(dec,2,'DEJ2000',{'rad'});
    %AC.insertColumn('RAJ2000')
    [NC_1obj, Flag, Dist] = imProc.match.coneSearch(AC,[1 1],'Radius',cone_radius_arcsec);
    assert(isa(NC_1obj,'AstroCatalog'), 'imProc.match.coneSearch output is not AstroCatalog object');
    Col1 = AC.getCol(1);
    
    assert(numel(NC_1obj.getCol(1))==numel(Col1(Flag)), 'AstroCatalog(Flag) ~= new catalog, different number of rows');
    
    
    [NC_2obj, Flag, Dist] = imProc.match.coneSearch(AC,[1 1; 0 0],'Radius',cone_radius_arcsec);  % search around two positions (merged results).
    assert(numel(NC_1obj.getCol(1))<=numel(NC_2obj.getCol(1)),'bug? -matching for two objects resulted with less matched sources');
    

    % inPolygon
    %AC=AstroCatalog({'asu.fit'},'HDU',2);
    % Try inPolygon out of coordinates range;
    [InP, Flag] = imProc.match.inPolygon(AC,[max(ra)+0.1 max(dec)+0.1; max(ra)+0.5 max(dec)+0.1; max(ra)+0.1 max(dec)+0.6],'CooUnits','rad');
    assert(sum(Flag)==0,'InPolygon out of coordinates range as non zero matched sources')
    
    [InP, Flag] = imProc.match.inPolygon(AC,[0 max(dec)-0.1; max(ra)-0.5 0; max(ra)-0.1 max(dec)-0.6],'CooUnits','rad');
    assert(sum(Flag)~=0,'InPolygon inside coordinates range did not match sources');
    InP.plotMapFun

    % match
    % Test match w
    
    AC = AstroCatalog;
    AC.Catalog  = [0 0; 0.5 0.5; 1 1; 1.5 0.5; -1.5 1; -1.5 -1];
    randPos = ([rand(100,1),rand(100,1)] - 0.5)*4;
    for i =1:numel(AC.Catalog(:,1))
        D(:,i) = celestial.coo.sphere_dist_fast(AC.Catalog(i,1),AC.Catalog(i,2),randPos(:,1),randPos(:,2));
    end
    %AC.Catalog = ([rand(100,1),rand(100,1)] - 0.5)*2;
    
    AC.ColNames = {'RA','Dec'}; AC.ColUnits = {'rad','rad'};
    AC2 = AstroCatalog; 
    
    AC2.Catalog  = randPos;
    searchRad_rad =0.2;
    AC2.ColNames = {'RA','Dec'}; AC2.ColUnits = {'rad','rad'};
    [MC,UM,TUM] = imProc.match.matchOld(AC,AC2,'Radius',searchRad_rad,'RadiusUnits','rad');
    assert(sum(MC.getCol('Nmatch')) == sum(D(:)<=searchRad_rad),' imProc.match.match - number of matched sources do not agrees with distances');
    
    % match against catsHTM
    % Required: GaiaDR2 in catsHTM format to be on matlab path.
%     AC=AstroCatalog({'asu.fit'},'HDU',2);
%     imProc.match.coneSearch(AC,[1 1],'Radius',3600);
%     [MatchedObj, UnMatchedObj, TruelyUnMatched, CatH] = imProc.match.match_catsHTM(AC,'GAIADR2');
%     % catsHTM is the ref catalog:
%     [MatchedObj, UnMatchedObj, TruelyUnMatched, CatH] = imProc.match.match_catsHTM(AC,'GAIADR2','catsHTMisRef',true);

    % matched2matrix
    AC = AstroCatalog;
    AC.Catalog  = [2 0; 3 0; 4 0; 2.6 0 ; 2 0; 2.01 0];
    AC.ColNames = {'RA','Dec'};
    AC.ColUnits = {'rad','rad'};
    AC.getCooType;
    
    randPos = ([rand(100,1),rand(100,1)] - 0.5)*2;

    AC2 = AstroCatalog;
    %AC2.Catalog  = [1 2; 1 1; 2.001 0; 3 -1; 3 0];
    AC2.Catalog = randPos ;
    AC2.ColNames = {'RA','Dec'}; AC2.ColUnits = {'rad','rad'};
    AC2.getCooType;
    [MC,UM,TUM] = imProc.match.matchOld(AC,AC2,'Radius',0.01,'RadiusUnits','rad');
    [MC,UM,TUM] = imProc.match.matchOld([AC;AC2; AC; AC2],AC2,'Radius',0.01,'RadiusUnits','rad');

    [Res, Summary, N_Ep] = imProc.match.matched2matrix(MC, 'RA');
    
    % flagSrcWithNeighbors
    %AC = AstroCatalog({rand(100,2).*1024},'ColNames',{'X','Y'});
    %Flag = imProc.match.flagSrcWithNeighbors(AC)

    % allSources
    AC=AstroCatalog({rand(10,3), rand(10,3), rand(10,3)},'ColNames',{'RA','Dec','Z'},'ColUnits',{'rad','rad',''});
    AC(1).Catalog = [AC(1).Catalog; AC(3).Catalog(1:5,:); AC(2).Catalog(1:2,:)];
    Result = imProc.match.unifiedSourcesCatalog(AC, 'CooType','sphere');
    
    
    %% Test: match2solarSystem

    OrbEl= celestial.OrbitalEl.loadSolarSystem('num');
    OrbEl.propagate2commonEpoch;
    IN = celestial.INPOP;
    IN.populateAll;
    JD = OrbEl.Epoch(1) + 500;
    % select some asteroids from JPL:    
    T = celestial.SolarSys.getJPL_ephem('600000;','EPHEM_TYPE','OBSERVER','TimeScale','TT','StartTime',JD,'StopTime',JD+0.1); 
    
    Cat = [T.RA, T.Dec] + [[0, 0]; rand(1000,2)-0.5];
    AC  = AstroCatalog({Cat}, 'ColNames',{'RA','Dec'}, 'ColUnits',{'deg','deg'});
    AC.JD = JD;
        
    % search using OrbitalEl object
    AC1 = AC.copy;
    tic;
    [OnlyMP, AstCat, AC1] = imProc.match.match2solarSystem(AC1, 'JD',JD, 'TimeScale','TDB', 'GeoPos',[], 'OrbEl',OrbEl, 'SearchRadius',1, 'INPOP',IN);
    toc
    
    % search using AstroCatalog containing known asteroids (in AstCat)
    AC2 = AC.copy;
    tic;
    [OnlyMP, AstCat, AC1] = imProc.match.match2solarSystem(AC2, 'JD',JD, 'GeoPos',[], 'AstCat',AstCat, 'SearchRadius',1, 'INPOP',IN);
    toc
    
    % verify that the asteroid was recovered
    if OnlyMP.sizeCatalog==0
        error('match2solarSystem failed');
    end
    % verify that the asteroid entry was updated
    if sum(~isnan(AC1.Catalog(:,3)))~=1
        error('match2solarSystem failed');
    end
    
        
    
    
    cd(PWD);
    
    Result = true;
end
