function [Result] = unitTest()
   % unitTest for timeSeries.fit package


    %% timeSeries.fit.fitPiecewiseLinear

    T = (1:30).';
    Err = 0.1;
    Nsrc = 1000;
    Par1 = rand(2,Nsrc);
    Par2 = rand(2,Nsrc);
    Par3 = rand(2,Nsrc);
    M    = zeros(30,Nsrc);
    for Isrc=1:1:Nsrc
        M(1:11,Isrc) = polyval(Par1(:,Isrc), T(1:11)) + randn(11,1).*Err;
        M(12:20,Isrc) = polyval(Par2(:,Isrc), T(12:20)) + randn(9,1).*Err;
        M(21:30,Isrc) = polyval(Par3(:,Isrc), T(21:30)) + randn(10,1).*Err;
    end
    
    tic;
    Result = timeSeries.fit.obsolete.fitLinearSegmentsDP(T, M, Err, ...
        'Nseg', 3, ...
        'MinNpt', 3, ...
        'SortT', true);
    toc
    tic;
    [Result1,H0] = timeSeries.fit.fitPiecewiseLinear(T, M, Err, ...
        'Nseg', 3, ...
        'MinPts', 3);
    toc
    tic;
    [Result2,H0] = timeSeries.fit.mex.fitPiecewiseLinear(T, M, Err, ...
        'Nseg', 3, ...
        'MinPts', 3);
    toc

    if max(abs(Result1(1).Seg-Result(1).Seg),[],'all')>1e-11
        error('Problem with timeSeries.fit.fitPiecewiseLinear');
    end

    if max(abs(Result2(1).Seg-Result(1).Seg),[],'all')>1e-11
        error('Problem with timeSeries.fit.mex.fitPiecewiseLinear');
    end

    %% timeSeries.fit.fitPolyHyp
    fitPolyHyp_unitTest();

    %%


   Result = true;
end

function fitPolyHyp_unitTest()
    % HypMethod 'f', 't', and 'chi2' against an independent nested-model calculation.
    Nepoch = 20;
    Nsrc   = 6;
    T      = (1:Nepoch).';
    rng(7);
    Tn = T - mean(T);
    Tn = Tn./max(abs(Tn));

    Mag = 0.02.*randn(Nepoch, Nsrc);
    Mag(:,2) = Mag(:,2) + Tn;
    Mag(:,3) = Mag(:,3) + Tn.^2;
    Mag(:,4) = Mag(:,4) + Tn.^3;
    Mag(:,5) = Mag(:,5) + 0.3.*Tn;

    PolyDeg = {[0], [0 1], [0 1 2], [0 1 2 3]};
    Rf = timeSeries.fit.fitPolyHyp(T, Mag, 'PolyDeg',PolyDeg, 'HypMethod','f',    'CalcProb',true);
    Rt = timeSeries.fit.fitPolyHyp(T, Mag, 'PolyDeg',PolyDeg, 'HypMethod','t',    'CalcProb',true);
    Rc = timeSeries.fit.fitPolyHyp(T, Mag, 'PolyDeg',PolyDeg, 'HypMethod','chi2', 'CalcProb',true);
    Rd = timeSeries.fit.fitPolyHyp(T, Mag, 'PolyDeg',PolyDeg, 'CalcProb',true);
    Ru = timeSeries.fit.fitPolyHyp(T, Mag(:,1), 'PolyDeg',{[0],[0 1]}, 'HypMethod','F');

    if ~strcmp(Rd(1).HypMethod, 'f') || ~strcmp(Ru(1).HypMethod, 'f')
        error('Default HypMethod must be f');
    end
    if max(abs(Rd(2).Stat - Rd(2).F))>0 || max(abs(Rf(3).Stat - Rf(3).F))>0
        error('HypMethod f must report the F statistic');
    end
    if max(abs(Rt(2).Stat - Rt(2).T))>0
        error('HypMethod t must report the t statistic');
    end
    if max(abs(Rc(2).Stat - Rc(2).DeltaChi2))>0
        error('HypMethod chi2 must report DeltaChi2');
    end

    % Null model.
    if any(Rf(1).F~=0) || any(Rf(1).DeltaChi2~=0) || ~all(isnan(Rf(1).T))
        error('Null model must have F = 0, DeltaChi2 = 0, and T = NaN');
    end
    if any(Rf(1).Prob~=1) || max(abs(Rf(1).Chi2 - Rf(1).Ndof))>1e-8
        error('Null model chi-square normalization or F probability is wrong');
    end

    Tol = 1e-8;
    for Ipoly=1:1:numel(PolyDeg)
        Deg = PolyDeg{Ipoly};
        H = Tn.^(Deg(:).');
        Par = H\Mag;
        RSS = sum((Mag - H*Par).^2, 1);
        if Ipoly==1
            RSS0 = RSS;
            Chi2norm = sqrt(RSS0./(Nepoch - numel(Deg)));
            Fref = zeros(1, Nsrc);
            Tref = nan(1, Nsrc);
        else
            q = numel(Deg) - 1;
            Ndof = Nepoch - numel(Deg);
            Fref = max(0, ((RSS0 - RSS)./q) ./ (RSS./Ndof));
            [~, Rqr] = qr(H, 0);
            CovDiag = sum((Rqr \ eye(size(H,2))).^2, 2);
            [~, Ilead] = max(Deg(:));
            Se2 = CovDiag(Ilead) .* (RSS./Ndof);
            Tref = Par(Ilead,:) ./ sqrt(Se2);
        end
        DeltaRef = (RSS0 - RSS)./Chi2norm.^2;

        if max(abs(Rf(Ipoly).F - Fref)./max(1, abs(Fref)))>Tol
            error('F statistic does not match the nested-model calculation');
        end
        if Ipoly>1 && max(abs(Rf(Ipoly).T - Tref)./max(1, abs(Tref)))>Tol
            error('t statistic does not match the leading-coefficient calculation');
        end
        if max(abs(Rc(Ipoly).DeltaChi2 - DeltaRef)./max(1, abs(DeltaRef)))>Tol
            error('DeltaChi2 does not match the null-scaled chi-square difference');
        end
        % DeltaChi2 does not depend on HypMethod.
        if max(abs(Rf(Ipoly).DeltaChi2 - Rc(Ipoly).DeltaChi2))>0 || ...
           max(abs(Rt(Ipoly).DeltaChi2 - Rc(Ipoly).DeltaChi2))>0
            error('DeltaChi2 changed with HypMethod');
        end
    end

    % One extra coefficient: t^2 = F. A cubic leading term is a different test.
    if max(abs(Rt(2).T.^2 - Rf(2).F)./max(1, abs(Rf(2).F)))>1e-8
        error('For a line against a constant, t^2 must equal F');
    end
    if max(abs(Rt(2).Prob - Rf(2).Prob))>1e-8
        error('Line: two-sided t probability must equal the F probability');
    end

    % The injected line (column 2) must be detected.
    if ~(Rf(2).Prob(2) < 1e-8 && abs(Rt(2).T(2)) > 10)
        error('A unit-amplitude line was not detected');
    end

    % chi2 probability is the upper tail; ProbChi2 remains the cdf.
    if max(abs(Rc(2).Prob + Rc(2).ProbChi2 - 1))>1e-10
        error('chi2 Prob must be the upper tail of ProbChi2');
    end

    Rejected = false;
    try
        timeSeries.fit.fitPolyHyp(T, Mag(:,1), 'HypMethod','z');
        Rejected = true;
    catch
    end
    if Rejected
        error('An unknown HypMethod was accepted');
    end
end
