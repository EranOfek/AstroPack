function Result = fitPolyHyp(T, Mag, Args)
    % Hypothesis testing between fitting polynomials of various degrees to
    % a matrix of light curves (with unknown errors).
    % Input  : - A vector of times.
    %          - A matrix of light curves [Epochs X Sources]
    %          * ...,key,vals,...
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
    %            'CalcProb' - Add .Prob, the upper-tail probability of the
    %                   statistic selected by HypMethod. For 'chi2' also add
    %                   .ProbChi2, the chi-square cdf of DeltaChi2.
    %                   Default is false.
    %            'HypMethod' - Statistic used for .Stat (and .Prob):
    %                   'f'    - Nested F test of this model against the
    %                            null. The variance is the residual variance
    %                            of this model. Exact for Gaussian errors
    %                            when the noise scale is unknown. This is
    %                            the default, and the appropriate test for a
    %                            visit of ~20 epochs.
    %                   't'    - Two-sided t test of the highest-degree
    %                            coefficient in this model, using this
    %                            model's residual variance. For a model that
    %                            adds one coefficient to the null, t^2 = F.
    %                            For a quadratic or a cubic this tests the
    %                            new leading term, not the joint improvement
    %                            over a constant.
    %                   'chi2' - DeltaChi2 with the noise scale taken from
    %                            the null model, referred to a chi-square
    %                            distribution with DeltaNdof degrees of
    %                            freedom. This is the historical statistic.
    %                   Default is 'f'.
    % Output : - A structure array with parameters of the fit for each
    %            tested polynomial (number of elements is like the number
    %            of elements in PolyDeg).
    %            .PolyDeg - Polynomial degrees in the fit.
    %            .Npar - Number of free parameters in the fit.
    %            .Par - The best fitted parameter for each LC. [Npar X Nsrc]
    %            .Chi2 - chi^2 per source. The noise scale is the null-model
    %                   residual scale, so the null model has Chi2 = Ndof.
    %            .Ndof - Number of degrees of freedom.
    %            .ResidStd - Vector of std of residuals for each source.
    %            .DeltaChi2 - A vector of \Delta\chi^2 per source, always the
    %                   'chi2' difference, whatever HypMethod is.
    %            .DeltaNdof - The difference in degrees of freedom between
    %                   this hypothesis and the null hypothesis.
    %            .F - F statistic against the null. 0 for the null model.
    %            .T - t statistic of the highest-degree coefficient. NaN for
    %                   the null model.
    %            .Stat - The statistic selected by HypMethod.
    %            .HypMethod - The HypMethod used.
    %            .Prob - (CalcProb=true). Upper-tail probability of .Stat.
    %                   Two-sided for 't'.
    %            .ProbChi2 - (CalcProb=true and HypMethod='chi2'). chi2cdf of
    %                   DeltaChi2, the lower tail.
    % Author : Eran Ofek (Sep 2021)
    % Example: T   = (1:1:20)./1440;
    %          Mag = randn(20,500);
    %          Res = timeSeries.fit.fitPolyHyp(T, Mag);
    
    arguments
        T
        Mag
        Args.PolyDeg cell                = {[0], [0:1:1], [0:1:2], [0:1:3], [0:1:4], [0:1:5]};
        Args.SubtractMeanT(1,1) logical  = true;
        Args.NormT(1,1) logical          = true;
        Args.CalcProb(1,1) logical       = false;
        Args.HypMethod char              = 'f';
    end

    HypMethod = validatestring(Args.HypMethod, {'chi2','t','f'});
    
    if Args.SubtractMeanT
        T = T - mean(T);
    end
    
    if Args.NormT
        T = T./max(abs(T));
    end
    
   
    NpolyDeg       = numel(Args.PolyDeg);
    [Nepoch, Nsrc] = size(Mag);
    H              = zeros(Nepoch, NpolyDeg);
    for IpolyDeg=1:1:NpolyDeg
        PolyDeg = Args.PolyDeg{IpolyDeg};
        H = T(:).^(PolyDeg(:).');  % design matrix for polynomial
        % LSQ for all LCs simultanously
        Par      = H\Mag;
        Resid    = Mag - H*Par;
        ResidStd = std(Resid, [], 1);
        Ndof     = Nepoch - numel(PolyDeg);
        
        if IpolyDeg==1
            % estimate the error normalization factor
            % this is done only for the "null" hypothesis defined as the
            % first cell in PolyDeg
            Chi2norm = sqrt(sum(Resid.^2, 1)./Ndof);
        end
        
        Chi2 = sum((Resid./Chi2norm).^2);
        RSS  = sum(Resid.^2, 1);
        if IpolyDeg==1
            RSS0  = RSS;
            Npar0 = numel(PolyDeg);
        end
        q = numel(PolyDeg) - Npar0;

        % Nested F. The denominator is this model's residual variance.
        if IpolyDeg==1
            Fstat = zeros(1, Nsrc);
        elseif q<1 || Ndof<1
            Fstat = nan(1, Nsrc);
        else
            Fstat = max(0, ((RSS0 - RSS)./q) ./ (RSS./Ndof));
        end

        % t of the highest-degree coefficient, given the other terms.
        if IpolyDeg==1 || Ndof<1
            Tstat = nan(1, Nsrc);
        else
            [~, Rqr] = qr(H, 0);
            CovDiag  = sum((Rqr \ eye(size(H,2))).^2, 2);
            [~, Ilead] = max(PolyDeg(:));
            Plead = Par(Ilead, :);
            Se2   = CovDiag(Ilead) .* (RSS ./ Ndof);
            Tstat = nan(1, Nsrc);
            Use   = Se2 > 0;
            Tstat(Use) = Plead(Use) ./ sqrt(Se2(Use));
            Hit = ~Use & Plead~=0;
            Tstat(Hit) = sign(Plead(Hit)) .* Inf;
        end
        
        Result(IpolyDeg).PolyDeg   = PolyDeg;
        Result(IpolyDeg).Npar      = numel(PolyDeg);
        Result(IpolyDeg).Par       = Par;
        Result(IpolyDeg).Chi2      = Chi2;
        Result(IpolyDeg).Ndof      = Ndof;
        Result(IpolyDeg).ResidStd  = ResidStd;
        Result(IpolyDeg).DeltaChi2 = Result(1).Chi2 - Result(IpolyDeg).Chi2;
        Result(IpolyDeg).DeltaNdof = Result(IpolyDeg).Npar - Result(1).Npar;
        Result(IpolyDeg).F         = Fstat;
        Result(IpolyDeg).T         = Tstat;
        Result(IpolyDeg).HypMethod = HypMethod;
        switch HypMethod
            case 'chi2'
                Result(IpolyDeg).Stat = Result(IpolyDeg).DeltaChi2;
            case 'f'
                Result(IpolyDeg).Stat = Fstat;
            case 't'
                Result(IpolyDeg).Stat = Tstat;
        end
        if Args.CalcProb
            switch HypMethod
                case 'chi2'
                    if Result(IpolyDeg).DeltaNdof==0
                        Result(IpolyDeg).Prob = ones(1, Nsrc);
                    else
                        Result(IpolyDeg).Prob = chi2cdf(max(0, Result(IpolyDeg).DeltaChi2), Result(IpolyDeg).DeltaNdof, 'upper');
                    end
                    Result(IpolyDeg).ProbChi2 = chi2cdf(Result(IpolyDeg).DeltaChi2, Result(IpolyDeg).DeltaNdof);
                case 'f'
                    if IpolyDeg==1
                        Result(IpolyDeg).Prob = ones(1, Nsrc);
                    elseif q<1 || Ndof<1
                        Result(IpolyDeg).Prob = nan(1, Nsrc);
                    else
                        Result(IpolyDeg).Prob = fcdf(Fstat, q, Ndof, 'upper');
                    end
                case 't'
                    if Ndof<1
                        Result(IpolyDeg).Prob = nan(1, Nsrc);
                    else
                        Result(IpolyDeg).Prob = 2.*tcdf(-abs(Tstat), Ndof);
                    end
            end
        end
    end
    
end