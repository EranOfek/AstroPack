function [AD, Info] = subtractPairs(AD, Args)
    % Image subtraction of registered (New, Ref) pairs: D, Gabor, S, Scorr and Z2.
    %   For each AstroZOGY pair, as in pipelineII (section 7):
    %   1. AstroZOGY.subtractionD - the proper subtraction image D and its
    %      PSF Pd.
    %   2. The symmetry test of D (AstroDiff.checkSubAssymetry): the
    %      difference between the numbers of positive and negative pixels
    %      in D, in units of its standard deviation. A large value points to
    %      a problem in the background or in Fn/Fr. The test is reported;
    %      optionally ('RetryFr'), if it is above 'ThresholdSubAssymSigma',
    %      Fr is replaced by the value found by AstroZOGY.subAsFunFn and D is
    %      made again.
    %   3. AstroDiff.matchfilterGabor - the Gabor image (optional).
    %   4. AstroZOGY.subtractionS - the S image.
    %   5. AstroZOGY.subtractionScorr - the Scorr image (optional).
    %   6. AstroZOGY.translient - the Z2 image (optional).
    %   7. AstroZOGY.dSdFn - dS/dF (optional).
    %   The pairs must be registered (pipeline.generic.registerPairs).
    %   Each pair is processed separately; a failure in one pair is recorded
    %   in Info and the other pairs continue.
    %   Moved from pipeline.last.pipes.pipelineII (section 7), with ideas
    %   from the draft pipeline.generic.subtractionZOGY.
    % Input  : - An AstroZOGY object array of registered pairs.
    %          * ...,key,val,...
    %            'subtractionDArgs' - A cell array of arguments to pass to
    %                   AstroZOGY.subtractionD (e.g., 'DumpComplexPath').
    %                   Default is {}.
    %            'ThresholdSubAssymSigma' - The threshold of the symmetry
    %                   test of D. Default is 3.
    %            'RetryFr' - If true, a pair whose symmetry test is above
    %                   the threshold is subtracted again with the Fr found
    %                   by AstroZOGY.subAsFunFn. Default is false.
    %            'RetryCriterion' - The subAsFunFn output field of the new
    %                   Fr. Default is 'OptMedianD'.
    %            'subAsFunFnArgs' - A cell array of arguments to pass to
    %                   AstroZOGY.subAsFunFn.
    %                   Default is {'RangeFr',(0.8:0.02:1.2)}.
    %            'DoGabor' - Default is true.
    %            'matchfilterGaborArgs' - A cell array of arguments to pass
    %                   to AstroDiff.matchfilterGabor. Default is {}.
    %            'subtractionSArgs' - A cell array of arguments to pass to
    %                   AstroZOGY.subtractionS (e.g., 'smearTemplateArgs').
    %                   Default is {}.
    %            'DoScorr' - Default is true.
    %            'subtractionScorrArgs' - A cell array of arguments to pass
    %                   to AstroZOGY.subtractionScorr. Default is {}.
    %            'DoTranslient' - Default is true.
    %            'PrecompKxKySize' - The 'PrecompKxKySize' argument of
    %                   AstroZOGY.translient: 'image' - the size of the
    %                   pair's D image; [] - sized by translient itself;
    %                   or [Ny Nx]. Default is 'image'.
    %            'translientArgs' - A cell array of additional arguments to
    %                   pass to AstroZOGY.translient. Default is {}.
    %            'DoDSDF' - Default is false.
    % Output : - The AstroZOGY object array (the input objects are
    %            modified).
    %          - Info: a structure of arrays, one element per pair:
    %            .SubAssymSigma - The symmetry test of the final D.
    %            .SubNpixAbove0 - Number of D pixels above 0.
    %            .SubAssymSigma0 - The symmetry test of the first D.
    %            .FrRetried - true if D was made again with a new Fr.
    %            .Fr - The Fr of the final D.
    %            .Failed - true if the subtraction failed.
    %            .Msg - A string message (the error message, if failed).
    % Author : Dana Kovaleva (Nov 2026)
    % Example: [AD, PairInfo] = pipeline.generic.registerPairs(AD, PairInfo);
    %          [AD, Info] = pipeline.generic.subtractPairs(AD);

    arguments
        AD
        Args.subtractionDArgs cell         = {};
        Args.ThresholdSubAssymSigma        = 3;
        Args.RetryFr logical               = false;
        Args.RetryCriterion                = 'OptMedianD';
        Args.subAsFunFnArgs cell           = {'RangeFr',(0.8:0.02:1.2)};
        Args.DoGabor logical               = true;
        Args.matchfilterGaborArgs cell     = {};
        Args.subtractionSArgs cell         = {};
        Args.DoScorr logical               = true;
        Args.subtractionScorrArgs cell     = {};
        Args.DoTranslient logical          = true;
        Args.PrecompKxKySize               = 'image';
        Args.translientArgs cell           = {};
        Args.DoDSDF logical                = false;
    end

    Nad = numel(AD);
    Info.SubAssymSigma  = nan(Nad,1);
    Info.SubNpixAbove0  = nan(Nad,1);
    Info.SubAssymSigma0 = nan(Nad,1);
    Info.FrRetried      = false(Nad,1);
    Info.Fr             = nan(Nad,1);
    Info.Failed         = false(Nad,1);
    Info.Msg            = strings(Nad,1);

    for Iad=1:1:Nad
        try
            % 1. D
            AD(Iad).subtractionD(Args.subtractionDArgs{:});

            % 2. symmetry test of D
            [Info.SubAssymSigma0(Iad), Info.SubNpixAbove0(Iad)] = AD(Iad).checkSubAssymetry;
            Info.SubAssymSigma(Iad) = Info.SubAssymSigma0(Iad);
            if Args.RetryFr && Info.SubAssymSigma0(Iad) > Args.ThresholdSubAssymSigma
                RR = AD(Iad).subAsFunFn(Args.subAsFunFnArgs{:});
                NewFr = RR.(Args.RetryCriterion);
                if isfinite(NewFr)
                    AD(Iad).Fr = NewFr;
                    AD(Iad).subtractionD(Args.subtractionDArgs{:});
                    [Info.SubAssymSigma(Iad), Info.SubNpixAbove0(Iad)] = AD(Iad).checkSubAssymetry;
                    Info.FrRetried(Iad) = true;
                end
            end
            Info.Fr(Iad) = AD(Iad).Fr;

            % 3-7. the statistics images
            if Args.DoGabor
                AD(Iad).matchfilterGabor(Args.matchfilterGaborArgs{:});
            end
            AD(Iad).subtractionS(Args.subtractionSArgs{:});
            if Args.DoScorr
                AD(Iad).subtractionScorr(Args.subtractionScorrArgs{:});
            end
            if Args.DoTranslient
                if ischar(Args.PrecompKxKySize) || isstring(Args.PrecompKxKySize)
                    % 'image'
                    PrecompKxKySize = zeros(1,2);
                    [PrecompKxKySize(1), PrecompKxKySize(2)] = AD(Iad).ImageData.sizeImage;
                else
                    PrecompKxKySize = Args.PrecompKxKySize;
                end
                AD(Iad).translient('PrecompKxKySize',PrecompKxKySize, Args.translientArgs{:});
            end
            if Args.DoDSDF
                AD(Iad).dSdFn;
            end
        catch ME
            Info.Failed(Iad) = true;
            Info.Msg(Iad)    = string(ME.message);
        end
    end
end
