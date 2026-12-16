function tests = test_PhotCalibTrans_fitQuality
    % Unit tests for the fit quality (RMS, Chi2) that a multi-stage fit leaves in
    % the model, from which PT_RMS and PT_CHI2 are written: it must be that of the
    % last stage (#1567). Synthetic calibrators, with the recipe of the pipeline.
    % Author : D. Kovaleva (Dec 2026)
    % Example: runtests('tests/image/test_PhotCalibTrans_fitQuality.m')
    tests = functiontests(localfunctions);
end

%% Setup

function setupOnce(TestCase)
    [TestCase.TestData.Model, TestCase.TestData.Fit, TestCase.TestData.MagErr] = localFit();
end

%% Test Functions

function testLastStageIsTheFieldCorrection(TestCase)
    % The recipe ends with the linear stage, which changes the residuals
    Fit = TestCase.TestData.Fit;
    verifyEqual(TestCase, Fit(end).StageName, 'NormAndTran2D_Linear');
    verifyGreaterThan(TestCase, abs(Fit(end-1).Chi2/Fit(end).Chi2 - 1), 0.01);
end

function testQualityOfTheModelIsThatOfTheLastStage(TestCase)
    Model  = TestCase.TestData.Model;
    Last   = TestCase.TestData.Fit(end);
    MagErr = TestCase.TestData.MagErr(Last.KeepMask);
    verifyEqual(TestCase, Model.RMS,  sqrt(mean(Last.Residuals.^2)), 'RelTol', 1e-12);
    verifyEqual(TestCase, Model.Chi2, sum((Last.Residuals(:)./MagErr).^2), 'RelTol', 1e-9);
end

%% Local functions

function [Model, Fit, MagErr] = localFit()
    % 60 stars with a position-dependent term and noise, unequal errors and one
    % discrepant star, fitted with the default recipe of calibrate
    Nstar  = 60;
    Stream = RandStream('mt19937ar', 'Seed', 1);
    [FC, Stages] = imUtil.calib.predefSeqCompositeFun();
    PC    = PhotCalibTrans('AirMass', 1.3, 'ExpTime', 400, 'NCoadd', 20);
    Model = tools.math.fun.CompositeFun.model(FC.DefaultLASTFunList, ...
        'UseTran2D', true, 'Tran2DType', 'cheby1_1');
    Model.OptSeq = Stages.LAST_Joint_2Iter_AtmosFirst_Split3;
    T       = Model.Tran2DObj;
    T.ParNX = [858.5 857.5];
    T.ParNY = [858.5 857.5];
    T.ParX  = zeros(size(T.ParX));
    T.ParY  = zeros(size(T.ParX));
    X      = 20 + 1680.*rand(Stream, Nstar, 1);
    Y      = 20 + 1680.*rand(Stream, Nstar, 1);
    MagErr = 0.002 + 0.02.*rand(Stream, Nstar, 1);
    Wvl    = PC.TransWvl(:);
    Spec   = 1e-16 .* (Wvl./5000).^linspace(-2, 1, Nstar);
    Cost   = {'WeightMatrix', Spec, 'PrecomputedMagErr', MagErr, 'PrecomputedSpecFluxMatrix', Spec, ...
              'TransmissionMode', true, 'CalibWavelength', Wvl, 'ExpTime', 20};
    [~, ~, Pred] = Model.costFun(PC.TransWvl, ones(Nstar,1), Cost{:}, 'X',X, 'Y',Y);
    Dm     = 0.03.*(X - 858.5)./857.5 + MagErr.*randn(Stream, Nstar, 1);
    Dm(7)  = Dm(7) + 0.3;
    Flux   = Pred(:) .* 10.^(-0.4.*Dm);
    [Model, Fit] = Model.fitPar(PC.TransWvl, Flux, 'X',X, 'Y',Y, 'CostArgs',Cost, 'Verbose',false);
end
