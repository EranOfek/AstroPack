function tests = test_correctEpochPhot
    % Unit tests for pipeline.last.insertDB.util.correctEpochPhot (issues #1535, #1552, #1561, #1562, #1563, #1565)
    % and for the offset between the epochs and the coadd.
    %
    % Synthetic visit of 3 epochs x 2 crops: a bilinear aperture-correction surface, the
    % change of its four coefficients in the epochs, and a DeltaZP per epoch catalog, all known. It is written
    % as each pipeline version wrote it, together with the values expected after the
    % correction, which are the same for all the versions.
    % Author : D. Kovaleva (Dec 2026)
    % Example: runtests('tests/image/pipeline/last/insertDB/test_correctEpochPhot.m')
    tests = functiontests(localfunctions);
end

%% In memory

function testEveryVersionGivesTheSame(TestCase)
    % One constant per crop, the coadd's surface, the epoch's constant with the wrong sign,
    % the epoch's constant with PT_ZP and PT_FNORM, with PT_FNORM, alone, nothing (all four
    % coefficients of the epoch), and the lv1.4.1 and lv1.4.2 release branches (lv1.4.0 + transient-search
    % fixes: surface and wrong sign).
    Vers   = [":lv1.2.4", "main:lv1.4.0-6-g46e16f2b5", "main:lv1.4.0-19-gabc", "main:lv1.4.0-20-gabc", ...
              "main:lv1.4.0-23-gabc", "main:lv1.4.0-27-gabc", "main:lv1.4.0-53-gabc", "HEAD:lv1.4.1", "HEAD:lv1.4.2"];
    Aper   = [true true true true true true false true true];
    Const  = [true true false false false false false true true];   % the header had the coadd's constant
    Wrong  = [true true true false false false false true true];
    HeadZP = [true true true true false false false true true];
    FNorm  = [true true true true true false false true true];
    for Iv = 1:numel(Vers)
        D = localVisit(Vers(Iv));
        [Cat, Head, Info] = localRun(D);
        localVerify(TestCase, Cat, Head, D);
        Status = ["corrected before", "corrected"];
        verifyEqual(TestCase, Info.Status, Status(1 + (Aper(Iv) || FNorm(Iv))));
        verifyEqual(TestCase, Info.DeltaZP, D.DZP(:), 'AbsTol', 1e-12);
        verifyEqual(TestCase, [Info.AperCorr, Info.EpochZP, Info.HeadZP, Info.FNorm], repmat([Aper(Iv), Wrong(Iv), HeadZP(Iv), FNorm(Iv)], 6, 1));
        verifyFalse(TestCase, any([Info.NoCalib; Info.NoDeltaZP]));
        if Aper(Iv)
            verifyEqual(TestCase, Info.AperShift, repmat(reshape([Const(Iv)*D.Off; D.dSlope], 1, 4, 4), 6, 1), 'AbsTol', 1e-9);
        end
    end
end

function testOffsetToCoadd(TestCase)
    % Changing transparency: all the epochs of a crop are fainter than the coadd by a
    % constant, for every version. After the correction they have the coadd's magnitudes.
    % Headers given alone get the same values. The second time nothing is done.
    Off = [0.300 0.020];
    for Ver = [":lv1.2.4", "main:lv1.4.0-6-g46e16f2b5", "main:lv1.4.0-22-gabc", "main:lv1.4.0-33-gabc", "HEAD:lv1.4.1", "HEAD:lv1.4.2"]
        D = localVisit(Ver, 60, [1 1], Off);
        [Cat, Head, Info] = localRun(D);
        localVerify(TestCase, Cat, Head, D);
        verifyEqual(TestCase, Info.Status, "corrected");
        verifyEqual(TestCase, Info.Offset, repmat(Off(:), 3, 1), 'AbsTol', 1e-9);
        for Ic = 1:6
            Icrop = 2 - mod(Ic, 2);
            verifyEqual(TestCase, Cat(Ic).getCol('MAG_APER_3'), D.CoaddCat(Icrop).getCol('MAG_APER_3'), 'AbsTol', 1e-9);
        end
        D.Cat = Cat;  D.Head = Head;
        [~, ~, Info] = localRun(D);
        verifyEqual(TestCase, Info.Status, "corrected before");
        verifyFalse(TestCase, any(Info.Offset));

        D   = localVisit(Ver, 60, [1 1], Off);
        Dir = localWrite(TestCase, D, "object");
        [~, H] = pipeline.last.load.loadEpochCatMat(Dir, 'Read',"head");
        [~, Head] = pipeline.last.insertDB.util.correctEpochPhot(Dir, 'Head',H.', 'CoaddHead',D.CoaddHead, 'CoaddCat',D.CoaddCat, 'Rewrite',true);
        localVerify(TestCase, [], Head, D);
        localVerifyFiles(TestCase, Dir, D);
    end
end

function testOffsetAfterOtherCorrections(TestCase)
    % A visit corrected before the offset was known gets only the offset.
    D = localVisit(":lv1.2.4", 60, [1 1], [0.300 0.020]);
    Full = {D.Cat.Catalog};
    for Ic = 1:6                                           % no stars for the offset
        D.CoaddCat(2 - mod(Ic, 2)).Catalog(:, strcmp(D.CoaddCat(1).ColNames, 'MAG_APER_3')) = NaN;
    end
    [Cat, Head, Info] = localRun(D);
    verifyFalse(TestCase, any(Info.Offset));
    verifyTrue(TestCase, all(Info.AperCorr & Info.EpochZP & Info.HeadZP));
    D2 = localVisit(":lv1.2.4", 60, [1 1], [0.300 0.020]);
    verifyEqual(TestCase, {D2.Cat.Catalog}, Full);
    D2.Cat = Cat;  D2.Head = Head;
    [Cat, Head, Info] = localRun(D2);
    localVerify(TestCase, Cat, Head, D2);
    verifyFalse(TestCase, any([Info.AperCorr; Info.EpochZP; Info.HeadZP]));
    verifyTrue(TestCase, all(Info.Offset > 0));
end

function testTwiceIsOnce(TestCase)
    % A corrected visit is recognized by the PT_ZP of its epochs.
    D = localVisit(":lv1.2.4");
    [D.Cat, D.Head] = localRun(D);
    Old = {D.Cat.Catalog};  OldH = {D.Head.Data};
    [Cat, Head, Info] = localRun(D);
    verifyEqual(TestCase, Info.Status, "corrected before");
    verifyFalse(TestCase, any([Info.AperCorr; Info.EpochZP; Info.HeadZP; Info.FNorm]));
    verifyEqual(TestCase, {Cat.Catalog}, Old);
    verifyEqual(TestCase, {Head.Data}, OldH);
end

function testTooFewStarsKeepTheCoaddCoefficients(TestCase)
    % Fewer than 10 stars in the selection: the coadd's surface.
    D = localVisit(":lv1.2.4", 8);
    [Cat, Head, Info] = localRun(D);
    verifyEqual(TestCase, Info.AperShift, zeros(6, 4, 4));
    XY = Cat(1).getCol({'X','Y'});
    xn = (XY(:,1) - 858.5)/857.5;  yn = (XY(:,2) - 858.5)/857.5;
    verifyEqual(TestCase, Cat(1).getCol('MAG_PSF'), D.Cat0{1}(:,14) - D.Off(4) - [xn, yn, xn.*yn]*D.dSlope(:,4), 'AbsTol', 1e-9);
    verifyEqual(TestCase, [Head(1).getVal('APC0_PS'), Head(1).getVal('APCX_PS')], [D.C0(4), D.Slope(1,4)]);
end

function testUnrelatedStarsAreNotMatched(TestCase)
    % Bright epoch sources without a coadd star within 2 arcsec do not enter the fit.
    D = localVisit("main:lv1.4.0-6-gabc");
    C = D.Cat(1).Catalog;
    Extra = C(1:30,:);  Extra(:,4) = Extra(:,4) + 10/3600;  Extra(:,[6 7 8 9]) = 2*Extra(:,[6 7 8 9]);
    D.Cat(1).Catalog = [C; Extra];
    [~, ~, Info] = localRun(D);
    verifyEqual(TestCase, reshape(Info.AperShift(1,:,:), 4, 4), [D.Off; D.dSlope], 'AbsTol', 1e-9);
end

function testNotCalibratedAndUnknownVersion(TestCase)
    % An epoch without a Norm or without a readable version is left as it is.
    D = localVisit("main:lv1.4.0-17-gabc");
    D.Head(1).replaceVal('PT_1_V1', NaN);
    D.Head(1).replaceVal('PT_ZP', NaN);
    D.Head(2).replaceVal('PIPEVER', 'unknown');
    Old = {D.Cat(1:2).Catalog};  OldH = {D.Head(1:2).Data};
    [Cat, Head, Info] = localRun(D);
    verifyEqual(TestCase, Info.EpochZP, [false; false; true; true; true; true]);
    verifyEqual(TestCase, {Cat(1:2).Catalog}, Old);
    verifyEqual(TestCase, {Head(1:2).Data}, OldH);
end

function testVersionFromCoadd(TestCase)
    % Epoch headers with the git error text instead of PIPEVER (issue #1489) have the version
    % of the coadd of their crop: the same result as with their own PIPEVER. Without a version
    % in the coadd either, a warning, and the epochs are left as they are.
    Git = 'fatal: detected dubious ownership in repository at ''/home/ocs/matlab/AstroPack''';
    for Ver = [":lv1.2.4", "main:lv1.4.0-6-g46e16f2b5", "HEAD:lv1.4.2"]
        D = localSetVersion(localVisit(Ver), Git);
        for Ik = 1:2
            D.CoaddHead(Ik).Data(end+1,:) = {'PIPEVER', char(Ver), ''};
        end
        [Cat, Head, Info] = localRun(D);
        localVerify(TestCase, Cat, Head, D);
        verifyEqual(TestCase, Info.Status, "corrected");
        verifyEqual(TestCase, [Info.VerFromCoadd, Info.NoVersion], [true(6,1), false(6,1)]);
    end

    D   = localSetVersion(localVisit(":lv1.2.4"), Git);
    Old = {D.Cat.Catalog};
    verifyWarning(TestCase, @() localRun(D), 'correctEpochPhot:noVersion');
    verifyEqual(TestCase, {D.Cat.Catalog}, Old);
end

function testVersionFromCoaddOfOtherCrops(TestCase)
    % Crop 2 has no coadd and no calibration; its epoch headers have the git error text. They
    % get the version of the coadd of crop 1, and are blanked as with their own PIPEVER.
    [D, Bad] = localNoCalib(":lv1.2.4", true);
    D = localSetVersion(D, 'fatal: detected dubious ownership');
    D.CoaddHead(1).Data(end+1,:) = {'PIPEVER', ':lv1.2.4', ''};
    [Cat, Head, Info] = localRun(D);
    verifyEqual(TestCase, Info.NoCalib, Bad(:));
    verifyTrue(TestCase, all(Info.VerFromCoadd));
    localVerifyBlank(TestCase, Cat(Bad), Head(Bad), D);
    localVerify(TestCase, Cat(~Bad), Head(~Bad), localSubset(D, ~Bad));
end

function testCropWithoutCalibration(TestCase)
    % Crop 2 has no calibration: no coadd, or a coadd with blank calibration keywords.
    % Its epochs, written from the unfitted model, become blank; crop 1 is corrected.
    for NoCoadd = [true false]
        [D, Bad] = localNoCalib("main:lv1.4.0-6-gabc", NoCoadd);
        [Cat, Head, Info] = localRun(D);
        verifyEqual(TestCase, Info.Status, "corrected");
        verifyEqual(TestCase, Info.NoCalib, Bad(:));
        verifyEqual(TestCase, Info.EpochZP, ~Bad(:));
        localVerifyBlank(TestCase, Cat(Bad), Head(Bad), D);
        localVerify(TestCase, Cat(~Bad), Head(~Bad), localSubset(D, ~Bad));
        % the second time nothing is left to do
        D.Cat = Cat;  D.Head = Head;
        [~, ~, Info] = localRun(D);
        verifyFalse(TestCase, any([Info.NoCalib; Info.AperCorr; Info.EpochZP; Info.HeadZP]));
    end
end

function testCropWithoutCalibrationAfterOtherCorrections(TestCase)
    % The calibrated crop was corrected before; the epochs of the other are still blanked.
    [D, Bad] = localNoCalib("main:lv1.4.0-17-gabc", false);
    Sub = localSubset(D, ~Bad);
    localRun(Sub);                                         % handles: changes the epochs in D
    [Cat, Head, Info] = localRun(D);
    verifyEqual(TestCase, Info.Status, "corrected");
    verifyEqual(TestCase, [Info.NoCalib, Info.EpochZP, Info.HeadZP], [Bad(:), false(6,2)]);
    localVerifyBlank(TestCase, Cat(Bad), Head(Bad), D);
    localVerify(TestCase, Cat(~Bad), Head(~Bad), Sub);
end

function testEpochWithoutRelativeZP(TestCase)
    % Epoch catalog 1 has no DeltaZP: NaN magnitudes, but MAGERR_* and the coadd's Norm. It
    % becomes blank and the others are corrected, whatever the version had already right.
    for Ver = [":lv1.2.4", "main:lv1.4.0-6-gabc", "main:lv1.4.0-17-gabc", "main:lv1.4.0-22-gabc", "main:lv1.4.0-26-gabc", "HEAD:lv1.4.1", "HEAD:lv1.4.2"]
        D = localNoDelta(localVisit(Ver));
        [Cat, Head, Info] = localRun(D);
        verifyEqual(TestCase, Info.Status, "corrected");
        verifyEqual(TestCase, Info.NoDeltaZP, (1:6)' == 1);
        verifyEqual(TestCase, isnan(Info.DeltaZP), (1:6)' == 1);
        verifyFalse(TestCase, any([Info.NoCalib; Info.EpochZP(1); Info.HeadZP(1); Info.FNorm(1)]));
        localVerifyNoDelta(TestCase, Cat(1), Head(1), D);
        localVerify(TestCase, Cat(2:6), Head(2:6), localSubset(D, 2:6));
        % the second time nothing is left to do
        D.Cat = Cat;  D.Head = Head;
        [~, ~, Info] = localRun(D);
        verifyEqual(TestCase, Info.Status, "corrected before");
        verifyFalse(TestCase, any([Info.NoDeltaZP; Info.FNorm]));
    end
end

function testZeroRelativeZPIsNotBlanked(TestCase)
    % An epoch with the coadd's Norm and finite magnitudes has a DeltaZP of 0.
    D   = localVisit("main:lv1.4.0-26-gabc", 60, [0 1], [0 0], true);
    Old = {D.Cat.Catalog};
    [Cat, Head, Info] = localRun(D);
    verifyFalse(TestCase, any(Info.NoDeltaZP));
    verifyEqual(TestCase, Info.DeltaZP(1:2:end), zeros(3,1));
    verifyEqual(TestCase, {Cat.Catalog}, Old);
    localVerify(TestCase, Cat, Head, D);
end

function testUnlistedReleaseWithoutTheFixes(TestCase)
    % A release made without the fixes and not in the lists is an error, and its files stay. A
    % release with the fixes, whatever its number, is left as it is.
    for Ver = [":lv1.4.3", "HEAD:lv1.5.0", "main:lv1.4.0-60-gabc"]
        D = localVisit(":lv1.4.0");
        D = localSetVersion(D, Ver);
        verifyError(TestCase, @() localRun(D), 'correctEpochPhot:version');
        Dir = localWrite(TestCase, D, "object");
        Old = localBytes(Dir);
        verifyError(TestCase, @() pipeline.last.insertDB.util.correctEpochPhot(Dir, 'Rewrite',true, 'CoaddCat',D.CoaddCat, 'CoaddHead',D.CoaddHead), 'correctEpochPhot:version');
        verifyEqual(TestCase, localBytes(Dir), Old);
        verifyFalse(TestCase, isfile(fullfile(Dir, '.photcorr')));

        D = localSetVersion(localVisit("main:lv1.4.0-53-gabc"), Ver);
        [Cat, Head, Info] = localRun(D);
        localVerify(TestCase, Cat, Head, D);
        verifyEqual(TestCase, Info.Status, "corrected before");
    end
end

function testMissingCoaddIsAnError(TestCase)
    % Without the coadd of a calibrated epoch the correction would be partial.
    D = localVisit("main:lv1.4.0-17-gabc");
    D.CoaddCat = D.CoaddCat(1);  D.CoaddHead = D.CoaddHead(1);
    verifyError(TestCase, @() localRun(D), 'correctEpochPhot:noCoadd');
end

%% Files

function testRewrite(TestCase)
    % Both forms of the MAT files are kept; a second run does not write.
    for Form = ["object", "plain"]
        D   = localVisit("main:lv1.4.0-6-gabc");
        Dir = localWrite(TestCase, D, Form);
        [~, ~, Info] = pipeline.last.insertDB.util.correctEpochPhot(Dir, 'Rewrite',true, 'CoaddCat',D.CoaddCat, 'CoaddHead',D.CoaddHead);
        verifyEqual(TestCase, numel(Info.Rewritten), 2);
        localVerifyFiles(TestCase, Dir, D);
        W = whos('-file', fullfile(Dir, 'LAST_sci_proc_Cat_1.mat'));
        verifyEqual(TestCase, strcmp(W.class, 'struct'), Form == "plain");
        verifyEqual(TestCase, sort(string({dir(fullfile(Dir, 'LAST*')).name})), ...
                    ["LAST_sci_proc_Cat_1.mat", "LAST_sci_proc_Head_1.mat"], 'Left-over files.');
        [~, ~, Info] = pipeline.last.insertDB.util.correctEpochPhot(Dir, 'Rewrite',true, 'CoaddCat',D.CoaddCat, 'CoaddHead',D.CoaddHead);
        verifyEmpty(TestCase, Info.Rewritten);
    end
end

function testRewriteCropWithoutCalibration(TestCase)
    % The blanked epochs are written to both files, also when only headers are given.
    [D, Bad] = localNoCalib("main:lv1.4.0-17-gabc", true);
    Dir = localWrite(TestCase, D, "object");
    [~, H] = pipeline.last.load.loadEpochCatMat(Dir, 'Read',"head");
    pipeline.last.insertDB.util.correctEpochPhot(Dir, 'Head',H.', 'CoaddHead',D.CoaddHead, 'CoaddCat',D.CoaddCat, 'Rewrite',true);
    [Cat, Head] = pipeline.last.load.loadEpochCatMat(Dir);
    Cat  = reshape(Cat.',  1, []);
    Head = reshape(Head.', 1, []);
    localVerifyBlank(TestCase, Cat(Bad), Head(Bad), D);
    localVerify(TestCase, Cat(~Bad), Head(~Bad), localSubset(D, ~Bad));
end

function testRewriteEpochWithoutRelativeZP(TestCase)
    % Given only headers, the catalogs are read, and both files are written. A visit
    % with only PT_FNORM wrong keeps its catalog file.
    D   = localNoDelta(localVisit("main:lv1.4.0-26-gabc"));
    Dir = localWrite(TestCase, D, "object");
    [~, H] = pipeline.last.load.loadEpochCatMat(Dir, 'Read',"head");
    [~, ~, Info] = pipeline.last.insertDB.util.correctEpochPhot(Dir, 'Head',H.', 'CoaddHead',D.CoaddHead, 'CoaddCat',D.CoaddCat, 'Rewrite',true);
    verifyEqual(TestCase, numel(Info.Rewritten), 2);
    [Cat, Head] = pipeline.last.load.loadEpochCatMat(Dir);
    Cat  = reshape(Cat.',  1, []);
    Head = reshape(Head.', 1, []);
    localVerifyNoDelta(TestCase, Cat(1), Head(1), D);
    localVerify(TestCase, Cat(2:6), Head(2:6), localSubset(D, 2:6));

    D   = localVisit("main:lv1.4.0-26-gabc", 60, [1 1], [0 0], true);
    Dir = localWrite(TestCase, D, "object");
    Old = localBytes(Dir);
    [~, ~, Info] = pipeline.last.insertDB.util.correctEpochPhot(Dir, 'CoaddHead',D.CoaddHead, 'CoaddCat',D.CoaddCat, 'Rewrite',true);
    New = localBytes(Dir);
    verifyEqual(TestCase, numel(Info.Rewritten), 1);
    verifyEqual(TestCase, New{1}, Old{1});
    localVerifyFiles(TestCase, Dir, D);
end

function testWithoutRewriteFilesStay(TestCase)
    D   = localVisit("main:lv1.4.0-17-gabc");
    Dir = localWrite(TestCase, D, "object");
    Old = localBytes(Dir);
    [Cat, Head] = pipeline.last.insertDB.util.correctEpochPhot(Dir, 'CoaddHead',D.CoaddHead, 'CoaddCat',D.CoaddCat);
    localVerify(TestCase, Cat, Head, D);
    verifyEqual(TestCase, localBytes(Dir), Old);
end

function testHeadersAlone(TestCase)
    % As the header ingest calls it: the catalogs are read only if needed (for the
    % aperture correction), and with Rewrite both files are corrected.
    D   = localVisit("main:lv1.4.0-17-gabc", 60, [1 1], [0 0], true);
    Dir = localWrite(TestCase, D, "object");
    [~, H] = pipeline.last.load.loadEpochCatMat(Dir, 'Read',"head");
    [Cat, Head] = pipeline.last.insertDB.util.correctEpochPhot(Dir, 'Head',H.', 'CoaddHead',D.CoaddHead);
    verifyEmpty(TestCase, Cat);
    localVerify(TestCase, [], Head, D);
    D   = localVisit("main:lv1.4.0-17-gabc");
    Dir = localWrite(TestCase, D, "object");
    [~, H] = pipeline.last.load.loadEpochCatMat(Dir, 'Read',"head");
    [Cat, Head] = pipeline.last.insertDB.util.correctEpochPhot(Dir, 'Head',H.', 'CoaddHead',D.CoaddHead, 'CoaddCat',D.CoaddCat);
    verifyNumElements(TestCase, Cat, 6);
    localVerify(TestCase, Cat, Head, D);
    [~, H] = pipeline.last.load.loadEpochCatMat(Dir, 'Read',"head");
    pipeline.last.insertDB.util.correctEpochPhot(Dir, 'Head',H.', 'CoaddHead',D.CoaddHead, 'CoaddCat',D.CoaddCat, 'Rewrite',true);
    localVerifyFiles(TestCase, Dir, D);
end

function testRecordFile(TestCase)
    % A rewrite makes the empty file .photcorr; a run that writes nothing neither makes nor
    % touches it; the next rewrite touches it.
    Run  = @(Dir, D, Rewrite) pipeline.last.insertDB.util.correctEpochPhot(Dir, 'Rewrite',Rewrite, 'CoaddCat',D.CoaddCat, 'CoaddHead',D.CoaddHead);
    D    = localVisit(":lv1.2.4", 60, [1 1], [0.300 0.020]);
    Dir  = localWrite(TestCase, D, "object");
    File = fullfile(Dir, '.photcorr');
    Run(Dir, D, false);
    verifyFalse(TestCase, isfile(File));
    NoOff = localVisit(":lv1.2.4", 60, [1 1], [0.300 0.020]);   % no stars for the offset
    for Ic = 1:2
        NoOff.CoaddCat(Ic).Catalog(:, strcmp(D.CoaddCat(1).ColNames, 'MAG_APER_3')) = NaN;
    end
    Run(Dir, NoOff, true);
    verifyTrue(TestCase, isfile(File));
    verifyEqual(TestCase, dir(File).bytes, 0);
    assert(system(sprintf("touch -d '2020-01-01 00:00:00' '%s'", File)) == 0);
    Old = dir(File).datenum;
    Run(Dir, D, true);                                           % the offset is corrected now
    verifyEqual(TestCase, dir(File).bytes, 0);
    verifyGreaterThan(TestCase, dir(File).datenum, Old);
    assert(system(sprintf("touch -d '2020-01-01 00:00:00' '%s'", File)) == 0);
    Run(Dir, D, true);                                           % nothing to correct
    verifyEqual(TestCase, dir(File).datenum, Old);
    localVerifyFiles(TestCase, Dir, D);
end

function testFailedRewriteKeepsTheOldFiles(TestCase)
    % The record file can not be made (a link into a missing directory): both data files are put back.
    D   = localVisit(":lv1.2.4");
    Dir = localWrite(TestCase, D, "object");
    Old = localBytes(Dir);
    assert(system(sprintf("ln -s '%s/missing/file' '%s/.photcorr'", Dir, Dir)) == 0);
    verifyError(TestCase, @() pipeline.last.insertDB.util.correctEpochPhot(Dir, 'Rewrite',true, 'CoaddCat',D.CoaddCat, 'CoaddHead',D.CoaddHead), 'correctEpochPhot:write');
    verifyEqual(TestCase, localBytes(Dir), Old);
    verifyEmpty(TestCase, dir(fullfile(Dir, '*.photcorr_*')));
end

function testInterruptedRewriteIsAnError(TestCase)
    D   = localVisit("main:lv1.4.0-17-gabc");
    Dir = localWrite(TestCase, D, "object");
    copyfile(fullfile(Dir, 'LAST_sci_proc_Cat_1.mat'), fullfile(Dir, 'LAST_sci_proc_Cat_1.mat.photcorr_old'));
    verifyError(TestCase, @() pipeline.last.insertDB.util.correctEpochPhot(Dir, 'CoaddHead',D.CoaddHead, 'CoaddCat',D.CoaddCat), 'correctEpochPhot:interrupted');
end

%% Local helpers

function [Cat, Head, Info] = localRun(D)
    [Cat, Head, Info] = pipeline.last.insertDB.util.correctEpochPhot('', 'Cat',D.Cat, 'Head',D.Head, ...
        'CoaddCat',D.CoaddCat, 'CoaddHead',D.CoaddHead);
end

function D = localSetVersion(D, Ver)
    % The same data with another PIPEVER
    for Ic = 1:numel(D.Head)
        D.Head(Ic).replaceVal({'PIPEVER'}, {char(Ver)});
    end
end

function [D, Bad] = localNoCalib(Ver, NoCoadd)
    % A visit whose crop 2 has no calibration. Its epoch headers have the Norm of the
    % unfitted model and blank PT_ZP and PT_DOF; its coadd is missing or not calibrated.
    D   = localVisit(Ver);
    Bad = logical([0 1 0 1 0 1]);
    for Ic = find(Bad)
        D.Head(Ic).replaceVal({'PT_ZP','BACKMAG'}, {NaN, NaN});
        D.Head(Ic).Data = [D.Head(Ic).Data; {'PT_DOF',NaN,''; 'PT_2_V1',30,''; 'PT_2_F1',0,''; 'PT_P_V1',0,''; 'EXPTIME',20,''}];
    end
    for Ic = find(~Bad)
        D.Head(Ic).Data(end+1,:) = {'PT_DOF', 17, ''};
    end
    if NoCoadd
        D.CoaddCat = D.CoaddCat(1);  D.CoaddHead = D.CoaddHead(1);
    else
        D.CoaddHead(2).replaceVal({'PT_1_V1','PT_ZP'}, {NaN, NaN});
    end
end

function D = localNoDelta(D)
    % Epoch catalog 1 of a calibrated crop has no DeltaZP, as the pipeline wrote it before #1565
    Cols = ismember(D.Cat(1).ColNames, {'MAG_APER_1','MAG_APER_2','MAG_APER_3','MAG_APER_4','MAG_PSF','AB_ZP'});
    D.Cat(1).Catalog(:,Cols) = NaN;
    D.Head(1).replaceVal({'PT_1_V1','LIMMAG','LIMMAGER'}, {D.CoaddHead(1).getVal('PT_1_V1'), NaN, NaN});
    if D.OwnZP
        D.Head(1).replaceVal({'PT_ZP','BACKMAG'}, {NaN, NaN});
    end
    for Ic = 1:6
        D.Head(Ic).Data = [D.Head(Ic).Data; {'PT_DOF',17,''; 'EXPTIME',20,''}];
    end
end

function localVerifyNoDelta(TestCase, Cat, Head, D)
    % No magnitudes, errors and zero points; the fit of the crop and everything else stay
    Blank = {'MAG_APER_1','MAG_APER_2','MAG_APER_3','MAG_APER_4','MAG_PSF','MAGERR_PSF','AB_ZP'};
    verifyTrue(TestCase, all(isnan(Cat.getCol(Blank)), 'all'));
    Other = find(~ismember(Cat.ColNames, Blank));
    verifyEqual(TestCase, Cat.Catalog(:,Other), D.Cat0{1}(:,Other), 'Other columns changed.');
    for Key = {'PT_1_V1','PT_FNORM','PT_ZP','BACKMAG','LIMMAG','LIMMAGER'}
        verifyTrue(TestCase, isnan(Head.getVal(Key{1})), Key{1});
    end
    verifyEqual(TestCase, [Head.getVal('PT_DOF'), Head.getVal('EXPTIME')], [17 20]);
end

function S = localSubset(D, Use)
    % The epoch catalogs Use of a visit
    S = D;
    S.Cat = D.Cat(Use);  S.Head = D.Head(Use);  S.Cat0 = D.Cat0(Use);
    S.DZP = D.DZP(Use);  S.CO = D.CO(Use);  S.Norm0 = D.Norm0(Use);  S.Lim = D.Lim(Use,:);
end

function localVerifyBlank(TestCase, Cat, Head, D)
    Blank = {'MAG_APER_1','MAG_APER_2','MAG_APER_3','MAG_APER_4','MAG_PSF','MAGERR_PSF','AB_ZP'};
    for Ic = 1:numel(Cat)
        verifyTrue(TestCase, all(isnan(Cat(Ic).getCol(Blank)), 'all'));
        Other = find(~ismember(Cat(Ic).ColNames, Blank));
        verifyEqual(TestCase, Cat(Ic).Catalog(:,Other), D.Cat0{2*Ic}(:,Other), 'Other columns changed.');
        for Key = {'PT_1_V1','PT_2_V1','PT_2_F1','PT_P_V1','PT_FNORM','PT_ZP','BACKMAG','LIMMAG','LIMMAGER'}
            verifyTrue(TestCase, isnan(Head(Ic).getVal(Key{1})), Key{1});
        end
        verifyEqual(TestCase, Head(Ic).getVal('EXPTIME'), 20);
    end
end

function localVerifyFiles(TestCase, Dir, D)
    [Cat, Head] = pipeline.last.load.loadEpochCatMat(Dir);
    verifySize(TestCase, Cat, [3 2]);
    localVerify(TestCase, reshape(Cat.', 1, []), reshape(Head.', 1, []), D);
end

function localVerify(TestCase, Cat, Head, D)
    % Catalogs (if given) and headers are what the corrected pipeline gives
    for Ic = 1:numel(D.Cat0)
        if ~isempty(Cat)
            verifyEqual(TestCase, Cat(Ic).Catalog, D.Cat0{Ic}, 'AbsTol', 1e-9);
        end
        Z   = D.DZP(Ic) + D.CO(Ic);
        Val = cellfun(@(K) Head(Ic).getVal(K), {'PT_ZP','BACKMAG','LIMMAG','LIMMAGER','APC0_A1','APC0_A2','APC0_A4','APC0_PS'});
        verifyEqual(TestCase, Val, [25 - Z, 20 - Z, D.Lim(Ic,:), D.C0 + D.Off], 'AbsTol', 1e-9);
        Coef = cellfun(@(K) Head(Ic).getVal(K), {'APCX_A1','APCX_A2','APCX_A4','APCX_PS'; 'APCY_A1','APCY_A2','APCY_A4','APCY_PS'; ...
                                                 'APCXY_A1','APCXY_A2','APCXY_A4','APCXY_PS'});
        verifyEqual(TestCase, Coef, D.Slope + D.dSlope, 'AbsTol', 1e-9);
        verifyEqual(TestCase, Head(Ic).getVal('PT_1_V1'), D.Norm0(Ic)*10^(-0.4*Z), 'RelTol', 1e-12);
        verifyEqual(TestCase, Head(Ic).getVal('PT_FNORM'), 16*D.Norm0(Ic)*10^(-0.4*Z), 'RelTol', 1e-12);
    end
end

function Dir = localWrite(TestCase, D, Form)
    % The two MAT files of a visit, in the form of PipelineDemon.saveEpochCatMat
    Dir  = TestCase.applyFixture(matlab.unittest.fixtures.TemporaryFolderFixture).Folder;
    ProcCat  = reshape(D.Cat,  2, 3).';
    ProcHead = reshape(D.Head, 2, 3).';
    if Form == "plain"
        ProcCat  = reshape(struct('Catalog',{ProcCat.Catalog}, 'ColNames',{ProcCat.ColNames}, 'ColUnits',{ProcCat.ColUnits}), 3, 2);
        ProcHead = reshape({ProcHead.Data}, 3, 2);
    end
    save(fullfile(Dir, 'LAST_sci_proc_Cat_1.mat'),  'ProcCat',  '-v7');
    save(fullfile(Dir, 'LAST_sci_proc_Head_1.mat'), 'ProcHead', '-v7');
end

function B = localBytes(Dir)
    % Content of the two files
    B = {fileread(fullfile(Dir, 'LAST_sci_proc_Cat_1.mat')), fileread(fullfile(Dir, 'LAST_sci_proc_Head_1.mat'))};
end

function D = localVisit(Ver, Nbright, ScaleDZP, Offset, OwnSlopes)
    % 3 epochs x 2 crops, ordered by epoch, then crop, as written by version Ver, with
    % Nbright stars in the S/N range of the aperture correction. The DeltaZP of the
    % crops are multiplied by ScaleDZP. Offset: epochs minus coadd, per crop. OwnSlopes:
    % the epochs have their own x, y and xy terms of the aperture correction (default:
    % as the version wrote them).
    if nargin < 5
        OwnSlopes = [];
    end
    if nargin < 4
        Offset = [0 0];
    end
    if nargin < 2
        Nbright = 60;
    end
    if nargin < 3
        ScaleDZP = [1 1];
    end
    Num      = str2double(regexp(Ver, '\d+', 'match'));
    Nafter   = 0;
    if contains(Ver, "-")
        Nafter = Num(4);
    end
    IsScalar = Num(2) < 3;                                  % one constant per crop
    HasOff   = Num(2) == 4 && Nafter >= 7;                  % the epoch constant of the surface
    Sign     = 1 - 2*(Num(2) == 4 && Nafter >= 20);         % +1: DeltaZP added
    D.OwnZP  = Num(2) == 4 && Nafter >= 23;                 % PT_ZP and BACKMAG of the epoch
    OwnFNorm = Num(2) == 4 && Nafter >= 27;                 % PT_FNORM of the epoch
    if isempty(OwnSlopes)
        OwnSlopes = Num(2) == 4 && Nafter >= 53;            % all the coefficients of the epoch
    end

    rng(1561);
    Nstar   = 100;  Sc = 1.25/3600;  Norm = [0.50 0.45];
    D.DZP   = reshape((ScaleDZP .* [0.030 -0.012; 0.004 0.150; -0.034 -0.138]).', 1, []);
    D.CO    = repmat(Offset, 1, 3);
    D.Norm0 = repmat(Norm, 1, 3);
    D.C0    = [-0.25 -0.08 0.04 0.18];                      % A1 A2 A4 PS
    D.Off   = [-0.012 -0.004 0.003 0.009];
    Slope   = [0.05 0.02 -0.01 0.03; 0.01 -0.01 0.02 -0.02; 0 0.005 0 0.01];   % APCX, APCY, APCXY
    D.Slope  = Slope;
    D.dSlope = [0.006 -0.004 0.003 0.008; -0.005 0.002 0.004 -0.006; 0.002 0.001 -0.003 0.004];   % in the epochs
    Applied = [0.02 0.01 -0.01 -0.03];
    Tags    = {'A1','A2','A4','PS'};
    for Icrop = 1:2
        X  = 1 + 1715*rand(Nstar,1);   Y  = 1 + 1715*rand(Nstar,1);
        xn = (X - 858.5)/857.5;        yn = (Y - 858.5)/857.5;
        Surf{Icrop} = D.C0 + [xn, yn, xn.*yn]*Slope; %#ok<AGROW>
        SN{Icrop}   = [40 + 400*rand(Nbright,1); 6 + 20*rand(Nstar - Nbright,1)]; %#ok<AGROW>
        Pos{Icrop}  = [X, Y, 100 + (X - 858.5)*Sc/cosd(30), 30 + (Y - 858.5)*Sc, 10.^(3 + 1.5*rand(Nstar,1))]; %#ok<AGROW>
        D.CoaddCat(Icrop)  = localCat(Pos{Icrop}, Surf{Icrop}, zeros(1,4), SN{Icrop}, 25);
        CoefC = {};
        for It = 1:4
            CoefC = [CoefC; {['APC0_' Tags{It}], D.C0(It); ['APCX_' Tags{It}], Slope(1,It); ...
                             ['APCY_' Tags{It}], Slope(2,It); ['APCXY_' Tags{It}], Slope(3,It)}]; %#ok<AGROW>
        end
        D.CoaddHead(Icrop) = localHead([{'CROPID',Icrop; 'PT_1_V1',Norm(Icrop); 'PT_FNORM',16*Norm(Icrop); 'PT_ZP',25; 'SNCHI2',0.012}; CoefC]);
    end
    for Ic = 1:6
        Icrop = 2 - mod(Ic, 2);  Iep = ceil(Ic/2);  Z = D.DZP(Ic);
        CO    = D.CO(Ic);
        xn    = (Pos{Icrop}(:,1) - 858.5)/857.5;   yn = (Pos{Icrop}(:,2) - 858.5)/857.5;
        Need  = Surf{Icrop} + D.Off + [xn, yn, xn.*yn]*D.dSlope;   % the correction the epoch needs
        PosE  = Pos{Icrop};
        PosE(:,5) = PosE(:,5) .* 10.^(-0.4*(Z + CO));       % the same stars through the transparency of the epoch
        Right = localCat(PosE, Need, Need, SN{Icrop}, 25 - Z - CO);
        Given = Surf{Icrop} + HasOff*D.Off;
        if OwnSlopes
            Given = Need;
        end
        if IsScalar
            Given = Applied;
        end
        D.Cat0{Ic}  = Right.Catalog;
        D.Lim(Ic,:) = localLimMag(Right);
        D.Cat(Ic)   = localCat(PosE, Need, Given, SN{Icrop}, 25 + Sign*Z);
        Lim  = localLimMag(D.Cat(Ic));
        Name = sprintf('LAST.01.01.01_20260118.1949%02d.000_clear_0001_%03d_001_%03d_sci_proc_Image_1.fits', 10+Iep, Iep, Icrop);
        Keys = {'CROPID',Icrop; 'FILENAME',Name; 'PIPEVER',char(Ver); 'PT_1_V1',Norm(Icrop)*10^(Sign*0.4*Z); ...
                'PT_FNORM',16*Norm(Icrop)*10^(-OwnFNorm*0.4*Z); 'PT_ZP',25 - D.OwnZP*Z; 'BACKMAG',20 - D.OwnZP*Z; 'LIMMAG',Lim(1); 'LIMMAGER',Lim(2); 'CCDSEC','[1 1716 1 1716]'};
        Tags = {'A1','A2','A4','PS'};
        for It = 1:4
            Own  = OwnSlopes*D.dSlope(:,It);
            Keys = [Keys; {['APC0_' Tags{It}], D.C0(It) + HasOff*D.Off(It); ['APCX_' Tags{It}], Slope(1,It) + Own(1); ...
                           ['APCY_' Tags{It}], Slope(2,It) + Own(2); ['APCXY_' Tags{It}], Slope(3,It) + Own(3)}]; %#ok<AGROW>
        end
        D.Head(Ic) = localHead(Keys);
    end
end

function Cat = localCat(Pos, Need, Given, SN, ZP)
    % Catalog of stars whose apertures need the correction Need and were given Given
    F3  = Pos(:,5);
    Fx  = F3 .* 10.^(0.4*Need);
    Z   = zeros(size(F3));
    Mag = ZP - 2.5*log10([Fx, F3]) + [Given + zeros(size(Need)), Z];
    Cat = AstroCatalog({[Pos, Fx, SN, Mag, Z, Z+1, Z+0.01, Z+ZP]}, 'ColNames', ...
        {'X','Y','RA','Dec','FLUX_APER_3','FLUX_APER_1','FLUX_APER_2','FLUX_APER_4','FLUX_PSF','SN', ...
         'MAG_APER_1','MAG_APER_2','MAG_APER_4','MAG_PSF','MAG_APER_3','FLAGS','PSF_CHI2DOF','MAGERR_PSF','AB_ZP'});
end

function Lim = localLimMag(Cat)
    % [LIMMAG LIMMAGER] as the pipeline computes them
    AI = AstroImage;
    AI.CatData = Cat;
    [~, R] = imProc.calib.limmag(AI);
    Lim = [R.LimMag, R.LimMagErr];
end

function H = localHead(Keys)
    Keys(:,3) = {''};
    H = AstroHeader();
    H.Data = Keys;
end
