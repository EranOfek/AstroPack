function tests = test_buildRefImagesConfig
    % Unit tests for the configuration defaults of pipeline.last.reference.buildRefImages (issue #1560).
    %
    % The base paths in the loaded configuration are replaced by a folder that exists or by
    % one that does not: the latter gives the error buildRefImages:BasePath. A mock DB with no
    % images stops every field before any image is read.

    tests = functiontests(localfunctions);
end

function setup(testCase)
    testCase.TestData.Config = Configuration.getSingleton();
    testCase.TestData.Data   = testCase.TestData.Config.Data;   % restored in teardown
end

function teardown(testCase)
    testCase.TestData.Config.Data = testCase.TestData.Data;
end

%% Test Functions

function testConfigFileIsLoaded(testCase)
    % the file is loaded together with the rest of the configuration
    Data = testCase.TestData.Data;
    testCase.assertTrue(isfield(Data, 'LAST') && isfield(Data.LAST, 'Reference'), 'config/LAST.Reference.yml is not loaded.');
    testCase.verifyTrue(all(isfield(Data.LAST.Reference, {'DbHost','DbPort','OutputDir','BasePath_v0','BasePath_v1'})), ...
        'A setting is missing from config/LAST.Reference.yml.');
end

function testBasePathOfTheVersionIsUsed(testCase)
    % each InputVersion takes its own base path
    Config = testCase.TestData.Config;
    Config.Data.LAST.Reference.BasePath_v0 = {tempname};   % does not exist
    Config.Data.LAST.Reference.BasePath_v1 = {tempdir};
    Info = build('InputVersion','v1');
    testCase.verifyEqual(Info.RefMode, "skipped", 'The v1 base path must be used.');
    testCase.verifyError(@() build('InputVersion','v0'), 'buildRefImages:BasePath', 'The v0 base path must be used.');
end

function testArgumentOverridesConfig(testCase)
    % an argument of the call is preferred to the configuration
    Config = testCase.TestData.Config;
    Config.Data.LAST.Reference.BasePath_v1 = {tempname};
    Info = build('BasePath',{tempdir});
    testCase.verifyEqual(Info.RefMode, "skipped", 'The argument must override the configuration.');
end

function testMissingSettingsFallBack(testCase)
    % without the settings, or without the whole file, the old values of the code are used
    Config = testCase.TestData.Config;
    Config.Data.LAST.Reference = struct('FileName','');
    Info = build('BasePath',{tempdir});
    testCase.verifyEqual(Info.RefMode, "skipped", 'A configuration without settings must not fail.');
    Config.Data = rmfield(Config.Data, 'LAST');
    Info = build('BasePath',{tempdir});
    testCase.verifyEqual(Info.RefMode, "skipped", 'A missing configuration file must not fail.');
end

%% Helpers

function Info = build(varargin)
    % one ad hoc sky point without images in the DB; nothing is written
    DB = struct('query', @(Q) table());
    [~, Info] = pipeline.last.reference.buildRefImages([], 'DB',DB, 'RA',210.8, 'Dec',54.3, ...
        'Write2Disk',false, 'Verbose',0, varargin{:});
end
