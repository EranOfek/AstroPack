function tests = test_pipelineIImDefaults
    % Unit tests for pipeline.last.pipes.pipelineIImDefaults and pipelineIImSetArg.
    %
    % The defaults structure must list every argument of every block of
    % pipelineIIm (except those set at run time), its Shortcuts must be the
    % keys of pipelineIIm, and the values that differ from the blocks' own
    % defaults must be the known ones, so that a changed block default
    % is noticed. Also checks that pipelineIIm applies the keys given.

    tests = functiontests(localfunctions);
end


function testEveryBlockArgumentListed(testCase)
    % Each block structure has exactly the arguments of its block, minus the run-time ones
    P = pipeline.last.pipes.pipelineIImDefaults;
    Map = blockFunctions();
    Blocks = fieldnames(Map);
    for Ib=1:1:numel(Blocks)
        D = blockArgDefaults(Map.(Blocks{Ib}));
        Expected = fieldnames(D);
        Runtime = runtimeOf(P, Blocks{Ib});
        Expected = setdiff(Expected, Runtime);
        Got = fieldnames(P.(Blocks{Ib}));
        verifyEmpty(testCase, setdiff(Expected, Got), sprintf('%s: arguments missing in pipelineIImDefaults', Blocks{Ib}));
        verifyEmpty(testCase, setdiff(Got, Expected), sprintf('%s: arguments not in the block', Blocks{Ib}));
    end
    % every block of the structure is a block of pipelineIIm
    Extra = setdiff(fieldnames(P), [Blocks; {'Wrapper';'RuntimeArgs';'Shortcuts'}]);
    verifyEmpty(testCase, Extra);
end


function testKnownDifferencesFromBlockDefaults(testCase)
    % The values that differ from the blocks' own defaults are exactly the known ones
    P = pipeline.last.pipes.pipelineIImDefaults;
    Map = blockFunctions();
    Blocks = fieldnames(Map);
    Diff = {};
    for Ib=1:1:numel(Blocks)
        D = blockArgDefaults(Map.(Blocks{Ib}));
        Names = fieldnames(P.(Blocks{Ib}));
        for In=1:1:numel(Names)
            if ~isequal(P.(Blocks{Ib}).(Names{In}), D.(Names{In}))
                Diff{end+1} = sprintf('%s.%s', Blocks{Ib}, Names{In}); %#ok<AGROW>
            end
        end
    end
    Known = {'readRefs.Warn', 'prepNew.populatePSFArgs', ...
             'subtractPairs.subtractionDArgs', 'subtractPairs.subtractionSArgs', 'subtractPairs.subtractionScorrArgs'};
    verifyEqual(testCase, sort(Diff), sort(Known));
end


function testShortcutsAreTheKeys(testCase)
    % The Shortcuts are the keys of pipelineIIm, and each path exists
    P = pipeline.last.pipes.pipelineIImDefaults;
    Keys = pipelineIImKeys();
    verifyEqual(testCase, sort(fieldnames(P.Shortcuts)), sort(Keys));
    Shortcuts = fieldnames(P.Shortcuts);
    for Ik=1:1:numel(Shortcuts)
        Paths = P.Shortcuts.(Shortcuts{Ik});
        for Ip=1:1:numel(Paths)
            Parts = strsplit(Paths{Ip}, '.');
            verifyTrue(testCase, isfield(P, Parts{1}) && isfield(P.(Parts{1}), Parts{2}), Paths{Ip});
        end
    end
end


function testSetArgNested(testCase)
    % pipelineIImSetArg replaces a nested key and appends a missing one
    P = pipeline.last.pipes.pipelineIImDefaults;
    P = pipeline.last.pipes.pipelineIImSetArg(P, 'makeDiffPairs.Margin', 32);
    verifyEqual(testCase, P.makeDiffPairs.Margin, 32);
    P = pipeline.last.pipes.pipelineIImSetArg(P, 'subtractPairs.subtractionSArgs.smearTemplateArgs.StarCatName', 'GAIADR4');
    P = pipeline.last.pipes.pipelineIImSetArg(P, 'subtractPairs.subtractionSArgs.smearTemplateArgs.StarProperMotion', false);
    C = P.subtractPairs.subtractionSArgs{2};
    verifyEqual(testCase, C, {'StarCone',[], 'StarProperMotion',false, 'StarCatName','GAIADR4'});
    P = pipeline.last.pipes.pipelineIImSetArg(P, 'findCandidates.findTransientsArgs.Threshold', 6);
    verifyEqual(testCase, P.findCandidates.findTransientsArgs, {'Threshold', 6});
    verifyError(testCase, @() pipeline.last.pipes.pipelineIImSetArg(P, 'noBlock.X', 1), 'pipelineIImSetArg:Block');
end


function testWrapperAppliesKeys(testCase)
    % pipelineIIm writes the keys given into Info.Args (no data: it stops at the RefPath check)
    [~, ~, ~, ~, Status, Info] = pipeline.last.pipes.pipelineIIm(tempname, 'RefPath',tempname, ...
                                     'Margin',32, 'MinOwnedPix',5e4, 'GaiaProperMotion',false, ...
                                     'SubselectionFalse',{}, 'ProductPath','/x', 'SigmaAst',0.05);
    verifyFalse(testCase, Status.Success);
    A = Info.Args;
    verifyEqual(testCase, A.makeDiffPairs.Margin, 32);
    verifyEqual(testCase, A.makeDiffPairs.MinOwnedPix, 5e4);
    verifyFalse(testCase, A.prepRef.GaiaProperMotion);
    verifyFalse(testCase, A.prepNew.GaiaProperMotion);
    verifyFalse(testCase, A.matchKnown.GaiaProperMotion);
    verifyEqual(testCase, A.subtractPairs.subtractionSArgs{2}, {'StarCone',[], 'StarProperMotion',false});
    verifyEqual(testCase, A.buildTCL.SubselectionFalse, {});
    verifyEqual(testCase, A.evalInjection.SubselectionFalse, {});
    verifyEqual(testCase, A.saveProducts.Path, '/x');
    verifyEqual(testCase, A.subtractPairs.subtractionScorrArgs, {'IncludeAstromNoise',true, 'SigmaAstNew',0.05, 'SigmaAstRef',0.05});
    % a key not given keeps the default
    P = pipeline.last.pipes.pipelineIImDefaults;
    verifyEqual(testCase, A.registerPairs, P.registerPairs);
    % 'Defaults' replaces the whole structure
    P.makeDiffPairs.OwnerStep = 8;
    [~, ~, ~, ~, ~, Info] = pipeline.last.pipes.pipelineIIm(tempname, 'RefPath',tempname, 'Defaults',P);
    verifyEqual(testCase, Info.Args.makeDiffPairs.OwnerStep, 8);
end


% ----- helpers -----

function Map = blockFunctions()
    % The block structures of pipelineIImDefaults and their functions
    Map.findRefsForNew    = 'pipeline.last.reference.findRefsForNew';
    Map.readRefs          = 'pipeline.last.reference.readRefs';
    Map.prepRef           = 'imProc.sub.prepSubImage';
    Map.prepNew           = 'imProc.sub.prepSubImage';
    Map.makeDiffPairs     = 'imProc.sub.makeDiffPairs';
    Map.registerPairs     = 'imProc.sub.registerPairs';
    Map.subtractPairs     = 'imProc.sub.subtractPairs';
    Map.findCandidates    = 'imProc.sub.findCandidates';
    Map.matchKnown        = 'pipeline.last.transients.matchKnown';
    Map.flagCandidates    = 'pipeline.last.transients.flagCandidates';
    Map.buildTCL          = 'pipeline.last.transients.buildTCL';
    Map.pairProducts      = 'imProc.sub.pairProducts';
    Map.saveProducts      = 'pipeline.last.transients.saveProducts';
    Map.makeInjectionList = 'imProc.sub.makeInjectionList';
    Map.injectSources     = 'imProc.sub.injectSources';
    Map.evalInjection     = 'imProc.sub.evalInjection';
end


function R = runtimeOf(P, Block)
    % The top-level run-time arguments of a block, from P.RuntimeArgs
    R = {};
    for I=1:1:numel(P.RuntimeArgs)
        Parts = strsplit(P.RuntimeArgs{I}, '.');
        if strcmp(Parts{1}, Block) && numel(Parts)==2
            R{end+1} = Parts{2}; %#ok<AGROW>
        end
    end
end


function Keys = pipelineIImKeys()
    % The name-value keys of pipelineIIm, without 'Defaults' and the '<block>Args' cells
    D = blockArgDefaults('pipeline.last.pipes.pipelineIIm');
    Keys = fieldnames(D);
    BlockCells = strcat(fieldnames(blockFunctions()), 'Args');
    Keys = Keys(~strcmp(Keys, 'Defaults') & ~ismember(Keys, BlockCells));
end


function D = blockArgDefaults(FunName)
    % The arguments of a function and their defaults, read from its arguments block
    Lines = strsplit(fileread(which(FunName)), newline);
    I = find(~cellfun(@isempty, regexp(Lines, '^\s*arguments\s*$', 'once')), 1) + 1;
    D = struct();
    Buf = '';
    Done = false;
    while ~Done
        % drop a trailing comment (no quotes after the %)
        L = regexprep(Lines{I}, '%[^''"]*$', '');
        if ~isempty(regexp(Lines{I}, '^\s*end\s*$', 'once'))
            Done = true;
        elseif ~isempty(regexp(L, '\.\.\.\s*$', 'once'))
            % a continued line
            Buf = [Buf, regexprep(L, '\.\.\.\s*$', ' ')]; %#ok<AGROW>
        else
            Buf = [Buf, L]; %#ok<AGROW>
            Tok = regexp(Buf, '^\s*Args\.(\w+)(?:\s+\w+)?\s*=\s*(.*?);?\s*$', 'tokens', 'once');
            if ~isempty(Tok)
                D.(Tok{1}) = eval(Tok{2});
            end
            Buf = '';
        end
        I = I + 1;
    end
end
