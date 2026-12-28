function P = pipelineIImSetArg(P, Path, Val)
    % Set one value in the arguments structure of pipelineIIm.
    %   The structure is that of pipeline.last.pipes.pipelineIImDefaults:
    %   one structure per block, whose nested arguments are key,val cells.
    %   A nested key is replaced if present, else appended.
    % Input  : - The arguments structure (pipelineIImDefaults).
    %          - The path of the value: 'Wrapper.<Name>' or
    %            '<block>.<Arg>[.<Arg>...]', where the parts after the
    %            block argument are keys inside its nested key,val cells,
    %            e.g. 'subtractPairs.subtractionSArgs.smearTemplateArgs.StarCone'.
    %          - The value.
    % Output : - The arguments structure with the value set.
    % Author : Dana Kovaleva (Dec 2026)
    % Example: P = pipeline.last.pipes.pipelineIImDefaults;
    %          P = pipeline.last.pipes.pipelineIImSetArg(P, 'makeDiffPairs.Margin', 32);
    %          P = pipeline.last.pipes.pipelineIImSetArg(P, 'subtractPairs.subtractionDArgs.DumpComplexPath', '/tmp');

    arguments
        P struct
        Path
        Val
    end

    % the block (or Wrapper) and its argument, then the nested keys
    Parts = strsplit(char(Path), '.');
    if numel(Parts) < 2
        error('pipelineIImSetArg:Path', 'The path %s must be <block>.<Arg>[.<Arg>...]', Path);
    end
    if ~isfield(P, Parts{1})
        error('pipelineIImSetArg:Block', 'No block %s in the arguments structure', Parts{1});
    end
    if numel(Parts)==2
        P.(Parts{1}).(Parts{2}) = Val;
    else
        P.(Parts{1}).(Parts{2}) = setInCell(P.(Parts{1}).(Parts{2}), Parts(3:end), Val);
    end
end


function C = setInCell(C, Keys, Val)
    % Set Keys{1} in the key,val cell C (appended if missing), going down
    % into the nested cells for the next keys
    Ikey = 2.*find(strcmp(C(1:2:end), Keys{1}), 1, 'last') - 1;
    if isempty(Ikey)
        C = [C, Keys(1), {{}}];
        Ikey = numel(C) - 1;
    end
    if isscalar(Keys)
        C{Ikey+1} = Val;
    else
        C{Ikey+1} = setInCell(C{Ikey+1}, Keys(2:end), Val);
    end
end
