function fixRADecExtremes(A)
% fixing function for previously analized data which has it inconsistent
for k=1:numel(A)
    if ~isempty(A(k).RA) && ~isempty(A(k).ExtentIndices) && ...
            A(k).ExtentIndices(2)>A(k).ExtentIndices(1)
        % Inferences on this streak based on the stored data
        acc=A(k).ExtentIndices;
        A(k).RAExtremes=A(k).RA(acc);
        A(k).DecExtremes=A(k).Dec(acc);
    else
        A(k).RAExtremes=[];
        A(k).DecExtremes=[];        
    end
end
