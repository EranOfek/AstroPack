function fixRADecExtremes(A,ExtensionAngle)
% fixing function for previously analized data which has it inconsistent
    arguments
        A AstroTracklet
        ExtensionAngle = 1.25*10/2/3600; % hardwired default: plate scale*half slice width
    end

    for k=1:numel(A)
        if ~isempty(A(k).RA) && ~isempty(A(k).ExtentIndices) && ...
                A(k).ExtentIndices(2)>A(k).ExtentIndices(1)
            % Inferences on this streak based on the stored data
            acc=A(k).ExtentIndices;
            [RAext, Decext] = imUtil.streaks.extendCircleArc(A(k).RA(acc),...
                                              A(k).Dec(acc), ExtensionAngle);
            A(k).RAExtremes = RAext;
            A(k).DecExtremes = Decext;
        else
            A(k).RAExtremes=[];
            A(k).DecExtremes=[];
        end
    end
