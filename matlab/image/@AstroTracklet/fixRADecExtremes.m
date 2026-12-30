function fixRADecExtremes(A,ExtensionAngle,fitPoints)
% fixing function for previously analized data which has it inconsistent
    arguments
        A AstroTracklet
        ExtensionAngle = 1.25*10/2/3600; % hardwired default: plate scale*half slice width
        fitPoints = false; % false, use the extremal points; true, fit a great circle to all points
    end

    for k=1:numel(A)
        if ~isempty(A(k).RA) && ~isempty(A(k).ExtentIndices) && ...
                A(k).ExtentIndices(2)>A(k).ExtentIndices(1)
            % Inferences on this streak based on the stored data
            if ~fitPoints
                acc=A(k).ExtentIndices;
                [RAext, Decext] = imUtil.streaks.extendCircleArc(A(k).RA(acc),...
                    A(k).Dec(acc), ExtensionAngle);
            else
                acc= A(k).ExtentIndices(1)-1 +...
                    find(A(k).Acceptable(A(k).ExtentIndices(1):A(k).ExtentIndices(2)));
                [~, ~, RAExtremes, DecExtremes] = ...
                    imUtil.streaks.fitGreatCircle(A(k).RA(acc),A(k).Dec(acc));
                [RAext, Decext] = imUtil.streaks.extendCircleArc(RAExtremes,...
                    DecExtremes, ExtensionAngle);
            end
            A(k).RAExtremes = RAext;
            A(k).DecExtremes = Decext;
        else
            A(k).RAExtremes=[];
            A(k).DecExtremes=[];
        end
    end
