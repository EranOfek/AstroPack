function A=importImUtilAstroStreak(~,imUtilA)
    % importer - translator from imUtil.streaks.AstroStreak
    %  TODO: empty fields are to be handled gracefully

    % count how may streaks we have to deal with, first:
    N=0;
    for i=1:numel(imUtilA)
        N=N+numel(imUtilA(i).Flux);
    end

    k=0;
    A=AstroTracklet.empty(0,N);
    for i=1:numel(imUtilA)
        imUtilA.setExtent; % if not already populated
        % once the flags were only based on the detected segment; fix that
        %  with the photometric extent if needed
        % FIXME - the hardwriting of image size and guard size is ugly,
        %   but hopefully this importer is transitional
        imUtilA.setIsEdge([1716,1716],20);
        for j=1:numel(imUtilA(i).Flux)
            k=k+1;
            A(k).Xdetect = imUtilA(i).X(:,j)';
            A(k).Ydetect = imUtilA(i).Y(:,j)';
            A(k).JD = imUtilA(i).JD;
            A(k).IsEdge = imUtilA(i).IsEdge(:,j)';
            A(k).Flux = imUtilA(i).Flux(j);
            A(k).FitPar = imUtilA(i).FitPar(:,j)';
            try
                A(k).ExtentIndices = imUtilA(i).Curve(j).ExtentIndices;
            catch
            end
            A(k).TransversePSF = imUtilA(i).Curve(j).TransversePSF;
            % curvature from A(k).FitPar(:,j)
            %  h"(t)/(1+h'(t)^2)^(3/2) at t=-b/2a
            try
                L = sqrt(diff(A(k).Xdetect)^2 + diff(A(k).Ydetect)^2);
                A(k).Curvature = 2*A(k).FitPar(1)./(L^2);
            catch
                A(k).Curvature = NaN;
            end
            % ID - not yet decided what it is

            % Slice properties:
            %  all these should have the same size, as the number of slices, or
            %  be empty. Maybe enforce a consistency check
            A(k).X = imUtilA(i).Curve(j).X;
            A(k).Y = imUtilA(i).Curve(j).Y;
            try
                A(k).RA = imUtilA(i).Curve(j).RA;
                A(k).Dec = imUtilA(i).Curve(j).Dec;
            catch
            end
%            imUtilA(i).RA, Dec may exist or not, and may be wrong
%             try
%                 A(k).RAExtremes = imUtilA(i).RA(:,j)';
%                 A(k).DecExtremes = imUtilA(i).Dec(:,j)';
%             catch
%             end
            A(k).fixRADecExtremes  % takes good care in all cases
            A(k).SliceFlux = imUtilA(i).Curve(j).Flux;
            A(k).TransverseSigma = imUtilA(i).Curve(j).TransverseSigma;
            A(k).Hmean = imUtilA(i).Curve(j).Hmean;
            A(k).Acceptable = imUtilA(i).Curve(j).Acceptable;
            % set time bounds as broad as the exposure window of the image,
            %  to start with. If later on extent, speed and direction are
            %  computed, they will be updated
            A(k).Tbounds=[imUtil.image.rollingShutterTime(A(k).JD(1),A(k).Y+A(k).Yoffset);...
                imUtil.image.rollingShutterTime(A(k).JD(2),A(k).Y+A(k).Yoffset)];
        end
    end
end
