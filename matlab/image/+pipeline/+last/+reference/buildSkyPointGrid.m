function [RefGrid, RefWCS, RefName] = buildSkyPointGrid(RA, Dec, RefName, Naxis1, Naxis2, PixScale)
    % build a one-row-per-point RefGrid (and matching WCS array) for ad hoc sky-point reference images
    % Input  : - [deg] array of sky point RA.
    %          - [deg] array of sky point Dec, matching RA element-by-element.
    %          - output filename tag(s) matching RA/Dec. If empty, defaults to sequential "1","2",...
    %          - image size along X [pix].
    %          - image size along Y [pix].
    %          - pixel scale [arcsec/pix].
    % Output : - RefGrid table with columns RA, Dec, RA1..RA4, Dec1..Dec4 (image center and corners).
    %            The corners are at the image edges (pixels 0.5 and Naxis+0.5), in the order
    %            of buildRefGrid: (+X,+Y), (+X,-Y), (-X,-Y), (-X,+Y) from the centre (issue #1559).
    %          - array of North-oriented AstroWCS objects, one per point.
    %          - resolved RefName string array.
    % Author : A.M. Krassilchtchikov (2026 Jul)
    % Example: [G, W, N] = pipeline.last.reference.buildSkyPointGrid([210.8 10.7], [54.3 41.3], [], 1716, 1716, 1.25);
    if numel(RA) ~= numel(Dec)
        error('RA and Dec must have the same number of elements');
    end
    Npt = numel(RA);
    if isempty(RefName)
        RefName = string(1:Npt);
    else
        RefName = string(RefName);
        if numel(RefName) ~= Npt
            error('RefName must have the same number of elements as RA/Dec');
        end
    end

    RefGrid = table();
    RefGrid.RA  = RA(:);
    RefGrid.Dec = Dec(:);

    RefWCS(Npt,1) = AstroWCS;
    for Ipt = 1:Npt
        % North-oriented WCS (no PA given)
        RefWCS(Ipt) = AstroWCS.buildSimpleWCS(RA(Ipt), Dec(Ipt), 'Naxis1',Naxis1, 'Naxis2',Naxis2, 'PixScale',PixScale);
        % corners at the image edges, in the order of buildRefGrid
        [CornRA, CornDec] = RefWCS(Ipt).xy2sky([Naxis1; Naxis1; 0; 0] + 0.5, [Naxis2; 0; 0; Naxis2] + 0.5, 'OutUnits','deg');
        RefGrid.RA1(Ipt)  = CornRA(1); RefGrid.Dec1(Ipt) = CornDec(1);
        RefGrid.RA2(Ipt)  = CornRA(2); RefGrid.Dec2(Ipt) = CornDec(2);
        RefGrid.RA3(Ipt)  = CornRA(3); RefGrid.Dec3(Ipt) = CornDec(3);
        RefGrid.RA4(Ipt)  = CornRA(4); RefGrid.Dec4(Ipt) = CornDec(4);
    end
end
