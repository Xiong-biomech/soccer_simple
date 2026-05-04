clear; 
clc; 
close all;

%% --------- SETTINGS ----------
path = 'E:\Xiong\Biomech\D_CO_Data\pky\soccer_joint_analogy\Dataset_Open\tracking_json';
cd(path);
outDir = 'out';
if ~isfolder(outDir), mkdir(outDir); end

jsonFiles = dir('attack_*.json');
fprintf('Found %d JSON files.\n', numel(jsonFiles));

for k = 1:numel(jsonFiles)
    jsonFile = jsonFiles(k).name;
    [~, baseName, ~] = fileparts(jsonFile);  % e.g. "attack_1"

    fprintf('[%02d/%02d] Processing %s...\n', k, numel(jsonFiles), jsonFile);

    try
        attack_viz_single(jsonFile, baseName, outDir);
    catch ME
        warning('Failed to process %s: %s', jsonFile, ME.message);
    end
end


function attack_viz_single(jsonFile, baseName, outDir)
% Visualize a single attack JSON file
% Inputs:
%   jsonFile - string, JSON filename (e.g., 'attack_1.json')
%   baseName - string, prefix for output files
%   outDir   - string, path to output directory

snapFrame = []; % snapshot frame; [] = middle
fps = 10;
pad = 5;

txt = fileread(jsonFile);
S = jsondecode(txt);

meta   = S.meta;
frames = S.frames;
nF = numel(frames);
assert(nF > 0, "No frames found in JSON.");

unwrap = @(v) local_unwrap(v);

attack_id = ""; team = "";
if isstruct(meta)
    if isfield(meta, "attack_id"), attack_id = string(unwrap(meta.attack_id)); end
    if isfield(meta, "team"),      team      = string(unwrap(meta.team));      end
end

% Build tidy tables
players = struct('frame',{},'period',{},'player_id',{},'team_side',{},'is_detected',{},'x',{},'y',{});
ball    = struct('frame',{},'period',{},'x',{},'y',{});
pCount = 0; bCount = 0;

for i = 1:nF
    fr = frames(i);
    fID = unwrap(fr.frame);
    per = unwrap(fr.period);

    % Ball
    bCount = bCount + 1;
    ball(bCount).frame  = double(fID);
    ball(bCount).period = double(per);
    ball(bCount).x      = double(unwrap(fr.ball.x_att));
    ball(bCount).y      = double(unwrap(fr.ball.y_att));

    % Players
    pls = fr.players;
    for j = 1:numel(pls)
        pl = pls(j);
        pCount = pCount + 1;

        players(pCount).frame       = double(fID);
        players(pCount).period      = double(per);
        players(pCount).player_id   = string(unwrap(pl.player_id));
        players(pCount).team_side   = string(unwrap(pl.team_side));
        players(pCount).is_detected = logical(unwrap(pl.is_detected));
        players(pCount).x           = double(unwrap(pl.x_att));
        players(pCount).y           = double(unwrap(pl.y_att));
    end
end

P = struct2table(players);
B = struct2table(ball);
B = sortrows(B, "frame");

% Save CSVs
writetable(P, fullfile(outDir, baseName + "_players_tidy.csv"));
writetable(B, fullfile(outDir, baseName + "_ball_tidy.csv"));

% Determine plot limits
xmin = min([min(P.x,[],'omitnan'), min(B.x,[],'omitnan')]) - pad;
xmax = max([max(P.x,[],'omitnan'), max(B.x,[],'omitnan')]) + pad;
ymin = min([min(P.y,[],'omitnan'), min(B.y,[],'omitnan')]) - pad;
ymax = max([max(P.y,[],'omitnan'), max(B.y,[],'omitnan')]) + pad;

if isempty(snapFrame)
    snapFrame = B.frame(round(height(B)/2));
end

%% Snapshot PNG
snapPng = fullfile(outDir, baseName + "_snapshot.png");

ball_traj = B(B.frame <= snapFrame, :);
cur = P(P.frame == snapFrame, :);

sizes = ones(height(cur),1) * 60;
sizes(~cur.is_detected) = 20;

fig = figure('Color','w','Position',[100 100 1100 650]);
ax = axes(fig); hold on; grid on; axis equal
xlim([xmin xmax]); ylim([ymin ymax]);
xlabel('x\_att'); ylabel('y\_att');
title(sprintf("Attack %s | frame %d | team=%s", attack_id, snapFrame, team));

plot(ball_traj.x, ball_traj.y, 'LineWidth', 1.5);
for side = ["home team","away team"]
    dps = P(P.team_side == side & P.frame <= snapFrame, :);
    u = unique(dps.player_id);
    for k = 1:numel(u)
        g = dps(dps.player_id == u(k), :);
        plot(g.x, g.y, 'LineWidth', 0.8, 'Color', [0 0 0 0.12]);
    end
end

for side = ["home team","away team"]
    c = cur(cur.team_side == side, :);
    if isempty(c), continue; end
    idx = find(cur.team_side == side);
    scatter(c.x, c.y, sizes(idx), 'filled', 'DisplayName', side);
end

b = B(B.frame == snapFrame, :);
scatter(b.x(1), b.y(1), 160, '*', 'LineWidth', 1.5, 'DisplayName', "ball");

legend('Location','northeast'); drawnow
set(fig, 'PaperPositionMode', 'auto');
print(fig, snapPng, '-dpng', '-r200');
close(fig);

%% Animated GIF
gifPath = fullfile(outDir, baseName + "_positions.gif");
frameIDs = unique(B.frame); frameIDs = sort(frameIDs);
delay = 1 / max(fps,1);

fig = figure('Color','w','Position',[100 100 1100 650]);
hold on; grid on; axis equal
xlim([xmin xmax]); ylim([ymin ymax]);
xlabel('x\_att'); ylabel('y\_att');

hHome = scatter(nan, nan, 60, 'filled', 'DisplayName','home team');
hAway = scatter(nan, nan, 60, 'filled', 'DisplayName','away team');
hBall = scatter(nan, nan, 160, '*', 'LineWidth', 1.5, 'DisplayName','ball');
hTrail = plot(nan, nan, 'LineWidth', 1.5);

legend('Location','northeast');

trailX = []; trailY = [];

for i = 1:numel(frameIDs)
    fID = frameIDs(i);
    cur = P(P.frame == fID, :);
    home = cur(cur.team_side == "home team", :);
    away = cur(cur.team_side == "away team", :);

    set(hHome, 'XData', home.x, 'YData', home.y);
    set(hAway, 'XData', away.x, 'YData', away.y);

    b = B(B.frame == fID, :);
    bx = b.x(1); by = b.y(1);

    set(hBall, 'XData', bx, 'YData', by);
    trailX(end+1) = bx; trailY(end+1) = by;
    set(hTrail, 'XData', trailX, 'YData', trailY);

    title(sprintf("Attack %s | frame %d | team=%s", attack_id, fID, team));
    drawnow

    fr = getframe(gcf);
    [im, map] = rgb2ind(fr.cdata, 256);

    if i == 1
        imwrite(im, map, gifPath, 'gif', 'LoopCount', inf, 'DelayTime', delay);
    else
        imwrite(im, map, gifPath, 'gif', 'WriteMode', 'append', 'DelayTime', delay);
    end
end

close(fig);
end



%% Helper
function v = local_unwrap(v)
    if iscell(v) && numel(v) == 1
        v = v{1};
    end
    if (isnumeric(v) || islogical(v) || isstring(v)) && numel(v) == 1
        v = v(1);
    end
end
