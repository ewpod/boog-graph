import { Autocomplete } from "./autocomplete.js";

// Map the player's full name to the player information.
let players = new Map();
// Map each player's name stripped of diacritics to the full name.
let PLAYER_NAMES = new Map();

let autocomplete = new Autocomplete('autocomplete-results', 'player-choice', try_add_player_name);


function init() {
    fetch('boog.json')
        .then((response) => response.json())
        .then(load_players)
        .then(setup_events);
}

function load_players(boog_json) {
    let all_names = [];
    for (let player_name in boog_json) {
        all_names.push(player_name);
        let cumulative = [];
        let by_age = [];
        let hof = [];
        let bbwaa = [];
        let seasons = boog_json[player_name];
        for (let season of seasons) {
            cumulative.push([season[0], season[2], player_name]);
            by_age.push([season[0], season[1], player_name]);
            hof.push([season[0], season[3], player_name]);
            bbwaa.push([season[0], season[4], player_name])
        }
        let player = new Map();
        player.set('cumulative', cumulative);
        player.set('age', by_age);
        player.set('hof', hof);
        player.set('bbwaa', bbwaa);
        players.set(player_name, player);

        PLAYER_NAMES.set(normalize_name(player_name), player_name);
    }

    let collator = new Intl.Collator('en');
    all_names.sort(collator.compare);
}

// Strip diacritics and convert to lowercase to make it easy to search.
// Got the normalize + regex replace from https://stackoverflow.com/a/69623589.
function normalize_name(name) {
    const no_diacritics = name.normalize("NFKD").replace(/[\u0300-\u036f]/g, "");
    return no_diacritics.toLocaleLowerCase();
}

function setup_events() {
    let name_input = document.getElementById('player-choice');
    if (!name_input) {
        return;
    }
    name_input.addEventListener('keyup', (ev) => autocomplete.keyevents(ev));
    name_input.addEventListener('input', populate_autocomplete);
    name_input.addEventListener('focus', populate_autocomplete);
    name_input.addEventListener('blur', () => autocomplete.hide());
    name_input.addEventListener('change', select_player);

    let results = document.getElementById('autocomplete-results');
    results.addEventListener('click', (ev) => autocomplete.click(ev));
    // Cancel event propagation on mousedown for the autocomplete results to
    // cancel firing the blur event from the input losing focus. The click
    // event will fire and do the hiding instead.
    results.addEventListener('mousedown', (ev) => ev.preventDefault());

    let graph = document.getElementById('create');
    if (!graph) {
        return;
    }
    graph.addEventListener('click', create_graph);

    // Attach event to copy canvas to the clipboard.
    for (const anchor of document.getElementsByTagName('a')) {
        if (anchor.id.endsWith('-clipboard')) {
            anchor.addEventListener('click', copy_canvas_to_clipboard);
        }
    }
}

function filter_names(name_search) {
    let search_tokens = name_search.split(" ");
    let matches = [];
    for (const name of PLAYER_NAMES.keys()) {
        if (search_tokens.every((token) => name.includes(token))) {
            matches.push(PLAYER_NAMES.get(name));
        }
    }
    return matches;
}

function populate_autocomplete(ev) {
    let element = ev.target;

    const name_search = normalize_name(element.value.trim());
    if (name_search.length > 0) {
        let matches = filter_names(name_search);
        autocomplete.populate(matches);
    }
    else {
        autocomplete.hide();
    }
}

function select_player(ev) {
    // For insert events, only check when an autocompleted option is selected.
    // This does mean typing in the full name will not be considered until
    // pressing enter or selecting away.
    if (ev.type === 'input' && ev.inputType != 'insertReplacementText') {
        return;
    }
    let player_name = ev.target.value.trim();
    // If a player was successfully added, then clear the input box to allow
    // easily adding the next player.
    if (try_add_player_name(player_name)) {
        ev.target.value = "";
        autocomplete.hide();
    }
}

// Try to add this player's name. Function will check validity of name and
// return a boolean if they were added.
function try_add_player_name(player_name) {
    if (player_name === "" || !players.has(player_name)) {
        return false;
    }

    return add_player_to_list(player_name);
}

function add_player_to_list(player_name) {
    let player_list = document.getElementById('chosen-players');
    if (!player_list) {
        return;
    }

    // Check if the player is already in the list to avoid duplicates.
    for (let node of player_list.childNodes) {
        if (node.dataset && node.dataset.playerName === player_name) {
            return true;
        }
    }

    let player_li = document.createElement('li');
    let name = document.createTextNode(player_name);
    let link_before = document.createTextNode(' (');
    let link_after = document.createTextNode(')');
    let remove_link = document.createElement('a');
    remove_link.innerText = 'remove';
    remove_link.href = '#';
    remove_link.dataset.playerName = player_name;
    remove_link.addEventListener('click', remove_player);
    player_li.appendChild(name);
    player_li.appendChild(link_before);
    player_li.appendChild(remove_link);
    player_li.appendChild(link_after);
    player_li.dataset.playerName = player_name;
    player_list.appendChild(player_li);

    // add 'Remove All' button if not present
    if (!document.getElementById('remove-all')) {
        let players_div = document.getElementById('add-players');
        let remove_all = document.createElement('button');
        remove_all.id = 'remove-all';
        remove_all.innerText = 'Remove All Players';
        remove_all.addEventListener('click', remove_all_players);
        players_div.appendChild(remove_all);
    }

    return true;
}

function remove_all_players(ev) {
    ev.preventDefault();
    let player_list = document.getElementById('chosen-players');
    if (!player_list) {
        return;
    }

    while (player_list.firstChild) {
        player_list.removeChild(player_list.lastChild);
    }
    let remove_all_btn = document.getElementById('remove-all');
    if (!remove_all_btn) {
        return;
    }
    remove_all_btn.remove();
}

function remove_player(ev) {
    ev.preventDefault();
    let player_list = document.getElementById('chosen-players');
    if (!player_list) {
        return;
    }

    let target = ev.target;
    let target_player = target.dataset.playerName;
    for (let node of player_list.childNodes) {
        if (node.dataset && node.dataset.playerName === target_player) {
            player_list.removeChild(node);
            break;
        }
    }
}

function create_graph() {
    let player_list = document.getElementById('chosen-players');
    if (!player_list || !player_list.hasChildNodes()) {
        return;
    }

    let cumulative = [];
    let by_age = [];
    let hof = [];
    let bbwaa = [];
    for (let node of player_list.childNodes) {
        if (!node.dataset || !node.dataset.playerName) {
            continue;
        }
        const name = node.dataset.playerName;
        let player_data = players.get(name);
        cumulative.push(player_data.get('cumulative'));
        by_age.push(player_data.get('age'));
        hof.push(player_data.get('hof'));
        bbwaa.push(player_data.get('bbwaa'));
    }

    graph_points('cumulative', cumulative, "Cumulative BOOG", "BOOG Score");
    svg_to_image('cumulative');
    graph_points('age', by_age, "BOOG By Age", "BOOG Score");
    svg_to_image('age');
    graph_points('hof', hof, "Hall of Fame Chances By Age", "Probability", true);
    svg_to_image('hof');
    graph_points('bbwaa', bbwaa, "BBWAA Induction Chances By Age", "Probability", true);
    svg_to_image('bbwaa');
}

function graph_points(element_id, seasons, title, y_label_text, y_percentage = false) {
    const graph_dimensions = {
        height: 500,
        width: 800,
        legend: 200,
        margin: 10,
        top: 50,
        right: 10,
        bottom: 50,
        left: 60,
    };

    const legend_dimensions = {
        box: 30,
        line_height: 25,
    };

    // Clear any existing graphs first.
    d3.select(`#${element_id}`).selectAll('svg').remove();

    let svg = d3.select(`#${element_id}`)
        .append('svg')
        .attr('height', graph_dimensions.height + graph_dimensions.top + graph_dimensions.bottom)
        .attr('width', graph_dimensions.width + graph_dimensions.left + graph_dimensions.right + graph_dimensions.legend);

    // Add the title.
    svg.append('text')
        .attr('x', '50%')
        .attr('y', (graph_dimensions.top + graph_dimensions.margin) / 2)
        .attr('font-size', '150%')
        .style('text-anchor', 'middle')
        .text(() => title)
        ;

    // Add the labels for the axes.
    const x_label_y = graph_dimensions.top + graph_dimensions.height + graph_dimensions.bottom - graph_dimensions.margin;
    svg.append('text')
        .attr('x', '50%')
        .attr('y', x_label_y)
        .style('text-anchor', 'middle')
        .text(() => "Age (years)")
        ;
    svg.append('text')
        .attr('x', graph_dimensions.margin)
        .attr('y', '50%')
        .attr('transform', `rotate(-90 ${graph_dimensions.margin} ${x_label_y / 2 - graph_dimensions.margin})`)
        .style('text-anchor', 'middle')
        .text(() => y_label_text)
        ;

    // Create the graph.
    let graph = svg
        .append('g')
        .attr('transform', `translate(${graph_dimensions.left}, ${graph_dimensions.top})`)
        ;

    const age_extents = seasons.flatMap((season) => d3.extent(season, d => d[0]));
    const x_axis = d3.scaleLinear()
        .domain(d3.extent(age_extents))
        .range([0, graph_dimensions.width])
        ;
    const x_ticks = x_axis.ticks().filter(Number.isInteger);
    graph.append('g')
        .attr('transform', `translate(0, ${graph_dimensions.height})`)
        .call(d3.axisBottom(x_axis).tickValues(x_ticks).tickFormat(d3.format("d")));

    const boog_extents = seasons.flatMap((season) => d3.extent(season, d => d[1]));
    const y = d3.scaleLinear()
        .domain(d3.extent(boog_extents))
        .range([graph_dimensions.height, 0])
        .nice();
    let y_axis_formatter = (x) => x;
    // If the y-axis uses percentages then format them to a pretty xx% rather
    // than keeping them in the range of [0, 1].
    if (y_percentage) {
        const y_ticks = y.ticks();
        const max_tick = y_ticks[y_ticks.length - 1] * 100;
        // If the last tick, the largest, is greater than the total number of
        // ticks, then use only integer labels. Otherwise include on decimal
        // digit.
        if (max_tick > y_ticks.length) {
            y_axis_formatter = d3.format(".0%");
        }
        else {
            y_axis_formatter = d3.format(".1%");
        }
    }
    const y_axis = d3.axisLeft(y)
        .tickSize(-graph_dimensions.width)
        .tickFormat(y_axis_formatter);
    graph.append('g')
        .attr('class', 'grid')
        .call(y_axis);

    const color = d3.scaleOrdinal(d3.schemeTableau10);
    // Use solid lines for the first run through of the color scheme and then
    // switch to increasingly dashed lines as the colors repeat.
    const color_count = d3.schemeTableau10.length;
    const stroke_width = seasons.map((_item, idx) => (Math.floor(idx / color_count)) * 5);
    let line_style = d3.scaleOrdinal(stroke_width);
    const line = d3.line()
        .x((d) => x_axis(d[0]))
        .y((d) => y(d[1]));
    graph.append('g')
        .attr('stroke-width', 2.5)
        .attr('fill', 'none')
        .selectAll('path')
        .data(seasons)
        .join('path')
            .attr('d', line)
            .attr('stroke', color)
            .attr('stroke-dasharray', line_style)
        ;

    // Create the legend.
    const names = seasons.flatMap((season) => season[0][2]);
    const legend_left = graph_dimensions.left + graph_dimensions.width + graph_dimensions.margin;
    const legend_top = graph_dimensions.top - graph_dimensions.margin;
    var legend_area = svg.append('g')
        .attr('transform', `translate(${legend_left}, ${legend_top})`);
    var legend = legend_area.selectAll('.legend')
        .data(names)
        .enter()
            .append('g')
            .attr('class', 'legend')
            .attr('transform', (d, i) => `translate(0, ${i * legend_dimensions.line_height})`)
        ;

    // TODO: Use same color variable instead of resetting.
    const color_names = d3.scaleOrdinal(d3.schemeTableau10);
    line_style = d3.scaleOrdinal(stroke_width);
    legend.append('line')
        .attr('x1', 0)
        .attr('x2', legend_dimensions.box)
        .attr('y1', legend_dimensions.box / 2)
        .attr('y2', legend_dimensions.box / 2)
        .attr('stroke', color_names)
        .attr('stroke-width', 6)
        .attr('stroke-dasharray', line_style)
        ;

    legend.append('text')
        .attr('x', legend_dimensions.box + 5)
        .attr('y', legend_dimensions.box / 2)
        .attr('dy', '.35em')
        .style('text-anchor', 'start')
        .text((d) => d)
        ;
}

function svg_to_image(element_id) {
    const element = document.getElementById(element_id);
    if (!element) {
        return;
    }
    const canvas_id = element_id + '-canvas';
    const canvas = document.getElementById(canvas_id);
    if (!canvas) {
        return;
    }
    const clipboard_id = element_id + '-clipboard';
    const clipboard_anchor = document.getElementById(clipboard_id);
    if (!clipboard_anchor) {
        return;
    }
    const view_id = element_id + '-view';
    const image_anchor = document.getElementById(view_id);
    if (!image_anchor) {
        return;
    }

    let svg;
    for (let child of element.childNodes) {
        if (child.nodeName === 'svg') {
            svg = child;
            break;
        }
    }

    const svg_xml = (new XMLSerializer()).serializeToString(svg);
    const svg_blob = new Blob([svg_xml], { type: 'image/svg+xml;charset=utf-8' });

    const url = URL.createObjectURL(svg_blob);

    const image = new Image();
    image.width = svg.width.baseVal.value;
    image.height = svg.height.baseVal.value;
    image.src = url;
    image.onload = function () {
        canvas.width = image.width;
        canvas.height = image.height;

        const ctx = canvas.getContext('2d');
        // Draw a white background first because the SVG is transparent.
        ctx.fillStyle = 'white';
        ctx.fillRect(0, 0, canvas.width, canvas.height);
        ctx.drawImage(image, 0, 0);
        URL.revokeObjectURL(url);
        let data = canvas.toDataURL('image/png');
        image_anchor.className = "";
        image_anchor.href = data;
        clipboard_anchor.className = "";
    };
}

async function canvas_to_blob(canvas) {
    return new Promise((resolve, reject) => {
        canvas.toBlob((blob) => {
            if (blob) {
                resolve(blob);
            }
            else {
                reject(new Error("Failed to convert canvas to blob"));
            }
        });
    });
}

function clipboard_write(blob) {
    const data = [new ClipboardItem({ [blob.type]: blob })];
    return navigator.clipboard.write(data);
}

async function copy_canvas_to_clipboard(ev) {
    ev.preventDefault();
    const element = ev.target;
    const parts = element.id.split('-');

    const canvas_id = `${parts[0]}-canvas`;
    const canvas = document.getElementById(canvas_id);
    if (!canvas) {
        return;
    }

    canvas_to_blob(canvas)
        .then(clipboard_write);
}


init();
