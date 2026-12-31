//! Compare Layers (#6395): what was added, removed or changed between two versions of a layer or
//! table, their records paired by the fields that identify them.
use super::*;
use crate::attribute_join::{JoinKey, KeyComparison, key_comparison};
use crate::control::Pace;
use rustgis_data::{RowRef, Zone};
use std::collections::hash_map::Entry;

const TOOL: &str = "Compare Layers";
/// The repeated keys a refusal names.
const NAMED_KEYS: usize = 5;
/// Fewer metres than a degree of latitude spans anywhere.
const DEGREE_M: f64 = 110_000.0;

fn invalid(what: &str) -> String {
    rustgis_data::error::ErrorCode::InvalidParameter.message(format!("{TOOL}: {what}"))
}

fn no_memory(e: TryReserveError) -> String {
    format!("{TOOL}: not enough memory for the comparison: {e}")
}

/// A field of the new version (`new`) and the same one in the old version.
#[derive(Clone, Copy)]
struct Pair {
    new: usize,
    old: usize,
}

/// One version: its layer and the rows of it to compare.
struct Version<'a> {
    ds: &'a Dataset,
    rows: Vec<usize>,
}

/// The records of a version by their key, with how many have none.
struct Keyed {
    rows: HashMap<Vec<JoinKey>, usize>,
    without: usize,
}

/// The records of `v` by their values in the fields `key` (each with how it compares with the
/// other version's). A key two records share is refused: pairing repeats by their order would
/// invent changes.
fn keyed(v: &Version<'_>, key: &[(usize, KeyComparison)]) -> Result<Keyed, String> {
    let mut found = Keyed { rows: HashMap::new(), without: 0 };
    found.rows.try_reserve(v.rows.len()).map_err(no_memory)?;
    let mut repeated: HashSet<Vec<JoinKey>> = HashSet::new();
    let mut named = Vec::new();
    for &row in &v.rows {
        crate::control::check()?;
        crate::control::advance(1);
        let values = key.iter().map(|&(f, comparison)| JoinKey::from_value_compared(v.ds.value(row, f), comparison, v.ds.zone_of(f)));
        let Some(values) = values.collect::<Option<Vec<_>>>() else {
            found.without += 1;
            continue;
        };
        match found.rows.entry(values) {
            Entry::Vacant(place) => {
                place.insert(row);
            }
            Entry::Occupied(first) => {
                if repeated.insert(first.key().clone()) && named.len() < NAMED_KEYS {
                    named.push(first.key().iter().map(JoinKey::display).collect::<Vec<_>>().join(" + "));
                }
            }
        }
    }
    if repeated.is_empty() {
        return Ok(found);
    }
    let more = if repeated.len() > named.len() { ", …" } else { "" };
    let keys = if repeated.len() == 1 { "key is" } else { "keys are" };
    Err(invalid(&format!(
        "{} {keys} on more than one record of '{}' ({}{more}), so its records can't be told apart: choose fields that identify each one",
        repeated.len(),
        v.ds.name,
        named.join(", ")
    )))
}

/// Whether two numbers are one, a missing one (NaN) equal to another.
fn same_number(a: f64, b: f64) -> bool {
    a == b || (a.is_nan() && b.is_nan())
}

/// Whether two values are the same: a whole number and the decimal equal to it are, a number and
/// its text aren't, and date-times are compared as moments, each in its field's zone.
fn same_value((a, a_zone): (ValueRef<'_>, Option<Zone>), (b, b_zone): (ValueRef<'_>, Option<Zone>)) -> bool {
    match (a, b) {
        (ValueRef::Float(a), ValueRef::Float(b)) => same_number(a, b),
        (ValueRef::Int(_), ValueRef::Float(_)) | (ValueRef::Float(_), ValueRef::Int(_)) => JoinKey::from_value(a) == JoinKey::from_value(b),
        (ValueRef::DateTime(_), ValueRef::DateTime(_)) => match (a.same_moment_key(a_zone), b.same_moment_key(b_zone)) {
            (Some(a), Some(b)) => a == b,
            _ => a == b,
        },
        _ => a == b,
    }
}

/// `v` as a field of type `ty` holds it; `None` when it can't.
fn as_type(v: ValueRef<'_>, ty: FieldType) -> Option<Value> {
    Some(match (v, ty) {
        (ValueRef::Null, _) => Value::Null,
        (ValueRef::Int(_), FieldType::Integer)
        | (ValueRef::Float(_), FieldType::Double)
        | (ValueRef::Bool(_), FieldType::Boolean)
        | (ValueRef::Date(_), FieldType::Date)
        | (ValueRef::DateTime(_), FieldType::DateTime)
        | (ValueRef::Text(_), FieldType::Text) => v.to_value(),
        (ValueRef::Int(i), FieldType::Double) => Value::Float(i as f64),
        (ValueRef::Float(_), FieldType::Integer) => match JoinKey::from_value(v) {
            Some(JoinKey::Int(i)) => Value::Int(i),
            _ => return None,
        },
        (_, FieldType::Text) => Value::Text(v.to_file_text()),
        _ => return None,
    })
}

/// How near two vertices must be to be one.
#[derive(Clone, Copy)]
struct Near {
    /// The tolerance, in metres; 0 for the same coordinates.
    metres: f64,
    /// Metres per unit of the plane the run is in; `None` in longitude/latitude.
    unit_m: Option<f64>,
}

impl Near {
    fn places(self, a: Coord, b: Coord) -> bool {
        if same_number(a.x, b.x) && same_number(a.y, b.y) {
            return true;
        }
        self.metres > 0.0
            && match self.unit_m {
                Some(unit) => (a.x - b.x).hypot(a.y - b.y) * unit <= self.metres,
                None => rustgis_geom::wgs84_step_m(a, b) <= self.metres,
            }
    }

    /// The farthest apart in y two such vertices can be, and a little more for rounding.
    fn apart_in_y(self) -> f64 {
        self.metres / self.unit_m.unwrap_or(DEGREE_M) * (1.0 + 1e-9)
    }
}

/// The heights and measures of a geometry's vertices.
type Lists<'a> = crate::heights::Lists<'a>;

/// A run of a geometry's vertices: a line, a ring without its closing vertex, or a point.
#[derive(Clone, Copy)]
struct Path<'a> {
    at: &'a [Coord],
    /// Those of the whole geometry, and the place in them of the path's first vertex.
    lists: Lists<'a>,
    first: usize,
}

impl Path<'_> {
    fn south(&self) -> f64 {
        self.at.iter().fold(f64::INFINITY, |y, c| y.min(c.y))
    }
}

/// The parts of a geometry, each its paths: a polygon's outer ring then its holes, one path for
/// any other.
fn parts<'a>(g: &'a Geometry, lists: Lists<'a>) -> Vec<Vec<Path<'a>>> {
    let mut first = 0;
    let mut path = |at: &'a [Coord], ring: bool| {
        let start = first;
        first += at.len();
        let closed = ring && at.len() > 1 && at.first().zip(at.last()).is_some_and(|(a, b)| same_number(a.x, b.x) && same_number(a.y, b.y));
        Path { at: at.get(..at.len() - usize::from(closed)).unwrap_or(at), lists, first: start }
    };
    match g {
        Geometry::Point(c) => vec![vec![path(std::slice::from_ref(c), false)]],
        Geometry::MultiPoint(points) => points.iter().map(|c| vec![path(std::slice::from_ref(c), false)]).collect(),
        Geometry::Line(lines) => lines.iter().map(|line| vec![path(line, false)]).collect(),
        Geometry::Polygon(polygons) => polygons.iter().map(|rings| rings.iter().map(|ring| path(ring, true)).collect()).collect(),
    }
}

/// Compares geometries whose parts, holes and rings' first vertices can come in another order.
struct Shapes {
    near: Near,
    pace: Pace,
}

impl Shapes {
    fn work(&mut self, work: usize) -> Result<(), String> {
        if self.pace.stop(work) { Err(crate::control::Cancelled.into()) } else { Ok(()) }
    }

    /// Whether vertex `i` of `a` is vertex `j` of `b`: near enough, with the same height and
    /// measure where both geometries have them.
    fn same_vertex(&self, a: &Path<'_>, i: usize, b: &Path<'_>, j: usize) -> bool {
        let same = |a_list: Option<&[f64]>, b_list: Option<&[f64]>| match (a_list, b_list) {
            (Some(a_list), Some(b_list)) => match (a_list.get(a.first + i), b_list.get(b.first + j)) {
                (Some(x), Some(y)) => same_number(*x, *y),
                (x, y) => x.is_none() && y.is_none(),
            },
            _ => true,
        };
        a.at.get(i).zip(b.at.get(j)).is_some_and(|(x, y)| self.near.places(*x, *y))
            && same(a.lists.0, b.lists.0)
            && same(a.lists.1, b.lists.1)
    }

    /// Whether two lines are the same, vertex by vertex.
    fn same_line(&mut self, a: &Path<'_>, b: &Path<'_>) -> Result<bool, String> {
        self.work(a.at.len())?;
        Ok(a.at.len() == b.at.len() && (0..a.at.len()).all(|i| self.same_vertex(a, i, b, i)))
    }

    /// Whether two rings are the same, whichever vertex each starts at and way it runs.
    fn same_ring(&mut self, a: &Path<'_>, b: &Path<'_>) -> Result<bool, String> {
        let n = a.at.len();
        if n != b.at.len() {
            return Ok(false);
        }
        for start in 0..n {
            self.work(1)?;
            if !self.same_vertex(a, 0, b, start) {
                continue;
            }
            self.work(n)?;
            if (0..n).all(|i| self.same_vertex(a, i, b, (start + i) % n)) || (0..n).all(|i| self.same_vertex(a, i, b, (start + n - i) % n))
            {
                return Ok(true);
            }
        }
        Ok(n == 0)
    }

    /// Whether two parts are the same: a polygon's holes can come in any order.
    fn same_part(&mut self, a: &[Path<'_>], b: &[Path<'_>], rings: bool) -> Result<bool, String> {
        let (Some((a_outer, a_holes)), Some((b_outer, b_holes))) = (a.split_first(), b.split_first()) else {
            return Ok(a.is_empty() && b.is_empty());
        };
        if !rings {
            return self.same_line(a_outer, b_outer);
        }
        if a_holes.len() != b_holes.len() || !self.same_ring(a_outer, b_outer)? {
            return Ok(false);
        }
        self.pairs(a_holes, b_holes, Path::south, |shapes, a, b| shapes.same_ring(a, b))
    }

    /// Whether each item of `a` can be paired with one of `b` that is the `same`, none twice.
    /// `south` gives an item's least y, which bounds the ones looked at.
    ///
    /// With a tolerance an item can be near two others, so a pairing is undone when that frees a
    /// place for another item: the search goes over the items paired so far, nearest first.
    fn pairs<T>(
        &mut self,
        a: &[T],
        b: &[T],
        south: impl Fn(&T) -> f64,
        mut same: impl FnMut(&mut Self, &T, &T) -> Result<bool, String>,
    ) -> Result<bool, String> {
        if a.len() != b.len() {
            return Ok(false);
        }
        // Most are in the same order.
        let mut in_order = true;
        for (a, b) in a.iter().zip(b) {
            self.work(1)?;
            if !same(self, a, b)? {
                in_order = false;
                break;
            }
        }
        if in_order {
            return Ok(true);
        }
        let mut by_south: Vec<(f64, &T)> = b.iter().map(|item| (south(item), item)).collect();
        by_south.sort_by(|x, y| x.0.total_cmp(&y.0));
        let apart = self.near.apart_in_y();
        // For each place of `by_south`: the item of `a` paired with it, and the search that last
        // reached it with the item it was reached from.
        let mut paired: Vec<Option<usize>> = vec![None; b.len()];
        let mut reached: Vec<Option<(usize, usize)>> = vec![None; b.len()];
        let mut place_of: Vec<Option<usize>> = vec![None; a.len()];
        for from in 0..a.len() {
            let mut queue = vec![from];
            let mut next = 0;
            let mut free = None;
            'search: while let Some(&at) = queue.get(next) {
                next += 1;
                let Some(item) = a.get(at) else { break };
                let y = south(item);
                let start = by_south.partition_point(|(other, _)| *other < y - apart);
                for (place, (other, candidate)) in by_south.iter().enumerate().skip(start) {
                    if *other > y + apart {
                        break;
                    }
                    self.work(1)?;
                    if reached.get(place).copied().flatten().is_some_and(|(search, _)| search == from) || !same(self, item, candidate)? {
                        continue;
                    }
                    if let Some(r) = reached.get_mut(place) {
                        *r = Some((from, at));
                    }
                    match paired.get(place).copied().flatten() {
                        Some(taken_by) => queue.push(taken_by),
                        None => {
                            free = Some(place);
                            break 'search;
                        }
                    }
                }
            }
            // Back from the free place to `from`, each item moves to the place it reached.
            let Some(mut place) = free else { return Ok(false) };
            while let Some((_, item)) = reached.get(place).copied().flatten() {
                if let Some(p) = paired.get_mut(place) {
                    *p = Some(item);
                }
                let before = place_of.get_mut(item).and_then(|p| p.replace(place));
                match before {
                    Some(before) if item != from => place = before,
                    _ => break,
                }
            }
        }
        Ok(true)
    }

    /// Whether two geometries are the same, without regard to the order of their parts and holes
    /// or to where a ring starts and which way it runs.
    fn same(&mut self, (a, a_lists): (&Geometry, Lists<'_>), (b, b_lists): (&Geometry, Lists<'_>)) -> Result<bool, String> {
        let rings = matches!(a, Geometry::Polygon(_));
        if rings != matches!(b, Geometry::Polygon(_)) || matches!(a, Geometry::Line(_)) != matches!(b, Geometry::Line(_)) {
            return Ok(false);
        }
        let (a, b) = (parts(a, a_lists), parts(b, b_lists));
        let south = |part: &Vec<Path<'_>>| part.first().map_or(f64::INFINITY, Path::south);
        self.pairs(&a, &b, south, |shapes, a, b| shapes.same_part(a, b, rings))
    }
}

/// Whether one of the two has heights, or measures, that the other doesn't.
fn one_sided(a: Lists<'_>, b: Lists<'_>) -> bool {
    a.0.is_some() != b.0.is_some() || a.1.is_some() != b.1.is_some()
}

/// The fields of `ds` at `fields`, quoted for a message.
fn quoted(ds: &Dataset, fields: impl Iterator<Item = usize>) -> String {
    fields.filter_map(|f| ds.fields.get(f)).map(|f| format!("'{}'", f.name)).collect::<Vec<_>>().join(", ")
}

/// `n` records, in words.
fn records(n: usize) -> String {
    if n == 1 { "1 record".to_string() } else { format!("{n} records") }
}

pub(super) fn run(inp: &dyn Inputs, p: &Json) -> Result<ToolResult, String> {
    let version = |param: &str| -> Result<Version<'_>, String> {
        let ds = input(inp, p, param)?;
        let none = p.get(param).and_then(Json::as_str).is_some_and(|name| inp.is_empty_selection(name));
        let mut rows = if none { Vec::new() } else { rows(inp, p, param, ds) };
        rows.sort_unstable();
        rows.dedup();
        Ok(Version { ds, rows })
    };
    let (new, old) = (version("input")?, version("base")?);
    if new.ds.geometry_type != old.ds.geometry_type {
        return Err(invalid(&format!(
            "both must be tables or layers of the same geometry type: '{}' is {} and '{}' is {}",
            new.ds.name,
            new.ds.geometry_type.label(),
            old.ds.name,
            old.ds.geometry_type.label()
        )));
    }
    let table = new.ds.geometry_type == GeometryType::None;
    let metres = match p.get("tolerance") {
        None | Some(Json::Null) => 0.0,
        Some(v) => v.as_f64().filter(|t| t.is_finite() && *t >= 0.0).ok_or_else(|| invalid("'Tolerance' must be 0 or more metres"))?,
    };
    let keep_unchanged = p.get("keepUnchanged").and_then(Json::as_bool) == Some(true);

    // The key, in both versions, and the fields compared.
    let pairs_of = |param: &str| -> Result<Vec<Pair>, String> {
        let new_fields = key_fields(new.ds, p.get(param), "Field")?;
        let old_fields = key_fields(old.ds, p.get(param), "Field")?;
        Ok(new_fields.into_iter().zip(old_fields).map(|(new, old)| Pair { new, old }).collect())
    };
    let key = pairs_of("key")?;
    if key.is_empty() {
        return Err(invalid("'Key Fields' names no field"));
    }
    let mut new_key = Vec::new();
    let mut old_key = Vec::new();
    for pair in &key {
        if let (Some(a), Some(b)) = (new.ds.fields.get(pair.new), old.ds.fields.get(pair.old)) {
            let comparison = key_comparison(a, b)?;
            new_key.push((pair.new, comparison));
            old_key.push((pair.old, comparison));
        }
    }
    // Each field of the new version with the old version's of its name.
    let mut both = Vec::new();
    for (i, field) in new.ds.fields.iter().enumerate() {
        if let Some(j) = old.ds.find_field(&field.name)? {
            both.push(Pair { new: i, old: j });
        }
    }
    let mut compared = pairs_of("fields")?;
    let mut messages = Vec::new();
    if compared.is_empty() {
        compared.clone_from(&both);
    }
    let only_new = quoted(new.ds, (0..new.ds.fields.len()).filter(|i| !both.iter().any(|b| b.new == *i)));
    let only_old = quoted(old.ds, (0..old.ds.fields.len()).filter(|j| !both.iter().any(|b| b.old == *j)));
    for (ds, fields) in [(new.ds, only_new), (old.ds, only_old)] {
        if !fields.is_empty() {
            messages.push(format!("{TOOL}: only '{}' has {fields}, so not compared", ds.name));
        }
    }
    compared.retain(|c| !key.iter().any(|k| k.new == c.new));
    for pair in key.iter().chain(&compared) {
        if let (Some(a), Some(b)) = (new.ds.fields.get(pair.new), old.ds.fields.get(pair.old))
            && a.ty != b.ty
        {
            messages.push(format!("{TOOL}: the type of '{}' changed from {} to {}", a.name, b.ty.label(), a.ty.label()));
        }
    }
    for (v, param) in [(&new, "input"), (&old, "base")] {
        if v.rows.len() < v.ds.features.len() {
            messages.push(format!(
                "{TOOL}: compared {} of the {} of '{}' (its selection, definition query or the processing extent leaves out the others, which can read as {})",
                v.rows.len(),
                records(v.ds.features.len()),
                v.ds.name,
                if param == "input" { "removed" } else { "added" }
            ));
        }
    }
    if !table {
        let system = |param: &str, given: &Dataset| {
            let ds = inp.own_dataset(s(p, param)).and_then(Result::ok).unwrap_or(given);
            ds.crs.unwrap_or(ds.coord_crs())
        };
        let (a, b) = (system("input", new.ds), system("base", old.ds));
        if a != b {
            let advice = if metres > 0.0 {
                ""
            } else {
                "; converting moves vertices slightly, so give a tolerance if records that didn't move read as changed"
            };
            messages.push(format!("{TOOL}: '{}' is in {} and '{}' in {}{advice}", new.ds.name, a.label(), old.ds.name, b.label()));
        }
    }

    crate::control::begin(new.rows.len().saturating_add(old.rows.len()).saturating_mul(2));
    let by_new = keyed(&new, &new_key)?;
    let by_old = keyed(&old, &old_key)?;
    for (v, without) in [(&new, by_new.without), (&old, by_old.without)] {
        if without > 0 {
            messages.push(format!("{TOOL}: {} of '{}' left out: no value in a key field", records(without), v.ds.name));
        }
    }
    // The old version's row for each of the new one's, by its row there.
    let mut old_of: HashMap<usize, usize> = HashMap::new();
    let mut kept: HashSet<usize> = HashSet::new();
    old_of.try_reserve(by_new.rows.len()).map_err(no_memory)?;
    kept.try_reserve(by_old.rows.len()).map_err(no_memory)?;
    let mut keyed_new: HashSet<usize> = HashSet::new();
    keyed_new.try_reserve(by_new.rows.len()).map_err(no_memory)?;
    for (values, row) in &by_new.rows {
        keyed_new.insert(*row);
        if let Some(before) = by_old.rows.get(values) {
            old_of.insert(*row, *before);
            kept.insert(*before);
        }
    }
    let gone: HashSet<usize> = by_old.rows.values().copied().filter(|row| !kept.contains(row)).collect();
    drop((by_new, by_old, kept));

    let mut out = copy_schema(new.ds, out_name(p, format!("{}_changes", new.ds.name)), new.ds.geometry_type);
    if table && [new.ds, old.ds].iter().any(|ds| ds.name == out.name) {
        return Err(invalid("'Output Name' is the name of a table compared, which the result would replace, so give another name"));
    }
    out.crs = new.ds.crs;
    out.crs_incomplete = new.ds.crs_incomplete || old.ds.crs_incomplete;
    out.zm_dropped = new.ds.zm_dropped || old.ds.zm_dropped;
    out.polygon_on_left = new.ds.polygon_on_left;
    for base in ["change", "changed_fields"] {
        let name = unique_field(&out, base);
        if name != base {
            messages.push(format!("{TOOL}: '{}' already has a field named {base}, so the output's is {name}", new.ds.name));
        }
        out.fields.push(Field::new(&name, FieldType::Text));
    }

    let mut shapes = Shapes { near: Near { metres, unit_m: crate::convert::own_unit_m() }, pace: Pace::default() };
    let (mut added, mut changed, mut unchanged, mut heights) = (0usize, 0usize, 0usize, 0usize);
    let width = out.fields.len();
    let push = |out: &mut Dataset, row: RowRef<'_>, mut attrs: Vec<Value>, change: &str, names: Option<String>| {
        attrs.push(Value::Text(change.into()));
        attrs.push(names.map_or(Value::Null, Value::Text));
        crate::heights::push_copy(out, row, attrs, TOOL)
    };
    for &at in &new.rows {
        crate::control::check()?;
        crate::control::advance(1);
        let Some(row) = new.ds.features.row(at).filter(|_| keyed_new.contains(&at)) else { continue };
        let mut names: Vec<&str> = Vec::new();
        let before = old_of.get(&at).and_then(|&before| old.ds.features.row(before));
        if let Some(before) = before {
            for pair in &compared {
                let a = (row.value(pair.new), new.ds.zone_of(pair.new));
                let b = (before.value(pair.old), old.ds.zone_of(pair.old));
                if !same_value(a, b)
                    && let Some(field) = new.ds.fields.get(pair.new)
                {
                    names.push(&field.name);
                }
            }
            let same = match (row.geometry(), before.geometry()) {
                (Some(a), Some(b)) => {
                    let (a_lists, b_lists) = (row.zm_lists(), before.zm_lists());
                    heights += usize::from(one_sided(a_lists, b_lists));
                    shapes.same((&a, a_lists), (&b, b_lists))?
                }
                (a, b) => a.is_none() && b.is_none(),
            };
            if !same {
                names.push("geometry");
            }
        }
        let change = match (before.is_some(), names.is_empty()) {
            (false, _) => {
                added += 1;
                "added"
            }
            (true, false) => {
                changed += 1;
                "changed"
            }
            (true, true) => {
                unchanged += 1;
                if !keep_unchanged {
                    continue;
                }
                "unchanged"
            }
        };
        let mut attrs = Vec::new();
        attrs.try_reserve_exact(width).map_err(no_memory)?;
        for field in 0..new.ds.fields.len() {
            attrs.push(try_clone_value(row.value(field)).map_err(no_memory)?);
        }
        push(&mut out, row, attrs, change, (!names.is_empty()).then(|| names.join(", ")))?;
    }

    let (mut removed, mut unfit) = (0usize, 0usize);
    for &at in &old.rows {
        crate::control::check()?;
        crate::control::advance(1);
        let Some(row) = old.ds.features.row(at).filter(|_| gone.contains(&at)) else { continue };
        removed += 1;
        let mut attrs = Vec::new();
        attrs.try_reserve_exact(width).map_err(no_memory)?;
        attrs.resize(new.ds.fields.len(), Value::Null);
        for pair in &both {
            let Some((field, place)) = new.ds.fields.get(pair.new).zip(attrs.get_mut(pair.new)) else { continue };
            let value = row.value(pair.old);
            // A clock time without a zone is another moment in another field's zone.
            let moves = matches!(value, ValueRef::DateTime(t) if t.offset().is_none()) && field.zone != old.ds.zone_of(pair.old);
            match as_type(value, field.ty).filter(|_| !moves) {
                Some(value) => *place = value,
                None => unfit += 1,
            }
        }
        push(&mut out, row, attrs, "removed", None)?;
    }
    crate::control::finish();

    if unfit > 0 {
        messages.push(format!("{TOOL}: {unfit} value(s) of removed records don't fit the new version's fields and are empty"));
    }
    if heights > 0 {
        messages.push(format!(
            "{TOOL}: {} heights (Z) or measures (M) in only one version, which aren't compared",
            if heights == 1 { "1 record has".to_string() } else { format!("{heights} records have") }
        ));
    }
    messages.insert(0, format!("{TOOL}: {added} added, {removed} removed, {changed} changed, {unchanged} unchanged"));
    let output = if table { Output::Table(out) } else { Output::Layer(out) };
    Ok(ToolResult { findings: None, losses: Vec::new(), output, messages })
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    /// Layers by name.
    struct Layers(Vec<Dataset>);
    impl Inputs for Layers {
        fn dataset(&self, name: &str) -> Option<&Dataset> {
            self.0.iter().find(|ds| ds.name == name)
        }
        fn selection(&self, _: &str) -> &[usize] {
            &[]
        }
    }

    fn text(t: &str) -> Value {
        Value::Text(t.into())
    }

    /// A layer (or with `None` geometries, a table) of an `id` and an `owner`.
    fn layer(name: &str, records: Vec<(Value, &str, Option<Geometry>)>) -> Dataset {
        let kind = match records.iter().find_map(|r| r.2.as_ref()) {
            Some(Geometry::Polygon(_)) => GeometryType::Polygon,
            Some(Geometry::Line(_)) => GeometryType::Polyline,
            Some(_) => GeometryType::Point,
            None => GeometryType::None,
        };
        let ty = if records.iter().any(|r| matches!(r.0, Value::Text(_))) { FieldType::Text } else { FieldType::Integer };
        let mut ds = Dataset::new(name, kind, vec![Field::new("id", ty), Field::new("owner", FieldType::Text)]);
        for (id, owner, g) in records {
            ds.push_next(g, vec![id, text(owner)]);
        }
        ds
    }

    fn ring(points: &[(f64, f64)]) -> Vec<Coord> {
        points.iter().chain(points.first()).map(|&(x, y)| Coord::new(x, y)).collect()
    }

    fn polygon(points: &[(f64, f64)]) -> Option<Geometry> {
        Some(Geometry::Polygon(vec![vec![ring(points)]]))
    }

    const SQUARE: [(f64, f64); 4] = [(-47.0, -15.0), (-46.99, -15.0), (-46.99, -14.99), (-47.0, -14.99)];

    /// Runs the tool on `new` and `old`: each record's id, change and changed fields, and what it said.
    fn compare(new: &Dataset, old: &Dataset, params: Json) -> Result<(Vec<[String; 3]>, Vec<String>), String> {
        let mut p = json!({"input": new.name, "base": old.name, "key": "id"});
        for (k, v) in params.as_object().unwrap() {
            p[k] = v.clone();
        }
        let r = crate::run("compareLayers", &Layers(vec![new.clone(), old.clone()]), &p)?;
        let (Output::Layer(ds) | Output::Table(ds)) = r.output else { panic!("one layer or table") };
        let width = ds.fields.len();
        let rows = ds.features.rows().map(|f| [f.value(0), f.value(width - 2), f.value(width - 1)].map(ValueRef::to_file_text)).collect();
        Ok((rows, r.messages))
    }

    fn row(id: &str, change: &str, fields: &str) -> [String; 3] {
        [id, change, fields].map(str::to_string)
    }

    #[test]
    fn each_kind_of_change_is_told_apart() {
        let mut moved = SQUARE;
        moved[2].0 += 0.001;
        let old = layer(
            "v1",
            vec![
                (Value::Int(1), "Ana", polygon(&SQUARE)),
                (Value::Int(2), "Bia", polygon(&SQUARE)),
                (Value::Int(3), "Caio", polygon(&SQUARE)),
                (Value::Int(4), "Davi", polygon(&SQUARE)),
            ],
        );
        let new = layer(
            "v2",
            vec![
                (Value::Int(5), "Eva", polygon(&SQUARE)),
                (Value::Int(4), "Davi", polygon(&SQUARE)),
                (Value::Int(3), "Caio", polygon(&moved)),
                (Value::Int(2), "Beatriz", polygon(&moved)),
            ],
        );
        let (rows, said) = compare(&new, &old, json!({})).unwrap();
        let changes =
            [row("5", "added", ""), row("3", "changed", "geometry"), row("2", "changed", "owner, geometry"), row("1", "removed", "")];
        assert_eq!(rows, changes);
        assert_eq!(said, ["Compare Layers: 1 added, 1 removed, 2 changed, 1 unchanged"]);
        let (rows, _) = compare(&new, &old, json!({"keepUnchanged": true, "fields": ["owner"]})).unwrap();
        assert_eq!(rows[1], row("4", "unchanged", ""));
        // The removed record has the old version's values and shape.
        let r = crate::run("compareLayers", &Layers(vec![new.clone(), old.clone()]), &json!({"input": "v2", "base": "v1", "key": ["id"]}));
        let Output::Layer(out) = r.unwrap().output else { panic!("a layer") };
        assert_eq!((out.name.as_str(), out.value(3, 1)), ("v2_changes", ValueRef::Text("Ana")));
        assert_eq!(out.features.geometry(3).as_deref(), polygon(&SQUARE).as_ref());
        // A version against itself has no changes.
        let (rows, said) = compare(&new, &layer("copy", vec![]), json!({})).unwrap_or_default();
        assert!(rows.is_empty() && said.is_empty(), "an empty table isn't a polygon layer");
        let mut same = new.clone();
        same.name = "again".into();
        let (rows, said) = compare(&new, &same, json!({})).unwrap();
        assert!(rows.is_empty());
        assert_eq!(said, ["Compare Layers: 0 added, 0 removed, 0 changed, 4 unchanged"]);
    }

    /// Whether the tool finds `a` and `b` the same, with that tolerance in metres.
    fn same_shape(a: Geometry, b: Geometry, tolerance: f64) -> bool {
        let one = |name: &str, g| layer(name, vec![(Value::Int(1), "Ana", Some(g))]);
        let (rows, _) = compare(&one("a", a), &one("b", b), json!({"tolerance": tolerance, "keepUnchanged": true})).unwrap();
        rows[0][1] == "unchanged"
    }

    #[test]
    fn a_ring_written_another_way_is_the_same_ring() {
        let turned = [SQUARE[2], SQUARE[1], SQUARE[0], SQUARE[3]];
        assert!(same_shape(polygon(&SQUARE).unwrap(), polygon(&turned).unwrap(), 0.0));
        // The same corners joined in another order are another shape.
        let crossed = [SQUARE[0], SQUARE[2], SQUARE[1], SQUARE[3]];
        assert!(!same_shape(polygon(&SQUARE).unwrap(), polygon(&crossed).unwrap(), 0.0));
        // Holes and parts in another order.
        let at = |x: f64, y: f64, side: f64| ring(&[(x, y), (x + side, y), (x + side, y + side), (x, y + side)]);
        let (outer, far) = (at(0.0, 0.0, 10.0), at(20.0, 0.0, 1.0));
        let (hole, other) = (at(1.0, 1.0, 1.0), at(4.0, 1.0, 1.0));
        let a = Geometry::Polygon(vec![vec![outer.clone(), hole.clone(), other.clone()], vec![far.clone()]]);
        let b = Geometry::Polygon(vec![vec![far], vec![outer.clone(), other, hole.clone()]]);
        assert!(same_shape(a.clone(), b, 0.0));
        assert!(!same_shape(a, Geometry::Polygon(vec![vec![outer, hole]]), 0.0));
        // A line has a direction.
        let line = |points: &[(f64, f64)]| Geometry::Line(vec![points.iter().map(|&(x, y)| Coord::new(x, y)).collect()]);
        assert!(!same_shape(line(&SQUARE[..2]), line(&[SQUARE[1], SQUARE[0]]), 0.0));
    }

    #[test]
    fn a_tolerance_is_in_metres_on_the_ground() {
        // Half a metre north: 0.5 / 110,650 of a degree there.
        let mut moved = SQUARE;
        moved[2].1 += 0.5 / 110_650.0;
        assert!(!same_shape(polygon(&SQUARE).unwrap(), polygon(&moved).unwrap(), 0.0));
        assert!(!same_shape(polygon(&SQUARE).unwrap(), polygon(&moved).unwrap(), 0.4));
        assert!(same_shape(polygon(&SQUARE).unwrap(), polygon(&moved).unwrap(), 1.0));
    }

    /// Points a metre or so apart, near more than one other: whichever is looked at first, each
    /// gets a point of its own where there is one for all.
    #[test]
    fn a_point_near_two_leaves_the_one_another_needs() {
        let points = |metres: &[f64]| Geometry::MultiPoint(metres.iter().map(|m| Coord::new(10.0, m / 110_600.0)).collect());
        assert!(same_shape(points(&[1.0, 0.0, 2.0]), points(&[1.9, 0.9, 2.8]), 1.0));
        assert!(same_shape(points(&[2.0, 1.0, 0.0]), points(&[0.9, 1.9, 2.8]), 1.0));
        assert!(!same_shape(points(&[0.0, 0.1, 5.0]), points(&[0.0, 5.0, 5.1]), 1.0));
    }

    #[test]
    fn a_key_that_repeats_is_refused_and_a_null_one_left_out() {
        let twice = layer("v2", vec![(Value::Int(7), "Ana", None), (Value::Int(7), "Bia", None), (Value::Int(8), "Caio", None)]);
        let once = layer("v1", vec![(Value::Int(7), "Ana", None), (Value::Null, "Bia", None), (Value::Null, "Caio", None)]);
        for (new, old) in [(&twice, &once), (&once, &twice)] {
            let e = compare(new, old, json!({})).unwrap_err();
            assert!(e.contains("1 key is on more than one record of 'v2' (7)"), "{e}");
        }
        // The two fields together tell them apart.
        let (rows, said) = compare(&twice, &once, json!({"key": ["id", "owner"], "output": "changes"})).unwrap();
        assert_eq!(rows, [row("7", "added", ""), row("8", "added", "")]);
        assert_eq!(said[0], "Compare Layers: 2 added, 0 removed, 0 changed, 1 unchanged");
        assert!(said.contains(&"Compare Layers: 2 records of 'v1' left out: no value in a key field".to_string()), "{said:?}");
    }

    #[test]
    fn a_field_that_changed_type_or_is_in_one_version_is_said() {
        let mut old = layer("v1", vec![(text("01"), "Ana", None), (text("02"), "Bia", None)]);
        let mut new = layer("v2", vec![(text("01"), "Ana", None)]);
        for (ds, field, values) in [
            (&mut old, Field::new("area", FieldType::Text), [text("5"), text("6")]),
            (&mut new, Field::new("area", FieldType::Integer), [Value::Int(5), Value::Null]),
        ] {
            ds.fields.push(field);
            ds.features.add_columns(1, Value::Null);
            for (i, v) in values.into_iter().enumerate().take(ds.features.len()) {
                ds.features.set_value(i, 2, v);
            }
        }
        old.fields.push(Field::new("notes", FieldType::Text));
        old.features.add_columns(1, Value::Null);
        let (rows, said) = compare(&new, &old, json!({})).unwrap();
        assert_eq!(rows, [row("01", "changed", "area"), row("02", "removed", "")]);
        assert_eq!(
            said,
            [
                "Compare Layers: 0 added, 1 removed, 1 changed, 0 unchanged",
                "Compare Layers: only 'v1' has 'notes', so not compared",
                "Compare Layers: the type of 'area' changed from Text to Long",
                "Compare Layers: 1 value(s) of removed records don't fit the new version's fields and are empty",
            ]
        );
        // A table lands in place of the table of its name, so it can't take a compared one's.
        assert!(compare(&new, &old, json!({"output": "v1"})).unwrap_err().contains("another name"));
    }

    #[test]
    fn heights_are_compared_where_both_versions_have_them() {
        let point = |name: &str, z: Option<f64>| {
            let mut ds = layer(name, vec![(Value::Int(1), "Ana", Some(Geometry::Point(Coord::new(1.0, 2.0))))]);
            if let Some(z) = z {
                let shape = Shape::with_zm(Geometry::Point(Coord::new(1.0, 2.0)), Zm::new(Some(vec![z]), None).unwrap());
                ds.features.set_shape(0, shape.ok(), &mut rustgis_data::ZmDrops::default());
            }
            ds
        };
        let (rows, _) = compare(&point("a", Some(5.0)), &point("b", Some(6.0)), json!({})).unwrap();
        assert_eq!(rows, [row("1", "changed", "geometry")]);
        let (rows, said) = compare(&point("a", Some(5.0)), &point("b", None), json!({})).unwrap();
        assert!(rows.is_empty());
        assert!(said[1].contains("1 record has heights (Z) or measures (M) in only one version"), "{said:?}");
    }
}
