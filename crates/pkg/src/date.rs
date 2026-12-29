//! Points in time for `index-state`: `2018-05-01`, which is the whole day, or
//! `2018-05-01T12:00:00Z`. Always UTC.
use std::fmt;

#[derive(Clone, Debug, PartialEq)]
pub struct Moment {
    text: String,
    /// The last second that belongs to it, since 1970.
    pub until: u64,
}

const DAY: u64 = 86400;

impl Moment {
    /// Also `@1525132800`, as in Cabal's files.
    pub fn parse(s: &str) -> Option<Moment> {
        if let Some(n) = s.strip_prefix('@') {
            let until: u64 = n.parse().ok().filter(|n| *n < 1 << 37)?;
            let (d, t) = (until / DAY, until % DAY);
            return Some(Moment { text: format!("{}T{:02}:{:02}:{:02}Z", day(d), t / 3600, t / 60 % 60, t % 60), until });
        }
        let (d, t) = s.split_once('T').map_or((s, None), |(d, t)| (d, Some(t)));
        let [y, m, d] = numbers(d, '-', [4, 2, 2])?;
        let start = days(y, m, d).filter(|n| day(*n) == s[..10])? * DAY;
        let until = match t {
            None => start + DAY - 1,
            Some(t) => {
                let [h, m, s] = numbers(t.strip_suffix('Z')?, ':', [2, 2, 2])?;
                (h < 24 && m < 60 && s < 60).then_some(start + h * 3600 + m * 60 + s)?
            }
        };
        Some(Moment { text: s.into(), until })
    }
    /// The day of a time.
    pub fn of(secs: u64) -> Moment {
        Moment { text: day(secs / DAY), until: secs / DAY * DAY + DAY - 1 }
    }
}

impl fmt::Display for Moment {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        f.write_str(&self.text)
    }
}

fn numbers(s: &str, by: char, width: [usize; 3]) -> Option<[u64; 3]> {
    let mut l = s.split(by);
    let mut one = |w: usize| l.next().filter(|p| p.len() == w && p.bytes().all(|c| c.is_ascii_digit()))?.parse().ok();
    let out = [one(width[0])?, one(width[1])?, one(width[2])?];
    l.next().is_none().then_some(out)
}

fn leap(y: u64) -> bool {
    y % 4 == 0 && (y % 100 != 0 || y % 400 == 0)
}
fn month(y: u64, m: u64) -> u64 {
    [31, 28 + leap(y) as u64, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31][m as usize - 1]
}
/// Days since 1970.
fn days(y: u64, m: u64, d: u64) -> Option<u64> {
    ((1970..10000).contains(&y) && (1..=12).contains(&m) && (1..=month(y, m)).contains(&d)).then(|| (1970..y).map(|y| 365 + leap(y) as u64).sum::<u64>() + (1..m).map(|m| month(y, m)).sum::<u64>() + d - 1)
}
fn day(mut n: u64) -> String {
    let (mut y, mut m) = (1970, 1);
    while n >= 365 + leap(y) as u64 {
        n -= 365 + leap(y) as u64;
        y += 1;
    }
    while n >= month(y, m) {
        n -= month(y, m);
        m += 1;
    }
    format!("{y:04}-{m:02}-{:02}", n + 1)
}

#[test]
fn moments() {
    let p = |s| Moment::parse(s).map(|m| m.until);
    assert_eq!(p("1970-01-01"), Some(DAY - 1));
    assert_eq!(p("2018-05-01T00:00:00Z"), Some(1525132800));
    assert_eq!(p("2024-02-29T23:59:59Z"), p("2024-02-29"));
    assert_eq!(Moment::parse("@1525132800").unwrap().to_string(), "2018-05-01T00:00:00Z");
    assert_eq!(Moment::of(1709164800 + 5), Moment::parse("2024-02-29").unwrap());
    for bad in ["2023-02-29", "2018-5-1", "2018-13-01", "2018-05-01T12:00", "2018-05-01T24:00:00Z", "HEAD", "", "@x", "2018-05-01-02"] {
        assert_eq!(p(bad), None, "{bad}");
    }
}
