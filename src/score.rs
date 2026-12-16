//! Parsing for the `scores.db` osu file, which contains partial replay data locally.

use crate::{
    prelude::*,
    replay::{replay, Replay},
};

/// A score database, usually coming from a `scores.db` file.
#[cfg_attr(feature = "ser-de", derive(Serialize, Deserialize))]
#[derive(Debug, Clone, PartialEq)]
pub struct ScoreList {
    pub version: u32,
    pub beatmaps: Vec<BeatmapScores>,
}
impl ScoreList {
    /// Read a score database from its raw bytes.
    pub fn from_bytes(bytes: &[u8]) -> Result<ScoreList, Error> {
        scores(bytes).map(|(_rem, scores)| scores)
    }

    /// Read a score database from a `scores.db` file.
    pub fn from_file<P: AsRef<Path>>(path: P) -> Result<ScoreList, Error> {
        Self::from_bytes(&fs::read(path)?)
    }

    /// Write the score database to an arbitrary writer.
    pub fn to_writer<W: Write>(&self, mut out: W) -> io::Result<()> {
        self.wr(&mut out)
    }

    /// Similar to `to_writer` but writes the scores to a file.
    pub fn save<P: AsRef<Path>>(&self, path: P) -> io::Result<()> {
        self.to_writer(BufWriter::new(File::create(path)?))
    }
}

/// The scores for a single beatmap.
#[cfg_attr(feature = "ser-de", derive(Serialize, Deserialize))]
#[derive(Debug, Clone, PartialEq)]
pub struct BeatmapScores {
    /// The beatmap hash.
    /// Should be redundant with the individual replay hashes.
    pub hash: Option<String>,
    /// All the scored replays for this beatmap.
    pub scores: Vec<Replay>,
}

fn scores(bytes: &[u8]) -> Result<(&[u8], ScoreList), Error> {
    let (rem, version) = int(bytes)?;
    let (mut rem, len) = int(rem)?;
    let mut beatmaps = Vec::with_capacity(len as usize);

    for _ in 0..len {
        let (rem_, beatmap_scores) = beatmap_scores(rem)?;
        beatmaps.push(beatmap_scores);
        rem = rem_;
    }

    let list = ScoreList { version, beatmaps };

    Ok((rem, list))
}

fn beatmap_scores(bytes: &[u8]) -> Result<(&[u8], BeatmapScores), Error> {
    let (rem, hash) = opt_string(bytes)?;
    let (mut rem, len) = int(rem)?;
    let mut scores = Vec::with_capacity(len as usize);

    for _ in 0..len {
        let (rem_, replay) = replay(rem, false)?;
        rem = rem_;
        scores.push(replay);
    }

    let scores = BeatmapScores { hash, scores };

    Ok((rem, scores))
}

writer!(ScoreList [this,out] {
    this.version.wr(out)?;
    PrefixedList(&this.beatmaps).wr(out)?;
});
writer!(BeatmapScores [this,out] {
    this.hash.wr(out)?;
    PrefixedList(&this.scores).wr_args(out,None)?;
});

#[cfg(test)]
mod tests {
    use super::ScoreList;

    const TARGET_PRACTICE: u32 = 1 << 23;

    fn string(out: &mut Vec<u8>, text: &str) {
        out.push(0x0b);
        out.push(text.len() as u8);
        out.extend_from_slice(text.as_bytes());
    }

    fn score(version: u32, mods: u32, online_id: &[u8], accuracy: Option<f64>) -> Vec<u8> {
        let mut out = vec![0];
        out.extend_from_slice(&version.to_le_bytes());
        string(&mut out, &"a".repeat(32));
        string(&mut out, "Player");
        string(&mut out, &"b".repeat(32));
        for count in [300u16, 20, 1, 40, 10, 2] {
            out.extend_from_slice(&count.to_le_bytes());
        }
        out.extend_from_slice(&1_000_000u32.to_le_bytes());
        out.extend_from_slice(&500u16.to_le_bytes());
        out.push(0);
        out.extend_from_slice(&mods.to_le_bytes());
        out.push(0x00);
        out.extend_from_slice(&635_000_000_000_000_000u64.to_le_bytes());
        out.extend_from_slice(&[0xff; 4]);
        out.extend_from_slice(online_id);
        if let Some(accuracy) = accuracy {
            out.extend_from_slice(&accuracy.to_le_bytes());
        }
        out
    }

    fn list(scores: &[Vec<u8>]) -> Vec<u8> {
        let mut out = 20210101u32.to_le_bytes().to_vec();
        out.extend_from_slice(&1u32.to_le_bytes());
        string(&mut out, &"a".repeat(32));
        out.extend_from_slice(&(scores.len() as u32).to_le_bytes());
        for score in scores {
            out.extend_from_slice(score);
        }
        out
    }

    #[test]
    fn online_ids_follow_the_replay_version() {
        let bytes = list(&[
            score(20110101, 0, &[], None),
            score(20130101, 0, &123_456u32.to_le_bytes(), None),
            score(20150101, 0, &9_876_543_210u64.to_le_bytes(), None),
        ]);
        let list = ScoreList::from_bytes(&bytes).unwrap();
        let ids: Vec<u64> = list.beatmaps[0]
            .scores
            .iter()
            .map(|score| score.online_score_id)
            .collect();
        assert_eq!(ids, [0, 123_456, 9_876_543_210]);
    }

    #[test]
    fn target_practice_scores_keep_their_accuracy() {
        let bytes = list(&[
            score(20150101, TARGET_PRACTICE, &7u64.to_le_bytes(), Some(0.98)),
            score(20150101, 0, &8u64.to_le_bytes(), None),
        ]);
        let list = ScoreList::from_bytes(&bytes).unwrap();
        let scores = &list.beatmaps[0].scores;
        assert_eq!(scores[0].target_practice_accuracy, Some(0.98));
        assert_eq!(scores[1].online_score_id, 8);
        assert_eq!(scores[1].target_practice_accuracy, None);
    }

    #[test]
    fn online_ids_that_do_not_fit_the_version_are_rejected() {
        let bytes = list(&[score(20140721, 0, &0u64.to_le_bytes(), None)]);
        let mut list = ScoreList::from_bytes(&bytes).unwrap();
        for (version, id) in [
            (20121007, 1),
            (20121008, 1 << 32),
            (20140720, (1 << 32) + 1),
        ] {
            let replay = &mut list.beatmaps[0].scores[0];
            replay.version = version;
            replay.online_score_id = id;

            let mut written = Vec::new();
            let err = replay.to_writer(&mut written, None).unwrap_err();
            assert_eq!(err.kind(), std::io::ErrorKind::InvalidInput);
            assert!(written.is_empty());
            let err = list.to_writer(std::io::sink()).unwrap_err();
            assert_eq!(err.kind(), std::io::ErrorKind::InvalidInput);
        }
    }

    #[test]
    fn scores_are_written_back_byte_for_byte() {
        let bytes = list(&[
            score(20121007, 0, &[], None),
            score(20121008, 0, &u32::MAX.to_le_bytes(), None),
            score(20140720, 0, &123_456u32.to_le_bytes(), None),
            score(20140721, 0, &u64::MAX.to_le_bytes(), None),
            score(20150101, TARGET_PRACTICE, &7u64.to_le_bytes(), Some(0.98)),
        ]);
        let mut written = Vec::new();
        ScoreList::from_bytes(&bytes)
            .unwrap()
            .to_writer(&mut written)
            .unwrap();
        assert_eq!(written, bytes);
    }
}
