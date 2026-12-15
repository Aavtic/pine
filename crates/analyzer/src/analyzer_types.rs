#[derive(Debug)]
pub enum CastResult {
    Safe,
    LossyPrecision,
    PossibleOverflow,
    Invalid,
}
