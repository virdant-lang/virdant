use crate::common::Id;

#[derive(Clone, Copy, Debug, Hash, Eq, PartialEq)]
pub struct PackageId(Id);

impl PackageId {
    pub fn new(id: Id) -> PackageId {
        PackageId(id)
    }
}
