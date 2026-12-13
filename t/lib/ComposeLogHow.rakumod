# An EXPORTHOW::DECLARE role declarator whose HOW logs each `compose` it runs
# (t/modules/import-export/exporthow-role-composes-at-parse.t).
package ComposeLogHow { our @LOG }
my class LogRoleHOW is Metamodel::ParametricRoleHOW {
    method compose(|c) { @ComposeLogHow::LOG.push('compose'); callsame }
}
my module EXPORTHOW { package DECLARE { constant logrole = LogRoleHOW; } }
