package scas.variable

case class TechnicalVariable(name: String, subscript: Int*) extends Constant.Impl(name, 0, subscript*)
