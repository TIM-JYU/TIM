from dataclasses import dataclass, field

from timApp.readmark.readparagraph import ReadParagraph


@dataclass
class ReadMarkCollection:
    marks: list[ReadParagraph] = field(default_factory=list)
    toggle: bool = False
    """Whether the readline works as a toggle (document setting useToggleReadlines)."""

    def add(self, r: ReadParagraph, modified=False):
        self.marks.append(r)
        r.modified = modified

    @property
    def class_str(self):
        s = "readline"
        if self.toggle:
            s += " toggleReadline"
        for c in (
            r.type.class_str + ("-modified" if r.modified else "") for r in self.marks
        ):
            s += " " + c
        return s
