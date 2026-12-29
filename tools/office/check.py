"""What LibreOffice reads of a revised file: with every change accepted it is the new document, with every change rejected the old one."""
import subprocess, sys, time, uuid
from pathlib import Path

import uno
from com.sun.star.beans import PropertyValue


def prop(name, value):
    p = PropertyValue()
    p.Name, p.Value = name, value
    return p


def each(container):
    cursor = container.createEnumeration()
    while cursor.hasMoreElements():
        yield cursor.nextElement()


def paragraph(p):
    """Style, list label and the runs of equal weight, slant, strike and link: what a reader sees of a paragraph."""
    runs = []
    for portion in each(p):
        look = (portion.CharWeight > 100, portion.CharPosture.value != "NONE", portion.CharStrikeout != 0, portion.HyperLinkURL)
        if portion.TextPortionType != "Text" or not portion.String:
            continue
        if runs and runs[-1][1] == look:
            runs[-1] = (runs[-1][0] + portion.String, look)
        else:
            runs.append((portion.String, look))
    return (p.ParaStyleName, p.ListLabelString if p.NumberingStyleName else "", tuple(runs))


def content(text):
    for block in each(text):
        if block.supportsService("com.sun.star.text.TextTable"):
            for name in block.CellNames:
                yield (name, tuple(content(block.getCellByName(name))))
        else:
            yield paragraph(block)


def main(work: Path, cases):
    pipe = f"office-{uuid.uuid4().hex}"
    office = subprocess.Popen(["soffice", "--headless", "--norestore", f"-env:UserInstallation={(work / 'profile').as_uri()}",
                               f"--accept=pipe,name={pipe};urp;"], stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
    try:
        local = uno.getComponentContext()
        resolver = local.ServiceManager.createInstanceWithContext("com.sun.star.bridge.UnoUrlResolver", local)
        for attempt in range(120):
            try:
                context = resolver.resolve(f"uno:pipe,name={pipe};urp;StarOffice.ComponentContext")
                break
            except Exception:
                if attempt == 119 or office.poll() is not None:
                    raise
                time.sleep(0.5)
        services = context.ServiceManager
        desktop = services.createInstanceWithContext("com.sun.star.frame.Desktop", context)
        dispatcher = services.createInstanceWithContext("com.sun.star.frame.DispatchHelper", context)

        def read(file: Path, resolve=None):
            document = desktop.loadComponentFromURL(file.as_uri(), "_blank", 0, (prop("Hidden", True),))
            try:
                changes = [change.RedlineAuthor for change in each(document.Redlines)]
                if resolve:
                    dispatcher.executeDispatch(document.CurrentController.Frame, f".uno:{resolve}AllTrackedChanges", "", 0, ())
                return list(content(document.Text)), changes
            finally:
                document.close(True)

        failed = 0
        for tracked, old, new in cases:
            for resolve, expected in (("Accept", new), ("Reject", old)):
                got, changes = read(work / tracked, resolve)
                want = read(work / expected)[0]
                ok = got == want and changes and set(changes) == {"AI"}
                failed += not ok
                print(f"{'ok' if ok else 'not ok'} - {tracked}: {resolve.lower()}ed, {len(changes)} changes, reads as {expected}")
                if not ok:
                    for i in range(max(len(got), len(want))):
                        a, b = (got[i] if i < len(got) else None), (want[i] if i < len(want) else None)
                        if a != b:
                            print(f"  #{i}\n    got  {a}\n    want {b}")
        return 1 if failed else 0
    finally:
        office.terminate()
        office.wait(30)


if __name__ == "__main__":
    work = Path(sys.argv[1]).resolve()
    sys.exit(main(work, [(f"{prefix}{old}-to-{new}.docx", f"{'foreign/' if prefix else ''}{old}.docx", f"{new}.docx")
                         for prefix in ("", "foreign-") for old, new in (("original", "revised"), ("revised", "original"))]))
