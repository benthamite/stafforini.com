import io
import unittest

import recover_wp_dates as recovery

NOTE = """#+title: Sample
#+lastmod: 2026-04-13T05:12:50
#+hugo_base_dir: ~/repos/stafforini.com/
* Sample
  :PROPERTIES:
  :POSTID: 9
  :POST_DATE: [2013-05-24 Fri 16:16]
  :EXPORT_DATE: 2013-05-24
  :END:
Body
"""
ITEM = """<item><wp:post_type>post</wp:post_type><wp:status>publish</wp:status>
<wp:post_id>9</wp:post_id><wp:post_date>2013-05-24 16:16:00</wp:post_date>
<wp:post_modified>2016-08-01 10:00:00</wp:post_modified></item>"""


def match(note=NOTE, item=ITEM):
    xml = f'<rss xmlns:wp="http://wordpress.org/export/1.2/"><channel>{item}</channel></rss>'
    return recovery.candidate(note, NOTE, recovery.records(io.StringIO(xml)))


class Recovery(unittest.TestCase):
    def test_moved(self):
        self.assertEqual(match(NOTE.replace("~/repos", "~/My Drive/repos")), "2016-08-01T10:00:00")

    def test_changes(self):
        self.assertIsNone(match(NOTE + "Revision"))
        self.assertIsNone(match(NOTE.replace("2026-04", "2026-05")))

    def test_ambiguous(self):
        for item in [ITEM * 2, ITEM.replace("2013", "2014"), ITEM.replace("publish", "draft"),
                     ITEM.replace(">9<", ">90<")]:
            self.assertIsNone(match(item=item))

    def test_bad_dates(self):
        for year in ["2011", "2027", "0000", "bad"]:
            self.assertIsNone(match(item=ITEM.replace("2016", year)))
        self.assertIsNone(match(item=ITEM.replace("post_modified", "missing")))
