#include "mainwindow.h"
#include "brassicaprocess.h"
#include "finddialog.h"
#include "paradigmwindow.h"
#include "settingsdialog.h"

#include <QDesktopServices>
#include <QFileDialog>
#include <QGridLayout>
#include <QGroupBox>
#include <QJsonValue>
#include <QLabel>
#include <QMenu>
#include <QMenuBar>
#include <QMessageBox>
#include <QRadioButton>
#include <QScrollBar>
#include <QShortcut>
#include <QStyleHints>
#include <QTextCodec>
#include <QTextStream>
#include <Qt>
#include <qkeysequence.h>
#include <qmessagebox.h>
#include <qnamespace.h>
#include <qradiobutton.h>
#include <qtextcursor.h>

MainWindow::MainWindow(QWidget *parent)
    : QMainWindow(parent)
    , settings()
    , m_live(false)
{
    proc = new BrassicaProcess(this);
    if (!proc->startupCorrect()) {
        qFatal("MainWindow: cannot create Brassica child process! error code %d",
               proc->errorState());
    }

    setWindowTitle("Brassica");

    QWidget *window = new QWidget;
    setCentralWidget(window);

    setupWidgets(window);
    setupMenuBar();
    applySettings();

    connect(applyBtn      , &QPushButton::clicked  , this, [this] { applySoundChanges(false, BrassicaProcess::NoReport); });
    connect(reportRulesBtn, &QPushButton::clicked  , this, [this] { applySoundChanges(false, BrassicaProcess::ReportApplied); } );

    QShortcut *applyShortcut1 = new QShortcut(QKeySequence(Qt::CTRL | Qt::Key_Return), this);
    QShortcut *applyShortcut2 = new QShortcut(QKeySequence(Qt::CTRL | Qt::Key_Enter ), this);
    connect(applyShortcut1, &QShortcut::activated, this, [this] { applySoundChanges(false, BrassicaProcess::NoReport); });
    connect(applyShortcut2, &QShortcut::activated, this, [this] { applySoundChanges(false, BrassicaProcess::NoReport); });

    connect(proc, &BrassicaProcess::rulesResult, this, &MainWindow::rulesResult);
    connect(proc, &BrassicaProcess::notAppliedResult, this, &MainWindow::setHighlights);
    connect(proc, &BrassicaProcess::errorResult, this, &MainWindow::errorResult);

    QShortcut *toggleShortcut = new QShortcut(QKeySequence(Qt::CTRL | Qt::Key_Tab), this);
    connect(toggleShortcut, &QShortcut::activated, this, &MainWindow::toggleCursor);

    connect(rulesEdit, &QPlainTextEdit::textChanged, this, &MainWindow::rulesModified);
    connect(wordsEdit, &QPlainTextEdit::textChanged, this, &MainWindow::lexiconModified);

    connect(rulesEdit, &QPlainTextEdit::textChanged, this, &MainWindow::reparseCategories);

    connect(wordsEditVScroll , &QAbstractSlider::valueChanged, this, &MainWindow::updateOutputFromWordsSlider);
    connect(outputEditVScroll, &QAbstractSlider::valueChanged, this, &MainWindow::updateWordsFromOutputSlider);
    connect(synchroniseScrolls, &QCheckBox::toggled, this, [this](bool checked) {
        if (checked) updateOutputFromWordsSlider(wordsEditVScroll->value());
    });
    connect(reportRulesNotApplied, &QCheckBox::toggled, this, &MainWindow::highlightUnusedRules);

    connect(mdfBtn   , &QRadioButton::toggled, this, &MainWindow::reselectCheckboxes);
    connect(mdfAltBtn, &QRadioButton::toggled, this, &MainWindow::reselectCheckboxes);

    // live highlighting
    connect(rulesEdit, &QPlainTextEdit::textChanged, this, [this] { applySoundChanges(true, BrassicaProcess::NoReport); });
    connect(wordsEdit, &QPlainTextEdit::textChanged, this, [this] { applySoundChanges(true, BrassicaProcess::NoReport); });
    connect(nohighlightBtn   , &QRadioButton::toggled, this, [this] { applySoundChanges(true, BrassicaProcess::NoReport); });
    connect(diffhighlightBtn , &QRadioButton::toggled, this, [this] { applySoundChanges(true, BrassicaProcess::NoReport); });
    connect(inputhighlightBtn, &QRadioButton::toggled, this, [this] { applySoundChanges(true, BrassicaProcess::NoReport); });
    connect(specifichighlightBtn, &QRadioButton::toggled, this, [this] { applySoundChanges(true, BrassicaProcess::NoReport); });
    connect(rawBtn           , &QRadioButton::toggled, this, [this] { applySoundChanges(true, BrassicaProcess::NoReport); });
    connect(mdfBtn           , &QRadioButton::toggled, this, [this] { applySoundChanges(true, BrassicaProcess::NoReport); });
    connect(mdfAltBtn        , &QRadioButton::toggled, this, [this] { applySoundChanges(true, BrassicaProcess::NoReport); });
    connect(mdfoutBtn        , &QRadioButton::toggled, this, [this] { applySoundChanges(true, BrassicaProcess::NoReport); });
    connect(mdfetymoutBtn    , &QRadioButton::toggled, this, [this] { applySoundChanges(true, BrassicaProcess::NoReport); });
    connect(rawoutBtn        , &QRadioButton::toggled, this, [this] { applySoundChanges(true, BrassicaProcess::NoReport); });
    connect(inoutBtn         , &QRadioButton::toggled, this, [this] { applySoundChanges(true, BrassicaProcess::NoReport); });
    connect(inoutBtnPreserve , &QRadioButton::toggled, this, [this] { applySoundChanges(true, BrassicaProcess::NoReport); });

    connect(viewLive, &QRadioButton::toggled, this, [this](bool checked) { if (checked) applySoundChanges(false, BrassicaProcess::NoReport); });
}

void MainWindow::setupWidgets(QWidget *central)
{
    QGridLayout *mainLayout = new QGridLayout(central);

    QSplitter *mainSplitter = new QSplitter(Qt::Horizontal);
    mainLayout->addWidget(mainSplitter);

    QVBoxLayout *rulesLayout      = mkLayoutWithContainer(mainSplitter);
    QVBoxLayout *wordsLayout      = mkLayoutWithContainer(mainSplitter);
    QVBoxLayout *midLayout        = mkLayoutWithContainer(mainSplitter);
    QVBoxLayout *outputLayout     = mkLayoutWithContainer(mainSplitter);

    midLayout->setAlignment(Qt::AlignTop);

    QLabel *rulesLbl = new QLabel("Rules:");
    rulesEdit = new QPlainTextEdit;
    rulesHl = new RulesHighlighter(rulesEdit->document(), QGuiApplication::styleHints()->colorScheme());
    rulesLayout->addWidget(rulesLbl);
    rulesLayout->addWidget(rulesEdit);

    highlightFormat = QTextCharFormat();
    highlightFormat.setBackground(QColor(200, 200, 200));

    errorFormat = QTextCharFormat();
    errorFormat.setFontUnderline(true);
    errorFormat.setUnderlineStyle(QTextCharFormat::SpellCheckUnderline);

    QLabel *wordsLbl = new QLabel("Input lexicon:");
    wordsEdit = new QPlainTextEdit;
    wordsLayout->addWidget(wordsLbl);
    wordsLayout->addWidget(wordsEdit);

    wordsEditVScroll = wordsEdit->verticalScrollBar();

    applyBtn = new QPushButton("Apply");
    midLayout->addWidget(applyBtn);

    reportRulesBtn = new QPushButton("Report rules applied");
    midLayout->addWidget(reportRulesBtn);

    applyProgress = new QProgressBar();
    midLayout->addWidget(applyProgress);

    QGroupBox *highlightBox = new QGroupBox("Output highlighting");
    QVBoxLayout *highlightLayout = new QVBoxLayout(highlightBox);
    midLayout->addWidget(highlightBox);

    nohighlightBtn = new QRadioButton("No highlighting");
    nohighlightBtn->setChecked(true);
    highlightLayout->addWidget(nohighlightBtn);

    diffhighlightBtn = new QRadioButton("Different to last run");
    highlightLayout->addWidget(diffhighlightBtn);

    inputhighlightBtn = new QRadioButton("Any rule applied");
    highlightLayout->addWidget(inputhighlightBtn);

    specifichighlightBtn = new QRadioButton("Specific rule (-h) applied");
    highlightLayout->addWidget(specifichighlightBtn);

    QGroupBox *inputFormatBox = new QGroupBox("Input lexicon format");
    QVBoxLayout *inputFormatLayout = new QVBoxLayout(inputFormatBox);
    midLayout->addWidget(inputFormatBox);

    rawBtn = new QRadioButton("Wordlist + glosses");
    rawBtn->setChecked(true);
    inputFormatLayout->addWidget(rawBtn);

    mdfBtn = new QRadioButton("MDF file (standard hierarchy)");
    inputFormatLayout->addWidget(mdfBtn);

    mdfAltBtn = new QRadioButton("MDF file (alternate hierarchy)");
    inputFormatLayout->addWidget(mdfAltBtn);

    outputFormatBox = new QGroupBox("Output format");
    QVBoxLayout *outputFormatLayout = new QVBoxLayout(outputFormatBox);
    midLayout->addWidget(outputFormatBox);

    rawoutBtn = new QRadioButton("Wordlist");
    rawoutBtn->setChecked(true);
    outputFormatLayout->addWidget(rawoutBtn);

    inoutBtn = new QRadioButton("Input→output");
    outputFormatLayout->addWidget(inoutBtn);

    inoutBtnPreserve = new QRadioButton("Input→output + glosses");
    outputFormatLayout->addWidget(inoutBtnPreserve);

    mdfoutBtn = new QRadioButton("MDF output");
    mdfoutBtn->setEnabled(false);
    outputFormatLayout->addWidget(mdfoutBtn);

    mdfetymoutBtn = new QRadioButton("MDF output with etymologies");
    mdfetymoutBtn->setEnabled(false);
    outputFormatLayout->addWidget(mdfetymoutBtn);

    viewLive = new QCheckBox("View results live");
    midLayout->addWidget(viewLive);

    reportRulesNotApplied = new QCheckBox("Highlight unused rules");
    midLayout->addWidget(reportRulesNotApplied);

    synchroniseScrolls = new QCheckBox("Synchronise scroll positions");
    synchroniseScrolls->setChecked(true);
    midLayout->addWidget(synchroniseScrolls);

    QHBoxLayout *multiResultLayout = new QHBoxLayout();
    multiResultLayout->setAlignment(Qt::AlignLeft);
    midLayout->addLayout(multiResultLayout);

    QLabel *multiResultLabel = new QLabel("Multiple result separator:");
    multiResultLayout->addWidget(multiResultLabel);

    multiResultSep = new QLineEdit("/");
    multiResultSep->setMaximumSize(
        100,
        multiResultSep->maximumSize().height());
    multiResultLayout->addWidget(multiResultSep);

    multiResultLayout->addStretch();

    QLabel *outputLbl = new QLabel("Output lexicon:");
    outputEdit = new QTextEdit;
    outputEdit->setReadOnly(true);
    outputLayout->addWidget(outputLbl);
    outputLayout->addWidget(outputEdit);

    outputEditVScroll = outputEdit->verticalScrollBar();
}

#define DOTOFOCUS(FN) [this] { \
    QPlainTextEdit *f = dynamic_cast<QPlainTextEdit*>(focusWidget()); \
    if (f != nullptr) f->FN(); \
}

void MainWindow::setupMenuBar()
{
    QMenu *fileMenu = menuBar()->addMenu("&File");
    fileMenu->addAction("Open rules", QKeySequence(Qt::CTRL | Qt::Key_O), this, &MainWindow::openRules);
    fileMenu->addAction("Save rules", QKeySequence(Qt::CTRL | Qt::Key_S), this, &MainWindow::saveRules);
    fileMenu->addAction("Save rules as", this, &MainWindow::saveRulesAs);
    fileMenu->addAction("Open lexicon", QKeySequence(Qt::CTRL | Qt::SHIFT | Qt::Key_O), this, &MainWindow::openLexicon);
    fileMenu->addAction("Save lexicon", QKeySequence(Qt::CTRL | Qt::SHIFT | Qt::Key_S), this, &MainWindow::saveLexicon);
    fileMenu->addAction("Save lexicon as", this, &MainWindow::saveLexiconAs);

    QMenu *editMenu = menuBar()->addMenu("&Edit");
    editMenu->addAction("Undo", QKeySequence::Undo, this, DOTOFOCUS(undo));
    editMenu->addAction("Redo", QKeySequence::Redo, this, DOTOFOCUS(redo));
    editMenu->addSeparator();
    editMenu->addAction("Cut", QKeySequence::Cut, this, DOTOFOCUS(cut));
    editMenu->addAction("Copy", QKeySequence::Copy, this, DOTOFOCUS(copy));
    editMenu->addAction("Paste", QKeySequence::Paste, this, DOTOFOCUS(paste));
    editMenu->addSeparator();
    editMenu->addAction("Find", QKeySequence::Find, this, &MainWindow::showFindWindow);

    QMenu *toolsMenu = menuBar()->addMenu("&Tools");
    toolsMenu->addAction("Paradigm builder", this, &MainWindow::showParadigmBuilder);
    toolsMenu->addAction("Options...", this, &MainWindow::editSettings);

    QMenu *helpMenu = menuBar()->addMenu("&Help");
    helpMenu->addAction("Open online help", this, [this] {
        QDesktopServices::openUrl(
            QUrl("https://github.com/bradrn/brassica/blob/v1.1.0/docs")
            );
    });
    helpMenu->addAction("About Brassica", this, [this] {
        QMessageBox::about(
            this,
            "About Brassica",
            "Brassica 1.1.0.\nCopyright Brad Neimann © 2020-2026\nWebsite: https://bradrn.com/brassica"
            );
    });
    helpMenu->addAction("About Qt", this, [this] { QMessageBox::aboutQt(this); });
}

QVBoxLayout *MainWindow::mkLayoutWithContainer(QSplitter *splitter)
{
    QWidget *container = new QWidget;
    QVBoxLayout *layout = new QVBoxLayout(container);
    layout->setContentsMargins(0,0,0,0);
    splitter->addWidget(container);
    return layout;
}

void MainWindow::doSaveRules(QString fileName)
{
    QFile file(fileName);
    if (!file.open(QIODevice::WriteOnly | QIODevice::Text))
        return;

    QString rules = rulesEdit->toPlainText();
    file.write(rules.toUtf8());
    currentRulesFile = fileName;
    rulesDirty = false;
    rulesEdit->document()->setModified(false);
    refreshTitle();
}

void MainWindow::doSaveLexicon(QString fileName)
{
    QFile file(fileName);
    if (!file.open(QIODevice::WriteOnly | QIODevice::Text))
        return;

    QString lexicon = wordsEdit->toPlainText();
    file.write(lexicon.toUtf8());
    currentLexiconFile = fileName;
    lexiconDirty = false;
    wordsEdit->document()->setModified(false);
    refreshTitle();
}

bool MainWindow::checkRulesDirty()
{
    if (rulesDirty) {
        const QMessageBox::StandardButton ret =
            QMessageBox::warning(this, "Brassica",
                                 "The sound changes have been modified.\nDo you want to save your changes?",
                                 QMessageBox::Save | QMessageBox::Discard | QMessageBox::Cancel);
        switch (ret) {
        case QMessageBox::Save:
            saveRules(); break;
        case QMessageBox::Cancel:
            return true;
        default:
            break;
        }
    }

    return false;
}

bool MainWindow::checkLexiconDirty()
{
    if (lexiconDirty) {
        const QMessageBox::StandardButton ret =
            QMessageBox::warning(this, "Brassica",
                                 "The lexicon has been modified.\nDo you want to save your changes?",
                                 QMessageBox::Save | QMessageBox::Discard | QMessageBox::Cancel);
        switch (ret) {
        case QMessageBox::Save:
            saveLexicon(); break;
        case QMessageBox::Cancel:
            return true;
        default:
            break;
        }
    }

    return false;
}

void MainWindow::refreshTitle()
{
    // can't use setWindowModified here because we have
    // two separate modified states, so can't use Qt's [*] placeholder

    QString openFiles;

    if (!currentRulesFile.isEmpty()) {
        QFileInfo rulesInfo(currentRulesFile);
        openFiles = rulesInfo.fileName();
        if (rulesDirty) openFiles += '*';
    }

    if (!currentLexiconFile.isEmpty()) {
        QFileInfo lexiconInfo(currentLexiconFile);
        if (!openFiles.isEmpty()) openFiles += ", ";
        openFiles += lexiconInfo.fileName();
        if (lexiconDirty) openFiles += '*';
    }

    QString windowTitle("Brassica");
    if (!openFiles.isEmpty()) {
        windowTitle += " - ";
        windowTitle += openFiles;
    }

    setWindowTitle(windowTitle);
}

void MainWindow::applySettings()
{
    rulesEdit->setFont(settings.rulesFont);
    wordsEdit->setFont(settings.wordsFont);
    outputEdit->setFont(settings.wordsFont);
    settings.writeSettings();
}

void MainWindow::closeEvent(QCloseEvent *event)
{
    if (checkRulesDirty()) { event->ignore(); return; }
    if (checkLexiconDirty()) { event->ignore(); return; }
    event->accept();
}

void MainWindow::applySoundChanges(bool live, BrassicaProcess::ReportMode reportRules)
{
    if ((live && !viewLive->isChecked()) || blockLiveUpdate) return;
    m_live = live;

    QString rules      = rulesEdit     ->toPlainText();
    QString words      = wordsEdit     ->toPlainText();

    //QString output = proc->applyRules(categories, rules, words);

    BrassicaProcess::InputLexiconFormat infmt = BrassicaProcess::Raw;
    if (mdfBtn->isChecked()) infmt = BrassicaProcess::MDFStandard;
    else if (mdfAltBtn->isChecked()) infmt = BrassicaProcess::MDFAlternate;

    BrassicaProcess::HighlightMode checkedHl = BrassicaProcess::NoHighlight;
    if (diffhighlightBtn->isChecked()) checkedHl = BrassicaProcess::DifferentToLastRun;
    else if (inputhighlightBtn->isChecked()) checkedHl = BrassicaProcess::DifferentToInputAllChanged;
    else if (specifichighlightBtn->isChecked()) checkedHl = BrassicaProcess::DifferentToInputSpecificRule;

    BrassicaProcess::OutputMode outMode = BrassicaProcess::WordsOnlyOutput;
    if (mdfoutBtn->isChecked()) outMode = BrassicaProcess::MDFOutput;
    else if (mdfetymoutBtn->isChecked()) outMode = BrassicaProcess::MDFOutputWithEtymons;
    else if (inoutBtn->isChecked()) outMode = BrassicaProcess::WordsWithProtoOutput;
    else if (inoutBtnPreserve->isChecked()) outMode = BrassicaProcess::WordsWithProtoOutputPreserve;

    applyProgress->setRange(0,0);
    bool posted = proc->parseTokeniseAndApplyRules(
        rules,
        words,
        reportRules,
        infmt,
        checkedHl,
        outMode,
        multiResultSep->text(),
        // Timeout of 3 s
        3000000);
    if (live && !posted) requeueLive = true;
}


void MainWindow::rulesResult(QString output)
{
    applyProgress->setRange(0,100);
    outputEdit->setEnabled(true);
    blockScrollTrackingEvent = true;
    outputEdit->setHtml("<pre style=\"font-family: inherit\">" + output + "</pre>");

    blockScrollTrackingEvent = false;
    updateOutputFromWordsSlider(wordsEditVScroll->value());

    this->m_errors = QList<int>();
    repopulateExtraSelections();

    blockLiveUpdate = true;
    highlightUnusedRules(reportRulesNotApplied->isChecked());
    blockLiveUpdate = false;

    runQueued();
}

void MainWindow::errorResult(QString output, QList<int> errors)
{
    applyProgress->setRange(0,100);
    if (m_live) {
        outputEdit->setEnabled(false);
    } else {
        outputEdit->setEnabled(true);
        outputEdit->setHtml("<pre style=\"font-family: inherit\">" + output + "</pre>");
    }

    blockLiveUpdate = true;
    if (m_errors != errors) {
        this->m_errors = errors;
        repopulateExtraSelections();
    }
    blockLiveUpdate = false;

    runQueued();
}

void MainWindow::runQueued()
{
    if (viewLive->isChecked() && requeueLive) {
        requeueLive = false;
        applySoundChanges(true, BrassicaProcess::NoReport);
    }
}

void MainWindow::setHighlights(QList<int> highlights) {
    if (m_highlights != highlights) {
        this->m_highlights = highlights;
        repopulateExtraSelections();
    }
}

void MainWindow::repopulateExtraSelections() {
    auto extraSelections = QList<QTextEdit::ExtraSelection>();

    auto h = m_highlights.cbegin();
    auto hend = m_highlights.cend();
    auto e = m_errors.cbegin();
    auto eend = m_errors.cend();

    // note 1-based line indexing!
    int lastline = 1;
    int nextline = 1;
    int pos = 0;  // position of the beginning of the current line

    QTextCharFormat curFormat;

    QString rules = rulesEdit->toPlainText();
    QTextCursor cursor = QTextCursor(rulesEdit->document());

    while (true) {
        // get next line to highlight and its format
        if ((h != hend) && ((e == eend) || ((*h) < (*e)))) {
            nextline = *h; ++h; curFormat = highlightFormat;
        } else if (e != eend) {
            nextline = *e; ++e; curFormat = errorFormat;
        } else {
            break;
        }

        // seek to the position of that line
        while (lastline < nextline) {
            pos = rules.indexOf('\n', pos)+1;
            if (pos == -1) goto endloop;
            ++lastline;
        }

        // create cursor selecting that line
        QTextCursor thisCursor = cursor;
        thisCursor.setPosition(pos);
        thisCursor.movePosition(QTextCursor::EndOfLine, QTextCursor::KeepAnchor);

        // add it to the extraSelections with the correct format
        extraSelections.append({thisCursor, curFormat});
    }

endloop:
    rulesEdit->setExtraSelections(extraSelections);
}

void MainWindow::openRules()
{
    if (checkRulesDirty()) return;

    QString fileName = QFileDialog::getOpenFileName(this, "Open rules", QString(), "Brassica rules (*.bsc);;All files (*.*)");
    QFile file(fileName);
    if (!file.open(QIODevice::ReadOnly | QIODevice::Text))
        return;

    rulesEdit->setPlainText(QString::fromUtf8(file.readAll()));
    currentRulesFile = fileName;
    rulesDirty = false;
    refreshTitle();
}

void MainWindow::saveRules()
{
    if (currentRulesFile.isEmpty()) saveRulesAs();
    else doSaveRules(currentRulesFile);
}

void MainWindow::saveRulesAs()
{
    QString fileName = QFileDialog::getSaveFileName(this, "Save rules", QString(), "Brassica rules (*.bsc);;All files (*.*)");
    doSaveRules(fileName);
}

void MainWindow::openLexicon()
{
    if (checkLexiconDirty()) return;

    QString fileName = QFileDialog::getOpenFileName(this, "Open lexicon", QString(), "Lexicon files (*.lex);;MDF files (*.mdf *.txt);;All files (*.*)");
    QFile file(fileName);
    if (!file.open(QIODevice::ReadOnly | QIODevice::Text))
        return;

    wordsEdit->setPlainText(QString::fromUtf8(file.readAll()));

    QString extension = QFileInfo(fileName).suffix();
    if (extension == "mdf" || extension == "txt")
        mdfBtn->setChecked(true);
    else
        rawBtn->setChecked(true);

    currentLexiconFile = fileName;
    lexiconDirty = false;
    refreshTitle();
}

void MainWindow::saveLexicon()
{
    if (currentLexiconFile.isEmpty()) saveLexiconAs();
    else doSaveLexicon(currentLexiconFile);
}

void MainWindow::saveLexiconAs()
{
    QString fileName = QFileDialog::getSaveFileName(this, "Open lexicon", QString(), "Lexicon files (*.lex);;MDF files (*.mdf *.txt);;All files (*.*)");
    doSaveLexicon(fileName);
}


void MainWindow::toggleCursor()
{
    if (rulesEdit->hasFocus()) { wordsEdit->setFocus(Qt::TabFocusReason); return; }
    if (wordsEdit->hasFocus()) { rulesEdit->setFocus(Qt::TabFocusReason); return; }
}

void MainWindow::rulesModified()
{
    rulesDirty = rulesEdit->document()->isModified();
    refreshTitle();
}

void MainWindow::lexiconModified()
{
    lexiconDirty = wordsEdit->document()->isModified();
    refreshTitle();
}

void MainWindow::updateOutputFromWordsSlider(int value)
{
    if (!synchroniseScrolls->isChecked()) return;

    if (blockScrollTrackingEvent) {
        blockScrollTrackingEvent = false;
    } else {
        float wordsMin = wordsEditVScroll->minimum();
        float wordsMax = wordsEditVScroll->maximum();
        float outputMin = outputEditVScroll->minimum();
        float outputMax = outputEditVScroll->maximum();

        float ratio = (value - wordsMin) / (wordsMax - wordsMin);
        blockScrollTrackingEvent = true;
        outputEditVScroll->setValue(
            (ratio * (outputMax - outputMin)) + outputMin);
    }
}

void MainWindow::updateWordsFromOutputSlider(int value)
{
    if (!synchroniseScrolls->isChecked()) return;

    if (blockScrollTrackingEvent) {
        blockScrollTrackingEvent = false;
    } else {
        float wordsMin = wordsEditVScroll->minimum();
        float wordsMax = wordsEditVScroll->maximum();
        float outputMin = outputEditVScroll->minimum();
        float outputMax = outputEditVScroll->maximum();

        float ratio = (value - outputMin) / (outputMax - outputMin);
        blockScrollTrackingEvent = true;
        wordsEditVScroll->setValue(
            (ratio * (wordsMax - wordsMin)) + wordsMin);
    }
}


void MainWindow::highlightUnusedRules(bool enable)
{
    if (!enable) {
        setHighlights(QList<int>());
        return;
    }

    QString rules      = rulesEdit     ->toPlainText();
    QString words      = wordsEdit     ->toPlainText();

    //QString output = proc->applyRules(categories, rules, words);

    BrassicaProcess::InputLexiconFormat infmt = BrassicaProcess::Raw;
    if (mdfBtn->isChecked()) infmt = BrassicaProcess::MDFStandard;
    else if (mdfAltBtn->isChecked()) infmt = BrassicaProcess::MDFAlternate;

    proc->parseTokeniseAndApplyRules(
        rules,
        words,
        BrassicaProcess::ReportNotApplied,
        infmt,
        BrassicaProcess::NoHighlight,
        BrassicaProcess::WordsOnlyOutput,
        multiResultSep->text(),
        3000000);
}

void MainWindow::reselectCheckboxes()
{
    if (mdfBtn->isChecked() || mdfAltBtn->isChecked()) {
        mdfoutBtn->setEnabled(true);
        mdfetymoutBtn->setEnabled(true);
    } else {
        if (mdfoutBtn->isChecked() || mdfetymoutBtn->isChecked())
            rawoutBtn->setChecked(true);
        mdfoutBtn->setEnabled(false);
        mdfetymoutBtn->setEnabled(false);
    }
}

void MainWindow::showFindWindow() {
    if (!findDialog) {
        FindDialog::FindArea area;
        if (rulesEdit->hasFocus()) area = FindDialog::Changes;
        else if (wordsEdit->hasFocus()) area = FindDialog::Input;
        else area = FindDialog::Output;

        findDialog = new FindDialog(area, this);
        connect(findDialog, &FindDialog::findNext, this, &MainWindow::findNext);
    }

    findDialog->show();
    findDialog->raise();
    findDialog->activateWindow();
}

void MainWindow::findNext(QString substring,
                          FindDialog::FindArea area,
                          QTextDocument::FindFlags flags) {
    QTextCursor cursor;
    switch (area) {
    case FindDialog::Changes: cursor = rulesEdit->textCursor(); break;
    case FindDialog::Input:   cursor = wordsEdit->textCursor(); break;
    case FindDialog::Output:  cursor = outputEdit->textCursor(); break;
    }

    QTextDocument *doc = cursor.document();
    QTextCursor found = doc->find(substring, cursor, flags);
    if (!found.isNull()) {
        switch (area) {
        case FindDialog::Changes: rulesEdit->setTextCursor(found); break;
        case FindDialog::Input:   wordsEdit->setTextCursor(found); break;
        case FindDialog::Output:  outputEdit->setTextCursor(found); break;
        }
    }
}


void MainWindow::showParadigmBuilder()
{
    ParadigmWindow *pw = new ParadigmWindow(this);
    pw->show();
}

void MainWindow::reparseCategories()
{
    QString changesText = rulesEdit->toPlainText();

    /* A very simple state machine. Starts recording categories when
     * `categories` is read. After this, split each line at the equals sign and
     * add to `categories`. When `end' is reached, read to next `categories`.
     * Feature lines need their own processing.
     */

    QStringList categories;

    {
        QTextStream stream;
        stream.setString(&changesText, QIODevice::ReadOnly);
        QString line;
        QStringList lineParts;
        bool inCategories;
        while(stream.readLineInto(&line))
        {
            if (line.contains("categories")) inCategories = true;
            else if (line == "end") inCategories = false;
            else if (line.contains("feature"))
            {
                static const QRegularExpression featureRegex("=|/|feature");
                lineParts = line.split(featureRegex);
                // every second part from the end is a category name,
                for (int i = lineParts.length()-2; i>=0; i-=2)
                    categories.append(lineParts[i].trimmed());
            }
            else if (inCategories)
            {
                lineParts = line.split('=');
                if (lineParts.length() > 1)
                    categories.append(lineParts[0].trimmed());
            }
        }
    }

    {
        const QSignalBlocker blocker(rulesEdit);
        rulesHl->setCategories(categories);
    }
}

void MainWindow::editSettings()
{
    SettingsDialog dlg(settings, this);
    if (dlg.exec() == QDialog::Accepted)
        applySettings();
}

